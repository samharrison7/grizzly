module datetime_mod
    !! Dates and times, without time zones.
    !!
    !! Columns store them as Arrow does: dates are days since 1970-01-01, and datetimes are
    !! microseconds since the start of that day. This has the conversions between those,
    !! calendar dates and text. The calendar is always Gregorian, as in ISO 8601, and years
    !! go from 1 to 9999.
    !!
    !! A duration is the time between two of them, also in microseconds.
    use, intrinsic :: iso_fortran_env, only: int64, real64
    implicit none
    private

    public :: datetime_t, duration_t, operator(+), operator(-)
    public :: to_microseconds, from_microseconds, is_real_datetime, duration_from, is_real_duration
    public :: days_from_date, date_from_days, days_in, parse_datetime, format_date, format_datetime, format_duration

    integer(int64), parameter, public :: ONE_DAY = 86400000000_int64    !! Microseconds in a day
    integer(int64), parameter, public :: FIRST_DAY = -719162_int64, LAST_DAY = 2932896_int64
        !! Dates have to be between these, which are 0001-01-01 and 9999-12-31
    real(real64), parameter, public :: LONGEST = 9.2e18_real64      !! Limit for a duration, in microseconds
    integer, parameter, public :: TIME_LEN = 27     !! Longest text for any of these types

    type :: datetime_t
        !! A single date and time: `datetime_t(2024, 1, 31)` or `datetime_t(2024, 1, 31, 9, 30)`
        integer :: year = 1970
        integer :: month = 1
        integer :: day = 1
        integer :: hour = 0
        integer :: minute = 0
        integer :: second = 0
        integer :: microsecond = 0
    end type

    type :: duration_t
        !! A length of time: `duration_t(days=1)` or `duration_t(hours=1, minutes=30)`. It's
        !! the sum of the components, so any of them can be large or negative
        integer :: days = 0
        integer :: hours = 0
        integer :: minutes = 0
        integer :: seconds = 0
        integer :: microseconds = 0
    end type

    interface to_microseconds
        module procedure datetime_to_microseconds, duration_to_microseconds
    end interface

    ! For single values. The operators on columns are in expr_ops_mod

    interface operator(+)
        module procedure datetime_plus_duration, duration_plus_datetime
    end interface

    interface operator(-)
        module procedure datetime_minus_duration, datetime_minus_datetime
    end interface

  contains

    pure integer(int64) function days_from_date(year, month, day) result(days)
        !! Days since 1970-01-01. This starts the year in March, so that a leap day is the
        !! last day of the year and the lengths of the months follow a pattern
        integer, intent(in) :: year, month, day
        integer :: y, m
        y = year
        if (month <= 2) y = y - 1
        m = modulo(month - 3, 12)       ! 0 for March
        days = 365_int64 * y + y / 4 - y / 100 + y / 400 + (153 * m + 2) / 5 + day - 719469
    end function

    pure subroutine date_from_days(days, year, month, day)
        !! The opposite of days_from_date
        integer(int64), intent(in) :: days
        integer, intent(out) :: year, month, day
        integer :: d, era, m

        ! Every 400 years is the same number of days. Within that, take away the leap days
        d = int(days) + 719468
        era = d / 146097
        d = d - era * 146097
        year = (d - d / 1460 + d / 36524 - d / 146096) / 365
        d = d - (365 * year + year / 4 - year / 100)
        m = (5 * d + 2) / 153
        day = d - (153 * m + 2) / 5 + 1
        month = merge(m + 3, m - 9, m < 10)
        year = year + era * 400
        if (month <= 2) year = year + 1
    end subroutine

    elemental integer(int64) function days_in(microseconds)
        !! Whole days since 1970-01-01, rounding down if it's before that
        integer(int64), intent(in) :: microseconds
        days_in = (microseconds - modulo(microseconds, ONE_DAY)) / ONE_DAY
    end function

    elemental integer(int64) function datetime_to_microseconds(t) result(x)
        type(datetime_t), intent(in) :: t
        x = days_from_date(t%year, t%month, t%day) * ONE_DAY + &
            (3600_int64 * t%hour + 60 * t%minute + t%second) * 1000000 + t%microsecond
    end function

    elemental function from_microseconds(x) result(t)
        integer(int64), intent(in) :: x
        type(datetime_t) :: t
        integer(int64) :: rest
        call date_from_days(days_in(x), t%year, t%month, t%day)
        rest = modulo(x, ONE_DAY)
        t%microsecond = int(mod(rest, 1000000_int64))
        rest = rest / 1000000
        t%second = int(mod(rest, 60_int64))
        t%minute = int(mod(rest / 60, 60_int64))
        t%hour = int(rest / 3600)
    end function

    elemental logical function is_real_datetime(t) result(ok)
        !! Is this a date and time that exists? There's no 30 February, for example
        type(datetime_t), intent(in) :: t
        ok = t%year >= 1 .and. t%year <= 9999 .and. t%month >= 1 .and. t%month <= 12 .and. t%day >= 1 .and. &
             t%hour >= 0 .and. t%hour <= 23 .and. t%minute >= 0 .and. t%minute <= 59 .and. &
             t%second >= 0 .and. t%second <= 59 .and. t%microsecond >= 0 .and. t%microsecond <= 999999
        if (ok) ok = t%day <= month_length(t%year, t%month)
    end function

    elemental integer(int64) function duration_to_microseconds(d) result(x)
        type(duration_t), intent(in) :: d
        x = d%days * ONE_DAY + (3600_int64 * d%hours + 60_int64 * d%minutes + d%seconds) * 1000000 + d%microseconds
    end function

    elemental function duration_from(x) result(d)
        !! Microseconds as a duration, with at most 23 hours, 59 minutes and so on. If it's
        !! negative then so are all of the components, other than those that are zero
        integer(int64), intent(in) :: x
        type(duration_t) :: d
        integer(int64) :: rest
        d%days = int(x / ONE_DAY)
        rest = mod(x, ONE_DAY)
        d%microseconds = int(mod(rest, 1000000_int64))
        rest = rest / 1000000
        d%seconds = int(mod(rest, 60_int64))
        d%minutes = int(mod(rest / 60, 60_int64))
        d%hours = int(rest / 3600)
    end function

    elemental logical function is_real_duration(d) result(ok)
        !! Is it short enough to store?
        type(duration_t), intent(in) :: d
        real(real64) :: x
        x = 86400e6_real64 * d%days + 3600e6_real64 * d%hours + 60e6_real64 * d%minutes + 1e6_real64 * d%seconds
        ok = abs(x) < LONGEST
    end function

    elemental function datetime_plus_duration(t, d) result(new)
        type(datetime_t), intent(in) :: t
        type(duration_t), intent(in) :: d
        type(datetime_t) :: new
        new = from_microseconds(to_microseconds(t) + to_microseconds(d))
    end function

    elemental function duration_plus_datetime(d, t) result(new)
        type(duration_t), intent(in) :: d
        type(datetime_t), intent(in) :: t
        type(datetime_t) :: new
        new = t + d
    end function

    elemental function datetime_minus_duration(t, d) result(new)
        type(datetime_t), intent(in) :: t
        type(duration_t), intent(in) :: d
        type(datetime_t) :: new
        new = from_microseconds(to_microseconds(t) - to_microseconds(d))
    end function

    elemental function datetime_minus_datetime(a, b) result(d)
        type(datetime_t), intent(in) :: a, b
        type(duration_t) :: d
        d = duration_from(to_microseconds(a) - to_microseconds(b))
    end function

    pure integer function month_length(year, month)
        integer, intent(in) :: year, month
        integer, parameter :: LENGTHS(12) = [31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31]
        month_length = LENGTHS(month)
        if (month /= 2 .or. mod(year, 4) /= 0) return
        if (mod(year, 100) /= 0 .or. mod(year, 400) == 0) month_length = 29
    end function

    pure subroutine parse_datetime(s, x, has_time, ok)
        !! Read an ISO date, or date and time, to microseconds. These are the forms allowed,
        !! with a T or a blank before the time, and any number of decimal places as long as
        !! those after the sixth are zeros:
        !!
        !!     2024-01-31, 2024-01-31T09:30, 2024-01-31T09:30:15, 2024-01-31T09:30:15.25
        character(*), intent(in) :: s
        integer(int64), intent(out) :: x
        logical, intent(out) :: has_time, ok
        type(datetime_t) :: t
        integer :: i, digit, place

        x = 0
        has_time = .false.
        ok = .false.
        if (len(s) < 10) return
        if (s(5:5) /= '-' .or. s(8:8) /= '-') return
        t%year = 100 * two_digits(s(1:2)) + two_digits(s(3:4))
        t%month = two_digits(s(6:7))
        t%day = two_digits(s(9:10))
        if (min(two_digits(s(1:2)), two_digits(s(3:4))) < 0) return
        if (len(s) > 10) then
            has_time = .true.
            if (len(s) < 16) return
            if ((s(11:11) /= 'T' .and. s(11:11) /= ' ') .or. s(14:14) /= ':') return
            t%hour = two_digits(s(12:13))
            t%minute = two_digits(s(15:16))
            if (len(s) > 16) then
                if (len(s) < 19) return
                if (s(17:17) /= ':') return
                t%second = two_digits(s(18:19))
            end if
            if (len(s) > 19) then
                if (len(s) == 20 .or. s(20:20) /= '.') return
                place = 100000
                do i = 21, len(s)
                    digit = iachar(s(i:i)) - iachar('0')
                    if (digit < 0 .or. digit > 9) return
                    if (place == 0 .and. digit > 0) return
                    t%microsecond = t%microsecond + digit * place
                    place = place / 10
                end do
            end if
        end if
        ok = is_real_datetime(t)
        if (ok) x = to_microseconds(t)
    end subroutine

    pure integer function two_digits(s)
        !! -1 if they aren't both digits
        character(2), intent(in) :: s
        integer :: a, b
        a = iachar(s(1:1)) - iachar('0')
        b = iachar(s(2:2)) - iachar('0')
        two_digits = 10 * a + b
        if (min(a, b) < 0 .or. max(a, b) > 9) two_digits = -1
    end function

    pure subroutine format_date(days, s, n)
        !! Write as 2024-01-31. n is the length
        integer(int64), intent(in) :: days
        character(*), intent(inout) :: s
        integer, intent(out) :: n
        integer :: year, month, day
        call date_from_days(days, year, month, day)
        call put_digits(year, s(1:4))
        s(5:5) = '-'
        call put_digits(month, s(6:7))
        s(8:8) = '-'
        call put_digits(day, s(9:10))
        n = 10
    end subroutine

    pure subroutine format_datetime(x, s, n)
        !! Write as 2024-01-31 09:30:15, with six decimal places if it isn't a whole second
        integer(int64), intent(in) :: x
        character(*), intent(inout) :: s
        integer, intent(out) :: n
        type(datetime_t) :: t
        t = from_microseconds(x)
        call format_date(days_in(x), s, n)
        s(11:11) = ' '
        call put_digits(t%hour, s(12:13))
        s(14:14) = ':'
        call put_digits(t%minute, s(15:16))
        s(17:17) = ':'
        call put_digits(t%second, s(18:19))
        n = 19
        if (t%microsecond == 0) return
        s(20:20) = '.'
        call put_digits(t%microsecond, s(21:26))
        n = 26
    end subroutine

    pure subroutine format_duration(x, s, n)
        !! Write as 02:30:00, or 1d 02:30:00 if it's at least a day, with six decimal places if
        !! it isn't a whole second. A minus sign at the start applies to all of it
        integer(int64), intent(in) :: x
        character(*), intent(inout) :: s
        integer, intent(out) :: n
        type(duration_t) :: d
        integer :: width

        d = duration_from(abs(x))
        n = 0
        if (x < 0) then
            s(1:1) = '-'
            n = 1
        end if
        if (d%days > 0) then
            width = 1
            do while (d%days / 10**width > 0)
                width = width + 1
            end do
            call put_digits(d%days, s(n+1:n+width))
            s(n+width+1:n+width+2) = 'd '
            n = n + width + 2
        end if
        call put_digits(d%hours, s(n+1:n+2))
        s(n+3:n+3) = ':'
        call put_digits(d%minutes, s(n+4:n+5))
        s(n+6:n+6) = ':'
        call put_digits(d%seconds, s(n+7:n+8))
        n = n + 8
        if (d%microseconds == 0) return
        s(n+1:n+1) = '.'
        call put_digits(d%microseconds, s(n+2:n+7))
        n = n + 7
    end subroutine

    pure subroutine put_digits(x, s)
        !! Fill s with a number, with leading zeros
        integer, intent(in) :: x
        character(*), intent(inout) :: s
        integer :: i, rest
        rest = x
        do i = len(s), 1, -1
            s(i:i) = achar(iachar('0') + mod(rest, 10))
            rest = rest / 10
        end do
    end subroutine

end module

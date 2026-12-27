module numbers_mod
    !! Turn text into numbers and back again. A real that's written and then read is always
    !! exactly the same number.
    use, intrinsic :: iso_fortran_env, only: int64, real32, real64
    use, intrinsic :: ieee_arithmetic, only: ieee_value, ieee_quiet_nan, ieee_positive_inf
    use powers_mod, only: POWER_BITS
    implicit none
    private

    public :: parse_int, parse_real, parse_logical, format_int, format_real
    public :: quick_int, quick_real

    integer, parameter, public :: NUMBER_LEN = 32       !! Room for any formatted number

    real(real64), parameter :: POWERS(0:22) = [1e0_real64, 1e1_real64, 1e2_real64, &
        1e3_real64, 1e4_real64, 1e5_real64, 1e6_real64, 1e7_real64, 1e8_real64, &
        1e9_real64, 1e10_real64, 1e11_real64, 1e12_real64, 1e13_real64, 1e14_real64, &
        1e15_real64, 1e16_real64, 1e17_real64, 1e18_real64, 1e19_real64, 1e20_real64, &
        1e21_real64, 1e22_real64]
        !! These are exact
    integer(int64), parameter :: TENS(0:8) = [1, 10, 100, 1000, 10000, 100000, 1000000, 10000000, 100000000]

  contains

    ! ---- Reading ----

    pure subroutine quick_int(text, first, last, x, ok)
        !! Read the integer in text(first:last), if it's up to 8 digits and maybe a sign. For
        !! anything else, ok is false but it might still be an integer
        character(*), intent(in) :: text
        integer(int64), intent(in) :: first, last
        integer(int64), intent(out) :: x
        logical, intent(out) :: ok
        integer(int64) :: start
        start = first
        if (text(first:first) == '-') start = first + 1
        call read_digits(text, start, last - start + 1, x, ok)
        if (start > first) x = -x
    end subroutine

    pure subroutine quick_real(text, first, last, x, ok)
        !! The same for a real, if it has a point with up to 6 digits before it and 1 to 8 after
        character(*), intent(in) :: text
        integer(int64), intent(in) :: first, last
        real(real64), intent(inout) :: x        !! Not changed unless ok is true
        logical, intent(out) :: ok
        integer(int64), parameter :: ONES = int(z'0001010101010101', int64)
        integer(int64), parameter :: LOW_BITS = 127 * ONES, POINTS = iachar('.') * ONES
        integer(int64) :: decimals, fraction, start, whole, word
        integer :: digits

        ok = .false.
        start = first
        if (text(first:first) == '-') start = first + 1
        if (start + 7 > len(text, int64)) return
        ! Set the top bit of each of the first 7 bytes that's a point
        word = ieor(transfer(text(start:start+7), word), POINTS)
        word = iand(not(ior(iand(word, LOW_BITS) + LOW_BITS, word)), 128 * ONES)
        if (word == 0) return
        digits = trailz(word) / 8
        if (start + digits >= last) return
        whole = 0
        if (digits > 0) then
            call read_digits(text, start, int(digits, int64), whole, ok)
            if (.not. ok) return
        end if
        decimals = last - start - digits
        call read_digits(text, start + digits + 1, decimals, fraction, ok)
        if (.not. ok) return
        ! Both of these are exact, so the result is the nearest real
        x = real(whole * TENS(decimals) + fraction, real64) / POWERS(decimals)
        if (start > first) x = -x
    end subroutine

    pure subroutine read_digits(text, first, n, x, ok)
        !! Read 1 to 8 digits all at once, by treating them as an integer. None of this can
        !! overflow. ok is false if they aren't all digits, or are too close to the end of the text
        character(*), intent(in) :: text
        integer(int64), intent(in) :: first, n
        integer(int64), intent(out) :: x
        logical, intent(out) :: ok
        integer(int64), parameter :: ZEROS = int(z'3030303030303030', int64)
        integer(int64), parameter :: SIXES = int(z'0606060606060606', int64)
        integer(int64), parameter :: HIGH = not(int(z'0F0F0F0F0F0F0F0F', int64))
        logical, parameter :: LITTLE_ENDIAN = transfer(1_int64, 'a') == achar(1)
        integer :: unused

        x = 0
        ok = LITTLE_ENDIAN .and. n >= 1 .and. n <= 8 .and. first + 7 <= len(text, int64)
        if (.not. ok) return
        unused = int(8 * (8 - n))
        ! The first digit is in the lowest byte. Fill the bytes before it with zeros
        x = shiftl(ieor(transfer(text(first:first+7), x), ZEROS), unused)
        ok = iand(x, HIGH) == 0
        if (.not. ok) return
        ok = iand(x + SIXES, HIGH) == 0
        x = iand(10 * x + shiftr(x, 8), int(z'00FF00FF00FF00FF', int64))        ! Pairs of digits
        x = iand(100 * x + shiftr(x, 16), int(z'0000FFFF0000FFFF', int64))
        x = iand(10000 * x + shiftr(x, 32), int(z'00000000FFFFFFFF', int64))
    end subroutine

    pure subroutine parse_int(s, x, ok)
        !! Fails if s isn't an integer or is too big for int64
        character(*), intent(in) :: s
        integer(int64), intent(out) :: x
        logical, intent(out) :: ok
        integer(int64), parameter :: lowest = -huge(1_int64) - 1
        integer :: i, start, digit

        x = 0
        ok = .false.
        start = 1
        if (s(1:1) == '-' .or. s(1:1) == '+') start = 2
        if (start > len(s)) return
        if (len(s) <= 18) then      ! Can't be too big, so there's no need to check
            do i = start, len(s)
                digit = iachar(s(i:i)) - iachar('0')
                if (digit < 0 .or. digit > 9) return
                x = 10*x + digit
            end do
            if (s(1:1) == '-') x = -x
            ok = .true.
            return
        end if
        ! Count down from zero, as int64 has one more negative value than positive
        do i = start, len(s)
            digit = iachar(s(i:i)) - iachar('0')
            if (digit < 0 .or. digit > 9) return
            if (x < (lowest + digit) / 10) return
            x = 10*x - digit
        end do
        if (s(1:1) /= '-') then
            if (x == lowest) return
            x = -x
        end if
        ok = .true.
    end subroutine

    subroutine parse_real(s, x, ok)
        !! Fortran's own read is slow, and accepts things that aren't numbers (such as
        !! "1/2"), so check the syntax here and only use read if nothing else is certain
        character(*), intent(in) :: s
        real(real64), intent(out) :: x
        logical, intent(out) :: ok
        integer(int64) :: mantissa
        integer :: i, start, digit, ndigits, significant, decimals, exponent, sign_exp
        logical :: point

        x = 0
        ok = .false.
        start = 1
        if (s(1:1) == '-' .or. s(1:1) == '+') start = 2

        ! Most numbers are up to 15 digits with maybe a decimal point
        if (len(s) <= 16) then
            mantissa = 0
            do i = start, len(s)
                digit = iachar(s(i:i)) - iachar('0')
                if (digit < 0 .or. digit > 9) exit
                mantissa = 10*mantissa + digit
            end do
            ndigits = i - start
            decimals = 0
            if (i <= len(s)) then
                if (s(i:i) == '.') then
                    do i = i + 1, len(s)
                        digit = iachar(s(i:i)) - iachar('0')
                        if (digit < 0 .or. digit > 9) exit
                        mantissa = 10*mantissa + digit
                        decimals = decimals + 1
                    end do
                end if
            end if
            if (i > len(s) .and. ndigits + decimals > 0 .and. mantissa < 10_int64**15) then
                x = real(mantissa, real64) / POWERS(decimals)
                if (s(1:1) == '-') x = -x
                ok = .true.
                return
            end if
        end if

        mantissa = 0
        ndigits = 0
        significant = 0
        decimals = 0
        point = .false.
        do i = start, len(s)
            digit = iachar(s(i:i)) - iachar('0')
            if (digit >= 0 .and. digit <= 9) then
                ndigits = ndigits + 1
                if (point) decimals = decimals + 1
                if (significant > 0 .or. digit > 0) significant = significant + 1
                if (significant <= 18) mantissa = 10*mantissa + digit
            else if (s(i:i) == '.' .and. .not. point) then
                point = .true.
            else
                exit
            end if
        end do
        if (ndigits == 0) then
            select case (lower(s(start:)))
            case ('nan')
                x = ieee_value(x, ieee_quiet_nan)
                ok = .true.
            case ('inf', 'infinity')
                x = ieee_value(x, ieee_positive_inf)
                if (s(1:1) == '-') x = -x
                ok = .true.
            end select
            return
        end if

        exponent = 0
        if (i <= len(s)) then
            if (scan(s(i:i), 'eEdD') == 0) return
            i = i + 1
            sign_exp = 1
            if (i <= len(s)) then
                if (s(i:i) == '-') sign_exp = -1
                if (s(i:i) == '-' .or. s(i:i) == '+') i = i + 1
            end if
            if (i > len(s)) return
            do i = i, len(s)
                digit = iachar(s(i:i)) - iachar('0')
                if (digit < 0 .or. digit > 9) return
                exponent = min(10*exponent + digit, 100000)
            end do
            exponent = sign_exp * exponent
        end if
        exponent = exponent - decimals

        if (significant <= 18) then
            call digits_to_real(mantissa, exponent, x, ok)
            if (ok) then
                if (s(1:1) == '-') x = -x
                return
            end if
        end if
        call read_real(s, x, ok)
    end subroutine

    pure subroutine digits_to_real(digits, exponent, x, ok)
        !! The closest real64 to digits * 10**exponent, for 0 to 10**18 - 1. ok is false if
        !! it would take more work to be certain
        integer(int64), intent(in) :: digits
        integer, intent(in) :: exponent
        real(real64), intent(out) :: x
        logical, intent(out) :: ok

        ok = .true.
        if (digits < 10_int64**15 .and. abs(exponent) <= 22) then
            ! Both are exact in real64, so one operation gives the correctly rounded answer
            x = real(digits, real64)
            if (exponent >= 0) then
                x = x * POWERS(exponent)
            else
                x = x / POWERS(-exponent)
            end if
        else if (digits > 0 .and. exponent >= lbound(POWER_BITS, 1) .and. exponent <= ubound(POWER_BITS, 1)) then
            call scale_by_ten(digits, exponent, x, ok)
        else
            x = 0
            ok = .false.
        end if
    end subroutine

    pure subroutine scale_by_ten(mantissa, exponent, x, ok)
        !! The closest real64 to mantissa * 10**exponent, for mantissas from 1 to 10**18. This
        !! is the Eisel-Lemire method, but gives up (ok is false) in the few cases in every
        !! thousand where the rounding isn't certain, rather than working them out
        integer(int64), intent(in) :: mantissa
        integer, intent(in) :: exponent
        real(real64), intent(out) :: x
        logical, intent(out) :: ok
        integer(int64) :: product
        integer :: shift

        shift = leadz(mantissa) - 2
        product = multiply(shiftl(mantissa, shift), POWER_BITS(exponent))

        ! Rounding the power and the product down makes this too small, but by less than 2.
        ! If rounding to real64 gives the same answer at both ends, that must be the right one
        x = real(product, real64)
        ok = x == real(product + 2, real64)
        x = scale(x, shifta(217706*exponent, 16) + 1 - shift)
    end subroutine

    pure integer(int64) function multiply(a, b)
        !! Multiply two 62-bit numbers, keeping the first 62 bits of the answer. Working in
        !! halves of 31 bits means that nothing can overflow
        integer(int64), intent(in) :: a, b
        integer(int64), parameter :: LOW = 2_int64**31 - 1
        integer(int64) :: a1, a2, b1, b2, middle
        a1 = shiftr(a, 31)
        a2 = iand(a, LOW)
        b1 = shiftr(b, 31)
        b2 = iand(b, LOW)
        middle = a1*b2 + a2*b1 + shiftr(a2*b2, 31)
        multiply = a1*b1 + shiftr(middle, 31)
    end function

    subroutine read_real(s, x, ok)
        !! Fortran's own read. Intel's looks past the end of the string if there isn't a
        !! blank there, which can make it round the wrong way
        character(*), intent(in) :: s
        real(real64), intent(inout) :: x
        logical, intent(out) :: ok
        character(len(s) + 1) :: padded
        integer :: ios
        padded = s
        read(padded, *, iostat=ios) x
        ok = ios == 0
    end subroutine

    pure subroutine parse_logical(s, x, ok)
        character(*), intent(in) :: s
        logical, intent(out) :: x, ok
        x = lower(s) == 'true'
        ok = x .or. lower(s) == 'false'
    end subroutine

    pure function lower(s) result(t)
        !! Lower case copy of the first 8 characters, plus one so longer strings don't match
        character(*), intent(in) :: s
        character(9) :: t
        integer :: i
        t = s
        do i = 1, len(t)
            if (t(i:i) >= 'A' .and. t(i:i) <= 'Z') t(i:i) = achar(iachar(t(i:i)) + 32)
        end do
    end function

    ! ---- Writing ----

    pure subroutine format_int(x, s, n)
        !! Write an integer to s(:n). Much quicker than Fortran's own write
        integer(int64), intent(in) :: x
        character(NUMBER_LEN), intent(inout) :: s
        integer, intent(out) :: n
        character(NUMBER_LEN) :: digits
        integer(int64) :: rest, next
        integer :: i

        ! Work with negative numbers, as there's one more of them than positive
        rest = x
        if (x > 0) rest = -x
        i = NUMBER_LEN + 1
        do
            i = i - 1
            next = rest / 10
            digits(i:i) = achar(iachar('0') + int(10*next - rest))
            rest = next
            if (rest == 0) exit
        end do
        if (x < 0) then
            i = i - 1
            digits(i:i) = '-'
        end if
        n = NUMBER_LEN + 1 - i
        s(:n) = digits(i:)
    end subroutine

    subroutine format_real(x, single, s, n)
        !! Write a real to s(:n), with only as many digits as it takes (from 15 to 17) to
        !! get exactly the same number back. Always has a decimal point, so that it's read
        !! as a real. If single, x came from a real32, so it's that which must be the same
        real(real64), intent(in) :: x
        logical, intent(in) :: single
        character(NUMBER_LEN), intent(inout) :: s
        integer, intent(out) :: n
        real(real64) :: a, y
        integer(int64) :: digits, rounded, unit
        integer :: i, p, power, shift, most
        logical :: ok

        if (x /= x) then
            s = 'NaN'
            n = 3
            return
        end if
        n = 0
        if (transfer(x, 1_int64) < 0) then      ! Including minus zero
            s(1:1) = '-'
            n = 1
        end if
        a = abs(x)
        if (a > huge(a)) then
            s(n+1:) = 'inf'
            n = n + 3
            return
        end if

        ! Most data only has a few decimal places. If dividing gives the same number, then
        ! so will reading, as that's how it's done
        if (a < 1e6_real64 .and. .not. single) then
            digits = int(a * POWERS(8) + 0.5_real64, int64)
            if (same(real(digits, real64) / POWERS(8))) then
                i = 8
                do while (i > 0 .and. mod(digits, 10_int64) == 0)
                    digits = digits / 10
                    i = i - 1
                end do
                call place_digits(digits, -i, s, n)
                return
            end if
        else if (a < 1e9_real64) then
            do i = 0, 5
                digits = int(a * POWERS(i) + 0.5_real64, int64)
                if (.not. same(real(digits, real64) / POWERS(i))) cycle
                call place_digits(digits, -i, s, n)
                return
            end do
        end if

        ! Multiply by a power of ten to get an integer with 17 digits, then see if fewer are
        ! enough. This might not be rounded perfectly, but every answer is checked
        most = merge(9, 17, single)
        if (a > 1e-270_real64) then
            p = 16 - shifta(78913 * (exponent(a) - 1), 18)      ! 78913 / 2**18 is log10(2)
            digits = 0
            do i = 1, 2
                power = shifta(217706 * p, 16)                  ! See powers_mod
                shift = 61 - exponent(a) - power
                digits = multiply(int(scale(fraction(a), 62), int64), POWER_BITS(p))
                digits = shiftr(digits + shiftl(1_int64, shift - 1), shift)
                if (digits < 10_int64**17) exit
                p = p - 1       ! The guess from the exponent was one digit too many
            end do
            do i = merge(6, 15, single), most
                unit = 10_int64**(17 - i)
                rounded = (digits + unit / 2) / unit
                call digits_to_real(rounded, 17 - i - p, y, ok)
                if (.not. ok) cycle
                if (.not. same(y)) cycle
                call place_digits(rounded, 17 - i - p, s, n)
                return
            end do
        end if

        ! Very small numbers, and the few where digits_to_real wasn't certain
        write(s(n+1:), '(es24.16e3)') a
        s(n+1:) = adjustl(s(n+1:))
        n = len_trim(s)

      contains

        pure logical function same(y)
            real(real64), intent(in) :: y
            if (single) then
                same = .false.
                if (y <= huge(1.0_real32)) same = abs(real(y, real32) - real(a, real32)) <= 0
            else
                same = abs(y - a) <= 0
            end if
        end function

    end subroutine

    subroutine place_digits(digits, exponent, s, n)
        !! Add digits * 10**exponent to the end of s(:n). Very large and small numbers are
        !! like 1.5e-7
        integer(int64), intent(in) :: digits
        integer, intent(in) :: exponent
        character(NUMBER_LEN), intent(inout) :: s
        integer, intent(inout) :: n
        character(NUMBER_LEN) :: d, e
        integer :: m, ne, before, first

        call format_int(digits, d, m)
        before = m + exponent               ! How many digits go before the point
        do while (m > 1 .and. d(m:m) == '0')
            m = m - 1
        end do
        if (d(1:1) == '0') before = 1
        if (before > 16 .or. before < -3) then
            first = 1
        else
            first = before
        end if
        if (first <= 0) then
            call add('0.'//repeat('0', -first)//d(:m))
        else if (first >= m) then
            call add(d(:m)//repeat('0', first - m)//'.0')
        else
            call add(d(:first)//'.'//d(first+1:m))
        end if
        if (first == before) return
        call format_int(int(before - 1, int64), e, ne)
        call add('e'//e(:ne))

      contains

        subroutine add(text)
            character(*), intent(in) :: text
            s(n+1:n+len(text)) = text
            n = n + len(text)
        end subroutine

    end subroutine

end module

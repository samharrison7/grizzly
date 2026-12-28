module suite_datetime
    !! Date and datetime columns
    use, intrinsic :: iso_fortran_env, only: int64, dp => real64
    use testdrive, only: error_type, new_unittest, unittest_type
    use grizzly
    use csv_reader_mod, only: batch_size, min_block
    use datetime_mod, only: days_from_date, date_from_days, format_datetime, parse_datetime, ONE_DAY, to_microseconds
    use helpers, only: check, delete_csv, from_csv, identical, ids, same, write_csv, CSV_FILE, LF
    implicit none
    private
    public :: collect_datetime

  contains

    subroutine collect_datetime(tests)
        !! List the tests in this suite
        type(unittest_type), allocatable, intent(out) :: tests(:)
        tests = [ &
            new_unittest('calendar', test_calendar), &
            new_unittest('formats', test_formats), &
            new_unittest('csv_types', test_csv_types), &
            new_unittest('batches', test_batches), &
            new_unittest('columns', test_columns), &
            new_unittest('compare', test_compare), &
            new_unittest('parts', test_parts), &
            new_unittest('durations', test_durations), &
            new_unittest('arithmetic', test_arithmetic), &
            new_unittest('duration_groups', test_duration_groups), &
            new_unittest('rows', test_rows), &
            new_unittest('scan', test_scan)]
    end subroutine

    subroutine test_calendar(error)
        type(error_type), allocatable, intent(out) :: error
        integer(int64) :: d
        integer :: year, month, day, y, m, k
        logical :: ok

        call check(error, days_from_date(1970, 1, 1) == 0, 'the first day')
        call check(error, days_from_date(2000, 2, 29) == 11016, 'a leap day')
        call check(error, days_from_date(1969, 12, 31) == -1, 'before 1970')
        call check(error, days_from_date(1, 1, 1) == -719162, 'the earliest date')
        call check(error, days_from_date(9999, 12, 31) == 2932896, 'the latest date')
        ! Every day from 1599 to 2401, which includes centuries with and without a leap day
        ok = .true.
        y = 1599
        m = 1
        k = 1
        do d = days_from_date(1599, 1, 1), days_from_date(2401, 12, 31)
            call date_from_days(d, year, month, day)
            ok = ok .and. year == y .and. month == m .and. day == k .and. days_from_date(y, m, k) == d
            k = k + 1
            if (k > days_in_month(y, m)) then
                k = 1
                m = m + 1
            end if
            if (m > 12) then
                m = 1
                y = y + 1
            end if
        end do
        call check(error, ok, 'every day in order')
    end subroutine

    pure integer function days_in_month(y, m)
        integer, intent(in) :: y, m
        days_in_month = merge(30, 31, any(m == [4, 6, 9, 11]))
        if (m == 2) days_in_month = merge(29, 28, (mod(y, 4) == 0 .and. mod(y, 100) /= 0) .or. mod(y, 400) == 0)
    end function

    subroutine test_formats(error)
        type(error_type), allocatable, intent(out) :: error
        character(26) :: s
        integer(int64) :: x
        integer :: n

        call check(error, reads('2024-01-31', 0_int64, .false.), 'date')
        call check(error, reads('2024-01-31T09:30', 34200000000_int64, .true.), 'hours and minutes')
        call check(error, reads('2024-01-31 09:30:15', 34215000000_int64, .true.), 'seconds, after a blank')
        call check(error, reads('2024-01-31 00:00:00.25', 250000_int64, .true.), 'decimal places')
        call check(error, reads('2024-01-31 00:00:00.000001000', 1_int64, .true.), 'zeros after microseconds')
        call check(error, reads('2024-01-31 00:00', 0_int64, .true.), 'midnight')
        call check(error, reads('2024-02-29', 29 * ONE_DAY, .false.), 'leap day')
        call check(error, .not. any([valid('2023-02-29'), valid('1900-02-29'), valid('2024-04-31'), valid('2024-13-01'), &
                                     valid('2024-00-01'), valid('2024-01-00'), valid('0000-01-01')]), 'not real dates')
        call check(error, .not. any([valid('2024-1-1'), valid('24-01-01'), valid('2024/01/01'), valid('20240101'), &
                                     valid('2024-01'), valid('2024-01-3x'), valid('x024-01-31'), valid('')]), &
                   'not in the right form')
        call check(error, .not. any([valid('2024-01-31T'), valid('2024-01-31 09'), valid('2024-01-31 09:3'), &
                                     valid('2024-01-31 24:00'), valid('2024-01-31 09:60'), valid('2024-01-31 09:30:60'), &
                                     valid('2024-01-31 09:30:1'), valid('2024-01-31 09:30:15.'), &
                                     valid('2024-01-31x09:30'), valid('2024-01-31 09-30'), &
                                     valid('2024-01-31 09:30:15.1234567')]), 'not real times')
        call check(error, .not. any([valid('2024-01-31T09:30Z'), valid('2024-01-31T09:30:15Z'), &
                                     valid('2024-01-31T09:30:15+01:00')]), 'time zones')

        x = to_microseconds(datetime_t(1969, 7, 20, 20, 17, 40))
        call format_datetime(x, s, n)
        call check(error, s(:n) == '1969-07-20 20:17:40', 'write before 1970')
        call format_datetime(x + 45, s, n)
        call check(error, s(:n) == '1969-07-20 20:17:40.000045', 'write microseconds')

      contains

        logical function reads(text, after, time)
            !! Is it this long after midnight on 31 January 2024?
            character(*), intent(in) :: text
            integer(int64), intent(in) :: after
            logical, intent(in) :: time
            integer(int64) :: got
            logical :: ok, has_time
            call parse_datetime(text, got, has_time, ok)
            reads = ok .and. (has_time .eqv. time) .and. got == days_from_date(2024, 1, 31) * ONE_DAY + after
        end function

        logical function valid(text)
            character(*), intent(in) :: text
            integer(int64) :: got
            logical :: has_time
            call parse_datetime(text, got, has_time, valid)
        end function

    end subroutine

    subroutine test_csv_types(error)
        type(error_type), allocatable, intent(out) :: error
        type(dataframe_t) :: df
        type(datetime_t), allocatable :: t(:)
        logical, allocatable :: valid(:)
        character(200) :: msg
        integer :: stat

        df = from_csv('a,b,c,d,e,f'//LF// &
                      '2024-01-31,2024-01-31T09:30,2024-01-31,2024-01-31,"2024-01-31",'//LF// &
                      ',,2024-02-01 12:00,x,NA,'//LF// &
                      ' 2024-02-01 ,1969-12-31 23:59:59.5,,,2024-02-02,'//LF)
        call check(error, all(df%columns%dtype == [DT_DATE, DT_DATETIME, DT_DATETIME, DT_STRING, DT_DATE, DT_STRING]), 'types')
        call check(error, allocated(df%columns(1)%i32) .and. .not. allocated(df%columns(1)%i64), 'dates are int32')
        call check(error, all(df%columns(1)%i32 == [19753, 0, 19754]) .and. df%columns(1)%null_count == 1, 'dates')
        call check(error, df%columns(2)%i64(3) == -500000_int64, 'a datetime before 1970')
        call df%get('c', t, valid)
        call check(error, is_time_at(t(1), [2024, 1, 31, 0, 0, 0, 0]) .and. is_time_at(t(2), [2024, 2, 1, 12, 0, 0, 0]) .and. &
                   .not. valid(3), 'a date becomes a datetime')

        df = from_csv('a,b,c'//LF//'1,2024-01-31,true'//LF//'2024-01-31,5,2024-01-31'//LF)
        call check(error, all(df%columns%dtype == DT_STRING), 'mixed with other types')
        df = from_csv('a,b'//LF//'2024-01-31,2024-02-30'//LF//'2024-01-31T09:30Z,2024-01-01'//LF)
        call check(error, all(df%columns%dtype == DT_STRING), 'time zones and impossible dates')

        call write_csv('a,b'//LF//'2024-01-31,1'//LF//'2024-02-01,2'//LF)
        df = read_csv(CSV_FILE, string_columns=['a'])
        call check(error, df%columns(1)%dtype == DT_STRING, 'string_columns')
        df = read_csv(CSV_FILE, datetime_columns=['a'])
        call check(error, df%columns(1)%dtype == DT_DATETIME .and. df%columns(1)%i64(2) == 19754 * ONE_DAY, 'datetime_columns')
        df = read_csv(CSV_FILE, date_columns=['a'])
        call check(error, df%columns(1)%dtype == DT_DATE, 'date_columns')
        df = read_csv(CSV_FILE, date_columns=['b'], stat=stat, errmsg=msg)
        call check(error, stat /= 0 .and. index(msg, 'row 2, column "b": "1" is not a date') > 0, 'not a date')
        df = read_csv(CSV_FILE, datetime_columns=['b'], stat=stat, errmsg=msg)
        call check(error, stat /= 0 .and. index(msg, 'is not a date and time') > 0, 'not a datetime')
        call write_csv('a'//LF//'2024-01-31 09:30'//LF)
        df = read_csv(CSV_FILE, date_columns=['a'], stat=stat, errmsg=msg)
        call check(error, stat /= 0, 'a datetime is not a date')
        call write_csv('a'//LF//LF//LF)
        df = read_csv(CSV_FILE, date_columns=['a'])
        call check(error, df%columns(1)%dtype == DT_DATE .and. df%columns(1)%null_count == 2, 'dates that are all null')
        call delete_csv()
    end subroutine

    logical function is_time_at(t, parts)
        type(datetime_t), intent(in) :: t
        integer, intent(in) :: parts(7)
        is_time_at = all([t%year, t%month, t%day, t%hour, t%minute, t%second, t%microsecond] == parts)
    end function

    subroutine test_batches(error)
        !! The types and values mustn't depend on how the file is divided up
        type(error_type), allocatable, intent(out) :: error
        type(dataframe_t) :: want, got
        integer(int64) :: old_batch, old_block
        integer, parameter :: ODD(4) = [0, 3, 700, 1500]
        integer, parameter :: BATCHES(4) = [100, 1000, 7000, 1000000]
        character(16), parameter :: VALUES(3) = ['2024-01-31 09:30', 'x               ', '                ']
        integer, parameter :: TYPES(3) = [DT_DATETIME, DT_STRING, DT_DATE]
        integer :: i, k, m

        old_batch = batch_size
        old_block = min_block
        do m = 1, size(VALUES)
            do i = 1, size(ODD)
                call write_dates(1500, ODD(i), trim(VALUES(m)))
                do k = size(BATCHES), 1, -1
                    batch_size = BATCHES(k)
                    min_block = 50
                    got = read_csv(CSV_FILE)
                    if (k == size(BATCHES)) then
                        want = got
                        call check(error, got%columns(2)%dtype == merge(DT_DATE, TYPES(m), ODD(i) == 0), 'type')
                    end if
                    call check(error, identical(want, got), 'batches')
                    call check(error, identical(want, collected()), 'scan')
                end do
            end do
        end do
        batch_size = old_batch
        min_block = old_block
        call delete_csv()

      contains

        function collected() result(df)
            type(dataframe_t) :: df
            type(lazyframe_t) :: scan
            scan = scan_csv(CSV_FILE)
            df = scan%collect()
        end function

    end subroutine

    subroutine write_dates(n, odd, value)
        !! A file with a date in each row, except for one of them
        integer, intent(in) :: n, odd
        character(*), intent(in) :: value
        character(:), allocatable :: text
        character(40) :: line
        integer :: i, year, month, day

        text = 'id,date'//LF
        do i = 1, n
            call date_from_days(int(19000 + i, int64), year, month, day)
            write(line, '(i0,a,i4.4,a,i2.2,a,i2.2)') i, ',', year, '-', month, '-', day
            if (i == odd) write(line, '(i0,2a)') i, ',', value
            text = text//trim(line)//LF
        end do
        call write_csv(text)
    end subroutine

    function events() result(df)
        type(dataframe_t) :: df
        df = from_csv('id,date,time,site'//LF// &
                      '1,2024-01-31,2024-01-31 09:30,a'//LF// &
                      '2,2023-12-31,2023-12-31 23:59:59,b'//LF// &
                      '3,,,a'//LF// &
                      '4,2024-02-29,2024-02-29,b'//LF)
    end function

    subroutine test_columns(error)
        !! Making columns, and getting values out of them
        type(error_type), allocatable, intent(out) :: error
        type(dataframe_t), target :: df
        type(dataframe_t) :: got
        type(column_t) :: c, columns(1)
        type(datetime_t), allocatable :: t(:)
        character(:), allocatable :: s(:)
        integer(int64), allocatable :: k(:)
        integer, pointer :: p(:)
        logical, allocatable :: valid(:)
        character(200) :: msg
        integer :: stat

        c = column_t([datetime_t(2024, 1, 31), datetime_t(1950, 6, 1, 12, 30, 15, 250000)], 't')
        call check(error, c%dtype == DT_DATETIME .and. c%i64(1) == 19753 * ONE_DAY, 'from an array')
        call c%get(t)
        call check(error, is_time_at(t(1), [2024, 1, 31, 0, 0, 0, 0]) .and. &
                   is_time_at(t(2), [1950, 6, 1, 12, 30, 15, 250000]), 'and back again')
        c = column_t([datetime_t(2024, 13, 31), datetime_t(2024)], 't', valid=[.false., .true.])
        call check(error, c%null_count == 1 .and. c%i64(1) == 0, 'nulls can be anything')

        df = events()
        call df%get('date', s, valid)
        call check(error, len(s) == 10 .and. s(1) == '2024-01-31' .and. s(3) == '' .and. .not. valid(3), 'date as text')
        call df%get('time', s, valid)
        call check(error, s(2) == '2023-12-31 23:59:59' .and. s(4) == '2024-02-29 00:00:00', 'datetime as text')
        call df%get('date', t, stat=stat);      call check(error, stat /= 0, 'nulls without asking for valid')
        call df%get('time', k, valid, stat, msg)
        call check(error, stat /= 0 .and. msg == 'cannot get datetime column "time" as int64', 'as an integer')
        call df%get('id', t, stat=stat);        call check(error, stat /= 0, 'an integer as a datetime')
        call df%view('date', p, stat=stat);     call check(error, stat /= 0, 'cannot view dates')

        call check(error, df%columns(2)%format_value(1) == '2024-01-31', 'print a date')
        call check(error, df%columns(3)%format_value(1) == '2024-01-31 09:30:00', 'print a datetime')
        call df%write_csv(CSV_FILE)
        call check(error, identical(read_csv(CSV_FILE), df), 'write and read')
        call df%write_csv(CSV_FILE, delimiter=' ')
        call check(error, identical(read_csv(CSV_FILE, delimiter=' '), df), 'when the delimiter is a blank')
        columns(1) = column_t([datetime_t(1, 1, 1, 0, 0, 0, 1), datetime_t(9999, 12, 31, 23, 59, 59, 999999)], 't')
        got = dataframe_t(columns)
        call got%write_csv(CSV_FILE)
        call check(error, identical(read_csv(CSV_FILE), got), 'the earliest and latest')
        call delete_csv()
    end subroutine

    subroutine test_compare(error)
        type(error_type), allocatable, intent(out) :: error
        type(dataframe_t) :: df, out
        type(datetime_t) :: t
        type(column_t) :: c
        character(:), allocatable :: s(:)
        character(200) :: msg
        integer :: stat

        df = events()
        call check(error, same(ids(df%filter(col('date') >= '2024-01-31')), [1, 4]), 'date with a string')
        call check(error, same(ids(df%filter('2024-01-31' > col('date'))), [2]), 'string on the left')
        call check(error, same(ids(df%filter(col('date') > '2024-01-31 00:00')), [4]), 'date with the text of a datetime')
        call check(error, same(ids(df%filter(col('time') > '2024-01-31')), [1, 4]), 'datetime with the text of a date')
        call check(error, same(ids(df%filter(col('time') == '2024-01-31T09:30')), [1]), 'datetime with a string')
        t = datetime_t(2024, 1, 31, 9, 30)
        call check(error, same(ids(df%filter(col('time') >= t)), [1, 4]), 'datetime with a datetime_t')
        call check(error, same(ids(df%filter(col('date') < t)), [1, 2]), 'date with a datetime_t')
        call check(error, same(ids(df%filter(datetime_t(2024) > col('date'))), [2]), 'datetime_t on the left')
        call check(error, same(ids(df%filter(col('date') == col('time'))), [4]), 'date with a datetime')
        call check(error, same(ids(df%filter(col('time') /= col('date'))), [1, 2]), 'datetime with a date')
        call check(error, same(ids(df%filter(is_null(col('date')))), [3]), 'nulls')
        call check(error, same(ids(df%filter(lit(t) == '2024-01-31 09:30')), [1, 2, 3, 4]), 'constants')

        out = df%filter(col('date') > 'yesterday', stat=stat, errmsg=msg)
        call check(error, stat /= 0 .and. index(msg, '"yesterday" is not a date') > 0, 'not a date')
        out = df%filter(col('date') > 5, stat=stat, errmsg=msg)
        call check(error, stat /= 0 .and. msg == 'cannot use a comparison between date and int64', 'date with a number')
        out = df%filter(col('date') == col('site'), stat=stat, errmsg=msg)
        call check(error, stat /= 0, 'date with strings')
        out = df%filter(col('time') > datetime_t(2024, 2, 30), stat=stat, errmsg=msg)
        call check(error, stat /= 0 .and. index(msg, 'does not exist') > 0, 'a date that does not exist')
        c = df%eval(col('date') + 1, stat, msg);                    call check(error, stat /= 0, 'arithmetic')

        c = df%eval(fill_null(col('date'), '2000-01-01'));          call c%get(s)
        call check(error, c%dtype == DT_DATE .and. s(3) == '2000-01-01' .and. s(1) == '2024-01-31', 'fill with a string')
        c = df%eval(fill_null(col('date'), t));                     call c%get(s)
        call check(error, c%dtype == DT_DATETIME .and. s(3) == '2024-01-31 09:30:00' .and. &
                   s(1) == '2024-01-31 00:00:00', 'fill with a datetime_t')
        c = df%eval(fill_null(col('date'), 0), stat, msg);          call check(error, stat /= 0, 'fill with a number')
        c = df%eval(fill_null(col('date'), col('site')), stat, msg); call check(error, stat /= 0, 'fill with strings')
    end subroutine

    subroutine test_parts(error)
        type(error_type), allocatable, intent(out) :: error
        type(dataframe_t) :: df
        type(column_t) :: c, columns(1)
        character(200) :: msg
        integer(int64), allocatable :: k(:)
        type(datetime_t), allocatable :: times(:)
        integer(int64) :: d
        integer :: i, stat, year, month, day
        logical :: ok

        df = from_csv('t'//LF//'2024-12-30 09:30:15.75'//LF//'1969-07-20 20:17:40'//LF)
        call check(error, part_is(year_of(col('t')), [2024, 1969]), 'year')
        call check(error, part_is(month_of(col('t')), [12, 7]), 'month')
        call check(error, part_is(day_of(col('t')), [30, 20]), 'day')
        call check(error, part_is(hour_of(col('t')), [9, 20]), 'hour')
        call check(error, part_is(minute_of(col('t')), [30, 17]), 'minute')
        call check(error, part_is(second_of(col('t')), [15, 40]), 'second')
        call check(error, part_is(weekday_of(col('t')), [1, 7]), 'weekday')
        call check(error, part_is(day_of_year(col('t')), [365, 201]), 'day of the year')
        c = df%eval(date_of(col('t')))
        call check(error, c%dtype == DT_DATE .and. all(c%i32 == [20087, -165]), 'date')

        df = events()
        c = df%eval(year_of(col('date')))
        call check(error, c%null_count == 1 .and. .not. c%is_valid(3), 'nulls')
        call check(error, same(ids(df%filter(month_of(col('date')) == 2 .and. hour_of(col('date')) == 0)), [4]), 'filter')
        c = df%eval(year_of(col('site')), stat, msg)
        call check(error, stat /= 0 .and. msg == 'cannot get part of a date from string', 'not a date')

        ! More rows than a block
        allocate(times(20000))      ! Not an array constructor: gfortran 14 takes forever to compile it
        columns(1) = column_t(times, 't')
        do i = 1, 20000
            columns(1)%i64(i) = int(i - 10000, int64) * 5 * ONE_DAY + i
        end do
        df = dataframe_t(columns)
        c = df%eval(100 * month_of(col('t')) + day_of(col('t')))
        call c%get(k)
        ok = .true.
        do i = 1, 20000
            d = 5 * int(i - 10000, int64)
            call date_from_days(d, year, month, day)
            ok = ok .and. k(i) == 100 * month + day
        end do
        call check(error, ok, 'many rows')

      contains

        logical function part_is(e, want)
            type(expr_t), intent(in) :: e
            integer, intent(in) :: want(:)
            type(column_t) :: got
            got = df%eval(e)
            part_is = got%dtype == DT_INT64
            if (part_is) part_is = all(got%i64 == want)
        end function

    end subroutine

    subroutine test_durations(error)
        !! Single values, and columns of them
        type(error_type), allocatable, intent(out) :: error
        integer, parameter :: BIG = huge(1)
        type(duration_t) :: d
        type(duration_t), allocatable :: got(:)
        type(datetime_t) :: t
        type(datetime_t), allocatable :: times(:)
        type(dataframe_t) :: df, frames(2)
        type(column_t) :: c
        character(:), allocatable :: s(:)
        integer(int64), allocatable :: k(:)
        logical, allocatable :: valid(:)
        character(200) :: msg
        integer :: stat

        t = datetime_t(2024, 2, 28, 23, 30) + duration_t(hours=1)
        call check(error, is_time_at(t, [2024, 2, 29, 0, 30, 0, 0]), 'datetime_t + duration_t')
        t = duration_t(days=-366) + t
        call check(error, is_time_at(t, [2023, 2, 28, 0, 30, 0, 0]), 'duration_t + datetime_t')
        t = t - duration_t(microseconds=1, minutes=30)
        call check(error, is_time_at(t, [2023, 2, 27, 23, 59, 59, 999999]), 'datetime_t - duration_t')
        d = datetime_t(2024, 1, 1) - datetime_t(2024, 1, 2, 3, 4, 5, 6)
        call check(error, all([d%days, d%hours, d%minutes, d%seconds, d%microseconds] == [-1, -3, -4, -5, -6]), &
                   'datetime_t - datetime_t')

        c = column_t([duration_t(minutes=90), duration_t(days=-2, hours=12), duration_t(days=1, seconds=-1), &
                      duration_t(days=100, microseconds=250000), duration_t(seconds=BIG), duration_t(microseconds=-1)], 'd')
        call check(error, c%dtype == DT_DURATION .and. c%i64(1) == 5400000000_int64, 'from an array')
        call c%get(s)
        call check(error, s(1) == '01:30:00' .and. s(2) == '-1d 12:00:00' .and. s(3) == '23:59:59' .and. &
                   s(4) == '100d 00:00:00.250000' .and. s(5) == '24855d 03:14:07' .and. s(6) == '-00:00:00.000001', 'text')
        call check(error, c%format_value(2) == '-1d 12:00:00', 'print')
        call c%get(got)
        call check(error, got(1)%hours == 1 .and. got(1)%minutes == 30 .and. got(2)%days == -1 .and. &
                   got(2)%hours == -12, 'as duration_t')
        call c%get(k, stat=stat, errmsg=msg)
        call check(error, stat /= 0 .and. msg == 'cannot get duration column "d" as int64', 'as an integer')
        call c%get(times, stat=stat);       call check(error, stat /= 0, 'as datetimes')
        c = column_t([1, 2], 'x')
        call c%get(got, stat=stat);         call check(error, stat /= 0, 'integers as durations')
        c = column_t([duration_t(days=BIG), duration_t(1)], 'd', valid=[.false., .true.])
        call check(error, c%null_count == 1 .and. c%i64(1) == 0, 'nulls can be anything')
        call c%get(got, stat=stat);         call check(error, stat /= 0, 'nulls without asking for valid')
        call c%get(got, valid, stat);       call check(error, stat == 0 .and. .not. valid(1), 'nulls')

        ! The longest text there can be
        c = column_t([duration_t(days=-106000000, hours=-1, microseconds=-1)], 'd')
        call check(error, c%format_value(1) == '-106000000d 01:00:00.000001', 'a long time')

        df = dataframe_t([column_t([1, 2, 3], 'id'), &
                          column_t([duration_t(2), duration_t(0), duration_t(hours=-1)], 'd', valid=[.true., .false., .true.])])
        call df%get('d', got, valid)
        call check(error, got(1)%days == 2 .and. .not. valid(2), 'from a dataframe')
        call check(error, same(ids(df%sort('d')), [3, 1, 2]), 'sort')
        call df%write_csv(CSV_FILE)
        frames(1) = read_csv(CSV_FILE)
        call frames(1)%get('d', s, valid)
        call check(error, s(1) == '2d 00:00:00' .and. .not. valid(2) .and. s(3) == '-01:00:00', 'write')
        call delete_csv()
        frames(1) = df
        frames(2) = df
        df = concat(frames)
        call check(error, df%columns(2)%dtype == DT_DURATION .and. df%columns(2)%null_count == 2, 'concat')
        frames(2) = frames(2)%with_columns([col('id') .as. 'd'])
        df = concat(frames, stat, msg);     call check(error, stat /= 0, 'concat with numbers')
        frames(2) = frames(2)%with_columns([lit(t) .as. 'd'])
        df = concat(frames, stat, msg);     call check(error, stat /= 0, 'concat with datetimes')
    end subroutine

    subroutine test_arithmetic(error)
        !! Calculations on columns
        type(error_type), allocatable, intent(out) :: error
        type(dataframe_t) :: df
        type(column_t) :: columns(2), c
        type(datetime_t), allocatable :: times(:)
        type(duration_t) :: day
        integer :: i
        logical :: ok

        day = duration_t(days=1)
        df = events()
        ! Dates stay dates if they can
        call check(error, gives(col('date') + day, 'date', ['2024-02-01', '2024-01-01', 'null      ', '2024-03-01']), 'add a day')
        call check(error, gives(day + col('date'), 'date', ['2024-02-01', '2024-01-01', 'null      ', '2024-03-01']), 'day first')
        call check(error, gives(col('date') - duration_t(hours=48), 'date', &
                                ['2024-01-29', '2023-12-29', 'null      ', '2024-02-27']), 'subtract days')
        call check(error, gives(col('date') + duration_t(hours=1), 'datetime', ['2024-01-31 01:00:00', &
                                '2023-12-31 01:00:00', 'null               ', '2024-02-29 01:00:00']), 'add an hour to a date')
        call check(error, gives(col('date') + col('id') * day, 'datetime', ['2024-02-01 00:00:00', &
                                '2024-01-02 00:00:00', 'null               ', '2024-03-04 00:00:00']), 'add a column of days')
        call check(error, gives(col('time') + day, 'datetime', ['2024-02-01 09:30:00', &
                                '2024-01-01 23:59:59', 'null               ', '2024-03-01 00:00:00']), 'add a day to a datetime')

        call check(error, gives(col('time') - col('date'), 'duration', &
                                ['09:30:00', '23:59:59', 'null    ', '00:00:00']), 'datetime - date')
        call check(error, gives(col('date') - col('time'), 'duration', &
                                ['-09:30:00', '-23:59:59', 'null     ', '00:00:00 ']), 'date - datetime')
        call check(error, gives(col('date') - '2024-01-01', 'duration', ['30d 00:00:00', '-1d 00:00:00', 'null        ', &
                                '59d 00:00:00']), 'date - text')
        call check(error, gives('2024-02-01' - col('time'), 'duration', ['14:30:00      ', '31d 00:00:01  ', 'null          ', &
                                '-28d 00:00:00 ']), 'text - datetime')
        call check(error, gives(col('date') - datetime_t(2024, 1, 31), 'duration', ['00:00:00     ', '-31d 00:00:00', &
                                'null         ', '29d 00:00:00 ']), 'date - datetime_t')

        call check(error, gives((col('time') - col('date')) * 2, 'duration', ['19:00:00   ', '1d 23:59:58', 'null       ', &
                                '00:00:00   ']), 'multiply')
        call check(error, gives(0.5_dp * (col('time') - col('date')), 'duration', ['04:45:00       ', '11:59:59.500000', &
                                'null           ', '00:00:00       ']), 'multiply by a real')
        call check(error, gives(day / col('id'), 'duration', ['1d 00:00:00', &
                                '12:00:00   ', '08:00:00   ', '06:00:00   ']), 'divide')
        call check(error, gives(lit(duration_t(microseconds=2)) / 3, 'duration', &
                                ['00:00:00.000001', '00:00:00.000001', '00:00:00.000001', '00:00:00.000001']), 'round')
        call check(error, gives(-(col('id') * day) + duration_t(days=2), 'duration', &
                                ['1d 00:00:00 ', '00:00:00    ', '-1d 00:00:00', '-2d 00:00:00']), 'negate and add')
        call check(error, gives(abs(col('id') * day - duration_t(days=2)), 'duration', &
                                ['1d 00:00:00', '00:00:00   ', '1d 00:00:00', '2d 00:00:00']), 'abs')
        call check(error, gives(fill_null(col('time') - col('date'), duration_t()), 'duration', &
                                ['09:30:00', '23:59:59', '00:00:00', '00:00:00']), 'fill_null')

        call check(error, reals(col('id') * day / duration_t(hours=12), [2.0_dp, 4.0_dp, 6.0_dp, 8.0_dp]), 'ratio')
        call check(error, reals(total_days(col('id') * duration_t(hours=6)), [0.25_dp, 0.5_dp, 0.75_dp, 1.0_dp]), 'total_days')
        call check(error, reals(total_hours(col('id') * day), [24.0_dp, 48.0_dp, 72.0_dp, 96.0_dp]), 'total_hours')
        call check(error, reals(total_minutes(col('id') * duration_t(seconds=-30)), [-0.5_dp, -1.0_dp, -1.5_dp, -2.0_dp]), &
                   'total_minutes')
        call check(error, reals(total_seconds(col('id') * duration_t(microseconds=250000)), &
                                [0.25_dp, 0.5_dp, 0.75_dp, 1.0_dp]), 'total_seconds')

        call check(error, same(ids(df%filter(col('time') - col('date') > duration_t(hours=10))), [2]), 'filter')
        call check(error, same(ids(df%filter(col('time') < col('date') + duration_t(hours=10))), [1, 4]), 'filter with a sum')
        call check(error, same(ids(df%filter(col('id') * day == duration_t(days=3))), [3]), 'equal')

        ! Results that can't be stored
        call check(error, gives(col('id') * day / (col('id') - 2), 'duration', ['-1d 00:00:00', 'null        ', '3d 00:00:00 ', &
                                '2d 00:00:00 ']), 'divide by zero')
        call check(error, gives(lit(datetime_t(9999, 12, 30)) + col('id') * day, 'datetime', ['9999-12-31 00:00:00', &
                                'null               ', 'null               ', 'null               ']), 'after 9999')
        call check(error, fails(lit('9999-12-31') - '9999-12-31', 'cannot use arithmetic between string and string'), 'only text')
        call check(error, gives(col('id') * duration_t(days=100000000), 'duration', ['100000000d 00:00:00', &
                                'null               ', 'null               ', 'null               ']), 'too long')
        call check(error, same(ids(df%filter(is_null(col('id') * duration_t(days=100000000)))), [2, 3, 4]), 'null in a filter')

        call check(error, fails(col('date') + 1, 'cannot use arithmetic between date and int64: use a duration instead of a '// &
                                'number, such as duration_t(days=1)'), 'date + number')
        call check(error, fails(col('date') + col('time'), 'cannot use arithmetic between date and datetime'), 'date + date')
        call check(error, fails(day - col('date'), 'cannot use arithmetic between duration and date'), 'duration - date')
        call check(error, fails(col('id') / day, 'cannot use arithmetic between int64 and duration'), 'number / duration')
        call check(error, fails(col('date') * 2, 'cannot use arithmetic between date and int64'), 'date * number')
        call check(error, fails(col('id') * day * day, 'cannot use arithmetic between duration and duration'), 'squared')
        call check(error, fails(col('id') - '2024-01-01', 'cannot use arithmetic between int64 and string'), 'number - text')
        call check(error, fails(col('date') - 'then', '"then" is not a date such as 2024-01-31, or a time such as '// &
                                '2024-01-31 09:30'), 'not a date')
        call check(error, fails(col('id') * day > 1, 'cannot use a comparison between duration and int64'), 'compare with a number')
        call check(error, fails(col('date') > day, 'cannot use a comparison between date and duration'), 'compare with a date')
        call check(error, fails(fill_null(col('id') * day, 0), &
                                'cannot use fill_null between duration and int64'), 'fill with a number')
        call check(error, fails(total_days(col('id')), 'cannot get the total time from int64, as it is not a duration'), 'total')
        call check(error, fails(year_of(col('id') * day), 'cannot get part of a date from duration'), 'year')
        call check(error, fails(col('date') + duration_t(days=huge(1)), 'the expression has a duration_t that is too long'), &
                   'too long to store')

        ! More rows than a block, with nulls only in one of them
        allocate(times(20000))
        columns(1) = column_t(times, 'start')
        columns(2) = column_t(times, 'end')
        do i = 1, 20000
            columns(1)%i64(i) = (i - 10000) * ONE_DAY + i
            columns(2)%i64(i) = columns(1)%i64(i) + 7 * int(i, int64)
        end do
        columns(2)%i64(15000) = 0
        df = dataframe_t(columns)
        c = df%eval((col('end') - col('start')) / 7)
        ok = c%null_count == 0 .and. c%dtype == DT_DURATION
        do i = 1, 20000
            if (i /= 15000) ok = ok .and. c%i64(i) == i
        end do
        call check(error, ok, 'many rows')
        c = df%eval(lit(datetime_t(9999, 12, 31)) - (col('end') - col('start')) * 1e9_dp)
        call check(error, c%dtype == DT_DATETIME .and. c%null_count == 1 .and. .not. c%is_valid(15000), 'null in one block')

      contains

        logical function gives(e, dtype, want)
            !! Is this the type and text of the result?
            type(expr_t), intent(in) :: e
            character(*), intent(in) :: dtype, want(:)
            type(column_t) :: got
            integer :: i, stat
            got = df%eval(e, stat)
            gives = stat == 0
            if (.not. gives) return
            gives = dtype_name(got%dtype) == dtype .and. got%nrows == size(want)
            if (.not. gives) return
            do i = 1, size(want)
                gives = gives .and. got%format_value(i) == want(i)
            end do
        end function

        logical function reals(e, want)
            type(expr_t), intent(in) :: e
            real(dp), intent(in) :: want(:)
            type(column_t) :: got
            got = df%eval(e)
            reals = got%dtype == DT_REAL64
            if (reals) reals = all(abs(got%r64 - want) < 1e-12_dp)
        end function

        logical function fails(e, want)
            type(expr_t), intent(in) :: e
            character(*), intent(in) :: want
            type(column_t) :: got
            character(200) :: msg
            integer :: stat
            msg = ''
            got = df%eval(e, stat, msg)
            fails = stat /= 0 .and. msg == want
        end function

    end subroutine

    subroutine test_duration_groups(error)
        !! Aggregates of durations, all at once and from a scan
        type(error_type), allocatable, intent(out) :: error
        type(dataframe_t) :: df, out
        type(lazyframe_t) :: scan
        type(expr_t) :: length, long
        logical, allocatable :: valid(:)
        type(expr_t), allocatable :: e(:)
        character(:), allocatable :: s(:)
        integer(int64) :: old_batch
        character(200) :: msg
        integer :: stat, k

        df = from_csv('site,start,end'//LF//'a,2024-01-01 09:00,2024-01-01 10:00'//LF// &
                      'b,2024-01-01 09:00,'//LF//'a,2024-01-01 23:00,2024-01-02 02:00'//LF// &
                      'a,2024-01-01 09:00,2024-01-01 14:00'//LF)
        length = col('end') - col('start')
        out = df%group_by('site', [sum(length) .as. 'sum', mean(length) .as. 'mean', median(length) .as. 'median', &
                                   std(length) .as. 'std', min(length) .as. 'min', max(length) .as. 'max', &
                                   first_value(length) .as. 'first', count(length) .as. 'n'])
        call check(error, all(out%columns(2:8)%dtype == DT_DURATION) .and. out%columns(9)%dtype == DT_INT64, 'types')
        call check(error, text_of('sum', 1) == '09:00:00' .and. text_of('mean', 1) == '03:00:00' .and. &
                   text_of('median', 1) == '03:00:00' .and. text_of('std', 1) == '02:00:00' .and. &
                   text_of('min', 1) == '01:00:00' .and. text_of('max', 1) == '05:00:00' .and. &
                   text_of('first', 1) == '01:00:00', 'values')
        call check(error, text_of('sum', 2) == '00:00:00' .and. text_of('mean', 2) == 'null' .and. &
                   text_of('median', 2) == 'null' .and. text_of('std', 2) == 'null' .and. text_of('min', 2) == 'null', 'nulls')
        df = df%with_columns([length .as. 'length'])
        out = df%group_by('site', [var(col('length'))], stat, msg)
        call check(error, stat /= 0 .and. msg == 'cannot use var on duration column "length"', 'var')
        out = df%group_by('length', [row_count()])
        call check(error, out%nrows == 4 .and. out%columns(1)%dtype == DT_DURATION, 'group by a duration')
        long = col('length') * 0 + duration_t(days=50000000)
        out = df%group_by('site', [sum(long)], stat, msg)
        call check(error, stat /= 0 .and. index(msg, 'too large') > 0, 'the sum is too large')
        out = df%group_by('site', [mean(long) .as. 'mean'])
        call out%get('mean', s, valid=valid)
        call check(error, s(1) == '50000000d 00:00:00', 'but not the mean')

        old_batch = batch_size
        batch_size = 500
        call write_dates(1500, 100, '')
        df = read_csv(CSV_FILE)
        length = col('date') - '2023-01-01'
        e = [sum(length) .as. 'sum', mean(length) .as. 'mean', std(length) .as. 'std', min(length) .as. 'min', &
             last_value(length) .as. 'last', count(length) .as. 'n', mean(total_days(length)) .as. 'days']
        do k = 1, 2
            if (k == 2) e = [e, median(length) .as. 'median']
            scan = scan_csv(CSV_FILE)
            scan = scan%with_columns([month_of(col('date')) .as. 'month'])
            scan = scan%group_by('month', e)
            out = df%with_columns([month_of(col('date')) .as. 'month'])
            out = out%group_by('month', e)
            call check(error, close_to(scan%collect(), out), merge('scan       ', 'with median', k == 1))
        end do
        scan = scan_csv(CSV_FILE)
        scan = scan%group_by('date', [var(length)])
        out = scan%collect(stat, msg)
        call check(error, stat /= 0 .and. index(msg, 'cannot use var on duration') > 0, 'var in a scan')
        scan = scan_csv(CSV_FILE)
        scan = scan%group_by('date', [std(col('date') + col('date'))])
        out = scan%collect(stat, msg)
        call check(error, stat /= 0 .and. index(msg, 'cannot use arithmetic') > 0, 'a mistake in a scan')
        batch_size = old_batch
        call delete_csv()

      contains

        function text_of(name, row) result(text)
            character(*), intent(in) :: name
            integer, intent(in) :: row
            character(:), allocatable :: text
            text = out%columns(out%column_index(name))%format_value(row)
        end function

        logical function close_to(a, b)
            !! The means can differ by rounding
            type(dataframe_t), intent(in) :: a, b
            integer :: j
            close_to = a%ncols == b%ncols .and. a%nrows == b%nrows
            if (.not. close_to) return
            do j = 1, a%ncols
                associate (p => a%columns(j), q => b%columns(j))
                    close_to = close_to .and. p%dtype == q%dtype .and. p%null_count == q%null_count
                    if (.not. close_to) return
                    if (allocated(p%i64)) close_to = all(abs(p%i64 - q%i64) <= 1)
                    if (allocated(p%r64)) close_to = all(abs(p%r64 - q%r64) < 1e-9_dp)
                end associate
            end do
        end function

    end subroutine

    subroutine test_rows(error)
        !! Sorting, grouping and joining
        type(error_type), allocatable, intent(out) :: error
        type(dataframe_t) :: df, out, frames(2)
        character(:), allocatable :: s(:)
        integer(int64), allocatable :: n(:)
        character(200) :: msg
        logical, allocatable :: valid(:)
        integer :: stat

        df = events()
        call check(error, same(ids(df%sort('date')), [2, 1, 4, 3]), 'sort by date')
        call check(error, same(ids(df%sort('time', descending=.true.)), [4, 1, 2, 3]), 'sort by datetime, descending')
        out = df%group_by('site', [min(col('date')), max(col('time')), count(col('date')), first_value(col('date')), &
                                   last_value(col('time'))])
        call check(error, all(out%columns(2:)%dtype == [DT_DATE, DT_DATETIME, DT_INT64, DT_DATE, DT_DATETIME]), &
                   'types of aggregates')
        call out%get('date_min', s)
        call check(error, all(s == ['2024-01-31', '2023-12-31']), 'min')
        call out%get('time_max', s)
        call check(error, all(s == ['2024-01-31 09:30:00', '2024-02-29 00:00:00']), 'max')
        out = df%group_by('site', [mean(col('date'))], stat, msg)
        call check(error, stat /= 0 .and. msg == 'cannot use mean on date column "date"', 'mean')
        out = df%group_by('site', [sum(col('time'))], stat, msg);   call check(error, stat /= 0, 'sum')

        df = df%with_columns([year_of(col('date')) .as. 'year', date_of(col('time')) .as. 'day'])
        out = df%group_by('year', [row_count()])
        call out%get('row_count', n)
        call check(error, all(n == [2, 1, 1]), 'group by year')
        out = df%group_by('day,date', [row_count()])
        call check(error, out%nrows == 4 .and. out%columns(1)%dtype == DT_DATE, 'group by date')
        call check(error, same(ids(df%drop_nulls('date')), [1, 2, 4]), 'drop nulls')

        frames(1) = events()
        frames(2) = frames(1)%with_columns([col('time') .as. 'date'])
        out = concat(frames)
        call out%get('date', s, valid)
        call check(error, out%columns(2)%dtype == DT_DATETIME .and. s(1) == '2024-01-31 00:00:00' .and. &
                   s(5) == '2024-01-31 09:30:00' .and. same(pack([1, 2, 3, 4, 5, 6, 7, 8], .not. valid), [3, 7]), &
                   'join dates and datetimes')
        frames(2) = frames(1)
        out = concat(frames)
        call check(error, out%columns(2)%dtype == DT_DATE .and. out%columns(2)%null_count == 2, 'join dates')
        frames(2) = frames(1)%with_columns([col('id') .as. 'date'])
        out = concat(frames, stat, msg);        call check(error, stat /= 0, 'join dates and numbers')
        frames(2) = from_csv('id,date,time,site'//LF//'1,,,a'//LF)
        out = concat(frames)
        call check(error, out%columns(2)%dtype == DT_DATE .and. out%columns(2)%null_count == 2, 'join with an empty column')
    end subroutine

    subroutine test_scan(error)
        type(error_type), allocatable, intent(out) :: error
        type(dataframe_t) :: df, want
        type(lazyframe_t) :: scan
        integer(int64) :: old_batch
        character(200) :: msg
        integer :: stat

        old_batch = batch_size
        batch_size = 500
        call write_dates(1500, 100, '')
        df = read_csv(CSV_FILE)
        scan = scan_csv(CSV_FILE)
        scan = scan%filter(col('date') >= '2022-06-01')
        scan = scan%with_columns([year_of(col('date')) .as. 'year', month_of(col('date')) .as. 'month'])
        scan = scan%group_by('year,month', [min(col('date')), max(col('date')), mean(col('id'))])
        want = df%filter(col('date') >= '2022-06-01')
        want = want%with_columns([year_of(col('date')) .as. 'year', month_of(col('date')) .as. 'month'])
        want = want%group_by('year,month', [min(col('date')), max(col('date')), mean(col('id'))])
        call check(error, identical(scan%collect(), want), 'group a scan by month')
        scan = scan_csv(CSV_FILE, datetime_columns=['date'])
        scan = scan%select('date')
        df = scan%collect()
        call check(error, df%columns(1)%dtype == DT_DATETIME, 'datetime_columns')
        scan = scan_csv(CSV_FILE, date_columns=['id'])
        df = scan%collect(stat, msg)
        call check(error, stat /= 0 .and. index(msg, 'is not a date') > 0, 'not a date')
        batch_size = old_batch
        call delete_csv()
    end subroutine

end module

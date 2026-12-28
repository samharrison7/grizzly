module suite_csv
    !! Reading CSV files
    use, intrinsic :: iso_fortran_env, only: int64, dp => real64
    use, intrinsic :: ieee_arithmetic, only: ieee_is_nan, ieee_is_finite
    use testdrive, only: error_type, new_unittest, unittest_type
    use grizzly
    use helpers, only: check, LF, CRLF, CSV_FILE, same, from_csv, write_csv, delete_csv
    implicit none
    private
    public :: collect_csv

  contains

    subroutine collect_csv(tests)
        !! List the tests in this suite
        type(unittest_type), allocatable, intent(out) :: tests(:)
        tests = [ &
            new_unittest('types', test_csv_types), &
            new_unittest('syntax', test_csv_syntax), &
            new_unittest('field_ends', test_csv_field_ends), &
            new_unittest('numbers', test_csv_numbers), &
            new_unittest('digits', test_csv_digits), &
            new_unittest('late_changes', test_csv_late_changes), &
            new_unittest('real_columns', test_csv_real_columns), &
            new_unittest('options', test_csv_options), &
            new_unittest('errors', test_csv_errors)]
    end subroutine

    subroutine test_csv_types(error)
        type(error_type), allocatable, intent(out) :: error
        type(dataframe_t) :: df
        integer, allocatable :: i(:)
        real(dp), allocatable :: x(:)
        logical, allocatable :: valid(:)
        character(:), allocatable :: s(:)

        df = from_csv('site,n,flow,wet,empty'//LF//'A,1,1.5,true,'//LF//'B,NA,2,False,'//LF//',-3,,NA,'//LF)
        call check(error, all(df%shape == [3, 5]), 'csv shape')
        call check(error, df%columns(1)%dtype == DT_STRING, 'csv string')
        call check(error, df%columns(2)%dtype == DT_INT64, 'csv int64')
        call check(error, df%columns(3)%dtype == DT_REAL64, 'csv real64')
        call check(error, df%columns(4)%dtype == DT_LOGICAL, 'csv logical')
        call check(error, df%columns(5)%dtype == DT_STRING .and. df%columns(5)%null_count == 3, 'csv all null')
        call df%get('n', i, valid=valid)
        call check(error, all(i == [1, 0, -3]) .and. .not. valid(2), 'csv integers')
        call df%get('flow', x)
        call check(error, x(1) == 1.5_dp .and. x(2) == 2.0_dp .and. ieee_is_nan(x(3)), 'csv reals')
        call df%get('site', s, valid=valid)
        call check(error, s(2) == 'B' .and. .not. valid(3), 'csv strings')
    end subroutine

    subroutine test_csv_syntax(error)
        type(error_type), allocatable, intent(out) :: error
        type(dataframe_t) :: df
        character(:), allocatable :: s(:)
        integer, allocatable :: i(:)

        df = from_csv('a,b'//LF//'"x,y",1'//LF//'"say ""hi""",2'//LF//'"two'//LF//'lines",3'//LF)
        call df%get('a', s)
        call check(error, s(1) == 'x,y' .and. s(2) == 'say "hi"' .and. s(3) == 'two'//LF//'lines', 'quoted fields')
        call check(error, all(df%columns(1)%offsets == [0, 3, 11, 20]), 'quoted lengths')
        df = from_csv('a,b'//CRLF//'1,2'//CRLF//CRLF//'3,4'//CRLF)
        call df%get('b', i); call check(error, same(i, [2, 4]), 'CRLF and blank lines')
        df = from_csv('a,b'//LF//'1,2')
        call df%get('b', i); call check(error, same(i, [2]), 'no final newline')
        df = from_csv('a,b'//LF//'1,')
        call check(error, df%nrows == 1 .and. df%columns(2)%null_count == 1, 'ends with a delimiter')
        df = from_csv(char(239)//char(187)//char(191)//'a, b '//LF//'1, 2 '//LF)
        call df%get('a', i); call check(error, same(i, [1]), 'byte order mark')
        call df%get('b', i); call check(error, same(i, [2]), 'blanks around names and numbers')
        df = from_csv('a'//LF//'1'//LF//LF//'3'//LF)
        call check(error, df%nrows == 3 .and. df%columns(1)%null_count == 1, 'blank line in a single column')
        df = from_csv('a,b'//LF)
        call check(error, all(df%shape == [0, 2]), 'header only')
        df = from_csv('"",a'//LF//'"1","2"'//LF)
        call check(error, df%columns(1)%name == 'column_1' .and. df%columns(2)%dtype == DT_INT64, 'all quoted')
    end subroutine

    subroutine test_csv_field_ends(error)
        !! Fields are searched several characters at a time, so try every length and
        !! alignment, using characters that differ from a delimiter by only one bit
        type(error_type), allocatable, intent(out) :: error
        character(*), parameter :: LETTERS = '-.$l<'//char(172)//char(138)//char(141)//char(11)//char(12)//char(9)//char(0)
        type(dataframe_t) :: df
        character(:), allocatable :: text, s(:)
        character(20) :: want(0:19, 2)
        integer :: i, j, k, shift
        logical :: ok

        ok = .true.
        do shift = 0, 8
            text = repeat('h', shift + 1)//',b'//LF
            want = ''
            do i = 0, 19
                do j = 1, 2
                    do k = 1, merge(i, 19 - i, j == 1)
                        want(i, j)(k:k) = LETTERS(mod(i + j + k, len(LETTERS))+1:mod(i + j + k, len(LETTERS))+1)
                    end do
                end do
                text = text//want(i, 1)(:i)//','//want(i, 2)(:19-i)//LF
            end do
            df = from_csv(text)
            ok = ok .and. all(df%shape == [20, 2])
            if (.not. ok) exit
            do j = 1, 2
                ok = ok .and. df%columns(j)%null_count == 1
                block
                    logical, allocatable :: valid(:)
                    call df%columns(j)%get(s, valid)
                end block
                ok = ok .and. all(s == want(:, j))
            end do
        end do
        call check(error, ok, 'csv field ends')
    end subroutine

    subroutine test_csv_numbers(error)
        type(error_type), allocatable, intent(out) :: error
        type(dataframe_t) :: df
        real(dp), allocatable :: x(:)
        integer(int64), allocatable :: i(:)

        df = from_csv('x'//LF//'0.1'//LF//'-1.5e3'//LF//'2.5D-3'//LF//'.5'//LF//'5.'//LF//'+7'//LF &
                      //'3.141592653589793238'//LF//'1e-300'//LF//'inf'//LF//'NaN'//LF)
        call df%get('x', x)
        call check(error, all(x(1:8) == [0.1_dp, -1.5e3_dp, 2.5e-3_dp, 0.5_dp, 5.0_dp, 7.0_dp, &
                                  3.141592653589793238_dp, 1e-300_dp]), 'reals are exact')
        call check(error, .not. ieee_is_finite(x(9)) .and. ieee_is_nan(x(10)), 'inf and NaN')
        df = from_csv('i'//LF//'9223372036854775807'//LF//'-9223372036854775808'//LF)
        call df%get('i', i)
        call check(error, i(1) == huge(i) .and. i(2) == -huge(i) - 1, 'largest integers')
        df = from_csv('i'//LF//'9223372036854775808'//LF)
        call check(error, df%columns(1)%dtype == DT_REAL64, 'integer overflow becomes real')
        df = from_csv('a,b,c,d,e,f'//LF//'1/2,1-5,1 2,-,2024-1-1,1e'//LF)
        call check(error, all(df%columns%dtype == DT_STRING), 'not numbers')
    end subroutine

    subroutine test_csv_digits(error)
        !! Reals should be the closest real64 to the text, as Fortran's own read gives
        type(error_type), allocatable, intent(out) :: error
        character(30) :: numbers(22) = [character(30) :: '0.30000000000000004', &
            '-2.0409191213851825', '0.06390986785994632', '9007199254740993.0', '9007199254740993.00000001', &
            '123456789012345678e9', '1.23456789012345678e-9', '5.6843418860808015e-14', '1.7976931348623157e308', &
            '4.9406564584124654e-324', '0.1000000000000000055511151231', '999999999999999999.', '8.5e27', &
            '9007199254740992.99999999999999', '100000000000000016777215.', '1125899906842624.125', &
            '1.2345678901234567e-300', '-7.2057594037927945e16', '123456789012345678e290', '9.5367431640625001e-7', &
            '0.000000000000000000e50', '2.2250738585072011e-308']
        type(dataframe_t) :: df
        character(:), allocatable :: text
        real(dp), allocatable :: x(:)
        real(dp) :: want
        real(dp), allocatable :: random(:)
        integer, parameter :: n = 30000
        integer :: i, k

        text = 'x'//LF
        do i = 1, size(numbers)
            text = text//trim(numbers(i))//LF
        end do
        df = from_csv(text)
        call df%get('x', x)
        do i = 1, size(numbers)
            read(numbers(i), *) want
            call check(error, x(i) == want, 'csv digits '//trim(numbers(i)))
        end do

        ! 17 digits are enough to get exactly the same number back
        call random_seed(size=i)
        call random_seed(put=[(k, k = 1, i)])
        allocate(random(n))
        call random_number(random)
        text = repeat(' ', 25*n + 2)
        text(:2) = 'x'//LF
        do i = 1, n
            random(i) = (random(i) - 0.5_dp) * 10.0_dp**(mod(i, 600) - 300)
            write(text(25*i-22:25*i+2), '(es24.16e3,a)') random(i), LF
        end do
        df = from_csv(text)
        call df%get('x', x)
        call check(error, all(x == random), 'csv 17 digits')
    end subroutine

    subroutine test_csv_late_changes(error)
        !! Columns that look like one type until the last row, over several chunks
        type(error_type), allocatable, intent(out) :: error
        integer, parameter :: n = 20000
        type(dataframe_t) :: df
        character(:), allocatable :: text, s(:)
        character(40) :: row
        real(dp), allocatable :: x(:)
        integer, allocatable :: i(:)
        logical, allocatable :: valid(:), l(:)
        integer :: k, pos

        allocate(character(len=40*n) :: text)
        text(1:12) = 'a,b,c,d,e,f'//LF
        pos = 12
        do k = 1, n - 1
            ! Integer, integer with a leading zero, -0, null, logical, integer
            write(row, '(i0,a,i5.5,a,i0,a)') k, ',', k, ',-0,,true,', k, LF
            text(pos+1:pos+len_trim(row)) = trim(row)
            pos = pos + len_trim(row)
        end do
        df = from_csv(text(:pos)//'1.5,oops,2.5,false,no,7'//LF)
        call check(error, all(df%shape == [n, 6]), 'late change shape')
        call check(error, df%columns(1)%dtype == DT_REAL64, 'late real')
        call df%get('a', x)
        call check(error, x(1) == 1 .and. x(n-1) == n - 1 .and. x(n) == 1.5_dp, 'late real values')
        call df%get('b', s)
        call check(error, s(1) == '00001' .and. s(n-1) == '19999' .and. s(n) == 'oops', &
                   'late string keeps leading zeros')
        call df%get('c', x)
        call check(error, sign(1.0_dp, x(1)) < 0 .and. x(n) == 2.5_dp, 'late real keeps minus zero')
        call df%get('d', l, valid)
        call check(error, count(valid) == 1 .and. valid(n) .and. .not. l(n), 'late logical')
        call df%get('e', s)
        call check(error, s(1) == 'true' .and. s(n) == 'no', 'late string from logical')
        call df%get('f', i)
        call check(error, all(i(:n-1) == [(k, k = 1, n-1)]) .and. i(n) == 7, 'other columns unaffected')
        df = from_csv(text(:pos)//LF//'"1'//LF//'2",,,,,'//LF)
        call df%get('b', i, valid)
        call check(error, df%nrows == n .and. size(i) == n .and. count(valid) == n - 1, &
                   'blank lines and quoted newlines')
        call write_csv(LF//LF//'"1"'//LF//LF//'2'//LF)
        df = read_csv(CSV_FILE, has_header=.false.)
        call delete_csv()
        call check(error, df%nrows == 3 .and. df%columns(1)%null_count == 1, &
                   'blank lines before a file with one column')
    end subroutine

    subroutine test_csv_real_columns(error)
        type(error_type), allocatable, intent(out) :: error
        type(dataframe_t) :: df
        character(200) :: msg
        integer :: stat
        real(dp), allocatable :: x(:)

        call write_csv('i,x,n'//LF//'1,2,'//LF//'3,NA,'//LF)
        df = read_csv(CSV_FILE, real_columns=['x', 'n'])
        call check(error, df%columns(1)%dtype == DT_INT64 .and. df%columns(2)%dtype == DT_REAL64, &
                   'real_columns types')
        call check(error, df%columns(3)%dtype == DT_REAL64 .and. df%columns(3)%null_count == 2, &
                   'real_columns all null')
        call df%get('x', x)
        call check(error, x(1) == 2 .and. ieee_is_nan(x(2)), 'real_columns values')
        df = read_csv(CSV_FILE, real_columns=['nope'], stat=stat, errmsg=msg)
        call check(error, stat /= 0 .and. index(msg, 'nope') > 0, 'real_columns missing column')
        df = read_csv(CSV_FILE, real_columns=['x'], string_columns=['x'], stat=stat, errmsg=msg)
        call check(error, stat /= 0 .and. index(msg, 'more than one type') > 0, 'column in both lists')
        call write_csv('i,x'//LF//'1,2'//LF//'3,oops'//LF)
        df = read_csv(CSV_FILE, real_columns=['x'], stat=stat, errmsg=msg)
        call check(error, stat /= 0 .and. index(msg, 'row 3, column "x": "oops"') > 0, 'real_columns bad value')
        call write_csv('i,x'//LF)
        df = read_csv(CSV_FILE, real_columns=['x'])
        call check(error, df%nrows == 0 .and. df%columns(2)%dtype == DT_REAL64, 'real_columns with no rows')
        call delete_csv()
    end subroutine

    subroutine test_csv_options(error)
        type(error_type), allocatable, intent(out) :: error
        type(dataframe_t) :: df
        character(:), allocatable :: s(:)

        call write_csv('id;x'//LF//'007;-999'//LF//'010;2'//LF)
        df = read_csv(CSV_FILE, delimiter=';', null_values=['-999'], string_columns=['id'])
        call df%get('id', s)
        call check(error, s(1) == '007', 'string_columns keeps leading zeros')
        call check(error, df%columns(2)%null_count == 1, 'null_values')
        call write_csv('1,2'//LF//'3,4'//LF)
        df = read_csv(CSV_FILE, has_header=.false.)
        call check(error, df%nrows == 2 .and. df%column_index('column_2') == 2, 'no header')
        call delete_csv()
    end subroutine

    subroutine test_csv_errors(error)
        type(error_type), allocatable, intent(out) :: error
        call expect_error(error, 'a,b'//LF//'1,2'//LF//'3'//LF, 'row 3 has a different', 'ragged row')
        call expect_error(error, 'a'//LF//'"x'//LF, 'unclosed quote', 'unclosed quote')
        call expect_error(error, 'a'//LF//'"x"y'//LF, 'after a closing quote', 'text after quote')
        call expect_error(error, 'a,a'//LF//'1,2'//LF, 'more than one column', 'duplicate header')
        call expect_error(error, '', 'empty', 'empty file')
        block
            type(dataframe_t) :: df
            integer :: stat
            df = read_csv('does_not_exist.csv', stat=stat)
            call check(error, stat /= 0, 'missing file')
        end block
    end subroutine

    subroutine expect_error(error, text, expected, what)
        type(error_type), allocatable, intent(inout) :: error
        character(*), intent(in) :: text, expected, what
        type(dataframe_t) :: df
        integer :: stat
        character(200) :: msg
        call write_csv(text)
        df = read_csv(CSV_FILE, stat=stat, errmsg=msg)
        call delete_csv()
        call check(error, stat /= 0, what)
        if (stat /= 0) call check(error, index(msg, expected) > 0, what//' message: '//trim(msg))
    end subroutine

end module

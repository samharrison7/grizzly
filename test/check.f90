program test
    use, intrinsic :: iso_fortran_env, only: int8, int32, int64, sp => real32, dp => real64
    use, intrinsic :: ieee_arithmetic, only: ieee_is_nan, ieee_is_finite
    use grizzly
    !$ use omp_lib, only: omp_set_num_threads, omp_get_max_threads
    implicit none

    character(*), parameter :: LF = achar(10), CRLF = achar(13)//achar(10)
    character(*), parameter :: CSV_FILE = 'grizzly_test.csv'
    integer :: nfailed = 0, npassed = 0

    call test_columns()
    call test_get()
    call test_get_errors()
    call test_filter()
    call test_filter_nulls()
    call test_filter_large()
    call test_filter_uncopied()
    call test_filter_errors()
    call test_dataframe_errors()
    call test_csv_types()
    call test_csv_syntax()
    call test_csv_field_ends()
    call test_csv_numbers()
    call test_csv_digits()
    call test_csv_late_changes()
    call test_csv_threads()
    call test_csv_real_columns()
    call test_csv_options()
    call test_csv_errors()
    call test_sort()
    call test_sort_large()
    call test_group_by()
    call test_group_by_nulls()
    call test_group_by_large()
    call test_group_by_errors()
    call test_threads()
    call test_view()
    call test_print()

    print '(i0,a,i0,a)', npassed, ' passed, ', nfailed, ' failed'
    if (nfailed > 0) error stop 1

  contains

    subroutine check(ok, what)
        logical, intent(in) :: ok
        character(*), intent(in) :: what
        if (ok) then
            npassed = npassed + 1
        else
            nfailed = nfailed + 1
            print '(a)', 'FAILED: '//what
        end if
    end subroutine

    function example() result(df)
        type(DataFrame) :: df
        df = DataFrame([ &
            column_t([1, 2, 3, 4], 'id'), &
            column_t([0.5_dp, 1.5_dp, 2.5_dp, 3.5_dp], 'flow', valid=[.true., .true., .false., .true.]), &
            column_t(['Thames', 'Wye   ', 'Severn', 'Wye   '], 'river'), &
            column_t([.true., .false., .true., .true.], 'tidal')])
    end function

    function ids(df) result(x)
        type(DataFrame), intent(in) :: df
        integer, allocatable :: x(:)
        call df%get('id', x)
    end function

    logical function same(x, y)
        integer, intent(in) :: x(:), y(:)
        same = size(x) == size(y)
        if (same) same = all(x == y)
    end function

    function from_csv(text) result(df)
        character(*), intent(in) :: text
        type(DataFrame) :: df
        call write_csv(text)
        df = read_csv(CSV_FILE)
        call delete_csv()
    end function

    subroutine write_csv(text)
        character(*), intent(in) :: text
        integer :: unit
        open(newunit=unit, file=CSV_FILE, access='stream', form='unformatted', status='replace')
        write(unit) text
        close(unit)
    end subroutine

    subroutine delete_csv()
        integer :: unit
        open(newunit=unit, file=CSV_FILE)
        close(unit, status='delete')
    end subroutine

    subroutine test_columns()
        !! The buffers should be exactly as Arrow specifies
        type(column_t) :: c, t
        integer :: i

        c = column_t(['a  ', 'bcd', '   ', 'ef '], 'x', valid=[.true., .true., .true., .false.])
        call check(all(c%offsets == [0, 1, 4, 4, 4]), 'string offsets')
        call check(c%chars == 'abcd' .and. len(c%chars) == 4, 'string bytes')
        call check(size(c%validity) == 1 .and. c%validity(1) == 7_int8, 'validity bits')
        call check(c%null_count == 1, 'null count')
        call check(.not. allocated(c%i32) .and. .not. allocated(c%r64), 'only one storage allocated')

        c = column_t([(i, i=1,10)], 'x', valid=[(mod(i, 9) /= 0, i=1,10)])
        call check(c%validity(1) == -1_int8 .and. c%validity(2) == 2_int8, 'validity across bytes')
        c = column_t([1, 2], 'x', valid=[.true., .true.])
        call check(.not. allocated(c%validity), 'no bitmap without nulls')

        c = column_t(['a  ', 'bcd', '   ', 'ef '], 'x', valid=[.true., .true., .true., .false.])
        t = c%take([4, 2, 2])
        call check(t%chars == 'bcdbcd' .and. all(t%offsets == [0, 0, 3, 6]), 'take strings')
        call check(.not. t%is_valid(1) .and. t%is_valid(2), 'take nulls')
        t = c%take([integer ::])
        call check(t%nrows == 0 .and. len(t%chars) == 0, 'take nothing')
    end subroutine

    subroutine test_get()
        type(DataFrame) :: df
        integer(int32), allocatable :: i4(:)
        integer(int64), allocatable :: i8(:)
        real(sp), allocatable :: r4(:)
        real(dp), allocatable :: r8(:)
        logical, allocatable :: l(:), valid(:)
        character(:), allocatable :: s(:)

        df = example()
        call check(all(df%shape == [4, 4]), 'shape')
        call check(df%columns(3)%name == 'river', 'column order is kept')
        call df%get('id', i4);    call check(all(i4 == [1, 2, 3, 4]), 'get int32')
        call df%get('id', i8);    call check(all(i8 == [1, 2, 3, 4]), 'get int32 as int64')
        call df%get('id', r8);    call check(all(r8 == [1, 2, 3, 4]), 'get int32 as real64')
        call df%get('tidal', l);  call check(all(l .eqv. [.true., .false., .true., .true.]), 'get logical')
        call df%get('river', s);  call check(len(s) == 6 .and. s(2) == 'Wye', 'get strings')
        call df%get('flow', r8);  call check(r8(1) == 0.5_dp .and. ieee_is_nan(r8(3)), 'null real is NaN')
        call df%get('flow', r4, valid=valid)
        call check(r4(4) == 3.5 .and. .not. valid(3) .and. count(valid) == 3, 'get real64 as real32, with valid')

        df = DataFrame([column_t([1, 2], 'a', valid=[.false., .true.])])
        call df%get('a', i4, valid=valid)
        call check(i4(1) == 0 .and. .not. valid(1) .and. valid(2), 'null integers with valid')
    end subroutine

    subroutine test_get_errors()
        type(DataFrame) :: df
        integer, allocatable :: i4(:)
        real(sp), allocatable :: r4(:)
        character(:), allocatable :: s(:)
        character(200) :: msg
        integer :: stat

        df = DataFrame([column_t([huge(1_int64), 1_int64], 'big'), column_t([1e300_dp, 0.0_dp], 'huge'), &
                        column_t([1, 2], 'gap', valid=[.true., .false.])])
        call df%get('nope', i4, stat=stat, errmsg=msg)
        call check(stat /= 0 .and. msg == 'no column called "nope"', 'missing column')
        call df%get('big', i4, stat=stat);  call check(stat /= 0 .and. .not. allocated(i4), 'int32 overflow')
        call df%get('huge', r4, stat=stat); call check(stat /= 0, 'real32 overflow')
        call df%get('huge', i4, stat=stat); call check(stat /= 0, 'real as integer')
        call df%get('big', s, stat=stat);   call check(stat /= 0, 'integer as string')
        call df%get('gap', i4, stat=stat);  call check(stat /= 0, 'null integers without valid')
        call df%get('gap', r4, stat=stat);  call check(stat == 0, 'stat is reset')
    end subroutine

    subroutine test_filter()
        type(DataFrame) :: df, out
        character(20) :: name
        character(:), allocatable :: s(:)

        df = example()
        call check(same(ids(df%filter(col('id') > 2)), [3, 4]), 'integer >')
        call check(same(ids(df%filter(col('id') >= 2 .and. col('id') < 4)), [2, 3]), '>= and <')
        call check(same(ids(df%filter(col('id') == 1 .or. col('id') == 4)), [1, 4]), '== or ==')
        call check(same(ids(df%filter(.not. col('id') <= 2)), [3, 4]), '.not.')
        call check(same(ids(df%filter(2 < col('id'))), [3, 4]), 'scalar on the left')
        call check(same(ids(df%filter(col('id') > 1.5)), [2, 3, 4]), 'integer against real32')
        call check(same(ids(df%filter(col('id') > 1_int64)), [2, 3, 4]), 'integer against int64')
        call check(same(ids(df%filter(col('id') + col('flow') > 3.0_dp)), [2, 4]), 'column arithmetic')
        call check(same(ids(df%filter(2 * col('id') - 1 == 5)), [3]), 'arithmetic precedence')
        call check(same(ids(df%filter(col('id') / 2 == 0.5)), [1]), 'division gives a real')
        call check(same(ids(df%filter(-col('id') < -3)), [4]), 'negation')
        call check(same(ids(df%filter(col('tidal'))), [1, 3, 4]), 'logical column')
        call check(same(ids(df%filter(col('tidal') == lit(.false.))), [2]), 'logical literal')
        call check(same(ids(df%filter(col('river') == 'Wye')), [2, 4]), 'string ==')
        call check(same(ids(df%filter(col('river') < 'T')), [3]), 'string <')
        call check(same(ids(df%filter(col('river') == col('river'))), [1, 2, 3, 4]), 'string columns')
        name = 'Wye'
        call check(same(ids(df%filter(col('river') == name)), [2, 4]), 'padded character variable')
        call check(same(ids(df%filter([.true., .false., .false., .true.])), [1, 4]), 'mask')

        out = df%filter(col('id') > 100)
        call check(all(out%shape == [0, 4]), 'no rows left')
        out = out%filter(col('river') == 'Wye')
        call check(out%nrows == 0, 'filter an empty dataframe')
        call out%get('river', s)
        call check(size(s) == 0, 'get from an empty dataframe')

        df = df%filter(col('id') > 1)
        df = df%filter(col('id') < 4)
        call check(same(ids(df), [2, 3]), 'assign to itself')
        call df%get('river', s)
        call check(s(1) == 'Wye' .and. s(2) == 'Severn', 'strings are filtered')
    end subroutine

    subroutine test_filter_nulls()
        type(DataFrame) :: df
        logical, parameter :: T = .true., F = .false.

        df = example()
        call check(same(ids(df%filter(col('flow') > 0.0_dp)), [1, 2, 4]), 'null comparison is dropped')
        call check(same(ids(df%filter(.not. col('flow') > 0.0_dp)), [integer ::]), 'so is its negation')
        call check(same(ids(df%filter(is_null(col('flow')))), [3]), 'is_null')
        call check(same(ids(df%filter(is_not_null(col('flow')))), [1, 2, 4]), 'is_not_null')
        call check(same(ids(df%filter(is_null(col('id')))), [integer ::]), 'is_null without nulls')

        ! All nine combinations of true, false and null
        df = DataFrame([column_t([1, 2, 3, 4, 5, 6, 7, 8, 9], 'id'), &
                        column_t([T, T, T, F, F, F, T, T, T], 'a', valid=[T, T, T, T, T, T, F, F, F]), &
                        column_t([T, F, T, T, F, T, T, F, T], 'b', valid=[T, T, F, T, T, F, T, T, F])])
        call check(same(ids(df%filter(col('a') .and. col('b'))), [1]), '.and. true')
        call check(same(ids(df%filter(.not. (col('a') .and. col('b')))), [2, 4, 5, 6, 8]), '.and. false')
        call check(same(ids(df%filter(is_null(col('a') .and. col('b')))), [3, 7, 9]), '.and. null')
        call check(same(ids(df%filter(col('a') .or. col('b'))), [1, 2, 3, 4, 7]), '.or. true')
        call check(same(ids(df%filter(.not. (col('a') .or. col('b')))), [5]), '.or. false')
        call check(same(ids(df%filter(is_null(col('a') .or. col('b')))), [6, 8, 9]), '.or. null')
    end subroutine

    subroutine test_filter_large()
        !! Conditions are evaluated in blocks of 4096 rows, so check either side of that
        integer, parameter :: sizes(*) = [0, 1, 4095, 4096, 4097, 8192, 10001]
        type(DataFrame) :: df
        integer, allocatable :: id(:), n(:)
        real(sp), allocatable :: x(:)
        logical, allocatable :: l(:), valid(:), want(:)
        character(3), allocatable :: s(:)
        integer :: i, k, stat
        character(10) :: label

        do k = 1, size(sizes)
            write(label, '(i0)') sizes(k)
            id = [(i, i = 1, sizes(k))]
            n = mod(id * 7919, 101)
            x = real(mod(id * 31, 17), sp) / 4
            l = mod(id, 3) == 0
            valid = mod(id, 7) /= 0
            allocate(s(sizes(k)))
            do i = 1, sizes(k)
                write(s(i), '(a,i0)') 'k', mod(i, 13)
            end do
            df = DataFrame([column_t(id, 'id'), column_t(n, 'n'), column_t(x, 'x', valid=valid), &
                            column_t(l, 'l'), column_t(s, 's', valid=valid)])

            want = n > 50 .and. valid .and. x * 2 + 1 < 6
            call check(same(ids(df%filter(col('n') > 50 .and. col('x') * 2 + 1 < 6)), pack(id, want)), &
                       'filter numbers, n = '//label)
            want = l .or. (valid .and. s == 'k5')
            call check(same(ids(df%filter(col('l') .or. col('s') == 'k5')), pack(id, want)), &
                       'filter strings, n = '//label)
            want = .not. valid .or. id == sizes(k)
            call check(same(ids(df%filter(is_null(col('x')) .or. col('id') == sizes(k))), pack(id, want)), &
                       'filter nulls, n = '//label)
            df = df%filter(col('n') > 50)
            call check(df%columns(3)%null_count == count(n > 50 .and. .not. valid), 'filtered nulls, n = '//label)
            df = df%filter(col('nope') > 1, stat)
            call check(stat /= 0, 'filter missing column, n = '//label)
            deallocate(s)
        end do
    end subroutine

    subroutine test_filter_uncopied()
        !! Comparisons read columns and literals in place, so check each type in later blocks,
        !! with literals on both sides and values that are used more than once
        integer, parameter :: n = 9001
        type(DataFrame) :: df
        integer :: i
        integer, allocatable :: id(:), a(:)
        real(dp), allocatable :: x(:)
        logical, allocatable :: v(:), l(:)

        id = [(i, i = 1, n)]
        a = mod(id * 7919, 101)
        x = mod(id * 31, 17) / 4.0_dp
        v = mod(id, 7) /= 0
        l = mod(id, 3) == 0
        df = DataFrame([column_t(id, 'id'), column_t(a, 'i4'), column_t(int(a, int64), 'i8', valid=v), &
                        column_t(real(x, sp), 'r4', valid=v), column_t(x, 'r8'), column_t(l, 'l', valid=v)])
        call check(same(ids(df%filter(col('i8') > 50)), pack(id, a > 50 .and. v)), 'int64 column > literal')
        call check(same(ids(df%filter(50 > col('i8'))), pack(id, a < 50 .and. v)), 'literal > int64 column')
        call check(same(ids(df%filter(50 >= col('i4'))), pack(id, a <= 50)), 'literal >= int32 column')
        call check(same(ids(df%filter(2 < col('r8'))), pack(id, x > 2)), 'integer literal < real column')
        call check(same(ids(df%filter(2.0_dp <= col('r8'))), pack(id, x >= 2)), 'literal <= real column')
        call check(same(ids(df%filter(col('i8') >= 50.5_dp)), pack(id, a >= 50.5_dp .and. v)), 'int64 column >= real')
        call check(same(ids(df%filter(col('i8') < col('r8'))), pack(id, a < x .and. v)), 'int64 column < real column')
        call check(same(ids(df%filter(col('i8') == col('i4'))), pack(id, v)), 'int64 column == int32 column')
        call check(same(ids(df%filter(col('r8') /= col('r4'))), [integer ::]), 'real64 column /= real32 column')
        call check(same(ids(df%filter(col('r8') * 2 > col('r8') + 1)), pack(id, x * 2 > x + 1)), 'column used twice')
        call check(same(ids(df%filter(lit(1) < lit(2))), id), 'literal < literal')
        call check(same(ids(df%filter(lit(1) > lit(2.5_dp))), [integer ::]), 'integer literal > real literal')
        call check(same(ids(df%filter(col('l'))), pack(id, l .and. v)), 'logical column with nulls')
        call check(same(ids(df%filter(.not. col('l'))), pack(id, .not. l .and. v)), '.not. logical column with nulls')
        call check(same(ids(df%filter(col('l') .or. lit(.true.))), id), '.or. true ignores nulls')
        call check(same(ids(df%filter(col('l') /= (col('r8') > 2))), pack(id, (l .neqv. x > 2) .and. v)), 'logical /=')
        call check(same(ids(df%filter(is_null(col('i8')) .and. col('r8') > 2)), pack(id, .not. v .and. x > 2)), &
                   'is_null of an uncopied column')
        call check(same(ids(df%filter(is_null(lit(1)))), [integer ::]), 'is_null of a literal')
        call check(same(ids(df%filter(a > 50)), pack(id, a > 50)), 'large mask')
    end subroutine

    subroutine test_filter_errors()
        type(DataFrame) :: df, out
        integer :: stat
        character(200) :: msg

        df = example()
        out = df%filter(col('nope') > 1, stat, msg)
        call check(stat /= 0 .and. msg == 'no column called "nope"', 'filter by a missing column')
        out = df%filter(col('river') > 1, stat, msg)
        call check(stat /= 0, 'compare string with integer')
        out = df%filter(col('id') + 1, stat, msg)
        call check(stat /= 0, 'not a condition')
        out = df%filter(col('id') .and. col('tidal'), stat, msg)
        call check(stat /= 0, '.and. on an integer')
        out = df%filter([.true.], stat, msg)
        call check(stat /= 0, 'mask is the wrong size')
    end subroutine

    subroutine test_dataframe_errors()
        type(DataFrame) :: df
        integer :: stat
        df = DataFrame([column_t([1, 2], 'a'), column_t([1, 2, 3], 'b')], stat)
        call check(stat /= 0, 'columns of different lengths')
        df = DataFrame([column_t([1, 2], 'a'), column_t([1, 2], 'a')], stat)
        call check(stat /= 0, 'duplicate names')
        df = DataFrame([column_t ::], stat)
        call check(stat /= 0, 'no columns')
    end subroutine

    subroutine test_csv_types()
        type(DataFrame) :: df
        integer, allocatable :: i(:)
        real(dp), allocatable :: x(:)
        logical, allocatable :: valid(:)
        character(:), allocatable :: s(:)

        df = from_csv('site,n,flow,wet,empty'//LF//'A,1,1.5,true,'//LF//'B,NA,2,False,'//LF//',-3,,NA,'//LF)
        call check(all(df%shape == [3, 5]), 'csv shape')
        call check(df%columns(1)%dtype == DT_STRING, 'csv string')
        call check(df%columns(2)%dtype == DT_INT64, 'csv int64')
        call check(df%columns(3)%dtype == DT_REAL64, 'csv real64')
        call check(df%columns(4)%dtype == DT_LOGICAL, 'csv logical')
        call check(df%columns(5)%dtype == DT_STRING .and. df%columns(5)%null_count == 3, 'csv all null')
        call df%get('n', i, valid=valid)
        call check(all(i == [1, 0, -3]) .and. .not. valid(2), 'csv integers')
        call df%get('flow', x)
        call check(x(1) == 1.5_dp .and. x(2) == 2.0_dp .and. ieee_is_nan(x(3)), 'csv reals')
        call df%get('site', s, valid=valid)
        call check(s(2) == 'B' .and. .not. valid(3), 'csv strings')
    end subroutine

    subroutine test_csv_syntax()
        type(DataFrame) :: df
        character(:), allocatable :: s(:)
        integer, allocatable :: i(:)

        df = from_csv('a,b'//LF//'"x,y",1'//LF//'"say ""hi""",2'//LF//'"two'//LF//'lines",3'//LF)
        call df%get('a', s)
        call check(s(1) == 'x,y' .and. s(2) == 'say "hi"' .and. s(3) == 'two'//LF//'lines', 'quoted fields')
        call check(all(df%columns(1)%offsets == [0, 3, 11, 20]), 'quoted lengths')
        df = from_csv('a,b'//CRLF//'1,2'//CRLF//CRLF//'3,4'//CRLF)
        call df%get('b', i); call check(same(i, [2, 4]), 'CRLF and blank lines')
        df = from_csv('a,b'//LF//'1,2')
        call df%get('b', i); call check(same(i, [2]), 'no final newline')
        df = from_csv('a,b'//LF//'1,')
        call check(df%nrows == 1 .and. df%columns(2)%null_count == 1, 'ends with a delimiter')
        df = from_csv(char(239)//char(187)//char(191)//'a, b '//LF//'1, 2 '//LF)
        call df%get('a', i); call check(same(i, [1]), 'byte order mark')
        call df%get('b', i); call check(same(i, [2]), 'blanks around names and numbers')
        df = from_csv('a'//LF//'1'//LF//LF//'3'//LF)
        call check(df%nrows == 3 .and. df%columns(1)%null_count == 1, 'blank line in a single column')
        df = from_csv('a,b'//LF)
        call check(all(df%shape == [0, 2]), 'header only')
        df = from_csv('"",a'//LF//'"1","2"'//LF)
        call check(df%columns(1)%name == 'column_1' .and. df%columns(2)%dtype == DT_INT64, 'all quoted')
    end subroutine

    subroutine test_csv_field_ends()
        !! Fields are searched several characters at a time, so try every length and
        !! alignment, using characters that differ from a delimiter by only one bit
        character(*), parameter :: LETTERS = '-.$l<'//char(172)//char(138)//char(141)//char(11)//char(12)//char(9)//char(0)
        type(DataFrame) :: df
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
        call check(ok, 'csv field ends')
    end subroutine

    subroutine test_csv_numbers()
        type(DataFrame) :: df
        real(dp), allocatable :: x(:)
        integer(int64), allocatable :: i(:)

        df = from_csv('x'//LF//'0.1'//LF//'-1.5e3'//LF//'2.5D-3'//LF//'.5'//LF//'5.'//LF//'+7'//LF &
                      //'3.141592653589793238'//LF//'1e-300'//LF//'inf'//LF//'NaN'//LF)
        call df%get('x', x)
        call check(all(x(1:8) == [0.1_dp, -1.5e3_dp, 2.5e-3_dp, 0.5_dp, 5.0_dp, 7.0_dp, &
                                  3.141592653589793238_dp, 1e-300_dp]), 'reals are exact')
        call check(.not. ieee_is_finite(x(9)) .and. ieee_is_nan(x(10)), 'inf and NaN')
        df = from_csv('i'//LF//'9223372036854775807'//LF//'-9223372036854775808'//LF)
        call df%get('i', i)
        call check(i(1) == huge(i) .and. i(2) == -huge(i) - 1, 'largest integers')
        df = from_csv('i'//LF//'9223372036854775808'//LF)
        call check(df%columns(1)%dtype == DT_REAL64, 'integer overflow becomes real')
        df = from_csv('a,b,c,d,e,f'//LF//'1/2,1-5,1 2,-,2024-01-01,1e'//LF)
        call check(all(df%columns%dtype == DT_STRING), 'not numbers')
    end subroutine

    subroutine test_csv_late_changes()
        !! Columns that look like one type until the last row, over several chunks
        integer, parameter :: n = 20000
        type(DataFrame) :: df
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
        call check(all(df%shape == [n, 6]), 'late change shape')
        call check(df%columns(1)%dtype == DT_REAL64, 'late real')
        call df%get('a', x)
        call check(x(1) == 1 .and. x(n-1) == n - 1 .and. x(n) == 1.5_dp, 'late real values')
        call df%get('b', s)
        call check(s(1) == '00001' .and. s(n-1) == '19999' .and. s(n) == 'oops', 'late string keeps leading zeros')
        call df%get('c', x)
        call check(sign(1.0_dp, x(1)) < 0 .and. x(n) == 2.5_dp, 'late real keeps minus zero')
        call df%get('d', l, valid)
        call check(count(valid) == 1 .and. valid(n) .and. .not. l(n), 'late logical')
        call df%get('e', s)
        call check(s(1) == 'true' .and. s(n) == 'no', 'late string from logical')
        call df%get('f', i)
        call check(all(i(:n-1) == [(k, k = 1, n-1)]) .and. i(n) == 7, 'other columns unaffected')
        df = from_csv(text(:pos)//LF//'"1'//LF//'2",,,,,'//LF)
        call df%get('b', i, valid)
        call check(df%nrows == n .and. size(i) == n .and. count(valid) == n - 1, 'blank lines and quoted newlines')
        call write_csv(LF//LF//'"1"'//LF//LF//'2'//LF)
        df = read_csv(CSV_FILE, has_header=.false.)
        call delete_csv()
        call check(df%nrows == 3 .and. df%columns(1)%null_count == 1, 'blank lines before a file with one column')
    end subroutine

    subroutine test_csv_threads()
        !! Files big enough to be split between threads. Without OpenMP these still run,
        !! but on one thread
        integer, parameter :: n = 60000
        character(20), parameter :: styles(3) = [character(20) :: 'plain', 'quoted newlines', 'stray quotes']
        type(DataFrame) :: df
        character(:), allocatable :: text, s(:)
        character(30) :: notes(0:2)
        character(80) :: row
        character(200) :: msg, first_msg
        character(40) :: label
        real(dp), allocatable :: x(:)
        integer, allocatable :: i(:)
        logical, allocatable :: valid(:)
        integer :: k, pos, style, threads, before, stat

        before = 1
        !$ before = omp_get_max_threads()
        do style = 1, size(styles)
            select case (style)
            case (1); notes = [character(30) :: 'abc', 'defgh', '-']
            case (2); notes = [character(30) :: '"a,'//LF//'1,2,3,4'//LF//'"', 'b', '"say ""hi"""']
            case (3); notes = [character(30) :: '5" pipe', 'c', 'd']
            end select
            allocate(character(len=80*n) :: text)
            text(1:16) = 'id,x,code,gap,s'//LF
            pos = 16
            do k = 1, n
                ! gap is null for the first half, and code is only a string due to the last row
                write(row, '(i0,a,f0.3,a,i5.5,a)') k, ',', k / 8.0_dp, ',', k, ','
                if (mod(k, 7) == 0) write(row, '(i0,a,i5.5,a)') k, ',,', k, ','
                if (k == n) row = '60000,1,oops,'
                if (k > n / 2) row = trim(row)//'1'
                row = trim(row)//','//trim(notes(mod(k, 3)))//LF
                text(pos+1:pos+len_trim(row)) = trim(row)
                pos = pos + len_trim(row)
            end do
            call write_csv(text(:pos))
            do threads = 1, 7, 3
                !$ call omp_set_num_threads(threads)
                write(label, '(a,i0,a)') trim(styles(style))//', ', threads, ' threads'
                df = read_csv(CSV_FILE)
                call check(all(df%shape == [n, 5]), 'csv shape, '//label)
                if (df%nrows /= n) cycle
                call df%get('id', i)
                call check(all(i == [(k, k = 1, n)]), 'csv integers, '//label)
                call df%get('x', x, valid)
                call check(all(valid .eqv. [(mod(k, 7) /= 0, k = 1, n)]), 'csv nulls, '//label)
                call check(all(x == i / 8.0_dp .or. .not. valid .or. i == n), 'csv reals, '//label)
                call df%get('code', s)
                call check(s(1) == '00001' .and. s(30001) == '30001' .and. s(n) == 'oops', 'csv strings, '//label)
                call df%get('gap', i, valid)
                call check(all(valid .eqv. [(k > n / 2, k = 1, n)]) .and. sum(i) == n / 2, 'csv half null, '//label)
                call df%get('s', s)
                select case (style)
                case (1); call check(s(n) == 'abc' .and. s(n-1) == '-', 'csv last strings, '//label)
                case (2); call check(s(n) == 'a,'//LF//'1,2,3,4'//LF .and. s(n-1) == 'say "hi"', 'csv quotes, '//label)
                case (3); call check(s(n) == '5" pipe' .and. s(n-1) == 'd', 'csv stray quotes, '//label)
                end select
            end do
            ! Errors must give the right row, whichever block it's in
            text(pos+1:pos+4) = '1,2'//LF
            call write_csv(text(:pos+4))
            do threads = 1, 7, 3
                !$ call omp_set_num_threads(threads)
                df = read_csv(CSV_FILE, stat=stat, errmsg=msg)
                if (threads == 1) first_msg = msg
                call check(stat /= 0 .and. msg == first_msg .and. index(msg, 'row 60002 ') > 0, 'csv error row')
            end do
            deallocate(text)
        end do

        ! The first blocks are integers and the last one isn't
        allocate(character(len=20*n) :: text)
        text(1:4) = 'a,b'//LF
        pos = 4
        do k = 1, n
            write(row, '(i0,a)') k, ',-0'
            if (k == n) row = '0.5,0.5'
            row = trim(row)//LF
            text(pos+1:pos+len_trim(row)) = trim(row)
            pos = pos + len_trim(row)
        end do
        !$ call omp_set_num_threads(4)
        df = from_csv(text(:pos))
        call check(all(df%columns%dtype == DT_REAL64), 'csv blocks with different types')
        call df%get('a', x)
        call check(all(x(:n-1) == [(k, k = 1, n-1)]) .and. x(n) == 0.5_dp, 'csv integer blocks become real')
        call df%get('b', x)
        call check(all(sign(1.0_dp, x(:n-1)) < 0) .and. x(n) == 0.5_dp, 'csv minus zero in blocks')
        call delete_csv()
        !$ call omp_set_num_threads(before)
    end subroutine

    subroutine test_csv_real_columns()
        type(DataFrame) :: df
        character(200) :: msg
        integer :: stat
        real(dp), allocatable :: x(:)

        call write_csv('i,x,n'//LF//'1,2,'//LF//'3,NA,'//LF)
        df = read_csv(CSV_FILE, real_columns=['x', 'n'])
        call check(df%columns(1)%dtype == DT_INT64 .and. df%columns(2)%dtype == DT_REAL64, 'real_columns types')
        call check(df%columns(3)%dtype == DT_REAL64 .and. df%columns(3)%null_count == 2, 'real_columns all null')
        call df%get('x', x)
        call check(x(1) == 2 .and. ieee_is_nan(x(2)), 'real_columns values')
        df = read_csv(CSV_FILE, real_columns=['nope'], stat=stat, errmsg=msg)
        call check(stat /= 0 .and. index(msg, 'nope') > 0, 'real_columns missing column')
        df = read_csv(CSV_FILE, real_columns=['x'], string_columns=['x'], stat=stat, errmsg=msg)
        call check(stat /= 0 .and. index(msg, 'both') > 0, 'column in both lists')
        call write_csv('i,x'//LF//'1,2'//LF//'3,oops'//LF)
        df = read_csv(CSV_FILE, real_columns=['x'], stat=stat, errmsg=msg)
        call check(stat /= 0 .and. index(msg, 'row 3, column "x": "oops"') > 0, 'real_columns bad value')
        call write_csv('i,x'//LF)
        df = read_csv(CSV_FILE, real_columns=['x'])
        call check(df%nrows == 0 .and. df%columns(2)%dtype == DT_REAL64, 'real_columns with no rows')
        call delete_csv()
    end subroutine

    subroutine test_csv_digits()
        !! Reals should be the closest real64 to the text, as Fortran's own read gives
        character(30) :: numbers(22) = [character(30) :: '0.30000000000000004', &
            '-2.0409191213851825', '0.06390986785994632', '9007199254740993.0', '9007199254740993.00000001', &
            '123456789012345678e9', '1.23456789012345678e-9', '5.6843418860808015e-14', '1.7976931348623157e308', &
            '4.9406564584124654e-324', '0.1000000000000000055511151231', '999999999999999999.', '8.5e27', &
            '9007199254740992.99999999999999', '100000000000000016777215.', '1125899906842624.125', &
            '1.2345678901234567e-300', '-7.2057594037927945e16', '123456789012345678e290', '9.5367431640625001e-7', &
            '0.000000000000000000e50', '2.2250738585072011e-308']
        type(DataFrame) :: df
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
            call check(x(i) == want, 'csv digits '//trim(numbers(i)))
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
        call check(all(x == random), 'csv 17 digits')
    end subroutine

    subroutine test_csv_options()
        type(DataFrame) :: df
        character(:), allocatable :: s(:)

        call write_csv('id;x'//LF//'007;-999'//LF//'010;2'//LF)
        df = read_csv(CSV_FILE, delimiter=';', null_values=['-999'], string_columns=['id'])
        call df%get('id', s)
        call check(s(1) == '007', 'string_columns keeps leading zeros')
        call check(df%columns(2)%null_count == 1, 'null_values')
        call write_csv('1,2'//LF//'3,4'//LF)
        df = read_csv(CSV_FILE, has_header=.false.)
        call check(df%nrows == 2 .and. df%column_index('column_2') == 2, 'no header')
        call delete_csv()
    end subroutine

    subroutine test_csv_errors()
        call expect_error('a,b'//LF//'1,2'//LF//'3'//LF, 'row 3 has a different', 'ragged row')
        call expect_error('a'//LF//'"x'//LF, 'unclosed quote', 'unclosed quote')
        call expect_error('a'//LF//'"x"y'//LF, 'after a closing quote', 'text after quote')
        call expect_error('a,a'//LF//'1,2'//LF, 'more than one column', 'duplicate header')
        call expect_error('', 'empty', 'empty file')
        block
            type(DataFrame) :: df
            integer :: stat
            df = read_csv('does_not_exist.csv', stat=stat)
            call check(stat /= 0, 'missing file')
        end block
    end subroutine

    subroutine expect_error(text, expected, what)
        character(*), intent(in) :: text, expected, what
        type(DataFrame) :: df
        integer :: stat
        character(200) :: msg
        call write_csv(text)
        df = read_csv(CSV_FILE, stat=stat, errmsg=msg)
        call delete_csv()
        call check(stat /= 0, what)
        if (stat /= 0) call check(index(msg, expected) > 0, what//' message: '//trim(msg))
    end subroutine

    subroutine test_sort()
        type(DataFrame) :: df
        real(dp) :: nan
        integer :: stat, i

        df = example()
        call check(same(ids(df%sort('river')), [3, 1, 2, 4]), 'sort strings')
        call check(same(ids(df%sort('id', descending=.true.)), [4, 3, 2, 1]), 'sort descending')
        call check(same(ids(df%sort('flow')), [1, 2, 4, 3]), 'nulls last')
        call check(same(ids(df%sort('flow', descending=.true.)), [4, 2, 1, 3]), 'nulls last, descending')
        call check(same(ids(df%sort('tidal')), [2, 1, 3, 4]), 'sort logicals')
        call check(same(ids(df%sort('river,id')), [3, 1, 2, 4]), 'sort by a comma-separated list')
        call check(same(ids(df%sort(['river', 'id   '], descending=[.false., .true.])), [3, 1, 4, 2]), &
                   'mixed directions')
        call check(same(ids(df%sort('river', descending=.true.)), [2, 4, 1, 3]), 'descending is stable')

        nan = 0
        nan = nan / nan
        df = DataFrame([column_t([(i, i=1,7)], 'id'), &
                        column_t([nan, 1.0_dp, -huge(1.0_dp), -0.0_dp, 0.0_dp, -1e-300_dp, huge(1.0_dp)], 'x'), &
                        column_t([huge(1_int64), -huge(1_int64)-1, 0_int64, -1_int64, 1_int64, 2_int64, 3_int64], 'k')])
        call check(same(ids(df%sort('x')), [3, 6, 4, 5, 2, 7, 1]), 'sort reals, with NaN and -0')
        call check(same(ids(df%sort('k')), [2, 4, 3, 5, 6, 7, 1]), 'sort extreme integers')

        df = DataFrame([column_t([(i, i=1,6)], 'id'), column_t( &
            ['abcdefghZ', 'abcdefgh ', 'abcdefghA', 'abc      ', '         ', char(200)//'        '], 's')])
        call check(same(ids(df%sort('s')), [5, 4, 2, 3, 1, 6]), 'strings with a long common prefix')

        df = df%filter(col('id') > 100)
        df = df%sort('id')
        call check(df%nrows == 0, 'sort an empty dataframe')
        df = example()
        df = df%sort('nope', stat=stat);                             call check(stat /= 0, 'sort by missing column')
        df = example()
        df = df%sort(['id'], descending=[.true., .true.], stat=stat); call check(stat /= 0, 'wrong size descending')
    end subroutine

    subroutine test_sort_large()
        !! Random data with repeats, checking order and stability
        integer, parameter :: n = 20000
        type(DataFrame) :: df
        real(dp) :: u(n)
        integer, allocatable :: k(:), id(:)
        real(dp), allocatable :: x(:)
        character(:), allocatable :: s(:)
        character(12) :: text(n)
        logical :: ok
        integer :: i

        call random_number(u)
        do i = 1, n
            write(text(i), '(a,i0)') repeat('q', 1 + mod(i, 7)), int(u(i)*1000)
        end do
        df = DataFrame([column_t([(i, i=1,n)], 'id'), column_t(int(u*500) - 250, 'k'), &
                        column_t(sin(1e4_dp*u), 'x'), column_t(text, 's')])
        df = df%sort('k,x')
        call df%get('k', k); call df%get('x', x)
        ok = all(k(2:) > k(:n-1) .or. (k(2:) == k(:n-1) .and. x(2:) >= x(:n-1)))
        call check(ok, 'sort 20000 rows by two keys')
        df = df%sort('id')
        call check(same(ids(df), [(i, i=1,n)]), 'sort back again')
        df = df%sort('s')
        call df%get('s', s); call df%get('id', id)
        call check(all(s(2:) > s(:n-1) .or. (s(2:) == s(:n-1) .and. id(2:) > id(:n-1))), 'sort 20000 strings')
        call check(all(s == text(id)), 'columns stay together')
    end subroutine

    subroutine test_group_by()
        type(DataFrame) :: df, g
        integer(int64), allocatable :: n(:)
        integer, allocatable :: i4(:)
        real(dp), allocatable :: x(:)
        character(:), allocatable :: s(:)

        df = DataFrame([column_t(['b', 'a', 'b', 'a', 'b'], 'key'), column_t([1, 2, 3, 4, 6], 'i'), &
                        column_t([1.0_dp, 5.0_dp, 2.0_dp, 9.0_dp, 6.0_dp], 'x'), &
                        column_t(['p', 'q', 'o', 'z', 'r'], 's'), &
                        column_t([.true., .true., .false., .true., .true.], 'l')])
        g = df%group_by('key', [sum(col('i')), mean(col('x')), min(col('i')), max(col('s')), &
                                count(col('x')), std(col('x')), var(col('x')), median(col('x')), &
                                first_value(col('i')), last_value(col('s')), row_count(), &
                                mean(col('l')), min(col('x')), max(col('l'))])
        call check(all(g%shape == [2, 15]), 'group_by shape')
        call g%get('key', s);       call check(s(1) == 'b' .and. s(2) == 'a', 'groups in order of appearance')
        call g%get('i_sum', n);     call check(all(n == [10, 6]), 'sum')
        call g%get('x_mean', x);    call check(all(x == [3.0_dp, 7.0_dp]), 'mean')
        call g%get('i_min', i4);    call check(all(i4 == [1, 2]), 'min')
        call check(g%columns(4)%dtype == DT_INT32, 'min keeps the type')
        call g%get('s_max', s);     call check(s(1) == 'r' .and. s(2) == 'z', 'max of strings')
        call g%get('x_count', n);   call check(all(n == [3, 2]), 'count')
        call g%get('x_var', x);     call check(all(abs(x - [7, 8]) < 1e-12_dp), 'var')
        call g%get('x_std', x);     call check(all(abs(x**2 - [7, 8]) < 1e-12_dp), 'std')
        call g%get('x_median', x);  call check(all(x == [2.0_dp, 7.0_dp]), 'median, odd and even')
        call g%get('i_first_value', i4);  call check(all(i4 == [1, 2]), 'first')
        call g%get('s_last_value', s);    call check(s(1) == 'r' .and. s(2) == 'z', 'last')
        call g%get('row_count', n); call check(all(n == [3, 2]), 'row_count')
        call g%get('l_mean', x);    call check(abs(x(1) - 2/3.0_dp) < 1e-12_dp .and. x(2) == 1, 'mean of logicals')
        call g%get('x_min', x);     call check(all(x == [1.0_dp, 5.0_dp]), 'min of reals')

        g = df%group_by('key', [sum(col('i') * col('x')) .as. 'load', max(-col('i')) .as. 'm'])
        call g%get('load', x); call check(all(x == [43.0_dp, 46.0_dp]), 'aggregate an expression')
        call g%get('m', n);    call check(all(n == [-1, -2]), 'max of an expression')
        g = df%group_by('key,l', [row_count()])
        call g%get('row_count', n); call check(all(n == [2, 2, 1]), 'group by two keys')
        g = df%group_by(['key', 'l  '], [row_count() .as. 'n'])
        call g%get('n', n); call check(all(n == [2, 2, 1]), 'group by an array of keys')
        df = df%filter(col('i') > 100)
        g = df%group_by('key', [mean(col('x'))])
        call check(all(g%shape == [0, 2]), 'group an empty dataframe')

        ! The intrinsics must still work alongside ours
        call check(sum([1, 2, 3]) == 6 .and. max(1, 2) == 2 .and. min(1.0, 2.0, 3.0) == 1.0 &
                   .and. count([.true., .false.]) == 1, 'intrinsic sum, max, min and count')
    end subroutine

    subroutine test_group_by_nulls()
        type(DataFrame) :: df, g
        real(dp) :: nan
        real(dp), allocatable :: x(:)
        integer(int64), allocatable :: n(:)
        logical, allocatable :: valid(:)
        character(:), allocatable :: s(:)
        logical, parameter :: T = .true., F = .false.

        ! Key 1 has 10 and a null, key null has 20 and 30, and key 2 has only a null
        df = DataFrame([column_t([1, 0, 1, 0, 2], 'k', valid=[T, F, T, F, T]), &
                        column_t([10.0_dp, 20.0_dp, 0.0_dp, 30.0_dp, 0.0_dp], 'x', valid=[T, T, F, T, F]), &
                        column_t(['a', 'c', ' ', 'b', ' '], 's', valid=[T, T, F, T, F])])
        g = df%group_by('k', [mean(col('x')), sum(col('x')), count(col('x')), row_count(), min(col('s')), &
                              std(col('x')), median(col('x')), last_value(col('x')), min(col('x'))])
        call check(g%nrows == 3 .and. .not. g%columns(1)%is_valid(2), 'null is a group')
        call g%get('x_mean', x, valid=valid)
        call check(all(x(1:2) == [10, 25]) .and. all(valid .eqv. [T, T, F]), 'mean with nulls')
        call g%get('x_sum', x);     call check(all(x == [10, 50, 0]), 'sum with nulls')
        call g%get('x_count', n);   call check(all(n == [1, 2, 0]), 'count with nulls')
        call g%get('row_count', n); call check(all(n == [2, 2, 1]), 'row_count with nulls')
        call g%get('s_min', s, valid=valid)
        call check(s(1) == 'a' .and. s(2) == 'b' .and. all(valid .eqv. [T, T, F]), 'min of strings with nulls')
        call check(all(g%columns(6)%offsets == [0, 1, 2, 2]), 'null strings are empty')
        call g%get('x_std', x, valid=valid);    call check(all(valid .eqv. [F, T, F]), 'std needs two values')
        call g%get('x_median', x, valid=valid)
        call check(all(x(1:2) == [10, 25]) .and. .not. valid(3), 'median with nulls')
        call g%get('x_last_value', x, valid=valid);   call check(all(valid .eqv. [F, T, F]), 'last keeps nulls')
        call g%get('x_min', x, valid=valid)
        call check(all(x(1:2) == [10, 20]) .and. .not. valid(3), 'min with nulls')

        nan = 0
        nan = nan / nan
        df = DataFrame([column_t([nan, 0.0_dp, nan, -0.0_dp], 'k'), column_t([nan, 1.0_dp, 2.0_dp, nan], 'x')])
        g = df%group_by('k', [min(col('x')), median(col('x')), max(col('x'))])
        call check(g%nrows == 2, 'NaNs are one group, as are 0 and -0')
        call g%get('x_min', x);    call check(all(x == [2, 1]), 'min ignores NaN')
        call g%get('x_max', x);    call check(all(x == [2, 1]), 'max ignores NaN')
        call g%get('x_median', x); call check(all(ieee_is_nan(x)), 'median with NaN')
    end subroutine

    subroutine test_group_by_large()
        !! Enough groups for the hash tables to grow
        integer, parameter :: n = 30000, ng = 10000
        type(DataFrame) :: df, g
        character(12) :: text(n)
        integer(int64) :: k(n)
        integer(int64), allocatable :: total(:), key(:)
        integer :: i
        do i = 1, n
            k(i) = (mod(i - 1, ng) - ng/2) * 1234567890123_int64
            write(text(i), '(a,i0)') 'site', mod(i - 1, ng)
        end do
        df = DataFrame([column_t(k, 'k'), column_t(text, 's'), column_t([(i, i=1,n)], 'i')])
        g = df%group_by('k', [sum(col('i'))])
        call g%get('i_sum', total); call g%get('k', key)
        call check(g%nrows == ng, 'number of integer groups')
        if (g%nrows == ng) call check(all(total == [(3_int64*i + 3*ng, i=1,ng)]) .and. all(key == k(:ng)), 'integer groups')
        g = df%group_by('s', [sum(col('i'))])
        call g%get('i_sum', total)
        call check(g%nrows == ng, 'number of string groups')
        if (g%nrows == ng) call check(all(total == [(3_int64*i + 3*ng, i=1,ng)]), 'string groups')
        g = df%group_by('s,k', [sum(col('i'))])
        call check(g%nrows == ng, 'groups of both')
    end subroutine

    subroutine test_group_by_errors()
        type(DataFrame) :: df, g
        integer :: stat
        character(200) :: msg
        df = example()
        g = df%group_by('nope', [row_count()], stat, msg);       call check(stat /= 0, 'missing key')
        g = df%group_by('id', [mean(col('nope'))], stat, msg);   call check(stat /= 0, 'aggregate missing column')
        g = df%group_by('id', [mean(col('river'))], stat, msg);  call check(stat /= 0, 'mean of strings')
        g = df%group_by('id', [col('flow')], stat, msg);         call check(stat /= 0, 'not an aggregate')
        g = df%group_by('id', [mean(sum(col('flow')))], stat, msg); call check(stat /= 0, 'nested aggregates')
        g = df%group_by('id', [mean(col('flow')), mean(col('flow'))], stat, msg)
        call check(stat /= 0 .and. index(msg, 'flow_mean') > 0, 'duplicate result names')
        g = df%filter(mean(col('flow')) > 1, stat, msg);         call check(stat /= 0, 'aggregate in filter')
    end subroutine

    subroutine test_threads()
        !! filter, sort and group_by must give exactly the same with any number of threads.
        !! The numbers of distinct values are chosen to use each method of grouping
        integer, parameter :: n = 200000, distinct(3) = [3, 1000, 150000]
        type(DataFrame) :: df, one(6), many(6)
        integer, allocatable :: id(:), key(:), total(:)
        real(dp), allocatable :: x(:)
        logical, allocatable :: valid(:)
        character(10), allocatable :: s(:)
        character(40) :: label
        integer :: i, j, k, before, threads

        before = 1
        !$ before = omp_get_max_threads()
        id = [(i, i = 1, n)]
        allocate(key(n), x(n), s(n))
        do k = 1, size(distinct)
            do i = 1, n
                key(i) = int(mod(i * 7919_int64, int(distinct(k), int64)))
                x(i) = sin(real(i, dp)) * 1000
                write(s(i), '(a,i0)') 'k', key(i)
            end do
            valid = mod(id, 11) /= 0
            df = DataFrame([column_t(id, 'id'), column_t(key, 'key'), column_t(x, 'x', valid=valid), &
                            column_t(s, 's', valid=mod(id, 13) /= 0)])
            do threads = 1, 9, 2
                !$ call omp_set_num_threads(threads)
                many(1) = df%filter(col('x') * 2 > 1 .or. col('s') == 'k1')
                many(2) = df%sort('x')
                many(3) = df%sort('s,x', descending=.true.)
                many(4) = df%group_by('key', [sum(col('x')), std(col('x')), median(col('x')), last_value(col('s')), &
                                              min(col('s')), max(col('x')), row_count()])
                many(5) = df%group_by('s', [mean(col('x') * 2) .as. 'm', first_value(col('id')), count(col('x'))])
                many(6) = df%group_by('key,s', [sum(col('id')), var(col('x'))])
                if (threads == 1) one = many
                do j = 1, size(many)
                    write(label, '(i0,a,i0,a,i0,a)') distinct(k), ' values, ', threads, ' threads, result ', j
                    call check(identical(one(j), many(j)), trim(label))
                end do
            end do
            ! And that it's right
            call many(1)%get('id', total)
            call check(same(total, pack(id, (x * 2 > 1 .and. valid) .or. (key == 1 .and. mod(id, 13) /= 0))), &
                       'filter with threads')
            call many(2)%get('id', total)
            i = count(valid)
            call check(all(x(total(2:i)) >= x(total(:i-1))) .and. all(total(i+2:) > total(i+1:n-1)), 'sort with threads')
            call many(4)%get('key', total)
            call check(all(total(:3) == key(:3)) .and. size(total) == distinct(k), 'group order with threads')
        end do
        !$ call omp_set_num_threads(before)
    end subroutine

    logical function identical(a, b)
        !! Do two dataframes have exactly the same data?
        type(DataFrame), intent(in) :: a, b
        integer :: j
        identical = a%ncols == b%ncols .and. a%nrows == b%nrows
        if (.not. identical) return
        do j = 1, a%ncols
            associate (p => a%columns(j), q => b%columns(j))
                identical = identical .and. p%dtype == q%dtype .and. p%name == q%name .and. p%null_count == q%null_count
                if (.not. identical) return
                if (allocated(p%i32)) identical = all(p%i32 == q%i32)
                if (allocated(p%i64)) identical = all(p%i64 == q%i64)
                if (allocated(p%r64)) identical = all(p%r64 == q%r64)
                if (allocated(p%offsets)) identical = all(p%offsets == q%offsets) .and. p%chars == q%chars
                if (allocated(p%validity) .and. identical) identical = all(p%validity == q%validity)
            end associate
            if (.not. identical) return
        end do
    end function

    subroutine test_view()
        type(DataFrame), target :: df
        real(dp), pointer :: x(:)
        integer, pointer :: i(:)
        integer(int64), pointer :: i8(:)
        logical, pointer :: l(:)
        logical, allocatable :: valid(:)
        real(dp), allocatable :: copy(:)
        integer :: stat

        df = example()
        call df%view('id', i)
        call check(same(i, [1, 2, 3, 4]), 'view integers')
        call check(associated(i, df%columns(1)%i32), 'view does not copy')
        call df%view('flow', x, valid=valid)
        call check(.not. valid(3) .and. count(valid) == 3, 'view with nulls')
        x = x * 2
        call df%get('flow', copy)
        call check(copy(4) == 7.0_dp .and. ieee_is_nan(copy(3)), 'write through a view')
        call df%view('tidal', l);             call check(count(l) == 3, 'view logicals')
        call df%view('flow', x, stat=stat);   call check(stat /= 0 .and. .not. associated(x), 'view nulls without valid')
        call df%view('id', i8, stat=stat);    call check(stat /= 0 .and. .not. associated(i8), 'view as wrong type')
        call df%view('nope', i, stat=stat);   call check(stat /= 0, 'view missing column')
    end subroutine

    subroutine test_print()
        type(DataFrame) :: df
        df = example()
        print *, df
        print *, df%columns(2)
    end subroutine

end program

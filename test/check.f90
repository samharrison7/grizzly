program test
    use, intrinsic :: iso_fortran_env, only: int8, int32, int64, sp => real32, dp => real64
    use, intrinsic :: ieee_arithmetic, only: ieee_is_nan, ieee_is_finite
    use grizzly
    implicit none

    character(*), parameter :: LF = achar(10), CRLF = achar(13)//achar(10)
    character(*), parameter :: CSV_FILE = 'grizzly_test.csv'
    integer :: nfailed = 0, npassed = 0

    call test_columns()
    call test_get()
    call test_get_errors()
    call test_filter()
    call test_filter_nulls()
    call test_filter_errors()
    call test_dataframe_errors()
    call test_csv_types()
    call test_csv_syntax()
    call test_csv_numbers()
    call test_csv_options()
    call test_csv_errors()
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

    subroutine test_print()
        type(DataFrame) :: df
        df = example()
        print *, df
        print *, df%columns(2)
    end subroutine

end program

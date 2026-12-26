module suite_columns
    !! Columns, and dataframes made from them
    use, intrinsic :: iso_fortran_env, only: int8, int32, int64, sp => real32, dp => real64
    use, intrinsic :: ieee_arithmetic, only: ieee_is_nan
    use testdrive, only: error_type, new_unittest, unittest_type
    use grizzly
    use helpers, only: check, example, same
    implicit none
    private
    public :: collect_columns

  contains

    subroutine collect_columns(tests)
        !! List the tests in this suite
        type(unittest_type), allocatable, intent(out) :: tests(:)
        tests = [ &
            new_unittest('columns', test_columns), &
            new_unittest('get', test_get), &
            new_unittest('get_errors', test_get_errors), &
            new_unittest('view', test_view), &
            new_unittest('print', test_print), &
            new_unittest('dataframe_errors', test_dataframe_errors)]
    end subroutine

    subroutine test_columns(error)
        !! The buffers should be exactly as Arrow specifies
        type(error_type), allocatable, intent(out) :: error
        type(column_t) :: c, t
        integer :: i

        c = column_t(['a  ', 'bcd', '   ', 'ef '], 'x', valid=[.true., .true., .true., .false.])
        call check(error, all(c%offsets == [0, 1, 4, 4, 4]), 'string offsets')
        call check(error, c%chars == 'abcd' .and. len(c%chars) == 4, 'string bytes')
        call check(error, size(c%validity) == 1 .and. c%validity(1) == 7_int8, 'validity bits')
        call check(error, c%null_count == 1, 'null count')
        call check(error, .not. allocated(c%i32) .and. .not. allocated(c%r64), 'only one storage allocated')

        c = column_t([(i, i=1,10)], 'x', valid=[(mod(i, 9) /= 0, i=1,10)])
        call check(error, c%validity(1) == -1_int8 .and. c%validity(2) == 2_int8, 'validity across bytes')
        c = column_t([1, 2], 'x', valid=[.true., .true.])
        call check(error, .not. allocated(c%validity), 'no bitmap without nulls')

        c = column_t(['a  ', 'bcd', '   ', 'ef '], 'x', valid=[.true., .true., .true., .false.])
        t = c%take([4, 2, 2])
        call check(error, t%chars == 'bcdbcd' .and. all(t%offsets == [0, 0, 3, 6]), 'take strings')
        call check(error, .not. t%is_valid(1) .and. t%is_valid(2), 'take nulls')
        t = c%take([integer ::])
        call check(error, t%nrows == 0 .and. len(t%chars) == 0, 'take nothing')
    end subroutine

    subroutine test_get(error)
        type(error_type), allocatable, intent(out) :: error
        type(DataFrame) :: df
        integer(int32), allocatable :: i4(:)
        integer(int64), allocatable :: i8(:)
        real(sp), allocatable :: r4(:)
        real(dp), allocatable :: r8(:)
        logical, allocatable :: l(:), valid(:)
        character(:), allocatable :: s(:)

        df = example()
        call check(error, all(df%shape == [4, 4]), 'shape')
        call check(error, df%columns(3)%name == 'river', 'column order is kept')
        call df%get('id', i4);    call check(error, all(i4 == [1, 2, 3, 4]), 'get int32')
        call df%get('id', i8);    call check(error, all(i8 == [1, 2, 3, 4]), 'get int32 as int64')
        call df%get('id', r8);    call check(error, all(r8 == [1, 2, 3, 4]), 'get int32 as real64')
        call df%get('tidal', l);  call check(error, all(l .eqv. [.true., .false., .true., .true.]), 'get logical')
        call df%get('river', s);  call check(error, len(s) == 6 .and. s(2) == 'Wye', 'get strings')
        call df%get('flow', r8);  call check(error, r8(1) == 0.5_dp .and. ieee_is_nan(r8(3)), 'null real is NaN')
        call df%get('flow', r4, valid=valid)
        call check(error, r4(4) == 3.5 .and. .not. valid(3) .and. count(valid) == 3, &
                   'get real64 as real32, with valid')

        df = DataFrame([column_t([1, 2], 'a', valid=[.false., .true.])])
        call df%get('a', i4, valid=valid)
        call check(error, i4(1) == 0 .and. .not. valid(1) .and. valid(2), 'null integers with valid')
    end subroutine

    subroutine test_get_errors(error)
        type(error_type), allocatable, intent(out) :: error
        type(DataFrame) :: df
        integer, allocatable :: i4(:)
        real(sp), allocatable :: r4(:)
        character(:), allocatable :: s(:)
        character(200) :: msg
        integer :: stat

        df = DataFrame([column_t([huge(1_int64), 1_int64], 'big'), column_t([1e300_dp, 0.0_dp], 'huge'), &
                        column_t([1, 2], 'gap', valid=[.true., .false.])])
        call df%get('nope', i4, stat=stat, errmsg=msg)
        call check(error, stat /= 0 .and. msg == 'no column called "nope"', 'missing column')
        call df%get('big', i4, stat=stat);  call check(error, stat /= 0 .and. .not. allocated(i4), 'int32 overflow')
        call df%get('huge', r4, stat=stat); call check(error, stat /= 0, 'real32 overflow')
        call df%get('huge', i4, stat=stat); call check(error, stat /= 0, 'real as integer')
        call df%get('big', s, stat=stat);   call check(error, stat /= 0, 'integer as string')
        call df%get('gap', i4, stat=stat);  call check(error, stat /= 0, 'null integers without valid')
        call df%get('gap', r4, stat=stat);  call check(error, stat == 0, 'stat is reset')
    end subroutine

    subroutine test_view(error)
        type(error_type), allocatable, intent(out) :: error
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
        call check(error, same(i, [1, 2, 3, 4]), 'view integers')
        call check(error, associated(i, df%columns(1)%i32), 'view does not copy')
        call df%view('flow', x, valid=valid)
        call check(error, .not. valid(3) .and. count(valid) == 3, 'view with nulls')
        x = x * 2
        call df%get('flow', copy)
        call check(error, copy(4) == 7.0_dp .and. ieee_is_nan(copy(3)), 'write through a view')
        call df%view('tidal', l);             call check(error, count(l) == 3, 'view logicals')
        call df%view('flow', x, stat=stat)
        call check(error, stat /= 0 .and. .not. associated(x), 'view nulls without valid')
        call df%view('id', i8, stat=stat)
        call check(error, stat /= 0 .and. .not. associated(i8), 'view as wrong type')
        call df%view('nope', i, stat=stat);   call check(error, stat /= 0, 'view missing column')
    end subroutine

    subroutine test_print(error)
        type(error_type), allocatable, intent(out) :: error
        type(DataFrame) :: df
        df = example()
        print *, df
        print *, df%columns(2)
    end subroutine

    subroutine test_dataframe_errors(error)
        type(error_type), allocatable, intent(out) :: error
        type(DataFrame) :: df
        integer :: stat
        df = DataFrame([column_t([1, 2], 'a'), column_t([1, 2, 3], 'b')], stat)
        call check(error, stat /= 0, 'columns of different lengths')
        df = DataFrame([column_t([1, 2], 'a'), column_t([1, 2], 'a')], stat)
        call check(error, stat /= 0, 'duplicate names')
        df = DataFrame([column_t ::], stat)
        call check(error, stat /= 0, 'no columns')
    end subroutine

end module

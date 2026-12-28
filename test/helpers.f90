module helpers
    !! Shared by the test suites
    use, intrinsic :: iso_fortran_env, only: dp => real64
    use testdrive, only: error_type, test_failed
    use grizzly
    implicit none
    private

    public :: check, identical, example, ids, same, from_csv, write_csv, delete_csv

    character(*), parameter, public :: LF = achar(10), CRLF = achar(13)//achar(10)
    character(*), parameter, public :: CSV_FILE = 'grizzly_test.csv'

  contains

    subroutine check(error, ok, what)
        !! Use this rather than test-drive's own check, which forgets any earlier failures
        !! unless the test returns after each one
        type(error_type), allocatable, intent(inout) :: error
        logical, intent(in) :: ok
        character(*), intent(in) :: what
        if (ok) return
        if (allocated(error)) then
            error%message = error%message//LF//'           '//what
        else
            call test_failed(error, what)
        end if
    end subroutine

    function example() result(df)
        type(dataframe_t) :: df
        df = dataframe_t([ &
            column_t([1, 2, 3, 4], 'id'), &
            column_t([0.5_dp, 1.5_dp, 2.5_dp, 3.5_dp], 'flow', valid=[.true., .true., .false., .true.]), &
            column_t(['Thames', 'Wye   ', 'Severn', 'Wye   '], 'river'), &
            column_t([.true., .false., .true., .true.], 'tidal')])
    end function

    function ids(df) result(x)
        type(dataframe_t), intent(in) :: df
        integer, allocatable :: x(:)
        call df%get('id', x)
    end function

    logical function identical(a, b)
        !! Do two dataframes have exactly the same data?
        type(dataframe_t), intent(in) :: a, b
        integer :: j
        identical = a%ncols == b%ncols .and. a%nrows == b%nrows
        if (.not. identical) return
        do j = 1, a%ncols
            associate (p => a%columns(j), q => b%columns(j))
                identical = identical .and. p%dtype == q%dtype .and. p%name == q%name .and. p%null_count == q%null_count
                if (.not. identical) return
                if (allocated(p%i32)) identical = all(p%i32 == q%i32)
                if (allocated(p%i64)) identical = all(p%i64 == q%i64)
                if (allocated(p%r32)) identical = all(p%r32 == q%r32)
                if (allocated(p%bool)) identical = all(p%bool .eqv. q%bool)
                if (allocated(p%r64)) identical = all(p%r64 == q%r64 .or. (p%r64 /= p%r64 .and. q%r64 /= q%r64))
                if (allocated(p%offsets)) identical = all(p%offsets == q%offsets) .and. p%chars == q%chars
                if (allocated(p%validity) .and. identical) identical = all(p%validity == q%validity)
            end associate
            if (.not. identical) return
        end do
    end function

    logical function same(x, y)
        integer, intent(in) :: x(:), y(:)
        same = size(x) == size(y)
        if (same) same = all(x == y)
    end function

    function from_csv(text) result(df)
        character(*), intent(in) :: text
        type(dataframe_t) :: df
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

end module

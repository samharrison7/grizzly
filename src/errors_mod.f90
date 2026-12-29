module errors_mod
    !! Error handling shared by the whole library. Every public procedure that can fail
    !! takes optional `stat` and `errmsg`. If `stat` is absent, a failure stops the program.
    !! In a notebook, it only stops the cell.
    use, intrinsic :: iso_fortran_env, only: error_unit
    use notebook_mod, only: IN_NOTEBOOK, end_cell
    implicit none
    private
    public :: raise, clear_error, stop_with

  contains

    subroutine clear_error(stat)
        !! Set stat to zero, if present
        integer, intent(out), optional :: stat
        if (present(stat)) stat = 0
    end subroutine

    subroutine raise(msg, stat, errmsg)
        !! Report an error to the caller through `stat` and `errmsg`, or stop
        character(*), intent(in) :: msg
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg

        if (.not. present(stat)) then
            call stop_with(msg)
        else
            stat = 1
            if (present(errmsg)) errmsg = msg
        end if
    end subroutine

    subroutine stop_with(msg)
        !! Stop with an error, for procedures that don't have `stat`
        character(*), intent(in) :: msg
        if (IN_NOTEBOOK) then
            write(error_unit, '(a)') 'grizzly: '//msg
            call end_cell()
        end if
        error stop 'grizzly: '//msg
    end subroutine

end module

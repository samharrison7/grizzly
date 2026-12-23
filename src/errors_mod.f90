module errors_mod
    !! Error handling shared by the whole library. Every public procedure that can fail
    !! takes optional `stat` and `errmsg`. If `stat` is absent, a failure stops the program.
    implicit none
    private
    public :: raise, clear_error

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

        if (.not. present(stat)) error stop 'grizzly: '//msg
        stat = 1
        if (present(errmsg)) errmsg = msg
    end subroutine

end module

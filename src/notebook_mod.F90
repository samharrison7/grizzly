module notebook_mod
    !! What's different in a Jupyter notebook, where LFortran runs Grizzly a cell at a time.
    !!
    !! recipe/build_notebook.sh defines GRIZZLY_NOTEBOOK when it builds Grizzly. Otherwise
    !! IN_NOTEBOOK is false and none of this is used, so it works with any compiler. It's a .F90
    !! file so that it's preprocessed, as only LFortran has these functions.
    implicit none
    private

    public :: IN_NOTEBOOK, end_cell, show_html

#ifdef GRIZZLY_NOTEBOOK
    logical, parameter :: IN_NOTEBOOK = .true.

    interface
        ! These are in LFortran 0.71's lfortran_intrinsics.h
        subroutine lcompilers_error_exit() bind(C, name='_lcompilers_error_exit')
        end subroutine
        subroutine lfortran_display_data(mime_type, data) bind(C, name='lfortran_display_data')
            use, intrinsic :: iso_c_binding, only: c_char
            character(kind=c_char), intent(in) :: mime_type(*), data(*)
        end subroutine
    end interface
#else
    logical, parameter :: IN_NOTEBOOK = .false.
#endif

  contains

    subroutine end_cell()
        !! Stop running this cell, after an error. Unlike with `error stop`, the notebook
        !! keeps its variables. This only returns if it isn't in a notebook
#ifdef GRIZZLY_NOTEBOOK
        call lcompilers_error_exit()
#endif
    end subroutine

    subroutine show_html(html)
        !! Add HTML to the cell's output
        character(*), intent(in) :: html
#ifdef GRIZZLY_NOTEBOOK
        call lfortran_display_data('text/html'//achar(0), html//achar(0))
#else
        if (len(html) < 0) return       ! So that it's used
#endif
    end subroutine

end module

module omp_lib
    !! The parts of OpenMP's module that Grizzly and its tests use, for tools/pixi_flang.sh, as conda-forge's
    !! packages for Flang have the library but not the module
    implicit none
    interface
        integer function omp_get_max_threads()
        end function

        logical function omp_in_parallel()
        end function

        subroutine omp_set_num_threads(n)
            integer, intent(in) :: n
        end subroutine
    end interface
end module

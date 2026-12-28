module parallel_mod
    !! Decide how to share rows between threads. Without OpenMP there's always one thread.
    !!
    !! Results must never depend on the number of threads. Also, don't call functions that
    !! return an allocatable character in a parallel region: gfortran keeps the length in a
    !! variable that all of the threads share. It does the same with any local variable that's a
    !! column_t or dataframe_t, including pointers and names from associate, because those types
    !! have their own write(formatted) (GCC bug 125059, fixed in 15.3 and 16.2). Arguments are
    !! fine, so pass them to a procedure instead.
    !!
    !! Use schedule(static, 1) rather than schedule(dynamic). The OpenMP library that ifx and
    !! Flang use has a bug: inside another dynamic loop that isn't running in parallel, a dynamic
    !! loop can skip some of its iterations. Flang 20 can't cope with larger chunks either.
    use, intrinsic :: iso_fortran_env, only: int64
    !$ use omp_lib, only: omp_get_max_threads, omp_in_parallel
    implicit none
    private

    public :: threads_for, threads_for_blocks, block_start

    integer, parameter :: MIN_ROWS = 50000      !! Starting threads isn't worth it for fewer

  contains

    integer function threads_for(n)
        !! How many threads to use for n rows
        integer, intent(in) :: n
        threads_for = 1
        !$ if (n >= MIN_ROWS .and. .not. omp_in_parallel()) threads_for = omp_get_max_threads()
    end function

    integer function threads_for_blocks(n)
        !! How many threads to use for n blocks of work that are each big enough for one
        integer, intent(in) :: n
        threads_for_blocks = 1
        !$ if (n > 1 .and. .not. omp_in_parallel()) threads_for_blocks = min(n, omp_get_max_threads())
    end function

    pure integer function block_start(n, nblocks, k)
        !! The first row in block k, when n rows are split into nblocks. Block k ends at
        !! block_start(n, nblocks, k+1) - 1
        integer, intent(in) :: n, nblocks, k
        block_start = int(int(n, int64) * (k - 1) / nblocks) + 1
    end function

end module

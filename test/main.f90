program main
    !! Run the tests. To run some of them: `fpm test -- suite` or `fpm test -- suite test`
    use, intrinsic :: iso_fortran_env, only: error_unit
    use testdrive, only: get_argument, new_testsuite, run_selected, run_testsuite, select_suite, testsuite_type
    use suite_columns, only: collect_columns
    use suite_expressions, only: collect_expressions
    use suite_csv, only: collect_csv
    use suite_datetime, only: collect_datetime
    use suite_sorting, only: collect_sorting
    use suite_grouping, only: collect_grouping
    use suite_joining, only: collect_joining
    use suite_lazy, only: collect_lazy
    use suite_threads, only: collect_threads
    implicit none
    type(testsuite_type), allocatable :: suites(:)
    character(:), allocatable :: suite, test
    integer :: i, chosen, nfailed

    suites = [ &
        new_testsuite('columns', collect_columns), &
        new_testsuite('expressions', collect_expressions), &
        new_testsuite('csv', collect_csv), &
        new_testsuite('datetime', collect_datetime), &
        new_testsuite('sorting', collect_sorting), &
        new_testsuite('grouping', collect_grouping), &
        new_testsuite('joining', collect_joining), &
        new_testsuite('lazy', collect_lazy), &
        new_testsuite('threads', collect_threads)]
    call get_argument(1, suite)
    call get_argument(2, test)

    chosen = 0
    if (allocated(suite)) then
        chosen = select_suite(suites, suite)
        if (chosen == 0) then
            print '(*(a,:,1x))', 'No suite called '//suite//'. They are:', (suites(i)%name, i = 1, size(suites))
            error stop 1
        end if
    end if

    nfailed = 0
    do i = 1, size(suites)
        if (chosen > 0 .and. i /= chosen) cycle
        write(error_unit, '(a)') suites(i)%name
        if (allocated(test)) then
            call run_selected(suites(i)%collect, test, error_unit, nfailed)
            if (nfailed < 0) error stop 1       ! No test with that name
        else
            ! Not in parallel, as they share a file, and Grizzly wouldn't use threads itself
            call run_testsuite(suites(i)%collect, error_unit, nfailed, parallel=.false.)
        end if
    end do
    if (nfailed > 0) then
        write(error_unit, '(i0,a)') nfailed, ' tests failed'
        error stop 1
    end if
    write(error_unit, '(a)') 'All tests passed'
end program

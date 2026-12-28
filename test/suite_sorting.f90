module suite_sorting
    !! Sorting
    use, intrinsic :: iso_fortran_env, only: int64, dp => real64
    use testdrive, only: error_type, new_unittest, unittest_type
    use grizzly
    use helpers, only: check, example, ids, same
    implicit none
    private
    public :: collect_sorting

  contains

    subroutine collect_sorting(tests)
        !! List the tests in this suite
        type(unittest_type), allocatable, intent(out) :: tests(:)
        tests = [ &
            new_unittest('sort', test_sort), &
            new_unittest('sort_large', test_sort_large)]
    end subroutine

    subroutine test_sort(error)
        type(error_type), allocatable, intent(out) :: error
        type(dataframe_t) :: df
        real(dp) :: nan
        integer :: stat, i

        df = example()
        call check(error, same(ids(df%sort('river')), [3, 1, 2, 4]), 'sort strings')
        call check(error, same(ids(df%sort('id', descending=.true.)), [4, 3, 2, 1]), 'sort descending')
        call check(error, same(ids(df%sort('flow')), [1, 2, 4, 3]), 'nulls last')
        call check(error, same(ids(df%sort('flow', descending=.true.)), [4, 2, 1, 3]), 'nulls last, descending')
        call check(error, same(ids(df%sort('tidal')), [2, 1, 3, 4]), 'sort logicals')
        call check(error, same(ids(df%sort('river,id')), [3, 1, 2, 4]), 'sort by a comma-separated list')
        call check(error, same(ids(df%sort(['river', 'id   '], descending=[.false., .true.])), [3, 1, 4, 2]), &
                   'mixed directions')
        call check(error, same(ids(df%sort('river', descending=.true.)), [2, 4, 1, 3]), 'descending is stable')

        nan = 0
        nan = nan / nan
        df = dataframe_t([column_t([(i, i=1,7)], 'id'), &
                          column_t([nan, 1.0_dp, -huge(1.0_dp), -0.0_dp, 0.0_dp, -1e-300_dp, huge(1.0_dp)], 'x'), &
                          column_t([huge(1_int64), -huge(1_int64)-1, 0_int64, -1_int64, 1_int64, 2_int64, 3_int64], &
                                     'k')])
        call check(error, same(ids(df%sort('x')), [3, 6, 4, 5, 2, 7, 1]), 'sort reals, with NaN and -0')
        call check(error, same(ids(df%sort('k')), [2, 4, 3, 5, 6, 7, 1]), 'sort extreme integers')

        df = dataframe_t([column_t([(i, i=1,6)], 'id'), column_t( &
            ['abcdefghZ', 'abcdefgh ', 'abcdefghA', 'abc      ', '         ', char(200)//'        '], 's')])
        call check(error, same(ids(df%sort('s')), [5, 4, 2, 3, 1, 6]), 'strings with a long common prefix')

        df = df%filter(col('id') > 100)
        df = df%sort('id')
        call check(error, df%nrows == 0, 'sort an empty dataframe')
        df = example()
        df = df%sort('nope', stat=stat)
        call check(error, stat /= 0, 'sort by missing column')
        df = example()
        df = df%sort(['id'], descending=[.true., .true.], stat=stat)
        call check(error, stat /= 0, 'wrong size descending')
    end subroutine

    subroutine test_sort_large(error)
        !! Random data with repeats, checking order and stability
        type(error_type), allocatable, intent(out) :: error
        integer, parameter :: n = 20000
        type(dataframe_t) :: df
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
        df = dataframe_t([column_t([(i, i=1,n)], 'id'), column_t(int(u*500) - 250, 'k'), &
                          column_t(sin(1e4_dp*u), 'x'), column_t(text, 's')])
        df = df%sort('k,x')
        call df%get('k', k); call df%get('x', x)
        ok = all(k(2:) > k(:n-1) .or. (k(2:) == k(:n-1) .and. x(2:) >= x(:n-1)))
        call check(error, ok, 'sort 20000 rows by two keys')
        df = df%sort('id')
        call check(error, same(ids(df), [(i, i=1,n)]), 'sort back again')
        df = df%sort('s')
        call df%get('s', s); call df%get('id', id)
        call check(error, all(s(2:) > s(:n-1) .or. (s(2:) == s(:n-1) .and. id(2:) > id(:n-1))), 'sort 20000 strings')
        call check(error, all(s == text(id)), 'columns stay together')
    end subroutine

end module

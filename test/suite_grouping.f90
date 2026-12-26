module suite_grouping
    !! Grouping and aggregates
    use, intrinsic :: iso_fortran_env, only: int64, dp => real64
    use, intrinsic :: ieee_arithmetic, only: ieee_is_nan
    use testdrive, only: error_type, new_unittest, unittest_type
    use grizzly
    use helpers, only: check, example
    implicit none
    private
    public :: collect_grouping

  contains

    subroutine collect_grouping(tests)
        !! List the tests in this suite
        type(unittest_type), allocatable, intent(out) :: tests(:)
        tests = [ &
            new_unittest('group_by', test_group_by), &
            new_unittest('group_by_nulls', test_group_by_nulls), &
            new_unittest('group_by_large', test_group_by_large), &
            new_unittest('group_by_errors', test_group_by_errors)]
    end subroutine

    subroutine test_group_by(error)
        type(error_type), allocatable, intent(out) :: error
        type(DataFrame) :: df, g
        integer(int64), allocatable :: n(:)
        integer, allocatable :: i4(:)
        real(dp), allocatable :: x(:)
        character(:), allocatable :: s(:)

        df = DataFrame([column_t(['b', 'a', 'b', 'a', 'b'], 'key'), column_t([1, 2, 3, 4, 6], 'i'), &
                        column_t([1.0_dp, 5.0_dp, 2.0_dp, 9.0_dp, 6.0_dp], 'x'), &
                        column_t(['p', 'q', 'o', 'z', 'r'], 's'), &
                        column_t([.true., .true., .false., .true., .true.], 'l')])
        g = df%group_by('key', [sum(col('i')), mean(col('x')), min(col('i')), max(col('s')), &
                                count(col('x')), std(col('x')), var(col('x')), median(col('x')), &
                                first_value(col('i')), last_value(col('s')), row_count(), &
                                mean(col('l')), min(col('x')), max(col('l'))])
        call check(error, all(g%shape == [2, 15]), 'group_by shape')
        call g%get('key', s);       call check(error, s(1) == 'b' .and. s(2) == 'a', 'groups in order of appearance')
        call g%get('i_sum', n);     call check(error, all(n == [10, 6]), 'sum')
        call g%get('x_mean', x);    call check(error, all(x == [3.0_dp, 7.0_dp]), 'mean')
        call g%get('i_min', i4);    call check(error, all(i4 == [1, 2]), 'min')
        call check(error, g%columns(4)%dtype == DT_INT32, 'min keeps the type')
        call g%get('s_max', s);     call check(error, s(1) == 'r' .and. s(2) == 'z', 'max of strings')
        call g%get('x_count', n);   call check(error, all(n == [3, 2]), 'count')
        call g%get('x_var', x);     call check(error, all(abs(x - [7, 8]) < 1e-12_dp), 'var')
        call g%get('x_std', x);     call check(error, all(abs(x**2 - [7, 8]) < 1e-12_dp), 'std')
        call g%get('x_median', x);  call check(error, all(x == [2.0_dp, 7.0_dp]), 'median, odd and even')
        call g%get('i_first_value', i4);  call check(error, all(i4 == [1, 2]), 'first')
        call g%get('s_last_value', s);    call check(error, s(1) == 'r' .and. s(2) == 'z', 'last')
        call g%get('row_count', n); call check(error, all(n == [3, 2]), 'row_count')
        call g%get('l_mean', x)
        call check(error, abs(x(1) - 2/3.0_dp) < 1e-12_dp .and. x(2) == 1, 'mean of logicals')
        call g%get('x_min', x);     call check(error, all(x == [1.0_dp, 5.0_dp]), 'min of reals')

        g = df%group_by('key', [sum(col('i') * col('x')) .as. 'load', max(-col('i')) .as. 'm'])
        call g%get('load', x); call check(error, all(x == [43.0_dp, 46.0_dp]), 'aggregate an expression')
        call g%get('m', n);    call check(error, all(n == [-1, -2]), 'max of an expression')
        g = df%group_by('key,l', [row_count()])
        call g%get('row_count', n); call check(error, all(n == [2, 2, 1]), 'group by two keys')
        g = df%group_by(['key', 'l  '], [row_count() .as. 'n'])
        call g%get('n', n); call check(error, all(n == [2, 2, 1]), 'group by an array of keys')
        df = df%filter(col('i') > 100)
        g = df%group_by('key', [mean(col('x'))])
        call check(error, all(g%shape == [0, 2]), 'group an empty dataframe')

        ! The intrinsics must still work alongside ours
        call check(error, sum([1, 2, 3]) == 6 .and. max(1, 2) == 2 .and. min(1.0, 2.0, 3.0) == 1.0 &
                   .and. count([.true., .false.]) == 1, 'intrinsic sum, max, min and count')
    end subroutine

    subroutine test_group_by_nulls(error)
        type(error_type), allocatable, intent(out) :: error
        type(DataFrame) :: df, g
        real(dp) :: nan
        real(dp), allocatable :: x(:)
        integer(int64), allocatable :: n(:)
        logical, allocatable :: valid(:)
        character(:), allocatable :: s(:)
        logical, parameter :: T = .true., F = .false.

        ! Key 1 has 10 and a null, key null has 20 and 30, and key 2 has only a null
        df = DataFrame([column_t([1, 0, 1, 0, 2], 'k', valid=[T, F, T, F, T]), &
                        column_t([10.0_dp, 20.0_dp, 0.0_dp, 30.0_dp, 0.0_dp], 'x', valid=[T, T, F, T, F]), &
                        column_t(['a', 'c', ' ', 'b', ' '], 's', valid=[T, T, F, T, F])])
        g = df%group_by('k', [mean(col('x')), sum(col('x')), count(col('x')), row_count(), min(col('s')), &
                              std(col('x')), median(col('x')), last_value(col('x')), min(col('x'))])
        call check(error, g%nrows == 3 .and. .not. g%columns(1)%is_valid(2), 'null is a group')
        call g%get('x_mean', x, valid=valid)
        call check(error, all(x(1:2) == [10, 25]) .and. all(valid .eqv. [T, T, F]), 'mean with nulls')
        call g%get('x_sum', x);     call check(error, all(x == [10, 50, 0]), 'sum with nulls')
        call g%get('x_count', n);   call check(error, all(n == [1, 2, 0]), 'count with nulls')
        call g%get('row_count', n); call check(error, all(n == [2, 2, 1]), 'row_count with nulls')
        call g%get('s_min', s, valid=valid)
        call check(error, s(1) == 'a' .and. s(2) == 'b' .and. all(valid .eqv. [T, T, F]), 'min of strings with nulls')
        call check(error, all(g%columns(6)%offsets == [0, 1, 2, 2]), 'null strings are empty')
        call g%get('x_std', x, valid=valid);    call check(error, all(valid .eqv. [F, T, F]), 'std needs two values')
        call g%get('x_median', x, valid=valid)
        call check(error, all(x(1:2) == [10, 25]) .and. .not. valid(3), 'median with nulls')
        call g%get('x_last_value', x, valid=valid)
        call check(error, all(valid .eqv. [F, T, F]), 'last keeps nulls')
        call g%get('x_min', x, valid=valid)
        call check(error, all(x(1:2) == [10, 20]) .and. .not. valid(3), 'min with nulls')

        nan = 0
        nan = nan / nan
        df = DataFrame([column_t([nan, 0.0_dp, nan, -0.0_dp], 'k'), column_t([nan, 1.0_dp, 2.0_dp, nan], 'x')])
        g = df%group_by('k', [min(col('x')), median(col('x')), max(col('x'))])
        call check(error, g%nrows == 2, 'NaNs are one group, as are 0 and -0')
        call g%get('x_min', x);    call check(error, all(x == [2, 1]), 'min ignores NaN')
        call g%get('x_max', x);    call check(error, all(x == [2, 1]), 'max ignores NaN')
        call g%get('x_median', x); call check(error, all(ieee_is_nan(x)), 'median with NaN')
    end subroutine

    subroutine test_group_by_large(error)
        !! Enough groups for the hash tables to grow
        type(error_type), allocatable, intent(out) :: error
        integer, parameter :: n = 30000, ng = 10000
        type(DataFrame) :: df, g
        character(12) :: text(n)
        integer(int64) :: k(n)
        integer(int64), allocatable :: total(:), key(:)
        integer :: i
        do i = 1, n
            k(i) = (mod(i - 1, ng) - ng/2) * 1234567890123_int64
            write(text(i), '(a,i0)') 'site', mod(i - 1, ng)
        end do
        df = DataFrame([column_t(k, 'k'), column_t(text, 's'), column_t([(i, i=1,n)], 'i')])
        g = df%group_by('k', [sum(col('i'))])
        call g%get('i_sum', total); call g%get('k', key)
        call check(error, g%nrows == ng, 'number of integer groups')
        if (g%nrows == ng) call check(error, all(total == [(3_int64*i + 3*ng, i=1,ng)]) .and. all(key == k(:ng)), &
                   'integer groups')
        g = df%group_by('s', [sum(col('i'))])
        call g%get('i_sum', total)
        call check(error, g%nrows == ng, 'number of string groups')
        if (g%nrows == ng) call check(error, all(total == [(3_int64*i + 3*ng, i=1,ng)]), 'string groups')
        g = df%group_by('s,k', [sum(col('i'))])
        call check(error, g%nrows == ng, 'groups of both')
    end subroutine

    subroutine test_group_by_errors(error)
        type(error_type), allocatable, intent(out) :: error
        type(DataFrame) :: df, g
        integer :: stat
        character(200) :: msg
        df = example()
        g = df%group_by('nope', [row_count()], stat, msg);       call check(error, stat /= 0, 'missing key')
        g = df%group_by('id', [mean(col('nope'))], stat, msg)
        call check(error, stat /= 0, 'aggregate missing column')
        g = df%group_by('id', [mean(col('river'))], stat, msg);  call check(error, stat /= 0, 'mean of strings')
        g = df%group_by('id', [col('flow')], stat, msg);         call check(error, stat /= 0, 'not an aggregate')
        g = df%group_by('id', [mean(sum(col('flow')))], stat, msg); call check(error, stat /= 0, 'nested aggregates')
        g = df%group_by('id', [mean(col('flow')), mean(col('flow'))], stat, msg)
        call check(error, stat /= 0 .and. index(msg, 'flow_mean') > 0, 'duplicate result names')
        g = df%filter(mean(col('flow')) > 1, stat, msg);         call check(error, stat /= 0, 'aggregate in filter')
    end subroutine

end module

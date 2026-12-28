module suite_grouping
    !! Grouping and aggregates
    use, intrinsic :: iso_fortran_env, only: int64, dp => real64
    use, intrinsic :: ieee_arithmetic, only: ieee_is_nan
    use testdrive, only: error_type, new_unittest, unittest_type
    use grizzly
    use column_mod, only: string_column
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
            new_unittest('group_by_errors', test_group_by_errors), &
            new_unittest('group_by_methods', test_group_by_methods), &
            new_unittest('group_by_strings', test_group_by_strings), &
            new_unittest('group_by_many_strings', test_group_by_many_strings), &
            new_unittest('aggregate', test_aggregate), &
            new_unittest('aggregate_large', test_aggregate_large), &
            new_unittest('single_values', test_single_values), &
            new_unittest('quantiles', test_quantiles), &
            new_unittest('quantiles_large', test_quantiles_large), &
            new_unittest('describe', test_describe)]
    end subroutine

    subroutine test_group_by(error)
        type(error_type), allocatable, intent(out) :: error
        type(dataframe_t) :: df, g
        integer(int64), allocatable :: n(:)
        integer, allocatable :: i4(:)
        real(dp), allocatable :: x(:)
        character(:), allocatable :: s(:)

        df = dataframe_t([column_t(['b', 'a', 'b', 'a', 'b'], 'key'), column_t([1, 2, 3, 4, 6], 'i'), &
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
        type(dataframe_t) :: df, g
        real(dp) :: nan
        real(dp), allocatable :: x(:)
        integer(int64), allocatable :: n(:)
        logical, allocatable :: valid(:)
        character(:), allocatable :: s(:)
        logical, parameter :: T = .true., F = .false.

        ! Key 1 has 10 and a null, key null has 20 and 30, and key 2 has only a null
        df = dataframe_t([column_t([1, 0, 1, 0, 2], 'k', valid=[T, F, T, F, T]), &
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
        df = dataframe_t([column_t([nan, 0.0_dp, nan, -0.0_dp], 'k'), column_t([nan, 1.0_dp, 2.0_dp, nan], 'x')])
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
        type(dataframe_t) :: df, g
        character(12) :: text(n)
        integer(int64) :: k(n)
        integer(int64), allocatable :: total(:), key(:)
        integer :: i
        do i = 1, n
            k(i) = (mod(i - 1, ng) - ng/2) * 1234567890123_int64
            write(text(i), '(a,i0)') 'site', mod(i - 1, ng)
        end do
        df = dataframe_t([column_t(k, 'k'), column_t(text, 's'), column_t([(i, i=1,n)], 'i')])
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
        type(dataframe_t) :: df, g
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
        g = df%filter(mean(col('flow')) > 1, stat=stat, errmsg=msg);         call check(error, stat /= 0, 'aggregate in filter')
    end subroutine

    subroutine test_group_by_methods(error)
        !! Rows are divided up in different ways, depending on how many there are, how many groups
        !! and the types of the keys. Compare them all to adding up in a simple loop
        type(error_type), allocatable, intent(out) :: error
        integer, parameter :: n = 150000, distinct(5) = [1, 7, 5000, 60000, 1000000]
        type(dataframe_t) :: df, g
        integer(int64), allocatable :: key(:), other(:)
        real(dp), allocatable :: x(:), r(:)
        logical, allocatable :: has_key(:), has_x(:)
        character(20), allocatable :: text(:)
        character(40) :: label
        integer :: i, k, kind

        allocate(key(n), other(n), x(n), r(n), has_key(n), has_x(n), text(n))
        do k = 1, size(distinct)
            do i = 1, n
                key(i) = mod(i * 7919_int64 + i / 3, int(distinct(k), int64)) - distinct(k) / 2
                other(i) = mod(i, 3)
                x(i) = mod(i * 31_int64, 1009_int64) - 300
                has_key(i) = mod(i, 17) /= 0
                has_x(i) = mod(i, 5) /= 0
                write(text(i), '(a,i0)') 'a longer key ', key(i)
                r(i) = key(i) / 8.0_dp
            end do
            df = dataframe_t([column_t(key, 'i', has_key), column_t(key * 1000000007_int64 * 1000, 'wide', has_key), &
                              column_t(r, 'r', has_key), column_t(text, 's', has_key), column_t(other, 'o'), &
                              column_t(x, 'x', has_x), column_t(int(x), 'n')])
            do kind = 1, 6
                select case (kind)
                case (1); g = group('i')
                case (2); g = group('wide')
                case (3); g = group('r')
                case (4); g = group('s')
                case (5); g = group('o,s')
                case (6); g = group('wide,o,r,i')
                end select
                write(label, '(i0,a,i0)') distinct(k), ' values, keys ', kind
                call compare(g, kind >= 5, trim(label))
            end do
        end do

      contains

        function group(names) result(out)
            character(*), intent(in) :: names
            type(dataframe_t) :: out
            out = df%group_by(names, [row_count(), sum(col('x')), count(col('x')), mean(col('x')), min(col('x')), &
                                      max(col('n')), var(col('x')), median(col('x')), first_value(col('x')), &
                                      last_value(col('n')), sum(col('n')), min(col('s')), max(-col('x')) .as. 'neg', &
                                      first_value(col('i')) .as. 'key', first_value(col('o')) .as. 'other'])
        end function

        subroutine compare(g, both, label)
            type(dataframe_t), intent(in) :: g
            logical, intent(in) :: both         !! Is o a key as well?
            character(*), intent(in) :: label
            integer, allocatable :: number(:,:), rows(:), m(:), big(:), last(:)
            real(dp), allocatable :: total(:), low(:), high(:), squares(:), low_n(:)
            integer(int64), allocatable :: total_n(:), n1(:)
            real(dp), allocatable :: y(:)
            logical, allocatable :: ok(:)
            integer :: i, j, ng, o

            allocate(number(minval(key)-1:maxval(key), 0:2), source=0)
            allocate(rows(n), m(n), last(n), source=0)
            allocate(big(n), source=-huge(1))
            allocate(total(n), squares(n), low_n(n), source=0.0_dp)
            allocate(low(n), source=huge(1.0_dp))
            allocate(high(n), source=-huge(1.0_dp))
            allocate(total_n(n), source=0_int64)
            ng = 0
            do i = 1, n
                o = 0
                if (both) o = int(other(i))
                j = int(key(i))
                if (.not. has_key(i)) j = lbound(number, 1)
                if (number(j, o) == 0) then
                    ng = ng + 1
                    number(j, o) = ng
                end if
                j = number(j, o)
                rows(j) = rows(j) + 1
                last(j) = i
                total_n(j) = total_n(j) + int(x(i))
                big(j) = max(big(j), int(x(i)))
                if (.not. has_x(i)) cycle
                m(j) = m(j) + 1
                total(j) = total(j) + x(i)
                squares(j) = squares(j) + x(i)**2
                low(j) = min(low(j), x(i))
                high(j) = max(high(j), -x(i))
            end do
            call check(error, g%nrows == ng, 'number of groups, '//label)
            if (g%nrows /= ng) return
            ok = m(:ng) > 0
            call g%get('row_count', n1);  call check(error, all(n1 == rows(:ng)), 'row_count, '//label)
            call g%get('x_count', n1);    call check(error, all(n1 == m(:ng)), 'count, '//label)
            call g%get('x_sum', y);       call check(error, all(y == total(:ng)), 'sum, '//label)
            call g%get('n_sum', n1);      call check(error, all(n1 == total_n(:ng)), 'integer sum, '//label)
            call g%get('x_mean', y)
            call check(error, all(abs(y * m(:ng) - total(:ng)) < 1e-6_dp .or. .not. ok), 'mean, '//label)
            call check(error, all(ieee_is_nan(y) .neqv. ok), 'mean of nothing, '//label)
            call g%get('x_min', y);       call check(error, all(y == low(:ng) .or. .not. ok), 'min, '//label)
            call g%get('neg', y);         call check(error, all(y == high(:ng) .or. .not. ok), 'max, '//label)
            call g%get('n_max', n1);      call check(error, all(n1 == big(:ng)), 'integer max, '//label)
            call g%get('n_last_value', y); call check(error, all(y == int(x(last(:ng)))), 'last, '//label)
            call g%get('x_var', y)
            call check(error, all(ieee_is_nan(y) .eqv. m(:ng) < 2), 'var of one, '//label)
            ok = m(:ng) > 1
            squares(:ng) = squares(:ng) - total(:ng)**2 / max(m(:ng), 1)
            call check(error, all(abs(y * (m(:ng) - 1) - squares(:ng)) <= 1e-9_dp * (1 + squares(:ng)) * 100 .or. &
                                  .not. ok), 'var, '//label)
        end subroutine

    end subroutine

    subroutine test_group_by_many_strings(error)
        !! Grouping by strings must be the same as grouping by the numbers they're made from
        type(error_type), allocatable, intent(out) :: error
        integer, parameter :: ROWS = 100000, NGROUPS(3) = [50, 5000, 80000], WIDTHS(3) = [6, 14, 30]
        type(dataframe_t) :: df, by_number, by_string
        character(30), allocatable :: s(:)
        logical, allocatable :: valid(:)
        integer(int64), allocatable :: a(:), b(:)
        real(dp), allocatable :: x(:), y(:)
        integer :: i, g, w, nulls

        allocate(s(ROWS))
        do g = 1, 3
            do w = 1, 3
                do i = 1, ROWS
                    s(i) = text_of(mod(i * 7919_int64, int(NGROUPS(g), int64)), WIDTHS(w))
                end do
                do nulls = 0, 1
                    valid = [(nulls == 0 .or. mod(i, 11) /= 3, i = 1, ROWS)]
                    df = dataframe_t([column_t([(mod(i * 7919_int64, int(NGROUPS(g), int64)), i = 1, ROWS)], 'n', valid), &
                                      column_t(s, 's', valid), column_t([(real(i, dp), i = 1, ROWS)], 'x')])
                    by_number = df%group_by('n', [row_count(), sum(col('x')) .as. 'x'])
                    by_string = df%group_by('s', [row_count(), sum(col('x')) .as. 'x'])
                    call check(error, by_string%nrows == by_number%nrows, 'number of groups')
                    if (allocated(error)) return
                    call by_number%get('row_count', a)
                    call by_string%get('row_count', b)
                    call by_number%get('x', x)
                    call by_string%get('x', y)
                    call check(error, all(a == b) .and. all(x == y), 'the groups are the same')
                    if (allocated(error)) return
                end do
            end do
        end do

      contains

        function text_of(number, width) result(text)
            !! In a function as Flang uses more of the stack each time that a loop writes
            integer(int64), intent(in) :: number
            integer, intent(in) :: width
            character(30) :: text
            write(text, '(i6.6)') number
            text = repeat('z', width - 6)//text(:6)
        end function

    end subroutine

    subroutine test_group_by_strings(error)
        !! Strings of all lengths, as up to 8 characters are handled differently
        type(error_type), allocatable, intent(out) :: error
        type(dataframe_t) :: df, g
        character(:), allocatable :: s(:)
        integer(int64), allocatable :: n(:), offsets(:)
        character(:), allocatable :: chars
        integer :: length

        df = dataframe_t([column_t([character(4) :: 'a', 'b', ' ', 'a', 'ab', ' ', 'b'], 's', &
                                   [.true., .true., .true., .true., .true., .false., .true.])])
        g = df%group_by('s', [row_count()])
        call g%get('row_count', n)
        call check(error, size(n) == 5, 'an empty string is not null')
        if (size(n) == 5) call check(error, all(n == [2, 2, 1, 1, 1]), 'short strings')

        do length = 1, 20
            ! These differ in the last character, or only by a trailing blank
            chars = repeat('x', length)//repeat('x', length-1)//'y'//repeat('x', length)//' '
            offsets = [0, length, 2*length, 3*length + 1]
            df = dataframe_t([string_column(offsets, chars, 's')])
            g = df%group_by('s', [row_count()])
            call g%get('row_count', n)
            call check(error, size(n) == 2, 'strings with trailing blanks')
            if (size(n) == 2) call check(error, all(n == [2, 1]), 'rows with trailing blanks')
            call g%get('s', s)
            call check(error, s(1) == repeat('x', length), 'the key is right')
        end do
    end subroutine

    subroutine test_aggregate(error)
        type(error_type), allocatable, intent(out) :: error
        type(dataframe_t) :: df, t
        real(dp), allocatable :: x(:)
        integer(int64), allocatable :: n(:)
        integer, allocatable :: i(:)
        character(:), allocatable :: s(:)
        logical, allocatable :: valid(:)
        type(datetime_t), allocatable :: when(:)
        integer :: stat
        character(200) :: msg
        real(dp) :: nan

        df = example()
        t = df%aggregate([mean(col('flow')), sum(col('id')), row_count(), count(col('flow')), max(col('river')), &
                          median(col('flow')), var(col('flow')), first_value(col('river')), last_value(col('flow')), &
                          min(col('id')), sum(col('flow') * col('id')) .as. 'load', mean(col('tidal')), &
                          any_max(), min(fill_null(col('river'), 'x')) .as. 'filled'])
        call check(error, all(t%shape == [1, 14]), 'aggregate shape')
        call t%get('flow_mean', x);    call check(error, abs(x(1) - 5.5_dp/3) < 1e-14_dp, 'mean')
        call t%get('id_sum', n);       call check(error, n(1) == 10, 'sum')
        call t%get('row_count', n);    call check(error, n(1) == 4, 'row_count')
        call t%get('flow_count', n);   call check(error, n(1) == 3, 'count')
        call t%get('river_max', s);    call check(error, s(1) == 'Wye', 'max of strings')
        call t%get('flow_median', x);  call check(error, x(1) == 1.5_dp, 'median')
        call t%get('flow_var', x);     call check(error, abs(x(1) - 7/3.0_dp) < 1e-14_dp, 'var')
        call t%get('river_first_value', s); call check(error, s(1) == 'Thames', 'first')
        call t%get('flow_last_value', x);   call check(error, x(1) == 3.5_dp, 'last')
        call t%get('id_min', i)
        call check(error, i(1) == 1 .and. t%columns(10)%dtype == DT_INT32, 'min keeps the type')
        call t%get('load', x);         call check(error, x(1) == 17.5_dp, 'an expression')
        call t%get('tidal_mean', x);   call check(error, x(1) == 0.75_dp, 'mean of logicals')
        call check(error, t%columns(13)%dtype == DT_LOGICAL .and. t%columns(13)%bool(1), 'max of logicals')
        call t%get('filled', s);       call check(error, s(1) == 'Severn', 'an expression that gives strings')

        ! There's always one row, even if there's nothing to aggregate
        df = df%filter(col('id') > 100)
        t = df%aggregate([row_count(), sum(col('id')), mean(col('flow')), min(col('id')), max(col('river')), &
                          first_value(col('flow')), last_value(col('river')), median(col('flow')), std(col('flow'))])
        call check(error, all(t%shape == [1, 9]), 'aggregate nothing')
        call check(error, t%columns(1)%i64(1) == 0 .and. t%columns(2)%i64(1) == 0, 'count and sum of nothing')
        call check(error, all(t%columns(3:)%null_count == 1), 'the rest are null')

        nan = 0
        nan = nan / nan
        df = dataframe_t([column_t([nan, 3.0_dp, 1.0_dp], 'x'), column_t([nan, nan, nan], 'y'), &
                          column_t([1.0, 2.0, 0.5], 'r4'), &
                          column_t([datetime_t(2024, 1, 2), datetime_t(2023, 1, 1), datetime_t(2025, 1, 1)], 'when')])
        t = df%aggregate([min(col('x')), max(col('x')), min(col('y')), median(col('x')), sum(col('x')), &
                          min(col('r4')), max(col('when'))])
        call check(error, t%columns(1)%r64(1) == 1 .and. t%columns(2)%r64(1) == 3, 'min and max ignore NaN')
        call check(error, all(ieee_is_nan([t%columns(3)%r64(1), t%columns(4)%r64(1), t%columns(5)%r64(1)])), 'NaNs')
        call check(error, t%columns(6)%dtype == DT_REAL32 .and. t%columns(6)%r32(1) == 0.5, 'min of real32')
        call t%get('when_max', when);  call check(error, when(1)%year == 2025, 'max of datetimes')

        df = example()
        t = df%aggregate([mean(col('nope'))], stat, msg); call check(error, stat /= 0, 'missing column')
        t = df%aggregate([mean(col('river'))], stat, msg); call check(error, stat /= 0, 'mean of strings')
        t = df%aggregate([col('flow')], stat, msg);       call check(error, stat /= 0, 'not an aggregate')
        t = df%aggregate([max(col('id')), max(col('id'))], stat, msg)
        call check(error, stat /= 0, 'duplicate names')
        df = dataframe_t()
        t = df%aggregate([row_count()], stat, msg);       call check(error, stat /= 0, 'no columns')

      contains
        function any_max() result(e)
            type(expr_t) :: e
            e = max(col('tidal'))
        end function
    end subroutine

    subroutine test_aggregate_large(error)
        !! Enough rows for threads, and for the median to use a sample
        type(error_type), allocatable, intent(out) :: error
        integer, parameter :: n = 300001
        type(dataframe_t) :: df, t, g
        real(dp), allocatable :: x(:), y(:)
        logical, allocatable :: valid(:)
        integer :: i, shape
        character(20) :: label

        allocate(x(n), y(n), valid(n))
        do shape = 1, 6
            do i = 1, n
                valid(i) = .true.
                select case (shape)
                case (1); x(i) = mod(i * 7919_int64, int(n, int64))     ! Each number from 0 to n-1
                case (2); x(i) = i                                      ! In order
                case (3); x(i) = mod(i, 2)                              ! Lots the same
                case (4); x(i) = 5
                case (5)                                                ! A sample gets the wrong idea
                    x(i) = i
                    if (mod(i, 18) == 1) x(i) = -i
                case (6)
                    x(i) = mod(i * 7919_int64, int(n, int64)) / 2
                    valid(i) = mod(i, 3) /= 0
                end select
            end do
            write(label, '(a,i0)') ', data ', shape
            df = dataframe_t([column_t(x, 'x', valid), column_t(spread(1, 1, n), 'one')])
            t = df%aggregate([median(col('x')), sum(col('x')), std(col('x')), min(col('x')), max(col('x')), &
                              count(col('x')), median(-col('x')) .as. 'neg'])
            y(:count(valid)) = pack(x, valid)
            i = count(valid)
            call check(error, t%columns(1)%r64(1) == sorted_middle(y(:i)), 'median'//label)
            call check(error, t%columns(7)%r64(1) == -t%columns(1)%r64(1), 'median of an expression'//label)
            call check(error, t%columns(2)%r64(1) == sum(y(:i)), 'sum'//label)
            call check(error, t%columns(4)%r64(1) == minval(y(:i)) .and. t%columns(5)%r64(1) == maxval(y(:i)), &
                       'min and max'//label)
            call check(error, t%columns(6)%i64(1) == i, 'count'//label)
            g = df%group_by('one', [std(col('x')), median(col('x'))])
            call check(error, abs(g%columns(2)%r64(1) - t%columns(3)%r64(1)) <= 1e-12_dp * t%columns(3)%r64(1), &
                       'std the same as for one group'//label)
            call check(error, g%columns(3)%r64(1) == t%columns(1)%r64(1), 'median the same as for one group'//label)
        end do

        ! A large value that doesn't vary much would lose everything if its squares were added up
        x = [(1e9_dp + mod(i, 2), i = 1, n)]
        df = dataframe_t([column_t(x, 'x')])
        call check(error, abs(df%var('x') - 0.25_dp) < 1e-5_dp, 'var of large values')
        x(n/2) = x(n/2) / 0.0_dp * 0
        df = dataframe_t([column_t(x, 'x')])
        call check(error, ieee_is_nan(df%median('x')) .and. ieee_is_nan(df%std('x')) .and. df%min('x') == 1e9_dp, &
                   'one NaN')

      contains

        real(dp) function sorted_middle(x)
            real(dp), intent(in) :: x(:)
            type(dataframe_t) :: a
            integer :: m
            m = size(x)
            a = dataframe_t([column_t(x, 'x')])
            a = a%sort('x')
            sorted_middle = (a%columns(1)%r64((m + 1) / 2) + a%columns(1)%r64(m / 2 + 1)) / 2
        end function

    end subroutine

    subroutine test_single_values(error)
        type(error_type), allocatable, intent(out) :: error
        type(dataframe_t) :: df
        integer :: stat
        character(200) :: msg
        real(dp) :: x

        df = example()
        call check(error, df%sum('flow') == 5.5_dp .and. df%sum('id') == 10, 'sum')
        call check(error, abs(df%mean('flow') - 5.5_dp/3) < 1e-14_dp, 'mean')
        call check(error, df%min('flow') == 0.5_dp .and. df%max('id') == 4, 'min and max')
        call check(error, df%median('id') == 2.5_dp, 'median')
        call check(error, abs(df%var('id') - 5/3.0_dp) < 1e-14_dp .and. &
                   abs(df%std('id')**2 - 5/3.0_dp) < 1e-14_dp, 'var and std')
        call check(error, df%count('flow') == 3 .and. df%count('river') == 4, 'count')
        x = df%mean('nope', stat, msg);   call check(error, stat /= 0 .and. ieee_is_nan(x), 'missing column')
        x = df%max('river', stat, msg)
        call check(error, stat /= 0 .and. index(msg, 'aggregate') > 0, 'max of strings is not a number')
        x = df%mean('flow', stat, msg);   call check(error, stat == 0, 'stat is 0 if it worked')
        df = df%filter(col('id') > 100)
        call check(error, ieee_is_nan(df%mean('flow')) .and. ieee_is_nan(df%max('id')) .and. df%sum('id') == 0, &
                   'nothing to summarise')
    end subroutine

    subroutine test_quantiles(error)
        type(error_type), allocatable, intent(out) :: error
        type(dataframe_t) :: df, g
        real(dp), allocatable :: x(:)
        real(dp) :: y
        logical, allocatable :: valid(:)
        integer :: stat
        character(200) :: msg

        df = example()          ! id is 1 to 4. flow is 0.5, 1.5, null, 3.5
        call check(error, df%quantile('id', 0.25_dp) == 1.75_dp .and. df%quartile('id', 1) == 1.75_dp, 'interpolate')
        call check(error, df%quantile('id', 0.0_dp) == 1 .and. df%quartile('id', 4) == 4, 'the ends')
        call check(error, df%quantile('flow', 0.75) == 2.5_dp, 'ignore nulls')
        call check(error, df%quantile('flow', 0.5) == df%median('flow'), 'same as the median')
        call check(error, df%quantile('tidal', 0.5) == 1, 'logicals')
        df = dataframe_t([column_t([0, 10, 20, 30, 40, 50, 60, 70, 80, 90, 100], 'x')])
        call check(error, df%quantile('x', 0.9) == 90 .and. df%quantile('x', 0.9_dp) == 90, 'single precision')

        df = dataframe_t([column_t([1, 1, 2, 1, 3], 'k'), &
                          column_t([4.0_dp, 0.0_dp, 7.0_dp, 1.0_dp, 0.0_dp], 'x', valid=[.true., .true., .true., .true., .false.])])
        g = df%group_by('k', [quantile(col('x'), 0.25), quantile(col('x'), 0.025_dp), quartile(col('x'), 3), &
                              median(col('x')), quantile(col('x') * 2, 0.999) .as. 'top', quantile(col('x') * 2, 0.5)])
        call check(error, g%columns(2)%name == 'x_q25' .and. g%columns(3)%name == 'x_q2.5' .and. &
                   g%columns(4)%name == 'x_q75' .and. g%columns(6)%name == 'top' .and. g%columns(7)%name == 'q50', 'names')
        call g%get('x_q25', x, valid=valid)
        call check(error, all(x(:2) == [0.5_dp, 7.0_dp]) .and. .not. valid(3), 'first quartile of groups')
        call g%get('x_q75', x, valid=valid);    call check(error, all(x(:2) == [2.5_dp, 7.0_dp]), 'third quartile')
        call g%get('q50', x, valid=valid);      call check(error, all(x(:2) == [2, 14]), 'of an expression')

        df = dataframe_t([column_t([duration_t(hours=1), duration_t(hours=2), duration_t(hours=3)], 'd')])
        g = df%aggregate([quantile(col('d'), 0.75)])
        g = g%with_columns([total_minutes(col('d_q75')) .as. 'minutes'])
        call g%get('minutes', x)
        call check(error, x(1) == 150, 'durations')

        df = example()
        g = df%aggregate([quantile(col('id'), 1.5)], stat, msg)
        call check(error, stat /= 0 .and. index(msg, 'from 0 to 1') > 0, 'out of range')
        y = df%quartile('id', 5, stat);         call check(error, stat /= 0 .and. ieee_is_nan(y), 'no such quartile')
        y = df%quantile('river', 0.5, stat);    call check(error, stat /= 0, 'strings')
        g = df%aggregate([quantile(col('river'), 0.5)], stat); call check(error, stat /= 0, 'strings in aggregate')
        df = df%filter(col('id') > 100)
        call check(error, ieee_is_nan(df%quantile('flow', 0.25)), 'no rows')
    end subroutine

    subroutine test_quantiles_large(error)
        !! Enough rows for threads and a sample. Compare with sorting everything
        type(error_type), allocatable, intent(out) :: error
        integer, parameter :: n = 300001
        real(dp), parameter :: Q(7) = [0.0_dp, 0.001_dp, 0.25_dp, 0.6_dp, 0.9_dp, 0.9999_dp, 1.0_dp]
        type(dataframe_t) :: df, sorted, t, g
        type(expr_t) :: e(size(Q))
        real(dp), allocatable :: x(:)
        real(dp) :: want, position
        logical, allocatable :: valid(:)
        integer :: i, j, k, m, shape
        character(40) :: label

        allocate(x(n), valid(n))
        do j = 1, size(Q)
            e(j) = quantile(col('x'), Q(j))
        end do
        do shape = 1, 5
            do i = 1, n
                valid(i) = .true.
                x(i) = mod(i * 7919_int64, int(n, int64))               ! Each number from 0 to n-1
                select case (shape)
                case (2); x(i) = mod(i, 3)                              ! Lots the same
                case (3)                                                ! A sample gets the wrong idea
                    x(i) = i
                    if (mod(i, 18) == 1) x(i) = -i
                case (4); valid(i) = mod(i, 3) /= 0
                case (5); valid(i) = mod(i, 1000) == 0                  ! Few are left
                end select
            end do
            df = dataframe_t([column_t(x, 'x', valid), column_t(spread(1, 1, n), 'one')])
            t = df%aggregate(e)
            g = df%group_by('one', e)
            sorted = df%sort('x')
            m = count(valid)
            do j = 1, size(Q)
                position = Q(j) * (m - 1)
                k = min(int(position) + 1, m - 1)
                want = sorted%columns(1)%r64(k) + &
                       (position - (k - 1)) * (sorted%columns(1)%r64(k+1) - sorted%columns(1)%r64(k))
                write(label, '(a,f0.4,a,i0)') 'quantile ', Q(j), ', data ', shape
                call check(error, abs(t%columns(j)%r64(1) - want) <= 1e-12_dp * abs(want), trim(label))
                call check(error, g%columns(j+1)%r64(1) == t%columns(j)%r64(1), trim(label)//' of a group')
            end do
        end do
    end subroutine

    subroutine test_describe(error)
        type(error_type), allocatable, intent(out) :: error
        type(dataframe_t) :: df, d
        character(:), allocatable :: s(:)
        real(dp), allocatable :: x(:)
        integer(int64), allocatable :: n(:)
        logical, allocatable :: valid(:)
        integer :: stat

        df = example()
        d = df%describe()
        call check(error, d%nrows == 4 .and. d%ncols == 11, 'shape')
        call d%get('column', s);    call check(error, all(s == ['id    ', 'flow  ', 'river ', 'tidal ']), 'column')
        call d%get('type', s)
        call check(error, s(2) == 'real64' .and. s(3) == 'string' .and. s(4) == 'logical', 'type')
        call d%get('count', n);     call check(error, all(n == [4, 3, 4, 4]), 'count')
        call d%get('nulls', n);     call check(error, all(n == [0, 1, 0, 0]), 'nulls')
        call d%get('mean', x, valid=valid)
        call check(error, x(1) == 2.5_dp .and. abs(x(2) - 5.5_dp/3) < 1e-14_dp, 'mean')
        call check(error, all(valid .eqv. [.true., .true., .false., .false.]), 'only numbers have a mean')
        call d%get('std', x);       call check(error, abs(x(1) - sqrt(5/3.0_dp)) < 1e-14_dp, 'std')
        call d%get('min', x);       call check(error, all(x(:2) == [1.0_dp, 0.5_dp]), 'min')
        call d%get('q25', x);       call check(error, all(x(:2) == [1.75_dp, 1.0_dp]), 'q25')
        call d%get('median', x);    call check(error, all(x(:2) == [2.5_dp, 1.5_dp]), 'median')
        call d%get('q75', x);       call check(error, all(x(:2) == [3.25_dp, 2.5_dp]), 'q75')
        call d%get('max', x);       call check(error, all(x(:2) == [4.0_dp, 3.5_dp]), 'max')

        d = df%select('river,tidal')
        d = d%describe()
        call check(error, d%nrows == 2 .and. d%columns(5)%null_count == 2, 'no numbers')
        d = df%filter(col('id') > 100)
        d = d%describe()
        call check(error, d%nrows == 4 .and. d%columns(3)%i64(1) == 0 .and. d%columns(11)%null_count == 4, 'no rows')
        df = dataframe_t()
        d = df%describe(stat)
        call check(error, stat /= 0, 'no columns')
    end subroutine

end module

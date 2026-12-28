module suite_expressions
    !! Expressions, and filter, eval and with_columns, which use them
    use, intrinsic :: iso_fortran_env, only: int32, int64, sp => real32, dp => real64
    use, intrinsic :: ieee_arithmetic, only: ieee_is_nan
    use testdrive, only: error_type, new_unittest, unittest_type
    use grizzly
    use helpers, only: check, identical, example, ids, same
    implicit none
    private
    public :: collect_expressions

  contains

    subroutine collect_expressions(tests)
        !! List the tests in this suite
        type(unittest_type), allocatable, intent(out) :: tests(:)
        tests = [ &
            new_unittest('filter', test_filter), &
            new_unittest('filter_nulls', test_filter_nulls), &
            new_unittest('filter_large', test_filter_large), &
            new_unittest('filter_uncopied', test_filter_uncopied), &
            new_unittest('filter_columns', test_filter_columns), &
            new_unittest('filter_errors', test_filter_errors), &
            new_unittest('eval', test_eval), &
            new_unittest('with_columns', test_with_columns), &
            new_unittest('with_arrays', test_with_arrays), &
            new_unittest('maths', test_maths), &
            new_unittest('fill_null', test_fill_null)]
    end subroutine

    subroutine test_filter(error)
        type(error_type), allocatable, intent(out) :: error
        type(dataframe_t) :: df, out
        character(20) :: name
        character(:), allocatable :: s(:)

        df = example()
        call check(error, same(ids(df%filter(col('id') > 2)), [3, 4]), 'integer >')
        call check(error, same(ids(df%filter(col('id') >= 2 .and. col('id') < 4)), [2, 3]), '>= and <')
        call check(error, same(ids(df%filter(col('id') == 1 .or. col('id') == 4)), [1, 4]), '== or ==')
        call check(error, same(ids(df%filter(.not. col('id') <= 2)), [3, 4]), '.not.')
        call check(error, same(ids(df%filter(2 < col('id'))), [3, 4]), 'scalar on the left')
        call check(error, same(ids(df%filter(col('id') > 1.5)), [2, 3, 4]), 'integer against real32')
        call check(error, same(ids(df%filter(col('id') > 1_int64)), [2, 3, 4]), 'integer against int64')
        call check(error, same(ids(df%filter(col('id') + col('flow') > 3.0_dp)), [2, 4]), 'column arithmetic')
        call check(error, same(ids(df%filter(2 * col('id') - 1 == 5)), [3]), 'arithmetic precedence')
        call check(error, same(ids(df%filter(col('id') / 2 == 0.5)), [1]), 'division gives a real')
        call check(error, same(ids(df%filter(-col('id') < -3)), [4]), 'negation')
        call check(error, same(ids(df%filter(col('tidal'))), [1, 3, 4]), 'logical column')
        call check(error, same(ids(df%filter(col('tidal') == lit(.false.))), [2]), 'logical literal')
        call check(error, same(ids(df%filter(col('river') == 'Wye')), [2, 4]), 'string ==')
        call check(error, same(ids(df%filter(col('river') < 'T')), [3]), 'string <')
        call check(error, same(ids(df%filter(col('river') == col('river'))), [1, 2, 3, 4]), 'string columns')
        name = 'Wye'
        call check(error, same(ids(df%filter(col('river') == name)), [2, 4]), 'padded character variable')
        call check(error, same(ids(df%filter([.true., .false., .false., .true.])), [1, 4]), 'mask')

        out = df%filter(col('id') > 100)
        call check(error, all(out%shape == [0, 4]), 'no rows left')
        out = out%filter(col('river') == 'Wye')
        call check(error, out%nrows == 0, 'filter an empty dataframe')
        call out%get('river', s)
        call check(error, size(s) == 0, 'get from an empty dataframe')

        df = df%filter(col('id') > 1)
        df = df%filter(col('id') < 4)
        call check(error, same(ids(df), [2, 3]), 'assign to itself')
        call df%get('river', s)
        call check(error, s(1) == 'Wye' .and. s(2) == 'Severn', 'strings are filtered')
    end subroutine

    subroutine test_filter_nulls(error)
        type(error_type), allocatable, intent(out) :: error
        type(dataframe_t) :: df
        logical, parameter :: T = .true., F = .false.

        df = example()
        call check(error, same(ids(df%filter(col('flow') > 0.0_dp)), [1, 2, 4]), 'null comparison is dropped')
        call check(error, same(ids(df%filter(.not. col('flow') > 0.0_dp)), [integer ::]), 'so is its negation')
        call check(error, same(ids(df%filter(is_null(col('flow')))), [3]), 'is_null')
        call check(error, same(ids(df%filter(is_not_null(col('flow')))), [1, 2, 4]), 'is_not_null')
        call check(error, same(ids(df%filter(is_null(col('id')))), [integer ::]), 'is_null without nulls')

        ! All nine combinations of true, false and null
        df = dataframe_t([column_t([1, 2, 3, 4, 5, 6, 7, 8, 9], 'id'), &
                          column_t([T, T, T, F, F, F, T, T, T], 'a', valid=[T, T, T, T, T, T, F, F, F]), &
                          column_t([T, F, T, T, F, T, T, F, T], 'b', valid=[T, T, F, T, T, F, T, T, F])])
        call check(error, same(ids(df%filter(col('a') .and. col('b'))), [1]), '.and. true')
        call check(error, same(ids(df%filter(.not. (col('a') .and. col('b')))), [2, 4, 5, 6, 8]), '.and. false')
        call check(error, same(ids(df%filter(is_null(col('a') .and. col('b')))), [3, 7, 9]), '.and. null')
        call check(error, same(ids(df%filter(col('a') .or. col('b'))), [1, 2, 3, 4, 7]), '.or. true')
        call check(error, same(ids(df%filter(.not. (col('a') .or. col('b')))), [5]), '.or. false')
        call check(error, same(ids(df%filter(is_null(col('a') .or. col('b')))), [6, 8, 9]), '.or. null')
    end subroutine

    subroutine test_filter_large(error)
        !! Conditions are evaluated in blocks of 4096 rows, so check either side of that
        type(error_type), allocatable, intent(out) :: error
        integer, parameter :: sizes(*) = [0, 1, 4095, 4096, 4097, 8192, 10001]
        type(dataframe_t) :: df
        integer, allocatable :: id(:), n(:)
        real(sp), allocatable :: x(:)
        logical, allocatable :: l(:), valid(:), want(:)
        character(3), allocatable :: s(:)
        integer :: i, k, stat
        character(10) :: label

        do k = 1, size(sizes)
            write(label, '(i0)') sizes(k)
            id = [(i, i = 1, sizes(k))]
            n = mod(id * 7919, 101)
            x = real(mod(id * 31, 17), sp) / 4
            l = mod(id, 3) == 0
            valid = mod(id, 7) /= 0
            allocate(s(sizes(k)))
            do i = 1, sizes(k)
                write(s(i), '(a,i0)') 'k', mod(i, 13)
            end do
            df = dataframe_t([column_t(id, 'id'), column_t(n, 'n'), column_t(x, 'x', valid=valid), &
                              column_t(l, 'l'), column_t(s, 's', valid=valid)])

            want = n > 50 .and. valid .and. x * 2 + 1 < 6
            call check(error, same(ids(df%filter(col('n') > 50 .and. col('x') * 2 + 1 < 6)), pack(id, want)), &
                       'filter numbers, n = '//label)
            want = l .or. (valid .and. s == 'k5')
            call check(error, same(ids(df%filter(col('l') .or. col('s') == 'k5')), pack(id, want)), &
                       'filter strings, n = '//label)
            want = .not. valid .or. id == sizes(k)
            call check(error, same(ids(df%filter(is_null(col('x')) .or. col('id') == sizes(k))), pack(id, want)), &
                       'filter nulls, n = '//label)
            df = df%filter(col('n') > 50)
            call check(error, df%columns(3)%null_count == count(n > 50 .and. .not. valid), &
                       'filtered nulls, n = '//label)
            df = df%filter(col('nope') > 1, stat=stat)
            call check(error, stat /= 0, 'filter missing column, n = '//label)
            deallocate(s)
        end do
    end subroutine

    subroutine test_filter_uncopied(error)
        !! Comparisons read columns and literals in place, so check each type in later blocks,
        !! with literals on both sides and values that are used more than once
        type(error_type), allocatable, intent(out) :: error
        integer, parameter :: n = 9001
        type(dataframe_t) :: df
        integer :: i
        integer, allocatable :: id(:), a(:)
        real(dp), allocatable :: x(:)
        logical, allocatable :: v(:), l(:)

        id = [(i, i = 1, n)]
        a = mod(id * 7919, 101)
        x = mod(id * 31, 17) / 4.0_dp
        v = mod(id, 7) /= 0
        l = mod(id, 3) == 0
        df = dataframe_t([column_t(id, 'id'), column_t(a, 'i4'), column_t(int(a, int64), 'i8', valid=v), &
                          column_t(real(x, sp), 'r4', valid=v), column_t(x, 'r8'), column_t(l, 'l', valid=v)])
        call check(error, same(ids(df%filter(col('i8') > 50)), pack(id, a > 50 .and. v)), 'int64 column > literal')
        call check(error, same(ids(df%filter(50 > col('i8'))), pack(id, a < 50 .and. v)), 'literal > int64 column')
        call check(error, same(ids(df%filter(50 >= col('i4'))), pack(id, a <= 50)), 'literal >= int32 column')
        call check(error, same(ids(df%filter(2 < col('r8'))), pack(id, x > 2)), 'integer literal < real column')
        call check(error, same(ids(df%filter(2.0_dp <= col('r8'))), pack(id, x >= 2)), 'literal <= real column')
        call check(error, same(ids(df%filter(col('i8') >= 50.5_dp)), pack(id, a >= 50.5_dp .and. v)), &
                   'int64 column >= real')
        call check(error, same(ids(df%filter(col('i8') < col('r8'))), pack(id, a < x .and. v)), &
                   'int64 column < real column')
        call check(error, same(ids(df%filter(col('i8') == col('i4'))), pack(id, v)), 'int64 column == int32 column')
        call check(error, same(ids(df%filter(col('r8') /= col('r4'))), [integer ::]), &
                   'real64 column /= real32 column')
        call check(error, same(ids(df%filter(col('r8') * 2 > col('r8') + 1)), pack(id, x * 2 > x + 1)), &
                   'column used twice')
        call check(error, same(ids(df%filter(lit(1) < lit(2))), id), 'literal < literal')
        call check(error, same(ids(df%filter(lit(1) > lit(2.5_dp))), [integer ::]), 'integer literal > real literal')
        call check(error, same(ids(df%filter(col('l'))), pack(id, l .and. v)), 'logical column with nulls')
        call check(error, same(ids(df%filter(.not. col('l'))), pack(id, .not. l .and. v)), &
                   '.not. logical column with nulls')
        call check(error, same(ids(df%filter(col('l') .or. lit(.true.))), id), '.or. true ignores nulls')
        call check(error, same(ids(df%filter(col('l') /= (col('r8') > 2))), pack(id, (l .neqv. x > 2) .and. v)), &
                   'logical /=')
        call check(error, same(ids(df%filter(is_null(col('i8')) .and. col('r8') > 2)), pack(id, .not. v .and. x > 2)), &
                   'is_null of an uncopied column')
        call check(error, same(ids(df%filter(is_null(lit(1)))), [integer ::]), 'is_null of a literal')
        call check(error, same(ids(df%filter(a > 50)), pack(id, a > 50)), 'large mask')
    end subroutine

    subroutine test_filter_columns(error)
        type(error_type), allocatable, intent(out) :: error
        type(dataframe_t) :: df, out
        logical :: mask(4)
        integer :: stat
        character(200) :: msg

        df = example()
        mask = [.true., .false., .false., .true.]
        out = df%filter(col('flow') > 1, columns='river,id')
        call check(error, identical(out, two(df%filter(col('flow') > 1))), 'the condition can use other columns')
        out = df%filter(col('flow') > 1, columns=['river', 'id   '])
        call check(error, identical(out, two(df%filter(col('flow') > 1))), 'an array of names')
        out = df%filter(mask, columns='river, id')
        call check(error, identical(out, two(df%filter(mask))), 'with a mask')
        out = df%filter(mask, ['river', 'id   '])
        call check(error, identical(out, two(df%filter(mask))), 'with a mask and an array of names')
        out = df%filter(col('flow') > 1, 'nope', stat, msg)
        call check(error, stat /= 0 .and. index(msg, 'nope') > 0, 'filter to a missing column')
        out = df%filter(col('nope') > 1, 'id', stat, msg)
        call check(error, stat /= 0 .and. index(msg, 'nope') > 0, 'filter by a missing column')
        out = df%filter([.true.], ['id'], stat, msg); call check(error, stat /= 0, 'mask of the wrong size')

      contains
        function two(df) result(out)
            type(dataframe_t), intent(in) :: df
            type(dataframe_t) :: out
            out = df%select('river,id')
        end function
    end subroutine

    subroutine test_filter_errors(error)
        type(error_type), allocatable, intent(out) :: error
        type(dataframe_t) :: df, out
        integer :: stat
        character(200) :: msg

        df = example()
        out = df%filter(col('nope') > 1, stat=stat, errmsg=msg)
        call check(error, stat /= 0 .and. msg == 'no column called "nope"', 'filter by a missing column')
        out = df%filter(col('river') > 1, stat=stat, errmsg=msg)
        call check(error, stat /= 0, 'compare string with integer')
        out = df%filter(col('id') + 1, stat=stat, errmsg=msg)
        call check(error, stat /= 0, 'not a condition')
        out = df%filter(col('id') .and. col('tidal'), stat=stat, errmsg=msg)
        call check(error, stat /= 0, '.and. on an integer')
        out = df%filter([.true.], stat=stat, errmsg=msg)
        call check(error, stat /= 0, 'mask is the wrong size')
    end subroutine

    subroutine test_eval(error)
        type(error_type), allocatable, intent(out) :: error
        integer, parameter :: n = 200000
        type(dataframe_t) :: df, none
        type(column_t) :: c
        type(expr_t) :: empty
        real(dp), allocatable :: x(:)
        integer(int64), allocatable :: i8(:)
        logical, allocatable :: l(:), valid(:)
        character(:), allocatable :: s(:)
        character(200) :: msg
        integer :: i, stat
        logical, parameter :: T = .true., F = .false.

        df = dataframe_t([column_t([1, 2, 3], 'i'), column_t([1.5_dp, 0.0_dp, 4.0_dp], 'x', valid=[T, F, T]), &
                          column_t(['a ', 'bc', 'd '], 's')])
        c = df%eval(col('x') * 2)
        call c%get(x, valid=valid)
        call check(error, c%dtype == DT_REAL64 .and. c%nrows == 3 .and. c%name == '', 'eval gives an unnamed column')
        call check(error, x(1) == 3 .and. x(3) == 8 .and. all(valid .eqv. [T, F, T]), 'eval with nulls')
        c = df%eval(col('i') + 1 .as. 'next')
        call c%get(i8)
        call check(error, c%name == 'next' .and. all(i8 == [2, 3, 4]) .and. c%null_count == 0, 'eval with a name')
        c = df%eval(col('i') > 1 .and. .not. is_null(col('x')))
        call c%get(l)
        call check(error, all(l .eqv. [F, F, T]), 'eval a condition')
        c = df%eval(col('i'))
        call check(error, c%dtype == DT_INT32 .and. c%name == 'i', 'eval a plain column keeps its type and name')
        c = df%eval(col('s') .as. 't')
        call c%get(s)
        call check(error, c%name == 't' .and. all(s == ['a ', 'bc', 'd ']), 'eval a string column')
        c = df%eval(lit(7))
        call c%get(i8)
        call check(error, all(i8 == [7, 7, 7]), 'eval a constant')
        df = df%filter(col('i') > 100)
        c = df%eval(col('x') / 2)
        call check(error, c%nrows == 0 .and. c%dtype == DT_REAL64, 'eval an empty dataframe')

        df = example()
        c = df%eval(col('nope') * 2, stat, msg)
        call check(error, stat /= 0 .and. msg == 'no column called "nope"', 'eval a missing column')
        c = df%eval(col('nope'), stat, msg);        call check(error, stat /= 0, 'eval a missing plain column')
        c = df%eval(mean(col('id')), stat, msg);    call check(error, stat /= 0, 'eval an aggregate')
        c = df%eval(lit('a'), stat, msg);           call check(error, stat /= 0, 'eval a string literal')
        c = df%eval(empty, stat, msg);              call check(error, stat /= 0, 'eval an empty expression')
        c = none%eval(col('id'), stat, msg);        call check(error, stat /= 0, 'eval with no columns')
        c = df%eval(col('id') * 2, stat, msg);      call check(error, stat == 0, 'stat is zero if eval works')

        ! Enough rows for several threads
        df = dataframe_t([column_t([(i, i=1,n)], 'i'), column_t([(mod(i, 7) /= 0, i=1,n)], 'ok')])
        c = df%eval(col('i') * 0.5_dp)
        call c%get(x)
        call check(error, all(x == [(i * 0.5_dp, i=1,n)]), 'eval a large dataframe')
    end subroutine

    subroutine test_with_columns(error)
        type(error_type), allocatable, intent(out) :: error
        type(dataframe_t) :: df, out, none
        integer, allocatable :: i4(:)
        integer(int64), allocatable :: i8(:)
        real(dp), allocatable :: x(:)
        character(200) :: msg
        integer :: stat

        df = dataframe_t([column_t([1, 2, 3], 'i'), column_t([1.0_dp, 2.0_dp, 4.0_dp], 'x')])
        out = df%with_columns([col('x') * 2 .as. 'double', col('i') + 1 .as. 'next'])
        call check(error, all(out%shape == [3, 4]) .and. all(df%shape == [3, 2]), 'with_columns shape')
        call check(error, out%column_index('x') == 2 .and. out%column_index('double') == 3 &
                   .and. out%column_index('next') == 4, 'with_columns order')
        call out%get('double', x);  call check(error, all(x == [2, 4, 8]), 'with_columns values')
        call out%get('i', i4);      call check(error, all(i4 == [1, 2, 3]), 'with_columns keeps the others')

        ! Replacing i mustn't affect the expression after it
        out = df%with_columns([col('i') * 10 .as. 'i', col('i') + 1 .as. 'next'])
        call check(error, all(out%shape == [3, 3]) .and. out%column_index('i') == 1, 'replace a column')
        call out%get('i', i8);      call check(error, all(i8 == [10, 20, 30]), 'replaced values')
        call out%get('next', i8);   call check(error, all(i8 == [2, 3, 4]), 'expressions use the original columns')
        df = df%with_columns([col('i') .as. 'copy'])
        call check(error, df%ncols == 3 .and. df%columns(3)%dtype == DT_INT32, 'assign back to the same dataframe')

        out = df%with_columns([col('x') * 2], stat, msg)
        call check(error, stat /= 0 .and. msg == 'new columns need a name: use .as.', 'new column without a name')
        out = df%with_columns([col('x') .as. 'a', col('i') .as. 'a'], stat, msg)
        call check(error, stat /= 0, 'new columns with the same name')
        out = df%with_columns([col('nope') .as. 'a'], stat, msg)
        call check(error, stat /= 0, 'with_columns, missing column')
        out = none%with_columns([col('x') .as. 'a'], stat, msg)
        call check(error, stat /= 0, 'with_columns with no columns')
    end subroutine

    subroutine test_with_arrays(error)
        type(error_type), allocatable, intent(out) :: error
        type(dataframe_t) :: df, out, none
        type(column_t) :: new(2), blank(1)
        real(dp), allocatable :: x(:)
        character(:), allocatable :: s(:)
        character(200) :: msg
        integer :: stat

        df = dataframe_t([column_t([1, 2, 3], 'i'), column_t([1.0_dp, 2.0_dp, 4.0_dp], 'x')])
        new(1) = column_t([5.0_dp, 0.0_dp, 7.0_dp], 'x', valid=[.true., .false., .true.])
        new(2) = column_t(['a', 'b', 'c'], 's')
        out = df%with_columns(new)
        call check(error, all(out%shape == [3, 3]) .and. out%column_index('x') == 2 .and. out%column_index('s') == 3, &
                   'add and replace with column_t')
        call out%get('s', s);   call check(error, all(s == ['a', 'b', 'c']), 'values from a column_t')
        call out%get('x', x)
        call check(error, x(1) == 5 .and. ieee_is_nan(x(2)) .and. x(3) == 7, 'replace with a column_t')
        call df%get('x', x);    call check(error, all(x == [1, 2, 4]), 'the original is unchanged')
        new(1) = df%eval(col('i') + 1 .as. 'next')
        out = df%with_columns(new(1:1))
        call check(error, out%column_index('next') == 3, 'add a column from eval')
        out = none%with_columns(new)
        call check(error, all(out%shape == [3, 2]), 'add columns to an empty dataframe')

        new(1) = column_t([1, 2], 'short')
        out = df%with_columns(new, stat, msg)
        call check(error, stat /= 0 .and. msg == 'column "short" is a different length to the dataframe', &
                   'wrong length')
        out = df%with_columns([new(2), new(2)], stat, msg); call check(error, stat /= 0, 'the same column twice')
        out = df%with_columns(blank, stat, msg);            call check(error, stat /= 0, 'column not initialised')
        blank(1) = df%eval(col('i') + 1)
        out = df%with_columns(blank, stat, msg);            call check(error, stat /= 0, 'column without a name')
        out = df%with_columns(new(2:2), stat, msg);         call check(error, stat == 0, 'stat is zero if it works')
    end subroutine

    subroutine test_maths(error)
        type(error_type), allocatable, intent(out) :: error
        type(dataframe_t) :: df, out
        type(column_t) :: c
        real(dp), allocatable :: x(:), y(:)
        integer(int64), allocatable :: k(:)
        character(200) :: msg
        integer :: i, stat

        x = [(0.001_dp * i, i=1,10000)]     ! More than one block
        df = dataframe_t([column_t(x, 'x'), column_t([(i - 5000, i=1,10000)], 'i')])
        c = df%eval(sqrt(col('x')));    call c%get(y);  call check(error, all(y == sqrt(x)), 'sqrt')
        c = df%eval(exp(col('x')));     call c%get(y);  call check(error, all(close_to(y, exp(x))), 'exp')
        c = df%eval(log(col('x')));     call c%get(y);  call check(error, all(close_to(y, log(x))), 'log')
        c = df%eval(log10(col('x')));   call c%get(y);  call check(error, all(close_to(y, log10(x))), 'log10')
        c = df%eval(abs(-col('x')));    call c%get(y);  call check(error, all(y == x), 'abs of reals')
        c = df%eval(abs(col('i')));     call c%get(k)
        call check(error, c%dtype == DT_INT64 .and. all(k == [(abs(i - 5000), i=1,10000)]), 'abs of integers')
        c = df%eval(col('x') ** 2);     call c%get(y);  call check(error, all(close_to(y, x * x)), 'real ** integer')
        c = df%eval(col('x') ** 0.5);   call c%get(y);  call check(error, all(close_to(y, sqrt(x))), 'real ** real')
        c = df%eval(col('x') ** (-1));  call c%get(y);  call check(error, all(close_to(y, 1 / x)), 'negative power')
        c = df%eval(col('i') ** 2);     call c%get(k)
        call check(error, c%dtype == DT_INT64 .and. all(k == [((i - 5000)**2, i=1,10000)]), 'integer ** integer')
        c = df%eval(-col('i') ** 2);    call c%get(k);  call check(error, k(1) == -4999**2, 'precedence')
        out = dataframe_t([column_t([1, 2, 4], 'i')])
        c = out%eval(col('i') ** (-1)); call c%get(y)
        call check(error, all(y == [1.0_dp, 0.5_dp, 0.25_dp]), 'an integer to a negative power is real')
        c = out%eval(2 ** col('i'));    call c%get(y)
        call check(error, all(close_to(y, [2.0_dp, 4.0_dp, 16.0_dp])), 'a column of powers gives reals')
        c = out%eval(sqrt(col('i')));   call c%get(y);  call check(error, y(3) == 2, 'sqrt of integers')
        c = df%eval(sqrt(col('i')));    call c%get(y)
        call check(error, ieee_is_nan(y(1)) .and. c%null_count == 0, 'sqrt of a negative number')
        call check(error, abs(-2) == 2 .and. sqrt(4.0) == 2, 'the intrinsics still work')

        df = example()
        c = df%eval(log(col('flow')) + col('flow') ** 2)
        call check(error, c%null_count == 1 .and. .not. c%is_valid(3), 'nulls')
        call check(error, same(ids(df%filter(abs(col('id') - 3) == 1)), [2, 4]), 'in a filter')
        c = df%eval(sqrt(col('river')), stat, msg)
        call check(error, stat /= 0 .and. msg == 'cannot use sqrt on string', 'sqrt of strings')
        c = df%eval(abs(col('tidal')), stat, msg);      call check(error, stat /= 0, 'abs of logicals')
        c = df%eval(col('river') ** 2, stat, msg);      call check(error, stat /= 0, 'power of strings')
    end subroutine

    elemental logical function close_to(a, b)
        real(dp), intent(in) :: a, b
        close_to = abs(a - b) <= 1e-13_dp * abs(b)
    end function

    subroutine test_fill_null(error)
        type(error_type), allocatable, intent(out) :: error
        type(dataframe_t) :: df
        type(column_t) :: c, columns(2)
        real(dp), allocatable :: x(:)
        integer, allocatable :: k(:)
        integer(int64), allocatable :: long(:)
        logical, allocatable :: l(:), valid(:)
        character(:), allocatable :: s(:)
        character(200) :: msg
        integer :: i, stat

        df = example()
        c = df%eval(fill_null(col('flow'), 0));             call c%get(x)
        call check(error, c%null_count == 0 .and. all(x == [0.5_dp, 1.5_dp, 0.0_dp, 3.5_dp]), 'an integer')
        c = df%eval(fill_null(col('flow'), -9.5_dp));       call c%get(x)
        call check(error, x(3) == -9.5_dp, 'a real')
        c = df%eval(fill_null(col('flow'), col('id')));     call c%get(x)
        call check(error, x(3) == 3, 'another column')
        c = df%eval(fill_null(col('flow') * 2, 1) + 1);     call c%get(x)
        call check(error, all(x == [2, 4, 2, 8]), 'inside a calculation')
        call check(error, same(ids(df%filter(fill_null(col('flow'), 9) > 3)), [3, 4]), 'in a filter')

        columns(1) = column_t([1, 2, 3], 'i', valid=[.true., .false., .false.])
        columns(2) = column_t([7, 8, 9], 'j', valid=[.true., .true., .false.])
        df = dataframe_t(columns)
        c = df%eval(fill_null(col('i'), col('j')));         call c%get(k, valid)
        call check(error, c%dtype == DT_INT64 .and. all(k == [1, 8, 0]) .and. &
                   all(valid .eqv. [.true., .true., .false.]), 'a column with nulls')
        c = df%eval(fill_null(fill_null(col('i'), col('j')), 5)); call c%get(k)
        call check(error, all(k == [1, 8, 5]), 'one after another')
        columns(1) = column_t([.true., .false.], 'l', valid=[.true., .false.])
        columns(2) = column_t(['ab ', 'cde'], 's', valid=[.false., .true.])
        df = dataframe_t(columns)
        c = df%eval(fill_null(col('l'), .true.));           call c%get(l);  call check(error, all(l), 'logical')
        c = df%eval(fill_null(col('s'), 'none '));          call c%get(s)
        call check(error, all(s == ['none', 'cde ']) .and. c%chars == 'nonecde', 'strings')
        df = df%with_columns([fill_null(col('s'), 'x') .as. 't'])
        c = df%eval(fill_null(col('s'), col('t')));         call c%get(s)
        call check(error, all(s == ['x  ', 'cde']), 'strings from another column')
        c = df%eval(fill_null(col('s'), col('s')))
        call check(error, c%null_count == 1 .and. .not. c%is_valid(1), 'strings that are still null')
        c = df%eval(fill_null(col('t'), 'y'));              call c%get(s)
        call check(error, all(s == ['x  ', 'cde']), 'no nulls to fill')
        c = df%eval(fill_null(col('s'), 1), stat, msg);     call check(error, stat /= 0, 'wrong type')
        c = df%eval(fill_null(col('z'), 'a'), stat, msg);   call check(error, stat /= 0, 'missing column')
        c = df%eval(fill_null(col('s'), 'a') == 'a', stat, msg)
        call check(error, stat /= 0 .and. index(msg, 'by itself') > 0, 'strings in a calculation')

        ! Only the last block has nulls, but they must all be real
        k = [(i, i=1,100000)]
        columns(1) = column_t(k, 'i', valid=k < 99999)
        df = dataframe_t(columns(1:1))
        c = df%eval(fill_null(col('i'), 0.5));              call c%get(x)
        call check(error, all(x(:99998) == k(:99998)) .and. all(x(99999:) == 0.5_dp), 'many rows')
        c = df%eval(fill_null(col('i'), 7_int64));          call c%get(long)
        call check(error, all(long(99999:) == 7), 'int64')
    end subroutine

end module

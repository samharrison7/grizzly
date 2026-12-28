module expr_mod
    !! Expressions such as `col("flow") > 2.0`, which describe a calculation on columns
    !! without doing it. The operators are in expr_ops_mod, and eval_mod evaluates them.
    !!
    !! An expression is a flat list of tokens in postfix order. A tree of allocatable
    !! nodes would be more obvious, but it crashed under gfortran 11.
    use, intrinsic :: iso_fortran_env, only: int32, int64, real32, real64
    use datetime_mod, only: datetime_t, duration_t, to_microseconds, is_real_datetime, is_real_duration
    implicit none
    private

    public :: expr_t, token_t, col, lit, is_null, is_not_null, unary, binary, op_name
    public :: tidy_quantile
    public :: sum, mean, min, max, count, std, var, median, quantile, quartile, first_value, last_value, row_count
    public :: sqrt, exp, log, log10, abs
    public :: year_of, month_of, day_of, hour_of, minute_of, second_of, weekday_of, day_of_year, date_of
    public :: total_days, total_hours, total_minutes, total_seconds
    public :: operator(.as.)

    intrinsic :: sum, min, max, count, sqrt, exp, log, log10, abs

    integer, parameter, public :: OP_COL = 1, OP_LIT_INT = 2, OP_LIT_REAL = 3, &
        OP_LIT_LOGICAL = 4, OP_LIT_STRING = 5, OP_LIT_DATETIME = 6, OP_LIT_DURATION = 7
    integer, parameter, public :: OP_EQ = 11, OP_NE = 12, OP_LT = 13, OP_LE = 14, &
        OP_GT = 15, OP_GE = 16
    integer, parameter, public :: OP_ADD = 21, OP_SUB = 22, OP_MUL = 23, OP_DIV = 24, &
        OP_POW = 25, OP_FILL_NULL = 26
    integer, parameter, public :: OP_AND = 31, OP_OR = 32
    integer, parameter, public :: OP_NOT = 41, OP_NEG = 42, OP_IS_NULL = 43, OP_SQRT = 44, &
        OP_EXP = 45, OP_LOG = 46, OP_LOG10 = 47, OP_ABS = 48
    integer, parameter, public :: OP_YEAR = 61, OP_MONTH = 62, OP_DAY = 63, OP_HOUR = 64, &
        OP_MINUTE = 65, OP_SECOND = 66, OP_WEEKDAY = 67, OP_DAY_OF_YEAR = 68, OP_DATE = 69
        !! Parts of dates and datetimes
    integer, parameter, public :: OP_TOTAL_DAYS = 71, OP_TOTAL_HOURS = 72, OP_TOTAL_MINUTES = 73, &
        OP_TOTAL_SECONDS = 74, OP_TOTAL_MICROSECONDS = 75
        !! Durations as reals. The last is only for scans to use
    integer, parameter, public :: OP_SUM = 81, OP_MEAN = 82, OP_MIN = 83, OP_MAX = 84, &
        OP_COUNT = 85, OP_STD = 86, OP_VAR = 87, OP_MEDIAN = 88, OP_FIRST = 89, OP_LAST = 90, &
        OP_ROW_COUNT = 91, OP_QUANTILE = 92
        !! Aggregates, which must be the last thing in an expression. The token for a quantile
        !! has which one it is in r

    type :: token_t
        integer :: op = 0
        integer(int64) :: i = 0
        real(real64) :: r = 0
        logical :: l = .false.
        character(:), allocatable :: s      !! Column name or string literal
    end type

    type :: expr_t
        type(token_t), allocatable :: tokens(:)
        character(:), allocatable :: name       !! Only allocated if set by .as.
    end type

    ! Maths on each value. These add to the intrinsic functions, as do the aggregates below

    interface sqrt
        module procedure sqrt_expr
    end interface

    interface exp
        module procedure exp_expr
    end interface

    interface log
        module procedure log_expr
    end interface

    interface log10
        module procedure log10_expr
    end interface

    interface abs
        module procedure abs_expr
    end interface

    ! Aggregates for use in group_by. These add to the intrinsic functions of the same
    ! name, which still work as usual

    interface sum
        module procedure sum_expr
    end interface

    interface mean
        module procedure mean_expr
    end interface

    interface min
        module procedure min_expr
    end interface

    interface max
        module procedure max_expr
    end interface

    interface count
        module procedure count_expr
    end interface

    interface std
        module procedure std_expr
    end interface

    interface var
        module procedure var_expr
    end interface

    interface median
        module procedure median_expr
    end interface

    interface quantile
        !! `quantile(col("flow"), 0.9)` is the value that 90% of the others are below
        module procedure quantile_expr_r32, quantile_expr_r64
    end interface

    interface quartile
        !! `quartile(col("flow"), 1)` is the same as `quantile(col("flow"), 0.25)`
        module procedure quartile_expr
    end interface

    interface first_value
        !! Not just `first`, as that's a common name for variables
        module procedure first_expr
    end interface

    interface last_value
        module procedure last_expr
    end interface

    interface operator(.as.)
        !! Name the result: `mean(col("flow")) .as. "mean_flow"`
        module procedure name_expr
    end interface

    interface lit
        !! A constant. Only needed where there is no column on either side of an operator
        module procedure lit_i32, lit_i64, lit_r32, lit_r64, lit_logical, lit_string, lit_datetime, lit_duration
    end interface

  contains

    function col(name) result(e)
        !! Refer to a column by name
        character(*), intent(in) :: name
        type(expr_t) :: e
        allocate(e%tokens(1))
        e%tokens(1)%op = OP_COL
        e%tokens(1)%s = trim(name)
    end function

    function is_null(a) result(e)
        type(expr_t), intent(in) :: a
        type(expr_t) :: e
        e = unary(OP_IS_NULL, a)
    end function

    function is_not_null(a) result(e)
        type(expr_t), intent(in) :: a
        type(expr_t) :: e
        e = unary(OP_NOT, is_null(a))
    end function

    function sqrt_expr(a) result(e)
        type(expr_t), intent(in) :: a
        type(expr_t) :: e
        e = unary(OP_SQRT, a)
    end function

    function exp_expr(a) result(e)
        type(expr_t), intent(in) :: a
        type(expr_t) :: e
        e = unary(OP_EXP, a)
    end function

    function log_expr(a) result(e)
        type(expr_t), intent(in) :: a
        type(expr_t) :: e
        e = unary(OP_LOG, a)
    end function

    function log10_expr(a) result(e)
        type(expr_t), intent(in) :: a
        type(expr_t) :: e
        e = unary(OP_LOG10, a)
    end function

    function abs_expr(a) result(e)
        type(expr_t), intent(in) :: a
        type(expr_t) :: e
        e = unary(OP_ABS, a)
    end function

    ! Parts of dates and datetimes. They aren't just called `year` and so on, as those are common
    ! names for variables

    function year_of(a) result(e)
        type(expr_t), intent(in) :: a
        type(expr_t) :: e
        e = unary(OP_YEAR, a)
    end function

    function month_of(a) result(e)
        type(expr_t), intent(in) :: a
        type(expr_t) :: e
        e = unary(OP_MONTH, a)
    end function

    function day_of(a) result(e)
        type(expr_t), intent(in) :: a
        type(expr_t) :: e
        e = unary(OP_DAY, a)
    end function

    function hour_of(a) result(e)
        type(expr_t), intent(in) :: a
        type(expr_t) :: e
        e = unary(OP_HOUR, a)
    end function

    function minute_of(a) result(e)
        type(expr_t), intent(in) :: a
        type(expr_t) :: e
        e = unary(OP_MINUTE, a)
    end function

    function second_of(a) result(e)
        type(expr_t), intent(in) :: a
        type(expr_t) :: e
        e = unary(OP_SECOND, a)
    end function

    function weekday_of(a) result(e)
        type(expr_t), intent(in) :: a
        type(expr_t) :: e
        e = unary(OP_WEEKDAY, a)
    end function

    function day_of_year(a) result(e)
        type(expr_t), intent(in) :: a
        type(expr_t) :: e
        e = unary(OP_DAY_OF_YEAR, a)
    end function

    function date_of(a) result(e)
        type(expr_t), intent(in) :: a
        type(expr_t) :: e
        e = unary(OP_DATE, a)
    end function

    ! Durations as real numbers

    function total_days(a) result(e)
        type(expr_t), intent(in) :: a
        type(expr_t) :: e
        e = unary(OP_TOTAL_DAYS, a)
    end function

    function total_hours(a) result(e)
        type(expr_t), intent(in) :: a
        type(expr_t) :: e
        e = unary(OP_TOTAL_HOURS, a)
    end function

    function total_minutes(a) result(e)
        type(expr_t), intent(in) :: a
        type(expr_t) :: e
        e = unary(OP_TOTAL_MINUTES, a)
    end function

    function total_seconds(a) result(e)
        type(expr_t), intent(in) :: a
        type(expr_t) :: e
        e = unary(OP_TOTAL_SECONDS, a)
    end function

    function sum_expr(a) result(e)
        type(expr_t), intent(in) :: a
        type(expr_t) :: e
        e = unary(OP_SUM, a)
    end function

    function mean_expr(a) result(e)
        type(expr_t), intent(in) :: a
        type(expr_t) :: e
        e = unary(OP_MEAN, a)
    end function

    function min_expr(a) result(e)
        type(expr_t), intent(in) :: a
        type(expr_t) :: e
        e = unary(OP_MIN, a)
    end function

    function max_expr(a) result(e)
        type(expr_t), intent(in) :: a
        type(expr_t) :: e
        e = unary(OP_MAX, a)
    end function

    function count_expr(a) result(e)
        type(expr_t), intent(in) :: a
        type(expr_t) :: e
        e = unary(OP_COUNT, a)
    end function

    function std_expr(a) result(e)
        type(expr_t), intent(in) :: a
        type(expr_t) :: e
        e = unary(OP_STD, a)
    end function

    function var_expr(a) result(e)
        type(expr_t), intent(in) :: a
        type(expr_t) :: e
        e = unary(OP_VAR, a)
    end function

    function median_expr(a) result(e)
        type(expr_t), intent(in) :: a
        type(expr_t) :: e
        e = unary(OP_MEDIAN, a)
    end function

    function quantile_expr_r64(a, q) result(e)
        type(expr_t), intent(in) :: a
        real(real64), intent(in) :: q
        type(expr_t) :: e
        e = unary(OP_QUANTILE, a)
        e%tokens(size(e%tokens))%r = q      ! Checked when it's evaluated
    end function

    function quantile_expr_r32(a, q) result(e)
        type(expr_t), intent(in) :: a
        real(real32), intent(in) :: q
        type(expr_t) :: e
        e = quantile_expr_r64(a, tidy_quantile(q))
    end function

    pure real(real64) function tidy_quantile(q)
        !! 0.9 in single precision is really 0.89999998, which would give a slightly different
        !! answer, so round it to six decimal places
        real(real32), intent(in) :: q
        tidy_quantile = q
        if (abs(q) <= 1) tidy_quantile = nint(q * 1e6_real64) / 1e6_real64
    end function

    function quartile_expr(a, n) result(e)
        type(expr_t), intent(in) :: a
        integer, intent(in) :: n
        type(expr_t) :: e
        e = quantile_expr_r64(a, n / 4.0_real64)
    end function

    function first_expr(a) result(e)
        type(expr_t), intent(in) :: a
        type(expr_t) :: e
        e = unary(OP_FIRST, a)
    end function

    function last_expr(a) result(e)
        type(expr_t), intent(in) :: a
        type(expr_t) :: e
        e = unary(OP_LAST, a)
    end function

    function row_count() result(e)
        !! Number of rows in the group, including nulls
        type(expr_t) :: e
        allocate(e%tokens(1))
        e%tokens(1)%op = OP_ROW_COUNT
    end function

    function name_expr(a, name) result(e)
        type(expr_t), intent(in) :: a
        character(*), intent(in) :: name
        type(expr_t) :: e
        e = a
        e%name = trim(name)
    end function

    pure function op_name(op) result(name)
        !! Name of an aggregate, or empty for anything else
        integer, intent(in) :: op
        character(:), allocatable :: name
        select case (op)
        case (OP_SUM); name = 'sum'
        case (OP_MEAN); name = 'mean'
        case (OP_MIN); name = 'min'
        case (OP_MAX); name = 'max'
        case (OP_COUNT); name = 'count'
        case (OP_STD); name = 'std'
        case (OP_VAR); name = 'var'
        case (OP_MEDIAN); name = 'median'
        case (OP_QUANTILE); name = 'quantile'
        case (OP_FIRST); name = 'first_value'
        case (OP_LAST); name = 'last_value'
        case (OP_ROW_COUNT); name = 'row_count'
        case default; name = ''
        end select
    end function

    function lit_i32(x) result(e)
        integer(int32), intent(in) :: x
        type(expr_t) :: e
        e = lit_i64(int(x, int64))
    end function

    function lit_i64(x) result(e)
        integer(int64), intent(in) :: x
        type(expr_t) :: e
        allocate(e%tokens(1))
        e%tokens(1)%op = OP_LIT_INT
        e%tokens(1)%i = x
    end function

    function lit_r32(x) result(e)
        real(real32), intent(in) :: x
        type(expr_t) :: e
        e = lit_r64(real(x, real64))
    end function

    function lit_r64(x) result(e)
        real(real64), intent(in) :: x
        type(expr_t) :: e
        allocate(e%tokens(1))
        e%tokens(1)%op = OP_LIT_REAL
        e%tokens(1)%r = x
    end function

    function lit_logical(x) result(e)
        logical, intent(in) :: x
        type(expr_t) :: e
        allocate(e%tokens(1))
        e%tokens(1)%op = OP_LIT_LOGICAL
        e%tokens(1)%l = x
    end function

    function lit_string(x) result(e)
        character(*), intent(in) :: x
        type(expr_t) :: e
        allocate(e%tokens(1))
        e%tokens(1)%op = OP_LIT_STRING
        e%tokens(1)%s = x
    end function

    function lit_datetime(x) result(e)
        type(datetime_t), intent(in) :: x
        type(expr_t) :: e
        allocate(e%tokens(1))
        e%tokens(1)%op = OP_LIT_DATETIME
        e%tokens(1)%l = is_real_datetime(x)     ! If not, it's an error when it's evaluated
        if (e%tokens(1)%l) e%tokens(1)%i = to_microseconds(x)
    end function

    function lit_duration(x) result(e)
        type(duration_t), intent(in) :: x
        type(expr_t) :: e
        allocate(e%tokens(1))
        e%tokens(1)%op = OP_LIT_DURATION
        e%tokens(1)%l = is_real_duration(x)     ! As above
        if (e%tokens(1)%l) e%tokens(1)%i = to_microseconds(x)
    end function

    function unary(op, a) result(e)
        integer, intent(in) :: op
        type(expr_t), intent(in) :: a
        type(expr_t) :: e
        integer :: i, n
        n = size(a%tokens)
        allocate(e%tokens(n + 1))
        do i = 1, n
            e%tokens(i) = a%tokens(i)
        end do
        e%tokens(n+1)%op = op
    end function

    function binary(op, a, b) result(e)
        integer, intent(in) :: op
        type(expr_t), intent(in) :: a, b
        type(expr_t) :: e
        integer :: i, na, nb
        na = size(a%tokens)
        nb = size(b%tokens)
        allocate(e%tokens(na + nb + 1))
        do i = 1, na
            e%tokens(i) = a%tokens(i)
        end do
        do i = 1, nb
            e%tokens(na+i) = b%tokens(i)
        end do
        e%tokens(na+nb+1)%op = op
    end function

end module

module dataframe_mod
    !! A dataframe: an ordered set of named columns, all with the same number of rows.
    !! A dataframe owns its columns, so assigning one to another copies the data.
    use, intrinsic :: iso_fortran_env, only: int8, int32, int64, real32, real64, output_unit
    use, intrinsic :: ieee_arithmetic, only: ieee_value, ieee_quiet_nan
    use column_mod
    use datetime_mod, only: datetime_t, duration_t, ONE_DAY
    use expr_mod, only: expr_t, col, unary, mean, std, min, max, median, quantile, tidy_quantile, OP_COL, OP_SUM, &
        OP_MEAN, OP_MIN, OP_MAX, OP_STD, OP_VAR, OP_MEDIAN
    use eval_mod, only: eval_mask, eval_column
    use order_mod, only: sort_rows
    use group_mod, only: plan_t, make_groups, one_group
    use aggregate_mod, only: aggregate
    use join_mod, only: match_rows, key_t, JOIN_KINDS
    use csv_writer_mod, only: csv_writer_t, open_writer, write_rows, close_writer
    use parallel_mod, only: threads_for, block_start
    use print_mod, only: table_t, rows_to_show, page_width, is_style, default_style, write_table, show_table
    use notebook_mod, only: IN_NOTEBOOK
    use errors_mod, only: raise, clear_error
    implicit none
    private

    public :: dataframe_t, concat, move_column, move_columns, move_frame, stack
    public :: longest_name      !! Only for names(). LFortran 0.71 can't link with --fast if it's private

    type :: ref_t
        type(column_t), pointer :: column => null()
    end type

    type :: dataframe_t
        type(column_t), allocatable :: columns(:)
        integer :: ncols = 0, nrows = 0
        integer :: shape(2) = 0
      contains
        procedure :: column_index
        procedure, private :: filter_expr, filter_mask, filter_expr_many, filter_mask_many
        generic :: filter => filter_expr, filter_mask, filter_expr_many, filter_mask_many
            !! `df%filter(col("x") > 1)` or `df%filter(mask)` give a new dataframe with only
            !! the rows where the condition is true. Rows where it is null are dropped.
            !! `df%filter(col("x") > 1, columns="river,flow")` also only keeps these columns
        procedure :: eval => eval_expr
            !! `df%eval(col("x") * 2)` gives a new column. It has no name, unless given one
            !! with .as.
        procedure, private :: with_expressions, with_arrays
        generic :: with_columns => with_expressions, with_arrays
            !! `df%with_columns([col("x") * 2 .as. "double"])` or `df%with_columns(columns)`,
            !! where columns is an array of column_t, give a new dataframe with extra
            !! columns. If there's already a column with that name, it is replaced
        procedure, private :: select_one, select_many
        generic :: select => select_one, select_many
            !! `df%select("river,flow")` or `df%select(["river", "flow "])` give a new
            !! dataframe with only these columns, in this order
        procedure, private :: drop_one, drop_many
        generic :: drop => drop_one, drop_many
            !! `df%drop("river,flow")` gives a new dataframe without these columns
        procedure, private :: rename_one, rename_many
        generic :: rename => rename_one, rename_many
            !! `df%rename("flow", "discharge")` or `df%rename(["a", "b"], ["c", "d"])` give a
            !! new dataframe with different column names
        procedure, private :: add_expressions, add_arrays
        generic :: add_columns => add_expressions, add_arrays
            !! `call df%add_columns([col("x") * 2 .as. "double"])` does the same as
            !! with_columns, but changes the dataframe rather than copying it
        procedure, private :: keep_one, keep_many
        generic :: keep_columns => keep_one, keep_many
            !! `call df%keep_columns("river,flow")` is select, but without a copy
        procedure, private :: remove_one, remove_many
        generic :: drop_columns => remove_one, remove_many
            !! `call df%drop_columns("river,flow")` is drop, but without a copy
        procedure, private :: relabel_one, relabel_many
        generic :: rename_columns => relabel_one, relabel_many
            !! `call df%rename_columns("flow", "discharge")` is rename, but without a copy
        procedure :: names => column_names
            !! `df%names()` is an array of the column names, padded to the longest
        procedure, private :: drop_nulls_one, drop_nulls_many
        generic :: drop_nulls => drop_nulls_one, drop_nulls_many
            !! `df%drop_nulls()` gives a new dataframe without the rows that have any nulls.
            !! `df%drop_nulls("river,flow")` only looks at these columns
        procedure :: head => head_of
            !! `df%head(10)` gives a new dataframe with only the first 10 rows, or 5 by default.
            !! If there are fewer than that, it has all of them. `df%head(-10)` is all but the last 10
        procedure :: tail => tail_of
            !! `df%tail(10)` is the same for the last rows, which stay in the same order.
            !! `df%tail(-10)` is all but the first 10
        procedure, private :: sort_one, sort_many
        generic :: sort => sort_one, sort_many
            !! `df%sort("site,date")` or `df%sort(["site", "date"], descending=[.true., .false.])`
            !! give a sorted copy. Equal rows stay in order. Nulls are always last
        procedure, private :: group_by_one, group_by_many
        generic :: group_by => group_by_one, group_by_many
            !! `df%group_by("site", [mean(col("flow")), row_count()])` gives one row for each
            !! distinct key, in the order that they first appear. Null is a key like any other.
            !! Results are called e.g. flow_mean, unless named with .as.
        procedure :: aggregate => aggregate_all
            !! `df%aggregate([mean(col("flow")), row_count()])` gives a dataframe with one row,
            !! that summarises the whole dataframe
        procedure :: sum => sum_of
            !! `df%sum("flow")`, and the same for the rest of these, give a single real64. Nulls
            !! are ignored. The result is NaN if there aren't enough values
        procedure :: mean => mean_of
        procedure :: min => min_of
        procedure :: max => max_of
        procedure :: std => std_of
        procedure :: var => var_of
        procedure :: median => median_of
        procedure, private :: quantile_r32, quantile_r64
        generic :: quantile => quantile_r32, quantile_r64
            !! `df%quantile("flow", 0.9)` is the value that 90% of the others are below
        procedure :: quartile => quartile_of
            !! `df%quartile("flow", 1)` is the same as `df%quantile("flow", 0.25)`
        procedure :: describe
            !! `print *, df%describe()` shows the count, mean, quartiles and so on of every column
        procedure :: count => count_of
            !! `df%count("flow")` is the number of values that aren't null, as an integer
        procedure, private :: join_one, join_many
        generic :: join => join_one, join_many
            !! `df%join(other, "site,date", how="left")` gives a new dataframe with the columns
            !! of both, matching rows that have the same values in the key columns. `how` is
            !! inner (the default), left, full, semi or anti
        procedure, private :: view_i32, view_i64, view_r32, view_r64, view_bool
        generic :: view => view_i32, view_i64, view_r32, view_r64, view_bool
            !! `call df%view(name, p, valid, stat, errmsg)` points p at the data in a column,
            !! without copying it, so assigning to p changes the dataframe. The dataframe
            !! must be a `target`, and p is only usable until it is next assigned to. The
            !! types must match exactly. It is an error not to ask for `valid` if there are
            !! nulls, which are zero or false in p
        procedure, private :: get_i32, get_i64, get_r32, get_r64, get_bool, get_string, get_datetime, get_duration
        generic :: get => get_i32, get_i64, get_r32, get_r64, get_bool, get_string, get_datetime, get_duration
            !! `call df%get(name, x, valid, stat, errmsg)` copies a column to the allocatable
            !! array x, converting to its type if no information is lost. Nulls become NaN
            !! in reals. For other types, it is an error not to ask for `valid` if there
            !! are nulls
        procedure :: write_csv
            !! `call df%write_csv("out.csv")` writes a CSV file
        procedure :: print => print_df
            !! `call df%print(rows, width, style, unit)` prints a table. Long ones are cut to the
            !! first and last rows and columns, unless rows or width are -1. style is box,
            !! plain or html
        procedure, private :: write => write_df
        generic :: write(formatted) => write
    end type

    interface dataframe_t
        module procedure init
    end interface

  contains

    function init(columns, stat, errmsg) result(self)
        !! Create a dataframe from an array of columns
        type(column_t), intent(in) :: columns(:)
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        type(dataframe_t) :: self
        type(column_t), allocatable :: copy(:)
        integer :: j

        allocate(copy(size(columns)))
        call copy_some(columns, [(j, j=1,size(columns))], copy)
        call move_columns(copy, self, stat, errmsg)
    end function

    subroutine move_columns(columns, self, stat, errmsg)
        !! As dataframe_t(columns), but takes the columns rather than copying them
        type(column_t), allocatable, intent(inout) :: columns(:)
        type(dataframe_t), intent(inout) :: self
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        character(:), allocatable :: err

        call clear_error(stat)
        call check_columns(columns, err)
        if (len(err) > 0) then
            call raise(err, stat, errmsg)
            return
        end if
        call move_alloc(columns, self%columns)
        call set_shape(self)
    end subroutine

    subroutine check_columns(columns, err)
        !! Can these columns make a dataframe? If so, err is empty
        type(column_t), intent(in) :: columns(:)
        character(:), allocatable, intent(out) :: err
        integer :: i, j

        err = ''
        if (size(columns) == 0) err = 'a dataframe needs at least one column'
        do j = 1, size(columns)
            if (.not. allocated(columns(j)%name)) then
                err = 'a column has not been initialised'
                return
            end if
            if (columns(j)%nrows /= columns(1)%nrows) then
                err = 'column "'//columns(j)%name//'" is a different length to column "'//columns(1)%name//'"'
                return
            end if
            do i = 1, j - 1
                if (columns(i)%name == columns(j)%name) then
                    err = 'more than one column is called "'//columns(j)%name//'"'
                    return
                end if
            end do
        end do
    end subroutine

    subroutine copy_some(from, which, to)
        !! Copy column which(j) to to(j), using threads. If it's 0, leave to(j) alone
        type(column_t), intent(in) :: from(:)
        integer, intent(in) :: which(:)
        type(column_t), intent(inout) :: to(:)
        integer(int64) :: total
        integer :: j, nt

        if (size(which) == 0) return        ! Flang 20 and 21 crash if the parallel loop has nothing to do
        total = 0
        do j = 1, size(which)
            if (which(j) > 0) total = total + from(which(j))%nrows
        end do
        nt = threads_for(int(min(total, int(huge(1), int64))))
        ! With lots of columns, or short ones, each thread copies whole columns. Otherwise
        ! copy_column shares out the rows
        if (total / max(size(which), 1) >= 50000 .and. size(which) < 4 * nt) nt = 1
        !$omp parallel do schedule(static, 1) num_threads(nt) if(nt > 1)
        do j = 1, size(which)
            if (which(j) > 0) call copy_column(from(which(j)), to(j))
        end do
        !$omp end parallel do
    end subroutine

    subroutine set_shape(self)
        type(dataframe_t), intent(inout) :: self
        self%ncols = size(self%columns)
        self%nrows = self%columns(1)%nrows
        self%shape = [self%nrows, self%ncols]
    end subroutine

    pure integer function column_index(self, name)
        !! Position of the named column, or 0 if there isn't one
        class(dataframe_t), intent(in) :: self
        character(*), intent(in) :: name
        integer :: j
        column_index = 0
        do j = 1, self%ncols
            if (self%columns(j)%name == name) column_index = j
        end do
    end function

    function filter_expr(self, condition, columns, stat, errmsg) result(out)
        class(dataframe_t), intent(in) :: self
        type(expr_t), intent(in) :: condition
        character(*), intent(in), optional :: columns
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        type(dataframe_t) :: out
        integer, allocatable :: wanted(:)
        if (present(columns)) then
            call find_list(self, columns, wanted, stat, errmsg)
        else
            call find_every(self, wanted, stat, errmsg)
        end if
        if (allocated(wanted)) call filter_columns(self, condition, wanted, out, stat, errmsg)
    end function

    function filter_expr_many(self, condition, columns, stat, errmsg) result(out)
        class(dataframe_t), intent(in) :: self
        type(expr_t), intent(in) :: condition
        character(*), intent(in) :: columns(:)
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        type(dataframe_t) :: out
        integer, allocatable :: wanted(:)
        call find_all(self, columns, wanted, stat, errmsg)
        if (allocated(wanted)) call filter_columns(self, condition, wanted, out, stat, errmsg)
    end function

    function filter_mask(self, mask, columns, stat, errmsg) result(out)
        class(dataframe_t), intent(in) :: self
        logical, intent(in) :: mask(:)
        character(*), intent(in), optional :: columns
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        type(dataframe_t) :: out
        integer, allocatable :: wanted(:)
        if (present(columns)) then
            call find_list(self, columns, wanted, stat, errmsg)
        else
            call find_every(self, wanted, stat, errmsg)
        end if
        if (allocated(wanted)) call mask_columns(self, mask, wanted, out, stat, errmsg)
    end function

    function filter_mask_many(self, mask, columns, stat, errmsg) result(out)
        class(dataframe_t), intent(in) :: self
        logical, intent(in) :: mask(:)
        character(*), intent(in) :: columns(:)
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        type(dataframe_t) :: out
        integer, allocatable :: wanted(:)
        call find_all(self, columns, wanted, stat, errmsg)
        if (allocated(wanted)) call mask_columns(self, mask, wanted, out, stat, errmsg)
    end function

    subroutine find_every(self, wanted, stat, errmsg)
        !! The positions of all of the columns, for a filter
        class(dataframe_t), intent(in) :: self
        integer, allocatable, intent(out) :: wanted(:)
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        integer :: j
        call clear_error(stat)
        if (allocated(self%columns)) then
            wanted = [(j, j=1,self%ncols)]
        else
            call raise('cannot filter a dataframe with no columns', stat, errmsg)
        end if
    end subroutine

    subroutine filter_columns(self, condition, wanted, out, stat, errmsg)
        !! Some of the columns, for the rows where the condition is true
        class(dataframe_t), intent(in) :: self
        type(expr_t), intent(in) :: condition
        integer, intent(in) :: wanted(:)
        type(dataframe_t), intent(inout) :: out
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        integer(int8), allocatable :: mask(:)
        call eval_mask(self%columns, self%nrows, condition, mask, stat, errmsg)
        if (allocated(mask)) call take_rows(self, mask, out, wanted)
    end subroutine

    subroutine mask_columns(self, mask, wanted, out, stat, errmsg)
        class(dataframe_t), intent(in) :: self
        logical, intent(in) :: mask(:)
        integer, intent(in) :: wanted(:)
        type(dataframe_t), intent(inout) :: out
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        integer(int8), allocatable :: mask8(:)
        integer :: i

        if (size(mask) /= self%nrows) then
            call raise('the mask must have one element per row', stat, errmsg)
            return
        end if
        allocate(mask8(size(mask)))
        !$omp parallel do num_threads(threads_for(size(mask)))
        do i = 1, size(mask)
            mask8(i) = merge(1_int8, 0_int8, mask(i))
        end do
        !$omp end parallel do
        call take_rows(self, mask8, out, wanted)
    end subroutine

    function eval_expr(self, expression, stat, errmsg) result(out)
        class(dataframe_t), intent(in) :: self
        type(expr_t), intent(in) :: expression
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        type(column_t) :: out
        character(:), allocatable :: err

        call clear_error(stat)
        call make_column(self, expression, out, err)
        if (len(err) > 0) call raise(err, stat, errmsg)
    end function

    function with_expressions(self, expressions, stat, errmsg) result(out)
        !! All of the expressions use the original columns, even if some are being replaced
        class(dataframe_t), intent(in) :: self
        type(expr_t), intent(in) :: expressions(:)
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        type(dataframe_t) :: out
        type(column_t), allocatable :: new(:)
        character(:), allocatable :: err

        call clear_error(stat)
        call make_columns(self, expressions, new, err)
        if (len(err) == 0) call copy_and_add(self, new, out, err)
        if (len(err) > 0) call raise(err, stat, errmsg)
    end function

    function with_arrays(self, columns, stat, errmsg) result(out)
        class(dataframe_t), intent(in) :: self
        type(column_t), intent(in) :: columns(:)
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        type(dataframe_t) :: out
        type(column_t), allocatable :: new(:)
        character(:), allocatable :: err
        integer :: j

        call clear_error(stat)
        allocate(new(size(columns)))
        call copy_some(columns, [(j, j=1,size(columns))], new)
        call copy_and_add(self, new, out, err)
        if (len(err) > 0) call raise(err, stat, errmsg)
    end function

    subroutine add_expressions(self, expressions, stat, errmsg)
        !! All of the expressions use the original columns, even if some are being replaced. If
        !! there's an error, nothing changes
        class(dataframe_t), intent(inout) :: self
        type(expr_t), intent(in) :: expressions(:)
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        type(column_t), allocatable :: new(:)
        character(:), allocatable :: err

        call clear_error(stat)
        call make_columns(self, expressions, new, err)
        if (len(err) == 0) call move_and_add(self, new, err)
        if (len(err) > 0) call raise(err, stat, errmsg)
    end subroutine

    subroutine add_arrays(self, columns, stat, errmsg)
        class(dataframe_t), intent(inout) :: self
        type(column_t), intent(in) :: columns(:)
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        type(column_t), allocatable :: new(:)
        character(:), allocatable :: err
        integer :: j

        call clear_error(stat)
        allocate(new(size(columns)))
        call copy_some(columns, [(j, j=1,size(columns))], new)
        call move_and_add(self, new, err)
        if (len(err) > 0) call raise(err, stat, errmsg)
    end subroutine

    subroutine make_columns(self, expressions, new, err)
        !! Evaluate expressions to new columns, which must have names
        class(dataframe_t), intent(in) :: self
        type(expr_t), intent(in) :: expressions(:)
        type(column_t), allocatable, intent(out) :: new(:)
        character(:), allocatable, intent(out) :: err
        integer :: k

        err = ''
        allocate(new(size(expressions)))
        do k = 1, size(expressions)
            call make_column(self, expressions(k), new(k), err)
            if (len(err) > 0) return
            if (len(new(k)%name) == 0) then
                err = 'new columns need a name: use .as.'
                return
            end if
        end do
    end subroutine

    subroutine place_columns(self, new, position, n, err)
        !! Where each new column goes, and how many columns there are then. If there's already a
        !! column with the same name, it takes its place
        class(dataframe_t), intent(in) :: self
        type(column_t), intent(in) :: new(:)
        integer, allocatable, intent(out) :: position(:)
        integer, intent(out) :: n
        character(:), allocatable, intent(out) :: err
        integer :: i, k

        err = ''
        allocate(position(size(new)))
        n = self%ncols
        do k = 1, size(new)
            if (.not. allocated(new(k)%name)) then
                err = 'a column has not been initialised'
            else if (len(new(k)%name) == 0) then
                err = 'new columns need a name'
            else if (self%ncols > 0 .and. new(k)%nrows /= self%nrows) then
                err = 'column "'//new(k)%name//'" is a different length to the dataframe'
            else
                do i = 1, k - 1
                    if (new(i)%name == new(k)%name) err = 'more than one new column is called "'//new(k)%name//'"'
                end do
            end if
            if (len(err) > 0) return
            position(k) = self%column_index(new(k)%name)
            if (position(k) == 0) then
                n = n + 1
                position(k) = n
            end if
        end do
        ! Only possible if self was empty
        do k = 2, size(new)
            if (new(k)%nrows /= new(1)%nrows) then
                err = 'column "'//new(k)%name//'" is a different length to column "'//new(1)%name//'"'
                return
            end if
        end do
        if (n == 0) err = 'a dataframe needs at least one column'
    end subroutine

    subroutine copy_and_add(self, new, out, err)
        !! Dataframe with extra columns, which are moved from `new`
        class(dataframe_t), intent(in) :: self
        type(column_t), intent(inout) :: new(:)
        type(dataframe_t), intent(inout) :: out
        character(:), allocatable, intent(out) :: err
        integer, allocatable :: position(:)
        integer :: j, k, n

        call place_columns(self, new, position, n, err)
        if (len(err) > 0) return
        allocate(out%columns(n))
        if (self%ncols > 0) then        ! Don't copy any that are being replaced
            call copy_some(self%columns, [(merge(0, j, any(position == j)), j=1,self%ncols)], out%columns)
        end if
        do k = 1, size(new)
            call move_column(new(k), out%columns(position(k)))
        end do
        call set_shape(out)
    end subroutine

    subroutine move_and_add(self, new, err)
        !! Add columns to a dataframe, moving them from `new`
        class(dataframe_t), intent(inout) :: self
        type(column_t), intent(inout) :: new(:)
        character(:), allocatable, intent(out) :: err
        type(column_t), allocatable :: columns(:)
        integer, allocatable :: position(:)
        integer :: j, k, n

        call place_columns(self, new, position, n, err)
        if (len(err) > 0) return
        if (n > self%ncols) then
            allocate(columns(n))
            do j = 1, self%ncols
                call move_column(self%columns(j), columns(j))
            end do
            call move_alloc(columns, self%columns)
        end if
        do k = 1, size(new)
            call move_column(new(k), self%columns(position(k)))
        end do
        call set_shape(self)
    end subroutine

    subroutine make_column(self, expression, out, err)
        !! Evaluate an expression to a new column. err is empty if it worked
        class(dataframe_t), intent(in) :: self
        type(expr_t), intent(in) :: expression
        type(column_t), intent(out) :: out
        character(:), allocatable, intent(out) :: err
        integer :: j

        err = ''
        if (.not. allocated(self%columns)) then
            err = 'cannot use an expression on a dataframe with no columns'
            return
        else if (.not. allocated(expression%tokens)) then
            err = 'the expression is empty'
            return
        end if
        j = 0
        if (size(expression%tokens) == 1 .and. expression%tokens(1)%op == OP_COL) then
            j = self%column_index(expression%tokens(1)%s)
        end if
        if (j > 0) then
            call copy_column(self%columns(j), out)      ! Evaluating it would turn int32 into int64
        else
            call eval_column(self%columns, self%nrows, expression%tokens, out, err)
        end if
        if (len(err) == 0 .and. allocated(expression%name)) out%name = expression%name
    end subroutine

    subroutine take_rows(self, mask, out, wanted)
        !! Dataframe of the rows where the mask is 1 and not 0. If given, only take the columns in
        !! the `wanted` positions
        class(dataframe_t), intent(in) :: self
        integer(int8), contiguous, intent(in) :: mask(:)
        type(dataframe_t), intent(inout) :: out
        integer, intent(in), optional :: wanted(:)
        integer, allocatable :: rows(:), before(:)
        integer :: i, k, n, last, nt

        ! Count the rows wanted from each block, to know where they go
        nt = threads_for(size(mask))
        allocate(before(nt + 1), source=0)
        !$omp parallel do num_threads(nt)
        do k = 1, nt
            before(k+1) = sum(int(mask(block_start(size(mask), nt, k):block_start(size(mask), nt, k + 1) - 1)))
        end do
        !$omp end parallel do
        do k = 1, nt
            before(k+1) = before(k+1) + before(k)
        end do

        ! Write every row number but only move on if it's wanted, as the CPU can't predict
        ! a branch on the mask
        allocate(rows(before(nt + 1)))
        !$omp parallel do private(i, n, last) num_threads(nt)
        do k = 1, nt
            n = before(k) + 1
            last = before(k+1)
            do i = block_start(size(mask), nt, k), block_start(size(mask), nt, k + 1) - 1
                if (n > last) exit
                rows(n) = i
                n = n + mask(i)
            end do
        end do
        !$omp end parallel do
        if (.not. present(wanted)) then
            call take(self, rows, out)
            return
        end if
        allocate(out%columns(size(wanted)))
        do i = 1, size(wanted)
            call self%columns(wanted(i))%take(rows, out%columns(i))
        end do
        call set_shape(out)
    end subroutine

    subroutine take(self, rows, out)
        !! Dataframe of the given rows, in the given order
        class(dataframe_t), intent(in) :: self
        integer, intent(in) :: rows(:)
        type(dataframe_t), intent(inout) :: out
        integer :: j

        allocate(out%columns(self%ncols))
        do j = 1, self%ncols
            call self%columns(j)%take(rows, out%columns(j))
        end do
        call set_shape(out)
    end subroutine

    subroutine clear(column)
        !! Free the memory
        type(column_t), intent(out) :: column
        column%nrows = 0
    end subroutine

    subroutine move_frame(from, to)
        !! As to = from, but without copying the data
        type(dataframe_t), intent(inout) :: from, to
        call move_alloc(from%columns, to%columns)
        call set_shape(to)
    end subroutine

    subroutine stack(parts, out)
        !! Put the rows of several dataframes together. They must all have the same columns.
        !! The parts are deallocated along the way, to limit how much memory is needed
        type(dataframe_t), intent(inout), target :: parts(:)
        type(dataframe_t), intent(inout) :: out
        type(column_t), allocatable :: columns(:)
        type(ref_t) :: from(size(parts))
        integer :: j, k

        if (size(parts) == 1) then
            call move_frame(parts(1), out)
            return
        end if
        allocate(columns(parts(1)%ncols))
        do j = 1, size(columns)
            do k = 1, size(parts)
                from(k)%column => parts(k)%columns(j)
            end do
            call stack_columns(from, columns(j))
            do k = 1, size(parts)
                call clear(parts(k)%columns(j))
            end do
        end do
        call move_alloc(columns, out%columns)
        call set_shape(out)
    end subroutine

    subroutine stack_columns(from, out)
        !! One column with the rows of several others, which must have the same type. It has the
        !! name of the first
        type(ref_t), intent(in) :: from(:)
        type(column_t), intent(inout) :: out
        integer :: rows(size(from) + 1)                 !! Rows before each one
        integer(int64) :: chars(size(from) + 1)         !! Characters before each one
        integer :: k, n

        rows(1) = 0
        chars(1) = 0
        out%null_count = 0
        do k = 1, size(from)
            associate (column => from(k)%column)
                rows(k+1) = rows(k) + column%nrows
                chars(k+1) = chars(k)
                if (column%dtype == DT_STRING) chars(k+1) = chars(k) + column%offsets(column%nrows+1)
                out%null_count = out%null_count + column%null_count
            end associate
        end do
        n = rows(size(rows))
        out%name = from(1)%column%name
        out%dtype = from(1)%column%dtype
        out%nrows = n
        select case (out%dtype)
        case (DT_INT32, DT_DATE);   allocate(out%i32(n))
        case (DT_INT64, DT_DATETIME, DT_DURATION); allocate(out%i64(n))
        case (DT_REAL32);  allocate(out%r32(n))
        case (DT_REAL64);  allocate(out%r64(n))
        case (DT_LOGICAL); allocate(out%bool(n))
        case (DT_STRING)
            allocate(out%offsets(n + 1))
            out%offsets(1) = 0
            allocate(character(len=chars(size(chars))) :: out%chars)
        end select
        if (out%null_count > 0) then
            allocate(out%validity((n + 7) / 8), source=0_int8)
            do k = 1, size(from)
                call append_validity(from(k)%column%validity, from(k)%column%nrows, rows(k), out%validity)
            end do
        end if
        if (size(from) < threads_for(n)) then       ! Better to share out the rows of each one
            do k = 1, size(from)
                call stack_column(from(k)%column, rows(k), chars(k), out)
            end do
        else
            !$omp parallel do schedule(static, 1) num_threads(threads_for(n))
            do k = 1, size(from)
                call stack_column(from(k)%column, rows(k), chars(k), out)
            end do
            !$omp end parallel do
        end if
    end subroutine

    function select_one(self, name, stat, errmsg) result(out)
        class(dataframe_t), intent(in) :: self
        character(*), intent(in) :: name
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        type(dataframe_t) :: out
        integer, allocatable :: found(:)
        call find_list(self, name, found, stat, errmsg)
        if (allocated(found)) call copy_columns(self, found, out, stat, errmsg)
    end function

    function select_many(self, names, stat, errmsg) result(out)
        class(dataframe_t), intent(in) :: self
        character(*), intent(in) :: names(:)
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        type(dataframe_t) :: out
        integer, allocatable :: found(:)
        call find_all(self, names, found, stat, errmsg)
        if (allocated(found)) call copy_columns(self, found, out, stat, errmsg)
    end function

    subroutine copy_columns(self, positions, out, stat, errmsg)
        !! Dataframe of the columns in these positions
        class(dataframe_t), intent(in) :: self
        integer, intent(in) :: positions(:)
        type(dataframe_t), intent(inout) :: out
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        type(column_t), allocatable :: columns(:)
        allocate(columns(size(positions)))
        call copy_some(self%columns, positions, columns)
        call move_columns(columns, out, stat, errmsg)
    end subroutine

    subroutine keep_one(self, name, stat, errmsg)
        class(dataframe_t), intent(inout) :: self
        character(*), intent(in) :: name
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        integer, allocatable :: found(:)
        call find_list(self, name, found, stat, errmsg)
        if (allocated(found)) call keep(self, found, stat, errmsg)
    end subroutine

    subroutine keep_many(self, names, stat, errmsg)
        class(dataframe_t), intent(inout) :: self
        character(*), intent(in) :: names(:)
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        integer, allocatable :: found(:)
        call find_all(self, names, found, stat, errmsg)
        if (allocated(found)) call keep(self, found, stat, errmsg)
    end subroutine

    subroutine keep(self, positions, stat, errmsg)
        !! Only keep the columns in these positions, in this order
        class(dataframe_t), intent(inout) :: self
        integer, intent(in) :: positions(:)
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        type(column_t), allocatable :: columns(:)
        integer :: k

        if (size(positions) == 0) call raise('a dataframe needs at least one column', stat, errmsg)
        if (size(positions) == 0) return
        do k = 1, size(positions)
            if (.not. any(positions(:k-1) == positions(k))) cycle
            call raise('more than one column is called "'//self%columns(positions(k))%name//'"', stat, errmsg)
            return
        end do
        allocate(columns(size(positions)))
        do k = 1, size(positions)
            call move_column(self%columns(positions(k)), columns(k))
        end do
        call move_alloc(columns, self%columns)
        call set_shape(self)
    end subroutine

    function drop_one(self, name, stat, errmsg) result(out)
        class(dataframe_t), intent(in) :: self
        character(*), intent(in) :: name
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        type(dataframe_t) :: out
        integer, allocatable :: found(:)
        call find_list(self, name, found, stat, errmsg)
        if (allocated(found)) call copy_others(self, found, out, stat, errmsg)
    end function

    function drop_many(self, names, stat, errmsg) result(out)
        class(dataframe_t), intent(in) :: self
        character(*), intent(in) :: names(:)
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        type(dataframe_t) :: out
        integer, allocatable :: found(:)
        call find_all(self, names, found, stat, errmsg)
        if (allocated(found)) call copy_others(self, found, out, stat, errmsg)
    end function

    subroutine copy_others(self, positions, out, stat, errmsg)
        !! Dataframe of the columns that aren't in these positions
        class(dataframe_t), intent(in) :: self
        integer, intent(in) :: positions(:)
        type(dataframe_t), intent(inout) :: out
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        call copy_columns(self, others(self, positions), out, stat, errmsg)
    end subroutine

    function others(self, positions)
        !! The positions that aren't in this list
        class(dataframe_t), intent(in) :: self
        integer, intent(in) :: positions(:)
        integer, allocatable :: others(:)
        integer :: j
        others = pack([(j, j=1,self%ncols)], [(all(positions /= j), j=1,self%ncols)])
    end function

    subroutine remove_one(self, name, stat, errmsg)
        class(dataframe_t), intent(inout) :: self
        character(*), intent(in) :: name
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        integer, allocatable :: found(:)
        call find_list(self, name, found, stat, errmsg)
        if (allocated(found)) call keep(self, others(self, found), stat, errmsg)
    end subroutine

    subroutine remove_many(self, names, stat, errmsg)
        class(dataframe_t), intent(inout) :: self
        character(*), intent(in) :: names(:)
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        integer, allocatable :: found(:)
        call find_all(self, names, found, stat, errmsg)
        if (allocated(found)) call keep(self, others(self, found), stat, errmsg)
    end subroutine

    function rename_one(self, old, new, stat, errmsg) result(out)
        class(dataframe_t), intent(in) :: self
        character(*), intent(in) :: old, new
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        type(dataframe_t) :: out
        out = rename_many(self, [old], [new], stat, errmsg)
    end function

    function rename_many(self, old, new, stat, errmsg) result(out)
        !! All of the old names are the original ones, so two columns can swap names
        class(dataframe_t), intent(in) :: self
        character(*), intent(in) :: old(:), new(:)
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        type(dataframe_t) :: out
        type(column_t), allocatable :: labels(:), columns(:)
        integer :: j

        call make_labels(self, old, new, labels, stat, errmsg)
        if (.not. allocated(labels)) return
        allocate(columns(self%ncols))
        call copy_some(self%columns, [(j, j=1,self%ncols)], columns)
        do j = 1, self%ncols
            columns(j)%name = labels(j)%name
        end do
        call move_columns(columns, out, stat, errmsg)
    end function

    subroutine relabel_one(self, old, new, stat, errmsg)
        class(dataframe_t), intent(inout) :: self
        character(*), intent(in) :: old, new
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        call relabel_many(self, [old], [new], stat, errmsg)
    end subroutine

    subroutine relabel_many(self, old, new, stat, errmsg)
        class(dataframe_t), intent(inout) :: self
        character(*), intent(in) :: old(:), new(:)
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        type(column_t), allocatable :: labels(:)
        integer :: j

        call make_labels(self, old, new, labels, stat, errmsg)
        if (.not. allocated(labels)) return
        do j = 1, self%ncols
            self%columns(j)%name = labels(j)%name
        end do
    end subroutine

    subroutine make_labels(self, old, new, labels, stat, errmsg)
        !! What the columns are called after renaming some of them, as columns without any data.
        !! Not allocated if there was an error
        class(dataframe_t), intent(in) :: self
        character(*), intent(in) :: old(:), new(:)
        type(column_t), allocatable, intent(out) :: labels(:)
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        type(column_t), allocatable :: tmp(:)
        character(:), allocatable :: err
        integer, allocatable :: found(:)
        integer :: j, k

        call clear_error(stat)
        if (size(old) /= size(new)) then
            call raise('rename needs the same number of old and new names', stat, errmsg)
            return
        end if
        call find_all(self, old, found, stat, errmsg)
        if (.not. allocated(found)) return
        do k = 1, size(found)
            if (any(found(:k-1) == found(k))) then
                call raise('cannot rename column "'//trim(old(k))//'" twice', stat, errmsg)
                return
            else if (len_trim(new(k)) == 0) then
                call raise('the new name for column "'//trim(old(k))//'" is blank', stat, errmsg)
                return
            end if
        end do
        allocate(tmp(self%ncols))
        do j = 1, self%ncols
            tmp(j)%name = self%columns(j)%name
        end do
        do k = 1, size(found)
            tmp(found(k))%name = trim(new(k))
        end do
        call check_columns(tmp, err)
        if (len(err) > 0) then
            call raise(err, stat, errmsg)
        else
            call move_alloc(tmp, labels)
        end if
    end subroutine

    pure integer function longest_name(self)
        class(dataframe_t), intent(in) :: self
        integer :: j
        longest_name = 0
        do j = 1, self%ncols
            longest_name = max(longest_name, len(self%columns(j)%name))
        end do
    end function

    function column_names(self) result(names)
        class(dataframe_t), intent(in) :: self
        character(longest_name(self)) :: names(self%ncols)
        integer :: j
        do j = 1, self%ncols
            names(j) = self%columns(j)%name
        end do
    end function

    function drop_nulls_one(self, name, stat, errmsg) result(out)
        class(dataframe_t), intent(in) :: self
        character(*), intent(in), optional :: name
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        type(dataframe_t) :: out
        integer, allocatable :: found(:)
        integer :: j
        if (present(name)) then
            call find_list(self, name, found, stat, errmsg)
        else if (allocated(self%columns)) then
            call clear_error(stat)
            found = [(j, j=1,self%ncols)]
        else
            call raise('cannot drop nulls from a dataframe with no columns', stat, errmsg)
        end if
        if (allocated(found)) call take_complete(self, found, out)
    end function

    function drop_nulls_many(self, names, stat, errmsg) result(out)
        class(dataframe_t), intent(in) :: self
        character(*), intent(in) :: names(:)
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        type(dataframe_t) :: out
        integer, allocatable :: found(:)
        call find_all(self, names, found, stat, errmsg)
        if (allocated(found)) call take_complete(self, found, out)
    end function

    subroutine take_complete(self, positions, out)
        !! Dataframe of the rows where none of the columns in these positions are null
        class(dataframe_t), intent(in) :: self
        integer, intent(in) :: positions(:)
        type(dataframe_t), intent(inout) :: out
        integer(int8), allocatable :: mask(:)
        logical, allocatable :: valid(:)
        integer :: i, k

        allocate(mask(self%nrows), source=1_int8)
        do k = 1, size(positions)
            if (self%columns(positions(k))%null_count == 0) cycle
            valid = self%columns(positions(k))%valid_mask()
            !$omp parallel do num_threads(threads_for(size(mask)))
            do i = 1, size(mask)
                if (.not. valid(i)) mask(i) = 0
            end do
            !$omp end parallel do
        end do
        call take_rows(self, mask, out)
    end subroutine

    function head_of(self, n) result(out)
        class(dataframe_t), intent(in) :: self
        integer, intent(in), optional :: n
        type(dataframe_t) :: out
        call take_range(self, 1, count_wanted(self, n), out)
    end function

    function tail_of(self, n) result(out)
        class(dataframe_t), intent(in) :: self
        integer, intent(in), optional :: n
        type(dataframe_t) :: out
        call take_range(self, self%nrows - count_wanted(self, n) + 1, self%nrows, out)
    end function

    pure integer function count_wanted(self, n) result(wanted)
        !! The number of rows that head and tail should give
        class(dataframe_t), intent(in) :: self
        integer, intent(in), optional :: n
        wanted = 5
        if (present(n)) wanted = n
        if (wanted < 0) then
            wanted = max(self%nrows + wanted, 0)
        else
            wanted = min(wanted, self%nrows)
        end if
    end function

    subroutine take_range(self, first, last, out)
        !! Dataframe of the rows from first to last
        class(dataframe_t), intent(in) :: self
        integer, intent(in) :: first, last
        type(dataframe_t), intent(inout) :: out
        integer, allocatable :: rows(:)
        integer :: i
        if (self%ncols == 0) return     ! take needs at least one column
        allocate(rows(last - first + 1))
        do i = 1, size(rows)
            rows(i) = first + i - 1
        end do
        call take(self, rows, out)
    end subroutine

    function concat(frames, stat, errmsg) result(out)
        !! Put the rows of several dataframes together, one after another. They must have the
        !! same column names, but can have them in a different order. Different types of
        !! number are converted to one that fits them all
        type(dataframe_t), intent(in), target :: frames(:)
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        type(dataframe_t) :: out
        type(column_t), allocatable :: columns(:)
        type(column_t), allocatable, target :: converted(:)     ! Only those that need another type
        type(ref_t) :: from(size(frames))
        character(:), allocatable :: err
        integer, allocatable :: found(:)
        integer(int64) :: nrows
        integer :: j, k, dtype

        call clear_error(stat)
        call check_frames(frames, err)
        if (len(err) > 0) then
            call raise(err, stat, errmsg)
            return
        end if
        nrows = 0
        do k = 1, size(frames)
            nrows = nrows + frames(k)%nrows
        end do
        if (nrows > huge(1) - 1) then
            call raise('the result has too many rows for a dataframe', stat, errmsg)
            return
        end if

        allocate(columns(frames(1)%ncols), found(size(frames)))
        do j = 1, size(columns)
            do k = 1, size(frames)
                found(k) = frames(k)%column_index(frames(1)%columns(j)%name)
            end do
            call common_dtype(frames, found, dtype, err)
            if (len(err) > 0) then
                call raise(err, stat, errmsg)
                return
            end if
            allocate(converted(size(frames)))
            do k = 1, size(frames)
                from(k)%column => frames(k)%columns(found(k))
                if (from(k)%column%dtype == dtype) cycle
                call convert(from(k)%column, dtype, converted(k))
                from(k)%column => converted(k)
            end do
            call stack_columns(from, columns(j))
            deallocate(converted)
        end do
        call move_columns(columns, out, stat, errmsg)
    end function

    subroutine check_frames(frames, err)
        !! Do the dataframes all have the same column names?
        type(dataframe_t), intent(in) :: frames(:)
        character(:), allocatable, intent(out) :: err
        character(12) :: number
        integer :: j, k

        err = ''
        if (size(frames) == 0) err = 'concat needs at least one dataframe'
        do k = 1, size(frames)
            write(number, '(i0)') k
            if (frames(k)%ncols == 0) then
                err = 'dataframe '//trim(number)//' has no columns'
                return
            end if
            do j = 1, frames(1)%ncols
                if (frames(k)%column_index(frames(1)%columns(j)%name) > 0) cycle
                err = 'dataframe '//trim(number)//' has no column called "'//frames(1)%columns(j)%name// &
                      '", but the first one does'
                return
            end do
            do j = 1, frames(k)%ncols
                if (frames(1)%column_index(frames(k)%columns(j)%name) > 0) cycle
                err = 'dataframe '//trim(number)//' has a column called "'//frames(k)%columns(j)%name// &
                      '", but the first one does not'
                return
            end do
        end do
    end subroutine

    pure logical function is_numeric(dtype)
        integer, intent(in) :: dtype
        is_numeric = any(dtype == [DT_INT32, DT_INT64, DT_REAL32, DT_REAL64])
    end function

    subroutine common_dtype(frames, found, dtype, err)
        !! A type that fits a column in every dataframe. One with no values, such as an empty
        !! column in a CSV file, fits any type
        type(dataframe_t), intent(in) :: frames(:)
        integer, intent(in) :: found(:)     !! Where the column is in each one
        integer, intent(out) :: dtype
        character(:), allocatable, intent(inout) :: err
        integer :: k

        dtype = DT_NONE
        do k = 1, size(frames)
            associate (column => frames(k)%columns(found(k)))
                if (column%null_count == column%nrows) cycle
                call widen(dtype, column, err)
                if (len(err) > 0) return
            end associate
        end do
        if (dtype == DT_NONE) dtype = frames(1)%columns(found(1))%dtype
    end subroutine

    subroutine widen(dtype, column, err)
        !! Change dtype to a type that also fits this column
        integer, intent(inout) :: dtype
        type(column_t), intent(in) :: column
        character(:), allocatable, intent(inout) :: err
        integer :: new

        new = column%dtype
        if (dtype == DT_NONE) dtype = new
        if (new == dtype) return
        if (is_time(dtype) .and. is_time(new)) then
            dtype = DT_DATETIME
        else if (.not. (is_numeric(dtype) .and. is_numeric(new))) then
            err = 'column "'//column%name//'" is '//dtype_name(dtype)//' in one dataframe and '// &
                  dtype_name(new)//' in another'
        else if (any(dtype == [DT_INT32, DT_INT64]) .and. any(new == [DT_INT32, DT_INT64])) then
            dtype = DT_INT64
        else
            dtype = DT_REAL64
        end if
    end subroutine

    subroutine convert(column, dtype, out)
        !! Copy a column, changing its type to one from common_dtype
        type(column_t), intent(in) :: column
        integer, intent(in) :: dtype
        type(column_t), intent(inout) :: out
        integer(int64), allocatable :: i64(:)
        real(real64), allocatable :: r64(:)
        logical, allocatable :: valid(:)
        integer :: n

        n = column%nrows
        if (column%dtype == dtype) then
            call copy_column(column, out)
        else if (column%null_count == n) then
            call make_nulls(column%name, dtype, n, out)
        else if (dtype == DT_DATETIME) then
            out%name = column%name
            out%dtype = dtype
            out%nrows = n
            out%i64 = column%i32 * ONE_DAY
            out%null_count = column%null_count
            if (allocated(column%validity)) out%validity = column%validity
        else if (dtype == DT_INT64) then
            call column%get(i64, valid)
            out = column_t(i64, column%name, valid)
        else
            call column%get(r64, valid)
            out = column_t(r64, column%name, valid)
        end if
    end subroutine

    subroutine make_nulls(name, dtype, n, out)
        !! A column of n nulls
        character(*), intent(in) :: name
        integer, intent(in) :: dtype, n
        type(column_t), intent(out) :: out
        logical, allocatable :: valid(:)

        out%name = name
        out%dtype = dtype
        out%nrows = n
        select case (dtype)
        case (DT_INT32, DT_DATE);   allocate(out%i32(n))
        case (DT_INT64, DT_DATETIME, DT_DURATION); allocate(out%i64(n))
        case (DT_REAL32);  allocate(out%r32(n))
        case (DT_REAL64);  allocate(out%r64(n))
        case (DT_LOGICAL); allocate(out%bool(n))
        case (DT_STRING)
            allocate(out%offsets(n + 1), source=0_int64)
            allocate(character(len=0) :: out%chars)
        end select
        allocate(valid(n), source=.false.)
        call out%set_valid(valid)
    end subroutine

    subroutine move_column(from, to)
        !! As to = from, but without copying the data
        type(column_t), intent(inout) :: from, to
        call move_alloc(from%name, to%name)
        to%dtype = from%dtype
        to%nrows = from%nrows
        to%null_count = from%null_count
        call move_alloc(from%i32, to%i32)
        call move_alloc(from%i64, to%i64)
        call move_alloc(from%r32, to%r32)
        call move_alloc(from%r64, to%r64)
        call move_alloc(from%bool, to%bool)
        call move_alloc(from%offsets, to%offsets)
        call move_alloc(from%chars, to%chars)
        call move_alloc(from%validity, to%validity)
    end subroutine

    function sort_one(self, name, descending, stat, errmsg) result(out)
        class(dataframe_t), intent(in) :: self
        character(*), intent(in) :: name
        logical, intent(in), optional :: descending
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        type(dataframe_t) :: out
        integer, allocatable :: keys(:)
        logical, allocatable :: down(:)

        call find_list(self, name, keys, stat, errmsg)
        if (.not. allocated(keys)) return
        allocate(down(size(keys)), source=.false.)
        if (present(descending)) down = descending
        call take(self, sort_rows(self%columns, keys, down), out)
    end function

    function sort_many(self, names, descending, stat, errmsg) result(out)
        class(dataframe_t), intent(in) :: self
        character(*), intent(in) :: names(:)
        logical, intent(in), optional :: descending(:)
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        type(dataframe_t) :: out
        integer, allocatable :: keys(:)
        logical, allocatable :: down(:)

        call find_all(self, names, keys, stat, errmsg)
        if (.not. allocated(keys)) return
        allocate(down(size(keys)), source=.false.)
        if (present(descending)) then
            if (size(descending) /= size(keys)) then
                call raise('descending must have one element per column to sort by', stat, errmsg)
                return
            end if
            down = descending
        end if
        call take(self, sort_rows(self%columns, keys, down), out)
    end function

    function group_by_one(self, name, aggregates, stat, errmsg) result(out)
        class(dataframe_t), intent(in) :: self
        character(*), intent(in) :: name
        type(expr_t), intent(in) :: aggregates(:)
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        type(dataframe_t) :: out
        integer, allocatable :: keys(:)
        call find_list(self, name, keys, stat, errmsg)
        if (allocated(keys)) call group_and_aggregate(self, keys, aggregates, out, stat, errmsg)
    end function

    function group_by_many(self, names, aggregates, stat, errmsg) result(out)
        class(dataframe_t), intent(in) :: self
        character(*), intent(in) :: names(:)
        type(expr_t), intent(in) :: aggregates(:)
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        type(dataframe_t) :: out
        integer, allocatable :: keys(:)
        call find_all(self, names, keys, stat, errmsg)
        if (allocated(keys)) call group_and_aggregate(self, keys, aggregates, out, stat, errmsg)
    end function

    subroutine group_and_aggregate(self, keys, aggregates, out, stat, errmsg)
        class(dataframe_t), intent(in) :: self
        integer, intent(in) :: keys(:)
        type(expr_t), intent(in) :: aggregates(:)
        type(dataframe_t), intent(inout) :: out
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        type(column_t), allocatable :: columns(:)
        type(plan_t) :: plan
        character(:), allocatable :: err
        integer :: k, nkeys

        nkeys = size(keys)
        call make_groups(self%columns, keys, plan)
        allocate(columns(nkeys + size(aggregates)))
        do k = 1, nkeys
            call self%columns(keys(k))%take(plan%key_rows, columns(k))
        end do
        err = ''
        call aggregate(self%columns, self%nrows, aggregates, plan, columns(nkeys+1:), err)
        if (len(err) > 0) then
            call raise(err, stat, errmsg)
        else
            call move_columns(columns, out, stat, errmsg)
        end if
    end subroutine

    ! ---- Totals ----

    function aggregate_all(self, aggregates, stat, errmsg) result(out)
        class(dataframe_t), intent(in) :: self
        type(expr_t), intent(in) :: aggregates(:)
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        type(dataframe_t) :: out
        type(column_t), allocatable :: columns(:)
        type(plan_t) :: plan
        character(:), allocatable :: err

        call clear_error(stat)
        if (.not. allocated(self%columns)) then
            call raise('cannot aggregate a dataframe with no columns', stat, errmsg)
            return
        end if
        allocate(columns(size(aggregates)))
        err = ''
        call one_group(self%nrows, plan)
        call aggregate(self%columns, self%nrows, aggregates, plan, columns, err)
        if (len(err) > 0) then
            call raise(err, stat, errmsg)
        else
            call move_columns(columns, out, stat, errmsg)
        end if
    end function

    real(real64) function total_of(self, op, name, stat, errmsg, q) result(x)
        !! One aggregate of one column, or quantile q if that's present. NaN if it's null
        class(dataframe_t), intent(in) :: self
        integer, intent(in) :: op
        character(*), intent(in) :: name
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        real(real64), intent(in), optional :: q
        type(dataframe_t) :: total
        type(expr_t) :: e
        integer :: j

        x = ieee_value(x, ieee_quiet_nan)
        j = find(self, name, stat, errmsg)
        if (j == 0) return
        associate (dtype => self%columns(j)%dtype)
            if (dtype == DT_STRING .or. is_time(dtype) .or. dtype == DT_DURATION) then
                call raise('column "'//self%columns(j)%name//'" is '//dtype_name(dtype)// &
                           ', so this cannot be a real: use aggregate instead', stat, errmsg)
                return
            end if
        end associate
        if (present(q)) then
            e = quantile(col(name), q)
        else
            e = unary(op, col(name))
        end if
        total = self%aggregate([e], stat, errmsg)
        if (allocated(total%columns)) x = only_value(total%columns(1))
    end function

    real(real64) function only_value(column) result(x)
        !! The first value in a column that isn't text, or NaN if it's null
        type(column_t), intent(in) :: column
        x = ieee_value(x, ieee_quiet_nan)
        if (column%null_count > 0) return
        if (allocated(column%i32)) x = real(column%i32(1), real64)
        if (allocated(column%i64)) x = real(column%i64(1), real64)
        if (allocated(column%r32)) x = real(column%r32(1), real64)
        if (allocated(column%r64)) x = column%r64(1)
        if (allocated(column%bool)) x = merge(1.0_real64, 0.0_real64, column%bool(1))
    end function

    real(real64) function sum_of(self, name, stat, errmsg)
        class(dataframe_t), intent(in) :: self
        character(*), intent(in) :: name
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        sum_of = total_of(self, OP_SUM, name, stat, errmsg)
    end function

    real(real64) function mean_of(self, name, stat, errmsg)
        class(dataframe_t), intent(in) :: self
        character(*), intent(in) :: name
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        mean_of = total_of(self, OP_MEAN, name, stat, errmsg)
    end function

    real(real64) function min_of(self, name, stat, errmsg)
        class(dataframe_t), intent(in) :: self
        character(*), intent(in) :: name
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        min_of = total_of(self, OP_MIN, name, stat, errmsg)
    end function

    real(real64) function max_of(self, name, stat, errmsg)
        class(dataframe_t), intent(in) :: self
        character(*), intent(in) :: name
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        max_of = total_of(self, OP_MAX, name, stat, errmsg)
    end function

    real(real64) function std_of(self, name, stat, errmsg)
        class(dataframe_t), intent(in) :: self
        character(*), intent(in) :: name
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        std_of = total_of(self, OP_STD, name, stat, errmsg)
    end function

    real(real64) function var_of(self, name, stat, errmsg)
        class(dataframe_t), intent(in) :: self
        character(*), intent(in) :: name
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        var_of = total_of(self, OP_VAR, name, stat, errmsg)
    end function

    real(real64) function median_of(self, name, stat, errmsg)
        class(dataframe_t), intent(in) :: self
        character(*), intent(in) :: name
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        median_of = total_of(self, OP_MEDIAN, name, stat, errmsg)
    end function

    real(real64) function quantile_r64(self, name, q, stat, errmsg)
        class(dataframe_t), intent(in) :: self
        character(*), intent(in) :: name
        real(real64), intent(in) :: q
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        quantile_r64 = total_of(self, 0, name, stat, errmsg, q)
    end function

    real(real64) function quantile_r32(self, name, q, stat, errmsg)
        class(dataframe_t), intent(in) :: self
        character(*), intent(in) :: name
        real(real32), intent(in) :: q
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        quantile_r32 = total_of(self, 0, name, stat, errmsg, tidy_quantile(q))
    end function

    real(real64) function quartile_of(self, name, n, stat, errmsg)
        class(dataframe_t), intent(in) :: self
        character(*), intent(in) :: name
        integer, intent(in) :: n
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        quartile_of = total_of(self, 0, name, stat, errmsg, n / 4.0_real64)
    end function

    function describe(self, stat, errmsg) result(out)
        !! A row for each column. Only numbers have more than the counts
        class(dataframe_t), intent(in) :: self
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        type(dataframe_t) :: out, totals
        integer, parameter :: NSTATS = 7
        character(6), parameter :: NAMES(NSTATS) = ['mean  ', 'std   ', 'min   ', 'q25   ', 'median', 'q75   ', 'max   ']
        type(expr_t), allocatable :: aggregates(:)
        type(column_t), allocatable :: columns(:)
        integer(int64), allocatable :: counts(:), nulls(:)
        integer, allocatable :: numeric(:)      ! Which columns are numbers
        real(real64), allocatable :: x(:,:)
        logical, allocatable :: valid(:,:)
        character(:), allocatable :: labels(:)
        character(12) :: label
        integer :: i, j, k

        call clear_error(stat)
        if (.not. allocated(self%columns)) then
            call raise('cannot describe a dataframe with no columns', stat, errmsg)
            return
        end if
        numeric = pack([(j, j = 1, self%ncols)], [(any(self%columns(j)%dtype == &
                       [DT_INT32, DT_INT64, DT_REAL32, DT_REAL64]), j = 1, self%ncols)])
        allocate(counts(self%ncols), nulls(self%ncols))
        allocate(x(self%ncols, NSTATS), valid(self%ncols, NSTATS))
        do j = 1, self%ncols
            nulls(j) = self%columns(j)%null_count
            counts(j) = self%nrows - nulls(j)
        end do
        x = 0
        valid = .false.
        if (size(numeric) > 0) then
            ! All together, as that only goes through the rows once for most of them
            allocate(aggregates(NSTATS * size(numeric)))
            do i = 1, size(numeric)
                k = NSTATS * (i - 1)
                associate (name => self%columns(numeric(i))%name)
                    aggregates(k+1) = mean(col(name))
                    aggregates(k+2) = std(col(name))
                    aggregates(k+3) = min(col(name))
                    aggregates(k+4) = quantile(col(name), 0.25_real64)
                    aggregates(k+5) = median(col(name))
                    aggregates(k+6) = quantile(col(name), 0.75_real64)
                    aggregates(k+7) = max(col(name))
                end associate
            end do
            do k = 1, size(aggregates)
                write(label, '(i0)') k
                aggregates(k)%name = trim(label)
            end do
            totals = self%aggregate(aggregates, stat, errmsg)
            if (.not. allocated(totals%columns)) return
            do i = 1, size(numeric)
                do k = 1, NSTATS
                    associate (total => totals%columns(NSTATS*(i-1) + k))
                        valid(numeric(i), k) = total%null_count == 0
                        if (total%null_count == 0) x(numeric(i), k) = only_value(total)
                    end associate
                end do
            end do
        end if

        ! No types, so that it's usually narrow enough to print without leaving out any columns
        allocate(columns(3 + NSTATS))
        ! Not self%names(), as gfortran 16.2 crashes when it compiles that here
        allocate(character(len=maxval([(len(self%columns(j)%name), j = 1, self%ncols)])) :: labels(self%ncols))
        do j = 1, self%ncols
            labels(j) = self%columns(j)%name
        end do
        columns(1) = column_t(labels, 'column')
        columns(2) = column_t(counts, 'count')
        columns(3) = column_t(nulls, 'nulls')
        do k = 1, NSTATS
            columns(3+k) = column_t(x(:, k), trim(NAMES(k)), valid=valid(:, k))
        end do
        call move_columns(columns, out, stat, errmsg)
    end function

    integer function count_of(self, name, stat, errmsg)
        class(dataframe_t), intent(in) :: self
        character(*), intent(in) :: name
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        integer :: j
        count_of = 0
        j = find(self, name, stat, errmsg)
        if (j > 0) count_of = self%nrows - self%columns(j)%null_count
    end function

    function join_one(self, other, on, how, suffix, stat, errmsg) result(out)
        class(dataframe_t), intent(in) :: self
        type(dataframe_t), intent(in) :: other
        character(*), intent(in) :: on
        character(*), intent(in), optional :: how, suffix
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        type(dataframe_t) :: out
        integer, allocatable :: keys(:)
        call find_list(self, on, keys, stat, errmsg)
        if (allocated(keys)) call join_frames(self, other, keys, out, how, suffix, stat, errmsg)
    end function

    function join_many(self, other, on, how, suffix, stat, errmsg) result(out)
        class(dataframe_t), intent(in) :: self
        type(dataframe_t), intent(in) :: other
        character(*), intent(in) :: on(:)
        character(*), intent(in), optional :: how, suffix
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        type(dataframe_t) :: out
        integer, allocatable :: keys(:)
        call find_all(self, on, keys, stat, errmsg)
        if (allocated(keys)) call join_frames(self, other, keys, out, how, suffix, stat, errmsg)
    end function

    subroutine join_frames(self, other, keys, out, how, suffix, stat, errmsg)
        !! Columns of `other` that aren't keys come after those of self. If self already has a
        !! column with the same name, then the suffix is added
        class(dataframe_t), intent(in), target :: self
        type(dataframe_t), intent(in), target :: other
        integer, intent(in) :: keys(:)          !! Positions in self
        type(dataframe_t), intent(inout) :: out
        character(*), intent(in), optional :: how, suffix
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        type(column_t), allocatable :: columns(:)
        type(column_t), allocatable, target :: converted(:,:)   ! Keys that need their type changing
        type(key_t) :: pairs(size(keys))
        integer, allocatable :: left(:), right(:)
        integer :: other_keys(size(keys))
        character(:), allocatable :: kind, err, ending
        integer :: dtype, j, k, n
        logical :: all_left

        kind = 'inner'
        if (present(how)) kind = trim(how)
        ending = '_right'
        if (present(suffix)) ending = trim(suffix)
        err = ''
        if (all(JOIN_KINDS /= kind)) then
            err = 'how must be inner, left, full, semi or anti, not "'//kind//'"'
        end if
        allocate(converted(2, size(keys)))
        do k = 1, size(keys)
            if (len(err) > 0) exit
            pairs(k)%a => self%columns(keys(k))
            other_keys(k) = other%column_index(pairs(k)%a%name)
            if (other_keys(k) == 0) then
                err = 'the other dataframe has no column called "'//pairs(k)%a%name//'"'
                exit
            end if
            pairs(k)%b => other%columns(other_keys(k))
            call key_dtype(pairs(k)%a, pairs(k)%b, dtype, err)
            if (len(err) > 0) exit
            if (pairs(k)%a%dtype /= dtype) then
                call convert(pairs(k)%a, dtype, converted(1, k))
                pairs(k)%a => converted(1, k)
            end if
            if (pairs(k)%b%dtype /= dtype) then
                call convert(pairs(k)%b, dtype, converted(2, k))
                pairs(k)%b => converted(2, k)
            end if
        end do
        if (len(err) == 0) call match_rows(pairs, kind, left, right, all_left, err)
        if (len(err) > 0) then
            call raise(err, stat, errmsg)
            return
        end if
        if (kind == 'semi' .or. kind == 'anti') then
            call take(self, left, out)
            return
        end if

        allocate(columns(self%ncols + other%ncols - count([(any(other_keys == j), j = 1, other%ncols)])))
        do j = 1, self%ncols
            if (all_left) then
                call copy_column(self%columns(j), columns(j))
            else if (kind /= 'full') then
                call self%columns(j)%take(left, columns(j))
            else if (any(keys == j)) then
                call take_key(pairs(findloc(keys, j, 1)), left, right, columns(j))
            else
                call self%columns(j)%take_or_null(left, columns(j))
            end if
        end do
        n = self%ncols
        do j = 1, other%ncols
            if (any(other_keys == j)) cycle
            n = n + 1
            if (kind == 'inner') then
                call other%columns(j)%take(right, columns(n))
            else
                call other%columns(j)%take_or_null(right, columns(n))
            end if
            if (self%column_index(columns(n)%name) > 0) columns(n)%name = columns(n)%name//ending
        end do
        call move_columns(columns, out, stat, errmsg)
    end subroutine

    subroutine key_dtype(a, b, dtype, err)
        !! A type that fits a key column in both dataframes
        type(column_t), intent(in) :: a, b
        integer, intent(out) :: dtype
        character(:), allocatable, intent(inout) :: err
        ! Nulls fit any type. But if there aren't any rows then do check the types, as that's
        ! how a scan finds mistakes
        dtype = DT_NONE
        if (a%nrows == 0 .or. a%null_count < a%nrows) call widen(dtype, a, err)
        if (b%nrows == 0 .or. b%null_count < b%nrows) call widen(dtype, b, err)
        if (dtype == DT_NONE) dtype = a%dtype
    end subroutine

    subroutine take_key(key, left, right, out)
        !! The key for each row of a full join, from whichever dataframe has the row. All of
        !! those from the left come first
        type(key_t), intent(in) :: key
        integer, intent(in) :: left(:), right(:)
        type(column_t), intent(inout) :: out
        type(column_t), target :: parts(2)
        type(ref_t) :: from(2)
        integer :: n

        n = count(left > 0)
        call key%a%take(left(:n), parts(1))
        call key%b%take(right(n+1:), parts(2))
        from(1)%column => parts(1)
        from(2)%column => parts(2)
        call stack_columns(from, out)
    end subroutine

    subroutine find_list(self, name, found, stat, errmsg)
        !! Positions of the columns in a comma-separated list. If a column has exactly this
        !! name, commas and all, it is used instead
        class(dataframe_t), intent(in) :: self
        character(*), intent(in) :: name
        integer, allocatable, intent(out) :: found(:)
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        character(len(name)), allocatable :: names(:)
        integer :: i, k, first

        if (self%column_index(name) > 0) then
            call find_all(self, [name], found, stat, errmsg)
            return
        end if
        k = 1
        do i = 1, len(name)
            if (name(i:i) == ',') k = k + 1
        end do
        allocate(names(k))
        first = 1
        k = 0
        do i = 1, len(name) + 1
            if (i <= len(name)) then
                if (name(i:i) /= ',') cycle
            end if
            k = k + 1
            names(k) = adjustl(name(first:i-1))
            first = i + 1
        end do
        call find_all(self, names, found, stat, errmsg)
    end subroutine

    subroutine find_all(self, names, found, stat, errmsg)
        !! Positions of the named columns. Not allocated if there was an error
        class(dataframe_t), intent(in) :: self
        character(*), intent(in) :: names(:)
        integer, allocatable, intent(out) :: found(:)
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        integer, allocatable :: tmp(:)
        integer :: k

        call clear_error(stat)
        if (size(names) == 0) then
            call raise('no column names were given', stat, errmsg)
            return
        end if
        allocate(tmp(size(names)))
        do k = 1, size(names)
            tmp(k) = find(self, names(k), stat, errmsg)
            if (tmp(k) == 0) return
        end do
        call move_alloc(tmp, found)
    end subroutine

    integer function find_view(self, name, dtype, valid, stat, errmsg) result(j)
        !! Position of a column that can be viewed as dtype, or 0
        class(dataframe_t), intent(in) :: self
        character(*), intent(in) :: name
        integer, intent(in) :: dtype
        logical, allocatable, intent(out), optional :: valid(:)
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg

        j = find(self, name, stat, errmsg)
        if (j == 0) return
        if (self%columns(j)%dtype /= dtype) then
            call raise('column "'//trim(name)//'" is '//dtype_name(self%columns(j)%dtype)// &
                       ', so cannot be viewed as '//dtype_name(dtype), stat, errmsg)
            j = 0
        else if (present(valid)) then
            valid = self%columns(j)%valid_mask()
        else if (self%columns(j)%null_count > 0) then
            call raise('column "'//trim(name)//'" contains nulls: pass valid= to view it', stat, errmsg)
            j = 0
        end if
    end function

    subroutine view_i32(self, name, p, valid, stat, errmsg)
        class(dataframe_t), intent(in), target :: self
        character(*), intent(in) :: name
        integer(int32), pointer, intent(out) :: p(:)
        logical, allocatable, intent(out), optional :: valid(:)
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        integer :: j
        p => null()
        j = find_view(self, name, DT_INT32, valid, stat, errmsg)
        if (j > 0) p => self%columns(j)%i32
    end subroutine

    subroutine view_i64(self, name, p, valid, stat, errmsg)
        class(dataframe_t), intent(in), target :: self
        character(*), intent(in) :: name
        integer(int64), pointer, intent(out) :: p(:)
        logical, allocatable, intent(out), optional :: valid(:)
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        integer :: j
        p => null()
        j = find_view(self, name, DT_INT64, valid, stat, errmsg)
        if (j > 0) p => self%columns(j)%i64
    end subroutine

    subroutine view_r32(self, name, p, valid, stat, errmsg)
        class(dataframe_t), intent(in), target :: self
        character(*), intent(in) :: name
        real(real32), pointer, intent(out) :: p(:)
        logical, allocatable, intent(out), optional :: valid(:)
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        integer :: j
        p => null()
        j = find_view(self, name, DT_REAL32, valid, stat, errmsg)
        if (j > 0) p => self%columns(j)%r32
    end subroutine

    subroutine view_r64(self, name, p, valid, stat, errmsg)
        class(dataframe_t), intent(in), target :: self
        character(*), intent(in) :: name
        real(real64), pointer, intent(out) :: p(:)
        logical, allocatable, intent(out), optional :: valid(:)
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        integer :: j
        p => null()
        j = find_view(self, name, DT_REAL64, valid, stat, errmsg)
        if (j > 0) p => self%columns(j)%r64
    end subroutine

    subroutine view_bool(self, name, p, valid, stat, errmsg)
        class(dataframe_t), intent(in), target :: self
        character(*), intent(in) :: name
        logical, pointer, intent(out) :: p(:)
        logical, allocatable, intent(out), optional :: valid(:)
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        integer :: j
        p => null()
        j = find_view(self, name, DT_LOGICAL, valid, stat, errmsg)
        if (j > 0) p => self%columns(j)%bool
    end subroutine

    integer function find(self, name, stat, errmsg)
        !! As column_index, but it's an error if there is no such column
        class(dataframe_t), intent(in) :: self
        character(*), intent(in) :: name
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        call clear_error(stat)
        find = self%column_index(name)
        if (find == 0) call raise('no column called "'//trim(name)//'"', stat, errmsg)
    end function

    subroutine get_i32(self, name, x, valid, stat, errmsg)
        class(dataframe_t), intent(in) :: self
        character(*), intent(in) :: name
        integer(int32), allocatable, intent(out) :: x(:)
        logical, allocatable, intent(out), optional :: valid(:)
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        integer :: j
        j = find(self, name, stat, errmsg)
        if (j > 0) call self%columns(j)%get(x, valid, stat, errmsg)
    end subroutine

    subroutine get_i64(self, name, x, valid, stat, errmsg)
        class(dataframe_t), intent(in) :: self
        character(*), intent(in) :: name
        integer(int64), allocatable, intent(out) :: x(:)
        logical, allocatable, intent(out), optional :: valid(:)
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        integer :: j
        j = find(self, name, stat, errmsg)
        if (j > 0) call self%columns(j)%get(x, valid, stat, errmsg)
    end subroutine

    subroutine get_r32(self, name, x, valid, stat, errmsg)
        class(dataframe_t), intent(in) :: self
        character(*), intent(in) :: name
        real(real32), allocatable, intent(out) :: x(:)
        logical, allocatable, intent(out), optional :: valid(:)
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        integer :: j
        j = find(self, name, stat, errmsg)
        if (j > 0) call self%columns(j)%get(x, valid, stat, errmsg)
    end subroutine

    subroutine get_r64(self, name, x, valid, stat, errmsg)
        class(dataframe_t), intent(in) :: self
        character(*), intent(in) :: name
        real(real64), allocatable, intent(out) :: x(:)
        logical, allocatable, intent(out), optional :: valid(:)
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        integer :: j
        j = find(self, name, stat, errmsg)
        if (j > 0) call self%columns(j)%get(x, valid, stat, errmsg)
    end subroutine

    subroutine get_bool(self, name, x, valid, stat, errmsg)
        class(dataframe_t), intent(in) :: self
        character(*), intent(in) :: name
        logical, allocatable, intent(out) :: x(:)
        logical, allocatable, intent(out), optional :: valid(:)
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        integer :: j
        j = find(self, name, stat, errmsg)
        if (j > 0) call self%columns(j)%get(x, valid, stat, errmsg)
    end subroutine

    subroutine get_string(self, name, x, valid, stat, errmsg)
        class(dataframe_t), intent(in) :: self
        character(*), intent(in) :: name
        character(:), allocatable, intent(out) :: x(:)
        logical, allocatable, intent(out), optional :: valid(:)
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        integer :: j
        j = find(self, name, stat, errmsg)
        if (j > 0) call self%columns(j)%get(x, valid, stat, errmsg)
    end subroutine

    subroutine get_datetime(self, name, x, valid, stat, errmsg)
        class(dataframe_t), intent(in) :: self
        character(*), intent(in) :: name
        type(datetime_t), allocatable, intent(out) :: x(:)
        logical, allocatable, intent(out), optional :: valid(:)
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        integer :: j
        j = find(self, name, stat, errmsg)
        if (j > 0) call self%columns(j)%get(x, valid, stat, errmsg)
    end subroutine

    subroutine get_duration(self, name, x, valid, stat, errmsg)
        class(dataframe_t), intent(in) :: self
        character(*), intent(in) :: name
        type(duration_t), allocatable, intent(out) :: x(:)
        logical, allocatable, intent(out), optional :: valid(:)
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        integer :: j
        j = find(self, name, stat, errmsg)
        if (j > 0) call self%columns(j)%get(x, valid, stat, errmsg)
    end subroutine

    subroutine write_csv(self, path, delimiter, has_header, null_value, stat, errmsg)
        !! Write a CSV file, replacing any that's already there
        class(dataframe_t), intent(in) :: self
        character(*), intent(in) :: path
        character, intent(in), optional :: delimiter
        logical, intent(in), optional :: has_header
        character(*), intent(in), optional :: null_value
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        type(csv_writer_t) :: writer
        character(:), allocatable :: err

        call clear_error(stat)
        err = ''
        if (.not. allocated(self%columns)) then
            err = 'the dataframe has no columns'
        else
            call open_writer(writer, path, self%columns, err, delimiter, has_header, null_value)
            if (len(err) == 0) call write_rows(writer, self%columns, err)
            call close_writer(writer, keep=len(err) == 0, err=err)
        end if
        if (len(err) > 0) call raise('writing "'//trim(path)//'": '//err, stat, errmsg)
    end subroutine

    ! ---- Printing ----

    subroutine make_table(self, table, rows, width, style)
        !! Choose what to show. After the first column, they're taken from each end in turn, until
        !! neither fits. The last column goes before the second, so that std is the first that
        !! describe leaves out
        class(dataframe_t), intent(in) :: self
        type(table_t), intent(out) :: table
        integer, intent(in), optional :: rows, width
        character(*), intent(in) :: style
        character(60) :: footer
        integer :: added, border, first, gap, i, j, last, most, side, total
        logical :: fits(2), plain

        plain = style == 'plain'
        table%style = style
        table%rows = rows_to_show(self%nrows, rows)
        allocate(table%columns(self%ncols))
        most = page_width(width, style)
        border = merge(2, 3, plain)                 ! How much wider a column is than its text
        gap = border + merge(3, 1, plain)           ! and a gap where there are more columns
        total = merge(-2, 1, plain)
        first = 0
        last = self%ncols + 1
        fits = .true.                               ! Could the next column from this end fit?
        do while (last - first > 1 .and. any(fits))
            side = merge(1, 2, first == 0 .or. first < self%ncols - last + 1)
            if (.not. fits(side)) side = 3 - side
            j = merge(first + 1, last - 1, side == 1)
            table%columns(j) = cells_of(self%columns(j), table%rows, plain)
            added = table%columns(j)%width + border
            ! There's always at least one column
            if (total + added + merge(0, gap, last - first == 2) > most .and. first > 0) then
                fits(side) = .false.
                cycle
            end if
            total = total + added
            if (side == 1) first = j
            if (side == 2) last = j
        end do
        if (last - first > 1) then
            table%show = [(i, i = 1, first), 0, (i, i = last, self%ncols)]
        else
            table%show = [(i, i = 1, self%ncols)]
        end if

        write(footer, '(a,i0,a,i0,a)') '[', self%nrows, trim(merge(' row x  ', ' rows x ', self%nrows == 1))//' ', &
            self%ncols, trim(merge(' column] ', ' columns]', self%ncols == 1))
        table%footer = trim(footer)
    end subroutine

    subroutine print_df(self, rows, width, style, unit, stat, errmsg)
        class(dataframe_t), intent(in) :: self
        integer, intent(in), optional :: rows, width
        character(*), intent(in), optional :: style
        integer, intent(in), optional :: unit
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        type(table_t) :: table
        character(:), allocatable :: how
        character(200) :: iomsg
        integer :: ios, out

        call clear_error(stat)
        how = default_style(unit)
        if (present(style)) how = style
        if (.not. is_style(how)) then
            call raise('there is no style called "'//how//'". Use box, plain or html', stat, errmsg)
            return
        end if
        out = output_unit
        if (present(unit)) out = unit
        call make_table(self, table, rows, width, how)
        if (IN_NOTEBOOK .and. how == 'html' .and. .not. present(unit)) then
            call show_table(table)
            return
        end if
        call write_table(table, out, iostat=ios, iomsg=iomsg)
        if (ios /= 0) call raise('printing: '//trim(iomsg), stat, errmsg)
    end subroutine

    subroutine write_df(self, unit, iotype, v_list, iostat, iomsg)
        !! For `print *, df`
        class(dataframe_t), intent(in) :: self
        integer, intent(in) :: unit
        character(*), intent(in) :: iotype
        integer, intent(in) :: v_list(:)
        integer, intent(out) :: iostat
        character(*), intent(inout) :: iomsg
        type(table_t) :: table
        if (IN_NOTEBOOK .and. unit == output_unit .and. iotype == 'LISTDIRECTED') then
            call make_table(self, table, style='html')
            call show_table(table)
            iostat = 0
            return
        end if
        call make_table(self, table, style='box')
        call write_table(table, unit, iotype, iostat, iomsg)
    end subroutine

end module

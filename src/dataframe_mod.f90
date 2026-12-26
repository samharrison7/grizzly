module dataframe_mod
    !! A dataframe: an ordered set of named columns, all with the same number of rows.
    !! A dataframe owns its columns, so assigning one to another copies the data.
    use, intrinsic :: iso_fortran_env, only: int8, int32, int64, real32, real64
    use column_mod
    use expr_mod, only: expr_t, op_name, OP_COL, OP_ROW_COUNT, OP_SUM
    use eval_mod, only: eval_mask, eval_column
    use order_mod, only: sort_rows, group_rows
    use aggregate_mod, only: aggregate, count_rows, make_plan, plan_t
    use parallel_mod, only: threads_for, block_start
    use errors_mod, only: raise, clear_error
    implicit none
    private

    public :: DataFrame, move_columns

    integer, parameter :: MAX_PRINT_ROWS = 20
        !! Longer dataframes are cut short when printed

    type :: DataFrame
        type(column_t), allocatable :: columns(:)
        integer :: ncols = 0, nrows = 0
        integer :: shape(2) = 0
      contains
        procedure :: column_index
        procedure, private :: filter_expr, filter_mask
        generic :: filter => filter_expr, filter_mask
            !! `df%filter(col("x") > 1)` or `df%filter(mask)` give a new dataframe with only
            !! the rows where the condition is true. Rows where it is null are dropped
        procedure :: eval => eval_expr
            !! `df%eval(col("x") * 2)` gives a new column. It has no name, unless given one
            !! with .as.
        procedure, private :: with_expressions, with_arrays
        generic :: with_columns => with_expressions, with_arrays
            !! `df%with_columns([col("x") * 2 .as. "double"])` or `df%with_columns(columns)`,
            !! where columns is an array of column_t, give a new dataframe with extra
            !! columns. If there's already a column with that name, it is replaced
        procedure, private :: sort_one, sort_many
        generic :: sort => sort_one, sort_many
            !! `df%sort("site,date")` or `df%sort(["site", "date"], descending=[.true., .false.])`
            !! give a sorted copy. Equal rows stay in order. Nulls are always last
        procedure, private :: group_by_one, group_by_many
        generic :: group_by => group_by_one, group_by_many
            !! `df%group_by("site", [mean(col("flow")), row_count()])` gives one row for each
            !! distinct key, in the order that they first appear. Null is a key like any other.
            !! Results are called e.g. flow_mean, unless named with .as.
        procedure, private :: view_i32, view_i64, view_r32, view_r64, view_bool
        generic :: view => view_i32, view_i64, view_r32, view_r64, view_bool
            !! `call df%view(name, p, valid, stat, errmsg)` points p at the data in a column,
            !! without copying it, so assigning to p changes the dataframe. The dataframe
            !! must be a `target`, and p is only usable until it is next assigned to. The
            !! types must match exactly. It is an error not to ask for `valid` if there are
            !! nulls, which are zero or false in p
        procedure, private :: get_i32, get_i64, get_r32, get_r64, get_bool, get_string
        generic :: get => get_i32, get_i64, get_r32, get_r64, get_bool, get_string
            !! `call df%get(name, x, valid, stat, errmsg)` copies a column to the allocatable
            !! array x, converting to its type if no information is lost. Nulls become NaN
            !! in reals. For other types, it is an error not to ask for `valid` if there
            !! are nulls
        procedure, private :: write => write_df
        generic :: write(formatted) => write
    end type

    interface DataFrame
        module procedure init
    end interface

  contains

    function init(columns, stat, errmsg) result(self)
        !! Create a dataframe from an array of columns
        type(column_t), intent(in) :: columns(:)
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        type(DataFrame) :: self
        type(column_t), allocatable :: copy(:)
        integer :: j

        allocate(copy(size(columns)))
        do j = 1, size(columns)
            copy(j) = columns(j)
        end do
        call move_columns(copy, self, stat, errmsg)
    end function

    subroutine move_columns(columns, self, stat, errmsg)
        !! As DataFrame(columns), but takes the columns rather than copying them
        type(column_t), allocatable, intent(inout) :: columns(:)
        type(DataFrame), intent(inout) :: self
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        integer :: i, j

        call clear_error(stat)
        if (size(columns) == 0) then
            call raise('a dataframe needs at least one column', stat, errmsg)
            return
        end if
        do j = 1, size(columns)
            if (.not. allocated(columns(j)%name)) then
                call raise('a column has not been initialised', stat, errmsg)
                return
            end if
            if (columns(j)%nrows /= columns(1)%nrows) then
                call raise('column "'//columns(j)%name//'" is a different length to column "' &
                           //columns(1)%name//'"', stat, errmsg)
                return
            end if
            do i = 1, j - 1
                if (columns(i)%name == columns(j)%name) then
                    call raise('more than one column is called "'//columns(j)%name//'"', stat, errmsg)
                    return
                end if
            end do
        end do
        call move_alloc(columns, self%columns)
        call set_shape(self)
    end subroutine

    subroutine set_shape(self)
        type(DataFrame), intent(inout) :: self
        self%ncols = size(self%columns)
        self%nrows = self%columns(1)%nrows
        self%shape = [self%nrows, self%ncols]
    end subroutine

    pure integer function column_index(self, name)
        !! Position of the named column, or 0 if there isn't one
        class(DataFrame), intent(in) :: self
        character(*), intent(in) :: name
        integer :: j
        column_index = 0
        do j = 1, self%ncols
            if (self%columns(j)%name == name) column_index = j
        end do
    end function

    function filter_expr(self, condition, stat, errmsg) result(out)
        class(DataFrame), intent(in) :: self
        type(expr_t), intent(in) :: condition
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        type(DataFrame) :: out
        integer(int8), allocatable :: mask(:)

        call clear_error(stat)
        if (.not. allocated(self%columns)) then
            call raise('cannot filter a dataframe with no columns', stat, errmsg)
            return
        end if
        call eval_mask(self%columns, self%nrows, condition, mask, stat, errmsg)
        if (allocated(mask)) call take_rows(self, mask, out)
    end function

    function filter_mask(self, mask, stat, errmsg) result(out)
        class(DataFrame), intent(in) :: self
        logical, intent(in) :: mask(:)
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        type(DataFrame) :: out
        integer(int8), allocatable :: mask8(:)
        integer :: i

        call clear_error(stat)
        if (.not. allocated(self%columns)) then
            call raise('cannot filter a dataframe with no columns', stat, errmsg)
        else if (size(mask) /= self%nrows) then
            call raise('the mask must have one element per row', stat, errmsg)
        else
            allocate(mask8(size(mask)))
            !$omp parallel do num_threads(threads_for(size(mask)))
            do i = 1, size(mask)
                mask8(i) = merge(1_int8, 0_int8, mask(i))
            end do
            !$omp end parallel do
            call take_rows(self, mask8, out)
        end if
    end function

    function eval_expr(self, expression, stat, errmsg) result(out)
        class(DataFrame), intent(in) :: self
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
        class(DataFrame), intent(in) :: self
        type(expr_t), intent(in) :: expressions(:)
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        type(DataFrame) :: out
        type(column_t), allocatable :: new(:)
        character(:), allocatable :: err
        integer :: k

        call clear_error(stat)
        allocate(new(size(expressions)))
        do k = 1, size(expressions)
            call make_column(self, expressions(k), new(k), err)
            if (len(err) == 0) then
                if (len(new(k)%name) == 0) err = 'new columns need a name: use .as.'
            end if
            if (len(err) > 0) then
                call raise(err, stat, errmsg)
                return
            end if
        end do
        call add_columns(self, new, out, stat, errmsg)
    end function

    function with_arrays(self, columns, stat, errmsg) result(out)
        class(DataFrame), intent(in) :: self
        type(column_t), intent(in) :: columns(:)
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        type(DataFrame) :: out
        call add_columns(self, columns, out, stat, errmsg)
    end function

    subroutine add_columns(self, new, out, stat, errmsg)
        !! Dataframe with extra columns, which replace any that have the same name
        class(DataFrame), intent(in) :: self
        type(column_t), intent(in) :: new(:)
        type(DataFrame), intent(inout) :: out
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        type(column_t), allocatable :: columns(:)
        integer, allocatable :: position(:)     ! Where each new column goes
        character(:), allocatable :: err
        integer :: i, j, k, n

        call clear_error(stat)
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
            if (len(err) > 0) then
                call raise(err, stat, errmsg)
                return
            end if
            position(k) = self%column_index(new(k)%name)
            if (position(k) == 0) then
                n = n + 1
                position(k) = n
            end if
        end do

        allocate(columns(n))
        do j = 1, self%ncols
            if (.not. any(position == j)) columns(j) = self%columns(j)
        end do
        do k = 1, size(new)
            columns(position(k)) = new(k)
        end do
        call move_columns(columns, out, stat, errmsg)
    end subroutine

    subroutine make_column(self, expression, out, err)
        !! Evaluate an expression to a new column. err is empty if it worked
        class(DataFrame), intent(in) :: self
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
            out = self%columns(j)       ! Evaluating it would turn int32 into int64
        else
            call eval_column(self%columns, self%nrows, expression%tokens, out, err)
        end if
        if (len(err) == 0 .and. allocated(expression%name)) out%name = expression%name
    end subroutine

    subroutine take_rows(self, mask, out)
        !! Dataframe of the rows where the mask is 1 and not 0
        class(DataFrame), intent(in) :: self
        integer(int8), contiguous, intent(in) :: mask(:)
        type(DataFrame), intent(inout) :: out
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
        call take(self, rows, out)
    end subroutine

    subroutine take(self, rows, out)
        !! Dataframe of the given rows, in the given order
        class(DataFrame), intent(in) :: self
        integer, intent(in) :: rows(:)
        type(DataFrame), intent(inout) :: out
        integer :: j

        allocate(out%columns(self%ncols))
        do j = 1, self%ncols
            out%columns(j) = self%columns(j)%take(rows)
        end do
        call set_shape(out)
    end subroutine

    function sort_one(self, name, descending, stat, errmsg) result(out)
        class(DataFrame), intent(in) :: self
        character(*), intent(in) :: name
        logical, intent(in), optional :: descending
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        type(DataFrame) :: out
        integer, allocatable :: keys(:)
        logical, allocatable :: down(:)

        call find_list(self, name, keys, stat, errmsg)
        if (.not. allocated(keys)) return
        allocate(down(size(keys)), source=.false.)
        if (present(descending)) down = descending
        call take(self, sort_rows(self%columns, keys, down), out)
    end function

    function sort_many(self, names, descending, stat, errmsg) result(out)
        class(DataFrame), intent(in) :: self
        character(*), intent(in) :: names(:)
        logical, intent(in), optional :: descending(:)
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        type(DataFrame) :: out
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
        class(DataFrame), intent(in) :: self
        character(*), intent(in) :: name
        type(expr_t), intent(in) :: aggregates(:)
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        type(DataFrame) :: out
        integer, allocatable :: keys(:)
        call find_list(self, name, keys, stat, errmsg)
        if (allocated(keys)) call group_and_aggregate(self, keys, aggregates, out, stat, errmsg)
    end function

    function group_by_many(self, names, aggregates, stat, errmsg) result(out)
        class(DataFrame), intent(in) :: self
        character(*), intent(in) :: names(:)
        type(expr_t), intent(in) :: aggregates(:)
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        type(DataFrame) :: out
        integer, allocatable :: keys(:)
        call find_all(self, names, keys, stat, errmsg)
        if (allocated(keys)) call group_and_aggregate(self, keys, aggregates, out, stat, errmsg)
    end function

    subroutine group_and_aggregate(self, keys, aggregates, out, stat, errmsg)
        class(DataFrame), intent(in) :: self
        integer, intent(in) :: keys(:)
        type(expr_t), intent(in) :: aggregates(:)
        type(DataFrame), intent(inout) :: out
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        type(column_t), allocatable :: columns(:)
        type(column_t) :: tmp
        integer, allocatable :: group(:), first(:)
        type(plan_t) :: plan
        character(:), allocatable :: err, name
        integer :: j, k, nt, op

        call group_rows(self%columns, keys, group, first)
        call make_plan(group, size(first), plan)
        allocate(columns(size(keys) + size(aggregates)))
        do k = 1, size(keys)
            columns(k) = self%columns(keys(k))%take(first)
        end do

        err = ''
        do k = 1, size(aggregates)
            op = 0
            if (allocated(aggregates(k)%tokens)) then
                nt = size(aggregates(k)%tokens)
                op = aggregates(k)%tokens(nt)%op
            end if
            if (op < OP_SUM) then
                call raise('group_by needs aggregates, such as mean(col("x"))', stat, errmsg)
                return
            end if

            j = 0
            name = op_name(op)
            if (nt == 2 .and. aggregates(k)%tokens(1)%op == OP_COL) then
                j = find(self, aggregates(k)%tokens(1)%s, stat, errmsg)
                if (j == 0) return
                name = self%columns(j)%name//'_'//name
            end if
            if (allocated(aggregates(k)%name)) name = aggregates(k)%name

            associate (out_column => columns(size(keys) + k))
                if (op == OP_ROW_COUNT) then
                    out_column = column_t(count_rows(plan), name)
                else if (j > 0) then
                    call aggregate(op, self%columns(j), plan, first, name, out_column, err)
                else
                    call eval_column(self%columns, self%nrows, aggregates(k)%tokens(:nt-1), tmp, err)
                    if (len(err) == 0) call aggregate(op, tmp, plan, first, name, out_column, err)
                end if
            end associate
            if (len(err) > 0) then
                call raise(err, stat, errmsg)
                return
            end if
        end do
        call move_columns(columns, out, stat, errmsg)
    end subroutine

    subroutine find_list(self, name, found, stat, errmsg)
        !! Positions of the columns in a comma-separated list. If a column has exactly this
        !! name, commas and all, it is used instead
        class(DataFrame), intent(in) :: self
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
        class(DataFrame), intent(in) :: self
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
        class(DataFrame), intent(in) :: self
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
        class(DataFrame), intent(in), target :: self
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
        class(DataFrame), intent(in), target :: self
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
        class(DataFrame), intent(in), target :: self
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
        class(DataFrame), intent(in), target :: self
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
        class(DataFrame), intent(in), target :: self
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
        class(DataFrame), intent(in) :: self
        character(*), intent(in) :: name
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        call clear_error(stat)
        find = self%column_index(name)
        if (find == 0) call raise('no column called "'//trim(name)//'"', stat, errmsg)
    end function

    subroutine get_i32(self, name, x, valid, stat, errmsg)
        class(DataFrame), intent(in) :: self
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
        class(DataFrame), intent(in) :: self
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
        class(DataFrame), intent(in) :: self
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
        class(DataFrame), intent(in) :: self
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
        class(DataFrame), intent(in) :: self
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
        class(DataFrame), intent(in) :: self
        character(*), intent(in) :: name
        character(:), allocatable, intent(out) :: x(:)
        logical, allocatable, intent(out), optional :: valid(:)
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        integer :: j
        j = find(self, name, stat, errmsg)
        if (j > 0) call self%columns(j)%get(x, valid, stat, errmsg)
    end subroutine

    subroutine write_df(self, unit, iotype, v_list, iostat, iomsg)
        !! Print as an aligned table
        class(DataFrame), intent(in) :: self
        integer, intent(in) :: unit
        character(*), intent(in) :: iotype
        integer, intent(in) :: v_list(:)
        integer, intent(out) :: iostat
        character(*), intent(inout) :: iomsg
        character(:), allocatable :: line
        integer, allocatable :: widths(:)
        integer :: i, j, nshow

        nshow = min(self%nrows, MAX_PRINT_ROWS)
        allocate(widths(self%ncols))
        line = ''
        do j = 1, self%ncols
            widths(j) = len(self%columns(j)%name)
            do i = 1, nshow
                widths(j) = max(widths(j), len(self%columns(j)%format_value(i)))
            end do
            line = line//pad(self%columns(j)%name, widths(j))
        end do
        write(unit, '(a,/)', iostat=iostat, iomsg=iomsg) line
        do i = 1, nshow
            if (iostat /= 0) return
            line = ''
            do j = 1, self%ncols
                line = line//pad(self%columns(j)%format_value(i), widths(j))
            end do
            write(unit, '(a,/)', iostat=iostat, iomsg=iomsg) line
        end do
        if (iostat /= 0) return
        if (nshow < self%nrows) write(unit, '(a,/)', iostat=iostat, iomsg=iomsg) '  ...'
        if (iostat /= 0) return
        write(unit, '(a,i0,a,i0,a)', iostat=iostat, iomsg=iomsg) &
            '[', self%nrows, ' rows x ', self%ncols, ' columns]'
    end subroutine

    pure function pad(s, width) result(t)
        !! Right-align s, with a gap before it
        character(*), intent(in) :: s
        integer, intent(in) :: width
        character(width + 2) :: t
        t = repeat(' ', width + 2 - len(s))//s
    end function

end module

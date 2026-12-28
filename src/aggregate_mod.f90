module aggregate_mod
    !! Reduce the rows in each group to one value. Nulls are ignored, other than by
    !! first_value, last_value and row_count.
    !!
    !! All of the aggregates are worked out together, a few thousand rows at a time, so that the
    !! rows only have to be read from memory once. Aggregates of the same thing share what they
    !! can, such as the sum for a sum and a mean. A plan from group_mod decides which rows each
    !! thread works on.
    use, intrinsic :: iso_fortran_env, only: int8, int32, int64, real32, real64
    use, intrinsic :: ieee_arithmetic, only: ieee_value, ieee_quiet_nan, ieee_positive_inf, ieee_negative_inf
    use column_mod
    use expr_mod
    use eval_mod, only: eval_column, eval_rows, is_string_fill
    use order_mod, only: select_kth
    use datetime_mod, only: LONGEST
    use group_mod, only: plan_t, ROWS_AT_A_TIME
    use parallel_mod, only: threads_for, block_start
    implicit none
    private

    public :: aggregate

    type :: input_t
        !! Something that's aggregated, and what's known about each group so far. Only the
        !! arrays that are needed are allocated. The first dimension is the group. The
        !! second is the piece of the plan, if each has its own results
        integer :: icol = 0                         !! Its position in the columns, or 0 for an expression
        type(token_t), allocatable :: tokens(:)
        integer :: dtype = DT_NONE
        type(column_t) :: made                      !! An expression that had to be evaluated in full
        type(column_t), pointer :: column => null() !! Not associated if it's evaluated along the way
        logical :: has_null = .true.                !! Might there be any?
        logical :: use_ints = .false., use_reals = .false.
        logical :: want_count = .false., want_sum = .false., want_mean = .false., want_min = .false., &
                   want_max = .false., want_spread = .false.
        integer, allocatable :: n(:,:)              !! Values that aren't null
        integer(int64), allocatable :: isum(:,:), imin(:,:), imax(:,:)
        real(real64), allocatable :: rsum(:,:), rmin(:,:), rmax(:,:)
        real(real64), allocatable :: shift(:,:), dsum(:,:), dsquares(:,:)
            !! For the variance: the first value, and the sum of the differences from it and of
            !! their squares. This is accurate, as the first value can't be far from the mean
            !! unless the variance is large
    end type

    type :: rows_t
        !! The values of an input for a few rows
        integer(int64), pointer, contiguous :: i(:) => null()
        real(real64), pointer, contiguous :: x(:) => null()
            !! These point to a column if possible, or else to the arrays below
        integer(int64), allocatable :: ints(:)
        real(real64), allocatable :: reals(:)
        integer(int8), allocatable :: valid(:)      !! 1 or 0. Only allocated if there are nulls
    end type

    integer, parameter :: LANES = 8     !! Values to add up side by side

  contains

    subroutine aggregate(columns, nrows, aggregates, plan, out, err)
        !! Work out some aggregates for each group, in the order of the groups in plan%order
        type(column_t), intent(in), target :: columns(:)
        integer, intent(in) :: nrows
        type(expr_t), intent(in) :: aggregates(:)
        type(plan_t), intent(in) :: plan
        type(column_t), intent(inout) :: out(:)
        character(:), allocatable, intent(inout) :: err
        type(input_t), allocatable, target :: inputs(:)
        integer :: from(size(aggregates)), ops(size(aggregates))
            !! Which input each one uses, and how
        integer, allocatable :: sizes(:,:)      !! Rows in each group, as for the arrays in input_t
        character(:), allocatable :: name
        integer :: k, ninputs

        ninputs = 0
        allocate(inputs(size(aggregates)))
        do k = 1, size(aggregates)
            call add_aggregate(aggregates(k), k)
            if (len(err) > 0) return
        end do

        allocate(sizes(plan%ngroups, plan%nresults))
        call run(columns, plan, inputs(:ninputs), sizes)
        do k = 1, size(aggregates)
            name = aggregate_name(aggregates(k))
            if (from(k) == 0) then
                call finish_counts(plan, sizes, out(k))
            else
                call finish(aggregates(k)%tokens(size(aggregates(k)%tokens)), inputs(from(k)), plan, sizes, out(k), err)
                if (len(err) > 0) return
            end if
            out(k)%name = name
        end do

      contains

        subroutine add_aggregate(e, k)
            !! Check that an aggregate makes sense, and note what it needs
            type(expr_t), intent(in) :: e
            integer, intent(in) :: k
            integer :: j, n
            n = 0
            ops(k) = 0
            if (allocated(e%tokens)) then
                n = size(e%tokens)
                ops(k) = e%tokens(n)%op
            end if
            if (ops(k) < OP_SUM) then
                err = 'expected an aggregate, such as mean(col("x"))'
                return
            end if
            from(k) = 0
            if (ops(k) == OP_ROW_COUNT) return
            if (ops(k) == OP_QUANTILE) then
                if (.not. (e%tokens(n)%r >= 0 .and. e%tokens(n)%r <= 1)) then
                    err = 'a quantile must be from 0 to 1, such as 0.25, and a quartile from 0 to 4'
                    return
                end if
            end if

            do j = 1, ninputs
                if (same_tokens(inputs(j)%tokens, e%tokens(:n-1))) exit
            end do
            if (j > ninputs) then
                call add_input(columns, nrows, e%tokens(:n-1), inputs(j), err)
                if (len(err) > 0) return
                ninputs = j
            end if
            from(k) = j
            call add_needs(ops(k), inputs(j), columns, nrows, allocated(plan%rows), err)
        end subroutine

    end subroutine

    function aggregate_name(e) result(name)
        !! What to call the result
        type(expr_t), intent(in) :: e
        character(:), allocatable :: name
        if (allocated(e%name)) then
            name = e%name
            return
        end if
        name = op_name(e%tokens(size(e%tokens))%op)
        if (e%tokens(size(e%tokens))%op == OP_QUANTILE) name = quantile_name(e%tokens(size(e%tokens))%r)
        if (size(e%tokens) /= 2) return
        if (e%tokens(1)%op == OP_COL) name = e%tokens(1)%s//'_'//name
    end function

    pure function quantile_name(q) result(name)
        !! Such as q25 or q99.9, so that several quantiles have different names
        real(real64), intent(in) :: q
        character(:), allocatable :: name
        character(12) :: text
        integer :: n
        write(text, '(f12.4)') 100 * q
        n = len(text)
        do while (text(n:n) == '0')
            n = n - 1
        end do
        if (text(n:n) == '.') n = n - 1
        name = 'q'//trim(adjustl(text(:n)))
    end function

    pure logical function same_tokens(a, b)
        type(token_t), intent(in) :: a(:), b(:)
        integer :: i
        same_tokens = size(a) == size(b)
        if (.not. same_tokens) return
        do i = 1, size(a)
            same_tokens = a(i)%op == b(i)%op .and. a(i)%i == b(i)%i .and. (a(i)%l .eqv. b(i)%l) .and. &
                          transfer(a(i)%r, 1_int64) == transfer(b(i)%r, 1_int64) .and. &
                          (allocated(a(i)%s) .eqv. allocated(b(i)%s))
            if (same_tokens .and. allocated(a(i)%s)) then
                same_tokens = len(a(i)%s) == len(b(i)%s)
                if (same_tokens) same_tokens = a(i)%s == b(i)%s
            end if
            if (.not. same_tokens) return
        end do
    end function

    subroutine add_input(columns, nrows, tokens, input, err)
        !! Find the type of something that will be aggregated
        type(column_t), intent(in), target :: columns(:)
        integer, intent(in) :: nrows
        type(token_t), intent(in) :: tokens(:)
        type(input_t), intent(inout), target :: input
        character(:), allocatable, intent(inout) :: err
        type(rows_t) :: rows
        integer :: i, j

        ! One at a time, as gfortran 11 doesn't copy all of the strings otherwise
        allocate(input%tokens(size(tokens)))
        do i = 1, size(tokens)
            input%tokens(i) = tokens(i)
        end do
        if (size(tokens) == 0) then
            err = 'the expression is empty'
            return
        end if
        if (size(tokens) == 1 .and. tokens(1)%op == OP_COL) then
            do j = 1, size(columns)
                if (columns(j)%name == tokens(1)%s) input%icol = j
            end do
            if (input%icol == 0) then
                err = 'no column called "'//tokens(1)%s//'"'
                return
            end if
            input%column => columns(input%icol)
            input%dtype = input%column%dtype
            input%has_null = input%column%null_count > 0
            return
        end if
        if (is_string_fill(columns, tokens)) then
            input%dtype = DT_STRING
        else
            call eval_rows(columns, 0, min(nrows, ROWS_AT_A_TIME), tokens, input%dtype, rows%ints, rows%reals, &
                           rows%valid, err)
            if (len(err) > 0) return
        end if
        if (input%dtype == DT_STRING) call make_column(columns, nrows, input, err)
    end subroutine

    subroutine make_column(columns, nrows, input, err)
        !! Evaluate the whole of an expression
        type(column_t), intent(in) :: columns(:)
        integer, intent(in) :: nrows
        type(input_t), intent(inout), target :: input
        character(:), allocatable, intent(inout) :: err
        if (associated(input%column)) return
        call eval_column(columns, nrows, input%tokens, input%made, err)
        input%column => input%made
        input%has_null = input%made%null_count > 0
    end subroutine

    subroutine add_needs(op, input, columns, nrows, listed, err)
        !! Note what an aggregate needs to know about each group
        integer, intent(in) :: op
        type(input_t), intent(inout), target :: input
        type(column_t), intent(in) :: columns(:)
        integer, intent(in) :: nrows
        logical, intent(in) :: listed       !! The plan's rows aren't in their original order
        character(:), allocatable, intent(inout) :: err
        character(:), allocatable :: name
        logical :: is_real

        name = ''
        if (input%icol > 0) name = input%column%name
        is_real = input%dtype == DT_REAL32 .or. input%dtype == DT_REAL64
        if (any(op == [OP_SUM, OP_MEAN, OP_STD, OP_VAR, OP_MEDIAN, OP_QUANTILE])) then
            ! There's no type for the square of a duration, so there's no variance
            if (input%dtype == DT_STRING .or. is_time(input%dtype) .or. &
                (input%dtype == DT_DURATION .and. op == OP_VAR)) then
                err = 'cannot use '//op_name(op)//' on '//dtype_name(input%dtype)//' column "'//name//'"'
                return
            end if
        end if

        ! These need the values to stay in memory
        if (listed .or. any(op == [OP_FIRST, OP_LAST, OP_MEDIAN, OP_QUANTILE])) then
            call make_column(columns, nrows, input, err)
            if (len(err) > 0) return
        end if
        select case (op)
        case (OP_FIRST, OP_LAST)
            return
        case (OP_SUM)
            input%want_sum = .true.
            input%use_ints = input%use_ints .or. .not. is_real
            ! For a duration, the sum of reals shows whether that of integers is too large
            if (input%dtype == DT_DURATION) input%want_mean = .true.
        case (OP_MEAN)
            input%want_mean = .true.
        case (OP_STD, OP_VAR)
            input%want_spread = .true.
        case (OP_MIN)
            input%want_min = .true.
        case (OP_MAX)
            input%want_max = .true.
        end select
        input%want_count = .true.
        if (is_real .and. (input%want_min .or. input%want_max)) then
            input%want_min = .true.         ! It takes both to tell when there's nothing but NaNs
            input%want_max = .true.
        end if
        input%use_reals = input%use_reals .or. is_real .or. input%want_mean .or. input%want_spread
        input%use_ints = input%use_ints .or. (.not. is_real .and. (input%want_min .or. input%want_max))
        if (input%dtype == DT_STRING) then
            input%use_ints = .false.
            input%use_reals = .false.
        end if
    end subroutine

    ! ---- Going through the rows ----

    subroutine run(columns, plan, inputs, sizes)
        type(column_t), intent(in) :: columns(:)
        type(plan_t), intent(in) :: plan
        type(input_t), intent(inout) :: inputs(:)
        integer, contiguous, intent(inout) :: sizes(:,:)
        integer :: g, j, p, r

        g = plan%ngroups
        r = plan%nresults
        do j = 1, size(inputs)
            associate (a => inputs(j), is_real => inputs(j)%dtype == DT_REAL32 .or. inputs(j)%dtype == DT_REAL64)
                if (a%want_count .and. a%has_null) allocate(a%n(g, r))
                if (a%dtype == DT_STRING) cycle
                if (a%want_sum .and. .not. is_real) allocate(a%isum(g, r))
                if (a%want_mean .or. (a%want_sum .and. is_real)) allocate(a%rsum(g, r))
                if (a%want_min .and. .not. is_real) allocate(a%imin(g, r))
                if (a%want_max .and. .not. is_real) allocate(a%imax(g, r))
                if (a%want_min .and. is_real) allocate(a%rmin(g, r), a%rmax(g, r))
                if (a%want_spread) allocate(a%shift(g, r), a%dsum(g, r), a%dsquares(g, r))
            end associate
        end do

        !$omp parallel do schedule(static, 1) num_threads(plan%nthreads)
        do p = 1, plan%npieces
            call do_piece(columns, plan, p, inputs, sizes)
        end do
        !$omp end parallel do
        call combine(plan, inputs, sizes)
    end subroutine

    subroutine do_piece(columns, plan, p, inputs, sizes)
        type(column_t), intent(in) :: columns(:)
        type(plan_t), intent(in) :: plan
        integer, intent(in) :: p
        type(input_t), intent(inout) :: inputs(:)
        integer, contiguous, intent(inout) :: sizes(:,:)
        type(rows_t), target :: buffers(size(inputs))
        integer, parameter :: MANY_GROUPS = 8192
        integer :: a, b, c, first, j, r, step, z
        logical :: one

        r = min(p, plan%nresults)
        ! The groups that this piece has
        b = 1
        c = plan%ngroups
        if (allocated(plan%base)) then
            b = plan%base(p) + 1
            c = plan%base(p+1)
        end if
        one = .not. allocated(plan%group)
        sizes(b:c, r) = 0
        do j = 1, size(inputs)
            call start_results(inputs(j), b, c, r)
        end do
        ! With lots of groups, the results for all of the inputs might not fit in the cache at
        ! once. Then it's better to finish with one before starting the next
        step = ROWS_AT_A_TIME
        if (c - b >= MANY_GROUPS) step = max(1, plan%start(p+1) - plan%start(p))
        do first = plan%start(p), plan%start(p+1) - 1, step
            do j = 0, size(inputs)      ! 0 is for counting the rows
                if (j > 0) then
                    if (.not. inputs(j)%want_count) cycle
                end if
                do a = first, min(first + step, plan%start(p+1)) - 1, ROWS_AT_A_TIME
                    z = min(a + ROWS_AT_A_TIME, plan%start(p+1)) - 1
                    if (j == 0) then
                        if (one) then
                            sizes(1, r) = sizes(1, r) + z - a + 1
                        else
                            call count_rows(plan%group(a:z), sizes(b:c, r))
                        end if
                        cycle
                    end if
                    if (allocated(plan%rows)) then
                        call gather(inputs(j)%column, plan%rows(a:z), inputs(j)%use_ints, inputs(j)%use_reals, buffers(j))
                    else
                        call read_rows(inputs(j), columns, a, z, buffers(j))
                    end if
                    if (one) then
                        call add_to_one(inputs(j), z - a + 1, r, buffers(j))
                    else
                        call add_to_groups(inputs(j), plan%group(a:z), b, c, r, buffers(j))
                    end if
                end do
            end do
        end do
    end subroutine

    subroutine start_results(a, b, c, r)
        !! The results for groups b to c before there are any rows
        type(input_t), intent(inout) :: a
        integer, intent(in) :: b, c, r
        if (allocated(a%n)) a%n(b:c, r) = 0
        if (allocated(a%isum)) a%isum(b:c, r) = 0
        if (allocated(a%rsum)) a%rsum(b:c, r) = 0
        if (allocated(a%imin)) a%imin(b:c, r) = huge(1_int64)
        if (allocated(a%imax)) a%imax(b:c, r) = -huge(1_int64)
        if (allocated(a%rmin)) a%rmin(b:c, r) = ieee_value(1.0_real64, ieee_positive_inf)
        if (allocated(a%rmax)) a%rmax(b:c, r) = ieee_value(1.0_real64, ieee_negative_inf)
        if (allocated(a%shift)) then
            a%shift(b:c, r) = ieee_value(1.0_real64, ieee_quiet_nan)     ! Until there's a value
            a%dsum(b:c, r) = 0
            a%dsquares(b:c, r) = 0
        end if
    end subroutine

    subroutine read_rows(a, columns, first, last, rows)
        !! Get the values in rows first to last
        type(input_t), intent(in) :: a
        type(column_t), intent(in) :: columns(:)
        integer, intent(in) :: first, last
        type(rows_t), intent(inout), target :: rows
        character(:), allocatable :: err
        integer :: dtype

        if (.not. associated(a%column)) then
            err = ''
            call eval_rows(columns, first - 1, last - first + 1, a%tokens, dtype, rows%ints, rows%reals, rows%valid, err)
            if (a%use_reals .and. dtype /= DT_REAL64) rows%reals = real(rows%ints, real64)
            if (a%use_ints) rows%i => rows%ints
            if (a%use_reals) rows%x => rows%reals
            return
        end if
        call copy_rows(a%column, first, last, a%use_ints, a%use_reals, rows)
    end subroutine

    subroutine copy_rows(column, first, last, use_ints, use_reals, rows)
        !! The part of read_rows for a column. It's separate for the reason given in parallel_mod
        type(column_t), intent(in), target :: column
        integer, intent(in) :: first, last
        logical, intent(in) :: use_ints, use_reals
        type(rows_t), intent(inout), target :: rows
        integer :: i, m

        m = last - first + 1
        if (column%null_count > 0) call unpack_valid(column, first - 1, m, rows%valid)
        if (use_ints .and. allocated(column%i64)) then
            rows%i => column%i64(first:last)
        else if (use_ints) then
            call set_size(rows)
            rows%i => rows%ints(:m)
            if (allocated(column%i32)) then
                do i = 1, m
                    rows%ints(i) = column%i32(first+i-1)
                end do
            else
                do i = 1, m
                    rows%ints(i) = merge(1, 0, column%bool(first+i-1))
                end do
            end if
        end if
        if (use_reals .and. allocated(column%r64)) then
            rows%x => column%r64(first:last)
        else if (use_reals) then
            call set_size(rows)
            rows%x => rows%reals(:m)
            if (allocated(column%i32)) then
                do i = 1, m
                    rows%reals(i) = real(column%i32(first+i-1), real64)
                end do
            else if (allocated(column%i64)) then
                do i = 1, m
                    rows%reals(i) = real(column%i64(first+i-1), real64)
                end do
            else if (allocated(column%r32)) then
                do i = 1, m
                    rows%reals(i) = real(column%r32(first+i-1), real64)
                end do
            else
                do i = 1, m
                    rows%reals(i) = merge(1.0_real64, 0.0_real64, column%bool(first+i-1))
                end do
            end if
        end if
    end subroutine

    subroutine set_size(rows)
        type(rows_t), intent(inout) :: rows
        if (.not. allocated(rows%ints)) allocate(rows%ints(ROWS_AT_A_TIME), rows%reals(ROWS_AT_A_TIME))
    end subroutine

    subroutine gather(column, list, use_ints, use_reals, rows)
        !! Get values for a list of rows
        type(column_t), intent(in) :: column
        integer, contiguous, intent(in) :: list(:)
        logical, intent(in) :: use_ints, use_reals
        type(rows_t), intent(inout), target :: rows
        integer :: i, m

        m = size(list)
        call set_size(rows)
        rows%i => rows%ints(:m)
        rows%x => rows%reals(:m)
        if (column%null_count > 0) then
            if (.not. allocated(rows%valid)) allocate(rows%valid(ROWS_AT_A_TIME))
            do i = 1, m
                rows%valid(i) = ibits(column%validity((list(i) - 1) / 8 + 1), mod(list(i) - 1, 8), 1)
            end do
        end if
        if (use_ints) then
            if (allocated(column%i64)) then
                do i = 1, m
                    rows%ints(i) = column%i64(list(i))
                end do
            else if (allocated(column%i32)) then
                do i = 1, m
                    rows%ints(i) = column%i32(list(i))
                end do
            else
                do i = 1, m
                    rows%ints(i) = merge(1, 0, column%bool(list(i)))
                end do
            end if
        end if
        if (.not. use_reals) return
        if (allocated(column%r64)) then
            do i = 1, m
                rows%reals(i) = column%r64(list(i))
            end do
        else if (allocated(column%i64)) then
            do i = 1, m
                rows%reals(i) = real(column%i64(list(i)), real64)
            end do
        else if (allocated(column%i32)) then
            do i = 1, m
                rows%reals(i) = real(column%i32(list(i)), real64)
            end do
        else if (allocated(column%r32)) then
            do i = 1, m
                rows%reals(i) = real(column%r32(list(i)), real64)
            end do
        else
            do i = 1, m
                rows%reals(i) = merge(1.0_real64, 0.0_real64, column%bool(list(i)))
            end do
        end if
    end subroutine

    subroutine add_to_groups(a, group, b, c, r, rows)
        !! Add some rows to the results for groups b to c
        type(input_t), intent(inout) :: a
        integer, contiguous, intent(in) :: group(:)
        integer, intent(in) :: b, c, r
        type(rows_t), intent(in) :: rows
        integer :: m

        m = size(group)
        if (allocated(a%n)) then
            if (allocated(rows%valid)) then
                call count_valid(group, rows%valid(:m), a%n(b:c, r))
            else
                call count_rows(group, a%n(b:c, r))
            end if
        end if
        ! Values in null rows are always zero, so they can be included in sums
        if (allocated(a%isum)) call sum_ints(group, rows%i, a%isum(b:c, r))
        if (allocated(a%imin)) call min_ints(group, rows%i, rows%valid, a%imin(b:c, r))
        if (allocated(a%imax)) call max_ints(group, rows%i, rows%valid, a%imax(b:c, r))
        if (allocated(a%rsum)) call sum_reals(group, rows%x, a%rsum(b:c, r))
        if (allocated(a%rmin)) call range_reals(group, rows%x, rows%valid, a%rmin(b:c, r), a%rmax(b:c, r))
        if (allocated(a%shift)) call spread_reals(group, rows%x, rows%valid, a%shift(b:c, r), a%dsum(b:c, r), &
                                                  a%dsquares(b:c, r))
    end subroutine

    ! These are separate so that the compiler knows that the arrays don't overlap

    pure subroutine count_rows(group, n)
        integer, contiguous, intent(in) :: group(:)
        integer, contiguous, intent(inout) :: n(:)
        integer :: i
        do i = 1, size(group)
            n(group(i)) = n(group(i)) + 1
        end do
    end subroutine

    pure subroutine count_valid(group, valid, n)
        integer, contiguous, intent(in) :: group(:)
        integer(int8), contiguous, intent(in) :: valid(:)
        integer, contiguous, intent(inout) :: n(:)
        integer :: i
        do i = 1, size(group)
            n(group(i)) = n(group(i)) + valid(i)
        end do
    end subroutine

    pure subroutine sum_ints(group, x, total)
        integer, contiguous, intent(in) :: group(:)
        integer(int64), contiguous, intent(in) :: x(:)
        integer(int64), contiguous, intent(inout) :: total(:)
        integer :: i
        do i = 1, size(group)
            total(group(i)) = total(group(i)) + x(i)
        end do
    end subroutine

    pure subroutine sum_reals(group, x, total)
        integer, contiguous, intent(in) :: group(:)
        real(real64), contiguous, intent(in) :: x(:)
        real(real64), contiguous, intent(inout) :: total(:)
        integer :: i
        do i = 1, size(group)
            total(group(i)) = total(group(i)) + x(i)
        end do
    end subroutine

    pure subroutine min_ints(group, x, valid, lowest)
        integer, contiguous, intent(in) :: group(:)
        integer(int64), contiguous, intent(in) :: x(:)
        integer(int8), allocatable, intent(in) :: valid(:)
        integer(int64), contiguous, intent(inout) :: lowest(:)
        integer :: i
        if (allocated(valid)) then
            do i = 1, size(group)
                if (valid(i) == 1) lowest(group(i)) = min(lowest(group(i)), x(i))
            end do
        else
            do i = 1, size(group)
                lowest(group(i)) = min(lowest(group(i)), x(i))
            end do
        end if
    end subroutine

    pure subroutine max_ints(group, x, valid, highest)
        integer, contiguous, intent(in) :: group(:)
        integer(int64), contiguous, intent(in) :: x(:)
        integer(int8), allocatable, intent(in) :: valid(:)
        integer(int64), contiguous, intent(inout) :: highest(:)
        integer :: i
        if (allocated(valid)) then
            do i = 1, size(group)
                if (valid(i) == 1) highest(group(i)) = max(highest(group(i)), x(i))
            end do
        else
            do i = 1, size(group)
                highest(group(i)) = max(highest(group(i)), x(i))
            end do
        end if
    end subroutine

    pure subroutine range_reals(group, x, valid, lowest, highest)
        !! NaNs are ignored, as comparing anything with one is false
        integer, contiguous, intent(in) :: group(:)
        real(real64), contiguous, intent(in) :: x(:)
        integer(int8), allocatable, intent(in) :: valid(:)
        real(real64), contiguous, intent(inout) :: lowest(:), highest(:)
        integer :: g, i
        do i = 1, size(group)
            if (allocated(valid)) then
                if (valid(i) == 0) cycle
            end if
            g = group(i)
            if (x(i) < lowest(g)) lowest(g) = x(i)
            if (x(i) > highest(g)) highest(g) = x(i)
        end do
    end subroutine

    pure subroutine spread_reals(group, x, valid, shift, total, squares)
        integer, contiguous, intent(in) :: group(:)
        real(real64), contiguous, intent(in) :: x(:)
        integer(int8), allocatable, intent(in) :: valid(:)
        real(real64), contiguous, intent(inout) :: shift(:), total(:), squares(:)
        real(real64) :: d
        integer :: g, i
        do i = 1, size(group)
            if (allocated(valid)) then
                if (valid(i) == 0) cycle
            end if
            g = group(i)
            if (shift(g) /= shift(g)) shift(g) = x(i)
            d = x(i) - shift(g)
            total(g) = total(g) + d
            squares(g) = squares(g) + d*d
        end do
    end subroutine

    ! ---- When there's only one group ----

    subroutine add_to_one(a, m, r, rows)
        !! As add_to_groups. With nowhere to look up, the CPU can do several values at once
        type(input_t), intent(inout) :: a
        integer, intent(in) :: m, r
        type(rows_t), intent(in) :: rows
        integer :: i

        if (allocated(a%n)) then
            if (allocated(rows%valid)) then
                a%n(1, r) = a%n(1, r) + sum(int(rows%valid(:m)))
            else
                a%n(1, r) = a%n(1, r) + m
            end if
        end if
        if (allocated(a%isum)) a%isum(1, r) = a%isum(1, r) + sum(rows%i)
        if (allocated(rows%valid)) then
            if (allocated(a%imin)) then
                do i = 1, m
                    if (rows%valid(i) == 1) a%imin(1, r) = min(a%imin(1, r), rows%i(i))
                end do
            end if
            if (allocated(a%imax)) then
                do i = 1, m
                    if (rows%valid(i) == 1) a%imax(1, r) = max(a%imax(1, r), rows%i(i))
                end do
            end if
        else
            if (allocated(a%imin)) a%imin(1, r) = min(a%imin(1, r), minval(rows%i))
            if (allocated(a%imax)) a%imax(1, r) = max(a%imax(1, r), maxval(rows%i))
        end if
        if (allocated(a%rsum)) call sum_one(rows%x, a%rsum(1, r))
        if (allocated(a%rmin)) call range_one(rows%x, rows%valid, a%rmin(1, r), a%rmax(1, r))
        if (allocated(a%shift)) call spread_one(rows%x, rows%valid, a%shift(1, r), a%dsum(1, r), a%dsquares(1, r))
    end subroutine

    ! Compilers mustn't change the order that reals are added in, so these ask for several
    ! separate totals. There are always the same number, so it doesn't affect the result

    pure subroutine sum_one(x, total)
        real(real64), contiguous, intent(in) :: x(:)
        real(real64), intent(inout) :: total
        real(real64) :: part(LANES)
        integer :: i, k
        part = 0
        do i = 0, size(x) - LANES, LANES
            do k = 1, LANES
                part(k) = part(k) + x(i+k)
            end do
        end do
        do i = size(x) - mod(size(x), LANES) + 1, size(x)
            part(1) = part(1) + x(i)
        end do
        total = total + sum_parts(part)
    end subroutine

    pure real(real64) function sum_parts(part)
        real(real64), intent(in) :: part(LANES)
        integer :: k
        sum_parts = 0
        do k = 1, LANES
            sum_parts = sum_parts + part(k)
        end do
    end function

    pure subroutine range_one(x, valid, lowest, highest)
        real(real64), contiguous, intent(in) :: x(:)
        integer(int8), allocatable, intent(in) :: valid(:)
        real(real64), intent(inout) :: lowest, highest
        real(real64) :: lo(LANES), hi(LANES)
        integer :: i, k
        if (allocated(valid)) then
            do i = 1, size(x)
                if (valid(i) == 0) cycle
                if (x(i) < lowest) lowest = x(i)
                if (x(i) > highest) highest = x(i)
            end do
            return
        end if
        lo = lowest
        hi = highest
        do i = 0, size(x) - LANES, LANES
            do k = 1, LANES
                lo(k) = merge(x(i+k), lo(k), x(i+k) < lo(k))
                hi(k) = merge(x(i+k), hi(k), x(i+k) > hi(k))
            end do
        end do
        do i = size(x) - mod(size(x), LANES) + 1, size(x)
            if (x(i) < lo(1)) lo(1) = x(i)
            if (x(i) > hi(1)) hi(1) = x(i)
        end do
        do k = 1, LANES
            if (lo(k) < lowest) lowest = lo(k)
            if (hi(k) > highest) highest = hi(k)
        end do
    end subroutine

    pure subroutine spread_one(x, valid, shift, total, squares)
        real(real64), contiguous, intent(in) :: x(:)
        integer(int8), allocatable, intent(in) :: valid(:)
        real(real64), intent(inout) :: shift, total, squares
        real(real64) :: d, part(LANES), squared(LANES)
        integer :: i, k
        if (allocated(valid)) then
            do i = 1, size(x)
                if (valid(i) == 0) cycle
                if (shift /= shift) shift = x(i)
                d = x(i) - shift
                total = total + d
                squares = squares + d*d
            end do
            return
        end if
        if (size(x) == 0) return
        if (shift /= shift) shift = x(1)
        part = 0
        squared = 0
        do i = 0, size(x) - LANES, LANES
            do k = 1, LANES
                d = x(i+k) - shift
                part(k) = part(k) + d
                squared(k) = squared(k) + d*d
            end do
        end do
        do i = size(x) - mod(size(x), LANES) + 1, size(x)
            d = x(i) - shift
            part(1) = part(1) + d
            squared(1) = squared(1) + d*d
        end do
        total = total + sum_parts(part)
        squares = squares + sum_parts(squared)
    end subroutine

    ! ---- Results ----

    subroutine combine(plan, inputs, sizes)
        !! Combine the results of each piece, in order. They end up in the first piece's. From
        !! then on, dsquares is the sum of squared differences from the mean
        type(plan_t), intent(in) :: plan
        type(input_t), intent(inout) :: inputs(:)
        integer, contiguous, intent(inout) :: sizes(:,:)
        integer, parameter :: CHUNK = 512       ! Groups to do at a time, so that they stay in the cache
        integer :: b, c, g, j, k, r

        !$omp parallel do private(b, c, g, j, r) num_threads(threads_for(size(sizes)))
        do k = 1, (plan%ngroups + CHUNK - 1) / CHUNK
            b = (k - 1) * CHUNK + 1
            c = min(k * CHUNK, plan%ngroups)
            do j = 1, size(inputs)
                associate (a => inputs(j))
                    if (allocated(a%shift)) then
                        do g = b, c
                            if (allocated(a%n)) then
                                call combine_spread(a%n(g, :), a%shift(g, :), a%dsum(g, :), a%dsquares(g, :))
                            else
                                call combine_spread(sizes(g, :), a%shift(g, :), a%dsum(g, :), a%dsquares(g, :))
                            end if
                        end do
                    end if
                    do r = 2, plan%nresults
                        if (allocated(a%n)) a%n(b:c, 1) = a%n(b:c, 1) + a%n(b:c, r)
                        if (allocated(a%isum)) a%isum(b:c, 1) = a%isum(b:c, 1) + a%isum(b:c, r)
                        if (allocated(a%rsum)) a%rsum(b:c, 1) = a%rsum(b:c, 1) + a%rsum(b:c, r)
                        if (allocated(a%imin)) a%imin(b:c, 1) = min(a%imin(b:c, 1), a%imin(b:c, r))
                        if (allocated(a%imax)) a%imax(b:c, 1) = max(a%imax(b:c, 1), a%imax(b:c, r))
                        if (.not. allocated(a%rmin)) cycle
                        do g = b, c
                            if (a%rmin(g, r) < a%rmin(g, 1)) a%rmin(g, 1) = a%rmin(g, r)
                            if (a%rmax(g, r) > a%rmax(g, 1)) a%rmax(g, 1) = a%rmax(g, r)
                        end do
                    end do
                end associate
            end do
            do r = 2, plan%nresults
                sizes(b:c, 1) = sizes(b:c, 1) + sizes(b:c, r)
            end do
        end do
        !$omp end parallel do
    end subroutine

    pure subroutine combine_spread(n, shift, total, squares)
        !! This is Chan's method, which avoids subtracting numbers that are almost the same
        integer, intent(in) :: n(:)
        real(real64), intent(in) :: shift(:), total(:)
        real(real64), intent(inout) :: squares(:)
        real(real64) :: mean, next_mean, next, so_far, share
        integer(int64) :: m
        integer :: r
        m = 0
        mean = 0
        so_far = 0
        do r = 1, size(n)
            if (n(r) == 0) cycle
            next_mean = shift(r) + total(r) / n(r)
            next = squares(r) - total(r) * (total(r) / n(r))
            if (next < 0) next = 0          ! From rounding
            if (m == 0) then
                mean = next_mean
                so_far = next
            else
                share = real(n(r), real64) / real(m + n(r), real64)
                so_far = so_far + next + (next_mean - mean)**2 * share * real(m, real64)
                mean = mean + (next_mean - mean) * share
            end if
            m = m + n(r)
        end do
        squares(1) = so_far
    end subroutine

    subroutine finish_counts(plan, n, out)
        type(plan_t), intent(in) :: plan
        integer, intent(in) :: n(:,:)
        type(column_t), intent(out) :: out
        integer :: i
        out%dtype = DT_INT64
        out%nrows = size(plan%order)
        allocate(out%i64(out%nrows))
        !$omp parallel do num_threads(threads_for(out%nrows))
        do i = 1, out%nrows
            out%i64(i) = n(plan%order(i), 1)
        end do
        !$omp end parallel do
    end subroutine

    subroutine finish(token, a, plan, sizes, out, err)
        !! Make the column for one aggregate
        type(token_t), intent(in) :: token
        type(input_t), intent(in), target :: a
        type(plan_t), intent(in) :: plan
        integer, intent(in), target :: sizes(:,:)
        type(column_t), intent(out) :: out
        character(:), allocatable, intent(inout) :: err
        integer, pointer :: n(:,:)
        integer, allocatable :: rows(:)
        logical, allocatable :: keep(:)
        character(:), allocatable :: name
        integer :: fewest, g, i, m, nt, op, missing

        op = token%op
        n => sizes
        if (allocated(a%n)) n => a%n
        m = size(plan%order)
        nt = threads_for(m)
        select case (op)
        case (OP_COUNT)
            call finish_counts(plan, n, out)
            return
        case (OP_FIRST)
            call a%column%take_or_null(plan%key_rows, out)
            return
        case (OP_LAST)
            call find_last(plan, rows)
            call a%column%take_or_null(rows(plan%order), out)
            return
        case (OP_MIN, OP_MAX)
            if (a%dtype == DT_STRING) then
                call find_extreme(plan, a%column, op == OP_MIN, rows)
                call a%column%take_or_null(rows(plan%order), out)
                return
            end if
        end select

        out%nrows = m
        fewest = 1          ! Null if there are fewer values than this
        select case (op)
        case (OP_SUM)
            fewest = 0
            if (allocated(a%isum)) then
                out%dtype = DT_INT64
                call take_ints(a%isum(:, 1))
                if (a%dtype == DT_DURATION) then
                    out%dtype = DT_DURATION
                    name = ''
                    if (a%icol > 0) name = a%column%name
                    if (any(abs(a%rsum(plan%order, 1)) > LONGEST)) then
                        err = 'the sum of duration column "'//name//'" is too large'
                    end if
                end if
            else
                out%dtype = DT_REAL64
                allocate(out%r64(m))
                !$omp parallel do num_threads(nt)
                do i = 1, m
                    out%r64(i) = a%rsum(plan%order(i), 1)
                end do
                !$omp end parallel do
            end if
        case (OP_MEAN)
            out%dtype = DT_REAL64
            allocate(out%r64(m))
            !$omp parallel do private(g) num_threads(nt)
            do i = 1, m
                g = plan%order(i)
                out%r64(i) = a%rsum(g, 1) / max(n(g, 1), 1)
            end do
            !$omp end parallel do
        case (OP_STD, OP_VAR)
            ! Of a sample, so divide by n-1
            fewest = 2
            out%dtype = DT_REAL64
            allocate(out%r64(m))
            !$omp parallel do private(g) num_threads(nt)
            do i = 1, m
                g = plan%order(i)
                out%r64(i) = a%dsquares(g, 1) / max(n(g, 1) - 1, 1)
                if (op == OP_STD) out%r64(i) = sqrt(out%r64(i))
            end do
            !$omp end parallel do
        case (OP_MEDIAN, OP_QUANTILE)
            out%dtype = DT_REAL64
            call quantiles(plan, a, n, merge(0.5_real64, token%r, op == OP_MEDIAN), out%r64)
        case (OP_MIN, OP_MAX)
            out%dtype = a%dtype
            if (allocated(a%rmin)) then
                allocate(out%r64(m))
                !$omp parallel do private(g) num_threads(nt)
                do i = 1, m
                    g = plan%order(i)
                    out%r64(i) = merge(a%rmin(g, 1), a%rmax(g, 1), op == OP_MIN)
                    if (a%rmin(g, 1) > a%rmax(g, 1)) out%r64(i) = ieee_value(1.0_real64, ieee_quiet_nan)
                end do
                !$omp end parallel do
                if (a%dtype == DT_REAL32) then
                    allocate(out%r32(m))
                    do i = 1, m         ! Nulls could be too large for a real32
                        out%r32(i) = 0
                        if (n(plan%order(i), 1) > 0) out%r32(i) = real(out%r64(i), real32)
                    end do
                    deallocate(out%r64)
                end if
            else if (op == OP_MIN) then
                call take_ints(a%imin(:, 1))
            else
                call take_ints(a%imax(:, 1))
            end if
        end select
        if (len(err) > 0) return
        if (a%dtype == DT_DURATION .and. allocated(out%r64)) then       ! To the nearest microsecond
            out%dtype = DT_DURATION
            allocate(out%i64(m))
            out%i64 = nint(out%r64, int64)
            deallocate(out%r64)
        end if

        if (fewest == 0) return
        missing = 0
        !$omp parallel do reduction(+: missing) num_threads(nt)
        do i = 1, m
            if (n(plan%order(i), 1) < fewest) missing = missing + 1
        end do
        !$omp end parallel do
        if (missing == 0) return
        allocate(keep(m))
        !$omp parallel do num_threads(nt)
        do i = 1, m
            keep(i) = n(plan%order(i), 1) >= fewest
        end do
        !$omp end parallel do
        out%name = ''
        call out%set_valid(keep)

      contains

        subroutine take_ints(x)
            !! Put integers in the array for this type of column
            integer(int64), contiguous, intent(in) :: x(:)
            integer :: g, i
            select case (out%dtype)
            case (DT_INT32, DT_DATE)
                allocate(out%i32(m))
                do i = 1, m
                    g = plan%order(i)
                    out%i32(i) = 0
                    if (n(g, 1) > 0) out%i32(i) = int(x(g), int32)
                end do
            case (DT_LOGICAL)
                allocate(out%bool(m))
                do i = 1, m
                    out%bool(i) = x(plan%order(i)) == 1
                end do
            case default
                allocate(out%i64(m))
                !$omp parallel do num_threads(nt)
                do i = 1, m
                    out%i64(i) = x(plan%order(i))
                end do
                !$omp end parallel do
            end select
        end subroutine

    end subroutine

    pure integer function row_at(plan, k)
        type(plan_t), intent(in) :: plan
        integer, intent(in) :: k
        row_at = k
        if (allocated(plan%rows)) row_at = plan%rows(k)
    end function

    pure integer function group_at(plan, p, k)
        !! The group of the row at position k, which is in piece p
        type(plan_t), intent(in) :: plan
        integer, intent(in) :: p, k
        group_at = 1
        if (allocated(plan%group)) group_at = plan%group(k)
        if (allocated(plan%base)) group_at = group_at + plan%base(p)
    end function

    subroutine find_last(plan, rows)
        !! The last row in each group, or 0 if it's empty
        type(plan_t), intent(in) :: plan
        integer, allocatable, intent(out) :: rows(:)
        integer, allocatable :: parts(:,:)
        integer :: k, p, r

        allocate(parts(plan%ngroups, plan%nresults), source=0)
        !$omp parallel do schedule(static, 1) private(k, r) num_threads(plan%nthreads)
        do p = 1, plan%npieces
            r = min(p, plan%nresults)
            do k = plan%start(p), plan%start(p+1) - 1
                parts(group_at(plan, p, k), r) = row_at(plan, k)
            end do
        end do
        !$omp end parallel do
        rows = maxval(parts, dim=2)
    end subroutine

    subroutine find_extreme(plan, column, want_min, rows)
        !! The first row that has the minimum or maximum string in each group, or 0 if there are
        !! only nulls
        type(plan_t), intent(in) :: plan
        type(column_t), intent(in) :: column
        logical, intent(in) :: want_min
        integer, allocatable, intent(out) :: rows(:)
        integer, allocatable :: parts(:,:)
        integer :: g, i, k, p, r

        allocate(parts(plan%ngroups, plan%nresults), source=0)
        !$omp parallel do schedule(static, 1) private(g, i, k, r) num_threads(plan%nthreads)
        do p = 1, plan%npieces
            r = min(p, plan%nresults)
            do k = plan%start(p), plan%start(p+1) - 1
                i = row_at(plan, k)
                if (.not. column%is_valid(i)) cycle
                g = group_at(plan, p, k)
                if (better(i, parts(g, r))) parts(g, r) = i
            end do
        end do
        !$omp end parallel do
        do r = 2, plan%nresults
            do g = 1, plan%ngroups
                if (parts(g, r) == 0) cycle
                if (better(parts(g, r), parts(g, 1))) parts(g, 1) = parts(g, r)
            end do
        end do
        rows = parts(:, 1)

      contains

        pure logical function better(i, j)
            !! Should row i replace row j, which came before it? j is 0 if there isn't one
            integer, intent(in) :: i, j
            if (j == 0) then
                better = .true.
            else if (want_min) then
                better = less(i, j)
            else
                better = less(j, i)
            end if
        end function

        pure logical function less(i, j)
            integer, intent(in) :: i, j
            less = column%chars(column%offsets(i)+1:column%offsets(i+1)) < &
                   column%chars(column%offsets(j)+1:column%offsets(j+1))
        end function

    end subroutine

    ! ---- Quantiles ----
    !
    ! These interpolate between the two nearest values, like the defaults in NumPy, Pandas and R.
    ! A median is the 0.5 quantile

    subroutine quantiles(plan, a, n, q, x)
        !! NaN if there are any NaNs in the group
        type(plan_t), intent(in) :: plan
        type(input_t), intent(in), target :: a
        integer, intent(in) :: n(:,:)       !! The first column is how many values aren't null
        real(real64), intent(in) :: q
        real(real64), allocatable, intent(out) :: x(:)
        real(real64), allocatable, target :: tmp(:)
        real(real64), pointer, contiguous :: values(:)
        real(real64), allocatable :: listed(:)
        integer, allocatable :: start(:), next(:,:)
        integer :: i, k, g, p, r, m, total

        call as_reals(a%column, tmp, values)
        if (.not. allocated(plan%group)) then
            x = [quantile_of_all(a%column, values, n(1, 1), q)]
            return
        end if

        ! Put the values from each group together
        allocate(start(plan%ngroups + 1), next(plan%ngroups, plan%nresults))
        !$omp parallel do schedule(static, 1) private(g, k, r) num_threads(plan%nthreads)
        do p = 1, plan%npieces
            r = min(p, plan%nresults)
            if (allocated(plan%base)) then
                next(plan%base(p)+1:plan%base(p+1), r) = 0
            else
                next(:, r) = 0
            end if
            do k = plan%start(p), plan%start(p+1) - 1
                if (.not. a%column%is_valid(row_at(plan, k))) cycle
                g = group_at(plan, p, k)
                next(g, r) = next(g, r) + 1
            end do
        end do
        !$omp end parallel do
        total = 1
        do g = 1, plan%ngroups
            start(g) = total
            do r = 1, plan%nresults
                m = next(g, r)
                next(g, r) = total
                total = total + m
            end do
        end do
        start(plan%ngroups + 1) = total
        allocate(listed(total - 1))
        !$omp parallel do schedule(static, 1) private(i, k, g, r) num_threads(plan%nthreads)
        do p = 1, plan%npieces
            r = min(p, plan%nresults)
            do k = plan%start(p), plan%start(p+1) - 1
                i = row_at(plan, k)
                if (.not. a%column%is_valid(i)) cycle
                g = group_at(plan, p, k)
                listed(next(g, r)) = values(i)
                next(g, r) = next(g, r) + 1
            end do
        end do
        !$omp end parallel do

        allocate(x(size(plan%order)))
        !$omp parallel do private(g) num_threads(plan%nthreads)
        do i = 1, size(plan%order)
            g = plan%order(i)
            x(i) = quantile_of(listed(start(g):start(g+1)-1), q)
        end do
        !$omp end parallel do
    end subroutine

    pure subroutine find_rank(n, q, k, part)
        !! Quantile q of n sorted values is at position k, plus `part` of the way to the next
        integer, intent(in) :: n
        real(real64), intent(in) :: q
        integer, intent(out) :: k
        real(real64), intent(out) :: part
        real(real64) :: position
        position = q * (n - 1)
        k = int(position) + 1
        part = position - (k - 1)
        if (k < n) return
        k = n
        part = 0
    end subroutine

    pure real(real64) function between_values(a, b, part)
        !! The value that's `part` of the way from a to b
        real(real64), intent(in) :: a, b, part
        between_values = a
        if (b > a) between_values = (1 - part)*a + part*b       ! If they're equal, rounding could change it
    end function

    real(real64) function quantile_of(x, q) result(value)
        !! A quantile of an array, which is put in a different order
        real(real64), contiguous, intent(inout) :: x(:)
        real(real64), intent(in) :: q
        real(real64) :: part
        integer :: k
        value = 0
        if (size(x) == 0) return
        if (any(x /= x)) then
            value = ieee_value(1.0_real64, ieee_quiet_nan)
            return
        end if
        call find_rank(size(x), q, k, part)
        call select_kth(x, k)
        value = x(k)
        if (part > 0) value = between_values(value, minval(x(k+1:)), part)
    end function

    real(real64) function quantile_of_all(column, values, n, q) result(value)
        !! A quantile of a whole column. A sample gives two values that it's almost certainly
        !! between. Then it only takes one pass, shared between threads, to count the values below
        !! those and list the few that are between them
        type(column_t), intent(in) :: column
        real(real64), contiguous, intent(in) :: values(:)
        integer, intent(in) :: n            !! How many aren't null
        real(real64), intent(in) :: q
        integer, parameter :: SAMPLE = 16384, MARGIN = SAMPLE / 50
        real(real64), allocatable :: some(:), between(:), listed(:)
        real(real64) :: lo, hi, part
        integer :: counts(5), i, k, m, nblocks, p, a, z, total
        integer, allocatable :: before(:)

        m = size(values)
        if (n < 8 * SAMPLE) then
            allocate(some(n))
            k = 0
            do i = 1, m
                if (.not. column%is_valid(i)) cycle
                k = k + 1
                some(k) = values(i)
            end do
            value = quantile_of(some, q)
            return
        end if

        allocate(some(SAMPLE))
        k = 0
        do p = 1, SAMPLE
            i = block_start(m, SAMPLE, p)
            if (.not. column%is_valid(i)) cycle
            k = k + 1
            some(k) = values(i)
            if (values(i) /= values(i)) then
                value = values(i)
                return
            end if
        end do
        ! Near either end, there's no limit on that side
        lo = ieee_value(1.0_real64, ieee_negative_inf)
        hi = ieee_value(1.0_real64, ieee_positive_inf)
        i = int(q * k) - MARGIN
        if (i >= 1) then
            call select_kth(some(:k), i)
            lo = some(i)
        end if
        i = int(q * k) + MARGIN
        if (i <= k) then
            call select_kth(some(:k), i)
            hi = some(i)
        end if

        nblocks = threads_for(m)
        allocate(listed(m), before(nblocks + 1))
        counts = 0
        !$omp parallel do private(a, z) reduction(+: counts) num_threads(nblocks)
        do p = 1, nblocks
            a = (block_start((m + 7) / 8, nblocks, p) - 1) * 8 + 1
            z = min(m, (block_start((m + 7) / 8, nblocks, p + 1) - 1) * 8)
            call divide(a, z, listed(a:z), counts, before(p+1))
        end do
        !$omp end parallel do
        if (sum(counts) /= n) then          ! NaNs aren't in any of the counts
            value = ieee_value(1.0_real64, ieee_quiet_nan)
            return
        end if
        call find_rank(n, q, k, part)
        total = counts(1) + counts(2)
        if (k <= counts(1) .or. k + merge(1, 0, part > 0) > n - counts(5)) then
            ! The sample was misleading, so do it the slow way
            k = 0
            do i = 1, m
                if (.not. column%is_valid(i)) cycle
                k = k + 1
                listed(k) = values(i)
            end do
            value = quantile_of(listed(:n), q)
            return
        end if
        allocate(between(counts(3)))
        i = 0
        do p = 1, nblocks
            a = (block_start((m + 7) / 8, nblocks, p) - 1) * 8
            between(i+1:i+before(p+1)) = listed(a+1:a+before(p+1))
            i = i + before(p+1)
        end do
        value = ranked(k)
        if (part > 0) value = between_values(value, ranked(k + 1), part)

      contains

        subroutine divide(a, z, listed, counts, nlisted)
            !! Count the values in rows a to z that are below lo, equal to it, between lo and hi,
            !! equal to hi and above it. List the ones that are between them
            integer, intent(in) :: a, z
            real(real64), contiguous, intent(inout) :: listed(:)
            integer, intent(inout) :: counts(5)
            integer, intent(out) :: nlisted
            integer :: below, equal_lo, equal_hi, above, i, n
            real(real64) :: x
            below = 0; equal_lo = 0; equal_hi = 0; above = 0
            n = 0
            do i = a, z
                if (column%null_count > 0) then
                    if (.not. column%is_valid(i)) cycle
                end if
                x = values(i)
                below = below + merge(1, 0, x < lo)
                equal_lo = equal_lo + merge(1, 0, x == lo)
                above = above + merge(1, 0, x > hi)
                equal_hi = equal_hi + merge(1, 0, x == hi)
                ! Write every value but only move on if it's wanted, so there's no branch
                listed(n+1) = x
                n = n + merge(1, 0, x > lo .and. x < hi)
                if (n == size(listed)) exit         ! That's all of them, so there's no room for another
            end do
            if (lo == hi) equal_hi = 0      ! They've been counted already
            counts = counts + [below, equal_lo, n, equal_hi, above]
            nlisted = n
        end subroutine

        real(real64) function ranked(k)
            !! The value that would be at position k if they were all sorted
            integer, intent(in) :: k
            if (k <= total) then
                ranked = lo
            else if (k <= total + counts(3)) then
                call select_kth(between, k - total)
                ranked = between(k - total)
            else
                ranked = hi
            end if
        end function

    end function

    subroutine as_reals(column, tmp, values)
        !! Point to the values of a number, logical or duration column as real64, using tmp if they
        !! need converting
        type(column_t), intent(in), target :: column
        real(real64), allocatable, target, intent(inout) :: tmp(:)
        real(real64), pointer, contiguous, intent(out) :: values(:)
        integer :: i, nt
        if (column%dtype == DT_REAL64) then
            values => column%r64
            return
        end if
        nt = threads_for(column%nrows)
        allocate(tmp(column%nrows))
        !$omp parallel do num_threads(nt)
        do i = 1, column%nrows
            if (allocated(column%i32)) then
                tmp(i) = real(column%i32(i), real64)
            else if (allocated(column%i64)) then
                tmp(i) = real(column%i64(i), real64)
            else if (allocated(column%r32)) then
                tmp(i) = real(column%r32(i), real64)
            else
                tmp(i) = merge(1.0_real64, 0.0_real64, column%bool(i))
            end if
        end do
        !$omp end parallel do
        values => tmp
    end subroutine

end module

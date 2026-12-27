module eval_mod
    !! Evaluate expressions against a set of columns.
    !!
    !! Integers are calculated as int64 and reals as real64. Nulls propagate through
    !! arithmetic and comparisons. `.and.` and `.or.` use three-valued logic, so
    !! `null .and. false` is false and `null .or. true` is true.
    !!
    !! Conditions are evaluated in blocks of rows, so that intermediate results stay in the
    !! CPU cache rather than each being an array as long as the dataframe.
    use, intrinsic :: iso_fortran_env, only: int8, int32, int64, real64
    use column_mod
    use datetime_mod
    use expr_mod
    use errors_mod, only: raise, clear_error
    use parallel_mod, only: threads_for
    implicit none
    private

    public :: eval_mask, eval_column, eval_rows, is_string_fill

    integer, parameter :: BLOCK = 4096      !! Rows to evaluate at a time

    ! Masks are 1-byte integers that are 1 for true and 0 for false. They take a quarter of
    ! the memory of default logicals, and gfortran is slow at using 1-byte logicals
    integer(int8), parameter :: YES = 1, NO = 0

    type :: slot_t
        !! An intermediate result, for one block of rows. dtype is one of DT_INT64,
        !! DT_REAL64, DT_LOGICAL, DT_STRING, DT_DATE, DT_DATETIME or DT_DURATION. The
        !! last three are held in the same way as integers. Columns and literals aren't copied until something needs them to be
        !! (see `load`), and strings never are
        integer :: dtype = DT_NONE
        integer(int64), allocatable :: i(:)
        real(real64), allocatable :: r(:)
        integer(int8), allocatable :: l(:)
        integer :: icol = 0             !! The column that has the values, or 0
        logical :: is_literal = .false. !! Is it one of these, for every row?
        integer(int64) :: literal_i = 0
        real(real64) :: literal_r = 0
        logical :: literal_l = .false.
        character(:), allocatable :: s
        integer(int8), allocatable :: valid(:)    !! Only allocated if there are nulls
    end type

  contains

    subroutine eval_mask(columns, nrows, e, mask, stat, errmsg)
        !! Evaluate a condition. The mask is 1 for the rows where it's true, and 0 where
        !! it's false or null
        type(column_t), intent(in) :: columns(:)
        integer, intent(in) :: nrows
        type(expr_t), intent(in) :: e
        integer(int8), allocatable, intent(out) :: mask(:)
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        character(:), allocatable :: err
        integer(int8), allocatable :: result(:)
        integer :: k

        call clear_error(stat)
        if (.not. allocated(e%tokens)) then
            call raise('the expression is empty', stat, errmsg)
            return
        end if
        err = ''
        allocate(result(nrows))
        ! Any mistake will show up in the first block, even if there are no rows, so there
        ! can't be errors in the parallel part
        call mask_block(columns, 1, e%tokens, result, err)
        if (len(err) > 0) then
            call raise(err, stat, errmsg)
            return
        end if
        !$omp parallel do schedule(static) num_threads(threads_for(nrows))
        do k = 2, (nrows + BLOCK - 1) / BLOCK
            call mask_block(columns, k, e%tokens, result)
        end do
        !$omp end parallel do
        call move_alloc(result, mask)
    end subroutine

    subroutine mask_block(columns, k, tokens, mask, errmsg)
        !! Evaluate a condition for block k of the rows
        type(column_t), intent(in) :: columns(:)
        integer, intent(in) :: k
        type(token_t), intent(in) :: tokens(:)
        integer(int8), intent(inout) :: mask(:)
        character(:), allocatable, intent(inout), optional :: errmsg
        type(slot_t) :: slot
        character(:), allocatable :: err
        integer :: skip, n

        skip = (k - 1) * BLOCK
        n = min(BLOCK, size(mask) - skip)
        err = ''
        call eval(columns, skip, n, tokens, slot, err)
        if (len(err) == 0 .and. slot%dtype /= DT_LOGICAL) then
            err = 'expected a condition, but the expression gives '//dtype_name(slot%dtype)
        end if
        if (present(errmsg)) errmsg = err
        if (len(err) > 0) return
        if (allocated(slot%valid)) then
            mask(skip+1:skip+n) = iand(slot%l, slot%valid)
        else
            mask(skip+1:skip+n) = slot%l
        end if
    end subroutine

    subroutine eval_column(columns, nrows, tokens, out, err)
        !! Evaluate an expression to a new column. err is empty if it worked
        type(column_t), intent(in) :: columns(:)
        integer, intent(in) :: nrows
        type(token_t), intent(in) :: tokens(:)
        type(column_t), intent(out) :: out
        character(:), allocatable, intent(inout) :: err
        type(slot_t) :: slot
        logical, allocatable :: valid(:)
        integer :: k

        if (is_string_fill(columns, tokens)) then
            call fill_strings(columns, tokens, out)
            return
        end if
        ! As above, the first block finds any mistakes. It also finds the type
        call eval(columns, 0, min(BLOCK, nrows), tokens, slot, err)
        if (len(err) > 0) return
        if (slot%dtype == DT_STRING) then
            if (slot%icol > 0) then
                out = columns(slot%icol)
            else
                err = 'cannot make a column from a string literal'
            end if
            return
        end if

        out%dtype = slot%dtype
        out%nrows = nrows
        out%name = ''
        select case (slot%dtype)
        case (DT_INT64, DT_DATETIME, DT_DURATION); allocate(out%i64(nrows))
        case (DT_DATE);    allocate(out%i32(nrows))
        case (DT_REAL64);  allocate(out%r64(nrows))
        case (DT_LOGICAL); allocate(out%bool(nrows))
        end select
        allocate(valid(nrows))
        !$omp parallel do schedule(static) num_threads(threads_for(nrows))
        do k = 1, (nrows + BLOCK - 1) / BLOCK
            call column_block(columns, k, tokens, out, valid)
        end do
        !$omp end parallel do
        call out%set_valid(valid)
    end subroutine

    subroutine eval_rows(columns, skip, nrows, tokens, dtype, ints, reals, valid, err)
        !! Evaluate an expression for the nrows rows that come after the first `skip`. The result
        !! is in ints or reals, depending on dtype. A string isn't in either. valid is only
        !! allocated if there are nulls, which have a value of zero
        type(column_t), intent(in) :: columns(:)
        integer, intent(in) :: skip, nrows
        type(token_t), intent(in) :: tokens(:)
        integer, intent(out) :: dtype
        integer(int64), allocatable, intent(out) :: ints(:)
        real(real64), allocatable, intent(out) :: reals(:)
        integer(int8), allocatable, intent(out) :: valid(:)
        character(:), allocatable, intent(inout) :: err
        type(slot_t) :: slot
        integer :: i

        call eval(columns, skip, nrows, tokens, slot, err)
        dtype = slot%dtype
        if (len(err) > 0) return
        if (allocated(slot%valid)) call move_alloc(slot%valid, valid)
        select case (dtype)
        case (DT_STRING)
            return
        case (DT_REAL64)
            call move_alloc(slot%r, reals)
            if (.not. allocated(valid)) return
            do i = 1, nrows
                if (valid(i) == NO) reals(i) = 0
            end do
        case default
            if (dtype == DT_LOGICAL) then
                ints = slot%l
            else
                call move_alloc(slot%i, ints)
            end if
            if (.not. allocated(valid)) return
            do i = 1, nrows
                if (valid(i) == NO) ints(i) = 0
            end do
        end select
    end subroutine

    subroutine column_block(columns, k, tokens, out, valid)
        !! Evaluate an expression for block k of the rows
        type(column_t), intent(in) :: columns(:)
        integer, intent(in) :: k
        type(token_t), intent(in) :: tokens(:)
        type(column_t), intent(inout) :: out
        logical, intent(inout) :: valid(:)
        type(slot_t) :: slot
        character(:), allocatable :: err
        integer :: first, last

        first = (k - 1) * BLOCK + 1
        last = min(k * BLOCK, size(valid))
        err = ''
        call eval(columns, first - 1, last - first + 1, tokens, slot, err)
        select case (slot%dtype)
        case (DT_INT64, DT_DATETIME, DT_DURATION); out%i64(first:last) = slot%i
        case (DT_DATE);    out%i32(first:last) = int(slot%i, int32)
        case (DT_REAL64);  out%r64(first:last) = slot%r
        case (DT_LOGICAL); out%bool(first:last) = slot%l == YES
        end select
        valid(first:last) = .true.
        if (allocated(slot%valid)) valid(first:last) = slot%valid == YES
    end subroutine

    subroutine eval(columns, skip, nrows, tokens, slot, err)
        !! Evaluate an expression for the nrows rows that come after the first `skip`
        type(column_t), intent(in) :: columns(:)
        integer, intent(in) :: skip, nrows
        type(token_t), intent(in) :: tokens(:)
        type(slot_t), intent(out) :: slot
        character(:), allocatable, intent(inout) :: err
        type(slot_t), allocatable :: stack(:)
        integer :: k, top

        allocate(stack(size(tokens)))
        top = 0
        do k = 1, size(tokens)
            select case (tokens(k)%op)
            case (OP_COL, OP_LIT_INT, OP_LIT_REAL, OP_LIT_LOGICAL, OP_LIT_STRING, OP_LIT_DATETIME, &
                  OP_LIT_DURATION)
                top = top + 1
                call push(columns, skip, nrows, tokens(k), stack(top), err)
            case (OP_NOT, OP_NEG, OP_IS_NULL, OP_SQRT, OP_EXP, OP_LOG, OP_LOG10, OP_ABS, &
                  OP_YEAR:OP_DATE, OP_TOTAL_DAYS:OP_TOTAL_MICROSECONDS)
                call apply_unary(columns, skip, nrows, tokens(k)%op, stack(top), err)
            case (OP_SUM:)
                err = op_name(tokens(k)%op)//' can only be used in group_by or aggregate, on the outside of an expression'
            case default
                top = top - 1
                call apply_binary(columns, skip, nrows, tokens(k)%op, stack(top), stack(top+1), err)
            end select
            if (len(err) > 0) return
        end do
        call load(columns, skip, nrows, stack(1))
        slot%dtype = stack(1)%dtype
        slot%icol = stack(1)%icol
        call move_alloc(stack(1)%i, slot%i)
        call move_alloc(stack(1)%r, slot%r)
        call move_alloc(stack(1)%l, slot%l)
        call move_alloc(stack(1)%valid, slot%valid)
    end subroutine

    subroutine push(columns, skip, nrows, token, slot, err)
        !! Refer to a column or literal
        type(column_t), intent(in) :: columns(:)
        integer, intent(in) :: skip, nrows
        type(token_t), intent(in) :: token
        type(slot_t), intent(out) :: slot
        character(:), allocatable, intent(inout) :: err
        integer :: j

        slot%is_literal = token%op /= OP_COL
        select case (token%op)
        case (OP_LIT_INT)
            slot%dtype = DT_INT64
            slot%literal_i = token%i
        case (OP_LIT_REAL)
            slot%dtype = DT_REAL64
            slot%literal_r = token%r
        case (OP_LIT_LOGICAL)
            slot%dtype = DT_LOGICAL
            slot%literal_l = token%l
        case (OP_LIT_STRING)
            slot%dtype = DT_STRING
            slot%s = token%s
        case (OP_LIT_DATETIME)
            slot%dtype = DT_DATETIME
            slot%literal_i = token%i
            if (.not. token%l) err = 'the expression has a datetime_t with a date or time that does not exist'
        case (OP_LIT_DURATION)
            slot%dtype = DT_DURATION
            slot%literal_i = token%i
            if (.not. token%l) err = 'the expression has a duration_t that is too long'
        case (OP_COL)
            j = position(columns, token%s)
            if (j == 0) then
                err = 'no column called "'//token%s//'"'
                return
            end if
            slot%icol = j
            slot%dtype = columns(j)%dtype
            if (slot%dtype == DT_INT32) slot%dtype = DT_INT64
            if (slot%dtype == DT_REAL32) slot%dtype = DT_REAL64
            if (columns(j)%null_count > 0) call unpack_valid(columns(j), skip, nrows, slot%valid)
        end select
    end subroutine

    subroutine load(columns, skip, nrows, a)
        !! Copy a column or literal to an array of the slot's own, so that it can be changed
        type(column_t), intent(in) :: columns(:)
        integer, intent(in) :: skip, nrows
        type(slot_t), intent(inout) :: a
        integer :: last

        if (a%dtype == DT_STRING) return
        last = skip + nrows
        if (a%icol > 0) then
            call load_column(columns(a%icol))
        else if (a%is_literal) then
            select case (a%dtype)
            case (DT_INT64, DT_DATE, DT_DATETIME, DT_DURATION); allocate(a%i(nrows), source=a%literal_i)
            case (DT_REAL64);  allocate(a%r(nrows), source=a%literal_r)
            case (DT_LOGICAL); allocate(a%l(nrows), source=to_mask(a%literal_l))
            end select
        end if
        a%icol = 0
        a%is_literal = .false.

      contains

        subroutine load_column(column)
            type(column_t), intent(in) :: column        ! An argument for the reason given in parallel_mod
            select case (column%dtype)
            case (DT_INT32, DT_DATE);   a%i = int(column%i32(skip+1:last), int64)
            case (DT_INT64, DT_DATETIME, DT_DURATION); a%i = column%i64(skip+1:last)
            case (DT_REAL32);  a%r = real(column%r32(skip+1:last), real64)
            case (DT_REAL64);  a%r = column%r64(skip+1:last)
            case (DT_LOGICAL); a%l = to_mask(column%bool(skip+1:last))
            end select
        end subroutine

    end subroutine

    subroutine apply_unary(columns, skip, nrows, op, a, err)
        !! Replace a with the result
        type(column_t), intent(in) :: columns(:)
        integer, intent(in) :: skip, nrows, op
        type(slot_t), intent(inout) :: a
        character(:), allocatable, intent(inout) :: err

        if (op /= OP_IS_NULL) call load(columns, skip, nrows, a)
        select case (op)
        case (OP_NOT)
            if (a%dtype /= DT_LOGICAL) then
                err = 'cannot use .not. on '//dtype_name(a%dtype)
                return
            end if
            a%l = YES - a%l
        case (OP_NEG)
            select case (a%dtype)
            case (DT_INT64, DT_DURATION); a%i = -a%i
            case (DT_REAL64); a%r = -a%r
            case default;     err = 'cannot negate '//dtype_name(a%dtype)
            end select
        case (OP_ABS)
            select case (a%dtype)
            case (DT_INT64, DT_DURATION); a%i = abs(a%i)
            case (DT_REAL64); a%r = abs(a%r)
            case default;     err = 'cannot use abs on '//dtype_name(a%dtype)
            end select
        case (OP_SQRT, OP_EXP, OP_LOG, OP_LOG10)
            if (.not. is_numeric(a%dtype)) then
                select case (op)
                case (OP_SQRT);  err = 'sqrt'
                case (OP_EXP);   err = 'exp'
                case (OP_LOG);   err = 'log'
                case (OP_LOG10); err = 'log10'
                end select
                err = 'cannot use '//err//' on '//dtype_name(a%dtype)
                return
            end if
            call to_real(a)
            select case (op)
            case (OP_SQRT);  a%r = sqrt(a%r)
            case (OP_EXP);   a%r = exp(a%r)
            case (OP_LOG);   a%r = log(a%r)
            case (OP_LOG10); a%r = log10(a%r)
            end select
        case (OP_YEAR:OP_DATE)
            call apply_part(op, a, err)
        case (OP_TOTAL_DAYS:OP_TOTAL_MICROSECONDS)
            call apply_total(op, a, err)
        case (OP_IS_NULL)
            if (allocated(a%valid)) then
                a%l = YES - a%valid
                deallocate(a%valid)
            else
                if (allocated(a%l)) deallocate(a%l)
                allocate(a%l(nrows), source=NO)
            end if
            a%dtype = DT_LOGICAL
            a%icol = 0
            a%is_literal = .false.
        end select
    end subroutine

    subroutine apply_binary(columns, skip, nrows, op, a, b, err)
        !! Replace a with the result of `a op b`
        type(column_t), intent(in) :: columns(:)
        integer, intent(in) :: skip, nrows, op
        type(slot_t), intent(inout) :: a, b
        character(:), allocatable, intent(inout) :: err
        logical :: numeric, times
        integer(int8), allocatable :: mask(:)

        numeric = is_numeric(a%dtype) .and. is_numeric(b%dtype)
        times = .false.
        if ((op >= OP_EQ .and. op <= OP_GE) .or. op == OP_FILL_NULL) then
            if (is_time(a%dtype) .or. is_time(b%dtype)) then
                call match_times(columns, skip, nrows, op, a, b, err)
                if (len(err) > 0) return
                times = .true.
            end if
            if (a%dtype == DT_DURATION .and. b%dtype == DT_DURATION) times = .true.
        end if
        select case (op)
        case (OP_AND, OP_OR)
            if (a%dtype /= DT_LOGICAL .or. b%dtype /= DT_LOGICAL) then
                call mismatch(merge('.and.', '.or. ', op == OP_AND), a, b, err)
                return
            end if
            call load(columns, skip, nrows, a)
            call load(columns, skip, nrows, b)
            call apply_logic(op, a, b)
            return
        case (OP_ADD, OP_SUB, OP_MUL, OP_DIV)
            if (.not. numeric) then
                call time_arithmetic(columns, skip, nrows, op, a, b, err)
                if (len(err) == 0) call merge_valid(a, b)
                return
            end if
            call load(columns, skip, nrows, a)
            call load(columns, skip, nrows, b)
            ! Division always gives a real, so 1/2 is 0.5
            if (a%dtype == DT_INT64 .and. b%dtype == DT_INT64 .and. op /= OP_DIV) then
                select case (op)
                case (OP_ADD); a%i = a%i + b%i
                case (OP_SUB); a%i = a%i - b%i
                case (OP_MUL); a%i = a%i * b%i
                end select
            else
                call to_real(a)
                call to_real(b)
                select case (op)
                case (OP_ADD); a%r = a%r + b%r
                case (OP_SUB); a%r = a%r - b%r
                case (OP_MUL); a%r = a%r * b%r
                case (OP_DIV); a%r = a%r / b%r
                end select
            end if
        case (OP_POW)
            if (.not. numeric) then
                call mismatch('arithmetic', a, b, err)
                return
            end if
            call apply_power(columns, skip, nrows, a, b)
        case (OP_FILL_NULL)
            if (a%dtype == DT_STRING .and. b%dtype == DT_STRING) then
                err = 'fill_null on strings only works by itself: use with_columns to make a new column first'
            else if (.not. numeric .and. a%dtype /= b%dtype) then
                call mismatch('fill_null', a, b, err)
            else
                call load(columns, skip, nrows, a)
                call load(columns, skip, nrows, b)
                call fill_nulls(a, b)
            end if
            return
        case default
            allocate(mask(nrows))
            if (numeric .or. times) then
                call compare_numbers(columns, skip, nrows, op, a, b, mask)
            else if (a%dtype == DT_STRING .and. b%dtype == DT_STRING) then
                call compare_slots(columns, skip, op, a, b, mask)
            else if (a%dtype == DT_LOGICAL .and. b%dtype == DT_LOGICAL .and. op == OP_EQ) then
                call load(columns, skip, nrows, a)
                call load(columns, skip, nrows, b)
                mask = to_mask(a%l == b%l)
            else if (a%dtype == DT_LOGICAL .and. b%dtype == DT_LOGICAL .and. op == OP_NE) then
                call load(columns, skip, nrows, a)
                call load(columns, skip, nrows, b)
                mask = to_mask(a%l /= b%l)
            else
                call mismatch('a comparison', a, b, err)
                return
            end if
            call move_alloc(mask, a%l)
            a%dtype = DT_LOGICAL
            a%icol = 0
            a%is_literal = .false.
        end select
        call merge_valid(a, b)
    end subroutine

    subroutine match_times(columns, skip, nrows, op, a, b, err)
        !! Get a and b ready to be compared, when at least one of them is a date or datetime.
        !! A string constant is read as whichever it looks like. If there's one of each, the
        !! date becomes a datetime, at midnight
        type(column_t), intent(in) :: columns(:)
        integer, intent(in) :: skip, nrows, op
        type(slot_t), intent(inout) :: a, b
        character(:), allocatable, intent(inout) :: err

        call read_time(a, err)
        call read_time(b, err)
        if (len(err) > 0) return
        if (.not. (is_time(a%dtype) .and. is_time(b%dtype))) then
            if (op == OP_FILL_NULL) then
                call mismatch('fill_null', a, b, err)
            else
                call mismatch('a comparison', a, b, err)
            end if
        else if (a%dtype /= b%dtype) then
            call to_datetime(columns, skip, nrows, a)
            call to_datetime(columns, skip, nrows, b)
        end if
    end subroutine

    subroutine read_time(s, err)
        !! If it's a string constant, make it a date or datetime constant
        type(slot_t), intent(inout) :: s
        character(:), allocatable, intent(inout) :: err
        logical :: has_time, ok
        if (.not. s%is_literal .or. s%dtype /= DT_STRING) return
        call parse_datetime(trim(s%s), s%literal_i, has_time, ok)
        if (.not. ok) then
            err = '"'//trim(s%s)//'" is not a date such as 2024-01-31, or a time such as 2024-01-31 09:30'
            return
        end if
        s%dtype = DT_DATETIME
        if (has_time) return
        s%dtype = DT_DATE
        s%literal_i = s%literal_i / ONE_DAY
    end subroutine

    subroutine to_datetime(columns, skip, nrows, s)
        !! Dates become midnight
        type(column_t), intent(in) :: columns(:)
        integer, intent(in) :: skip, nrows
        type(slot_t), intent(inout) :: s
        if (s%dtype /= DT_DATE) return
        if (s%is_literal) then
            s%literal_i = s%literal_i * ONE_DAY
        else
            call load(columns, skip, nrows, s)
            s%i = s%i * ONE_DAY
        end if
        s%dtype = DT_DATETIME
    end subroutine

    subroutine time_arithmetic(columns, skip, nrows, op, a, b, err)
        !! Replace a with `a op b`, where at least one isn't a number. Results that can't be
        !! stored are null, such as a date after the year 9999 or a duration divided by zero
        type(column_t), intent(in) :: columns(:)
        integer, intent(in) :: skip, nrows, op
        type(slot_t), intent(inout) :: a, b
        character(:), allocatable, intent(inout) :: err
        logical :: durations(2), times(2), sums
        integer(int64) :: first, last
        integer :: dtype

        sums = op == OP_ADD .or. op == OP_SUB
        if (op == OP_SUB .and. (is_time(a%dtype) .or. is_time(b%dtype))) then
            call read_time(a, err)
            call read_time(b, err)
            if (len(err) > 0) return
        end if
        durations = [a%dtype, b%dtype] == DT_DURATION
        times = [is_time(a%dtype), is_time(b%dtype)]

        dtype = DT_NONE
        first = -huge(first)
        last = huge(last)
        if (sums .and. all(durations)) then
            dtype = DT_DURATION
        else if (op == OP_SUB .and. all(times)) then
            dtype = DT_DURATION
            call to_datetime(columns, skip, nrows, a)
            call to_datetime(columns, skip, nrows, b)
        else if ((sums .and. times(1) .and. durations(2)) .or. (op == OP_ADD .and. durations(1) .and. times(2))) then
            ! A date stays a date if this adds a constant number of whole days. That can't
            ! depend on the values in a column, as each block has to give the same type
            call shift_date(a, b)
            call shift_date(b, a)
            dtype = DT_DATETIME
            if (a%dtype == DT_DATE .or. b%dtype == DT_DATE) dtype = DT_DATE
            first = FIRST_DAY
            last = LAST_DAY
            if (dtype == DT_DATETIME) then
                first = FIRST_DAY * ONE_DAY
                last = (LAST_DAY + 1) * ONE_DAY - 1
            end if
        end if

        if (dtype /= DT_NONE) then
            call load(columns, skip, nrows, a)
            call load(columns, skip, nrows, b)
            call add_integers(merge(-1, 1, op == OP_SUB), first, last, a, b)
            a%dtype = dtype
        else if (op == OP_DIV .and. all(durations)) then
            call load(columns, skip, nrows, a)
            call load(columns, skip, nrows, b)
            a%r = real(a%i, real64) / real(b%i, real64)
            a%dtype = DT_REAL64
        else if ((op == OP_MUL .and. ((durations(1) .and. is_numeric(b%dtype)) .or. &
                                      (is_numeric(a%dtype) .and. durations(2)))) .or. &
                 (op == OP_DIV .and. durations(1) .and. is_numeric(b%dtype))) then
            call load(columns, skip, nrows, a)
            call load(columns, skip, nrows, b)
            call scale_duration(op, a, b)
        else
            call mismatch('arithmetic', a, b, err)
            if (sums .and. (any(times) .or. any(durations)) .and. (is_numeric(a%dtype) .or. is_numeric(b%dtype))) then
                err = err//': use a duration instead of a number, such as duration_t(days=1)'
            end if
        end if

      contains

        subroutine shift_date(date, by)
            !! Get ready to add a duration to a date
            type(slot_t), intent(inout) :: date, by
            if (date%dtype /= DT_DATE) return
            if (by%is_literal .and. mod(by%literal_i, ONE_DAY) == 0) then
                by%literal_i = by%literal_i / ONE_DAY
            else
                call to_datetime(columns, skip, nrows, date)
            end if
        end subroutine

    end subroutine

    subroutine add_integers(sign, first, last, a, b)
        !! a + sign * b, or null if it isn't between first and last
        integer, intent(in) :: sign
        integer(int64), intent(in) :: first, last
        type(slot_t), intent(inout) :: a, b
        integer :: i
        do i = 1, size(a%i)
            ! The integers could overflow, so estimate it first
            if (abs(real(a%i(i), real64) + sign * real(b%i(i), real64)) < LONGEST) then
                a%i(i) = a%i(i) + sign * b%i(i)
                if (a%i(i) < first .or. a%i(i) > last) call make_null(a, i)
            else
                call make_null(a, i)
            end if
        end do
    end subroutine

    subroutine scale_duration(op, a, b)
        !! Multiply a duration and a number, or divide a duration by a number, rounding to the
        !! nearest microsecond
        integer, intent(in) :: op
        type(slot_t), intent(inout) :: a, b
        real(real64), allocatable :: x(:)
        integer(int64), allocatable :: exact(:)
        logical :: is_exact
        integer :: i

        ! Reals can't hold every integer, so don't use them to multiply two integers
        is_exact = op == OP_MUL .and. a%dtype /= DT_REAL64 .and. b%dtype /= DT_REAL64
        if (is_exact) exact = a%i
        if (a%dtype /= DT_REAL64) a%r = real(a%i, real64)
        if (b%dtype /= DT_REAL64) b%r = real(b%i, real64)
        if (op == OP_MUL) then
            x = a%r * b%r
        else
            x = a%r / b%r
        end if
        if (.not. allocated(a%i)) allocate(a%i(size(x)))
        do i = 1, size(x)
            if (.not. abs(x(i)) < LONGEST) then         ! It might be NaN
                call make_null(a, i)
            else if (is_exact) then
                a%i(i) = exact(i) * b%i(i)
            else
                a%i(i) = nint(x(i), int64)
            end if
        end do
        a%dtype = DT_DURATION
    end subroutine

    subroutine make_null(a, i)
        type(slot_t), intent(inout) :: a
        integer, intent(in) :: i
        a%i(i) = 0
        if (.not. allocated(a%valid)) allocate(a%valid(size(a%i)), source=YES)
        a%valid(i) = NO
    end subroutine

    subroutine apply_total(op, a, err)
        !! Replace durations with a real number of days, hours and so on
        integer, intent(in) :: op
        type(slot_t), intent(inout) :: a
        character(:), allocatable, intent(inout) :: err
        real(real64) :: unit

        if (a%dtype /= DT_DURATION) then
            err = 'cannot get the total time from '//dtype_name(a%dtype)//', as it is not a duration'
            return
        end if
        select case (op)
        case (OP_TOTAL_DAYS);    unit = 86400e6_real64
        case (OP_TOTAL_HOURS);   unit = 3600e6_real64
        case (OP_TOTAL_MINUTES); unit = 60e6_real64
        case (OP_TOTAL_SECONDS); unit = 1e6_real64
        case default;            unit = 1
        end select
        a%r = real(a%i, real64) / unit
        a%dtype = DT_REAL64
    end subroutine

    subroutine apply_part(op, a, err)
        !! Replace dates or datetimes with part of them, such as the year
        integer, intent(in) :: op
        type(slot_t), intent(inout) :: a
        character(:), allocatable, intent(inout) :: err
        integer(int64) :: days, rest
        integer :: i, year, month, day_of_month
        logical :: is_date

        is_date = a%dtype == DT_DATE
        if (.not. is_time(a%dtype)) then
            err = 'cannot get part of a date from '//dtype_name(a%dtype)
            return
        end if
        do i = 1, size(a%i)
            days = a%i(i)
            rest = 0
            if (.not. is_date) then
                days = days_in(a%i(i))
                rest = (a%i(i) - days * ONE_DAY) / 1000000      ! Seconds
            end if
            select case (op)
            case (OP_DATE);    a%i(i) = days
            case (OP_WEEKDAY); a%i(i) = modulo(days + 3, 7_int64) + 1     ! 1970-01-01 was a Thursday
            case (OP_HOUR);    a%i(i) = rest / 3600
            case (OP_MINUTE);  a%i(i) = mod(rest / 60, 60_int64)
            case (OP_SECOND);  a%i(i) = mod(rest, 60_int64)
            case default
                call date_from_days(days, year, month, day_of_month)
                select case (op)
                case (OP_YEAR);  a%i(i) = year
                case (OP_MONTH); a%i(i) = month
                case (OP_DAY);   a%i(i) = day_of_month
                case (OP_DAY_OF_YEAR); a%i(i) = days - days_from_date(year, 1, 1) + 1
                end select
            end select
        end do
        a%dtype = merge(DT_DATE, DT_INT64, op == OP_DATE)
    end subroutine

    subroutine apply_power(columns, skip, nrows, a, b)
        !! Replace a with a ** b. An integer to a constant power stays an integer, unless the
        !! power is negative. Anything else is real, so 2 ** (-1) is 0.5. The type can't depend
        !! on the values in a column, as each block has to give the same type
        type(column_t), intent(in) :: columns(:)
        integer, intent(in) :: skip, nrows
        type(slot_t), intent(inout) :: a, b
        integer(int64) :: power
        logical :: is_constant

        power = b%literal_i
        is_constant = b%is_literal .and. b%dtype == DT_INT64
        if (is_constant) is_constant = abs(power) <= huge(1)
        call load(columns, skip, nrows, a)
        if (is_constant .and. a%dtype == DT_INT64 .and. power >= 0) then
            a%i = a%i ** int(power)
        else if (is_constant) then
            call to_real(a)
            a%r = a%r ** int(power)
        else
            call load(columns, skip, nrows, b)
            call to_real(a)
            call to_real(b)
            a%r = a%r ** b%r
        end if
    end subroutine

    subroutine fill_nulls(a, b)
        !! Replace the nulls in a with the values in b, which may also be null
        type(slot_t), intent(inout) :: a, b
        integer :: i

        ! Even if there are no nulls in this block, the type has to match the other blocks
        if (a%dtype /= b%dtype) then
            call to_real(a)
            call to_real(b)
        end if
        if (.not. allocated(a%valid)) return
        do i = 1, size(a%valid)
            if (a%valid(i) == YES) cycle
            select case (a%dtype)
            case (DT_INT64, DT_DATE, DT_DATETIME, DT_DURATION); a%i(i) = b%i(i)
            case (DT_REAL64);  a%r(i) = b%r(i)
            case (DT_LOGICAL); a%l(i) = b%l(i)
            end select
        end do
        if (allocated(b%valid)) then
            a%valid = ior(a%valid, b%valid)
        else
            deallocate(a%valid)
        end if
    end subroutine

    logical function is_string_fill(columns, tokens)
        !! Is this fill_null for a string column, with another column or a constant?
        type(column_t), intent(in) :: columns(:)
        type(token_t), intent(in) :: tokens(:)
        integer :: k
        is_string_fill = .false.
        if (size(tokens) /= 3) return
        if (tokens(3)%op /= OP_FILL_NULL) return
        do k = 1, 2
            if (k == 2 .and. tokens(k)%op == OP_LIT_STRING) cycle
            if (tokens(k)%op /= OP_COL) return
            if (position(columns, tokens(k)%s) == 0) return
            if (columns(position(columns, tokens(k)%s))%dtype /= DT_STRING) return
        end do
        is_string_fill = .true.
    end function

    subroutine fill_strings(columns, tokens, out)
        !! fill_null for strings. They vary in length, so this can't be done in blocks
        type(column_t), intent(in), target :: columns(:)
        type(token_t), intent(in) :: tokens(:)
        type(column_t), intent(inout) :: out
        type(column_t), pointer :: a, b
        integer(int64), allocatable :: offsets(:)
        character(:), allocatable :: chars, constant
        logical, allocatable :: valid(:)
        integer(int64) :: n
        integer :: i

        a => columns(position(columns, tokens(1)%s))
        nullify(b)
        if (tokens(2)%op == OP_COL) then
            b => columns(position(columns, tokens(2)%s))
        else
            constant = trim(tokens(2)%s)
        end if
        if (a%null_count == 0) then
            out = a
            out%name = ''
            return
        end if

        valid = a%valid_mask()
        allocate(offsets(a%nrows + 1))
        offsets(1) = 0
        do i = 1, a%nrows
            if (valid(i)) then
                n = a%offsets(i+1) - a%offsets(i)
            else if (associated(b)) then
                n = b%offsets(i+1) - b%offsets(i)
            else
                n = len(constant)
            end if
            offsets(i+1) = offsets(i) + n
        end do
        allocate(character(len=offsets(a%nrows + 1)) :: chars)
        do i = 1, a%nrows
            if (valid(i)) then
                chars(offsets(i)+1:offsets(i+1)) = a%chars(a%offsets(i)+1:a%offsets(i+1))
            else if (associated(b)) then
                chars(offsets(i)+1:offsets(i+1)) = b%chars(b%offsets(i)+1:b%offsets(i+1))
                valid(i) = b%is_valid(i)
            else
                chars(offsets(i)+1:offsets(i+1)) = constant
                valid(i) = .true.
            end if
        end do
        out = string_column(offsets, chars, '', valid)
    end subroutine

    pure integer function position(columns, name)
        !! Which column has this name? 0 if none do
        type(column_t), intent(in) :: columns(:)
        character(*), intent(in) :: name
        integer :: j
        position = 0
        do j = 1, size(columns)
            if (columns(j)%name == name) position = j
        end do
    end function

    subroutine compare_numbers(columns, skip, nrows, op, a, b, mask)
        !! Compare numbers or times, without copying columns or literals if possible
        type(column_t), intent(in), target :: columns(:)
        integer, intent(in) :: skip, nrows, op
        type(slot_t), intent(inout), target :: a, b
        integer(int8), contiguous, intent(inout) :: mask(:)
        integer(int64), pointer, contiguous :: ia(:), ib(:)
        real(real64), pointer, contiguous :: ra(:), rb(:)

        if (a%is_literal .and. b%is_literal) call load(columns, skip, nrows, a)
        if (a%dtype /= DT_REAL64 .and. b%dtype /= DT_REAL64) then
            if (.not. a%is_literal) call point_to_integers(a, ia)
            if (.not. b%is_literal) call point_to_integers(b, ib)
            if (b%is_literal) then
                call compare_integers_to(op, ia, b%literal_i, mask)
            else if (a%is_literal) then
                call compare_integers_to(swapped(op), ib, a%literal_i, mask)
            else
                call compare_integers(op, ia, ib, mask)
            end if
        else
            if (.not. a%is_literal) call point_to_reals(a, ra)
            if (.not. b%is_literal) call point_to_reals(b, rb)
            if (b%is_literal) then
                call compare_reals_to(op, ra, literal(b), mask)
            else if (a%is_literal) then
                call compare_reals_to(swapped(op), rb, literal(a), mask)
            else
                call compare_reals(op, ra, rb, mask)
            end if
        end if

      contains

        subroutine point_to_integers(s, p)
            type(slot_t), intent(inout), target :: s
            integer(int64), pointer, contiguous, intent(out) :: p(:)
            if (s%icol > 0) then
                if (allocated(columns(s%icol)%i64)) then
                    p => columns(s%icol)%i64(skip+1:skip+nrows)
                    return
                end if
            end if
            call load(columns, skip, nrows, s)
            p => s%i
        end subroutine

        subroutine point_to_reals(s, p)
            type(slot_t), intent(inout), target :: s
            real(real64), pointer, contiguous, intent(out) :: p(:)
            if (s%icol > 0) then
                if (columns(s%icol)%dtype == DT_REAL64) then
                    p => columns(s%icol)%r64(skip+1:skip+nrows)
                    return
                end if
            end if
            call load(columns, skip, nrows, s)
            call to_real(s)
            p => s%r
        end subroutine

        pure real(real64) function literal(s)
            type(slot_t), intent(in) :: s
            literal = s%literal_r
            if (s%dtype == DT_INT64) literal = real(s%literal_i, real64)
        end function

        pure integer function swapped(op)
            !! The operator that gives the same result with the operands the other way round
            integer, intent(in) :: op
            select case (op)
            case (OP_LT);  swapped = OP_GT
            case (OP_LE);  swapped = OP_GE
            case (OP_GT);  swapped = OP_LT
            case (OP_GE);  swapped = OP_LE
            case default;  swapped = op
            end select
        end function

    end subroutine

    subroutine compare_integers(op, x, y, mask)
        integer, intent(in) :: op
        integer(int64), contiguous, intent(in) :: x(:)
        integer(int64), contiguous, intent(in) :: y(:)
        integer(int8), contiguous, intent(inout) :: mask(:)
        select case (op)
        case (OP_EQ); mask = to_mask(x == y)
        case (OP_NE); mask = to_mask(x /= y)
        case (OP_LT); mask = to_mask(x < y)
        case (OP_LE); mask = to_mask(x <= y)
        case (OP_GT); mask = to_mask(x > y)
        case (OP_GE); mask = to_mask(x >= y)
        end select
    end subroutine

    subroutine compare_integers_to(op, x, y, mask)
        integer, intent(in) :: op
        integer(int64), contiguous, intent(in) :: x(:)
        integer(int64), intent(in) :: y
        integer(int8), contiguous, intent(inout) :: mask(:)
        select case (op)
        case (OP_EQ); mask = to_mask(x == y)
        case (OP_NE); mask = to_mask(x /= y)
        case (OP_LT); mask = to_mask(x < y)
        case (OP_LE); mask = to_mask(x <= y)
        case (OP_GT); mask = to_mask(x > y)
        case (OP_GE); mask = to_mask(x >= y)
        end select
    end subroutine

    subroutine compare_reals(op, x, y, mask)
        integer, intent(in) :: op
        real(real64), contiguous, intent(in) :: x(:)
        real(real64), contiguous, intent(in) :: y(:)
        integer(int8), contiguous, intent(inout) :: mask(:)
        select case (op)
        case (OP_EQ); mask = to_mask(x == y)
        case (OP_NE); mask = to_mask(x /= y)
        case (OP_LT); mask = to_mask(x < y)
        case (OP_LE); mask = to_mask(x <= y)
        case (OP_GT); mask = to_mask(x > y)
        case (OP_GE); mask = to_mask(x >= y)
        end select
    end subroutine

    subroutine compare_reals_to(op, x, y, mask)
        integer, intent(in) :: op
        real(real64), contiguous, intent(in) :: x(:)
        real(real64), intent(in) :: y
        integer(int8), contiguous, intent(inout) :: mask(:)
        select case (op)
        case (OP_EQ); mask = to_mask(x == y)
        case (OP_NE); mask = to_mask(x /= y)
        case (OP_LT); mask = to_mask(x < y)
        case (OP_LE); mask = to_mask(x <= y)
        case (OP_GT); mask = to_mask(x > y)
        case (OP_GE); mask = to_mask(x >= y)
        end select
    end subroutine

    subroutine apply_logic(op, a, b)
        !! Three-valued .and. and .or.
        integer, intent(in) :: op
        type(slot_t), intent(inout) :: a, b
        integer(int8) :: neutral
        logical :: nulls

        ! One operand can decide the result by itself: false for .and., true for .or. Nulls
        ! become the other value, so that they don't affect a result that's been decided
        neutral = merge(YES, NO, op == OP_AND)
        nulls = allocated(a%valid) .or. allocated(b%valid)
        if (allocated(a%valid)) call fill(a%l, a%valid)
        if (allocated(b%valid)) call fill(b%l, b%valid)
        if (op == OP_AND) then
            a%l = iand(a%l, b%l)
        else
            a%l = ior(a%l, b%l)
        end if
        if (.not. nulls) return
        ! The result is known if it was decided, or if both operands are known
        call merge_valid(a, b)
        a%valid = ior(a%valid, ieor(a%l, neutral))

      contains

        subroutine fill(l, valid)
            integer(int8), contiguous, intent(inout) :: l(:)
            integer(int8), contiguous, intent(in) :: valid(:)
            if (op == OP_AND) then
                l = ior(l, YES - valid)
            else
                l = iand(l, valid)
            end if
        end subroutine

    end subroutine

    subroutine compare_slots(columns, skip, op, a, b, mask)
        !! Compare strings where each side is a column or a literal
        type(column_t), intent(in) :: columns(:)
        integer, intent(in) :: skip, op
        type(slot_t), intent(in) :: a, b
        integer(int8), intent(inout) :: mask(:)

        if (a%icol > 0 .and. b%icol > 0) then
            call compare_strings(op, columns(a%icol)%chars, columns(a%icol)%offsets(skip+1:), 1, &
                                 columns(b%icol)%chars, columns(b%icol)%offsets(skip+1:), 1, mask)
        else if (a%icol > 0) then
            call compare_strings(op, columns(a%icol)%chars, columns(a%icol)%offsets(skip+1:), 1, &
                                 b%s, [0_int64, len(b%s, int64)], 0, mask)
        else if (b%icol > 0) then
            call compare_strings(op, a%s, [0_int64, len(a%s, int64)], 0, &
                                 columns(b%icol)%chars, columns(b%icol)%offsets(skip+1:), 1, mask)
        else
            call compare_strings(op, a%s, [0_int64, len(a%s, int64)], 0, &
                                 b%s, [0_int64, len(b%s, int64)], 0, mask)
        end if
    end subroutine

    subroutine compare_strings(op, a, a_offsets, a_step, b, b_offsets, b_step, mask)
        !! A step of 0 repeats the first string. As usual in Fortran, trailing blanks are
        !! ignored, so fixed-length character variables compare as expected
        integer, intent(in) :: op, a_step, b_step
        character(*), intent(in) :: a, b
        integer(int64), intent(in) :: a_offsets(:), b_offsets(:)
        integer(int8), intent(inout) :: mask(:)
        integer(int64) :: a1, a2, b1, b2
        integer :: i

        do i = 1, size(mask)
            ! Associating names with the strings would be neater, but crashes Intel's compiler
            a1 = a_offsets((i-1)*a_step + 1) + 1
            a2 = a_offsets((i-1)*a_step + 2)
            b1 = b_offsets((i-1)*b_step + 1) + 1
            b2 = b_offsets((i-1)*b_step + 2)
            select case (op)
            case (OP_EQ); mask(i) = to_mask(a(a1:a2) == b(b1:b2))
            case (OP_NE); mask(i) = to_mask(a(a1:a2) /= b(b1:b2))
            case (OP_LT); mask(i) = to_mask(a(a1:a2) < b(b1:b2))
            case (OP_LE); mask(i) = to_mask(a(a1:a2) <= b(b1:b2))
            case (OP_GT); mask(i) = to_mask(a(a1:a2) > b(b1:b2))
            case (OP_GE); mask(i) = to_mask(a(a1:a2) >= b(b1:b2))
            end select
        end do
    end subroutine

    elemental integer(int8) function to_mask(l)
        logical, intent(in) :: l
        to_mask = merge(YES, NO, l)
    end function

    pure logical function is_numeric(dtype)
        integer, intent(in) :: dtype
        is_numeric = dtype == DT_INT64 .or. dtype == DT_REAL64
    end function

    subroutine to_real(a)
        type(slot_t), intent(inout) :: a
        if (a%dtype == DT_REAL64) return
        a%r = real(a%i, real64)
        a%dtype = DT_REAL64
    end subroutine

    subroutine merge_valid(a, b)
        !! The result is null if either operand is
        type(slot_t), intent(inout) :: a, b
        if (.not. allocated(b%valid)) return
        if (allocated(a%valid)) then
            a%valid = iand(a%valid, b%valid)
        else
            call move_alloc(b%valid, a%valid)
        end if
    end subroutine

    subroutine mismatch(what, a, b, err)
        character(*), intent(in) :: what
        type(slot_t), intent(in) :: a, b
        character(:), allocatable, intent(inout) :: err
        err = 'cannot use '//trim(what)//' between '//dtype_name(a%dtype)//' and '//dtype_name(b%dtype)
    end subroutine

end module

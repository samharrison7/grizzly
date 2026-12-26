module eval_mod
    !! Evaluate expressions against a set of columns.
    !!
    !! Integers are calculated as int64 and reals as real64. Nulls propagate through
    !! arithmetic and comparisons. `.and.` and `.or.` use three-valued logic, so
    !! `null .and. false` is false and `null .or. true` is true.
    !!
    !! Conditions are evaluated in blocks of rows, so that intermediate results stay in the
    !! CPU cache rather than each being an array as long as the dataframe.
    use, intrinsic :: iso_fortran_env, only: int8, int64, real64
    use column_mod
    use expr_mod
    use errors_mod, only: raise, clear_error
    use parallel_mod, only: threads_for
    implicit none
    private

    public :: eval_mask, eval_column

    integer, parameter :: BLOCK = 4096      !! Rows to evaluate at a time

    ! Masks are 1-byte integers that are 1 for true and 0 for false. They take a quarter of
    ! the memory of default logicals, and gfortran is slow at using 1-byte logicals
    integer(int8), parameter :: YES = 1, NO = 0

    type :: slot_t
        !! An intermediate result, for one block of rows. dtype is one of DT_INT64, DT_REAL64, DT_LOGICAL or
        !! DT_STRING. Columns and literals aren't copied until something needs them to be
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
        case (DT_INT64);   allocate(out%i64(nrows))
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
        case (DT_INT64);   out%i64(first:last) = slot%i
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
            case (OP_COL, OP_LIT_INT, OP_LIT_REAL, OP_LIT_LOGICAL, OP_LIT_STRING)
                top = top + 1
                call push(columns, skip, nrows, tokens(k), stack(top), err)
            case (OP_NOT, OP_NEG, OP_IS_NULL)
                call apply_unary(columns, skip, nrows, tokens(k)%op, stack(top), err)
            case (OP_SUM:)
                err = op_name(tokens(k)%op)//' can only be used in group_by, on the outside of an expression'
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
        case (OP_COL)
            do j = 1, size(columns)
                if (columns(j)%name == token%s) exit
            end do
            if (j > size(columns)) then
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
            associate (column => columns(a%icol))
                select case (column%dtype)
                case (DT_INT32);   a%i = int(column%i32(skip+1:last), int64)
                case (DT_INT64);   a%i = column%i64(skip+1:last)
                case (DT_REAL32);  a%r = real(column%r32(skip+1:last), real64)
                case (DT_REAL64);  a%r = column%r64(skip+1:last)
                case (DT_LOGICAL); a%l = to_mask(column%bool(skip+1:last))
                end select
            end associate
        else if (a%is_literal) then
            select case (a%dtype)
            case (DT_INT64);   allocate(a%i(nrows), source=a%literal_i)
            case (DT_REAL64);  allocate(a%r(nrows), source=a%literal_r)
            case (DT_LOGICAL); allocate(a%l(nrows), source=to_mask(a%literal_l))
            end select
        end if
        a%icol = 0
        a%is_literal = .false.
    end subroutine

    subroutine unpack_valid(column, skip, nrows, valid)
        !! The validity bitmap for the nrows rows that come after the first `skip`
        type(column_t), intent(in) :: column
        integer, intent(in) :: skip, nrows
        integer(int8), allocatable, intent(out) :: valid(:)
        integer :: i, k, done
        integer(int8), parameter :: BITS(8, 0:255) = &
            reshape([(ibits(i / 8, mod(i, 8), 1), i = 0, 2047)], [8, 256])
            !! The bits in each possible byte, to unpack 8 rows at a time

        allocate(valid(nrows))
        done = 0
        if (mod(skip, 8) == 0) then
            do k = 1, nrows / 8
                valid(8*k-7:8*k) = BITS(:, iand(int(column%validity(skip/8 + k)), 255))
            end do
            done = nrows / 8 * 8
        end if
        do i = done + 1, nrows
            valid(i) = to_mask(btest(column%validity((skip + i - 1) / 8 + 1), mod(skip + i - 1, 8)))
        end do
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
            case (DT_INT64);  a%i = -a%i
            case (DT_REAL64); a%r = -a%r
            case default;     err = 'cannot negate '//dtype_name(a%dtype)
            end select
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
        logical :: numeric
        integer(int8), allocatable :: mask(:)

        numeric = is_numeric(a%dtype) .and. is_numeric(b%dtype)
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
                call mismatch('arithmetic', a, b, err)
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
        case default
            allocate(mask(nrows))
            if (numeric) then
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

    subroutine compare_numbers(columns, skip, nrows, op, a, b, mask)
        !! Compare numbers, without copying columns or literals if possible
        type(column_t), intent(in), target :: columns(:)
        integer, intent(in) :: skip, nrows, op
        type(slot_t), intent(inout), target :: a, b
        integer(int8), contiguous, intent(inout) :: mask(:)
        integer(int64), pointer, contiguous :: ia(:), ib(:)
        real(real64), pointer, contiguous :: ra(:), rb(:)

        if (a%is_literal .and. b%is_literal) call load(columns, skip, nrows, a)
        if (a%dtype == DT_INT64 .and. b%dtype == DT_INT64) then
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
                if (columns(s%icol)%dtype == DT_INT64) then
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

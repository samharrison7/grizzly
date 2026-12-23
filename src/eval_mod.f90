module eval_mod
    !! Evaluate expressions against a set of columns.
    !!
    !! Integers are calculated as int64 and reals as real64. Nulls propagate through
    !! arithmetic and comparisons. `.and.` and `.or.` use three-valued logic, so
    !! `null .and. false` is false and `null .or. true` is true.
    !!
    !! Conditions are evaluated in blocks of rows, so that intermediate results stay in the
    !! CPU cache rather than each being an array as long as the dataframe.
    use, intrinsic :: iso_fortran_env, only: int64, real64
    use column_mod
    use expr_mod
    use errors_mod, only: raise, clear_error
    implicit none
    private

    public :: eval_mask, eval_column

    integer, parameter :: BLOCK = 4096      !! Rows to evaluate at a time

    type :: slot_t
        !! An intermediate result, for one block of rows. dtype is one of DT_INT64, DT_REAL64, DT_LOGICAL or
        !! DT_STRING. Strings are never copied: `icol` is the column holding them, or 0
        !! if this is the literal `s`
        integer :: dtype = DT_NONE
        integer(int64), allocatable :: i(:)
        real(real64), allocatable :: r(:)
        logical, allocatable :: l(:)
        integer :: icol = 0
        character(:), allocatable :: s
        logical, allocatable :: valid(:)    !! Only allocated if there are nulls
    end type

  contains

    subroutine eval_mask(columns, nrows, e, mask, stat, errmsg)
        !! Evaluate a condition. Rows where it is null are false
        type(column_t), intent(in) :: columns(:)
        integer, intent(in) :: nrows
        type(expr_t), intent(in) :: e
        logical, allocatable, intent(out) :: mask(:)
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        type(slot_t) :: slot
        character(:), allocatable :: err
        logical, allocatable :: result(:)
        integer :: done, n

        call clear_error(stat)
        if (.not. allocated(e%tokens)) then
            call raise('the expression is empty', stat, errmsg)
            return
        end if
        err = ''
        allocate(result(nrows))
        done = 0
        do      ! At least once, so that mistakes are found even if there are no rows
            n = min(BLOCK, nrows - done)
            call eval(columns, done, n, e%tokens, slot, err)
            if (len(err) == 0 .and. slot%dtype /= DT_LOGICAL) then
                err = 'expected a condition, but the expression gives '//dtype_name(slot%dtype)
            end if
            if (len(err) > 0) then
                call raise(err, stat, errmsg)
                return
            end if
            if (allocated(slot%valid)) then
                result(done+1:done+n) = slot%l .and. slot%valid
            else
                result(done+1:done+n) = slot%l
            end if
            done = done + n
            if (done == nrows) exit
        end do
        call move_alloc(result, mask)
    end subroutine

    subroutine eval_column(columns, nrows, tokens, out, err)
        !! Evaluate an expression to a new column. err is empty if it worked
        type(column_t), intent(in) :: columns(:)
        integer, intent(in) :: nrows
        type(token_t), intent(in) :: tokens(:)
        type(column_t), intent(out) :: out
        character(:), allocatable, intent(inout) :: err
        type(slot_t) :: slot

        call eval(columns, 0, nrows, tokens, slot, err)
        if (len(err) > 0) return
        if (.not. allocated(slot%valid)) allocate(slot%valid(nrows), source=.true.)
        select case (slot%dtype)
        case (DT_INT64);   out = column_t(slot%i, '', slot%valid)
        case (DT_REAL64);  out = column_t(slot%r, '', slot%valid)
        case (DT_LOGICAL); out = column_t(slot%l, '', slot%valid)
        case default
            if (slot%icol > 0) then
                out = columns(slot%icol)
            else
                err = 'cannot make a column from a string literal'
            end if
        end select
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
                call apply_unary(tokens(k)%op, nrows, stack(top), err)
            case (OP_SUM:)
                err = op_name(tokens(k)%op)//' can only be used in group_by, on the outside of an expression'
            case default
                top = top - 1
                call apply_binary(columns, skip, nrows, tokens(k)%op, stack(top), stack(top+1), err)
            end select
            if (len(err) > 0) return
        end do
        slot%dtype = stack(1)%dtype
        slot%icol = stack(1)%icol
        call move_alloc(stack(1)%i, slot%i)
        call move_alloc(stack(1)%r, slot%r)
        call move_alloc(stack(1)%l, slot%l)
        call move_alloc(stack(1)%valid, slot%valid)
    end subroutine

    subroutine push(columns, skip, nrows, token, slot, err)
        !! Load a column or literal
        type(column_t), intent(in) :: columns(:)
        integer, intent(in) :: skip, nrows
        type(token_t), intent(in) :: token
        type(slot_t), intent(out) :: slot
        character(:), allocatable, intent(inout) :: err
        integer :: j, last

        last = skip + nrows
        select case (token%op)
        case (OP_LIT_INT)
            slot%dtype = DT_INT64
            allocate(slot%i(nrows), source=token%i)
        case (OP_LIT_REAL)
            slot%dtype = DT_REAL64
            allocate(slot%r(nrows), source=token%r)
        case (OP_LIT_LOGICAL)
            slot%dtype = DT_LOGICAL
            allocate(slot%l(nrows), source=token%l)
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
            select case (columns(j)%dtype)
            case (DT_INT32);   slot%i = int(columns(j)%i32(skip+1:last), int64)
            case (DT_INT64);   slot%i = columns(j)%i64(skip+1:last)
            case (DT_REAL32);  slot%r = real(columns(j)%r32(skip+1:last), real64)
            case (DT_REAL64);  slot%r = columns(j)%r64(skip+1:last)
            case (DT_LOGICAL); slot%l = columns(j)%bool(skip+1:last)
            case (DT_STRING);  slot%icol = j
            end select
            slot%dtype = columns(j)%dtype
            if (slot%dtype == DT_INT32) slot%dtype = DT_INT64
            if (slot%dtype == DT_REAL32) slot%dtype = DT_REAL64
            if (columns(j)%null_count > 0) slot%valid = columns(j)%valid_mask(skip, nrows)
        end select
    end subroutine

    subroutine apply_unary(op, nrows, a, err)
        !! Replace a with the result
        integer, intent(in) :: op, nrows
        type(slot_t), intent(inout) :: a
        character(:), allocatable, intent(inout) :: err

        select case (op)
        case (OP_NOT)
            if (a%dtype /= DT_LOGICAL) then
                err = 'cannot use .not. on '//dtype_name(a%dtype)
                return
            end if
            a%l = .not. a%l
        case (OP_NEG)
            select case (a%dtype)
            case (DT_INT64);  a%i = -a%i
            case (DT_REAL64); a%r = -a%r
            case default;     err = 'cannot negate '//dtype_name(a%dtype)
            end select
        case (OP_IS_NULL)
            if (allocated(a%valid)) then
                a%l = .not. a%valid
                deallocate(a%valid)
            else
                if (allocated(a%l)) deallocate(a%l)
                allocate(a%l(nrows), source=.false.)
            end if
            a%dtype = DT_LOGICAL
        end select
    end subroutine

    subroutine apply_binary(columns, skip, nrows, op, a, b, err)
        !! Replace a with the result of `a op b`
        type(column_t), intent(in) :: columns(:)
        integer, intent(in) :: skip, nrows, op
        type(slot_t), intent(inout) :: a, b
        character(:), allocatable, intent(inout) :: err
        logical :: numeric
        logical, allocatable :: mask(:)

        numeric = is_numeric(a%dtype) .and. is_numeric(b%dtype)
        select case (op)
        case (OP_AND, OP_OR)
            if (a%dtype /= DT_LOGICAL .or. b%dtype /= DT_LOGICAL) then
                call mismatch(merge('.and.', '.or. ', op == OP_AND), a, b, err)
                return
            end if
            call apply_logic(op, a, b)
            return
        case (OP_ADD, OP_SUB, OP_MUL, OP_DIV)
            if (.not. numeric) then
                call mismatch('arithmetic', a, b, err)
                return
            end if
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
                if (a%dtype == DT_INT64 .and. b%dtype == DT_INT64) then
                    select case (op)
                    case (OP_EQ); mask = a%i == b%i
                    case (OP_NE); mask = a%i /= b%i
                    case (OP_LT); mask = a%i < b%i
                    case (OP_LE); mask = a%i <= b%i
                    case (OP_GT); mask = a%i > b%i
                    case (OP_GE); mask = a%i >= b%i
                    end select
                else
                    call to_real(a)
                    call to_real(b)
                    select case (op)
                    case (OP_EQ); mask = a%r == b%r
                    case (OP_NE); mask = a%r /= b%r
                    case (OP_LT); mask = a%r < b%r
                    case (OP_LE); mask = a%r <= b%r
                    case (OP_GT); mask = a%r > b%r
                    case (OP_GE); mask = a%r >= b%r
                    end select
                end if
            else if (a%dtype == DT_STRING .and. b%dtype == DT_STRING) then
                call compare_slots(columns, skip, op, a, b, mask)
            else if (a%dtype == DT_LOGICAL .and. b%dtype == DT_LOGICAL .and. op == OP_EQ) then
                mask = a%l .eqv. b%l
            else if (a%dtype == DT_LOGICAL .and. b%dtype == DT_LOGICAL .and. op == OP_NE) then
                mask = a%l .neqv. b%l
            else
                call mismatch('a comparison', a, b, err)
                return
            end if
            call move_alloc(mask, a%l)
            a%dtype = DT_LOGICAL
        end select
        call merge_valid(a, b)
    end subroutine

    subroutine apply_logic(op, a, b)
        !! Three-valued .and. and .or.
        integer, intent(in) :: op
        type(slot_t), intent(inout) :: a, b
        logical, allocatable :: valid(:)
        logical :: decisive

        if (allocated(a%valid) .or. allocated(b%valid)) then
            if (.not. allocated(a%valid)) allocate(a%valid(size(a%l)), source=.true.)
            if (.not. allocated(b%valid)) allocate(b%valid(size(b%l)), source=.true.)
            ! One operand can decide the result by itself: false for .and., true for .or.
            decisive = op == OP_OR
            valid = (a%valid .and. b%valid) .or. (a%valid .and. (a%l .eqv. decisive)) &
                    .or. (b%valid .and. (b%l .eqv. decisive))
            ! A null operand must not affect a result that the other one decided
            where (.not. a%valid) a%l = .not. decisive
            where (.not. b%valid) b%l = .not. decisive
            call move_alloc(valid, a%valid)
        end if
        if (op == OP_AND) then
            a%l = a%l .and. b%l
        else
            a%l = a%l .or. b%l
        end if
    end subroutine

    subroutine compare_slots(columns, skip, op, a, b, mask)
        !! Compare strings where each side is a column or a literal
        type(column_t), intent(in) :: columns(:)
        integer, intent(in) :: skip, op
        type(slot_t), intent(in) :: a, b
        logical, intent(inout) :: mask(:)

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
        logical, intent(inout) :: mask(:)
        integer :: i, ia, ib

        do i = 1, size(mask)
            ia = (i - 1) * a_step + 1
            ib = (i - 1) * b_step + 1
            associate (x => a(a_offsets(ia)+1:a_offsets(ia+1)), y => b(b_offsets(ib)+1:b_offsets(ib+1)))
                select case (op)
                case (OP_EQ); mask(i) = x == y
                case (OP_NE); mask(i) = x /= y
                case (OP_LT); mask(i) = x < y
                case (OP_LE); mask(i) = x <= y
                case (OP_GT); mask(i) = x > y
                case (OP_GE); mask(i) = x >= y
                end select
            end associate
        end do
    end subroutine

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
            a%valid = a%valid .and. b%valid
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

module group_mod
    !! Find which rows have equal keys, and plan how to share them between threads.
    !!
    !! All of a row's keys are packed into one integer: each key becomes a number from 0, and
    !! these are then like the digits of a larger number. If that can't be very large, it can
    !! be used as the group number, so nothing has to be looked up. Otherwise the rows are
    !! divided up by a hash of it.
    use, intrinsic :: iso_fortran_env, only: int8, int64
    use column_mod
    use codes_mod
    use order_mod, only: radix_sort
    use parallel_mod, only: threads_for, block_start
    implicit none
    private

    public :: plan_t, make_groups, one_group, ROWS_AT_A_TIME

    integer, parameter :: ROWS_AT_A_TIME = 4096
        !! Work on this many rows at a time, so that they stay in the cache between steps. Blocks
        !! of rows in a plan start at a multiple of this
    integer, parameter :: BLOCK_ROWS = 65536, MIN_BLOCKS = 8, MAX_BLOCKS = 64
    integer, parameter :: LIST_THREADS = 3      !! With fewer, listing the rows in each piece takes too long
    integer(int64), parameter :: LARGEST = 2_int64**62

    type :: digit_t
        !! A key as an integer from 0 to range-1
        type(column_t), pointer :: column => null()
        integer, allocatable :: code(:)     !! Use these rather than the column's values
        integer(int64) :: lowest = 1
        integer(int64) :: range = 0         !! 0 if it's too large to be used like this
        logical :: has_null = .false.       !! The last number is for nulls
    end type

  contains

    subroutine one_group(n, plan)
        !! A plan where every row is in the same group
        integer, intent(in) :: n
        type(plan_t), intent(out) :: plan
        plan%ngroups = 1
        plan%nthreads = threads_for(n)
        call divide_in_blocks(n, max(1, min(MAX_BLOCKS, n / BLOCK_ROWS)), plan)
        plan%order = [1]
        plan%key_rows = [min(n, 1)]
    end subroutine

    subroutine divide_in_blocks(n, nblocks, plan)
        integer, intent(in) :: n, nblocks
        type(plan_t), intent(inout) :: plan
        integer :: k
        plan%npieces = nblocks
        plan%nresults = nblocks
        plan%start = [((block_start((n + ROWS_AT_A_TIME - 1) / ROWS_AT_A_TIME, nblocks, k) - 1) * ROWS_AT_A_TIME + 1, &
                       k = 1, nblocks), n + 1]
    end subroutine

    subroutine make_groups(columns, keys, plan)
        !! Group rows by the columns in positions `keys`. Nulls are equal to each other, as are NaNs
        type(column_t), intent(in), target :: columns(:)
        integer, intent(in) :: keys(:)
        type(plan_t), intent(out) :: plan
        type(digit_t) :: digits(size(keys))
        integer(int64), allocatable :: values(:)
        integer, allocatable :: code(:), unused(:)
        logical, allocatable :: valid(:)
        integer(int64) :: range
        integer :: k, from, n

        n = columns(keys(1))%nrows
        if (n == 0) then
            plan%start = [1, 1]
            allocate(plan%group(0), plan%order(0), plan%key_rows(0))
            return
        end if
        do k = 1, size(keys)
            call read_digit(columns(keys(k)), size(keys) > 1, digits(k))
        end do

        if (digits(1)%range == 0) then      ! Its values are already as good as anything else
            if (columns(keys(1))%dtype /= DT_STRING) then
                if (columns(keys(1))%null_count > 0) valid = columns(keys(1))%valid_mask()
                call to_integers(columns(keys(1)), values)
            else
                call divide_by_hash(n, valid, plan, column=columns(keys(1)))
                call sort_groups(n, plan)
                return
            end if
            from = 1
        else
            from = 1        ! The first key that isn't part of an earlier one
            range = digits(1)%range
            do k = 2, size(keys)
                if (digits(k)%range > LARGEST / range .and. digits(k)%range > huge(1)) call number_digit(digits(k))
                if (digits(k)%range > LARGEST / range) then
                    call pack_digits(n, digits(from:k-1), values)
                    call number_integers(values, valid, code, unused)
                    call use_codes(digits(k-1), code, size(unused))
                    from = k - 1
                    range = digits(from)%range
                end if
                range = range * digits(k)%range
            end do
            if (range <= 2*int(n, int64) + 1024) then
                call make_plan(n, digits(from:), int(range), plan)
                return
            end if
            call pack_digits(n, digits(from:), values)
        end if

        if (few_values(n, values=values)) then
            call number_integers(values, valid, code, unused)
            deallocate(values)
            call use_codes(digits(from), code, size(unused))
            call make_plan(n, digits(from:from), size(unused), plan)
        else
            call divide_by_hash(n, valid, plan, values=values)
            call sort_groups(n, plan)
        end if
    end subroutine

    subroutine read_digit(column, need_range, digit)
        !! Find the range of a key. If need_range is false and it would take a while to work out
        !! then it's 0 instead
        type(column_t), intent(in), target :: column
        logical, intent(in) :: need_range
        type(digit_t), intent(out) :: digit
        integer, allocatable :: code(:), unused(:)
        integer(int64) :: lo, hi
        integer :: i, nt

        digit%column => column
        nt = threads_for(column%nrows)
        lo = huge(lo)
        hi = -huge(hi)
        select case (column%dtype)
        case (DT_STRING)
            if (.not. need_range) then
                if (.not. few_values(column%nrows, column=column)) return
            end if
            call number_strings(column, code, unused)
            call use_codes(digit, code, size(unused))
            return
        case (DT_REAL32, DT_REAL64)
            if (need_range) call number_digit(digit)
            return
        case (DT_LOGICAL)
            lo = 0
            hi = 1
        case (DT_INT32, DT_DATE)
            !$omp parallel do reduction(min: lo) reduction(max: hi) num_threads(nt)
            do i = 1, column%nrows
                if (column%i32(i) == 0) then
                    if (.not. column%is_valid(i)) cycle
                end if
                lo = min(lo, int(column%i32(i), int64))
                hi = max(hi, int(column%i32(i), int64))
            end do
            !$omp end parallel do
        case default
            !$omp parallel do reduction(min: lo) reduction(max: hi) num_threads(nt)
            do i = 1, column%nrows
                if (column%i64(i) == 0) then
                    if (.not. column%is_valid(i)) cycle
                end if
                lo = min(lo, column%i64(i))
                hi = max(hi, column%i64(i))
            end do
            !$omp end parallel do
        end select
        if (lo > hi) then           ! Nothing but nulls
            lo = 0
            hi = 0
        end if
        if (lo < -LARGEST/4 .or. hi > LARGEST/4) then
            if (need_range) call number_digit(digit)
            return
        end if
        digit%has_null = column%null_count > 0
        digit%lowest = lo
        digit%range = hi - lo + 1
        if (digit%has_null) digit%range = digit%range + 1
    end subroutine

    subroutine number_digit(digit)
        !! Make the range as small as it can be
        type(digit_t), intent(inout) :: digit
        integer(int64), allocatable :: values(:)
        logical, allocatable :: valid(:)
        integer, allocatable :: code(:), unused(:)
        call to_integers(digit%column, values)
        if (digit%column%null_count > 0) valid = digit%column%valid_mask()
        call number_integers(values, valid, code, unused)
        call use_codes(digit, code, size(unused))
    end subroutine

    subroutine use_codes(digit, code, ncodes)
        type(digit_t), intent(inout) :: digit
        integer, allocatable, intent(inout) :: code(:)      !! Moved to the digit
        integer, intent(in) :: ncodes
        call move_alloc(code, digit%code)
        digit%lowest = 1
        digit%range = ncodes
        digit%has_null = .false.        ! It has a code like any other
    end subroutine

    subroutine pack_digits(n, digits, values)
        integer, intent(in) :: n
        type(digit_t), intent(in) :: digits(:)
        integer(int64), allocatable, intent(out) :: values(:)
        integer :: k
        allocate(values(n))
        !$omp parallel do num_threads(threads_for(n))
        do k = 1, n, ROWS_AT_A_TIME
            call pack_some(digits, k, values(k:min(n, k + ROWS_AT_A_TIME - 1)))
        end do
        !$omp end parallel do
    end subroutine

    subroutine pack_some(digits, first, values)
        !! Pack the digits of the rows from `first`
        type(digit_t), intent(in) :: digits(:)
        integer, intent(in) :: first
        integer(int64), contiguous, intent(inout) :: values(:)
        integer(int64) :: lowest, range
        integer :: i, k, skip

        skip = first - 1
        values = 0
        do k = 1, size(digits)
            range = digits(k)%range
            lowest = digits(k)%lowest
            if (allocated(digits(k)%code)) then
                do i = 1, size(values)
                    values(i) = values(i) * range + digits(k)%code(skip+i) - lowest
                end do
                cycle
            end if
            call pack_column(digits(k)%column, digits(k)%has_null)
        end do

      contains

        subroutine pack_column(column, has_null)
            type(column_t), intent(in) :: column        ! An argument for the reason given in parallel_mod
            logical, intent(in) :: has_null
            integer(int8), allocatable :: valid(:)
            integer :: i
            if (allocated(column%i32)) then
                do i = 1, size(values)
                    values(i) = values(i) * range + column%i32(skip+i) - lowest
                end do
            else if (allocated(column%i64)) then
                do i = 1, size(values)
                    values(i) = values(i) * range + column%i64(skip+i) - lowest
                end do
            else
                do i = 1, size(values)
                    values(i) = values(i) * range + merge(1, 0, column%bool(skip+i)) - lowest
                end do
            end if
            if (.not. has_null) return
            call unpack_valid(column, skip, size(values), valid)
            do i = 1, size(values)      ! The nulls have a value of 0 so far
                values(i) = values(i) + merge(0_int64, range - 1 + lowest, valid(i) == 1)
            end do
        end subroutine

    end subroutine

    subroutine make_plan(n, digits, range, plan)
        !! Plan where the packed digits are the group numbers, or are close enough together to be
        !! looked up directly
        integer, intent(in) :: n
        type(digit_t), intent(inout) :: digits(:)
        integer, intent(in) :: range
        type(plan_t), intent(inout) :: plan
        logical :: ready
        integer, allocatable :: firsts(:,:), rows(:)
        integer(int64), allocatable :: key(:)
        integer :: most, fewest, g, m, p

        plan%nthreads = threads_for(n)
        plan%ngroups = range
        most = max(1, min(MAX_BLOCKS, n / BLOCK_ROWS))
        fewest = min(MIN_BLOCKS, most)
        if (fewest > 1 .and. int(range, int64) * fewest > n / 4) then
            if (plan%nthreads >= LIST_THREADS) then
                call divide_by_group(n, digits, plan)
                call sort_groups(n, plan)
                return
            end if
            most = 1
            fewest = 1
        end if
        call divide_in_blocks(n, max(fewest, min(most, n / 4 / max(range, 1))), plan)

        ready = size(digits) == 1 .and. allocated(digits(1)%code)
        if (ready) then         ! These are already group numbers
            call move_alloc(digits(1)%code, plan%group)
        else
            allocate(plan%group(n))
        end if
        allocate(firsts(range, plan%npieces))
        !$omp parallel do schedule(static, 1) num_threads(plan%nthreads)
        do p = 1, plan%npieces
            call fill(plan%start(p), plan%start(p+1) - 1, plan%group, firsts(:, p))
        end do
        !$omp end parallel do
        allocate(rows(range), key(range))
        m = 0
        do g = 1, range
            do p = 1, plan%npieces
                if (firsts(g, p) == 0) cycle
                m = m + 1
                rows(m) = g
                key(m) = firsts(g, p)
                exit
            end do
        end do
        key = key(:m)
        rows = rows(:m)
        call radix_sort(key, rows)
        call move_alloc(rows, plan%order)
        plan%key_rows = int(key)

      contains

        subroutine fill(a, z, group, first)
            !! Get the group numbers for rows a to z, and the first of these in each group
            integer, intent(in) :: a, z
            integer, intent(inout) :: group(:)
            integer, contiguous, intent(inout) :: first(:)
            integer(int64) :: values(ROWS_AT_A_TIME)
            integer :: g, i, k, m
            first = 0
            do k = a, z, ROWS_AT_A_TIME
                m = min(ROWS_AT_A_TIME, z - k + 1)
                if (.not. ready) then
                    call pack_some(digits, k, values(:m))
                    do i = 1, m
                        group(k+i-1) = int(values(i)) + 1
                    end do
                end if
                do i = k, k + m - 1
                    g = group(i)
                    if (first(g) == 0) first(g) = i
                end do
            end do
        end subroutine

    end subroutine

    subroutine divide_by_group(n, digits, plan)
        !! List the rows in each piece, by counting how many there are from each block of rows.
        !! Neighbouring groups are together, so that each piece's results fit in the cache
        integer, intent(in) :: n
        type(digit_t), intent(in) :: digits(:)
        type(plan_t), intent(inout) :: plan
        integer, allocatable :: next(:,:), slot(:), listed(:), first(:)
        integer :: i, k, m, nt, p, step, total, range

        nt = plan%nthreads
        range = plan%ngroups
        plan%npieces = min(512, max(8 * nt, range / 16384))
        step = (range + plan%npieces - 1) / plan%npieces        ! Group numbers in each piece
        allocate(slot(n), listed(n), next(plan%npieces, nt), first(range))
        allocate(plan%start(plan%npieces + 1), plan%base(plan%npieces + 1), plan%rows(n), plan%group(n))
        !$omp parallel do private(i, p) num_threads(nt)
        do k = 1, nt
            call fill(block_start(n, nt, k), block_start(n, nt, k + 1) - 1)
            next(:, k) = 0
            do i = block_start(n, nt, k), block_start(n, nt, k + 1) - 1
                p = slot(i) / step + 1
                next(p, k) = next(p, k) + 1
            end do
        end do
        !$omp end parallel do
        total = 1
        do p = 1, plan%npieces
            plan%start(p) = total
            do k = 1, nt
                m = next(p, k)
                next(p, k) = total
                total = total + m
            end do
        end do
        plan%start(plan%npieces + 1) = total
        !$omp parallel do private(i, p) num_threads(nt)
        do k = 1, nt
            do i = block_start(n, nt, k), block_start(n, nt, k + 1) - 1
                p = slot(i) / step + 1
                plan%rows(next(p, k)) = i
                listed(next(p, k)) = slot(i) - (p - 1) * step + 1
                next(p, k) = next(p, k) + 1
            end do
        end do
        !$omp end parallel do
        deallocate(slot)

        ! Number the groups in each piece that aren't empty
        plan%base(1) = 0
        !$omp parallel do schedule(static, 1) num_threads(nt)
        do p = 1, plan%npieces
            call number_piece(listed(plan%start(p):plan%start(p+1)-1), plan%rows(plan%start(p):plan%start(p+1)-1), &
                              plan%group(plan%start(p):plan%start(p+1)-1), &
                              first(min(range, (p-1)*step)+1:min(range, p*step)), plan%base(p+1))
        end do
        !$omp end parallel do
        do p = 1, plan%npieces
            plan%base(p+1) = plan%base(p+1) + plan%base(p)
        end do
        plan%ngroups = plan%base(plan%npieces + 1)
        allocate(plan%first(plan%ngroups))
        do p = 1, plan%npieces
            m = min(range, (p - 1) * step)
            plan%first(plan%base(p)+1:plan%base(p+1)) = first(m+1:m+plan%base(p+1)-plan%base(p))
        end do

      contains

        subroutine fill(a, z)
            integer, intent(in) :: a, z
            integer(int64) :: values(ROWS_AT_A_TIME)
            integer :: i, k, m
            do k = a, z, ROWS_AT_A_TIME
                m = min(ROWS_AT_A_TIME, z - k + 1)
                call pack_some(digits, k, values(:m))
                do i = 1, m
                    slot(k+i-1) = int(values(i))
                end do
            end do
        end subroutine

        subroutine number_piece(slots, rows, group, first, ngroups)
            integer, contiguous, intent(in) :: slots(:), rows(:)
            integer, contiguous, intent(inout) :: group(:), first(:)
            integer, intent(out) :: ngroups
            integer, allocatable :: number(:)
            integer :: i
            allocate(number(size(first)), source=0)
            ngroups = 0
            do i = 1, size(slots)
                if (number(slots(i)) == 0) then
                    ngroups = ngroups + 1
                    number(slots(i)) = ngroups
                    first(ngroups) = rows(i)
                end if
                group(i) = number(slots(i))
            end do
        end subroutine

    end subroutine

    subroutine sort_groups(n, plan)
        !! Put groups in the order that they first appear, when none are empty
        integer, intent(in) :: n
        type(plan_t), intent(inout) :: plan
        integer(int64), allocatable :: key(:)
        integer, allocatable :: at(:), before(:)
        integer :: g, i, k, m, nt

        nt = threads_for(n)
        allocate(plan%order(plan%ngroups))
        if (plan%ngroups < n / 16) then
            allocate(key(plan%ngroups))
            do g = 1, plan%ngroups
                key(g) = plan%first(g)
                plan%order(g) = g
            end do
            call radix_sort(key, plan%order)
            plan%key_rows = int(key)
            return
        end if

        ! With this many, it's faster to mark the rows and then go through them all
        allocate(at(n), before(nt + 1), plan%key_rows(plan%ngroups))
        before(1) = 0
        !$omp parallel num_threads(nt)
        !$omp do
        do i = 1, n
            at(i) = 0
        end do
        !$omp end do
        !$omp do
        do g = 1, plan%ngroups
            at(plan%first(g)) = g
        end do
        !$omp end do
        !$omp do private(i, m)
        do k = 1, nt
            m = 0
            do i = block_start(n, nt, k), block_start(n, nt, k + 1) - 1
                if (at(i) > 0) m = m + 1
            end do
            before(k+1) = m
        end do
        !$omp end do
        !$omp end parallel
        do k = 1, nt
            before(k+1) = before(k+1) + before(k)
        end do
        !$omp parallel do private(i, m) num_threads(nt)
        do k = 1, nt
            m = before(k)
            do i = block_start(n, nt, k), block_start(n, nt, k + 1) - 1
                if (at(i) == 0) cycle
                m = m + 1
                plan%order(m) = at(i)
                plan%key_rows(m) = i
            end do
        end do
        !$omp end parallel do
    end subroutine

end module

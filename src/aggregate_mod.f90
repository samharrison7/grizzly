module aggregate_mod
    !! Reduce the rows in each group to one value. Nulls are ignored, other than by
    !! first, last and row_count.
    !!
    !! Rows are divided into pieces that are handled separately, in one of two ways:
    !!
    !! * If there are few groups, a piece is a block of consecutive rows. Each piece gets
    !!   its own result for every group, and these are then combined in order. The number of
    !!   blocks must not depend on the number of threads, as the order that reals are added
    !!   in affects how they round.
    !! * Otherwise, a piece is all of the rows in some of the groups, in order. Pieces don't
    !!   share any groups so they can all write to the same results, and these are the same
    !!   however the groups are divided up.
    use, intrinsic :: iso_fortran_env, only: int64, real64
    use, intrinsic :: ieee_arithmetic, only: ieee_value, ieee_quiet_nan
    use column_mod
    use expr_mod, only: OP_SUM, OP_MEAN, OP_MIN, OP_MAX, OP_COUNT, OP_STD, OP_VAR, OP_MEDIAN, &
        OP_FIRST, OP_LAST, op_name
    use order_mod, only: select_kth
    use parallel_mod, only: threads_for, block_start
    implicit none
    private

    public :: aggregate, count_rows, make_plan, plan_t

    type :: plan_t
        !! How the rows are divided into pieces. Piece p is start(p) to start(p+1)-1, which
        !! are positions in `group` and in `rows`. If `rows` isn't allocated then the rows
        !! are in their original order, so positions are row numbers
        integer :: npieces = 1
        integer :: nthreads = 1
        integer :: nresults = 1             !! npieces if each has its own results, or 1
        integer :: ngroups = 0
        integer, allocatable :: start(:)
        integer, allocatable :: group(:)            !! Which group each row is in
        integer, allocatable :: rows(:)
        integer(int64), allocatable :: counts(:,:)  !! Rows in each group, for each result
    end type

  contains

    subroutine make_plan(group, ngroups, plan)
        integer, allocatable, intent(inout) :: group(:)     !! Moved to the plan
        integer, intent(in) :: ngroups
        type(plan_t), intent(out) :: plan
        integer, parameter :: BLOCK_ROWS = 65536, MAX_BLOCKS = 64
        integer, parameter :: LIST_THREADS = 3      ! With fewer, listing the rows takes too long
        integer, allocatable :: next(:,:)
        logical, allocatable :: no_nulls(:)
        integer(int64), allocatable :: counts(:,:)
        integer :: i, k, m, n, p, nt, nblocks, total

        n = size(group)
        nt = threads_for(n)
        plan%nthreads = nt
        plan%ngroups = ngroups
        nblocks = min(MAX_BLOCKS, n / BLOCK_ROWS)
        if (nblocks > 1 .and. int(ngroups, int64) * nblocks <= n / 8) then
            plan%npieces = nblocks
            plan%nresults = nblocks
            plan%start = [(block_start(n, nblocks, k), k = 1, nblocks + 1)]
            call move_alloc(group, plan%group)
        else if (nt < LIST_THREADS) then
            plan%start = [1, n + 1]
            call move_alloc(group, plan%group)
        else
            call list_rows()
        end if
        call count_valid(plan, no_nulls, counts)
        call move_alloc(counts, plan%counts)

      contains

        subroutine list_rows()
            !! List the rows in each piece, by counting how many there are from each block of rows
            plan%npieces = 4 * nt
            allocate(plan%start(plan%npieces + 1), plan%rows(n), plan%group(n), next(plan%npieces, nt))
            !$omp parallel do private(i, p) num_threads(nt)
            do k = 1, nt
                next(:, k) = 0
                do i = block_start(n, nt, k), block_start(n, nt, k + 1) - 1
                    p = piece(group(i))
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
                    p = piece(group(i))
                    plan%rows(next(p, k)) = i
                    plan%group(next(p, k)) = group(i)
                    next(p, k) = next(p, k) + 1
                end do
            end do
            !$omp end parallel do
            deallocate(group)
        end subroutine

        pure integer function piece(g)
            !! Neighbouring groups are together, so that each piece's results fit in the cache
            integer, intent(in) :: g
            piece = int(int(g - 1, int64) * plan%npieces / ngroups) + 1
        end function

    end subroutine

    pure integer function row_at(plan, k)
        type(plan_t), intent(in) :: plan
        integer, intent(in) :: k
        row_at = k
        if (allocated(plan%rows)) row_at = plan%rows(k)
    end function

    function count_rows(plan) result(n)
        !! The number of rows in each group
        type(plan_t), intent(in) :: plan
        integer(int64), allocatable :: n(:)
        n = total(plan%counts)
    end function

    function total(parts) result(x)
        !! Add up the results from each piece
        integer(int64), intent(in) :: parts(:,:)
        integer(int64), allocatable :: x(:)
        integer :: r
        x = parts(:, 1)
        do r = 2, size(parts, 2)
            x = x + parts(:, r)
        end do
    end function

    subroutine count_valid(plan, valid, parts)
        !! The number of values that aren't null, for each group and set of results
        type(plan_t), intent(in) :: plan
        logical, allocatable, intent(in) :: valid(:)
        integer(int64), allocatable, intent(out) :: parts(:,:)
        integer :: k, g, p, r

        if (.not. allocated(valid) .and. allocated(plan%counts)) then
            parts = plan%counts
            return
        end if
        allocate(parts(plan%ngroups, plan%nresults))
        if (plan%nresults == 1) parts = 0
        !$omp parallel do schedule(dynamic) private(k, g, r) num_threads(plan%nthreads)
        do p = 1, plan%npieces
            r = min(p, plan%nresults)
            if (plan%nresults > 1) parts(:, r) = 0
            do k = plan%start(p), plan%start(p+1) - 1
                if (allocated(valid)) then
                    if (.not. valid(row_at(plan, k))) cycle
                end if
                g = plan%group(k)
                parts(g, r) = parts(g, r) + 1
            end do
        end do
        !$omp end parallel do
    end subroutine

    subroutine sum_integers(plan, values, x)
        type(plan_t), intent(in) :: plan
        integer(int64), intent(in) :: values(:)
        integer(int64), intent(out) :: x(:)
        integer(int64), allocatable :: parts(:,:)
        integer :: i, k, g, p, r

        allocate(parts(size(x), plan%nresults))
        if (plan%nresults == 1) parts = 0
        !$omp parallel do schedule(dynamic) private(i, k, g, r) num_threads(plan%nthreads)
        do p = 1, plan%npieces
            r = min(p, plan%nresults)
            if (plan%nresults > 1) parts(:, r) = 0
            do k = plan%start(p), plan%start(p+1) - 1
                i = row_at(plan, k)
                g = plan%group(k)
                parts(g, r) = parts(g, r) + values(i)
            end do
        end do
        !$omp end parallel do
        x = total(parts)
    end subroutine

    subroutine sum_reals(plan, values, x, mean, valid)
        !! The sum of values in each group, or if there's a mean, of squared differences
        !! from it. Null values must be zero if there isn't a mean
        type(plan_t), intent(in) :: plan
        real(real64), intent(in) :: values(:)
        real(real64), intent(out) :: x(:)
        real(real64), intent(in), optional :: mean(:)
        logical, allocatable, intent(in), optional :: valid(:)
        real(real64), allocatable :: parts(:,:)
        integer :: i, k, g, p, r

        allocate(parts(size(x), plan%nresults))
        if (plan%nresults == 1) parts = 0
        !$omp parallel do schedule(dynamic) private(i, k, g, r) num_threads(plan%nthreads)
        do p = 1, plan%npieces
            r = min(p, plan%nresults)
            if (plan%nresults > 1) parts(:, r) = 0
            if (present(mean)) then
                do k = plan%start(p), plan%start(p+1) - 1
                    i = row_at(plan, k)
                    if (allocated(valid)) then
                        if (.not. valid(i)) cycle
                    end if
                    g = plan%group(k)
                    parts(g, r) = parts(g, r) + (values(i) - mean(g))**2
                end do
            else
                do k = plan%start(p), plan%start(p+1) - 1
                    i = row_at(plan, k)
                    g = plan%group(k)
                    parts(g, r) = parts(g, r) + values(i)
                end do
            end if
        end do
        !$omp end parallel do
        x = parts(:, 1)
        do r = 2, plan%nresults
            x = x + parts(:, r)
        end do
    end subroutine

    subroutine as_integers(column, tmp, values)
        !! Point to the values of an integer or logical column as int64, using tmp if they
        !! need converting
        type(column_t), intent(in), target :: column
        integer(int64), allocatable, target, intent(inout) :: tmp(:)
        integer(int64), pointer, intent(out) :: values(:)
        integer :: i
        if (column%dtype == DT_INT64) then
            values => column%i64
            return
        end if
        allocate(tmp(column%nrows))
        if (column%dtype == DT_INT32) then
            !$omp parallel do num_threads(threads_for(column%nrows))
            do i = 1, column%nrows
                tmp(i) = column%i32(i)
            end do
            !$omp end parallel do
        else
            tmp = merge(1_int64, 0_int64, column%bool)
        end if
        values => tmp
    end subroutine

    subroutine as_reals(column, tmp, values)
        !! Point to the values of a column that isn't strings as real64
        type(column_t), intent(in), target :: column
        real(real64), allocatable, target, intent(inout) :: tmp(:)
        real(real64), pointer, intent(out) :: values(:)
        integer :: i, nt
        if (column%dtype == DT_REAL64) then
            values => column%r64
            return
        end if
        nt = threads_for(column%nrows)
        allocate(tmp(column%nrows))
        select case (column%dtype)
        case (DT_INT32)
            !$omp parallel do num_threads(nt)
            do i = 1, column%nrows
                tmp(i) = real(column%i32(i), real64)
            end do
            !$omp end parallel do
        case (DT_INT64)
            !$omp parallel do num_threads(nt)
            do i = 1, column%nrows
                tmp(i) = real(column%i64(i), real64)
            end do
            !$omp end parallel do
        case (DT_REAL32)
            !$omp parallel do num_threads(nt)
            do i = 1, column%nrows
                tmp(i) = real(column%r32(i), real64)
            end do
            !$omp end parallel do
        case (DT_LOGICAL)
            tmp = merge(1.0_real64, 0.0_real64, column%bool)
        end select
        values => tmp
    end subroutine

    subroutine aggregate(op, column, plan, first, name, out, err)
        integer, intent(in) :: op
        type(column_t), intent(in), target :: column
        type(plan_t), intent(in) :: plan
        integer, intent(in) :: first(:)     !! The first row of each group
        character(*), intent(in) :: name
        type(column_t), intent(out) :: out
        character(:), allocatable, intent(inout) :: err

        integer(int64), pointer :: ints(:)
        real(real64), pointer :: reals(:)
        integer(int64), allocatable, target :: tmp_ints(:)
        real(real64), allocatable, target :: tmp_reals(:)
        integer(int64), allocatable :: n(:), isum(:), counts(:,:)
        real(real64), allocatable :: x(:), mean(:)
        logical, allocatable :: valid(:)
        integer :: ngroups

        ngroups = size(first)

        ! These work for any type
        select case (op)
        case (OP_FIRST)
            out = column%take(first)
            out%name = name
            return
        case (OP_LAST)
            out = column%take(last_rows(plan))
            out%name = name
            return
        case (OP_MIN, OP_MAX)
            call extreme(op, column, plan, out)
            out%name = name
            return
        end select

        if (column%null_count > 0) valid = column%valid_mask()
        call count_valid(plan, valid, counts)
        n = total(counts)
        if (op == OP_COUNT) then
            out = column_t(n, name)
            return
        end if

        if (column%dtype == DT_STRING) then
            err = 'cannot use '//op_name(op)//' on string column "'//column%name//'"'
            return
        end if

        ! Values in null rows are always zero, so they can be included in sums
        if (op == OP_SUM .and. column%dtype /= DT_REAL32 .and. column%dtype /= DT_REAL64) then
            call as_integers(column, tmp_ints, ints)
            allocate(isum(ngroups))
            call sum_integers(plan, ints, isum)
            out = column_t(isum, name)
            return
        end if

        call as_reals(column, tmp_reals, reals)
        allocate(x(ngroups))
        if (op == OP_MEDIAN) then
            call medians(plan, reals, counts, n, x, valid)
            out = column_t(x, name, n > 0)
            return
        end if
        call sum_reals(plan, reals, x)
        if (op == OP_SUM) then
            out = column_t(x, name)
            return
        end if
        x = x / max(n, 1_int64)
        if (op == OP_MEAN) then
            out = column_t(x, name, n > 0)
            return
        end if

        ! Variance and standard deviation of a sample, so divide by n-1
        call move_alloc(x, mean)
        allocate(x(ngroups))
        call sum_reals(plan, reals, x, mean, valid)
        x = x / max(n - 1, 1_int64)
        if (op == OP_STD) x = sqrt(x)
        out = column_t(x, name, n > 1)
    end subroutine

    function last_rows(plan) result(rows)
        !! The last row in each group
        type(plan_t), intent(in) :: plan
        integer, allocatable :: rows(:)
        integer, allocatable :: parts(:,:)
        integer :: i, k, p, r

        allocate(parts(plan%ngroups, plan%nresults), source=0)
        !$omp parallel do schedule(dynamic) private(i, k, r) num_threads(plan%nthreads)
        do p = 1, plan%npieces
            r = min(p, plan%nresults)
            do k = plan%start(p), plan%start(p+1) - 1
                i = row_at(plan, k)
                parts(plan%group(k), r) = i
            end do
        end do
        !$omp end parallel do
        rows = maxval(parts, dim=2)
    end function

    subroutine medians(plan, values, counts, n, x, valid)
        !! NaN if there are any NaNs in the group
        type(plan_t), intent(in) :: plan
        real(real64), intent(in) :: values(:)
        integer(int64), intent(in) :: counts(:,:), n(:)
            !! Number of values that aren't null: from count_valid, and in total
        real(real64), intent(out) :: x(:)
        logical, allocatable, intent(in) :: valid(:)
        real(real64), allocatable :: sorted(:)
        integer, allocatable :: start(:), next(:,:)
        integer :: i, k, g, p, r, half, m, total

        ! Put the values from each group together
        allocate(start(size(n) + 1), next(size(n), plan%nresults))
        total = 1
        do g = 1, size(n)
            start(g) = total
            do r = 1, plan%nresults
                next(g, r) = total
                total = total + int(counts(g, r))
            end do
        end do
        start(size(n) + 1) = total
        allocate(sorted(total - 1))
        !$omp parallel do schedule(dynamic) private(i, k, g, r) num_threads(plan%nthreads)
        do p = 1, plan%npieces
            r = min(p, plan%nresults)
            do k = plan%start(p), plan%start(p+1) - 1
                i = row_at(plan, k)
                if (allocated(valid)) then
                    if (.not. valid(i)) cycle
                end if
                g = plan%group(k)
                sorted(next(g, r)) = values(i)
                next(g, r) = next(g, r) + 1
            end do
        end do
        !$omp end parallel do

        !$omp parallel do schedule(guided) private(m, half) num_threads(plan%nthreads)
        do g = 1, size(n)
            m = int(n(g))
            x(g) = 0
            if (m == 0) cycle
            associate (s => sorted(start(g):start(g+1)-1))
                if (any(s /= s)) then
                    x(g) = ieee_value(1.0_real64, ieee_quiet_nan)
                else
                    half = m/2 + 1
                    call select_kth(s, half)
                    x(g) = s(half)
                    if (mod(m, 2) == 0) x(g) = 0.5_real64*x(g) + 0.5_real64*maxval(s(:half-1))
                end if
            end associate
        end do
        !$omp end parallel do
    end subroutine

    subroutine extreme(op, column, plan, out)
        !! Minimum or maximum. NaN is ignored unless there is nothing else in the group
        integer, intent(in) :: op
        type(column_t), intent(in), target :: column
        type(plan_t), intent(in) :: plan
        type(column_t), intent(out) :: out
        integer(int64), allocatable, target :: tmp_ints(:)
        real(real64), allocatable, target :: tmp_reals(:)
        integer(int64), pointer :: ints(:)
        real(real64), pointer :: reals(:)
        integer, allocatable :: parts(:,:), pick(:)
        logical, allocatable :: found(:)
        integer :: i, g, k, p, r
        logical :: use_ints, use_reals, want_min

        want_min = op == OP_MIN
        use_ints = column%dtype == DT_INT32 .or. column%dtype == DT_INT64 .or. column%dtype == DT_LOGICAL
        use_reals = column%dtype == DT_REAL32 .or. column%dtype == DT_REAL64
        if (use_ints) call as_integers(column, tmp_ints, ints)
        if (use_reals) call as_reals(column, tmp_reals, reals)

        ! Find the row, then take it from the column, so that the type is kept. If there are
        ! equal values, it's the first
        allocate(parts(plan%ngroups, plan%nresults), source=0)
        !$omp parallel do schedule(dynamic) private(i, k, g, r) num_threads(plan%nthreads)
        do p = 1, plan%npieces
            r = min(p, plan%nresults)
            do k = plan%start(p), plan%start(p+1) - 1
                i = row_at(plan, k)
                if (.not. column%is_valid(i)) cycle
                g = plan%group(k)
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

        found = parts(:, 1) > 0
        pick = max(parts(:, 1), 1)
        out = column%take(pick)
        ! Groups without any values took row 1, so blank them
        if (.not. all(found)) call blank(out, found)

      contains

        pure logical function better(i, j)
            !! Should row i replace row j, which came before it? j is 0 if there isn't one
            integer, intent(in) :: i, j
            if (j == 0) then
                better = .true.
            else if (use_ints) then
                better = merge(ints(i) < ints(j), ints(i) > ints(j), want_min)
            else if (use_reals) then
                better = merge(reals(i) < reals(j), reals(i) > reals(j), want_min)
                if (reals(j) /= reals(j)) better = reals(i) == reals(i)
            else
                if (want_min) then
                    better = string_less(i, j)
                else
                    better = string_less(j, i)
                end if
            end if
        end function

        pure logical function string_less(i, j)
            integer, intent(in) :: i, j
            string_less = column%chars(column%offsets(i)+1:column%offsets(i+1)) < &
                          column%chars(column%offsets(j)+1:column%offsets(j+1))
        end function

    end subroutine

    subroutine blank(column, keep)
        !! Make rows null where keep is false
        type(column_t), intent(inout) :: column
        logical, intent(in) :: keep(:)
        character(:), allocatable :: chars
        integer(int64), allocatable :: offsets(:)
        integer :: i

        if (column%dtype == DT_STRING) then
            chars = ''
            allocate(offsets(column%nrows + 1))
            offsets(1) = 0
            do i = 1, column%nrows
                offsets(i+1) = offsets(i)
                if (keep(i)) offsets(i+1) = offsets(i) + column%offsets(i+1) - column%offsets(i)
            end do
            deallocate(chars)
            allocate(character(len=offsets(column%nrows + 1)) :: chars)
            do i = 1, column%nrows
                if (keep(i)) chars(offsets(i)+1:offsets(i+1)) = &
                    column%chars(column%offsets(i)+1:column%offsets(i+1))
            end do
            call move_alloc(offsets, column%offsets)
            call move_alloc(chars, column%chars)
        end if
        call column%set_valid(keep)
    end subroutine

end module

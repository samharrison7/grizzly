module join_mod
    !! Find which rows of two dataframes go together in a join.
    !!
    !! Each value in the right dataframe's key goes in a table, with the first row that has it.
    !! That row number is the value's code. Looking up a left row in the table then gives the
    !! code that it matches. With more than one key, pairs of codes become the values for
    !! another table. The left dataframe is often much larger, so it's never put in a table,
    !! and looking up its rows is easily shared between threads.
    use, intrinsic :: iso_fortran_env, only: int64
    use column_mod
    use codes_mod, only: to_integers, hash_integer, hash_string
    use parallel_mod, only: threads_for, block_start
    implicit none
    private

    public :: match_rows, key_t, JOIN_KINDS

    character(*), parameter :: JOIN_KINDS(5) = ['inner', 'left ', 'full ', 'semi ', 'anti ']

    type :: key_t
        !! A key column in each dataframe. They must have the same type
        type(column_t), pointer :: a => null(), b => null()
    end type

    integer(int64), parameter :: LOW32 = int(z'FFFFFFFF', int64)

  contains

    subroutine match_rows(keys, how, left, right, all_left, err)
        !! List the pairs of rows that have equal keys. They're in the order of the left rows,
        !! and those with the same left row are in the order of the right rows. A null key
        !! isn't equal to anything, but NaNs are equal to each other
        type(key_t), intent(in) :: keys(:)
        character(*), intent(in) :: how         !! One of JOIN_KINDS
        integer, allocatable, intent(out) :: left(:), right(:)
            !! Row numbers in each dataframe, or 0 if there isn't a match. right isn't allocated
            !! for semi and anti joins, as they only filter the left dataframe
        logical, intent(out) :: all_left
            !! The result has every left row once, in order. left isn't allocated
        character(:), allocatable, intent(inout) :: err
        integer, allocatable :: a(:), b(:), next_a(:), next_b(:)
            !! Codes for the rows of each dataframe, or 0 if there's a null or nothing matches
        integer(int64), allocatable :: va(:), vb(:)
        logical, allocatable :: ok_a(:), ok_b(:)
        logical :: unique       !! Do all of the right rows have different keys?
        integer :: k, nb

        nb = keys(1)%b%nrows
        call match_column(keys(1), a, b, unique)
        do k = 2, size(keys)
            call match_column(keys(k), next_a, next_b, unique)
            call pair_up(a, next_a, va, ok_a)
            call pair_up(b, next_b, vb, ok_b)
            deallocate(a, b)
            call match_integers(va, vb, ok_a, ok_b, a, b, unique)
        end do

        all_left = unique .and. how == 'left'
        if (all_left) then
            call move_alloc(a, right)
        else if (how == 'semi' .or. how == 'anti') then
            call keep_rows(a, how == 'semi', left)
        else if (unique .and. how == 'inner') then
            call keep_rows(a, .true., left, right)
        else
            call list_pairs(a, b, how, left, right, err)
        end if

      contains

        subroutine pair_up(codes, next, values, ok)
            !! A distinct integer for each pair of codes
            integer, intent(in) :: codes(:), next(:)
            integer(int64), allocatable, intent(out) :: values(:)
            logical, allocatable, intent(out) :: ok(:)
            integer :: i
            allocate(values(size(codes)), ok(size(codes)))
            !$omp parallel do num_threads(threads_for(size(codes)))
            do i = 1, size(codes)
                values(i) = codes(i) * int(nb + 1, int64) + next(i)
                ok(i) = codes(i) > 0 .and. next(i) > 0
            end do
            !$omp end parallel do
        end subroutine

    end subroutine

    subroutine match_column(key, a, b, unique)
        type(key_t), intent(in) :: key
        integer, allocatable, intent(out) :: a(:), b(:)
        logical, intent(out) :: unique
        integer(int64), allocatable, target :: tmp_a(:), tmp_b(:)
        integer(int64), pointer, contiguous :: va(:), vb(:)
        integer(int64), allocatable :: none(:)
        logical, allocatable :: ok_a(:), ok_b(:)

        if (key%a%null_count > 0) ok_a = key%a%valid_mask()
        if (key%b%null_count > 0) ok_b = key%b%valid_mask()
        if (key%a%dtype == DT_STRING) then
            allocate(none(0))
            call match_by_hash(none, none, ok_a, ok_b, a, b, unique, key)
            return
        end if
        if (allocated(key%a%i64)) then
            va => key%a%i64
            vb => key%b%i64
        else
            call to_integers(key%a, tmp_a)
            call to_integers(key%b, tmp_b)
            va => tmp_a
            vb => tmp_b
        end if
        call match_integers(va, vb, ok_a, ok_b, a, b, unique)
    end subroutine

    subroutine match_integers(va, vb, ok_a, ok_b, a, b, unique)
        !! If the right values are close enough together then they can be looked up directly,
        !! which is much faster than using a hash table
        integer(int64), contiguous, intent(in) :: va(:), vb(:)
        logical, allocatable, intent(in) :: ok_a(:), ok_b(:)        !! Only allocated if there are nulls
        integer, allocatable, intent(out) :: a(:), b(:)
        logical, intent(out) :: unique
        integer, allocatable :: table(:)
        integer(int64) :: lo, hi, first, last, slot
        integer :: i, k, nt, repeats

        lo = huge(lo)
        hi = -huge(hi)
        nt = threads_for(size(vb))
        !$omp parallel do reduction(min: lo) reduction(max: hi) num_threads(nt)
        do i = 1, size(vb)
            if (allocated(ok_b)) then
                if (.not. ok_b(i)) cycle
            end if
            lo = min(lo, vb(i))
            hi = max(hi, vb(i))
        end do
        !$omp end parallel do
        if (lo > hi) then       ! There aren't any
            lo = 0
            hi = 0
        end if
        if (lo < -huge(lo)/2 .or. hi > huge(hi)/2) then
            call match_by_hash(va, vb, ok_a, ok_b, a, b, unique)
            return
        else if (hi - lo > 8 * size(vb, kind=int64) + 100000) then
            call match_by_hash(va, vb, ok_a, ok_b, a, b, unique)
            return
        end if

        ! There's an empty slot at each end, for left values that are out of range. Each
        ! thread fills in its own part of the table
        allocate(table(-1:hi-lo+1), a(size(va)), b(size(vb)))
        repeats = 0
        !$omp parallel do private(i, slot, first, last) reduction(+: repeats) num_threads(nt)
        do k = 1, nt
            first = (hi - lo + 1) * (k - 1) / nt
            last = (hi - lo + 1) * k / nt - 1
            if (k == 1) table(-1) = 0
            if (k == nt) table(hi-lo+1) = 0
            table(first:last) = 0
            do i = 1, size(vb)
                if (allocated(ok_b)) then
                    if (.not. ok_b(i)) then
                        if (k == 1) b(i) = 0
                        cycle
                    end if
                end if
                slot = vb(i) - lo
                if (slot < first .or. slot > last) cycle
                if (table(slot) == 0) then
                    table(slot) = i
                else
                    repeats = repeats + 1
                end if
                b(i) = table(slot)
            end do
        end do
        !$omp end parallel do
        unique = repeats == 0

        !$omp parallel do num_threads(threads_for(size(va)))
        do i = 1, size(va)
            a(i) = table(min(max(va(i), lo - 1), hi + 1) - lo)
        end do
        !$omp end parallel do
        call forget_nulls(ok_a, a)
    end subroutine

    subroutine forget_nulls(ok, code)
        logical, allocatable, intent(in) :: ok(:)
        integer, intent(inout) :: code(:)
        integer :: i
        if (.not. allocated(ok)) return
        !$omp parallel do num_threads(threads_for(size(code)))
        do i = 1, size(code)
            code(i) = merge(code(i), 0, ok(i))
        end do
        !$omp end parallel do
    end subroutine

    subroutine match_by_hash(va, vb, ok_a, ok_b, a, b, unique, strings)
        !! The table is in parts, chosen by the hash, so that threads can fill in different ones
        integer(int64), contiguous, intent(in) :: va(:), vb(:)
        logical, allocatable, intent(in) :: ok_a(:), ok_b(:)
        integer, allocatable, intent(out) :: a(:), b(:)
        logical, intent(out) :: unique
        type(key_t), intent(in), optional :: strings        !! Use these instead of va and vb
        integer, parameter :: PART_ROWS = 8192, MAX_PARTS = 1024, BATCH = 128
        integer(int64), allocatable :: table(:,:)
            !! The value (or hash of a string) and row in each slot. The row is 0 if it's empty
        integer(int64), allocatable :: values(:)
        integer, allocatable :: rows(:), next(:,:), part_start(:)
            !! The right values and their rows in order of part, and where each part starts
        integer(int64) :: h, slot, start, mask
        integer :: i, k, m, p, na, nb, nparts, nt, repeats, total

        na = size(va)
        nb = size(vb)
        if (present(strings)) then
            na = strings%a%nrows
            nb = strings%b%nrows
        end if
        nt = threads_for(nb)
        nparts = 1
        do while (nparts < MAX_PARTS .and. nb / nparts > PART_ROWS)
            nparts = 2 * nparts
        end do

        ! Put the right rows in order of part, by counting how many there are from each block
        allocate(a(na), b(nb), values(nb), rows(nb), next(nparts, nt), part_start(nparts + 1))
        !$omp parallel do private(i, p) num_threads(nt)
        do k = 1, nt
            next(:, k) = 0
            do i = block_start(nb, nt, k), block_start(nb, nt, k + 1) - 1
                b(i) = 0
                if (allocated(ok_b)) then
                    if (.not. ok_b(i)) cycle
                end if
                p = part_of(hash_right(i))
                b(i) = p        ! Only until the rows have been moved
                next(p, k) = next(p, k) + 1
            end do
        end do
        !$omp end parallel do
        total = 1
        do p = 1, nparts
            part_start(p) = total
            do k = 1, nt
                m = next(p, k)
                next(p, k) = total
                total = total + m
            end do
        end do
        part_start(nparts + 1) = total
        !$omp parallel do private(i, p) num_threads(nt)
        do k = 1, nt
            do i = block_start(nb, nt, k), block_start(nb, nt, k + 1) - 1
                p = b(i)
                if (p == 0) cycle
                rows(next(p, k)) = i
                if (present(strings)) then
                    values(next(p, k)) = hash_right(i)
                else
                    values(next(p, k)) = vb(i)
                end if
                next(p, k) = next(p, k) + 1
            end do
        end do
        !$omp end parallel do
        mask = 15
        do while (mask < 2 * int(maxval(part_start(2:) - part_start(:nparts)), int64))
            mask = 2*mask + 1
        end do

        ! Each part of the table is small enough to stay in the cache while it's filled in
        allocate(table(2, 0:nparts*(mask+1)-1))
        repeats = 0
        !$omp parallel do schedule(static, 1) private(m, slot, start, h) reduction(+: repeats) num_threads(nt)
        do p = 1, nparts
            start = (p - 1) * (mask + 1)
            table(2, start:start+mask) = 0
            do m = part_start(p), part_start(p+1) - 1
                h = values(m)
                if (.not. present(strings)) h = hash_integer(h)
                slot = iand(h, mask)
                do while (table(2, start+slot) /= 0)
                    if (table(1, start+slot) == values(m)) then
                        if (.not. present(strings)) exit
                        if (same_text(strings%b, rows(m), strings%b, int(table(2, start+slot)))) exit
                    end if
                    slot = iand(slot + 1, mask)
                end do
                if (table(2, start+slot) == 0) then
                    table(1, start+slot) = values(m)
                    table(2, start+slot) = rows(m)
                else
                    repeats = repeats + 1
                end if
                b(rows(m)) = int(table(2, start+slot))
            end do
        end do
        !$omp end parallel do
        deallocate(values, rows)
        unique = repeats == 0

        !$omp parallel do num_threads(threads_for(na))
        do k = 1, (na + BATCH - 1) / BATCH
            call look_up(BATCH * (k - 1), min(BATCH, na - BATCH * (k - 1)))
        end do
        !$omp end parallel do

      contains

        subroutine look_up(skip, n)
            !! Find the codes of the n left rows after the first `skip`. The first loop doesn't
            !! have any branches that depend on the table, so the CPU can fetch many slots from
            !! memory at once. Otherwise it would wait for each one, as it can't predict which
            !! rows have a match
            integer, intent(in) :: skip, n
            integer(int64) :: values(BATCH), slots(BATCH), starts(BATCH), found(BATCH), rows(BATCH)
            integer(int64) :: h, slot
            integer :: i, m

            do m = 1, n
                if (present(strings)) then
                    h = string_hash(strings%a, skip + m)
                    values(m) = h
                else
                    values(m) = va(skip+m)
                    h = hash_integer(values(m))
                end if
                starts(m) = (part_of(h) - 1) * (mask + 1)
                slots(m) = iand(h, mask)
            end do
            do m = 1, n
                found(m) = table(1, starts(m)+slots(m))
                rows(m) = table(2, starts(m)+slots(m))
            end do
            do m = 1, n
                i = skip + m
                slot = slots(m)
                do while (rows(m) /= 0)
                    if (found(m) == values(m)) then
                        if (.not. present(strings)) exit
                        if (same_text(strings%a, i, strings%b, int(rows(m)))) exit
                    end if
                    slot = iand(slot + 1, mask)
                    found(m) = table(1, starts(m)+slot)
                    rows(m) = table(2, starts(m)+slot)
                end do
                a(i) = int(rows(m))
            end do
            if (.not. allocated(ok_a)) return
            do i = skip + 1, skip + n
                a(i) = merge(a(i), 0, ok_a(i))
            end do
        end subroutine

        pure integer(int64) function hash_right(i)
            integer, intent(in) :: i
            if (present(strings)) then
                hash_right = string_hash(strings%b, i)
            else
                hash_right = hash_integer(vb(i))
            end if
        end function

        pure integer function part_of(h)
            !! Mix up the hash again, as its lower bits decide the slot
            integer(int64), intent(in) :: h
            part_of = 1
            if (nparts == 1) return
            part_of = int(iand(shiftr(iand(ieor(h, shiftr(h, 32)), LOW32) * 1640531527_int64, 32), &
                               int(nparts - 1, int64))) + 1
        end function

    end subroutine

    pure integer(int64) function string_hash(column, i)
        type(column_t), intent(in) :: column
        integer, intent(in) :: i
        string_hash = hash_string(column%chars(column%offsets(i)+1:column%offsets(i+1)))
    end function

    pure logical function same_text(x, i, y, j)
        !! Is row i of x the same as row j of y, ignoring trailing blanks?
        type(column_t), intent(in) :: x, y
        integer, intent(in) :: i, j
        same_text = x%chars(x%offsets(i)+1:x%offsets(i+1)) == y%chars(y%offsets(j)+1:y%offsets(j+1))
    end function

    subroutine keep_rows(code, matched, rows, codes)
        !! List the rows that have a match, or the ones that don't. Also list their codes, if
        !! asked to
        integer, intent(in) :: code(:)
        logical, intent(in) :: matched
        integer, allocatable, intent(out) :: rows(:)
        integer, allocatable, intent(out), optional :: codes(:)
        integer, allocatable :: before(:)
        integer :: i, k, m, n, nt, last

        n = size(code)
        nt = threads_for(n)
        allocate(before(nt + 1))
        before(1) = 0
        !$omp parallel do private(i, m) num_threads(nt)
        do k = 1, nt
            m = 0
            do i = block_start(n, nt, k), block_start(n, nt, k + 1) - 1
                m = m + merge(1, 0, (code(i) > 0) .eqv. matched)
            end do
            before(k+1) = m
        end do
        !$omp end parallel do
        do k = 1, nt
            before(k+1) = before(k+1) + before(k)
        end do
        ! Write every row number but only move on if it's wanted, as in take_rows
        allocate(rows(before(nt + 1)))
        if (present(codes)) allocate(codes(before(nt + 1)))
        !$omp parallel do private(i, m, last) num_threads(nt)
        do k = 1, nt
            m = before(k) + 1
            last = before(k+1)
            do i = block_start(n, nt, k), block_start(n, nt, k + 1) - 1
                if (m > last) exit
                rows(m) = i
                if (present(codes)) codes(m) = code(i)
                m = m + merge(1, 0, (code(i) > 0) .eqv. matched)
            end do
        end do
        !$omp end parallel do
    end subroutine

    subroutine list_pairs(a, b, how, left, right, err)
        !! For when a left row could match several right rows, and for full joins
        integer, intent(in) :: a(:), b(:)       !! Codes
        character(*), intent(in) :: how
        integer, allocatable, intent(out) :: left(:), right(:)
        character(:), allocatable, intent(inout) :: err
        integer, allocatable :: start(:), rows(:)
        logical, allocatable :: used(:)
        integer(int64), allocatable :: before(:)        ! Pairs before each block of left rows
        integer(int64) :: n, nextra
        integer :: i, j, k, m, na, nb, nt
        logical :: keep_all

        na = size(a)
        nb = size(b)
        keep_all = how /= 'inner'
        ! List the right rows with each code. Those with code c are start(c) to start(c+1)-1
        ! in `rows`. Code 0 doesn't have any, as nothing can match a null
        allocate(start(0:nb+2), source=0)
        do i = 1, nb
            if (b(i) > 0) start(b(i)+2) = start(b(i)+2) + 1
        end do
        start(0:1) = 1
        do k = 2, nb + 2
            start(k) = start(k) + start(k-1)
        end do
        allocate(rows(start(nb+2) - 1))
        do i = 1, nb
            if (b(i) == 0) cycle
            rows(start(b(i)+1)) = i
            start(b(i)+1) = start(b(i)+1) + 1
        end do

        nt = threads_for(na)
        allocate(before(nt + 1))
        before(1) = 0
        !$omp parallel do private(i, m, n) num_threads(nt)
        do k = 1, nt
            n = 0
            do i = block_start(na, nt, k), block_start(na, nt, k + 1) - 1
                m = start(a(i)+1) - start(a(i))
                if (keep_all) m = max(m, 1)
                n = n + m
            end do
            before(k+1) = n
        end do
        !$omp end parallel do
        do k = 1, nt
            before(k+1) = before(k+1) + before(k)
        end do

        ! A full join ends with the right rows that didn't match
        nextra = 0
        if (how == 'full') then
            allocate(used(0:nb), source=.false.)
            do i = 1, na
                used(a(i)) = .true.
            end do
            used(0) = .false.
            do i = 1, nb
                if (.not. used(b(i))) nextra = nextra + 1
            end do
        end if
        n = before(nt+1)
        if (n + nextra > huge(1) - 1) then
            err = 'the result has too many rows for a dataframe, as many rows have the same keys'
            return
        end if

        allocate(left(n + nextra), right(n + nextra))
        !$omp parallel do private(i, j, m) num_threads(nt)
        do k = 1, nt
            m = int(before(k))
            do i = block_start(na, nt, k), block_start(na, nt, k + 1) - 1
                do j = start(a(i)), start(a(i)+1) - 1
                    m = m + 1
                    left(m) = i
                    right(m) = rows(j)
                end do
                if (keep_all .and. start(a(i)) == start(a(i)+1)) then
                    m = m + 1
                    left(m) = i
                    right(m) = 0
                end if
            end do
        end do
        !$omp end parallel do
        if (nextra == 0) return
        m = int(n)
        do i = 1, nb
            if (used(b(i))) cycle
            m = m + 1
            left(m) = 0
            right(m) = i
        end do
    end subroutine

end module

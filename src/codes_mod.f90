module codes_mod
    !! Number the distinct values in a column, so that grouping and sorting can work with small
    !! integers whatever type the column is.
    !!
    !! With several threads, each numbers the values in its own block of rows, and then
    !! merge_codes combines them. That's no use if most values are different, so then the rows
    !! are divided up by a hash of their value instead. Equal values are always in the same
    !! part, so threads can number different parts without needing to combine anything.
    !!
    !! The numbers are in no particular order, and can depend on how many threads there are.
    use, intrinsic :: iso_fortran_env, only: int8, int32, int64, real64
    use column_mod
    use parallel_mod, only: threads_for, block_start
    implicit none
    private

    public :: plan_t, divide_by_hash, few_values, number_integers, number_strings
    public :: to_integers, hash_integer, hash_string

    type :: plan_t
        !! Which group each row is in, and how the rows are divided into pieces that can be worked
        !! on separately. Piece p is start(p) to start(p+1)-1, which are positions in `group` and
        !! in `rows`. If `rows` isn't allocated then the rows are in their original order, so
        !! positions are row numbers. There are two ways to divide them:
        !!
        !! * If there are few groups, a piece is a block of consecutive rows. Each piece gets
        !!   its own result for every group, and these are then combined in order. The number of
        !!   blocks must not depend on the number of threads, as the order that reals are added
        !!   in affects how they round.
        !! * Otherwise, a piece is all of the rows in some of the groups, in order. Pieces don't
        !!   share any groups so they can all write to the same results, and these are the same
        !!   however the groups are divided up.
        integer :: npieces = 1
        integer :: nthreads = 1
        integer :: nresults = 1             !! npieces if each has its own results, or 1
        integer :: ngroups = 0              !! Some of these might be empty
        integer, allocatable :: start(:)
        integer, allocatable :: rows(:)
        integer, allocatable :: group(:)    !! From 1 in each piece. Not allocated if there's only one group
        integer, allocatable :: base(:)     !! Add this to a piece's group numbers to get those of the plan
        integer, allocatable :: first(:)    !! The first row of each group. Not needed once there's an order
        integer, allocatable :: order(:)    !! The groups that aren't empty, in the order that they first appear
        integer, allocatable :: key_rows(:) !! The first row of each group in `order`
    end type

    integer(int64), parameter :: LOW32 = int(z'FFFFFFFF', int64)
    integer(int64), parameter :: BLANKS = int(z'2020202020202020', int64)
    integer, parameter :: SAMPLE = 8192    !! Rows to look at to see how varied they are
    integer, parameter :: SHORT = 16
        !! Strings that are no longer than this are compared as a pair of integers

  contains

    subroutine number_integers(values, valid, code, first)
        integer(int64), intent(in) :: values(:)
        logical, allocatable, intent(in) :: valid(:)        !! Unallocated if there are no nulls
        integer, allocatable, intent(out) :: code(:)
        integer, allocatable, intent(out) :: first(:)       !! A row that has each code
        integer, allocatable :: ncodes(:), rows(:)
        integer :: k, n, nblocks, a, z

        n = size(values)
        nblocks = threads_for(n)
        if (nblocks > 1) then
            if (.not. few_values(n, values=values)) then
                call number_by_hash(n, valid, code, first, values=values)
                return
            end if
        end if
        allocate(code(n), rows(n), ncodes(nblocks))
        !$omp parallel do private(a, z) num_threads(nblocks)
        do k = 1, nblocks
            a = block_start(n, nblocks, k)
            z = block_start(n, nblocks, k + 1) - 1
            if (allocated(valid)) then
                call integer_codes(values(a:z), code(a:z), rows(a:z), ncodes(k), valid(a:z))
            else
                call integer_codes(values(a:z), code(a:z), rows(a:z), ncodes(k))
            end if
        end do
        !$omp end parallel do
        call merge_codes(code, rows, ncodes, first, valid, values=values)
    end subroutine

    subroutine number_strings(column, code, first)
        type(column_t), intent(in) :: column
        integer, allocatable, intent(out) :: code(:), first(:)      !! As above
        integer, allocatable :: ncodes(:), rows(:)
        logical, allocatable :: unused(:)
        integer :: k, n, nblocks, a, z

        n = column%nrows
        nblocks = threads_for(n)
        if (nblocks > 1) then
            if (.not. few_values(n, column=column)) then
                call number_by_hash(n, unused, code, first, column=column)
                return
            end if
        end if
        allocate(code(n), rows(n), ncodes(nblocks))
        !$omp parallel do private(a, z) num_threads(nblocks)
        do k = 1, nblocks
            a = block_start(n, nblocks, k)
            z = block_start(n, nblocks, k + 1) - 1
            call string_codes(column, a - 1, code(a:z), rows(a:z), ncodes(k))
        end do
        !$omp end parallel do
        call merge_codes(code, rows, ncodes, first, unused, column=column)
    end subroutine

    logical function few_values(n, values, column) result(few)
        !! Estimate whether there are few enough distinct values that it's worth numbering them
        !! separately in each thread's block of rows, with tables that fit in the cache. The answer must not depend on how many threads
        !! there are, as it affects how a plan divides up the rows
        integer, intent(in) :: n
        integer(int64), intent(in), optional :: values(:)
        type(column_t), intent(in), optional :: column
            !! Either integer values or a column of strings
        integer, allocatable :: code(:), rows(:)
        integer(int64), allocatable :: some(:)
        integer, allocatable :: chosen(:)
        type(column_t) :: strings
        real(real64) :: lo, hi, mid
        integer :: i, m, found

        m = min(n, SAMPLE)
        allocate(code(m), rows(m), chosen(m))
        do i = 1, m
            chosen(i) = block_start(n, m, i)
        end do
        if (present(values)) then
            some = values(chosen)
            call integer_codes(some, code, rows, found)
        else
            call column%take(chosen, strings)
            call string_codes(strings, 0, code, rows, found)
        end if
        ! If all of d values are equally likely, then m rows should have d*(1 - exp(-m/d)) of them
        few = found < m / 8
        if (few .or. found == m) return
        lo = found
        hi = 1e12_real64
        do i = 1, 60
            mid = sqrt(lo * hi)
            if (mid * (1 - exp(-m / mid)) < found) then
                lo = mid
            else
                hi = mid
            end if
        end do
        few = lo < min(n / 64, 16384)
    end function

    subroutine merge_codes(code, rows, ncodes, first, valid, values, column)
        !! Turn codes that were numbered separately in each block into codes for all of the
        !! rows. Each block's distinct values are entries here
        integer, intent(inout) :: code(:)
        integer, intent(in) :: rows(:)
            !! The first row with each code, counting from 1 at the start of each block. These
            !! are in the first ncodes(k) elements of the block
        integer, intent(in) :: ncodes(:)
        integer, allocatable, intent(out) :: first(:)
        logical, allocatable, intent(in) :: valid(:)        !! Not used for strings
        integer(int64), intent(in), optional :: values(:)
        type(column_t), intent(in), optional :: column
            !! Either integer values or a column of strings
        integer, allocatable :: row(:), number(:), rows2(:), base(:)
        logical, allocatable :: entry_valid(:)
        type(column_t) :: entries
        integer :: i, k, n, nt, a, total

        n = size(code)
        nt = size(ncodes)
        if (nt == 1) then
            first = rows(:ncodes(1))
            return
        end if

        allocate(base(nt + 1))      ! Entries before each block
        base(1) = 0
        do k = 1, nt
            base(k+1) = base(k) + ncodes(k)
        end do
        allocate(row(base(nt+1)))
        do k = 1, nt
            a = block_start(n, nt, k)
            row(base(k)+1:base(k+1)) = a - 1 + rows(a:a+ncodes(k)-1)
        end do

        ! Number the entries themselves in the same way
        if (allocated(valid)) entry_valid = valid(row)
        if (present(column)) call column%take(row, entries)
        if (threads_for(size(row)) > 1) then
            if (present(values)) then
                call number_by_hash(size(row), entry_valid, number, rows2, values=values(row))
            else
                call number_by_hash(size(row), entry_valid, number, rows2, column=entries)
            end if
            first = row(rows2)
        else
            allocate(number(size(row)), rows2(size(row)))
            if (present(column)) then
                call string_codes(entries, 0, number, rows2, total)
            else if (allocated(valid)) then
                call integer_codes(values(row), number, rows2, total, entry_valid)
            else
                call integer_codes(values(row), number, rows2, total)
            end if
            first = row(rows2(:total))
        end if
        !$omp parallel do private(i) num_threads(nt)
        do k = 1, nt
            do i = block_start(n, nt, k), block_start(n, nt, k + 1) - 1
                code(i) = number(base(k) + code(i))
            end do
        end do
        !$omp end parallel do
    end subroutine

    subroutine number_by_hash(n, valid, code, first, values, column)
        integer, intent(in) :: n
        logical, allocatable, intent(in) :: valid(:)
        integer, allocatable, intent(out) :: code(:), first(:)
        integer(int64), intent(in), optional :: values(:)
        type(column_t), intent(in), optional :: column
        type(plan_t) :: plan
        integer :: k, p

        call divide_by_hash(n, valid, plan, values, column)
        allocate(code(n))
        !$omp parallel do schedule(static, 1) private(k) num_threads(plan%nthreads)
        do p = 1, plan%npieces
            do k = plan%start(p), plan%start(p+1) - 1
                code(plan%rows(k)) = plan%base(p) + plan%group(k)
            end do
        end do
        !$omp end parallel do
        call move_alloc(plan%first, first)
    end subroutine

    subroutine divide_by_hash(n, valid, plan, values, column)
        !! Divide n rows into pieces by the hash of their value, and number the values in each
        !! piece. They're small enough for the hash tables to fit in the cache
        integer, intent(in) :: n
        logical, allocatable, intent(in) :: valid(:)
        type(plan_t), intent(out) :: plan
        integer(int64), intent(in), optional :: values(:)
        type(column_t), intent(in), optional :: column
            !! Either integer values or a column of strings
        integer, parameter :: PIECE_ROWS = 16384, MAX_PIECES = 512
        integer(int64), allocatable :: hash(:)          ! For each row, if the strings are long
        integer(int64), allocatable :: key(:), key2(:)
            ! What to compare, in order of piece: the integers, both words of short strings or the
            ! hash of longer ones
        integer(int64) :: words(2)
        logical :: is_short, has_null
        integer, allocatable :: next(:,:), first(:)
        integer(int64) :: h
        integer :: i, k, m, nt, p, null_piece, total

        nt = threads_for(n)
        plan%nthreads = nt
        plan%npieces = 1
        do while (plan%npieces < MAX_PIECES .and. n / plan%npieces > PIECE_ROWS)
            plan%npieces = 2 * plan%npieces
        end do
        null_piece = 0
        has_null = allocated(valid)
        if (present(column)) has_null = column%null_count > 0
        if (has_null) then              ! Nulls have a piece to themselves
            plan%npieces = plan%npieces + 1
            null_piece = plan%npieces
        end if
        is_short = .false.
        if (present(column)) is_short = all_short(column)
        if (is_short) then
            allocate(key2(n))
        else if (present(column)) then
            allocate(hash(n))
        end if
        allocate(key(n), plan%rows(n), plan%group(n), first(n))
        allocate(next(plan%npieces, nt), plan%start(plan%npieces + 1), plan%base(plan%npieces + 1))
        !$omp parallel do private(i, p, h, words) num_threads(nt)
        do k = 1, nt
            next(:, k) = 0
            do i = block_start(n, nt, k), block_start(n, nt, k + 1) - 1
                if (present(values)) then
                    h = hash_integer(values(i))
                else if (is_short) then
                    words = words_of(column, i)
                    h = hash_words(words(1), words(2))
                else
                    h = hash_string(column%chars(column%offsets(i)+1:column%offsets(i+1)))
                    hash(i) = h
                end if
                p = piece(h, i)
                plan%group(i) = p       ! Only until the rows have been moved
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
        !$omp parallel do private(i, p, words) num_threads(nt)
        do k = 1, nt
            do i = block_start(n, nt, k), block_start(n, nt, k + 1) - 1
                p = plan%group(i)
                if (present(values)) then
                    key(next(p, k)) = values(i)
                else if (is_short) then
                    words = words_of(column, i)
                    key(next(p, k)) = words(1)
                    key2(next(p, k)) = words(2)
                else
                    key(next(p, k)) = hash(i)
                end if
                plan%rows(next(p, k)) = i
                next(p, k) = next(p, k) + 1
            end do
        end do
        !$omp end parallel do
        if (allocated(hash)) deallocate(hash)

        plan%base(1) = 0
        !$omp parallel do schedule(static, 1) private(k, m) num_threads(nt)
        do p = 1, plan%npieces
            k = plan%start(p)
            m = plan%start(p+1) - 1
            if (p == null_piece) then
                plan%group(k:m) = 1
                if (m >= k) first(k) = plan%rows(k)
                plan%base(p+1) = merge(1, 0, m >= k)
            else if (is_short) then
                call number_short_piece(key(k:m), key2(k:m), plan%rows(k:m), plan%group(k:m), first(k:m), plan%base(p+1))
            else
                call number_piece(key(k:m), plan%rows(k:m), plan%group(k:m), first(k:m), plan%base(p+1))
            end if
        end do
        !$omp end parallel do
        do p = 1, plan%npieces
            plan%base(p+1) = plan%base(p+1) + plan%base(p)
        end do
        plan%ngroups = plan%base(plan%npieces + 1)
        allocate(plan%first(plan%ngroups))
        !$omp parallel do schedule(static, 1) private(k, m) num_threads(nt)
        do p = 1, plan%npieces
            k = plan%start(p)
            m = plan%base(p+1) - plan%base(p)
            plan%first(plan%base(p)+1:plan%base(p+1)) = first(k:k+m-1)
        end do
        !$omp end parallel do

      contains

        pure integer function piece(h, i)
            !! Mix up the hash again. Hash tables use its lower bits, and if this fixed any of
            !! those then most of a large table would never be used
            integer(int64), intent(in) :: h
            integer, intent(in) :: i
            integer :: n
            n = plan%npieces
            if (null_piece > 0) n = n - 1
            piece = int(iand(shiftr(iand(ieor(h, shiftr(h, 32)), LOW32) * 1640531527_int64, 32), &
                             int(n - 1, int64))) + 1
            if (null_piece > 0) then
                if (present(column)) then
                    if (.not. column%is_valid(i)) piece = null_piece
                else if (.not. valid(i)) then
                    piece = null_piece
                end if
            end if
        end function

        subroutine number_piece(key, row, group, first, ngroups)
            !! Number the values from 1, in the order that they appear
            integer(int64), contiguous, intent(in) :: key(:)
            integer, contiguous, intent(in) :: row(:)
            integer, contiguous, intent(inout) :: group(:), first(:)
            integer, intent(out) :: ngroups
            integer(int64), allocatable :: table(:,:)       ! The value and number in each slot
            integer(int64) :: mask, slot
            integer :: i

            ngroups = 0
            mask = 63
            do while (mask < 2*size(key, kind=int64))
                mask = 2*mask + 1
            end do
            allocate(table(2, 0:mask))
            table(2, :) = 0
            do i = 1, size(key)
                slot = key(i)
                if (present(values)) slot = hash_integer(key(i))
                slot = iand(slot, mask)
                do while (table(2, slot) /= 0)
                    if (table(1, slot) == key(i)) then
                        if (present(values)) exit
                        if (same_string(column, row(i), first(table(2, slot)))) exit
                    end if
                    slot = iand(slot + 1, mask)
                end do
                if (table(2, slot) == 0) then
                    ngroups = ngroups + 1
                    first(ngroups) = row(i)
                    table(1, slot) = key(i)
                    table(2, slot) = ngroups
                end if
                group(i) = int(table(2, slot))
            end do
        end subroutine

        subroutine number_short_piece(key, key2, row, group, first, ngroups)
            !! The same for short strings
            integer(int64), contiguous, intent(in) :: key(:), key2(:)
            integer, contiguous, intent(in) :: row(:)
            integer, contiguous, intent(inout) :: group(:), first(:)
            integer, intent(out) :: ngroups
            integer(int64), allocatable :: table(:,:)
            integer(int64) :: mask, slot
            integer :: i

            ngroups = 0
            mask = 63
            do while (mask < 2*size(key, kind=int64))
                mask = 2*mask + 1
            end do
            allocate(table(3, 0:mask))
            table(3, :) = 0
            do i = 1, size(key)
                slot = iand(hash_words(key(i), key2(i)), mask)
                do while (table(3, slot) /= 0)
                    if (table(1, slot) == key(i) .and. table(2, slot) == key2(i)) exit
                    slot = iand(slot + 1, mask)
                end do
                if (table(3, slot) == 0) then
                    ngroups = ngroups + 1
                    first(ngroups) = row(i)
                    table(:, slot) = [key(i), key2(i), int(ngroups, int64)]
                end if
                group(i) = int(table(3, slot))
            end do
        end subroutine

    end subroutine

    pure logical function same_string(column, i, j)
        !! Do rows i and j have the same string, ignoring trailing blanks?
        type(column_t), intent(in) :: column
        integer, intent(in) :: i, j
        same_string = column%chars(column%offsets(i)+1:column%offsets(i+1)) == &
                      column%chars(column%offsets(j)+1:column%offsets(j+1))
    end function

    subroutine integer_codes(values, code, first, ncodes, valid)
        !! Number the distinct values from 1, in the order that they appear
        integer(int64), intent(in) :: values(:)
        integer, intent(inout) :: code(:)
        integer, intent(inout) :: first(:)
            !! The first row with each code. Only the first ncodes elements are used
        integer, intent(out) :: ncodes
        logical, intent(in), optional :: valid(:)
        integer(int64), allocatable :: table_value(:)
        integer, allocatable :: table(:)
        integer(int64) :: lo, hi, slot, mask
        integer :: i, null_code

        ncodes = 0
        null_code = 0
        if (size(values) == 0) return

        ! If the values are close together, look them up directly
        lo = minval(values)
        hi = maxval(values)
        if (lo > -huge(lo)/2 .and. hi < huge(hi)/2) then
            if (hi - lo <= 2*size(values, kind=int64) + 1024) then
                allocate(table(0:hi-lo), source=0)
                do i = 1, size(values)
                    if (is_null(i)) cycle
                    slot = values(i) - lo
                    if (table(slot) == 0) then
                        ncodes = ncodes + 1
                        table(slot) = ncodes
                        first(ncodes) = i
                    end if
                    code(i) = table(slot)
                end do
                return
            end if
        end if

        ! Otherwise use a hash table, moving to the next slot if one is taken
        mask = 1023
        allocate(table(0:mask), source=0)
        allocate(table_value(0:mask))
        do i = 1, size(values)
            if (is_null(i)) cycle
            slot = iand(hash_integer(values(i)), mask)
            do while (table(slot) /= 0)
                if (table_value(slot) == values(i)) exit
                slot = iand(slot + 1, mask)
            end do
            if (table(slot) == 0) then
                ncodes = ncodes + 1
                table(slot) = ncodes
                table_value(slot) = values(i)
                first(ncodes) = i
                code(i) = ncodes
                if (2*int(ncodes, int64) > mask) call grow()
            else
                code(i) = table(slot)
            end if
        end do

      contains

        logical function is_null(i)
            !! Also gives nulls their code
            integer, intent(in) :: i
            is_null = .false.
            if (.not. present(valid)) return
            if (valid(i)) return
            is_null = .true.
            if (null_code == 0) then
                ncodes = ncodes + 1
                null_code = ncodes
                first(ncodes) = i
            end if
            code(i) = null_code
        end function

        subroutine grow()
            integer(int64), allocatable :: old_value(:)
            integer, allocatable :: old(:)
            integer(int64) :: j, s
            call move_alloc(table, old)
            call move_alloc(table_value, old_value)
            mask = 4*(mask + 1) - 1
            allocate(table(0:mask), source=0)
            allocate(table_value(0:mask))
            do j = 0, size(old, kind=int64) - 1
                if (old(j) == 0) cycle
                s = iand(hash_integer(old_value(j)), mask)
                do while (table(s) /= 0)
                    s = iand(s + 1, mask)
                end do
                table(s) = old(j)
                table_value(s) = old_value(j)
            end do
        end subroutine

    end subroutine

    subroutine string_codes(column, skip, code, first, ncodes)
        !! Number the distinct strings from 1, in the order that they appear, for the
        !! size(code) rows that come after the first `skip`. As when comparing strings,
        !! trailing blanks are ignored
        type(column_t), intent(in) :: column
        integer, intent(in) :: skip
        integer, contiguous, intent(inout) :: code(:)
        integer, contiguous, intent(inout) :: first(:)
            !! As above, and also not counting the rows that were skipped
        integer, intent(out) :: ncodes
        integer(int64), allocatable :: table_hash(:)
        integer, allocatable :: table(:), table_row(:)
        integer(int64) :: slot, mask, hash
        integer :: i, row, null_code

        if (longest(column, skip + 1, skip + size(code)) <= SHORT) then
            call short_string_codes(column, skip, code, first, ncodes)
            return
        end if
        ncodes = 0
        null_code = 0
        mask = 1023
        allocate(table(0:mask), source=0)
        allocate(table_row(0:mask), table_hash(0:mask))
        do i = 1, size(code)
            row = skip + i
            if (column%null_count > 0) then
                if (.not. column%is_valid(row)) then
                    if (null_code == 0) then
                        ncodes = ncodes + 1
                        null_code = ncodes
                        first(ncodes) = i
                    end if
                    code(i) = null_code
                    cycle
                end if
            end if
            hash = hash_string(column%chars(column%offsets(row)+1:column%offsets(row+1)))
            slot = iand(hash, mask)
            do while (table(slot) /= 0)
                if (table_hash(slot) == hash) then
                    if (same_string(column, row, table_row(slot))) exit
                end if
                slot = iand(slot + 1, mask)
            end do
            if (table(slot) == 0) then
                ncodes = ncodes + 1
                table(slot) = ncodes
                table_row(slot) = row
                first(ncodes) = i
                table_hash(slot) = hash
                code(i) = ncodes
                if (2*int(ncodes, int64) > mask) call grow()
            else
                code(i) = table(slot)
            end if
        end do

      contains

        subroutine grow()
            integer(int64), allocatable :: old_hash(:)
            integer, allocatable :: old(:), old_row(:)
            integer(int64) :: j, s
            call move_alloc(table, old)
            call move_alloc(table_row, old_row)
            call move_alloc(table_hash, old_hash)
            mask = 4*(mask + 1) - 1
            allocate(table(0:mask), source=0)
            allocate(table_row(0:mask), table_hash(0:mask))
            do j = 0, size(old, kind=int64) - 1
                if (old(j) == 0) cycle
                s = iand(old_hash(j), mask)
                do while (table(s) /= 0)
                    s = iand(s + 1, mask)
                end do
                table(s) = old(j)
                table_row(s) = old_row(j)
                table_hash(s) = old_hash(j)
            end do
        end subroutine

    end subroutine

    subroutine to_integers(column, values)
        !! Integers in the same order as the values of a column that isn't strings, with
        !! equal values giving equal integers
        type(column_t), intent(in) :: column
        integer(int64), allocatable, intent(out) :: values(:)
        integer :: i, nt

        nt = threads_for(column%nrows)
        allocate(values(column%nrows))
        select case (column%dtype)
        case (DT_INT32, DT_DATE)
            !$omp parallel do num_threads(nt)
            do i = 1, column%nrows
                values(i) = column%i32(i)
            end do
            !$omp end parallel do
        case (DT_INT64, DT_DATETIME, DT_DURATION)
            !$omp parallel do num_threads(nt)
            do i = 1, column%nrows
                values(i) = column%i64(i)
            end do
            !$omp end parallel do
        case (DT_LOGICAL)
            values = merge(1_int64, 0_int64, column%bool)
        case (DT_REAL32)
            !$omp parallel do num_threads(nt)
            do i = 1, column%nrows
                values(i) = real_to_integer(real(column%r32(i), real64))
            end do
            !$omp end parallel do
        case (DT_REAL64)
            !$omp parallel do num_threads(nt)
            do i = 1, column%nrows
                values(i) = real_to_integer(column%r64(i))
            end do
            !$omp end parallel do
        end select
    end subroutine

    elemental integer(int64) function real_to_integer(x) result(k)
        !! The bits of a real sort like an integer, if those of negative numbers are flipped
        real(real64), intent(in) :: x
        if (x /= x) then
            k = huge(k)
        else if (x == 0) then
            k = 0                   ! So that -0 equals 0
        else
            k = transfer(x, k)
            if (k < 0) k = ieor(k, huge(k))
        end if
    end function

    subroutine short_string_codes(column, skip, code, first, ncodes)
        !! The part of string_codes for when none are longer than SHORT. They're all in the table
        !! itself, so there's no need to look anywhere else to compare them
        type(column_t), intent(in) :: column
        integer, intent(in) :: skip
        integer, contiguous, intent(inout) :: code(:), first(:)
        integer, intent(out) :: ncodes
        integer(int64), allocatable :: table(:,:)       ! Both words and the code in each slot
        integer(int64) :: words(2), slot, mask
        integer :: i, null_code

        ncodes = 0
        null_code = 0
        mask = 1023             ! With fewer slots, more are taken, which the CPU can't predict
        allocate(table(3, 0:mask), source=0_int64)
        do i = 1, size(code)
            if (column%null_count > 0) then
                if (.not. column%is_valid(skip + i)) then
                    if (null_code == 0) then
                        ncodes = ncodes + 1
                        null_code = ncodes
                        first(ncodes) = i
                    end if
                    code(i) = null_code
                    cycle
                end if
            end if
            words = words_of(column, skip + i)
            slot = iand(hash_words(words(1), words(2)), mask)
            do while (table(3, slot) /= 0)
                if (table(1, slot) == words(1) .and. table(2, slot) == words(2)) exit
                slot = iand(slot + 1, mask)
            end do
            if (table(3, slot) == 0) then
                ncodes = ncodes + 1
                table(:, slot) = [words, int(ncodes, int64)]
                first(ncodes) = i
                code(i) = ncodes
                if (2*int(ncodes, int64) > mask) call grow()
            else
                code(i) = int(table(3, slot))
            end if
        end do

      contains

        subroutine grow()
            integer(int64), allocatable :: old(:,:)
            integer(int64) :: j, s
            call move_alloc(table, old)
            mask = 4*(mask + 1) - 1
            allocate(table(3, 0:mask), source=0_int64)
            do j = 0, size(old, 2, int64) - 1
                if (old(3, j+lbound(old, 2)) == 0) cycle
                s = iand(hash_words(old(1, j+lbound(old, 2)), old(2, j+lbound(old, 2))), mask)
                do while (table(3, s) /= 0)
                    s = iand(s + 1, mask)
                end do
                table(:, s) = old(:, j+lbound(old, 2))
            end do
        end subroutine

    end subroutine

    pure integer(int64) function longest(column, a, z)
        !! The length of the longest string in rows a to z
        type(column_t), intent(in) :: column
        integer, intent(in) :: a, z
        integer :: i
        longest = 0
        do i = a, z
            longest = max(longest, column%offsets(i+1) - column%offsets(i))
        end do
    end function

    logical function all_short(column)
        type(column_t), intent(in) :: column
        integer :: k, nt
        nt = threads_for(column%nrows)
        all_short = .true.
        !$omp parallel do reduction(.and.: all_short) num_threads(nt)
        do k = 1, nt
            all_short = all_short .and. longest(column, block_start(column%nrows, nt, k), &
                                                block_start(column%nrows, nt, k + 1) - 1) <= SHORT
        end do
        !$omp end parallel do
    end function

    pure function words_of(column, i) result(words)
        !! A string that isn't longer than SHORT as two integers. As when comparing strings,
        !! trailing blanks make no difference
        type(column_t), intent(in) :: column
        integer, intent(in) :: i
        integer(int64) :: words(2), skip
        integer :: n
        skip = column%offsets(i)
        n = int(column%offsets(i+1) - skip)
        words(1) = word(column%chars, skip, min(n, 8))
        words(2) = BLANKS
        if (n > 8) words(2) = word(column%chars, skip + 8, n - 8)
    end function

    pure integer(int64) function hash_words(a, b)
        integer(int64), intent(in) :: a, b
        ! Just mixing a with b before hashing gives lots of IDs like id0000079169 the same value
        hash_words = hash_integer(ieor(a, ishftc(hash_integer(b), 23)))
    end function

    pure integer(int64) function word(chars, skip, n)
        !! Up to 8 characters after the first `skip`, padded with blanks, as an integer
        character(*), intent(in) :: chars
        integer(int64), intent(in) :: skip
        integer, intent(in) :: n
        logical, parameter :: LITTLE_ENDIAN = transfer(1_int32, 1_int8) == 1_int8
        character(8) :: text
        integer(int64) :: used
        if (LITTLE_ENDIAN .and. skip + 8 <= len(chars, int64)) then
            ! Read all 8 and then blank out the rest, as that's faster than copying the right number
            word = transfer(chars(skip+1:skip+8), word)
            if (n >= 8) return
            used = shiftl(1_int64, 8*n) - 1
            word = ior(iand(word, used), iand(BLANKS, not(used)))
        else
            text = chars(skip+1:skip+min(n, 8))
            word = transfer(text, word)
        end if
    end function

    ! Both hashes multiply 32 bits at a time, so that nothing can overflow

    pure integer(int64) function hash_integer(x) result(h)
        integer(int64), intent(in) :: x
        h = ieor(iand(x, LOW32) * 1640531527_int64, shiftr(x, 32) * 2027808485_int64)
        h = ieor(h, shiftr(h, 29))
    end function

    pure integer(int64) function hash_string(s) result(h)
        !! Mixes in 8 characters at a time. Trailing blanks make no difference
        character(*), intent(in) :: s
        integer(int64) :: i, n
        n = len_trim(s, int64)
        h = 0
        do i = 0, n - 1, 8
            h = hash_integer(ieor(ishftc(h, 23), word(s, i, int(min(n - i, 8_int64)))))
        end do
    end function

end module

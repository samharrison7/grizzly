module order_mod
    !! Put rows in order, and find which rows have equal keys. Sorting and grouping are
    !! both built on turning key columns into integers.
    use, intrinsic :: iso_fortran_env, only: int32, int64, real64
    use column_mod
    use parallel_mod, only: threads_for, block_start
    implicit none
    private

    public :: sort_rows, group_rows, select_kth

    integer(int64), parameter :: LOW32 = int(z'FFFFFFFF', int64)
    integer, parameter :: SAMPLE = 32768    !! Rows to look at to see how varied they are
    integer, parameter :: HASH_THREADS = 3  !! number_by_hash is slower with fewer than this

  contains

    ! ---- Sorting ----

    function sort_rows(columns, keys, descending) result(rows)
        !! Row numbers in sorted order. The first key matters most. Rows with equal keys
        !! stay in their original order, and nulls are last whichever way the sort goes.
        !! NaN is larger than any other number
        type(column_t), intent(in) :: columns(:)
        integer, intent(in) :: keys(:)
        logical, intent(in) :: descending(:)
        integer, allocatable :: rows(:)
        integer(int64), allocatable :: values(:), key(:)
        integer :: i, k, n, nt

        n = columns(keys(1))%nrows
        nt = threads_for(n)
        allocate(rows(n), key(n))
        !$omp parallel do num_threads(nt)
        do i = 1, n
            rows(i) = i
        end do
        !$omp end parallel do
        ! The sort is stable, so sort by the least important key first
        do k = size(keys), 1, -1
            call sort_values(columns(keys(k)), values)
            !$omp parallel do num_threads(nt)
            do i = 1, n
                key(i) = values(rows(i))
                if (descending(k)) key(i) = not(key(i))
            end do
            !$omp end parallel do
            call radix_sort(key, rows)
            if (columns(keys(k))%null_count > 0) call nulls_last(columns(keys(k)), rows)
        end do
    end function

    subroutine nulls_last(column, rows)
        !! Move rows where the column is null to the end, otherwise keeping the order
        type(column_t), intent(in) :: column
        integer, allocatable, intent(inout) :: rows(:)
        integer, allocatable :: out(:), before(:)
        integer :: i, k, n, nt, nvalid, nnull

        n = size(rows)
        nt = threads_for(n)
        allocate(out(n), before(nt + 1))
        before(1) = 0               ! Valid rows before each block
        !$omp parallel do private(i, nvalid) num_threads(nt)
        do k = 1, nt
            nvalid = 0
            do i = block_start(n, nt, k), block_start(n, nt, k + 1) - 1
                if (column%is_valid(rows(i))) nvalid = nvalid + 1
            end do
            before(k+1) = nvalid
        end do
        !$omp end parallel do
        do k = 1, nt
            before(k+1) = before(k+1) + before(k)
        end do
        !$omp parallel do private(i, nvalid, nnull) num_threads(nt)
        do k = 1, nt
            nvalid = before(k)
            nnull = before(nt+1) + block_start(n, nt, k) - 1 - before(k)
            do i = block_start(n, nt, k), block_start(n, nt, k + 1) - 1
                if (column%is_valid(rows(i))) then
                    nvalid = nvalid + 1
                    out(nvalid) = rows(i)
                else
                    nnull = nnull + 1
                    out(nnull) = rows(i)
                end if
            end do
        end do
        !$omp end parallel do
        call move_alloc(out, rows)
    end subroutine

    subroutine sort_values(column, values)
        !! Integers in the same order as the values of the column. Nulls all get the same
        type(column_t), intent(in) :: column
        integer(int64), allocatable, intent(out) :: values(:)
        integer, allocatable :: code(:), first(:), rank(:)
        integer :: i

        if (column%dtype /= DT_STRING) then
            call to_integers(column, values)
            return
        end if
        call number_strings(column, code, first)
        call rank_strings(column, code, first, rank)
        allocate(values(column%nrows))
        !$omp parallel do num_threads(threads_for(column%nrows))
        do i = 1, column%nrows
            values(i) = 0
            if (column%is_valid(i)) values(i) = rank(code(i))
        end do
        !$omp end parallel do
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
        case (DT_INT32)
            !$omp parallel do num_threads(nt)
            do i = 1, column%nrows
                values(i) = column%i32(i)
            end do
            !$omp end parallel do
        case (DT_INT64)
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

    subroutine radix_sort(key, rows)
        !! Stable sort of key, reordering rows in the same way. Sorts by 11 bits at a time,
        !! skipping any that are the same in every key
        integer(int64), allocatable, intent(inout) :: key(:)
        integer, allocatable, intent(inout) :: rows(:)
        integer, parameter :: BITS = 11, NPASS = 6, NBIN = 2**BITS
        integer, parameter :: SIGN_BIT = 2**(63 - BITS*(NPASS - 1))
        integer(int64), allocatable :: key2(:)
        integer, allocatable :: rows2(:)
        integer, allocatable :: start(:,:)      ! Where each block puts its next key with each digit
        integer(int64) :: differ
        integer :: i, d, k, n, nt, pass, total, m, a, z, shift, flip
        logical :: sorted

        n = size(key)
        sorted = .true.
        do i = 2, n
            if (key(i) < key(i-1)) then
                sorted = .false.
                exit
            end if
        end do
        if (sorted) return

        nt = threads_for(n)
        differ = 0
        !$omp parallel do reduction(ior: differ) num_threads(nt)
        do i = 1, n
            differ = ior(differ, ieor(key(i), key(1)))
        end do
        !$omp end parallel do
        allocate(key2(n), rows2(n), start(0:NBIN-1, nt))
        do pass = 1, NPASS
            if (iand(shiftr(differ, BITS*(pass - 1)), int(NBIN - 1, int64)) == 0) cycle
            shift = BITS*(pass - 1)
            !$omp parallel do private(a, z) num_threads(nt)
            do k = 1, nt
                a = block_start(n, nt, k)
                z = block_start(n, nt, k + 1) - 1
                call count_digits(key(a:z), shift, start(:, k))
            end do
            !$omp end parallel do
            ! Put negative numbers first, by swapping the halves of the last digit, which
            ! starts with the sign bit
            flip = 0
            if (pass == NPASS) flip = SIGN_BIT
            total = 1
            do i = 0, NBIN - 1
                d = ieor(i, flip)
                do k = 1, nt
                    m = start(d, k)
                    start(d, k) = total
                    total = total + m
                end do
            end do
            !$omp parallel do private(a, z) num_threads(nt)
            do k = 1, nt
                a = block_start(n, nt, k)
                z = block_start(n, nt, k + 1) - 1
                call move_by_digit(key(a:z), rows(a:z), shift, start(:, k), key2, rows2)
            end do
            !$omp end parallel do
            call swap()
        end do

      contains

        ! These are separate so that the compiler knows that the arrays don't overlap, which
        ! makes them twice as fast

        pure subroutine count_digits(key, shift, counts)
            integer(int64), contiguous, intent(in) :: key(:)
            integer, intent(in) :: shift
            integer, intent(inout) :: counts(0:NBIN-1)
            integer :: i, d
            counts = 0
            do i = 1, size(key)
                d = int(iand(shiftr(key(i), shift), int(NBIN - 1, int64)))
                counts(d) = counts(d) + 1
            end do
        end subroutine

        pure subroutine move_by_digit(key, rows, shift, start, key2, rows2)
            integer(int64), contiguous, intent(in) :: key(:)
            integer, contiguous, intent(in) :: rows(:)
            integer, intent(in) :: shift
            integer, intent(inout) :: start(0:NBIN-1)
            integer(int64), contiguous, intent(inout) :: key2(:)
            integer, contiguous, intent(inout) :: rows2(:)
            integer :: i, d
            do i = 1, size(key)
                d = int(iand(shiftr(key(i), shift), int(NBIN - 1, int64)))
                key2(start(d)) = key(i)
                rows2(start(d)) = rows(i)
                start(d) = start(d) + 1
            end do
        end subroutine

        subroutine swap()
            integer(int64), allocatable :: tmp_key(:)
            integer, allocatable :: tmp_rows(:)
            call move_alloc(key, tmp_key)
            call move_alloc(key2, key)
            call move_alloc(tmp_key, key2)
            call move_alloc(rows, tmp_rows)
            call move_alloc(rows2, rows)
            call move_alloc(tmp_rows, rows2)
        end subroutine

    end subroutine

    subroutine rank_strings(column, code, first, rank)
        !! The position of each distinct string in sorted order
        type(column_t), intent(in) :: column
        integer, intent(in) :: code(:), first(:)
        integer, allocatable, intent(out) :: rank(:)
        integer(int64), allocatable :: prefix(:)
        integer, allocatable :: row(:), work(:)
        integer :: i, start, n, nt

        ! Sort by the first 8 characters as an integer. Only ties need comparing in full
        n = size(first)
        nt = threads_for(n)
        row = first
        allocate(prefix(n), work(n), rank(n))
        !$omp parallel do num_threads(nt)
        do i = 1, n
            prefix(i) = string_prefix(column, row(i))
        end do
        !$omp end parallel do
        call radix_sort(prefix, row)
        !$omp parallel num_threads(nt)
        !$omp single
        start = 1
        do i = 2, n + 1
            if (i <= n) then
                if (prefix(i) == prefix(start)) cycle
            end if
            if (i - start > 1) call merge_sort(column, row(start:i-1), work(start:i-1))
            start = i
        end do
        !$omp end single
        !$omp end parallel

        !$omp parallel do num_threads(nt)
        do i = 1, n
            rank(code(row(i))) = i
        end do
        !$omp end parallel do
    end subroutine

    pure integer(int64) function string_prefix(column, i) result(p)
        type(column_t), intent(in) :: column
        integer, intent(in) :: i
        integer(int64) :: k
        integer :: c, j
        p = 0
        do j = 1, 8
            k = column%offsets(i) + j
            c = ichar(' ')
            if (k <= column%offsets(i+1)) c = ichar(column%chars(k:k))
            if (j == 1) c = c - 128         ! Keep the order in a signed integer
            p = ior(ishft(p, 8), int(c, int64))
        end do
    end function

    recursive subroutine merge_sort(column, row, work)
        !! Sort row numbers by the strings they refer to
        type(column_t), intent(in) :: column
        integer, intent(inout) :: row(:), work(:)
        integer :: i, j, k, mid, n
        logical :: left

        n = size(row)
        if (n < 2) return
        mid = n / 2
        !$omp task if (n > 5000) default(shared)
        call merge_sort(column, row(:mid), work(:mid))
        !$omp end task
        call merge_sort(column, row(mid+1:), work(mid+1:))
        !$omp taskwait
        work(:mid) = row(:mid)
        i = 1
        j = mid + 1
        do k = 1, n
            if (i > mid) return
            left = j > n
            if (.not. left) then
                associate (a => work(i), b => row(j))
                    left = column%chars(column%offsets(a)+1:column%offsets(a+1)) <= &
                           column%chars(column%offsets(b)+1:column%offsets(b+1))
                end associate
            end if
            if (left) then
                row(k) = work(i)
                i = i + 1
            else
                row(k) = row(j)
                j = j + 1
            end if
        end do
    end subroutine

    ! ---- Grouping ----

    subroutine group_rows(columns, keys, group, first)
        !! Number the distinct combinations of keys in the order that they appear. Nulls are
        !! equal to each other, as are NaNs
        type(column_t), intent(in) :: columns(:)
        integer, intent(in) :: keys(:)
        integer, allocatable, intent(out) :: group(:)
            !! Group number of each row
        integer, allocatable, intent(out) :: first(:)
            !! First row of each group
        integer(int64), allocatable :: values(:)
        integer, allocatable :: code(:)
        logical, allocatable :: valid(:)
        integer :: i, k

        do k = 1, size(keys)
            associate (column => columns(keys(k)))
                if (column%dtype == DT_STRING) then
                    call number_strings(column, code, first)
                else
                    call to_integers(column, values)
                    if (allocated(valid)) deallocate(valid)
                    if (column%null_count > 0) valid = column%valid_mask()
                    call number_integers(values, valid, code, first)
                end if
            end associate
            if (k == 1) then
                call move_alloc(code, group)
            else
                ! A distinct integer for each pair of group so far and code of this key
                if (allocated(values)) deallocate(values)
                allocate(values(size(code)))
                !$omp parallel do num_threads(threads_for(size(code)))
                do i = 1, size(code)
                    values(i) = int(group(i) - 1, int64) * size(first) + code(i)
                end do
                !$omp end parallel do
                if (allocated(valid)) deallocate(valid)
                call number_integers(values, valid, group, first)
            end if
        end do
    end subroutine

    ! These number the distinct values in a column from 1, in the order that they appear,
    ! and give the first row that has each. With several threads, each numbers the values in
    ! its own block of rows, and then merge_codes combines them. That's no use if most values
    ! are different, so then number_by_hash shares out the values between threads instead

    subroutine number_integers(values, valid, code, first)
        integer(int64), intent(in) :: values(:)
        logical, allocatable, intent(in) :: valid(:)        !! Unallocated if there are no nulls
        integer, allocatable, intent(out) :: code(:), first(:)
        integer, allocatable :: ncodes(:), rows(:)
        integer :: k, n, nblocks, a, z

        n = size(values)
        nblocks = threads_for(n)
        allocate(code(n), rows(n), ncodes(nblocks))
        if (nblocks > 1) then
            a = min(n, SAMPLE)
            call integer_codes(values(:a), code(:a), rows(:a), ncodes(1))
            if (ncodes(1) > a / 4) then
                if (nblocks >= HASH_THREADS) then
                    deallocate(rows)
                    call number_by_hash(n, nblocks, valid, code, first, values=values)
                    return
                end if
                nblocks = 1
                deallocate(ncodes)
                allocate(ncodes(1))
            end if
        end if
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
        integer, allocatable, intent(out) :: code(:), first(:)
        integer, allocatable :: ncodes(:), rows(:)
        logical, allocatable :: valid(:)
        integer :: k, n, nblocks, a, z

        n = column%nrows
        nblocks = threads_for(n)
        allocate(code(n), rows(n), ncodes(nblocks))
        if (column%null_count > 0 .and. nblocks > 1) valid = column%valid_mask()
        if (nblocks > 1) then
            a = min(n, SAMPLE)
            call string_codes(column, 0, code(:a), rows(:a), ncodes(1))
            if (ncodes(1) > a / 4) then
                if (nblocks >= HASH_THREADS) then
                    deallocate(rows)
                    call number_by_hash(n, nblocks, valid, code, first, column=column)
                    return
                end if
                nblocks = 1
                deallocate(ncodes)
                allocate(ncodes(1))
            end if
        end if
        !$omp parallel do private(a, z) num_threads(nblocks)
        do k = 1, nblocks
            a = block_start(n, nblocks, k)
            z = block_start(n, nblocks, k + 1) - 1
            call string_codes(column, a - 1, code(a:z), rows(a:z), ncodes(k))
        end do
        !$omp end parallel do
        call merge_codes(code, rows, ncodes, first, valid, column=column)
    end subroutine

    subroutine merge_codes(code, rows, ncodes, first, valid, values, column)
        !! Turn codes that were numbered separately in each block into codes for all of the
        !! rows. Each block's distinct values are entries here. Blocks and their codes are
        !! both in order, so entries are too
        integer, intent(inout) :: code(:)
        integer, intent(in) :: rows(:)
            !! The first row with each code, counting from 1 at the start of each block. These
            !! are in the first ncodes(k) elements of the block
        integer, intent(in) :: ncodes(:)
        integer, allocatable, intent(out) :: first(:)
        logical, allocatable, intent(in) :: valid(:)
        integer(int64), intent(in), optional :: values(:)
        type(column_t), intent(in), optional :: column
            !! Either integer values or a column of strings
        integer, allocatable :: row(:), number(:), rows2(:), base(:)
        integer(int64), allocatable :: entry_values(:)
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
        allocate(number(size(row)), rows2(size(row)))
        if (present(values)) then
            entry_values = values(row)
            if (allocated(valid)) entry_valid = valid(row)
            if (allocated(valid)) then
                call integer_codes(entry_values, number, rows2, total, entry_valid)
            else
                call integer_codes(entry_values, number, rows2, total)
            end if
        else
            entries = column%take(row)
            call string_codes(entries, 0, number, rows2, total)
        end if
        first = row(rows2(:total))
        !$omp parallel do private(i) num_threads(nt)
        do k = 1, nt
            do i = block_start(n, nt, k), block_start(n, nt, k + 1) - 1
                code(i) = number(base(k) + code(i))
            end do
        end do
        !$omp end parallel do
    end subroutine

    subroutine number_by_hash(n, nt, valid, code, first, values, column)
        !! Number the distinct values in n rows using nt threads. Rows are divided into parts
        !! by the hash of their value, so that equal values are always in the same part, and
        !! each part is small enough for its hash table to fit in the cache
        integer, intent(in) :: n, nt
        logical, allocatable, intent(in) :: valid(:)
        integer, intent(inout) :: code(:)
        integer, allocatable, intent(out) :: first(:)
        integer(int64), intent(in), optional :: values(:)
        type(column_t), intent(in), optional :: column
            !! Either integer values or a column of strings
        integer(int64), allocatable :: hash(:), key(:)      ! For each row, and in order of part
        integer, allocatable :: row(:), next(:,:), start(:), number(:)
        integer :: before(nt + 1), i, k, m, p, nparts, null_part, total

        ! Nulls have a part to themselves
        nparts = 8 * nt
        null_part = nparts + 1
        allocate(hash(n), key(n), row(n), next(nparts + 1, nt), start(nparts + 2), number(n))
        !$omp parallel do private(i, p) num_threads(nt)
        do k = 1, nt
            next(:, k) = 0
            do i = block_start(n, nt, k), block_start(n, nt, k + 1) - 1
                if (present(values)) then
                    hash(i) = hash_integer(values(i))
                else
                    hash(i) = hash_string(column%chars(column%offsets(i)+1:column%offsets(i+1)))
                end if
                p = part(i)
                next(p, k) = next(p, k) + 1
            end do
        end do
        !$omp end parallel do
        total = 1
        do p = 1, nparts + 1
            start(p) = total
            do k = 1, nt
                m = next(p, k)
                next(p, k) = total
                total = total + m
            end do
        end do
        start(nparts + 2) = total
        !$omp parallel do private(i, p) num_threads(nt)
        do k = 1, nt
            do i = block_start(n, nt, k), block_start(n, nt, k + 1) - 1
                p = part(i)
                row(next(p, k)) = i
                key(next(p, k)) = hash(i)
                if (present(values)) key(next(p, k)) = values(i)
                next(p, k) = next(p, k) + 1
            end do
        end do
        !$omp end parallel do

        ! For now, a row's code is the first row that has the same value. Those are the rows
        ! that count towards the numbering
        !$omp parallel do schedule(dynamic) num_threads(nt)
        do p = 1, nparts
            call match(key(start(p):start(p+1)-1), row(start(p):start(p+1)-1), code)
        end do
        !$omp end parallel do
        do i = start(null_part), n
            code(row(i)) = row(start(null_part))
        end do

        before(1) = 0
        !$omp parallel do private(i, m) num_threads(nt)
        do k = 1, nt
            m = 0
            do i = block_start(n, nt, k), block_start(n, nt, k + 1) - 1
                if (code(i) == i) m = m + 1
            end do
            before(k+1) = m
        end do
        !$omp end parallel do
        do k = 1, nt
            before(k+1) = before(k+1) + before(k)
        end do
        allocate(first(before(nt+1)))
        !$omp parallel private(m) num_threads(nt)
        !$omp do private(i)
        do k = 1, nt
            m = before(k)
            do i = block_start(n, nt, k), block_start(n, nt, k + 1) - 1
                if (code(i) /= i) cycle
                m = m + 1
                first(m) = i
                number(i) = m
            end do
        end do
        !$omp end do
        !$omp do
        do i = 1, n
            code(i) = number(code(i))
        end do
        !$omp end do
        !$omp end parallel

      contains

        pure integer function part(i)
            !! Hash tables use the lower bits, so use others here
            integer, intent(in) :: i
            part = int(mod(iand(shiftr(hash(i), 16), 65535_int64), int(nparts, int64))) + 1
            if (allocated(valid)) then
                if (.not. valid(i)) part = null_part
            end if
        end function

        subroutine match(key, row, code)
            !! Set the code of each of these rows to the first row with the same value
            integer(int64), intent(in) :: key(:)
            integer, intent(in) :: row(:)
            integer, intent(inout) :: code(:)
            integer(int64), allocatable :: table_key(:)
            integer, allocatable :: table(:)
            integer(int64) :: mask, slot
            integer :: i

            mask = 63
            do while (mask < 2*size(key, kind=int64))
                mask = 2*mask + 1
            end do
            allocate(table(0:mask), source=0)
            allocate(table_key(0:mask))
            do i = 1, size(key)
                if (present(values)) then
                    slot = iand(hash_integer(key(i)), mask)
                else
                    slot = iand(key(i), mask)
                end if
                do while (table(slot) /= 0)
                    if (table_key(slot) == key(i)) then
                        if (present(values)) exit
                        if (same_string(column, row(i), table(slot))) exit
                    end if
                    slot = iand(slot + 1, mask)
                end do
                if (table(slot) == 0) then
                    table(slot) = row(i)
                    table_key(slot) = key(i)
                end if
                code(row(i)) = table(slot)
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
        integer, intent(inout) :: code(:)
        integer, intent(inout) :: first(:)
            !! As above, and also not counting the rows that were skipped
        integer, intent(out) :: ncodes
        integer(int64), allocatable :: table_hash(:)
        integer, allocatable :: table(:), table_row(:)
        integer(int64) :: slot, mask, hash
        integer :: i, row, null_code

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

    ! Both hashes multiply 32 bits at a time, so that nothing can overflow

    pure integer(int64) function hash_integer(x) result(h)
        integer(int64), intent(in) :: x
        h = ieor(iand(x, LOW32) * 1640531527_int64, shiftr(x, 32) * 2027808485_int64)
        h = ieor(h, shiftr(h, 29))
    end function

    pure integer(int64) function hash_string(s) result(h)
        !! FNV-1a
        character(*), intent(in) :: s
        integer(int64) :: i
        h = 2166136261_int64
        do i = 1, len_trim(s, int64)
            h = iand(ieor(h, int(ichar(s(i:i)), int64)) * 16777619_int64, LOW32)
        end do
        h = ieor(h, shiftr(h, 15))
    end function

    ! ---- Selection ----

    pure subroutine select_kth(x, k)
        !! Partly sort x so that x(k) is the value it would have if sorted, with nothing
        !! larger before it and nothing smaller after it
        real(real64), intent(inout) :: x(:)
        integer, intent(in) :: k
        real(real64) :: pivot, tmp
        integer :: lo, hi, i, j

        lo = 1
        hi = size(x)
        do while (lo < hi)
            pivot = x(lo + (hi - lo)/2)
            i = lo
            j = hi
            do while (i <= j)
                do while (x(i) < pivot)
                    i = i + 1
                end do
                do while (x(j) > pivot)
                    j = j - 1
                end do
                if (i <= j) then
                    tmp = x(i)
                    x(i) = x(j)
                    x(j) = tmp
                    i = i + 1
                    j = j - 1
                end if
            end do
            if (k <= j) then
                hi = j
            else if (k >= i) then
                lo = i
            else
                return
            end if
        end do
    end subroutine

end module

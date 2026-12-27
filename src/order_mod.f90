module order_mod
    !! Put rows in order. This is built on turning key columns into integers.
    use, intrinsic :: iso_fortran_env, only: int64, real64
    use column_mod
    use codes_mod, only: to_integers, number_strings
    use parallel_mod, only: threads_for, block_start
    implicit none
    private

    public :: sort_rows, radix_sort, select_kth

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

module order_mod
    !! Put rows in order, and find which rows have equal keys. Sorting and grouping are
    !! both built on turning key columns into integers.
    use, intrinsic :: iso_fortran_env, only: int32, int64, real64
    use column_mod
    implicit none
    private

    public :: sort_rows, group_rows, select_kth

    integer(int64), parameter :: LOW32 = int(z'FFFFFFFF', int64)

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
        integer, allocatable :: nulls(:)
        integer :: i, k, n, nvalid, nnull

        n = columns(keys(1))%nrows
        allocate(rows(n), key(n))
        do i = 1, n
            rows(i) = i
        end do
        ! The sort is stable, so sort by the least important key first
        do k = size(keys), 1, -1
            associate (column => columns(keys(k)))
                call sort_values(column, values)
                do i = 1, n
                    key(i) = values(rows(i))
                end do
                if (descending(k)) key = not(key)
                call radix_sort(key, rows)

                if (column%null_count == 0) cycle
                if (.not. allocated(nulls)) allocate(nulls(n))
                nvalid = 0
                nnull = 0
                do i = 1, n
                    if (column%is_valid(rows(i))) then
                        nvalid = nvalid + 1
                        rows(nvalid) = rows(i)
                    else
                        nnull = nnull + 1
                        nulls(nnull) = rows(i)
                    end if
                end do
                rows(nvalid+1:) = nulls(1:nnull)
            end associate
        end do
    end function

    subroutine sort_values(column, values)
        !! Integers in the same order as the values of the column. Nulls all get the same
        type(column_t), intent(in) :: column
        integer(int64), allocatable, intent(out) :: values(:)
        integer, allocatable :: code(:), rank(:)
        integer :: i, ncodes

        if (column%dtype /= DT_STRING) then
            call to_integers(column, values)
            return
        end if
        call string_codes(column, code, ncodes)
        call rank_strings(column, code, ncodes, rank)
        allocate(values(column%nrows))
        do i = 1, column%nrows
            values(i) = 0
            if (column%is_valid(i)) values(i) = rank(code(i))
        end do
    end subroutine

    subroutine to_integers(column, values)
        !! Integers in the same order as the values of a column that isn't strings, with
        !! equal values giving equal integers
        type(column_t), intent(in) :: column
        integer(int64), allocatable, intent(out) :: values(:)
        integer :: i

        allocate(values(column%nrows))
        select case (column%dtype)
        case (DT_INT32);   values = column%i32
        case (DT_INT64);   values = column%i64
        case (DT_LOGICAL); values = merge(1_int64, 0_int64, column%bool)
        case (DT_REAL32)
            do i = 1, column%nrows
                values(i) = real_to_integer(real(column%r32(i), real64))
            end do
        case (DT_REAL64)
            do i = 1, column%nrows
                values(i) = real_to_integer(column%r64(i))
            end do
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
        integer(int64), allocatable :: key2(:)
        integer, allocatable :: rows2(:)
        integer :: counts(0:NBIN-1, NPASS), start(0:NBIN-1)
        integer :: i, d, n, pass, total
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

        counts = 0
        do i = 1, n
            key(i) = ieor(key(i), ishft(1_int64, 63))   ! Put negative numbers first
            do pass = 1, NPASS
                d = digit(key(i), pass)
                counts(d, pass) = counts(d, pass) + 1
            end do
        end do
        allocate(key2(n), rows2(n))
        do pass = 1, NPASS
            if (counts(digit(key(1), pass), pass) == n) cycle
            total = 1
            do d = 0, NBIN - 1
                start(d) = total
                total = total + counts(d, pass)
            end do
            do i = 1, n
                d = digit(key(i), pass)
                key2(start(d)) = key(i)
                rows2(start(d)) = rows(i)
                start(d) = start(d) + 1
            end do
            call swap()
        end do

      contains

        pure integer function digit(k, pass)
            integer(int64), intent(in) :: k
            integer, intent(in) :: pass
            digit = int(iand(shiftr(k, BITS*(pass - 1)), int(NBIN - 1, int64)))
        end function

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

    subroutine rank_strings(column, code, ncodes, rank)
        !! The position of each distinct string in sorted order
        type(column_t), intent(in) :: column
        integer, intent(in) :: code(:), ncodes
        integer, allocatable, intent(out) :: rank(:)
        integer(int64), allocatable :: prefix(:), sorted_prefix(:)
        integer, allocatable :: row(:), work(:)
        integer :: i, first

        allocate(row(ncodes), source=0)
        do i = 1, size(code)
            if (row(code(i)) == 0) row(code(i)) = i
        end do

        ! Sort by the first 8 characters as an integer. Only ties need comparing in full
        allocate(prefix(ncodes))
        do i = 1, ncodes
            prefix(i) = string_prefix(column, row(i))
        end do
        sorted_prefix = prefix
        call radix_sort(prefix, row)
        do i = 1, ncodes
            sorted_prefix(i) = string_prefix(column, row(i))
        end do
        allocate(work(ncodes))
        first = 1
        do i = 2, ncodes + 1
            if (i <= ncodes) then
                if (sorted_prefix(i) == sorted_prefix(first)) cycle
            end if
            if (i - first > 1) call merge_sort(column, row(first:i-1), work(first:i-1))
            first = i
        end do

        allocate(rank(ncodes))
        do i = 1, ncodes
            rank(code(row(i))) = i
        end do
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
        call merge_sort(column, row(:mid), work(:mid))
        call merge_sort(column, row(mid+1:), work(mid+1:))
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
        integer :: i, k, ngroups, ncodes

        do k = 1, size(keys)
            associate (column => columns(keys(k)))
                if (column%dtype == DT_STRING) then
                    call string_codes(column, code, ncodes)
                else
                    call to_integers(column, values)
                    if (column%null_count > 0) then
                        call integer_codes(values, code, ncodes, column%valid_mask())
                    else
                        call integer_codes(values, code, ncodes)
                    end if
                end if
            end associate
            if (k == 1) then
                call move_alloc(code, group)
                ngroups = ncodes
            else
                ! A distinct integer for each pair of group so far and code of this key
                if (allocated(values)) deallocate(values)
                allocate(values(size(code)))
                do i = 1, size(code)
                    values(i) = int(group(i) - 1, int64) * ncodes + code(i)
                end do
                call integer_codes(values, group, ngroups)
            end if
        end do

        allocate(first(ngroups), source=0)
        do i = 1, size(group)
            if (first(group(i)) == 0) first(group(i)) = i
        end do
    end subroutine

    subroutine integer_codes(values, code, ncodes, valid)
        !! Number the distinct values from 1, in the order that they appear
        integer(int64), intent(in) :: values(:)
        integer, allocatable, intent(out) :: code(:)
        integer, intent(out) :: ncodes
        logical, intent(in), optional :: valid(:)
        integer(int64), allocatable :: table_value(:)
        integer, allocatable :: table(:)
        integer(int64) :: lo, hi, slot, mask
        integer :: i, null_code

        allocate(code(size(values)))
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

    subroutine string_codes(column, code, ncodes)
        !! Number the distinct strings from 1, in the order that they appear. As when
        !! comparing strings, trailing blanks are ignored
        type(column_t), intent(in) :: column
        integer, allocatable, intent(out) :: code(:)
        integer, intent(out) :: ncodes
        integer(int64), allocatable :: table_hash(:)
        integer, allocatable :: table(:), table_row(:)
        integer(int64) :: slot, mask, hash
        integer :: i, null_code

        allocate(code(column%nrows))
        ncodes = 0
        null_code = 0
        mask = 1023
        allocate(table(0:mask), source=0)
        allocate(table_row(0:mask), table_hash(0:mask))
        do i = 1, column%nrows
            if (column%null_count > 0) then
                if (.not. column%is_valid(i)) then
                    if (null_code == 0) then
                        ncodes = ncodes + 1
                        null_code = ncodes
                    end if
                    code(i) = null_code
                    cycle
                end if
            end if
            hash = hash_string(column%chars(column%offsets(i)+1:column%offsets(i+1)))
            slot = iand(hash, mask)
            do while (table(slot) /= 0)
                if (table_hash(slot) == hash) then
                    if (same_string(i, table_row(slot))) exit
                end if
                slot = iand(slot + 1, mask)
            end do
            if (table(slot) == 0) then
                ncodes = ncodes + 1
                table(slot) = ncodes
                table_row(slot) = i
                table_hash(slot) = hash
                code(i) = ncodes
                if (2*int(ncodes, int64) > mask) call grow()
            else
                code(i) = table(slot)
            end if
        end do

      contains

        pure logical function same_string(i, j)
            integer, intent(in) :: i, j
            same_string = column%chars(column%offsets(i)+1:column%offsets(i+1)) == &
                          column%chars(column%offsets(j)+1:column%offsets(j+1))
        end function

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

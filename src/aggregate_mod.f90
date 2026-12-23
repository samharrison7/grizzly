module aggregate_mod
    !! Reduce the rows in each group to one value. Nulls are ignored, other than by
    !! first, last and row_count.
    use, intrinsic :: iso_fortran_env, only: int64, real64
    use, intrinsic :: ieee_arithmetic, only: ieee_value, ieee_quiet_nan
    use column_mod
    use expr_mod, only: OP_SUM, OP_MEAN, OP_MIN, OP_MAX, OP_COUNT, OP_STD, OP_VAR, OP_MEDIAN, &
        OP_FIRST, OP_LAST, op_name
    use order_mod, only: select_kth
    implicit none
    private

    public :: aggregate

  contains

    subroutine aggregate(op, column, group, first, name, out, err)
        integer, intent(in) :: op
        type(column_t), intent(in), target :: column
        integer, intent(in) :: group(:), first(:)
            !! Group number of each row, and the first row of each group
        character(*), intent(in) :: name
        type(column_t), intent(out) :: out
        character(:), allocatable, intent(inout) :: err

        integer(int64), pointer :: ints(:)
        real(real64), pointer :: reals(:)
        integer(int64), allocatable, target :: tmp_ints(:)
        real(real64), allocatable, target :: tmp_reals(:)
        integer(int64), allocatable :: n(:), isum(:)
        real(real64), allocatable :: x(:), mean(:)
        integer, allocatable :: rows(:)
        logical, allocatable :: valid(:)
        integer :: i, g, ngroups

        ngroups = size(first)

        ! These work for any type
        select case (op)
        case (OP_FIRST)
            out = column%take(first)
            out%name = name
            return
        case (OP_LAST)
            allocate(rows(ngroups))
            do i = 1, size(group)
                rows(group(i)) = i
            end do
            out = column%take(rows)
            out%name = name
            return
        case (OP_MIN, OP_MAX)
            call extreme(op, column, group, ngroups, out)
            out%name = name
            return
        end select

        if (column%null_count > 0) valid = column%valid_mask()
        allocate(n(ngroups), source=0_int64)
        if (allocated(valid)) then
            do i = 1, size(group)
                if (valid(i)) n(group(i)) = n(group(i)) + 1
            end do
        else
            do i = 1, size(group)
                n(group(i)) = n(group(i)) + 1
            end do
        end if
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
            select case (column%dtype)
            case (DT_INT64)
                ints => column%i64
            case (DT_INT32)
                tmp_ints = int(column%i32, int64)
                ints => tmp_ints
            case default
                tmp_ints = merge(1_int64, 0_int64, column%bool)
                ints => tmp_ints
            end select
            allocate(isum(ngroups), source=0_int64)
            do i = 1, size(group)
                isum(group(i)) = isum(group(i)) + ints(i)
            end do
            out = column_t(isum, name)
            return
        end if

        select case (column%dtype)
        case (DT_REAL64)
            reals => column%r64
        case (DT_LOGICAL)
            tmp_reals = merge(1.0_real64, 0.0_real64, column%bool)
            reals => tmp_reals
        case default
            call column%get(tmp_reals)
            if (allocated(valid)) where (.not. valid) tmp_reals = 0
            reals => tmp_reals
        end select

        allocate(x(ngroups), source=0.0_real64)
        select case (op)
        case (OP_MEDIAN)
            call medians(reals, group, n, x, valid)
        case default
            do i = 1, size(group)
                x(group(i)) = x(group(i)) + reals(i)
            end do
        end select
        if (op == OP_SUM) then
            out = column_t(x, name)
            return
        end if
        if (op == OP_MEAN .or. op == OP_MEDIAN) then
            if (op == OP_MEAN) x = x / max(n, 1_int64)
            out = column_t(x, name, n > 0)
            return
        end if

        ! Variance and standard deviation of a sample, so divide by n-1
        mean = x / max(n, 1_int64)
        x = 0
        do i = 1, size(group)
            if (allocated(valid)) then
                if (.not. valid(i)) cycle
            end if
            g = group(i)
            x(g) = x(g) + (reals(i) - mean(g))**2
        end do
        x = x / max(n - 1, 1_int64)
        if (op == OP_STD) x = sqrt(x)
        out = column_t(x, name, n > 1)
    end subroutine

    subroutine medians(values, group, n, x, valid)
        !! NaN if there are any NaNs in the group
        real(real64), intent(in) :: values(:)
        integer, intent(in) :: group(:)
        integer(int64), intent(in) :: n(:)
        real(real64), intent(inout) :: x(:)
        logical, allocatable, intent(in) :: valid(:)
        real(real64), allocatable :: sorted(:)
        integer, allocatable :: start(:), next(:)
        logical, allocatable :: has_nan(:)
        integer :: i, g, half, m

        ! Put the values from each group together
        allocate(start(size(n) + 1), has_nan(size(n)))
        has_nan = .false.
        start(1) = 1
        do g = 1, size(n)
            start(g+1) = start(g) + int(n(g))
        end do
        next = start
        allocate(sorted(start(size(n) + 1) - 1))
        do i = 1, size(group)
            if (allocated(valid)) then
                if (.not. valid(i)) cycle
            end if
            g = group(i)
            sorted(next(g)) = values(i)
            next(g) = next(g) + 1
            if (values(i) /= values(i)) has_nan(g) = .true.
        end do

        do g = 1, size(n)
            m = int(n(g))
            if (m == 0) cycle
            if (has_nan(g)) then
                x(g) = ieee_value(1.0_real64, ieee_quiet_nan)
                cycle
            end if
            associate (s => sorted(start(g):start(g+1)-1))
                half = m/2 + 1
                call select_kth(s, half)
                x(g) = s(half)
                if (mod(m, 2) == 0) x(g) = 0.5_real64*x(g) + 0.5_real64*maxval(s(:half-1))
            end associate
        end do
    end subroutine

    subroutine extreme(op, column, group, ngroups, out)
        !! Minimum or maximum. NaN is ignored unless there is nothing else in the group
        integer, intent(in) :: op, group(:), ngroups
        type(column_t), intent(in) :: column
        type(column_t), intent(out) :: out
        integer(int64), allocatable :: ints(:), ibest(:)
        real(real64), allocatable :: reals(:), rbest(:)
        logical, allocatable :: found(:)
        integer, allocatable :: rows(:), pick(:)
        integer :: i, g
        logical :: use_ints, use_reals, better, want_min

        want_min = op == OP_MIN
        use_ints = column%dtype == DT_INT32 .or. column%dtype == DT_INT64 .or. column%dtype == DT_LOGICAL
        use_reals = column%dtype == DT_REAL32 .or. column%dtype == DT_REAL64
        if (use_ints) then
            if (column%dtype == DT_INT32) ints = int(column%i32, int64)
            if (column%dtype == DT_INT64) ints = column%i64
            if (column%dtype == DT_LOGICAL) ints = merge(1_int64, 0_int64, column%bool)
            allocate(ibest(ngroups))
        else if (use_reals) then
            call column%get(reals)
            allocate(rbest(ngroups))
        end if

        ! Find the row, then take it from the column, so that the type is kept
        allocate(rows(ngroups), source=0)
        do i = 1, size(group)
            if (column%null_count > 0) then
                if (.not. column%is_valid(i)) cycle
            end if
            g = group(i)
            if (rows(g) == 0) then
                better = .true.
            else if (use_ints) then
                better = merge(ints(i) < ibest(g), ints(i) > ibest(g), want_min)
            else if (use_reals) then
                better = merge(reals(i) < rbest(g), reals(i) > rbest(g), want_min)
                if (rbest(g) /= rbest(g)) better = reals(i) == reals(i)
            else
                associate (a => column%chars(column%offsets(i)+1:column%offsets(i+1)), &
                           b => column%chars(column%offsets(rows(g))+1:column%offsets(rows(g)+1)))
                    if (want_min) then
                        better = a < b
                    else
                        better = a > b
                    end if
                end associate
            end if
            if (.not. better) cycle
            rows(g) = i
            if (use_ints) ibest(g) = ints(i)
            if (use_reals) rbest(g) = reals(i)
        end do

        found = rows > 0
        pick = max(rows, 1)
        out = column%take(pick)
        ! Groups without any values took row 1, so blank them
        if (.not. all(found)) call blank(out, found)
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

module dataframe_mod
    !! A dataframe: an ordered set of named columns, all with the same number of rows.
    !! A dataframe owns its columns, so assigning one to another copies the data.
    use, intrinsic :: iso_fortran_env, only: int32, int64, real32, real64
    use column_mod, only: column_t
    use expr_mod, only: expr_t
    use eval_mod, only: eval_mask
    use errors_mod, only: raise, clear_error
    implicit none
    private

    public :: DataFrame

    integer, parameter :: MAX_PRINT_ROWS = 20
        !! Longer dataframes are cut short when printed

    type :: DataFrame
        type(column_t), allocatable :: columns(:)
        integer :: ncols = 0, nrows = 0
        integer :: shape(2) = 0
      contains
        procedure :: column_index
        procedure, private :: filter_expr, filter_mask
        generic :: filter => filter_expr, filter_mask
            !! `df%filter(col("x") > 1)` or `df%filter(mask)` give a new dataframe with only
            !! the rows where the condition is true. Rows where it is null are dropped
        procedure, private :: get_i32, get_i64, get_r32, get_r64, get_bool, get_string
        generic :: get => get_i32, get_i64, get_r32, get_r64, get_bool, get_string
            !! `call df%get(name, x, valid, stat, errmsg)` copies a column to the allocatable
            !! array x, converting to its type if no information is lost. Nulls become NaN
            !! in reals. For other types, it is an error not to ask for `valid` if there
            !! are nulls
        procedure, private :: write => write_df
        generic :: write(formatted) => write
    end type

    interface DataFrame
        module procedure init
    end interface

  contains

    function init(columns, stat, errmsg) result(self)
        !! Create a dataframe from an array of columns
        type(column_t), intent(in) :: columns(:)
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        type(DataFrame) :: self
        integer :: i, j

        call clear_error(stat)
        if (size(columns) == 0) then
            call raise('a dataframe needs at least one column', stat, errmsg)
            return
        end if
        do j = 1, size(columns)
            if (.not. allocated(columns(j)%name)) then
                call raise('a column has not been initialised', stat, errmsg)
                return
            end if
            if (columns(j)%nrows /= columns(1)%nrows) then
                call raise('column "'//columns(j)%name//'" is a different length to column "' &
                           //columns(1)%name//'"', stat, errmsg)
                return
            end if
            do i = 1, j - 1
                if (columns(i)%name == columns(j)%name) then
                    call raise('more than one column is called "'//columns(j)%name//'"', stat, errmsg)
                    return
                end if
            end do
        end do
        allocate(self%columns(size(columns)))
        do j = 1, size(columns)
            self%columns(j) = columns(j)
        end do
        call set_shape(self)
    end function

    subroutine set_shape(self)
        type(DataFrame), intent(inout) :: self
        self%ncols = size(self%columns)
        self%nrows = self%columns(1)%nrows
        self%shape = [self%nrows, self%ncols]
    end subroutine

    pure integer function column_index(self, name)
        !! Position of the named column, or 0 if there isn't one
        class(DataFrame), intent(in) :: self
        character(*), intent(in) :: name
        integer :: j
        column_index = 0
        do j = 1, self%ncols
            if (self%columns(j)%name == name) column_index = j
        end do
    end function

    function filter_expr(self, condition, stat, errmsg) result(out)
        class(DataFrame), intent(in) :: self
        type(expr_t), intent(in) :: condition
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        type(DataFrame) :: out
        logical, allocatable :: mask(:)

        call clear_error(stat)
        if (.not. allocated(self%columns)) then
            call raise('cannot filter a dataframe with no columns', stat, errmsg)
            return
        end if
        call eval_mask(self%columns, self%nrows, condition, mask, stat, errmsg)
        if (allocated(mask)) call take_rows(self, mask, out)
    end function

    function filter_mask(self, mask, stat, errmsg) result(out)
        class(DataFrame), intent(in) :: self
        logical, intent(in) :: mask(:)
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        type(DataFrame) :: out

        call clear_error(stat)
        if (.not. allocated(self%columns)) then
            call raise('cannot filter a dataframe with no columns', stat, errmsg)
        else if (size(mask) /= self%nrows) then
            call raise('the mask must have one element per row', stat, errmsg)
        else
            call take_rows(self, mask, out)
        end if
    end function

    subroutine take_rows(self, mask, out)
        class(DataFrame), intent(in) :: self
        logical, intent(in) :: mask(:)
        type(DataFrame), intent(inout) :: out
        integer, allocatable :: rows(:)
        integer :: i, j, n

        allocate(rows(count(mask)))
        n = 0
        do i = 1, size(mask)
            if (.not. mask(i)) cycle
            n = n + 1
            rows(n) = i
        end do
        allocate(out%columns(self%ncols))
        do j = 1, self%ncols
            out%columns(j) = self%columns(j)%take(rows)
        end do
        call set_shape(out)
    end subroutine

    integer function find(self, name, stat, errmsg)
        !! As column_index, but it's an error if there is no such column
        class(DataFrame), intent(in) :: self
        character(*), intent(in) :: name
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        call clear_error(stat)
        find = self%column_index(name)
        if (find == 0) call raise('no column called "'//trim(name)//'"', stat, errmsg)
    end function

    subroutine get_i32(self, name, x, valid, stat, errmsg)
        class(DataFrame), intent(in) :: self
        character(*), intent(in) :: name
        integer(int32), allocatable, intent(out) :: x(:)
        logical, allocatable, intent(out), optional :: valid(:)
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        integer :: j
        j = find(self, name, stat, errmsg)
        if (j > 0) call self%columns(j)%get(x, valid, stat, errmsg)
    end subroutine

    subroutine get_i64(self, name, x, valid, stat, errmsg)
        class(DataFrame), intent(in) :: self
        character(*), intent(in) :: name
        integer(int64), allocatable, intent(out) :: x(:)
        logical, allocatable, intent(out), optional :: valid(:)
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        integer :: j
        j = find(self, name, stat, errmsg)
        if (j > 0) call self%columns(j)%get(x, valid, stat, errmsg)
    end subroutine

    subroutine get_r32(self, name, x, valid, stat, errmsg)
        class(DataFrame), intent(in) :: self
        character(*), intent(in) :: name
        real(real32), allocatable, intent(out) :: x(:)
        logical, allocatable, intent(out), optional :: valid(:)
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        integer :: j
        j = find(self, name, stat, errmsg)
        if (j > 0) call self%columns(j)%get(x, valid, stat, errmsg)
    end subroutine

    subroutine get_r64(self, name, x, valid, stat, errmsg)
        class(DataFrame), intent(in) :: self
        character(*), intent(in) :: name
        real(real64), allocatable, intent(out) :: x(:)
        logical, allocatable, intent(out), optional :: valid(:)
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        integer :: j
        j = find(self, name, stat, errmsg)
        if (j > 0) call self%columns(j)%get(x, valid, stat, errmsg)
    end subroutine

    subroutine get_bool(self, name, x, valid, stat, errmsg)
        class(DataFrame), intent(in) :: self
        character(*), intent(in) :: name
        logical, allocatable, intent(out) :: x(:)
        logical, allocatable, intent(out), optional :: valid(:)
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        integer :: j
        j = find(self, name, stat, errmsg)
        if (j > 0) call self%columns(j)%get(x, valid, stat, errmsg)
    end subroutine

    subroutine get_string(self, name, x, valid, stat, errmsg)
        class(DataFrame), intent(in) :: self
        character(*), intent(in) :: name
        character(:), allocatable, intent(out) :: x(:)
        logical, allocatable, intent(out), optional :: valid(:)
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        integer :: j
        j = find(self, name, stat, errmsg)
        if (j > 0) call self%columns(j)%get(x, valid, stat, errmsg)
    end subroutine

    subroutine write_df(self, unit, iotype, v_list, iostat, iomsg)
        !! Print as an aligned table
        class(DataFrame), intent(in) :: self
        integer, intent(in) :: unit
        character(*), intent(in) :: iotype
        integer, intent(in) :: v_list(:)
        integer, intent(out) :: iostat
        character(*), intent(inout) :: iomsg
        character(:), allocatable :: line
        integer, allocatable :: widths(:)
        integer :: i, j, nshow

        nshow = min(self%nrows, MAX_PRINT_ROWS)
        allocate(widths(self%ncols))
        line = ''
        do j = 1, self%ncols
            widths(j) = len(self%columns(j)%name)
            do i = 1, nshow
                widths(j) = max(widths(j), len(self%columns(j)%format_value(i)))
            end do
            line = line//pad(self%columns(j)%name, widths(j))
        end do
        write(unit, '(a,/)', iostat=iostat, iomsg=iomsg) line
        do i = 1, nshow
            if (iostat /= 0) return
            line = ''
            do j = 1, self%ncols
                line = line//pad(self%columns(j)%format_value(i), widths(j))
            end do
            write(unit, '(a,/)', iostat=iostat, iomsg=iomsg) line
        end do
        if (iostat /= 0) return
        if (nshow < self%nrows) write(unit, '(a,/)', iostat=iostat, iomsg=iomsg) '  ...'
        if (iostat /= 0) return
        write(unit, '(a,i0,a,i0,a)', iostat=iostat, iomsg=iomsg) &
            '[', self%nrows, ' rows x ', self%ncols, ' columns]'
    end subroutine

    pure function pad(s, width) result(t)
        !! Right-align s, with a gap before it
        character(*), intent(in) :: s
        integer, intent(in) :: width
        character(width + 2) :: t
        t = repeat(' ', width + 2 - len(s))//s
    end function

end module

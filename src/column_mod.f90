module column_mod
    !! A single named, typed column.
    !!
    !! Memory is owned by Fortran but laid out as Apache Arrow specifies, so buffers can
    !! later be handed to Arrow without conversion:
    !!
    !! * numeric values are contiguous arrays
    !! * strings are one byte buffer (`chars`) plus n+1 zero-based int64 offsets
    !!   (Arrow's `large_utf8`)
    !! * nulls are a validity bitmap: one bit per row, least significant bit first,
    !!   1 = valid. It is only allocated if the column contains nulls
    !!
    !! The exception is logicals, which are stored as a Fortran `logical` array rather
    !! than Arrow's bits.
    use, intrinsic :: iso_fortran_env, only: int8, int32, int64, real32, real64
    use, intrinsic :: ieee_arithmetic, only: ieee_value, ieee_quiet_nan, ieee_is_finite
    use errors_mod, only: raise, clear_error
    use parallel_mod, only: threads_for, block_start
    implicit none
    private

    public :: column_t, string_column, dtype_name

    integer, parameter, public :: DT_NONE = 0
    integer, parameter, public :: DT_INT32 = 1
    integer, parameter, public :: DT_INT64 = 2
    integer, parameter, public :: DT_REAL32 = 3
    integer, parameter, public :: DT_REAL64 = 4
    integer, parameter, public :: DT_LOGICAL = 5
    integer, parameter, public :: DT_STRING = 6

    type :: column_t
        !! Only the storage matching `dtype` is allocated. Treat the storage components as
        !! internal: use `get` to read values. Values in null rows are always zero,
        !! false or empty.
        character(:), allocatable :: name
        integer :: dtype = DT_NONE
        integer :: nrows = 0
        integer :: null_count = 0
        integer(int32), allocatable :: i32(:)
        integer(int64), allocatable :: i64(:)
        real(real32), allocatable :: r32(:)
        real(real64), allocatable :: r64(:)
        logical, allocatable :: bool(:)
        integer(int64), allocatable :: offsets(:)
        character(:), allocatable :: chars
        integer(int8), allocatable :: validity(:)
      contains
        procedure :: is_valid
        procedure :: valid_mask
        procedure :: set_valid
        procedure :: take
        procedure :: format_value
        procedure, private :: get_i32, get_i64, get_r32, get_r64, get_bool, get_string
        generic :: get => get_i32, get_i64, get_r32, get_r64, get_bool, get_string
        procedure, private :: write => write_column
        generic :: write(formatted) => write
    end type

    interface column_t
        !! Create a column from an array: `column_t(data, name, valid)`. Rows where `valid`
        !! is false are null. Trailing blanks are removed from character data.
        module procedure new_i32, new_i64, new_r32, new_r64, new_bool, new_string
    end interface

  contains

    pure function dtype_name(dtype) result(name)
        !! Human readable name of a DT_* code
        integer, intent(in) :: dtype
        character(:), allocatable :: name
        select case (dtype)
        case (DT_INT32);   name = 'int32'
        case (DT_INT64);   name = 'int64'
        case (DT_REAL32);  name = 'real32'
        case (DT_REAL64);  name = 'real64'
        case (DT_LOGICAL); name = 'logical'
        case (DT_STRING);  name = 'string'
        case default;      name = 'none'
        end select
    end function

    ! ---- Constructors ----

    subroutine init_column(self, dtype, nrows, name, valid)
        !! Set everything other than the values
        type(column_t), intent(inout) :: self
        integer, intent(in) :: dtype, nrows
        character(*), intent(in), optional :: name
        logical, intent(in), optional :: valid(:)

        self%dtype = dtype
        self%nrows = nrows
        self%name = ''
        if (present(name)) self%name = trim(name)
        if (present(valid)) call self%set_valid(valid)
    end subroutine

    function new_i32(data, name, valid) result(self)
        integer(int32), intent(in) :: data(:)
        character(*), intent(in), optional :: name
        logical, intent(in), optional :: valid(:)
        type(column_t) :: self
        allocate(self%i32, source=data)
        call init_column(self, DT_INT32, size(data), name, valid)
    end function

    function new_i64(data, name, valid) result(self)
        integer(int64), intent(in) :: data(:)
        character(*), intent(in), optional :: name
        logical, intent(in), optional :: valid(:)
        type(column_t) :: self
        allocate(self%i64, source=data)
        call init_column(self, DT_INT64, size(data), name, valid)
    end function

    function new_r32(data, name, valid) result(self)
        real(real32), intent(in) :: data(:)
        character(*), intent(in), optional :: name
        logical, intent(in), optional :: valid(:)
        type(column_t) :: self
        allocate(self%r32, source=data)
        call init_column(self, DT_REAL32, size(data), name, valid)
    end function

    function new_r64(data, name, valid) result(self)
        real(real64), intent(in) :: data(:)
        character(*), intent(in), optional :: name
        logical, intent(in), optional :: valid(:)
        type(column_t) :: self
        allocate(self%r64, source=data)
        call init_column(self, DT_REAL64, size(data), name, valid)
    end function

    function new_bool(data, name, valid) result(self)
        logical, intent(in) :: data(:)
        character(*), intent(in), optional :: name
        logical, intent(in), optional :: valid(:)
        type(column_t) :: self
        allocate(self%bool, source=data)
        call init_column(self, DT_LOGICAL, size(data), name, valid)
    end function

    function new_string(data, name, valid) result(self)
        character(*), intent(in) :: data(:)
        character(*), intent(in), optional :: name
        logical, intent(in), optional :: valid(:)
        type(column_t) :: self
        integer(int64), allocatable :: offsets(:)
        character(:), allocatable :: chars
        integer :: i
        logical, allocatable :: keep(:)     !! Not automatic: ifx and Flang put those on the stack

        allocate(keep(size(data)), source=.true.)
        if (present(valid)) then
            if (size(valid) == size(data)) keep = valid
        end if
        allocate(offsets(size(data) + 1))
        offsets(1) = 0
        do i = 1, size(data)
            offsets(i+1) = offsets(i)
            if (keep(i)) offsets(i+1) = offsets(i) + len_trim(data(i))
        end do
        allocate(character(len=offsets(size(data) + 1)) :: chars)
        do i = 1, size(data)
            chars(offsets(i)+1:offsets(i+1)) = data(i)(1:offsets(i+1)-offsets(i))
        end do
        self = string_column(offsets, chars, name, valid)
    end function

    function string_column(offsets, chars, name, valid) result(self)
        !! Create a string column by taking ownership of ready-made Arrow buffers. Null
        !! rows must already be empty
        integer(int64), allocatable, intent(inout) :: offsets(:)
        character(:), allocatable, intent(inout) :: chars
        character(*), intent(in), optional :: name
        logical, intent(in), optional :: valid(:)
        type(column_t) :: self
        integer :: n

        n = size(offsets) - 1
        call move_alloc(offsets, self%offsets)
        call move_alloc(chars, self%chars)
        call init_column(self, DT_STRING, n, name, valid)
    end function

    ! ---- Nulls ----

    subroutine set_valid(self, valid)
        !! Build the validity bitmap and blank out the values in null rows
        class(column_t), intent(inout) :: self
        logical, intent(in) :: valid(:)
        integer :: i, byte
        integer(int8) :: bits

        if (size(valid) /= self%nrows) then
            error stop 'grizzly: valid must be the same size as the data in column "'//self%name//'"'
        end if
        if (allocated(self%validity)) deallocate(self%validity)
        self%null_count = count(.not. valid)
        if (self%null_count == 0) return

        allocate(self%validity((self%nrows + 7) / 8))
        !$omp parallel do private(i, bits) num_threads(threads_for(self%nrows))
        do byte = 1, size(self%validity)
            bits = 0
            do i = 8*byte - 7, min(8*byte, self%nrows)
                if (valid(i)) bits = ibset(bits, i - 8*byte + 7)
            end do
            self%validity(byte) = bits
        end do
        !$omp end parallel do
        select case (self%dtype)
        case (DT_INT32);   where (.not. valid) self%i32 = 0
        case (DT_INT64);   where (.not. valid) self%i64 = 0
        case (DT_REAL32);  where (.not. valid) self%r32 = 0
        case (DT_REAL64);  where (.not. valid) self%r64 = 0
        case (DT_LOGICAL); where (.not. valid) self%bool = .false.
        end select
    end subroutine

    pure logical function is_valid(self, i)
        !! Is row i not null?
        class(column_t), intent(in) :: self
        integer, intent(in) :: i
        is_valid = .true.
        if (allocated(self%validity)) then
            is_valid = btest(self%validity((i - 1) / 8 + 1), mod(i - 1, 8))
        end if
    end function

    function valid_mask(self, skip, nrows) result(valid)
        !! The validity bitmap unpacked to a logical array. By default that's for every
        !! row, otherwise for the nrows rows that come after the first `skip`
        class(column_t), intent(in) :: self
        integer, intent(in), optional :: skip, nrows
        logical, allocatable :: valid(:)
        integer :: i, first, n
        first = 0
        n = self%nrows
        if (present(skip)) first = skip
        if (present(nrows)) n = nrows
        allocate(valid(n))
        if (allocated(self%validity)) then
            !$omp parallel do num_threads(threads_for(n))
            do i = 1, n
                valid(i) = btest(self%validity((first + i - 1) / 8 + 1), mod(first + i - 1, 8))
            end do
            !$omp end parallel do
        else
            valid = .true.
        end if
    end function

    ! ---- Selecting rows ----

    function take(self, rows) result(out)
        !! New column made of the given rows, in the given order
        class(column_t), intent(in) :: self
        integer, intent(in) :: rows(:)
        type(column_t) :: out
        integer(int8) :: bits
        integer :: i, n, nt, byte, null_count

        n = size(rows)
        nt = threads_for(n)
        out%name = self%name
        out%dtype = self%dtype
        out%nrows = n
        select case (self%dtype)
        case (DT_INT32)
            allocate(out%i32(n))
            !$omp parallel do num_threads(nt)
            do i = 1, n
                out%i32(i) = self%i32(rows(i))
            end do
            !$omp end parallel do
        case (DT_INT64)
            allocate(out%i64(n))
            !$omp parallel do num_threads(nt)
            do i = 1, n
                out%i64(i) = self%i64(rows(i))
            end do
            !$omp end parallel do
        case (DT_REAL32)
            allocate(out%r32(n))
            !$omp parallel do num_threads(nt)
            do i = 1, n
                out%r32(i) = self%r32(rows(i))
            end do
            !$omp end parallel do
        case (DT_REAL64)
            allocate(out%r64(n))
            !$omp parallel do num_threads(nt)
            do i = 1, n
                out%r64(i) = self%r64(rows(i))
            end do
            !$omp end parallel do
        case (DT_LOGICAL)
            allocate(out%bool(n))
            !$omp parallel do num_threads(nt)
            do i = 1, n
                out%bool(i) = self%bool(rows(i))
            end do
            !$omp end parallel do
        case (DT_STRING)
            call take_strings(self, rows, nt, out)
        end select

        ! The values in null rows are already blank, so only the bitmap is needed
        if (self%null_count == 0) return
        allocate(out%validity((n + 7) / 8))
        null_count = 0
        !$omp parallel do private(i, bits) reduction(+: null_count) num_threads(nt)
        do byte = 1, size(out%validity)
            bits = 0
            do i = 8*byte - 7, min(8*byte, n)
                if (btest(self%validity((rows(i) - 1) / 8 + 1), mod(rows(i) - 1, 8))) then
                    bits = ibset(bits, i - 8*byte + 7)
                else
                    null_count = null_count + 1
                end if
            end do
            out%validity(byte) = bits
        end do
        !$omp end parallel do
        out%null_count = null_count
        if (null_count == 0) deallocate(out%validity)
    end function

    subroutine take_strings(self, rows, nt, out)
        !! The part of take that copies strings, with nt threads
        class(column_t), intent(in) :: self
        integer, intent(in) :: rows(:), nt
        type(column_t), intent(inout) :: out
        integer(int64) :: before(nt + 1), n, m      ! Characters before each block of rows
        integer :: i, k

        ! Put the offsets within each block in the right place first. If copying had to wait
        ! for the length of the previous string, the CPU couldn't fetch several at once
        allocate(out%offsets(size(rows) + 1))
        out%offsets(1) = 0
        before(1) = 0
        !$omp parallel do private(i, n) num_threads(nt)
        do k = 1, nt
            n = 0
            do i = block_start(size(rows), nt, k), block_start(size(rows), nt, k + 1) - 1
                n = n + self%offsets(rows(i)+1) - self%offsets(rows(i))
                out%offsets(i+1) = n
            end do
            before(k+1) = n
        end do
        !$omp end parallel do
        do k = 1, nt
            before(k+1) = before(k+1) + before(k)
        end do
        allocate(character(len=before(nt + 1)) :: out%chars)
        !$omp parallel do private(i, n, m) num_threads(nt)
        do k = 1, nt
            n = before(k)
            do i = block_start(size(rows), nt, k), block_start(size(rows), nt, k + 1) - 1
                m = before(k) + out%offsets(i+1)
                out%offsets(i+1) = m
                out%chars(n+1:m) = self%chars(self%offsets(rows(i))+1:self%offsets(rows(i)+1))
                n = m
            end do
        end do
        !$omp end parallel do
    end subroutine

    ! ---- Getting values out ----
    !
    ! The type of `x` decides the conversion. Conversions that keep the value (to within
    ! rounding, for reals) are allowed. Anything else is an error.

    subroutine bad_type(self, wanted, stat, errmsg)
        class(column_t), intent(in) :: self
        character(*), intent(in) :: wanted
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        call raise('cannot get '//dtype_name(self%dtype)//' column "'//self%name//'" as '//wanted, stat, errmsg)
    end subroutine

    subroutine out_of_range(self, wanted, stat, errmsg)
        class(column_t), intent(in) :: self
        character(*), intent(in) :: wanted
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        call raise('column "'//self%name//'" has values too large for '//wanted, stat, errmsg)
    end subroutine

    logical function nulls_ok(self, valid, stat, errmsg)
        !! Fill `valid` if the caller asked for it. If they didn't, nulls are an error
        class(column_t), intent(in) :: self
        logical, allocatable, intent(out), optional :: valid(:)
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        nulls_ok = .true.
        if (present(valid)) then
            valid = self%valid_mask()
        else if (self%null_count > 0) then
            nulls_ok = .false.
            call raise('column "'//self%name//'" contains nulls: pass valid= to get them', stat, errmsg)
        end if
    end function

    subroutine get_i32(self, x, valid, stat, errmsg)
        class(column_t), intent(in) :: self
        integer(int32), allocatable, intent(out) :: x(:)
        logical, allocatable, intent(out), optional :: valid(:)
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        integer(int64), parameter :: big = huge(1_int32)

        call clear_error(stat)
        select case (self%dtype)
        case (DT_INT32, DT_INT64)
            if (.not. nulls_ok(self, valid, stat, errmsg)) return
        case default
            call bad_type(self, 'int32', stat, errmsg)
            return
        end select
        if (self%dtype == DT_INT32) then
            x = self%i32
        else if (any(self%i64 > big .or. self%i64 < -big - 1)) then
            call out_of_range(self, 'int32', stat, errmsg)
        else
            x = int(self%i64, int32)
        end if
    end subroutine

    subroutine get_i64(self, x, valid, stat, errmsg)
        class(column_t), intent(in) :: self
        integer(int64), allocatable, intent(out) :: x(:)
        logical, allocatable, intent(out), optional :: valid(:)
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg

        call clear_error(stat)
        select case (self%dtype)
        case (DT_INT32, DT_INT64)
            if (.not. nulls_ok(self, valid, stat, errmsg)) return
        case default
            call bad_type(self, 'int64', stat, errmsg)
            return
        end select
        if (self%dtype == DT_INT32) then
            x = int(self%i32, int64)
        else
            x = self%i64
        end if
    end subroutine

    subroutine get_r32(self, x, valid, stat, errmsg)
        !! Nulls are returned as NaN
        class(column_t), intent(in) :: self
        real(real32), allocatable, intent(out) :: x(:)
        logical, allocatable, intent(out), optional :: valid(:)
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg

        call clear_error(stat)
        select case (self%dtype)
        case (DT_INT32);  x = real(self%i32, real32)
        case (DT_INT64);  x = real(self%i64, real32)
        case (DT_REAL32); x = self%r32
        case (DT_REAL64)
            if (any(ieee_is_finite(self%r64) .and. abs(self%r64) > huge(1.0_real32))) then
                call out_of_range(self, 'real32', stat, errmsg)
                return
            end if
            x = real(self%r64, real32)
        case default
            call bad_type(self, 'real32', stat, errmsg)
            return
        end select
        if (self%null_count > 0) then
            where (.not. self%valid_mask()) x = ieee_value(1.0_real32, ieee_quiet_nan)
        end if
        if (present(valid)) valid = self%valid_mask()
    end subroutine

    subroutine get_r64(self, x, valid, stat, errmsg)
        !! Nulls are returned as NaN
        class(column_t), intent(in) :: self
        real(real64), allocatable, intent(out) :: x(:)
        logical, allocatable, intent(out), optional :: valid(:)
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg

        call clear_error(stat)
        select case (self%dtype)
        case (DT_INT32);  x = real(self%i32, real64)
        case (DT_INT64);  x = real(self%i64, real64)
        case (DT_REAL32); x = real(self%r32, real64)
        case (DT_REAL64); x = self%r64
        case default
            call bad_type(self, 'real64', stat, errmsg)
            return
        end select
        if (self%null_count > 0) then
            where (.not. self%valid_mask()) x = ieee_value(1.0_real64, ieee_quiet_nan)
        end if
        if (present(valid)) valid = self%valid_mask()
    end subroutine

    subroutine get_bool(self, x, valid, stat, errmsg)
        class(column_t), intent(in) :: self
        logical, allocatable, intent(out) :: x(:)
        logical, allocatable, intent(out), optional :: valid(:)
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg

        call clear_error(stat)
        if (self%dtype /= DT_LOGICAL) then
            call bad_type(self, 'logical', stat, errmsg)
            return
        end if
        if (.not. nulls_ok(self, valid, stat, errmsg)) return
        x = self%bool
    end subroutine

    subroutine get_string(self, x, valid, stat, errmsg)
        !! Every element of x has the length of the longest string in the column
        class(column_t), intent(in) :: self
        character(:), allocatable, intent(out) :: x(:)
        logical, allocatable, intent(out), optional :: valid(:)
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        integer(int64) :: longest
        integer :: i

        call clear_error(stat)
        if (self%dtype /= DT_STRING) then
            call bad_type(self, 'character', stat, errmsg)
            return
        end if
        if (.not. nulls_ok(self, valid, stat, errmsg)) return
        longest = 0
        do i = 1, self%nrows
            longest = max(longest, self%offsets(i+1) - self%offsets(i))
        end do
        allocate(character(len=longest) :: x(self%nrows))
        do i = 1, self%nrows
            x(i) = self%chars(self%offsets(i)+1:self%offsets(i+1))
        end do
    end subroutine

    ! ---- Printing ----

    function format_value(self, i) result(s)
        !! Row i as text for display
        class(column_t), intent(in) :: self
        integer, intent(in) :: i
        character(:), allocatable :: s
        character(40) :: tmp

        if (.not. self%is_valid(i)) then
            s = 'null'
            return
        end if
        tmp = ''
        select case (self%dtype)
        case (DT_INT32);   write(tmp, '(i0)') self%i32(i)
        case (DT_INT64);   write(tmp, '(i0)') self%i64(i)
        case (DT_REAL32);  write(tmp, '(g0.6)') self%r32(i)
        case (DT_REAL64);  write(tmp, '(g0.6)') self%r64(i)
        case (DT_LOGICAL); tmp = merge('true ', 'false', self%bool(i))
        case (DT_STRING)
            s = self%chars(self%offsets(i)+1:self%offsets(i+1))
            return
        end select
        s = trim(adjustl(tmp))
    end function

    subroutine write_column(self, unit, iotype, v_list, iostat, iomsg)
        class(column_t), intent(in) :: self
        integer, intent(in) :: unit
        character(*), intent(in) :: iotype
        integer, intent(in) :: v_list(:)
        integer, intent(out) :: iostat
        character(*), intent(inout) :: iomsg
        integer :: i

        write(unit, '(a,/)', iostat=iostat, iomsg=iomsg) self%name
        do i = 1, self%nrows
            if (iostat /= 0) return
            write(unit, '(a,/)', iostat=iostat, iomsg=iomsg) self%format_value(i)
        end do
        if (iostat /= 0) return
        write(unit, '(a)', iostat=iostat, iomsg=iomsg) 'dtype: '//dtype_name(self%dtype)
    end subroutine

end module

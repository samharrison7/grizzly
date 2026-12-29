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
    use, intrinsic :: iso_fortran_env, only: int8, int32, int64, real32, real64, output_unit
    use, intrinsic :: ieee_arithmetic, only: ieee_value, ieee_quiet_nan, ieee_is_finite
    use datetime_mod
    use errors_mod, only: raise, clear_error, stop_with
    use notebook_mod, only: IN_NOTEBOOK
    use parallel_mod, only: threads_for, block_start
    use print_mod, only: cells_t, table_t, rows_to_show, display_width, cut, is_style, default_style, write_table, &
        show_table, choose_format, real_text
    implicit none
    private

    public :: column_t, string_column, duration_column, copy_column, dtype_name, is_time, append_validity, stack_column, &
        unpack_valid, cells_of

    integer, parameter, public :: DT_NONE = 0
    integer, parameter, public :: DT_INT32 = 1
    integer, parameter, public :: DT_INT64 = 2
    integer, parameter, public :: DT_REAL32 = 3
    integer, parameter, public :: DT_REAL64 = 4
    integer, parameter, public :: DT_LOGICAL = 5
    integer, parameter, public :: DT_STRING = 6
    integer, parameter, public :: DT_DATE = 7           !! Days since 1970-01-01, in i32
    integer, parameter, public :: DT_DATETIME = 8       !! Microseconds since then, in i64
    integer, parameter, public :: DT_DURATION = 9       !! Microseconds, in i64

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
        procedure :: take_or_null
        procedure :: format_value
        procedure :: print => print_column
            !! `call column%print(rows, style, unit)` prints it, with the same options as a dataframe
        procedure, private :: get_i32, get_i64, get_r32, get_r64, get_bool, get_string, get_datetime, get_duration
        generic :: get => get_i32, get_i64, get_r32, get_r64, get_bool, get_string, get_datetime, get_duration
        procedure, private :: write => write_column
        generic :: write(formatted) => write
    end type

    interface column_t
        !! Create a column from an array: `column_t(data, name, valid)`. Rows where `valid`
        !! is false are null. Trailing blanks are removed from character data.
        module procedure new_i32, new_i64, new_r32, new_r64, new_bool, new_string, new_datetime, new_duration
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
        case (DT_DATE);     name = 'date'
        case (DT_DATETIME); name = 'datetime'
        case (DT_DURATION); name = 'duration'
        case default;      name = 'none'
        end select
    end function

    pure logical function is_time(dtype)
        !! Is it a date or a datetime? A duration isn't
        integer, intent(in) :: dtype
        is_time = dtype == DT_DATE .or. dtype == DT_DATETIME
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

    function new_datetime(data, name, valid) result(self)
        type(datetime_t), intent(in) :: data(:)
        character(*), intent(in), optional :: name
        logical, intent(in), optional :: valid(:)
        type(column_t) :: self
        logical :: wanted
        integer :: i

        allocate(self%i64(size(data)))
        do i = 1, size(data)
            wanted = .true.
            if (present(valid)) then
                if (size(valid) == size(data)) wanted = valid(i)
            end if
            self%i64(i) = 0
            if (.not. wanted) cycle
            if (.not. is_real_datetime(data(i))) call stop_with('a datetime_t has a date or time that does not exist')
            self%i64(i) = to_microseconds(data(i))
        end do
        call init_column(self, DT_DATETIME, size(data), name, valid)
    end function

    function new_duration(data, name, valid) result(self)
        type(duration_t), intent(in) :: data(:)
        character(*), intent(in), optional :: name
        logical, intent(in), optional :: valid(:)
        type(column_t) :: self
        integer :: i

        allocate(self%i64(size(data)))
        do i = 1, size(data)
            self%i64(i) = 0
            if (is_real_duration(data(i))) then
                self%i64(i) = to_microseconds(data(i))
                cycle
            end if
            if (present(valid)) then
                if (size(valid) == size(data)) then
                    if (.not. valid(i)) cycle
                end if
            end if
            call stop_with('a duration_t is too long')
        end do
        call init_column(self, DT_DURATION, size(data), name, valid)
    end function

    function duration_column(x, name, valid) result(self)
        !! Create a duration column from microseconds, rounding to the nearest
        real(real64), intent(in) :: x(:)
        character(*), intent(in) :: name
        logical, intent(in) :: valid(:)
        type(column_t) :: self
        self%i64 = nint(x, int64)
        call init_column(self, DT_DURATION, size(x), name, valid)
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
            call stop_with('valid must be the same size as the data in column "'//self%name//'"')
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
        case (DT_INT32, DT_DATE);   where (.not. valid) self%i32 = 0
        case (DT_INT64, DT_DATETIME, DT_DURATION); where (.not. valid) self%i64 = 0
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

    subroutine unpack_valid(column, skip, nrows, valid)
        !! The validity bitmap for the nrows rows that come after the first `skip`, as 1 or 0
        type(column_t), intent(in) :: column
        integer, intent(in) :: skip, nrows
        integer(int8), allocatable, intent(out) :: valid(:)
        integer :: i, k, done
        integer(int8), parameter :: BITS(8, 0:255) = &
            reshape([(ibits(i / 8, mod(i, 8), 1), i = 0, 2047)], [8, 256])
            !! The bits in each possible byte, to unpack 8 rows at a time

        allocate(valid(nrows))
        done = 0
        if (mod(skip, 8) == 0) then
            do k = 1, nrows / 8
                do i = 1, 8         ! LFortran 0.71 with --fast gets the wrong values from BITS(:, ...)
                    valid(8*k-8+i) = BITS(i, iand(int(column%validity(skip/8 + k)), 255))
                end do
            end do
            done = nrows / 8 * 8
        end if
        do i = done + 1, nrows
            valid(i) = ibits(column%validity((skip + i - 1) / 8 + 1), mod(skip + i - 1, 8), 1)
        end do
    end subroutine

    ! ---- Selecting rows ----

    subroutine take(self, rows, out)
        !! Make a column of the given rows, in the given order. This isn't a function because
        !! assigning the result of one to something makes a second copy, using only one thread
        class(column_t), intent(in) :: self
        integer, intent(in) :: rows(:)
        type(column_t), intent(out) :: out
        integer(int8) :: bits
        integer :: i, n, nt, byte, null_count

        n = size(rows)
        nt = threads_for(n)
        out%name = self%name
        out%dtype = self%dtype
        out%nrows = n
        select case (self%dtype)
        case (DT_INT32, DT_DATE)
            allocate(out%i32(n))
            !$omp parallel do num_threads(nt)
            do i = 1, n
                out%i32(i) = self%i32(rows(i))
            end do
            !$omp end parallel do
        case (DT_INT64, DT_DATETIME, DT_DURATION)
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
    end subroutine

    subroutine take_strings(self, rows, nt, out)
        !! The part of take and take_or_null that copies strings, with nt threads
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
                if (rows(i) > 0) n = n + self%offsets(rows(i)+1) - self%offsets(rows(i))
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
                if (m > n) out%chars(n+1:m) = self%chars(self%offsets(rows(i))+1:self%offsets(rows(i)+1))
                n = m
            end do
        end do
        !$omp end parallel do
    end subroutine

    subroutine take_or_null(self, rows, out)
        !! As take, but null where the row is 0
        class(column_t), intent(in) :: self
        integer, intent(in) :: rows(:)
        type(column_t), intent(out) :: out
        integer :: bits, byte, i, k, n, nt, null_count
        logical :: has_nulls

        n = size(rows)
        nt = threads_for(n)
        out%name = self%name
        out%dtype = self%dtype
        out%nrows = n
        ! Reading a row and then not using it is faster than a branch that the CPU can't
        ! predict. But if there aren't any rows, there's nothing to read
        select case (self%dtype)
        case (DT_INT32, DT_DATE)
            allocate(out%i32(n))
            !$omp parallel do num_threads(nt)
            do i = 1, n
                if (self%nrows == 0) then
                    out%i32(i) = 0
                else
                    out%i32(i) = merge(self%i32(max(rows(i), 1)), 0_int32, rows(i) > 0)
                end if
            end do
            !$omp end parallel do
        case (DT_INT64, DT_DATETIME, DT_DURATION)
            allocate(out%i64(n))
            !$omp parallel do num_threads(nt)
            do i = 1, n
                if (self%nrows == 0) then
                    out%i64(i) = 0
                else
                    out%i64(i) = merge(self%i64(max(rows(i), 1)), 0_int64, rows(i) > 0)
                end if
            end do
            !$omp end parallel do
        case (DT_REAL32)
            allocate(out%r32(n))
            !$omp parallel do num_threads(nt)
            do i = 1, n
                if (self%nrows == 0) then
                    out%r32(i) = 0
                else
                    out%r32(i) = merge(self%r32(max(rows(i), 1)), 0.0_real32, rows(i) > 0)
                end if
            end do
            !$omp end parallel do
        case (DT_REAL64)
            allocate(out%r64(n))
            !$omp parallel do num_threads(nt)
            do i = 1, n
                if (self%nrows == 0) then
                    out%r64(i) = 0
                else
                    out%r64(i) = merge(self%r64(max(rows(i), 1)), 0.0_real64, rows(i) > 0)
                end if
            end do
            !$omp end parallel do
        case (DT_LOGICAL)
            allocate(out%bool(n))
            !$omp parallel do num_threads(nt)
            do i = 1, n
                out%bool(i) = .false.
                if (rows(i) > 0) out%bool(i) = self%bool(rows(i))
            end do
            !$omp end parallel do
        case (DT_STRING)
            call take_strings(self, rows, nt, out)
        end select

        has_nulls = self%null_count > 0
        allocate(out%validity((n + 7) / 8))
        null_count = 0
        !$omp parallel do private(i, k, bits) reduction(+: null_count) num_threads(nt)
        do byte = 1, size(out%validity)
            bits = 0
            do i = 8*byte - 7, min(8*byte, n)
                k = merge(1, 0, rows(i) > 0)
                if (has_nulls) k = iand(k, ibits(int(self%validity((max(rows(i), 1) - 1) / 8 + 1)), &
                                                 mod(max(rows(i), 1) - 1, 8), 1))
                bits = ior(bits, ishft(k, i - 8*byte + 7))
            end do
            out%validity(byte) = to_int8(bits)
            null_count = null_count + min(8, n - 8*byte + 8) - popcnt(bits)
        end do
        !$omp end parallel do
        out%null_count = null_count
        if (null_count == 0) deallocate(out%validity)
    end subroutine

    subroutine copy_column(from, to)
        !! As to = from, but using threads
        type(column_t), intent(in) :: from
        type(column_t), intent(inout) :: to
        integer(int64) :: first, last
        integer :: k, nt

        nt = threads_for(from%nrows)
        if (nt == 1) then
            to = from
            return
        end if
        to%name = from%name
        to%dtype = from%dtype
        to%nrows = from%nrows
        to%null_count = from%null_count
        if (allocated(from%validity)) to%validity = from%validity
        if (allocated(from%i32)) allocate(to%i32(from%nrows))
        if (allocated(from%i64)) allocate(to%i64(from%nrows))
        if (allocated(from%r32)) allocate(to%r32(from%nrows))
        if (allocated(from%r64)) allocate(to%r64(from%nrows))
        if (allocated(from%bool)) allocate(to%bool(from%nrows))
        if (allocated(from%offsets)) then
            allocate(to%offsets(from%nrows + 1))
            allocate(character(len=from%offsets(from%nrows+1)) :: to%chars)
            to%offsets(1) = 0
        end if
        !$omp parallel do private(first, last) num_threads(nt)
        do k = 1, nt
            associate (a => block_start(from%nrows, nt, k), z => block_start(from%nrows, nt, k + 1) - 1)
                select case (from%dtype)
                case (DT_INT32, DT_DATE); to%i32(a:z) = from%i32(a:z)
                case (DT_INT64, DT_DATETIME, DT_DURATION); to%i64(a:z) = from%i64(a:z)
                case (DT_REAL32);  to%r32(a:z) = from%r32(a:z)
                case (DT_REAL64);  to%r64(a:z) = from%r64(a:z)
                case (DT_LOGICAL); to%bool(a:z) = from%bool(a:z)
                case (DT_STRING)
                    to%offsets(a+1:z+1) = from%offsets(a+1:z+1)
                    first = from%offsets(a) + 1
                    last = from%offsets(z+1)
                    to%chars(first:last) = from%chars(first:last)
                end select
            end associate
        end do
        !$omp end parallel do
    end subroutine

    ! ---- Joining columns ----

    subroutine append_validity(from, n, row, validity)
        !! Copy the validity bitmap for n rows to the bits after the first `row`, which must
        !! be zero. `from` isn't allocated if there are no nulls
        integer(int8), allocatable, intent(in) :: from(:)
        integer, intent(in) :: n, row
        integer(int8), intent(inout) :: validity(:)
        integer :: i, byte, shift, bits, rest

        shift = mod(row, 8)
        do i = 1, (n + 7) / 8
            rest = min(8, n - 8 * (i - 1))
            bits = ishft(1, rest) - 1
            if (allocated(from)) bits = iand(bits, int(from(i)))
            bits = ishft(bits, shift)
            byte = row / 8 + i
            validity(byte) = ior(validity(byte), to_int8(iand(bits, 255)))
            if (bits > 255) validity(byte+1) = ior(validity(byte+1), to_int8(ishft(bits, -8)))
        end do
    end subroutine

    pure integer(int8) function to_int8(bits)
        !! The int8 with the same bits as a number from 0 to 255
        integer, intent(in) :: bits
        to_int8 = int(merge(bits - 256, bits, bits > 127), int8)
    end function

    subroutine stack_column(part, row, char, column)
        !! Copy the values of a column to another that's already allocated, after the first
        !! `row` rows and `char` characters
        type(column_t), intent(in) :: part
        integer, intent(in) :: row
        integer(int64), intent(in) :: char
        type(column_t), intent(inout) :: column
        integer(int64) :: first, last
        integer :: k, nt

        nt = threads_for(part%nrows)
        !$omp parallel do private(first, last) num_threads(nt) if(nt > 1)
        do k = 1, nt
            associate (a => block_start(part%nrows, nt, k), z => block_start(part%nrows, nt, k + 1) - 1)
                select case (part%dtype)
                case (DT_INT32, DT_DATE); column%i32(row+a:row+z) = part%i32(a:z)
                case (DT_INT64, DT_DATETIME, DT_DURATION); column%i64(row+a:row+z) = part%i64(a:z)
                case (DT_REAL32);  column%r32(row+a:row+z) = part%r32(a:z)
                case (DT_REAL64);  column%r64(row+a:row+z) = part%r64(a:z)
                case (DT_LOGICAL); column%bool(row+a:row+z) = part%bool(a:z)
                case (DT_STRING)
                    column%offsets(row+a+1:row+z+1) = part%offsets(a+1:z+1) + char
                    first = part%offsets(a) + 1
                    last = part%offsets(z+1)
                    column%chars(char+first:char+last) = part%chars(first:last)
                end select
            end associate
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
        if (self%dtype /= DT_STRING .and. .not. is_time(self%dtype) .and. self%dtype /= DT_DURATION) then
            call bad_type(self, 'character', stat, errmsg)
            return
        end if
        if (.not. nulls_ok(self, valid, stat, errmsg)) return
        if (self%dtype /= DT_STRING) then
            call time_strings(self, x)
            return
        end if
        longest = 0
        do i = 1, self%nrows
            longest = max(longest, self%offsets(i+1) - self%offsets(i))
        end do
        allocate(character(len=longest) :: x(self%nrows))
        do i = 1, self%nrows
            x(i) = self%chars(self%offsets(i)+1:self%offsets(i+1))
        end do
    end subroutine

    subroutine time_strings(self, x)
        !! Dates, datetimes or durations as text, all with the length of the longest. Nulls are blank
        class(column_t), intent(in) :: self
        character(:), allocatable, intent(out) :: x(:)
        character(TIME_LEN), allocatable :: s(:)
        integer :: i, n, longest

        allocate(s(self%nrows))
        longest = 0
        do i = 1, self%nrows
            s(i) = ''
            if (.not. self%is_valid(i)) cycle
            select case (self%dtype)
            case (DT_DATE);     call format_date(int(self%i32(i), int64), s(i), n)
            case (DT_DATETIME); call format_datetime(self%i64(i), s(i), n)
            case (DT_DURATION); call format_duration(self%i64(i), s(i), n)
            end select
            longest = max(longest, n)
        end do
        allocate(character(len=longest) :: x(self%nrows))
        do i = 1, self%nrows
            x(i) = s(i)(:longest)
        end do
    end subroutine

    subroutine get_datetime(self, x, valid, stat, errmsg)
        !! Dates have a time of midnight
        class(column_t), intent(in) :: self
        type(datetime_t), allocatable, intent(out) :: x(:)
        logical, allocatable, intent(out), optional :: valid(:)
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        integer :: i

        call clear_error(stat)
        if (.not. is_time(self%dtype)) then
            call bad_type(self, 'datetime_t', stat, errmsg)
            return
        end if
        if (.not. nulls_ok(self, valid, stat, errmsg)) return
        allocate(x(self%nrows))
        do i = 1, self%nrows
            if (self%dtype == DT_DATE) then
                x(i) = from_microseconds(self%i32(i) * ONE_DAY)
            else
                x(i) = from_microseconds(self%i64(i))
            end if
        end do
    end subroutine

    subroutine get_duration(self, x, valid, stat, errmsg)
        class(column_t), intent(in) :: self
        type(duration_t), allocatable, intent(out) :: x(:)
        logical, allocatable, intent(out), optional :: valid(:)
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        integer :: i

        call clear_error(stat)
        if (self%dtype /= DT_DURATION) then
            call bad_type(self, 'duration_t', stat, errmsg)
            return
        end if
        if (.not. nulls_ok(self, valid, stat, errmsg)) return
        allocate(x(self%nrows))
        do i = 1, self%nrows
            x(i) = duration_from(self%i64(i))
        end do
    end subroutine

    ! ---- Printing ----

    function format_value(self, i) result(s)
        !! Row i as text for display
        class(column_t), intent(in) :: self
        integer, intent(in) :: i
        character(:), allocatable :: s
        character(40) :: tmp
        integer :: n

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
        case (DT_DATE);     call format_date(int(self%i32(i), int64), tmp, n)
        case (DT_DATETIME); call format_datetime(self%i64(i), tmp, n)
        case (DT_DURATION); call format_duration(self%i64(i), tmp, n)
        case (DT_STRING)
            s = self%chars(self%offsets(i)+1:self%offsets(i+1))
            return
        end select
        s = trim(adjustl(tmp))
    end function

    function cells_of(self, rows, plain) result(cells)
        !! Some rows of a column as text for a table. Row 0 stands for some that are left out
        class(column_t), intent(in) :: self
        integer, intent(in) :: rows(:)
        logical, intent(in) :: plain
        type(cells_t) :: cells
        real(real64), allocatable :: x(:)
        integer :: k, decimals
        logical :: is_real, scientific

        is_real = self%dtype == DT_REAL32 .or. self%dtype == DT_REAL64
        cells%right = is_real .or. any(self%dtype == [DT_INT32, DT_INT64, DT_DURATION])
        cells%name%s = cut(self%name, plain)
        cells%dtype%s = dtype_name(self%dtype)
        cells%width = display_width(cells%name%s)
        if (.not. plain) cells%width = max(cells%width, len(cells%dtype%s))
        if (any(rows == 0)) cells%width = max(cells%width, merge(3, 1, plain))
        allocate(cells%rows(size(rows)))

        if (is_real) then
            allocate(x(size(rows)), source=0.0_real64)      ! Zeros don't affect the format
            do k = 1, size(rows)
                if (rows(k) == 0) cycle
                if (self%dtype == DT_REAL32) x(k) = self%r32(rows(k))
                if (self%dtype == DT_REAL64) x(k) = self%r64(rows(k))
            end do
            call choose_format(x, decimals, scientific)
        end if
        do k = 1, size(rows)
            if (rows(k) == 0) cycle
            if (.not. self%is_valid(rows(k))) then
                call cells%set(k, 'null')
            else if (is_real) then
                call cells%set(k, real_text(x(k), decimals, scientific))
            else if (self%dtype == DT_STRING) then
                call cells%set(k, cut(self%chars(self%offsets(rows(k))+1:self%offsets(rows(k)+1)), plain))
            else
                call cells%set(k, self%format_value(rows(k)))
            end if
        end do
    end function

    subroutine make_table(self, table, rows, style)
        !! A table with only this column
        class(column_t), intent(in) :: self
        type(table_t), intent(out) :: table
        integer, intent(in), optional :: rows
        character(*), intent(in) :: style
        character(20) :: n

        table%style = style
        table%rows = rows_to_show(self%nrows, rows)
        table%show = [1]
        allocate(table%columns(1))
        table%columns(1) = cells_of(self, table%rows, style == 'plain')
        write(n, '(i0)') self%nrows
        table%footer = '['//trim(n)//' rows]'
        if (self%nrows == 1) table%footer = '[1 row]'
    end subroutine

    subroutine print_column(self, rows, style, unit, stat, errmsg)
        class(column_t), intent(in) :: self
        integer, intent(in), optional :: rows
        character(*), intent(in), optional :: style
        integer, intent(in), optional :: unit
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        type(table_t) :: table
        character(:), allocatable :: how
        character(200) :: iomsg
        integer :: ios, out

        call clear_error(stat)
        how = default_style(unit)
        if (present(style)) how = style
        if (.not. is_style(how)) then
            call raise('there is no style called "'//how//'". Use box, plain or html', stat, errmsg)
            return
        end if
        out = output_unit
        if (present(unit)) out = unit
        call make_table(self, table, rows, how)
        if (IN_NOTEBOOK .and. how == 'html' .and. .not. present(unit)) then
            call show_table(table)
            return
        end if
        call write_table(table, out, iostat=ios, iomsg=iomsg)
        if (ios /= 0) call raise('printing: '//trim(iomsg), stat, errmsg)
    end subroutine

    subroutine write_column(self, unit, iotype, v_list, iostat, iomsg)
        class(column_t), intent(in) :: self
        integer, intent(in) :: unit
        character(*), intent(in) :: iotype
        integer, intent(in) :: v_list(:)
        integer, intent(out) :: iostat
        character(*), intent(inout) :: iomsg
        type(table_t) :: table
        if (IN_NOTEBOOK .and. unit == output_unit .and. iotype == 'LISTDIRECTED') then
            call make_table(self, table, style='html')
            call show_table(table)
            iostat = 0
            return
        end if
        call make_table(self, table, style='box')
        call write_table(table, unit, iotype, iostat, iomsg)
    end subroutine

end module

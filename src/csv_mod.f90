module csv_mod
    !! Read CSV files into dataframes.
    !!
    !! The file is read a chunk of rows at a time: find where the fields are, then convert
    !! them, while the text is still in the CPU cache. Each column's type is a guess from
    !! the chunks so far. If a later value doesn't fit, the column moves on to the next
    !! type. Integers become reals in place, but otherwise the text of the earlier values
    !! is needed again, so that column (and only that one) is read again from the start.
    !!
    !! With OpenMP, the file is first split into blocks, which are read separately (as
    !! above) and then joined together. A newline might be inside quotes, so where blocks
    !! start is also a guess. It's right if every block ends exactly where the next one
    !! starts. If that isn't so, or there's an error, start again with a single block. That
    !! way, neither the result nor the error can depend on the number of threads.
    use, intrinsic :: iso_fortran_env, only: int8, int64, real64
    use, intrinsic :: ieee_arithmetic, only: ieee_value, ieee_quiet_nan, ieee_positive_inf
    use column_mod, only: column_t, DT_NONE, DT_INT64, DT_REAL64, DT_LOGICAL, DT_STRING
    use dataframe_mod, only: DataFrame, move_columns
    use errors_mod, only: raise, clear_error
    use powers_mod, only: POWER_BITS
    !$ use omp_lib, only: omp_get_max_threads, omp_in_parallel
    implicit none
    private

    public :: read_csv

    character, parameter :: LF = achar(10), CR = achar(13), QUOTE = '"'

    ! For checking several characters at once, by treating them as an integer
    integer(int64), parameter :: ONES = int(z'0001010101010101', int64)
    integer(int64), parameter :: LFS = 10 * ONES, CRS = 13 * ONES
    logical, parameter :: LITTLE_ENDIAN = transfer(1_int64, 'a') == achar(1)

    type :: fields_t
        !! Where each field is in the text, for one chunk of rows
        integer(int64), allocatable :: first(:), last(:)
        integer(int64) :: n = 0         !! Number of fields
        integer :: nrows = 0            !! Number of rows in this chunk
        integer :: ncols = 0            !! 0 until the first row has been read
        integer(int64) :: position = 1  !! Where the next chunk starts
        integer(int64) :: limit = 0     !! Only read rows that start before this
        integer :: row = 0              !! Rows before this chunk, counting the header
    end type

    type :: builder_t
        !! A column that's being read. Arrays have room for the whole file
        character(:), allocatable :: name
        integer :: dtype = DT_NONE      !! DT_NONE until there's a value that isn't null
        logical :: fixed = .false.      !! The user chose the type
        logical :: active = .true.      !! Being read on this pass through the file
        logical :: restart = .false.    !! Needs reading again from the start, as `dtype`
        integer :: capacity = 0
        integer :: nrows = 0            !! Rows read so far
        integer :: null_count = 0
        logical :: minus_zero = .false. !! An integer was -0, which is different as a real
        integer(int64), allocatable :: i64(:)
        real(real64), allocatable :: r64(:)
        logical, allocatable :: bool(:)
        integer(int64), allocatable :: offsets(:)
        character(:), allocatable :: chars
        integer(int8), allocatable :: validity(:)
    end type

    type :: block_t
        !! Part of a file: the rows in text(first:limit-1)
        integer(int64) :: first = 1, limit = 1
        integer :: nrows = 0
        logical :: complete = .false.   !! It ended at the limit, not beyond it
        type(builder_t), allocatable :: builders(:)
        character(:), allocatable :: err
    end type

  contains

    function read_csv(path, delimiter, has_header, null_values, string_columns, &
                      real_columns, stat, errmsg) result(df)
        !! Read a CSV file. Each column gets the first of these types that fits all of its
        !! values: int64, real64, logical (true/false), string. Every value is checked, not
        !! just the first few rows. Quoted fields can contain delimiters, newlines and
        !! doubled quotes, but quoting doesn't affect the type.
        character(*), intent(in) :: path
        character, intent(in), optional :: delimiter
            !! Default is a comma
        logical, intent(in), optional :: has_header
            !! Default is true. If false, columns are called column_1, column_2...
        character(*), intent(in), optional :: null_values(:)
            !! Values to read as null, as well as empty fields. Default is ["NA"]
        character(*), intent(in), optional :: string_columns(:)
            !! Names of columns to keep as strings, e.g. for IDs with leading zeros
        character(*), intent(in), optional :: real_columns(:)
            !! Names of columns to read as real64, even if they only contain integers or
            !! nulls. It is an error if they contain anything that isn't a number
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        type(DataFrame) :: df

        character(:), allocatable :: text, err
        character :: delim
        type(column_t), allocatable :: columns(:)
        logical :: header

        call clear_error(stat)
        delim = ','
        if (present(delimiter)) delim = delimiter
        header = .true.
        if (present(has_header)) header = has_header
        err = ''

        call read_file(path, text, err)
        if (len(err) == 0) then
            if (present(null_values)) then
                call read_text(text, delim, header, null_values, string_columns, real_columns, columns, err)
            else
                call read_text(text, delim, header, ['NA'], string_columns, real_columns, columns, err)
            end if
        end if
        if (len(err) > 0) then
            call raise('reading "'//trim(path)//'": '//err, stat, errmsg)
            return
        end if
        call move_columns(columns, df, stat, errmsg)
    end function

    subroutine read_text(text, delim, header, null_values, string_columns, real_columns, columns, err)
        !! Turn the contents of a CSV file into columns
        character(*), intent(in) :: text
        character, intent(in) :: delim
        logical, intent(in) :: header
        character(*), intent(in) :: null_values(:)
        character(*), intent(in), optional :: string_columns(:), real_columns(:)
        type(column_t), allocatable, intent(out) :: columns(:)
        character(:), allocatable, intent(inout) :: err
        integer(int64), parameter :: MIN_BLOCK = 262144     ! Characters
        type(fields_t) :: f
        type(builder_t), allocatable :: builders(:)
        type(block_t), allocatable :: blocks(:)
        character(20) :: number
        integer(int64) :: start
        integer :: j, skip, threads, nblocks, attempt
        logical :: ok, has_quotes

        if (len(text) >= 3) then
            if (text(1:3) == char(239)//char(187)//char(191)) f%position = 4    ! UTF-8 byte order mark
        end if
        f%limit = len(text, int64) + 1
        call find_fields(text, delim, 1, f, err)
        if (len(err) == 0 .and. f%nrows == 0) err = 'the file is empty'
        if (len(err) > 0) return

        skip = merge(1, 0, header)
        if (header) then
            start = f%position
        else
            ! Go back to the start of the first row, but not to any blank lines before it
            start = f%first(1)
            if (start > 1) then
                if (text(start-1:start-1) == QUOTE) start = start - 1
            end if
        end if

        allocate(builders(f%ncols))
        do j = 1, f%ncols
            associate (b => builders(j))
                b%name = ''
                if (header) b%name = trim(adjustl(field(text, f, int(j, int64))))
                if (len(b%name) == 0) then
                    write(number, '(i0)') j
                    b%name = 'column_'//trim(number)
                end if
            end associate
        end do
        if (present(string_columns)) call fix_types(builders, string_columns, DT_STRING, err)
        if (present(real_columns)) call fix_types(builders, real_columns, DT_REAL64, err)
        if (len(err) > 0) return

        threads = 1
        !$ if (.not. omp_in_parallel()) threads = omp_get_max_threads()
        nblocks = 1
        ! Several blocks each, as some may take longer than others
        if (threads > 1) nblocks = int(min(4_int64 * threads, (len(text, int64) - start + 1) / MIN_BLOCK))

        ok = .false.
        if (nblocks > 1) then
            do attempt = 1, 2
                call split(text, start, nblocks, attempt == 1, blocks, has_quotes)
                call read_blocks(text, delim, skip, null_values, builders, blocks, ok)
                if (ok .or. .not. has_quotes) exit
            end do
        end if
        if (.not. ok) then
            if (allocated(blocks)) deallocate(blocks)
            allocate(blocks(1))
            blocks(1)%first = start
            blocks(1)%limit = len(text, int64) + 1
            call read_blocks(text, delim, skip, null_values, builders, blocks, ok)
            if (.not. ok) then
                err = blocks(1)%err
                return
            end if
        end if
        if (sum(int(blocks%nrows, int64)) > huge(1) - 1) then
            err = 'too many rows'
            return
        end if

        allocate(columns(f%ncols))
        do j = 1, f%ncols
            if (size(blocks) == 1) then
                call finish(blocks(1)%builders(j), columns(j))
            else
                call join(blocks, j, columns(j))
            end if
        end do
    end subroutine

    subroutine split(text, start, nblocks, use_quotes, blocks, has_quotes)
        !! Divide text(start:) into blocks of about the same size, that start at what look
        !! like the starts of rows. If use_quotes, newlines after an odd number of quotes
        !! are taken to be inside quotes. That's right unless there are stray quotes, as in
        !! `5" pipe`. If not, every newline is taken to be the end of a row
        character(*), intent(in) :: text
        integer(int64), intent(in) :: start
        integer, intent(in) :: nblocks
        logical, intent(in) :: use_quotes
        type(block_t), allocatable, intent(out) :: blocks(:)
        logical, intent(out) :: has_quotes
        integer(int64) :: bounds(nblocks + 1), quotes(nblocks), p
        integer :: k
        logical :: quoted(nblocks)

        do k = 1, nblocks + 1
            bounds(k) = start + (len(text, int64) - start + 1) * (k - 1) / nblocks
        end do
        !$omp parallel do schedule(static)
        do k = 1, nblocks
            quotes(k) = count_quotes(text(bounds(k):bounds(k+1)-1))
        end do
        !$omp end parallel do
        has_quotes = any(quotes > 0)
        do k = 1, nblocks
            quoted(k) = use_quotes .and. mod(sum(quotes(:k-1)), 2_int64) == 1
        end do

        allocate(blocks(nblocks))
        blocks(1)%first = start
        !$omp parallel do schedule(static) private(p)
        do k = 2, nblocks
            p = bounds(k)
            do while (p <= len(text, int64))
                if (use_quotes .and. text(p:p) == QUOTE) quoted(k) = .not. quoted(k)
                if (.not. quoted(k) .and. (text(p:p) == LF .or. text(p:p) == CR)) then
                    call skip_newline(text, p)
                    exit
                end if
                p = p + 1
            end do
            blocks(k)%first = p
        end do
        !$omp end parallel do
        do k = 1, nblocks - 1
            blocks(k)%limit = blocks(k+1)%first
        end do
        blocks(nblocks)%limit = len(text, int64) + 1
    end subroutine

    pure integer(int64) function count_quotes(text) result(n)
        !! Written so that the compiler can vectorise it
        character(*), intent(in) :: text
        integer(int64) :: i, first
        integer(int8) :: few
        n = 0
        do first = 1, len(text, int64), 100     ! Small enough that an int8 can't overflow
            few = 0
            do i = first, min(first + 99, len(text, int64))
                few = few + merge(1_int8, 0_int8, text(i:i) == QUOTE)
            end do
            n = n + few
        end do
    end function

    subroutine read_blocks(text, delim, skip, null_values, builders, blocks, ok)
        !! Read every block, and then make sure that they agree on the type of each column
        character(*), intent(in) :: text, null_values(:)
        character, intent(in) :: delim
        integer, intent(in) :: skip
        type(builder_t), intent(in) :: builders(:)      !! Empty columns to start from
        type(block_t), intent(inout) :: blocks(:)
        logical, intent(out) :: ok
        integer :: j, k, dtype
        logical :: again

        ok = .true.
        !$omp parallel do schedule(dynamic) if (size(blocks) > 1) reduction(.and.: ok)
        do k = 1, size(blocks)
            allocate(blocks(k)%builders, source=builders)
            call read_block(text, delim, skip, null_values, blocks(k))
            ok = ok .and. len(blocks(k)%err) == 0 .and. blocks(k)%complete
        end do
        !$omp end parallel do
        if (.not. ok .or. size(blocks) == 1) return

        again = .false.
        do j = 1, size(builders)
            dtype = DT_NONE
            do k = 1, size(blocks)
                dtype = common_type(dtype, blocks(k)%builders(j)%dtype)
            end do
            do k = 1, size(blocks)
                associate (b => blocks(k)%builders(j))
                    b%active = b%dtype /= dtype .and. b%dtype /= DT_NONE
                    ! These can be converted later, without needing the text
                    if (b%dtype == DT_INT64 .and. dtype == DT_REAL64) b%active = b%minus_zero
                    if (b%active) b%nrows = 0
                    b%dtype = dtype
                    again = again .or. b%active
                end associate
            end do
        end do
        if (.not. again) return
        !$omp parallel do schedule(dynamic)
        do k = 1, size(blocks)
            if (any(blocks(k)%builders%active)) call read_block(text, delim, skip, null_values, blocks(k))
        end do
        !$omp end parallel do
    end subroutine

    pure integer function common_type(a, b)
        !! The type for a column where some of it is type a and some is type b
        integer, intent(in) :: a, b
        if (a == b .or. b == DT_NONE) then
            common_type = a
        else if (a == DT_NONE) then
            common_type = b
        else if (min(a, b) == DT_INT64 .and. max(a, b) == DT_REAL64) then
            common_type = DT_REAL64
        else
            common_type = DT_STRING
        end if
    end function

    subroutine read_block(text, delim, skip, null_values, block)
        !! Read the active columns of one block
        character(*), intent(in) :: text, null_values(:)
        character, intent(in) :: delim
        integer, intent(in) :: skip
        type(block_t), intent(inout) :: block
        integer, parameter :: FIELDS_PER_CHUNK = 16384
        type(fields_t) :: f
        integer(int64) :: rows
        integer :: j, chunk

        block%err = ''
        rows = max_rows(text(block%first:block%limit-1))
        if (rows > huge(1) - 1) then
            block%err = 'too many rows'
            return
        end if
        block%builders%capacity = int(rows)

        f%ncols = size(block%builders)
        f%limit = block%limit
        ! A multiple of 8 rows, so that each chunk starts on a new byte in the validity bitmap
        chunk = max(FIELDS_PER_CHUNK / f%ncols / 8, 8) * 8
        do
            f%position = block%first
            f%row = skip
            do
                call find_fields(text, delim, chunk, f, block%err)
                if (len(block%err) > 0) return
                if (f%nrows == 0) exit
                do j = 1, f%ncols
                    if (.not. block%builders(j)%active .or. block%builders(j)%restart) cycle
                    call add_chunk(text, f, j, null_values, block%builders(j), block%err)
                    if (len(block%err) > 0) return
                end do
                f%row = f%row + f%nrows
            end do
            if (.not. any(block%builders%restart)) exit
            block%builders%active = block%builders%restart
            block%builders%restart = .false.
        end do
        block%nrows = f%row - skip
        block%complete = f%position == block%limit
    end subroutine

    subroutine join(blocks, j, column)
        !! Put together the parts of column j. The parts are deallocated along the way, to
        !! limit how much memory is needed
        type(block_t), intent(inout) :: blocks(:)
        integer, intent(in) :: j
        type(column_t), intent(out) :: column
        integer :: rows(size(blocks) + 1)               !! Rows before each block
        integer(int64) :: chars(size(blocks) + 1)       !! Characters before each block
        integer :: k, n

        rows(1) = 0
        chars(1) = 0
        do k = 1, size(blocks)
            associate (b => blocks(k)%builders(j))
                rows(k+1) = rows(k) + blocks(k)%nrows
                chars(k+1) = chars(k)
                if (allocated(b%offsets)) chars(k+1) = chars(k) + b%offsets(b%nrows+1)
                column%null_count = column%null_count + b%null_count
            end associate
        end do
        n = rows(size(rows))
        column%name = blocks(1)%builders(j)%name
        column%dtype = blocks(1)%builders(j)%dtype
        if (column%dtype == DT_NONE) column%dtype = DT_STRING       ! Everything is null
        column%nrows = n
        select case (column%dtype)
        case (DT_INT64);   allocate(column%i64(n))
        case (DT_REAL64);  allocate(column%r64(n))
        case (DT_LOGICAL); allocate(column%bool(n))
        case (DT_STRING)
            allocate(column%offsets(n + 1))
            column%offsets(1) = 0
            allocate(character(len=chars(size(chars))) :: column%chars)
        end select

        ! Blocks can share a byte of the bitmap, so this isn't in parallel
        if (column%null_count > 0) then
            allocate(column%validity((n + 7) / 8), source=0_int8)
            do k = 1, size(blocks)
                call join_validity(blocks(k)%builders(j), rows(k), column%validity)
            end do
        end if

        !$omp parallel do schedule(dynamic)
        do k = 1, size(blocks)
            call join_values(blocks(k)%builders(j), rows(k), chars(k), column)
        end do
        !$omp end parallel do
    end subroutine

    subroutine join_values(b, row, char, column)
        !! Copy a block's values to a column, after the first `row` rows and `char` characters
        type(builder_t), intent(inout) :: b
        integer, intent(in) :: row
        integer(int64), intent(in) :: char
        type(column_t), intent(inout) :: column
        integer :: last

        last = row + b%nrows
        select case (column%dtype)
        case (DT_INT64)
            if (allocated(b%i64)) then
                column%i64(row+1:last) = b%i64(:b%nrows)
            else
                column%i64(row+1:last) = 0      ! Nothing but nulls
            end if
        case (DT_REAL64)
            if (allocated(b%r64)) then
                column%r64(row+1:last) = b%r64(:b%nrows)
            else if (allocated(b%i64)) then
                column%r64(row+1:last) = real(b%i64(:b%nrows), real64)
            else
                column%r64(row+1:last) = 0
            end if
        case (DT_LOGICAL)
            if (allocated(b%bool)) then
                column%bool(row+1:last) = b%bool(:b%nrows)
            else
                column%bool(row+1:last) = .false.
            end if
        case (DT_STRING)
            if (allocated(b%offsets)) then
                column%offsets(row+2:last+1) = b%offsets(2:b%nrows+1) + char
                column%chars(char+1:char+b%offsets(b%nrows+1)) = b%chars(:b%offsets(b%nrows+1))
            else
                column%offsets(row+2:last+1) = char
            end if
        end select
        if (allocated(b%i64)) deallocate(b%i64)
        if (allocated(b%r64)) deallocate(b%r64)
        if (allocated(b%bool)) deallocate(b%bool)
        if (allocated(b%offsets)) deallocate(b%offsets)
        if (allocated(b%chars)) deallocate(b%chars)
    end subroutine

    subroutine join_validity(b, row, validity)
        !! Copy a block's validity bitmap to the bits after the first `row`
        type(builder_t), intent(in) :: b
        integer, intent(in) :: row
        integer(int8), intent(inout) :: validity(:)
        integer :: i, byte, shift, bits, rest

        shift = mod(row, 8)
        do i = 1, (b%nrows + 7) / 8
            if (allocated(b%validity)) then
                bits = iand(int(b%validity(i)), 255)
            else
                rest = min(8, b%nrows - 8 * (i - 1))        ! No nulls, so set every bit
                bits = ishft(1, rest) - 1
            end if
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

    subroutine fix_types(builders, names, dtype, err)
        !! Set the types of columns that the user chose
        type(builder_t), intent(inout) :: builders(:)
        character(*), intent(in) :: names(:)
        integer, intent(in) :: dtype
        character(:), allocatable, intent(inout) :: err
        integer :: j, k
        logical :: found

        do k = 1, size(names)
            if (len(err) > 0) return
            found = .false.
            do j = 1, size(builders)
                if (builders(j)%name /= names(k)) cycle
                found = .true.
                if (builders(j)%fixed .and. builders(j)%dtype /= dtype) then
                    err = 'column "'//trim(names(k))//'" is in both string_columns and real_columns'
                end if
                builders(j)%fixed = .true.
                builders(j)%dtype = dtype
            end do
            if (.not. found) err = 'no column called "'//trim(names(k))//'"'
        end do
    end subroutine

    pure integer(int64) function max_rows(text)
        !! The most rows that there could be. This is exact unless there are blank lines or
        !! newlines in quotes. It's written so that the compiler can vectorise it
        character(*), intent(in) :: text
        integer(int64) :: i, n, first, last
        integer(int8) :: lines
        character :: c, previous

        max_rows = 0
        n = len(text, int64)
        if (n == 0) return
        if (text(1:1) == LF .or. text(1:1) == CR) max_rows = 1
        do first = 2, n, 100        ! Small enough that an int8 can't overflow
            last = min(first + 99, n)
            lines = 0
            do i = first, last
                c = text(i:i)
                previous = text(i-1:i-1)
                lines = lines + merge(1_int8, 0_int8, c == CR .or. (c == LF .and. previous /= CR))
            end do
            max_rows = max_rows + lines
        end do
        if (text(n:n) /= LF .and. text(n:n) /= CR) max_rows = max_rows + 1
    end function

    subroutine read_file(path, text, err)
        !! Read a whole file into memory
        character(*), intent(in) :: path
        character(:), allocatable, intent(out) :: text
        character(:), allocatable, intent(inout) :: err
        character(200) :: msg
        integer(int64) :: n
        integer :: unit, ios

        msg = ''
        open(newunit=unit, file=path, access='stream', form='unformatted', status='old', &
             action='read', iostat=ios, iomsg=msg)
        if (ios /= 0) then
            err = trim(msg)
            return
        end if
        inquire(unit=unit, size=n)
        if (n < 0) then
            err = 'cannot find the size of the file'
        else
            allocate(character(len=n) :: text)
            if (n > 0) read(unit, iostat=ios, iomsg=msg) text
            if (ios /= 0) err = trim(msg)
        end if
        close(unit)
    end subroutine

    subroutine find_fields(text, delim, chunk, f, err)
        !! Find the start and end of every field in the next `chunk` rows
        character(*), intent(in) :: text
        character, intent(in) :: delim
        integer, intent(in) :: chunk
        type(fields_t), intent(inout) :: f
        character(:), allocatable, intent(inout) :: err
        integer(int64) :: p, n, first, last
        integer :: in_row
        integer(int64) :: delims, word
        logical :: more

        if (.not. allocated(f%first)) allocate(f%first(1024), f%last(1024))
        f%n = 0
        f%nrows = 0
        n = len(text, int64)
        delims = iachar(delim) * ONES
        p = f%position

        do while (p < f%limit .and. f%nrows < chunk)
            ! Blank lines are skipped, unless there's one column, when they are a null
            if ((text(p:p) == LF .or. text(p:p) == CR) .and. f%ncols /= 1) then
                call skip_newline(text, p)
                cycle
            end if

            in_row = 0
            more = .true.
            do while (more)
                if (p > n) then
                    first = p               ! Delimiter was the last character in the file
                    last = p - 1
                else if (text(p:p) == QUOTE) then
                    first = p + 1
                    p = p + 1
                    do
                        if (p > n) then
                            err = 'unclosed quote in '//trim(row_label())
                            return
                        end if
                        if (text(p:p) == QUOTE) then
                            if (p == n) exit
                            if (text(p+1:p+1) /= QUOTE) exit
                            p = p + 1
                        end if
                        p = p + 1
                    end do
                    last = p - 1
                    p = p + 1
                    if (p <= n) then
                        if (.not. ends_field(text(p:p))) then
                            err = 'text after a closing quote in '//trim(row_label())
                            return
                        end if
                    end if
                else
                    first = p
                    do while (LITTLE_ENDIAN .and. p + 7 <= n)
                        word = transfer(text(p:p+7), word)
                        word = ior(ior(matches(word, delims), matches(word, LFS)), matches(word, CRS))
                        if (word /= 0) then
                            p = p + trailz(word) / 8
                            exit
                        end if
                        p = p + 7
                    end do
                    do while (p <= n)
                        if (ends_field(text(p:p))) exit
                        p = p + 1
                    end do
                    last = p - 1
                end if
                call add_field()
                in_row = in_row + 1

                more = .false.
                if (p <= n) then
                    if (text(p:p) == delim) then
                        more = .true.
                        p = p + 1
                    else
                        call skip_newline(text, p)
                    end if
                end if
            end do

            if (f%ncols == 0) f%ncols = in_row
            if (in_row /= f%ncols) then
                err = trim(row_label())//' has a different number of fields to the first row'
                return
            end if
            f%nrows = f%nrows + 1
        end do
        f%position = p

      contains

        pure logical function ends_field(c)
            character, intent(in) :: c
            ends_field = c == delim .or. c == LF .or. c == CR
        end function

        subroutine add_field()
            integer(int64), allocatable :: tmp(:)
            if (f%n == size(f%first, kind=int64)) then
                allocate(tmp(2*f%n))
                tmp(1:f%n) = f%first
                call move_alloc(tmp, f%first)
                allocate(tmp(2*f%n))
                tmp(1:f%n) = f%last
                call move_alloc(tmp, f%last)
            end if
            f%n = f%n + 1
            f%first(f%n) = first
            f%last(f%n) = last
        end subroutine

        function row_label() result(s)
            !! Rows are counted from the header, ignoring blank lines
            character(20) :: s
            write(s, '(a,i0)') 'row ', f%row + f%nrows + 1
        end function

    end subroutine

    pure subroutine skip_newline(text, p)
        !! Move past LF, CR or CRLF
        character(*), intent(in) :: text
        integer(int64), intent(inout) :: p
        if (text(p:p) == CR .and. p < len(text, int64)) then
            if (text(p+1:p+1) == LF) p = p + 1
        end if
        p = p + 1
    end subroutine

    pure integer(int64) function matches(word, pattern)
        !! Set the top bit of each of the first 7 bytes in word that equals that byte of
        !! pattern. Leaving out the 8th byte means the addition can't overflow
        integer(int64), intent(in) :: word, pattern
        integer(int64), parameter :: LOW_BITS = 127 * ONES
        matches = ieor(word, pattern)
        matches = iand(not(ior(iand(matches, LOW_BITS) + LOW_BITS, matches)), 128 * ONES)
    end function

    pure logical function is_escaped(text, f, k)
        !! Does field k contain "" that stands for "? Only quoted fields can
        character(*), intent(in) :: text
        type(fields_t), intent(in) :: f
        integer(int64), intent(in) :: k
        is_escaped = .false.
        if (f%first(k) == 1) return
        if (text(f%first(k)-1:f%first(k)-1) /= QUOTE) return
        is_escaped = index(text(f%first(k):f%last(k)), QUOTE) > 0
    end function

    function field(text, f, k) result(s)
        !! The contents of field k, with doubled quotes replaced. Don't use this, or any
        !! function that returns an allocatable character, in a parallel region: gfortran
        !! keeps the length in a variable that all of the threads share
        character(*), intent(in) :: text
        type(fields_t), intent(in) :: f
        integer(int64), intent(in) :: k
        character(:), allocatable :: s
        integer(int64) :: n

        s = text(f%first(k):f%last(k))
        if (.not. is_escaped(text, f, k)) return
        call copy_escaped(text(f%first(k):f%last(k)), s, n)
        s = s(:n)
    end function

    pure subroutine copy_escaped(from, to, n)
        !! Copy text, replacing doubled quotes. n is the resulting length
        character(*), intent(in) :: from
        character(*), intent(inout) :: to
        integer(int64), intent(out) :: n
        integer(int64) :: i
        n = 0
        i = 1
        do while (i <= len(from, int64))
            n = n + 1
            to(n:n) = from(i:i)
            if (from(i:i) == QUOTE) i = i + 1
            i = i + 1
        end do
    end subroutine

    subroutine add_chunk(text, f, j, null_values, b, err)
        !! Convert the fields in column j and add them to the end of a column
        character(*), intent(in) :: text, null_values(:)
        type(fields_t), intent(in) :: f
        integer, intent(in) :: j
        type(builder_t), intent(inout) :: b
        character(:), allocatable, intent(inout) :: err
        integer(int64) :: first(f%nrows), last(f%nrows)
        logical :: valid(f%nrows), ok
        integer :: bad

        call find_values(text, f, j, null_values, first, last, valid)
        if (b%nrows == 0) call reset(b)
        if (b%dtype == DT_NONE .and. any(valid)) call change_type(b, DT_INT64)
        do
            select case (b%dtype)
            case (DT_NONE)      ! Nothing but nulls so far
                ok = .true.
            case (DT_INT64)
                call add_integers(text, first, last, valid, b, ok)
                if (.not. ok) call change_type(b, DT_REAL64)
            case (DT_REAL64)
                call add_reals(text, first, last, valid, b%r64(b%nrows+1:b%nrows+f%nrows), bad)
                ok = bad == 0
                if (.not. ok .and. b%fixed) then
                    call bad_value(text(first(bad):last(bad)), f%row + bad)
                    return
                end if
                if (.not. ok) call change_type(b, merge(DT_STRING, DT_LOGICAL, has_values(b)))
            case (DT_LOGICAL)
                call add_logicals(text, first, last, valid, b%bool(b%nrows+1:b%nrows+f%nrows), ok)
                if (.not. ok) call change_type(b, DT_STRING)
            case (DT_STRING)
                call add_strings(text, f, j, valid, b)
                ok = .true.
            end select
            if (b%restart) return
            if (ok) exit
        end do
        call add_validity(valid, b)
        b%nrows = b%nrows + f%nrows

      contains

        subroutine bad_value(value, row)
            character(*), intent(in) :: value
            integer, intent(in) :: row
            character(20) :: number
            write(number, '(i0)') row
            err = 'row '//trim(number)//', column "'//b%name//'": "'//value(:min(len(value), 50))//'" is not a number'
        end subroutine

    end subroutine

    pure logical function has_values(b)
        !! Has the column had anything other than nulls so far?
        type(builder_t), intent(in) :: b
        has_values = b%nrows > b%null_count
    end function

    subroutine reset(b)
        !! Get ready to read a column from the start
        type(builder_t), intent(inout) :: b
        if (allocated(b%i64)) deallocate(b%i64)
        if (allocated(b%r64)) deallocate(b%r64)
        if (allocated(b%bool)) deallocate(b%bool)
        if (allocated(b%offsets)) deallocate(b%offsets)
        if (allocated(b%chars)) deallocate(b%chars)
        if (allocated(b%validity)) deallocate(b%validity)
        b%null_count = 0
        if (b%dtype /= DT_NONE) call change_type(b, b%dtype)
    end subroutine

    subroutine change_type(b, dtype)
        !! Move on to another type, keeping the rows that have already been read. If that
        !! can't be done, the column will be read again from the start
        type(builder_t), intent(inout) :: b
        integer, intent(in) :: dtype

        b%dtype = dtype
        if (has_values(b)) b%restart = dtype /= DT_REAL64 .or. b%minus_zero
        if (b%restart) then
            b%nrows = 0
            return
        end if
        select case (dtype)
        case (DT_INT64)
            allocate(b%i64(b%capacity))
            b%i64(:b%nrows) = 0
        case (DT_REAL64)
            allocate(b%r64(b%capacity))
            if (allocated(b%i64)) then
                b%r64(:b%nrows) = real(b%i64(:b%nrows), real64)
                deallocate(b%i64)
            end if
        case (DT_LOGICAL)
            if (allocated(b%r64)) deallocate(b%r64)
            allocate(b%bool(b%capacity))
            b%bool(:b%nrows) = .false.
        case (DT_STRING)
            if (allocated(b%bool)) deallocate(b%bool)
            allocate(b%offsets(b%capacity + 1))
            b%offsets(:b%nrows+1) = 0
            allocate(character(len=0) :: b%chars)
        end select
    end subroutine

    subroutine find_values(text, f, j, null_values, first, last, valid)
        !! Find the values in column j, ignoring blanks around them, and which are null
        character(*), intent(in) :: text, null_values(:)
        type(fields_t), intent(in) :: f
        integer, intent(in) :: j
        integer(int64), intent(out) :: first(:), last(:)
        logical, intent(out) :: valid(:)
        integer(int64) :: k, a, z
        integer :: i, m

        k = j
        do i = 1, f%nrows
            a = f%first(k)
            z = f%last(k)
            do while (a <= z)
                if (text(a:a) /= ' ') exit
                a = a + 1
            end do
            do while (z >= a)
                if (text(z:z) /= ' ') exit
                z = z - 1
            end do
            first(i) = a
            last(i) = z
            valid(i) = a <= z
            k = k + f%ncols
        end do
        if (len(null_values) == 0) return
        do m = 1, size(null_values)
            do i = 1, f%nrows
                if (.not. valid(i)) cycle
                ! Comparing the first character is much quicker, and is usually enough
                if (text(first(i):first(i)) /= null_values(m)(1:1)) cycle
                if (text(first(i):last(i)) == null_values(m)) valid(i) = .false.
            end do
        end do
    end subroutine

    subroutine add_integers(text, first, last, valid, b, ok)
        character(*), intent(in) :: text
        integer(int64), intent(in) :: first(:), last(:)
        logical, intent(in) :: valid(:)
        type(builder_t), intent(inout) :: b
        logical, intent(out) :: ok
        integer(int64) :: x
        integer :: i

        ok = .true.
        do i = 1, size(valid)
            x = 0
            if (valid(i)) then
                call parse_int(text(first(i):last(i)), x, ok)
                if (.not. ok) return
                if (x == 0) b%minus_zero = b%minus_zero .or. text(first(i):first(i)) == '-'
            end if
            b%i64(b%nrows+i) = x
        end do
    end subroutine

    subroutine add_reals(text, first, last, valid, x, bad)
        character(*), intent(in) :: text
        integer(int64), intent(in) :: first(:), last(:)
        logical, intent(in) :: valid(:)
        real(real64), intent(inout) :: x(:)
        integer, intent(out) :: bad         !! The first value that isn't a real, or 0
        integer :: i
        logical :: ok

        bad = 0
        do i = 1, size(valid)
            x(i) = 0
            if (.not. valid(i)) cycle
            call parse_real(text(first(i):last(i)), x(i), ok)
            if (ok) cycle
            bad = i
            return
        end do
    end subroutine

    subroutine add_logicals(text, first, last, valid, x, ok)
        character(*), intent(in) :: text
        integer(int64), intent(in) :: first(:), last(:)
        logical, intent(in) :: valid(:)
        logical, intent(inout) :: x(:)
        logical, intent(out) :: ok
        integer :: i

        ok = .true.
        do i = 1, size(valid)
            x(i) = .false.
            if (valid(i)) call parse_logical(text(first(i):last(i)), x(i), ok)
            if (.not. ok) return
        end do
    end subroutine

    subroutine add_strings(text, f, j, valid, b)
        !! Strings keep any blanks around them
        character(*), intent(in) :: text
        type(fields_t), intent(in) :: f
        integer, intent(in) :: j
        logical, intent(in) :: valid(:)
        type(builder_t), intent(inout) :: b
        character(:), allocatable :: tmp
        integer(int64) :: k, used, need, n
        integer :: i

        ! Make sure there's room, before doubled quotes are replaced
        used = b%offsets(b%nrows+1)
        need = used
        k = j
        do i = 1, f%nrows
            need = need + f%last(k) - f%first(k) + 1
            k = k + f%ncols
        end do
        if (need > len(b%chars, int64)) then
            ! Allow for the whole file, if the rest is like what's been read so far
            n = need + need / 4 + int(1.05_real64 * need * (real(b%capacity, real64) / (b%nrows + f%nrows)), int64)
            allocate(character(len=min(n, need + len(text, int64))) :: tmp)
            tmp(:used) = b%chars(:used)
            call move_alloc(tmp, b%chars)
        end if

        k = j
        do i = 1, f%nrows
            if (valid(i)) then
                if (is_escaped(text, f, k)) then
                    call copy_escaped(text(f%first(k):f%last(k)), b%chars(used+1:), n)
                else
                    n = f%last(k) - f%first(k) + 1
                    b%chars(used+1:used+n) = text(f%first(k):f%last(k))
                end if
                used = used + n
            end if
            b%offsets(b%nrows+i+1) = used
            k = k + f%ncols
        end do
    end subroutine

    subroutine add_validity(valid, b)
        !! Add to the validity bitmap, creating it at the first null. b%nrows must be a
        !! multiple of 8
        logical, intent(in) :: valid(:)
        type(builder_t), intent(inout) :: b
        integer :: i, byte, bits, nulls

        nulls = count(.not. valid)
        if (nulls == 0 .and. .not. allocated(b%validity)) return
        if (.not. allocated(b%validity)) then
            allocate(b%validity((b%capacity + 7) / 8))
            b%validity(:b%nrows/8) = -1_int8        ! All bits set
        end if
        b%null_count = b%null_count + nulls
        byte = b%nrows / 8
        do i = 1, size(valid), 8
            byte = byte + 1
            bits = pack_bits(valid(i:min(i+7, size(valid))))
            b%validity(byte) = to_int8(bits)
        end do
    end subroutine

    pure integer function pack_bits(valid) result(bits)
        logical, intent(in) :: valid(:)
        integer :: i
        bits = 0
        do i = 1, size(valid)
            bits = ior(bits, merge(ishft(1, i - 1), 0, valid(i)))
        end do
    end function

    subroutine finish(b, column)
        !! Hand the data over to a column
        type(builder_t), intent(inout) :: b
        type(column_t), intent(out) :: column
        integer(int64) :: used

        if (b%nrows == 0) call reset(b)
        if (b%dtype == DT_NONE) call change_type(b, DT_STRING)      ! Everything is null
        column%name = b%name
        column%dtype = b%dtype
        column%nrows = b%nrows
        column%null_count = b%null_count
        if (b%nrows < b%capacity) then
            if (allocated(b%i64)) b%i64 = b%i64(:b%nrows)
            if (allocated(b%r64)) b%r64 = b%r64(:b%nrows)
            if (allocated(b%bool)) b%bool = b%bool(:b%nrows)
            if (allocated(b%offsets)) b%offsets = b%offsets(:b%nrows+1)
            if (allocated(b%validity)) b%validity = b%validity(:(b%nrows+7)/8)
        end if
        if (allocated(b%chars)) then
            used = b%offsets(b%nrows+1)
            allocate(character(len=used) :: column%chars)
            column%chars(:) = b%chars(:used)
            deallocate(b%chars)
        end if
        call move_alloc(b%i64, column%i64)
        call move_alloc(b%r64, column%r64)
        call move_alloc(b%bool, column%bool)
        call move_alloc(b%offsets, column%offsets)
        call move_alloc(b%validity, column%validity)
    end subroutine

    pure subroutine parse_int(s, x, ok)
        !! Fails if s isn't an integer or is too big for int64
        character(*), intent(in) :: s
        integer(int64), intent(out) :: x
        logical, intent(out) :: ok
        integer(int64), parameter :: lowest = -huge(1_int64) - 1
        integer :: i, start, digit

        x = 0
        ok = .false.
        start = 1
        if (s(1:1) == '-' .or. s(1:1) == '+') start = 2
        if (start > len(s)) return
        if (len(s) <= 18) then      ! Can't be too big, so there's no need to check
            do i = start, len(s)
                digit = iachar(s(i:i)) - iachar('0')
                if (digit < 0 .or. digit > 9) return
                x = 10*x + digit
            end do
            if (s(1:1) == '-') x = -x
            ok = .true.
            return
        end if
        ! Count down from zero, as int64 has one more negative value than positive
        do i = start, len(s)
            digit = iachar(s(i:i)) - iachar('0')
            if (digit < 0 .or. digit > 9) return
            if (x < (lowest + digit) / 10) return
            x = 10*x - digit
        end do
        if (s(1:1) /= '-') then
            if (x == lowest) return
            x = -x
        end if
        ok = .true.
    end subroutine

    subroutine parse_real(s, x, ok)
        !! Fortran's own read is slow, and accepts things that aren't numbers (such as
        !! "1/2"), so check the syntax here and only use read if nothing else is certain
        character(*), intent(in) :: s
        real(real64), intent(out) :: x
        logical, intent(out) :: ok
        real(real64), parameter :: powers(0:22) = [1e0_real64, 1e1_real64, 1e2_real64, &
            1e3_real64, 1e4_real64, 1e5_real64, 1e6_real64, 1e7_real64, 1e8_real64, &
            1e9_real64, 1e10_real64, 1e11_real64, 1e12_real64, 1e13_real64, 1e14_real64, &
            1e15_real64, 1e16_real64, 1e17_real64, 1e18_real64, 1e19_real64, 1e20_real64, &
            1e21_real64, 1e22_real64]
        integer(int64) :: mantissa
        integer :: i, start, digit, ndigits, significant, decimals, exponent, sign_exp
        logical :: point

        x = 0
        ok = .false.
        start = 1
        if (s(1:1) == '-' .or. s(1:1) == '+') start = 2

        ! Most numbers are up to 15 digits with maybe a decimal point
        if (len(s) <= 16) then
            mantissa = 0
            do i = start, len(s)
                digit = iachar(s(i:i)) - iachar('0')
                if (digit < 0 .or. digit > 9) exit
                mantissa = 10*mantissa + digit
            end do
            ndigits = i - start
            decimals = 0
            if (i <= len(s)) then
                if (s(i:i) == '.') then
                    do i = i + 1, len(s)
                        digit = iachar(s(i:i)) - iachar('0')
                        if (digit < 0 .or. digit > 9) exit
                        mantissa = 10*mantissa + digit
                        decimals = decimals + 1
                    end do
                end if
            end if
            if (i > len(s) .and. ndigits + decimals > 0 .and. mantissa < 10_int64**15) then
                x = real(mantissa, real64) / powers(decimals)
                if (s(1:1) == '-') x = -x
                ok = .true.
                return
            end if
        end if

        mantissa = 0
        ndigits = 0
        significant = 0
        decimals = 0
        point = .false.
        do i = start, len(s)
            digit = iachar(s(i:i)) - iachar('0')
            if (digit >= 0 .and. digit <= 9) then
                ndigits = ndigits + 1
                if (point) decimals = decimals + 1
                if (significant > 0 .or. digit > 0) significant = significant + 1
                if (significant <= 18) mantissa = 10*mantissa + digit
            else if (s(i:i) == '.' .and. .not. point) then
                point = .true.
            else
                exit
            end if
        end do
        if (ndigits == 0) then
            select case (lower(s(start:)))
            case ('nan')
                x = ieee_value(x, ieee_quiet_nan)
                ok = .true.
            case ('inf', 'infinity')
                x = ieee_value(x, ieee_positive_inf)
                if (s(1:1) == '-') x = -x
                ok = .true.
            end select
            return
        end if

        exponent = 0
        if (i <= len(s)) then
            if (scan(s(i:i), 'eEdD') == 0) return
            i = i + 1
            sign_exp = 1
            if (i <= len(s)) then
                if (s(i:i) == '-') sign_exp = -1
                if (s(i:i) == '-' .or. s(i:i) == '+') i = i + 1
            end if
            if (i > len(s)) return
            do i = i, len(s)
                digit = iachar(s(i:i)) - iachar('0')
                if (digit < 0 .or. digit > 9) return
                exponent = min(10*exponent + digit, 100000)
            end do
            exponent = sign_exp * exponent
        end if
        exponent = exponent - decimals

        ! With up to 15 digits and a power of ten up to 22, both are exact in real64, so
        ! one operation gives the correctly rounded answer
        if (significant <= 15 .and. abs(exponent) <= 22) then
            x = real(mantissa, real64)
            if (exponent >= 0) then
                x = x * powers(exponent)
            else
                x = x / powers(-exponent)
            end if
            if (s(1:1) == '-') x = -x
            ok = .true.
            return
        end if

        if (significant <= 18 .and. mantissa > 0 .and. exponent >= lbound(POWER_BITS, 1) &
                .and. exponent <= ubound(POWER_BITS, 1)) then
            call scale_by_ten(mantissa, exponent, x, ok)
            if (ok) then
                if (s(1:1) == '-') x = -x
                return
            end if
        end if
        call read_real(s, x, ok)
    end subroutine

    pure subroutine scale_by_ten(mantissa, exponent, x, ok)
        !! The closest real64 to mantissa * 10**exponent, for mantissas from 1 to 10**18. This
        !! is the Eisel-Lemire method, but gives up (ok is false) in the few cases in every
        !! thousand where the rounding isn't certain, rather than working them out
        integer(int64), intent(in) :: mantissa
        integer, intent(in) :: exponent
        real(real64), intent(out) :: x
        logical, intent(out) :: ok
        integer(int64), parameter :: LOW = 2_int64**31 - 1
        integer(int64) :: a, a1, a2, b1, b2, middle, product
        integer :: shift

        ! Multiply the first 62 bits of each number, keeping the first 62 of the answer.
        ! Working in halves of 31 bits means that nothing can overflow
        shift = leadz(mantissa) - 2
        a = shiftl(mantissa, shift)
        a1 = shiftr(a, 31)
        a2 = iand(a, LOW)
        b1 = shiftr(POWER_BITS(exponent), 31)
        b2 = iand(POWER_BITS(exponent), LOW)
        middle = a1*b2 + a2*b1 + shiftr(a2*b2, 31)
        product = a1*b1 + shiftr(middle, 31)

        ! Rounding the power and the product down makes this too small, but by less than 2.
        ! If rounding to real64 gives the same answer at both ends, that must be the right one
        x = real(product, real64)
        ok = x == real(product + 2, real64)
        x = scale(x, shifta(217706*exponent, 16) + 1 - shift)
    end subroutine

    subroutine read_real(s, x, ok)
        !! Fortran's own read. Intel's looks past the end of the string if there isn't a
        !! blank there, which can make it round the wrong way
        character(*), intent(in) :: s
        real(real64), intent(inout) :: x
        logical, intent(out) :: ok
        character(len(s) + 1) :: padded
        integer :: ios
        padded = s
        read(padded, *, iostat=ios) x
        ok = ios == 0
    end subroutine

    pure subroutine parse_logical(s, x, ok)
        character(*), intent(in) :: s
        logical, intent(out) :: x, ok
        x = lower(s) == 'true'
        ok = x .or. lower(s) == 'false'
    end subroutine

    pure function lower(s) result(t)
        !! Lower case copy of the first 8 characters, plus one so longer strings don't match
        character(*), intent(in) :: s
        character(9) :: t
        integer :: i
        t = s
        do i = 1, len(t)
            if (t(i:i) >= 'A' .and. t(i:i) <= 'Z') t(i:i) = achar(iachar(t(i:i)) + 32)
        end do
    end function

end module

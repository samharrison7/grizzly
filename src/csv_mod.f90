module csv_mod
    !! Read CSV files into dataframes.
    !!
    !! The file is read a chunk of rows at a time: find where the fields are, then convert
    !! them, while the text is still in the CPU cache. Each column's type is a guess from
    !! the chunks so far. If a later value doesn't fit, the column moves on to the next
    !! type. Integers become reals in place, but otherwise the text of the earlier values
    !! is needed again, so that column (and only that one) is read again from the start.
    use, intrinsic :: iso_fortran_env, only: int8, int64, real64
    use, intrinsic :: ieee_arithmetic, only: ieee_value, ieee_quiet_nan, ieee_positive_inf
    use column_mod, only: column_t, DT_NONE, DT_INT64, DT_REAL64, DT_LOGICAL, DT_STRING
    use dataframe_mod, only: DataFrame, move_columns
    use errors_mod, only: raise, clear_error
    implicit none
    private

    public :: read_csv

    character, parameter :: LF = achar(10), CR = achar(13), QUOTE = '"'

    ! For checking several characters at once, by treating them as an integer
    integer(int64), parameter :: ONES = int(z'0001010101010101', int64)
    integer(int64), parameter :: LFS = 10 * ONES, CRS = 13 * ONES
    logical, parameter :: LITTLE_ENDIAN = transfer(1_int64, 'a') == achar(1)

    ! A real that can hold any int64 exactly, if there is one, otherwise real64. It's 80-bit
    ! on x86 and 128-bit on most other machines
    integer, parameter :: LONG = selected_real_kind(18)
    integer, parameter :: WIDE = merge(LONG, real64, LONG > 0)
    integer :: power
    real(WIDE), parameter :: WIDE_POWERS(0:27) = [(real(10, WIDE)**power, power = 0, 27)]

    type :: fields_t
        !! Where each field is in the text, for one chunk of rows
        integer(int64), allocatable :: first(:), last(:)
        integer(int64) :: n = 0         !! Number of fields
        integer :: nrows = 0            !! Number of rows in this chunk
        integer :: ncols = 0            !! 0 until the first row has been read
        integer(int64) :: position = 1  !! Where the next chunk starts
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
        integer, parameter :: FIELDS_PER_CHUNK = 16384
        type(fields_t) :: f
        type(builder_t), allocatable :: builders(:)
        character(20) :: number
        integer(int64) :: start, rows
        integer :: j, chunk, skip

        if (len(text) >= 3) then
            if (text(1:3) == char(239)//char(187)//char(191)) f%position = 4    ! UTF-8 byte order mark
        end if
        start = f%position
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
        rows = max_rows(text(start:))
        if (rows > huge(1) - 1) then
            err = 'too many rows'
            return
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
                b%capacity = int(rows)
            end associate
        end do
        if (present(string_columns)) call fix_types(builders, string_columns, DT_STRING, err)
        if (present(real_columns)) call fix_types(builders, real_columns, DT_REAL64, err)
        if (len(err) > 0) return

        ! A multiple of 8 rows, so that each chunk starts on a new byte in the validity bitmap
        chunk = max(FIELDS_PER_CHUNK / f%ncols / 8, 8) * 8
        do
            f%position = start
            f%row = skip
            do
                call find_fields(text, delim, chunk, f, err)
                if (len(err) > 0) return
                if (f%nrows == 0) exit
                do j = 1, f%ncols
                    if (.not. builders(j)%active .or. builders(j)%restart) cycle
                    call add_chunk(text, f, j, null_values, builders(j), err)
                    if (len(err) > 0) return
                end do
                f%row = f%row + f%nrows
            end do
            if (.not. any(builders%restart)) exit
            builders%active = builders%restart
            builders%restart = .false.
        end do

        allocate(columns(f%ncols))
        do j = 1, f%ncols
            call finish(builders(j), columns(j))
        end do
    end subroutine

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

        do while (p <= n .and. f%nrows < chunk)
            ! Blank lines are skipped, unless there's one column, when they are a null
            if ((text(p:p) == LF .or. text(p:p) == CR) .and. f%ncols /= 1) then
                call skip_newline()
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
                            err = 'unclosed quote in '//row_label()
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
                            err = 'text after a closing quote in '//row_label()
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
                        call skip_newline()
                    end if
                end if
            end do

            if (f%ncols == 0) f%ncols = in_row
            if (in_row /= f%ncols) then
                err = row_label()//' has a different number of fields to the first row'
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

        subroutine skip_newline()
            !! Move past LF, CR or CRLF
            if (text(p:p) == CR .and. p < n) then
                if (text(p+1:p+1) == LF) p = p + 1
            end if
            p = p + 1
        end subroutine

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
            character(:), allocatable :: s
            character(20) :: tmp
            write(tmp, '(i0)') f%row + f%nrows + 1
            s = 'row '//trim(tmp)
        end function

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
        !! The contents of field k, with doubled quotes replaced
        character(*), intent(in) :: text
        type(fields_t), intent(in) :: f
        integer(int64), intent(in) :: k
        character(:), allocatable :: s
        integer(int64) :: i, n

        s = text(f%first(k):f%last(k))
        if (.not. is_escaped(text, f, k)) return
        n = 0
        i = 1
        do while (i <= len(s))
            n = n + 1
            s(n:n) = s(i:i)
            if (s(i:i) == QUOTE) i = i + 1
            i = i + 1
        end do
        s = s(1:n)
    end function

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
        character(:), allocatable :: tmp, s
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
                    s = field(text, f, k)
                    n = len(s, int64)
                    b%chars(used+1:used+n) = s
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
            b%validity(byte) = int(merge(bits - 256, bits, bits > 127), int8)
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
        !! "1/2"), so check the syntax here and only use read for the harder cases
        character(*), intent(in) :: s
        real(real64), intent(out) :: x
        logical, intent(out) :: ok
        real(real64), parameter :: powers(0:22) = [1e0_real64, 1e1_real64, 1e2_real64, &
            1e3_real64, 1e4_real64, 1e5_real64, 1e6_real64, 1e7_real64, 1e8_real64, &
            1e9_real64, 1e10_real64, 1e11_real64, 1e12_real64, 1e13_real64, 1e14_real64, &
            1e15_real64, 1e16_real64, 1e17_real64, 1e18_real64, 1e19_real64, 1e20_real64, &
            1e21_real64, 1e22_real64]
        integer(int64) :: mantissa
        integer :: i, start, digit, ndigits, significant, decimals, exponent, sign_exp, ios
        logical :: point
        real(WIDE) :: long_x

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

        ! The same idea in higher precision, for up to 18 digits. Rounding to real64 is then a
        ! second rounding, which could go the wrong way if the first landed about halfway
        ! between two real64s. If so, nudging it up and down gives different answers
        if (digits(1.0_WIDE) >= 63 .and. significant <= 18 .and. abs(exponent) <= 27) then
            long_x = real(mantissa, WIDE)
            if (exponent >= 0) then
                long_x = long_x * WIDE_POWERS(exponent)
            else
                long_x = long_x / WIDE_POWERS(-exponent)
            end if
            x = real(long_x * (1 + epsilon(long_x)), real64)
            if (x == real(long_x * (1 - epsilon(long_x)), real64)) then
                if (s(1:1) == '-') x = -x
                ok = .true.
                return
            end if
        end if
        read(s, *, iostat=ios) x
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

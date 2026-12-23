module csv_mod
    !! Read CSV files into dataframes
    use, intrinsic :: iso_fortran_env, only: int8, int64, real64
    use, intrinsic :: ieee_arithmetic, only: ieee_value, ieee_quiet_nan, ieee_positive_inf
    use column_mod, only: column_t, string_column
    use dataframe_mod, only: DataFrame
    use errors_mod, only: raise, clear_error
    implicit none
    private

    public :: read_csv

    character, parameter :: LF = achar(10), CR = achar(13), QUOTE = '"'

    type :: fields_t
        !! Where each field is in the file, row by row
        integer(int64), allocatable :: first(:), last(:)
        logical, allocatable :: escaped(:)      !! Contains "" that stands for "
        integer(int64) :: n = 0
        integer :: nrows = 0, ncols = 0
    end type

  contains

    function read_csv(path, delimiter, has_header, null_values, string_columns, stat, errmsg) result(df)
        !! Read a CSV file. Each column gets the first of these types that fits all of its
        !! values: int64, real64, logical (true/false), string. Quoted fields can contain
        !! delimiters, newlines and doubled quotes, but quoting doesn't affect the type.
        character(*), intent(in) :: path
        character, intent(in), optional :: delimiter
            !! Default is a comma
        logical, intent(in), optional :: has_header
            !! Default is true. If false, columns are called column_1, column_2...
        character(*), intent(in), optional :: null_values(:)
            !! Values to read as null, as well as empty fields. Default is ["NA"]
        character(*), intent(in), optional :: string_columns(:)
            !! Names of columns to keep as strings, e.g. for IDs with leading zeros
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        type(DataFrame) :: df

        character(:), allocatable :: text, err, name
        character(20) :: number
        character :: delim
        type(fields_t) :: f
        type(column_t), allocatable :: columns(:)
        logical, allocatable :: found(:)
        logical :: header, as_string
        integer :: j, k, skip

        call clear_error(stat)
        delim = ','
        if (present(delimiter)) delim = delimiter
        header = .true.
        if (present(has_header)) header = has_header
        err = ''

        call read_file(path, text, err)
        if (len(err) == 0) call find_fields(text, delim, f, err)
        if (len(err) == 0 .and. f%nrows == 0) err = 'the file is empty'
        if (len(err) > 0) then
            call raise('reading "'//trim(path)//'": '//err, stat, errmsg)
            return
        end if

        skip = merge(1, 0, header)
        allocate(columns(f%ncols))
        allocate(found(0))
        if (present(string_columns)) then
            deallocate(found)
            allocate(found(size(string_columns)), source=.false.)
        end if
        do j = 1, f%ncols
            name = ''
            if (header) name = trim(adjustl(field(text, f, int(j, int64))))
            if (len(name) == 0) then
                write(number, '(i0)') j
                name = 'column_'//trim(number)
            end if
            as_string = .false.
            do k = 1, size(found)
                if (string_columns(k) /= name) cycle
                found(k) = .true.
                as_string = .true.
            end do
            if (present(null_values)) then
                call convert(text, f, j, skip, name, null_values, as_string, columns(j))
            else
                call convert(text, f, j, skip, name, ['NA'], as_string, columns(j))
            end if
        end do
        do k = 1, size(found)
            if (found(k)) cycle
            call raise('reading "'//trim(path)//'": no column called "'//trim(string_columns(k))//'"', stat, errmsg)
            return
        end do
        df = DataFrame(columns, stat, errmsg)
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

    subroutine find_fields(text, delim, f, err)
        !! Find the start and end of every field
        character(*), intent(in) :: text
        character, intent(in) :: delim
        type(fields_t), intent(inout) :: f
        character(:), allocatable, intent(inout) :: err
        integer(int64) :: p, n, first, last
        integer :: in_row
        logical :: escaped, more

        allocate(f%first(1024), f%last(1024), f%escaped(1024))
        n = len(text, int64)
        p = 1
        if (n >= 3) then
            if (text(1:3) == char(239)//char(187)//char(191)) p = 4     ! UTF-8 byte order mark
        end if

        do while (p <= n)
            ! Blank lines are skipped, unless there's one column, when they are a null
            if ((text(p:p) == LF .or. text(p:p) == CR) .and. f%ncols /= 1) then
                call skip_newline()
                cycle
            end if

            in_row = 0
            more = .true.
            do while (more)
                escaped = .false.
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
                            escaped = .true.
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

            if (f%nrows == 0) f%ncols = in_row
            if (in_row /= f%ncols) then
                err = row_label()//' has a different number of fields to the first row'
                return
            end if
            if (f%nrows == huge(f%nrows)) then
                err = 'too many rows'
                return
            end if
            f%nrows = f%nrows + 1
        end do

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
            logical, allocatable :: tmp_l(:)
            if (f%n == size(f%first, kind=int64)) then
                allocate(tmp(2*f%n))
                tmp(1:f%n) = f%first
                call move_alloc(tmp, f%first)
                allocate(tmp(2*f%n))
                tmp(1:f%n) = f%last
                call move_alloc(tmp, f%last)
                allocate(tmp_l(2*f%n))
                tmp_l(1:f%n) = f%escaped
                call move_alloc(tmp_l, f%escaped)
            end if
            f%n = f%n + 1
            f%first(f%n) = first
            f%last(f%n) = last
            f%escaped(f%n) = escaped
        end subroutine

        function row_label() result(s)
            !! Rows are counted from the header, ignoring blank lines
            character(:), allocatable :: s
            character(20) :: tmp
            write(tmp, '(i0)') f%nrows + 1
            s = 'row '//trim(tmp)
        end function

    end subroutine

    function field(text, f, k) result(s)
        !! The contents of field k, with doubled quotes replaced
        character(*), intent(in) :: text
        type(fields_t), intent(in) :: f
        integer(int64), intent(in) :: k
        character(:), allocatable :: s
        integer(int64) :: i, n

        s = text(f%first(k):f%last(k))
        if (.not. f%escaped(k)) return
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

    subroutine convert(text, f, j, skip, name, null_values, as_string, column)
        !! Turn the fields in column j into the first type that fits
        character(*), intent(in) :: text, name, null_values(:)
        type(fields_t), intent(in) :: f
        integer, intent(in) :: j, skip
        logical, intent(in) :: as_string
        type(column_t), intent(out) :: column
        integer(int64), allocatable :: first(:), last(:), ints(:)
        real(real64), allocatable :: reals(:)
        logical, allocatable :: bools(:), valid(:)
        integer(int64) :: k
        integer :: i, n
        logical :: ok

        ! Ignore blanks around the value, other than for strings
        n = f%nrows - skip
        allocate(first(n), last(n), valid(n))
        do i = 1, n
            k = field_index(i)
            first(i) = f%first(k)
            last(i) = f%last(k)
            do while (first(i) <= last(i))
                if (text(first(i):first(i)) /= ' ') exit
                first(i) = first(i) + 1
            end do
            do while (last(i) >= first(i))
                if (text(last(i):last(i)) /= ' ') exit
                last(i) = last(i) - 1
            end do
            valid(i) = first(i) <= last(i)
            if (valid(i)) valid(i) = .not. any(null_values == text(first(i):last(i)))
        end do

        if (.not. as_string .and. any(valid)) then
            allocate(ints(n), source=0_int64)
            ok = .true.
            do i = 1, n
                if (valid(i)) call parse_int(text(first(i):last(i)), ints(i), ok)
                if (.not. ok) exit
            end do
            if (ok) then
                column = column_t(ints, name, valid)
                return
            end if
            deallocate(ints)

            allocate(reals(n), source=0.0_real64)
            ok = .true.
            do i = 1, n
                if (valid(i)) call parse_real(text(first(i):last(i)), reals(i), ok)
                if (.not. ok) exit
            end do
            if (ok) then
                column = column_t(reals, name, valid)
                return
            end if
            deallocate(reals)

            allocate(bools(n), source=.false.)
            ok = .true.
            do i = 1, n
                if (valid(i)) call parse_logical(text(first(i):last(i)), bools(i), ok)
                if (.not. ok) exit
            end do
            if (ok) then
                column = column_t(bools, name, valid)
                return
            end if
        end if
        call convert_strings()

      contains

        pure integer(int64) function field_index(row)
            integer, intent(in) :: row
            field_index = int(row + skip - 1, int64) * f%ncols + j
        end function

        subroutine convert_strings()
            integer(int64), allocatable :: offsets(:)
            character(:), allocatable :: chars, s

            allocate(offsets(n + 1))
            offsets(1) = 0
            do i = 1, n
                k = field_index(i)
                offsets(i+1) = offsets(i)
                if (.not. valid(i)) cycle
                if (f%escaped(k)) then
                    offsets(i+1) = offsets(i) + len(field(text, f, k), int64)
                else
                    offsets(i+1) = offsets(i) + f%last(k) - f%first(k) + 1
                end if
            end do
            allocate(character(len=offsets(n + 1)) :: chars)
            do i = 1, n
                if (.not. valid(i)) cycle
                k = field_index(i)
                if (f%escaped(k)) then
                    s = field(text, f, k)
                    chars(offsets(i)+1:offsets(i+1)) = s
                else
                    chars(offsets(i)+1:offsets(i+1)) = text(f%first(k):f%last(k))
                end if
            end do
            column = string_column(offsets, chars, name, valid)
        end subroutine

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

        x = 0
        ok = .false.
        start = 1
        if (s(1:1) == '-' .or. s(1:1) == '+') start = 2
        select case (lower(s(start:)))
        case ('nan')
            x = ieee_value(x, ieee_quiet_nan)
            ok = .true.
            return
        case ('inf', 'infinity')
            x = ieee_value(x, ieee_positive_inf)
            if (s(1:1) == '-') x = -x
            ok = .true.
            return
        end select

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
                if (significant <= 15) mantissa = 10*mantissa + digit
            else if (s(i:i) == '.' .and. .not. point) then
                point = .true.
            else
                exit
            end if
        end do
        if (ndigits == 0) return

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
        else
            read(s, *, iostat=ios) x
            ok = ios == 0
        end if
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

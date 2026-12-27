module csv_writer_mod
    !! Write columns to a CSV file, some rows at a time. Threads turn blocks of rows into
    !! text, which is then written in order.
    use, intrinsic :: iso_fortran_env, only: int64, real64
    use, intrinsic :: iso_c_binding, only: c_char, c_int, c_null_char
    use column_mod
    use datetime_mod, only: format_date, format_datetime, format_duration
    use numbers_mod, only: format_int, format_real, NUMBER_LEN
    use parallel_mod, only: threads_for
    implicit none
    private

    public :: csv_writer_t, open_writer, write_rows, close_writer

    character, parameter :: LF = achar(10), CR = achar(13), QUOTE = '"'

    type :: csv_writer_t
        !! A file that's being written
        integer :: unit = 0
        logical :: is_open = .false.
        character :: delimiter = ','
        character(:), allocatable :: null_value
        character(:), allocatable :: rename_to      !! Only allocated if it's a temporary file
    end type

    type :: text_t
        !! Text that grows as it's added to. The first n characters are in use
        character(:), allocatable :: chars
        integer(int64) :: n = 0
    end type

    interface
        ! From C's standard library, as Fortran can't rename files
        integer(c_int) function c_rename(from, to) bind(C, name='rename')
            import :: c_char, c_int
            character(kind=c_char), intent(in) :: from(*), to(*)
        end function

        integer(c_int) function c_remove(path) bind(C, name='remove')
            import :: c_char, c_int
            character(kind=c_char), intent(in) :: path(*)
        end function
    end interface

  contains

    subroutine open_writer(w, path, columns, err, delimiter, has_header, null_value, temporary)
        !! Create the file, replacing any that's already there, and write the header. If
        !! temporary, write to path.partial instead, until it's finished
        type(csv_writer_t), intent(inout) :: w
        character(*), intent(in) :: path
        type(column_t), intent(in) :: columns(:)
        character(:), allocatable, intent(inout) :: err
        character, intent(in), optional :: delimiter
        logical, intent(in), optional :: has_header
        character(*), intent(in), optional :: null_value
        logical, intent(in), optional :: temporary
        type(text_t) :: line
        character(:), allocatable :: file
        character(200) :: msg
        integer :: j, ios

        w%delimiter = ','
        if (present(delimiter)) w%delimiter = delimiter
        w%null_value = ''
        if (present(null_value)) w%null_value = null_value
        file = trim(path)
        if (allocated(w%rename_to)) deallocate(w%rename_to)
        if (present(temporary)) then
            if (temporary) then
                w%rename_to = file
                file = file//'.partial'
            end if
        end if
        msg = ''
        open(newunit=w%unit, file=file, access='stream', form='unformatted', status='replace', &
             action='write', iostat=ios, iomsg=msg)
        if (ios /= 0) then
            err = trim(msg)
            return
        end if
        w%is_open = .true.
        if (present(has_header)) then
            if (.not. has_header) return
        end if
        do j = 1, size(columns)
            if (j > 1) call add(line, w%delimiter)
            call add_string(line, columns(j)%name, w%delimiter)
        end do
        call add(line, LF)
        call write_text(w, line, err)
    end subroutine

    subroutine write_rows(w, columns, err)
        !! Add all of the rows in some columns to the file
        type(csv_writer_t), intent(in) :: w
        type(column_t), intent(in) :: columns(:)
        character(:), allocatable, intent(inout) :: err
        type(text_t), allocatable :: texts(:)
        integer :: block, first, k, nrows, nt

        nrows = columns(1)%nrows
        ! Making text is slow, so with lots of columns it's worth sharing fewer rows
        nt = threads_for(int(min(int(nrows, int64) * size(columns), int(huge(1), int64))))
        block = max(16384 / size(columns), 16)      ! Rows
        allocate(texts(4 * nt))
        do first = 1, nrows, block * size(texts)
            !$omp parallel do schedule(static, 1) num_threads(nt)
            do k = 1, size(texts)
                call format_rows(w, columns, first + (k - 1) * block, min(first - 1 + k * block, nrows), texts(k))
            end do
            !$omp end parallel do
            do k = 1, size(texts)
                call write_text(w, texts(k), err)
                if (len(err) > 0) return
            end do
        end do
    end subroutine

    subroutine close_writer(w, keep, err)
        !! Finish writing, or delete the file if it isn't to be kept
        type(csv_writer_t), intent(inout) :: w
        logical, intent(in) :: keep
        character(:), allocatable, intent(inout) :: err
        character(200) :: msg
        integer :: ios

        if (.not. w%is_open) return
        w%is_open = .false.
        msg = ''
        if (keep) then
            close(w%unit, iostat=ios, iomsg=msg)
            if (ios /= 0) then
                err = trim(msg)
                return
            end if
            if (.not. allocated(w%rename_to)) return
            associate (from => w%rename_to//'.partial'//c_null_char, to => w%rename_to//c_null_char, &
                       old => w%rename_to//'.old'//c_null_char)
                if (c_rename(from, to) == 0) return
                ! Windows won't replace a file, so move it out of the way first
                if (c_rename(to, old) == 0) then
                    if (c_rename(from, to) == 0) then
                        ios = c_remove(old)
                        return
                    end if
                    ios = c_rename(old, to)
                end if
                err = 'cannot rename "'//w%rename_to//'.partial" to "'//w%rename_to//'"'
            end associate
        else
            close(w%unit, status='delete', iostat=ios)
        end if
    end subroutine

    subroutine write_text(w, text, err)
        type(csv_writer_t), intent(in) :: w
        type(text_t), intent(in) :: text
        character(:), allocatable, intent(inout) :: err
        character(200) :: msg
        integer :: ios
        if (text%n == 0) return
        msg = ''
        write(w%unit, iostat=ios, iomsg=msg) text%chars(:text%n)
        if (ios /= 0) err = trim(msg)
    end subroutine

    subroutine format_rows(w, columns, first, last, shared)
        !! Turn rows first to last into text
        type(csv_writer_t), intent(in) :: w
        type(column_t), intent(in) :: columns(:)
        integer, intent(in) :: first, last
        type(text_t), intent(inout) :: shared
        type(text_t) :: text        ! Separate, as threads updating neighbouring memory is slow
        character(NUMBER_LEN) :: s
        integer :: i, j, n

        call move_alloc(shared%chars, text%chars)
        do i = first, last
            do j = 1, size(columns)
                if (j > 1) call add(text, w%delimiter)
                if (columns(j)%null_count > 0) then
                    if (.not. columns(j)%is_valid(i)) then
                        call add(text, w%null_value)
                        cycle
                    end if
                end if
                n = 0
                select case (columns(j)%dtype)
                case (DT_INT32);  call format_int(int(columns(j)%i32(i), int64), s, n)
                case (DT_INT64);  call format_int(columns(j)%i64(i), s, n)
                case (DT_REAL32); call format_real(real(columns(j)%r32(i), real64), .true., s, n)
                case (DT_REAL64); call format_real(columns(j)%r64(i), .false., s, n)
                case (DT_LOGICAL)
                    n = merge(4, 5, columns(j)%bool(i))
                    s = merge('true ', 'false', columns(j)%bool(i))
                case (DT_DATE, DT_DATETIME, DT_DURATION)
                    select case (columns(j)%dtype)
                    case (DT_DATE);     call format_date(int(columns(j)%i32(i), int64), s, n)
                    case (DT_DATETIME); call format_datetime(columns(j)%i64(i), s, n)
                    case (DT_DURATION); call format_duration(columns(j)%i64(i), s, n)
                    end select
                    call add_string(text, s(:n), w%delimiter)       ! The delimiter could be a blank
                    n = 0
                case (DT_STRING)
                    call add_string(text, columns(j)%chars(columns(j)%offsets(i)+1:columns(j)%offsets(i+1)), w%delimiter)
                end select
                call add(text, s(:n))
            end do
            call add(text, LF)
        end do
        call move_alloc(text%chars, shared%chars)
        shared%n = text%n
    end subroutine

    subroutine add_string(text, s, delimiter)
        !! Add a string, with quotes around it if they're needed. Empty strings have them so
        !! that they can be told apart from nulls
        type(text_t), intent(inout) :: text
        character(*), intent(in) :: s
        character, intent(in) :: delimiter
        integer(int64) :: i
        logical :: plain

        plain = len(s) > 0
        do i = 1, len(s, int64)
            if (s(i:i) == delimiter .or. s(i:i) == QUOTE .or. s(i:i) == LF .or. s(i:i) == CR) plain = .false.
        end do
        if (plain) then
            call add(text, s)
            return
        end if
        call add(text, QUOTE)
        do i = 1, len(s, int64)
            if (s(i:i) == QUOTE) call add(text, QUOTE)
            call add(text, s(i:i))
        end do
        call add(text, QUOTE)
    end subroutine

    subroutine add(text, s)
        type(text_t), intent(inout) :: text
        character(*), intent(in) :: s
        character(:), allocatable :: tmp
        integer(int64) :: n

        n = text%n + len(s, int64)
        if (.not. allocated(text%chars)) allocate(character(len=max(n, 65536_int64)) :: text%chars)
        if (n > len(text%chars, int64)) then
            allocate(character(len=2*n) :: tmp)
            tmp(:text%n) = text%chars(:text%n)
            call move_alloc(tmp, text%chars)
        end if
        text%chars(text%n+1:n) = s
        text%n = n
    end subroutine

end module

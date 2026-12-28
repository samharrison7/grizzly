module csv_reader_mod
    !! Read CSV files a batch at a time, for read_csv and scan_csv.
    !!
    !! A batch is about 16 MB of text, so files can be larger than memory. It's split into
    !! blocks that are shared between threads. A block is read a chunk of rows at a time:
    !! find where the fields are, then convert them, while the text is still in the CPU
    !! cache.
    !!
    !! Meanwhile, one of the threads reads the text for the next batch. Only one can, as Fortran
    !! doesn't allow the same file to be opened twice.
    !!
    !! The other threads can end up waiting for that one, so read_columns maps the file into
    !! memory instead, if it can (see mapping_mod). Then there's nothing to read, and each
    !! thread uses the text of its own blocks straight from the system's copy. Batches are
    !! larger, as they don't need a buffer. Scans don't do this, and neither does a single thread,
    !! as nothing would be waiting and it can be slower if the file has to come from the disk.
    !!
    !! Each column's type is a guess from the values so far. If a later value doesn't fit,
    !! the column moves on to the next type. Integers become reals in place, and dates become
    !! datetimes, but otherwise the text of the earlier values is needed again. Within a
    !! block, that column (and only that one) is read again. If it had values in earlier batches, read_columns goes back
    !! to the start of the file for it, and scan_csv does the same for the whole scan.
    !!
    !! A newline might be inside quotes, so where blocks and batches end is also a guess.
    !! It's right if every block ends exactly where the next one starts. If that isn't so, or
    !! there's an error, read the batch again as a single block. That way, neither the result
    !! nor the error can depend on the number of threads. The size of a batch mustn't depend
    !! on it either, as scans add up reals a batch at a time, which affects how they round.
    use, intrinsic :: iso_c_binding, only: c_ptr, c_null_ptr, c_associated, c_f_pointer, c_char
    use, intrinsic :: iso_fortran_env, only: int8, int32, int64, real64
    use column_mod, only: column_t, append_validity, DT_NONE, DT_INT64, DT_REAL64, &
        DT_LOGICAL, DT_STRING, DT_DATE, DT_DATETIME
    use datetime_mod, only: parse_datetime, ONE_DAY
    use mapping_mod, only: map_file, unmap_file
    use numbers_mod, only: parse_int, parse_real, parse_logical, quick_int, quick_real
    use parallel_mod, only: threads_for, threads_for_blocks
    implicit none
    private

    public :: csv_source_t, csv_reader_t, builder_t, block_t
    public :: open_source, read_columns, start_pass, next_batch, close_reader, sample_types
    public :: common_type, join, join_kept, finish

    character, parameter :: LF = achar(10), CR = achar(13), QUOTE = '"'

    logical, parameter :: LITTLE_ENDIAN = transfer(1_int64, 'a') == achar(1)

    type :: fields_t
        !! Where each field is in the text, for one chunk of rows
        integer(int64), allocatable :: first(:), last(:)
        integer(int64) :: n = 0         !! Number of fields
        integer :: nrows = 0            !! Number of rows in this chunk
        integer :: ncols = 0            !! 0 until the first row has been read
        integer(int64) :: position = 1  !! Where the next chunk starts
        integer(int64) :: limit = 0     !! Only read rows that start before this
        integer(int64) :: last_row = 1  !! Where the last row that was looked at starts
        integer(int64) :: row = 0       !! Rows before this chunk, counting the header
    end type

    type :: builder_t
        !! A column that's being read. Arrays have room for the whole block
        character(:), allocatable :: name
        integer :: dtype = DT_NONE      !! DT_NONE until there's a value that isn't null
        logical :: fixed = .false.      !! It's an error if a value doesn't fit the type
        logical :: sampled = .false.    !! The type came from a sample, so might be wrong
        integer :: seen = DT_NONE       !! If sampled, the type that the values really need
        logical :: active = .true.      !! Being read on this pass through the file
        logical :: restart = .false.    !! Needs reading again from the start, as `dtype`
        integer :: capacity = 0
        integer :: nrows = 0            !! Rows read so far
        integer :: null_count = 0
        logical :: minus_zero = .false. !! An integer was -0, which is different as a real
        integer(int64), allocatable :: i64(:)       !! Dates are in microseconds, until the end
        real(real64), allocatable :: r64(:)
        logical, allocatable :: bool(:)
        integer(int64), allocatable :: offsets(:)
        character(:), allocatable :: chars
        integer(int8), allocatable :: validity(:)
        integer(int64) :: misfit_row = 0        !! The last value that changed the type
        character(50) :: misfit = ''
    end type

    type :: block_t
        !! Part of a batch: the rows in text(first:limit-1)
        integer(int64) :: first = 1, limit = 1
        integer :: nrows = 0
        logical :: complete = .false.   !! It ended at the limit, not beyond it
        type(builder_t), allocatable :: builders(:)
        character(:), allocatable :: err
    end type

    type :: csv_source_t
        !! A file and how to read it
        character(:), allocatable :: path
        character :: delimiter = ','
        integer(int64) :: body = 1              !! Where the rows start in the file
        integer :: skip = 0                     !! Rows before that: 1 if there's a header
        type(builder_t), allocatable :: columns(:)
            !! Every column in the file. These are empty: just names and any fixed types
        integer, allocatable :: wanted(:)       !! The ones to read, in order
        ! The values that mean null are packed together, as gfortran can lose the length of
        ! character arrays when it copies a type
        character(:), allocatable :: nulls
        integer :: null_len = 0, nnulls = 0
    end type

    type :: ahead_t
        !! Text that one thread reads for the next batch, while the others work on this one
        character(:), allocatable :: text
        integer :: unit = 0
        integer(int64) :: position = 0  !! Where to read from in the file
        integer(int64) :: first = 0     !! Where to put it in the text
        integer(int64) :: last = 0      !! Where it ends, or 0 if there's nothing to use
        logical :: wanted = .false.
    end type

    type :: csv_reader_t
        !! A file that's being read
        integer :: unit = 0
        logical :: is_open = .false.
        integer(int64) :: size = 0      !! Characters in the file
        integer(int64) :: read = 0      !! How many of them have been read
        integer(int64) :: row = 0       !! Rows before the next batch, counting the header
        character(:), allocatable :: buffer
        integer(int64) :: have = 0      !! How much of the buffer is waiting to be used
        type(ahead_t) :: ahead
        type(c_ptr) :: map = c_null_ptr     !! The whole file, if it's mapped. Then there's no buffer
    end type

    type :: pass_t
        !! All of the blocks from one pass through a file
        type(block_t), allocatable :: blocks(:)
        integer :: n = 0
    end type

    ! These are only variables so that the tests can make them smaller. All are in characters
    integer(int64), public :: batch_size = 16 * 1024 * 1024
    integer(int64), public :: mapped_batches = 16       !! How many times larger they are if the file is mapped
    logical, public :: map_files = .true.
    integer(int64), public :: min_block = 262144
    integer(int64), public :: sample_piece = 65536

  contains

    subroutine open_source(path, source, err, delimiter, has_header, null_values, columns, &
                           string_columns, real_columns, integer_columns, logical_columns, &
                           date_columns, datetime_columns)
        !! Find the columns in a file. The arguments are the same as for read_csv
        character(*), intent(in) :: path
        type(csv_source_t), intent(out) :: source
        character(:), allocatable, intent(inout) :: err
        character, intent(in), optional :: delimiter
        logical, intent(in), optional :: has_header
        character(*), intent(in), optional :: null_values(:), columns(:), string_columns(:), &
            real_columns(:), integer_columns(:), logical_columns(:), date_columns(:), datetime_columns(:)
        type(csv_reader_t) :: reader
        logical :: header
        integer :: j, k

        source%path = trim(path)
        if (present(delimiter)) source%delimiter = delimiter
        source%nulls = 'NA'
        source%null_len = 2
        source%nnulls = 1
        if (present(null_values)) then
            source%null_len = len(null_values)
            source%nnulls = size(null_values)
            source%nulls = repeat(' ', source%null_len * source%nnulls)
            do k = 1, source%nnulls
                source%nulls((k-1)*source%null_len+1:k*source%null_len) = null_values(k)
            end do
        end if
        header = .true.
        if (present(has_header)) header = has_header
        source%skip = merge(1, 0, header)

        call start_pass(reader, source, err)
        if (len(err) == 0) call read_header(reader, source, err)
        call close_reader(reader)
        if (len(err) > 0) return

        if (present(string_columns)) call fix_types(source%columns, string_columns, DT_STRING, err)
        if (present(real_columns)) call fix_types(source%columns, real_columns, DT_REAL64, err)
        if (present(integer_columns)) call fix_types(source%columns, integer_columns, DT_INT64, err)
        if (present(logical_columns)) call fix_types(source%columns, logical_columns, DT_LOGICAL, err)
        if (present(date_columns)) call fix_types(source%columns, date_columns, DT_DATE, err)
        if (present(datetime_columns)) call fix_types(source%columns, datetime_columns, DT_DATETIME, err)
        if (present(columns)) then
            call choose_columns(source, columns, err)
        else
            source%wanted = [(k, k = 1, size(source%columns))]
            do k = 2, size(source%columns)
                do j = 1, k - 1
                    if (source%columns(j)%name /= source%columns(k)%name .or. len(err) > 0) cycle
                    err = 'more than one column is called "'//source%columns(k)%name//'"'
                end do
            end do
        end if
    end subroutine

    subroutine read_header(r, source, err)
        !! Get the column names, and find where the rows start
        type(csv_reader_t), intent(inout) :: r
        type(csv_source_t), intent(inout) :: source
        character(:), allocatable, intent(inout) :: err
        type(fields_t) :: f
        character(20) :: number
        character(:), allocatable :: name
        integer(int64) :: n
        integer :: j

        n = min(65536_int64, max(batch_size, 1_int64))
        do
            n = min(n, r%size)
            r%read = 0
            r%have = 0
            do while (n > len(r%buffer, int64))
                call grow_buffer(r)
            end do
            call read_more(r, n, err)
            if (len(err) > 0) return
            f%position = 1
            f%ncols = 0
            if (n >= 3) then
                if (r%buffer(1:3) == char(239)//char(187)//char(191)) f%position = 4    ! UTF-8 byte order mark
            end if
            f%limit = n + 1
            call find_fields(r%buffer(:n), source%delimiter, 1, f, err)
            if (n == r%size .or. f%position < n) exit
            err = ''        ! There may be more of the first row
            n = 4 * n
        end do
        if (len(err) == 0 .and. f%nrows == 0) err = 'the file is empty'
        if (len(err) > 0) return

        if (source%skip == 1) then
            source%body = f%position
        else
            ! Go back to the start of the first row, but not to any blank lines before it
            source%body = f%first(1)
            if (source%body > 1) then
                if (r%buffer(source%body-1:source%body-1) == QUOTE) source%body = source%body - 1
            end if
        end if
        allocate(source%columns(f%ncols))
        do j = 1, f%ncols
            name = ''
            if (source%skip == 1) name = trim(adjustl(field(r%buffer(:n), f, int(j, int64))))
            if (len(name) == 0) then
                write(number, '(i0)') j
                name = 'column_'//trim(number)
            end if
            source%columns(j)%name = name
        end do
    end subroutine

    subroutine choose_columns(source, names, err)
        !! Only read these columns, in this order
        type(csv_source_t), intent(inout) :: source
        character(*), intent(in) :: names(:)
        character(:), allocatable, intent(inout) :: err
        integer :: j, k

        if (len(err) > 0) return
        if (size(names) == 0) err = 'columns is empty'
        allocate(source%wanted(size(names)), source=0)
        do k = 1, size(names)
            do j = 1, size(source%columns)
                if (source%columns(j)%name /= names(k)) cycle
                if (source%wanted(k) > 0) err = 'more than one column is called "'//trim(names(k))//'"'
                source%wanted(k) = j
            end do
            if (source%wanted(k) == 0) then
                err = 'no column called "'//trim(names(k))//'"'
            else if (any(source%wanted(:k-1) == source%wanted(k))) then
                err = 'column "'//trim(names(k))//'" is in columns twice'
            end if
            if (len(err) > 0) return
        end do
    end subroutine

    subroutine read_columns(source, columns, err)
        !! Read all of the wanted columns, checking every value to find their types
        type(csv_source_t), intent(in) :: source
        type(column_t), allocatable, intent(out) :: columns(:)
        character(:), allocatable, intent(inout) :: err
        integer, parameter :: MAX_PASSES = 5
            !! Two are enough, unless the file changes while it's being read
        type(csv_reader_t) :: reader
        type(pass_t) :: passes(MAX_PASSES)
        type(builder_t), allocatable :: now(:)          !! The columns, as they are so far
        type(block_t), allocatable :: blocks(:)
        logical, allocatable :: again(:), minus_zero(:)
        integer, allocatable :: found_in(:)             !! The pass that read each column
        integer(int64) :: nrows
        integer :: j, k, pass, dtype

        allocate(now, source=source%columns)
        now%active = .false.
        do j = 1, size(source%wanted)       ! LFortran 0.71 crashes with now(source%wanted)%active
            now(source%wanted(j))%active = .true.
        end do
        allocate(found_in(size(now)), source=0)
        allocate(again(size(now)), minus_zero(size(now)))
        do pass = 1, MAX_PASSES
            call start_pass(reader, source, err)
            if (len(err) > 0) exit
            if (pass == 1 .and. map_files .and. threads_for_blocks(2) > 1) then
                call map_file(source%path, reader%size, reader%map)
            end if
            again = .false.
            minus_zero = .false.
            nrows = 0
            where (now%active) found_in = pass
            do
                if (c_associated(reader%map)) then
                    call next_mapped(reader, source, now, blocks, err)
                else
                    call next_batch(reader, source, now, blocks, err)
                end if
                if (len(err) > 0 .or. .not. allocated(blocks)) exit
                nrows = nrows + sum(int(blocks%nrows, int64))
                if (nrows > huge(1) - 1) then
                    err = 'too many rows'
                    exit
                end if
                do j = 1, size(now)
                    if (.not. now(j)%active) cycle
                    do k = 1, size(blocks)
                        minus_zero(j) = minus_zero(j) .or. blocks(k)%builders(j)%minus_zero
                    end do
                    dtype = common_type(now(j)%dtype, blocks(1)%builders(j)%dtype)
                    if (now(j)%dtype /= DT_NONE .and. dtype /= now(j)%dtype) then
                        ! Earlier batches can only be converted from integers to reals, or
                        ! dates to datetimes
                        if (dtype == DT_STRING .or. minus_zero(j)) again(j) = .true.
                    end if
                    now(j)%dtype = dtype
                    if (again(j) .and. dtype == DT_STRING) now(j)%active = .false.   ! It can't change again
                end do
                call add_blocks(passes(pass), blocks)
                do j = 1, size(now)
                    if (.not. again(j)) cycle
                    do k = 1, passes(pass)%n
                        call free_values(passes(pass)%blocks(k)%builders(j))
                    end do
                end do
                if (.not. any(now%active)) exit
            end do
            if (len(err) > 0 .or. .not. any(again)) exit
            now%active = again
        end do
        call close_reader(reader)
        if (len(err) == 0 .and. pass > MAX_PASSES) err = 'the file changed while it was being read'
        if (len(err) > 0) return

        allocate(columns(size(source%wanted)))
        do k = 1, size(source%wanted)
            j = source%wanted(k)
            associate (p => passes(found_in(j)))
                if (p%n == 0) then
                    call finish(now(j), columns(k))     ! The file only has a header
                else
                    call join(p%blocks(:p%n), j, now(j)%dtype, columns(k))
                end if
            end associate
        end do
    end subroutine

    subroutine add_blocks(p, blocks)
        !! Move blocks to the end of the list for this pass
        type(pass_t), intent(inout) :: p
        type(block_t), allocatable, intent(inout) :: blocks(:)
        type(block_t), allocatable :: tmp(:)
        integer :: k

        if (.not. allocated(p%blocks)) then
            p%n = size(blocks)
            call move_alloc(blocks, p%blocks)
            return
        end if
        if (p%n + size(blocks) > size(p%blocks)) then
            allocate(tmp(2 * (p%n + size(blocks))))
            do k = 1, p%n
                tmp(k)%nrows = p%blocks(k)%nrows
                call move_alloc(p%blocks(k)%builders, tmp(k)%builders)
            end do
            call move_alloc(tmp, p%blocks)
        end if
        do k = 1, size(blocks)
            p%blocks(p%n+k)%nrows = blocks(k)%nrows
            call move_alloc(blocks(k)%builders, p%blocks(p%n+k)%builders)
        end do
        p%n = p%n + size(blocks)
    end subroutine

    subroutine start_pass(r, source, err)
        !! Go to the first row, opening the file if it isn't already
        type(csv_reader_t), intent(inout) :: r
        type(csv_source_t), intent(in) :: source
        character(:), allocatable, intent(inout) :: err
        character(200) :: msg
        integer :: ios

        if (.not. r%is_open) then
            msg = ''
            open(newunit=r%unit, file=source%path, access='stream', form='unformatted', status='old', &
                 action='read', iostat=ios, iomsg=msg)
            if (ios /= 0) then
                err = trim(msg)
                return
            end if
            r%is_open = .true.
            inquire(unit=r%unit, size=r%size)
            if (r%size < 0) then
                err = 'cannot find the size of the file'
                return
            end if
            allocate(character(len=min(r%size, batch_size)) :: r%buffer)
        end if
        r%read = source%body - 1
        r%row = source%skip
        r%have = 0
        r%ahead%last = 0
    end subroutine

    subroutine close_reader(r)
        type(csv_reader_t), intent(inout) :: r
        call unmap_file(r%map, r%size)
        if (r%is_open) close(r%unit)
        r%is_open = .false.
        if (allocated(r%buffer)) deallocate(r%buffer)
        if (allocated(r%ahead%text)) deallocate(r%ahead%text)
        r%ahead%last = 0
    end subroutine

    subroutine plan_ahead(r, end)
        !! Get ready to read the next batch, which starts after the first `end` characters of
        !! the buffer. Nothing is certain until this batch has been read, so only r%ahead changes
        type(csv_reader_t), intent(inout) :: r
        integer(int64), intent(in) :: end
        integer(int64) :: i, left

        r%ahead%wanted = .false.
        r%ahead%last = 0
        left = r%have - end
        if (r%read == r%size .or. left == len(r%buffer, int64)) return
        if (allocated(r%ahead%text)) then
            if (len(r%ahead%text, int64) /= len(r%buffer, int64)) deallocate(r%ahead%text)
        end if
        if (.not. allocated(r%ahead%text)) allocate(character(len=len(r%buffer, int64)) :: r%ahead%text)
        do i = 1, left
            r%ahead%text(i:i) = r%buffer(end+i:end+i)
        end do
        r%ahead%unit = r%unit
        r%ahead%position = r%read + 1
        r%ahead%first = left + 1
        r%ahead%wanted = .true.
    end subroutine

    subroutine read_ahead(ahead, size)
        !! If this fails, the next batch will try again and give the error
        type(ahead_t), intent(inout) :: ahead
        integer(int64), intent(in) :: size      !! Of the file
        integer(int64) :: last
        integer :: ios

        ahead%wanted = .false.
        last = min(len(ahead%text, int64), ahead%first + size - ahead%position)
        read(ahead%unit, pos=ahead%position, iostat=ios) ahead%text(ahead%first:last)
        if (ios == 0) ahead%last = last
    end subroutine

    subroutine use_ahead(r)
        !! Swap the buffers, if the next one has been read
        type(csv_reader_t), intent(inout) :: r
        character(:), allocatable :: tmp
        if (r%ahead%last == 0) return
        r%read = r%read + r%ahead%last - r%ahead%first + 1
        r%have = r%ahead%last
        call move_alloc(r%buffer, tmp)
        call move_alloc(r%ahead%text, r%buffer)
        call move_alloc(tmp, r%ahead%text)
        r%ahead%last = 0
    end subroutine

    subroutine grow_buffer(r)
        type(csv_reader_t), intent(inout) :: r
        character(:), allocatable :: tmp
        allocate(character(len=2*len(r%buffer, int64)) :: tmp)
        tmp(:r%have) = r%buffer(:r%have)
        call move_alloc(tmp, r%buffer)
    end subroutine

    subroutine read_more(r, n, err)
        !! Add n characters to the buffer
        type(csv_reader_t), intent(inout) :: r
        integer(int64), intent(in) :: n
        character(:), allocatable, intent(inout) :: err
        character(200) :: msg
        integer :: ios

        if (n <= 0) return
        msg = ''
        read(r%unit, pos=r%read+1, iostat=ios, iomsg=msg) r%buffer(r%have+1:r%have+n)
        if (ios /= 0) then
            err = trim(msg)
            return
        end if
        r%read = r%read + n
        r%have = r%have + n
    end subroutine

    subroutine unpack_nulls(source, nulls)
        type(csv_source_t), intent(in) :: source
        character(source%null_len), allocatable, intent(out) :: nulls(:)
        integer :: k
        allocate(nulls(source%nnulls))
        do k = 1, source%nnulls
            nulls(k) = source%nulls((k-1)*source%null_len+1:k*source%null_len)
        end do
    end subroutine

    subroutine next_batch(r, source, columns, blocks, err)
        !! Read the active columns for the next batch of rows. The types in columns are the
        !! ones to start from, and every block ends up with the same type for a column, which
        !! might be different. blocks isn't allocated if there are no more rows
        type(csv_reader_t), intent(inout) :: r
        type(csv_source_t), intent(in) :: source
        type(builder_t), intent(in) :: columns(:)
        type(block_t), allocatable, intent(inout) :: blocks(:)
        character(:), allocatable, intent(inout) :: err
        character(source%null_len), allocatable :: nulls(:)
        integer(int64) :: end, i
        logical :: ok, at_end, has_quotes

        if (allocated(blocks)) deallocate(blocks)
        call unpack_nulls(source, nulls)
        call use_ahead(r)
        do
            call read_more(r, min(r%size - r%read, len(r%buffer, int64) - r%have), err)
            if (len(err) > 0 .or. r%have == 0) return
            at_end = r%read == r%size
            end = r%have
            has_quotes = .true.         ! There might be, anyway
            if (.not. at_end) call find_last_newline(r%buffer(:r%have), end, has_quotes)
            ok = .false.
            if (end > 0) then
                call plan_ahead(r, end)
                call read_batch(r%buffer(:end), source%delimiter, r%row, nulls, columns, has_quotes, blocks, ok, &
                                r%ahead, r%size)
            end if
            if (ok .or. at_end) exit
            r%ahead%last = 0

            ! There's a mistake in the file, or stray quotes made this the wrong place to stop
            i = end
            end = whole_rows(r%buffer(:r%have), source%delimiter, size(columns))
            if (end > 0) then
                if (end /= i) call read_batch(r%buffer(:end), source%delimiter, r%row, nulls, columns, .true., blocks, ok)
                exit
            end if
            call grow_buffer(r)         ! There isn't room for a whole row
        end do
        if (.not. ok) then
            err = blocks(1)%err
            return
        end if

        r%row = r%row + sum(int(blocks%nrows, int64))
        if (r%ahead%last > 0) return    ! The rest of the buffer is there already
        ! Move what's left to the start. Assigning it all at once might need a copy
        do i = 1, r%have - end
            r%buffer(i:i) = r%buffer(end+i:end+i)
        end do
        r%have = r%have - end
    end subroutine

    subroutine next_mapped(r, source, columns, blocks, err)
        !! The same as next_batch, for a file that's mapped
        type(csv_reader_t), intent(inout) :: r
        type(csv_source_t), intent(in) :: source
        type(builder_t), intent(in) :: columns(:)
        type(block_t), allocatable, intent(inout) :: blocks(:)
        character(:), allocatable, intent(inout) :: err
        character(source%null_len), allocatable :: nulls(:)
        character(kind=c_char), pointer, contiguous :: file(:)
        integer(int64) :: n, end
        logical :: ok

        if (allocated(blocks)) deallocate(blocks)
        if (r%read >= r%size) return
        call unpack_nulls(source, nulls)
        call c_f_pointer(r%map, file, [r%size])
        n = batch_size * mapped_batches
        do
            n = min(n, r%size - r%read)
            call read_text(file(r%read+1:r%read+n), n)
            if (ok .or. end > 0) exit
            n = 2 * n           ! There isn't room for a whole row
        end do
        if (.not. ok) then
            err = blocks(1)%err
            return
        end if
        r%row = r%row + sum(int(blocks%nrows, int64))
        r%read = r%read + end

      contains

        subroutine read_text(text, n)
            !! The text is an array as Fortran allows an array of single characters to be
            !! passed to one with longer strings, but not to a string
            integer(int64), intent(in) :: n
            character(n), intent(in) :: text(1)
            integer(int64) :: first_try
            logical :: at_end, has_quotes

            at_end = r%read + n == r%size
            end = n
            has_quotes = .true.         ! There might be, anyway
            if (.not. at_end) call find_last_newline(text(1), end, has_quotes)
            ok = .false.
            if (end > 0) call read_batch(text(1)(:end), source%delimiter, r%row, nulls, columns, has_quotes, blocks, ok)
            if (ok .or. at_end) return

            ! There's a mistake in the file, or stray quotes made this the wrong place to stop
            first_try = end
            end = whole_rows(text(1), source%delimiter, size(columns))
            if (end > 0 .and. end /= first_try) then
                call read_batch(text(1)(:end), source%delimiter, r%row, nulls, columns, .true., blocks, ok)
            end if
        end subroutine

    end subroutine

    subroutine read_batch(text, delim, skip, null_values, columns, maybe_quotes, blocks, ok, ahead, file_size)
        !! Read whole rows, splitting them between threads if possible. If ok is false then
        !! the mistake is in blocks(1)%err
        character(*), intent(in) :: text, null_values(:)
        character, intent(in) :: delim
        integer(int64), intent(in) :: skip
        type(builder_t), intent(in) :: columns(:)
        logical, intent(in) :: maybe_quotes     !! False if there certainly aren't any
        type(block_t), allocatable, intent(inout) :: blocks(:)
        logical, intent(out) :: ok
        type(ahead_t), intent(inout), optional :: ahead     !! Read this too, if there are other threads
        integer(int64), intent(in), optional :: file_size
        integer :: threads, nblocks, attempt
        logical :: has_quotes

        threads = threads_for_blocks(huge(1))
        nblocks = 1
        ! Several blocks each, as some may take longer than others
        if (threads > 1) nblocks = int(max(1_int64, min(4_int64 * threads, len(text, int64) / min_block)))
        if (nblocks > 1) then
            do attempt = 1, 2
                call split(text, nblocks, attempt == 1 .and. maybe_quotes, blocks, has_quotes)
                call read_blocks(text, delim, skip, null_values, columns, blocks, ok, ahead, file_size)
                if (ok) return
                if (.not. has_quotes) exit
            end do
        end if
        if (allocated(blocks)) deallocate(blocks)
        allocate(blocks(1))
        blocks(1)%first = 1
        blocks(1)%limit = len(text, int64) + 1
        call read_blocks(text, delim, skip, null_values, columns, blocks, ok)
        if (.not. ok .and. len(blocks(1)%err) == 0) blocks(1)%err = 'cannot find where the rows end'
    end subroutine

    subroutine find_last_newline(text, p, has_quotes)
        !! Set p to the end of the last newline that isn't in quotes, or 0. The text must start with a
        !! whole row. If there are stray quotes this might be wrong
        character(*), intent(in) :: text
        integer(int64), intent(out) :: p
        logical, intent(out) :: has_quotes
        integer(int64) :: quotes(16), n
        integer :: k
        logical :: quoted

        n = len(text, int64)
        !$omp parallel do schedule(static) num_threads(threads_for_blocks(size(quotes))) if (n > min_block)
        do k = 1, size(quotes)
            quotes(k) = count_quotes(text(n*(k-1)/size(quotes)+1:n*k/size(quotes)))
        end do
        !$omp end parallel do
        has_quotes = any(quotes > 0)
        quoted = mod(sum(quotes), 2_int64) == 1
        do p = n, 1, -1
            if (text(p:p) == QUOTE) then
                quoted = .not. quoted
            else if (.not. quoted) then
                if (text(p:p) == LF) return
                if (text(p:p) == CR .and. p < n) then       ! If it's last, there may be an LF to come
                    if (text(p+1:p+1) /= LF) return
                end if
            end if
        end do
        p = 0
    end subroutine

    integer(int64) function whole_rows(text, delim, ncols)
        !! How much of the text is certain to be whole rows. That's all of it if there's a
        !! mistake along the way. This is slow, as it has to look at every row in order
        character(*), intent(in) :: text
        character, intent(in) :: delim
        integer, intent(in) :: ncols
        type(fields_t) :: f
        character(:), allocatable :: err

        err = ''
        f%ncols = ncols
        f%limit = len(text, int64) + 1
        do
            call find_fields(text, delim, 1024, f, err)
            if (len(err) > 0 .and. f%position <= len(text, int64)) then
                whole_rows = len(text, int64)
                return
            end if
            if (len(err) > 0 .or. f%nrows == 0 .or. f%position > len(text, int64)) exit
        end do
        whole_rows = f%last_row - 1
    end function

    subroutine sample_types(r, source, columns, err)
        !! Guess the types of the active columns that don't have a fixed type, from pieces
        !! spread evenly through the file. Small files are read in full
        type(csv_reader_t), intent(inout) :: r
        type(csv_source_t), intent(in) :: source
        type(builder_t), intent(inout) :: columns(:)
        character(:), allocatable, intent(inout) :: err
        integer, parameter :: PIECES = 100
        character(source%null_len), allocatable :: nulls(:)
        character(:), allocatable :: texts(:), ignored
        type(builder_t), allocatable :: now(:)
        type(block_t), allocatable :: blocks(:)
        integer(int64) :: n
        integer :: j, k, ios

        allocate(now, source=columns)
        now%active = columns%active .and. .not. columns%fixed
        columns%sampled = now%active
        n = r%size - source%body + 1
        if (n <= PIECES * sample_piece) then
            ! Don't worry about mistakes in the file, as they'll be found when it's read
            ignored = ''
            call start_pass(r, source, err)
            if (len(err) == 0) call next_batch(r, source, now, blocks, ignored)
            if (len(err) > 0 .or. len(ignored) > 0 .or. .not. allocated(blocks)) return
            call combine(blocks(1))
            return
        end if

        call unpack_nulls(source, nulls)
        allocate(character(len=sample_piece) :: texts(PIECES))
        do k = 1, PIECES
            read(r%unit, pos=source%body+(n-sample_piece)*(k-1)/(PIECES-1), iostat=ios) texts(k)
            if (ios /= 0) then
                err = 'cannot read the file'
                return
            end if
        end do
        allocate(blocks(PIECES))
        call read_piece(1)
        call combine(blocks(1))         ! There's no need to look at any more of the strings
        !$omp parallel do schedule(dynamic, 1) num_threads(threads_for_blocks(PIECES))
        do k = 2, PIECES
            call read_piece(k)
        end do
        !$omp end parallel do
        do k = 2, PIECES
            call combine(blocks(k))
        end do

      contains

        subroutine read_piece(k)
            integer, intent(in) :: k
            integer(int64) :: first, last
            ! Skip the part of a row at each end
            first = 1
            if (k > 1) first = scan(texts(k), LF//CR, kind=int64) + 1
            last = len(texts(k))
            if (k < PIECES) last = scan(texts(k), LF//CR, back=.true., kind=int64)
            blocks(k)%err = 'nothing to read'
            if (last < first) return
            blocks(k)%first = first
            blocks(k)%limit = last + 1
            allocate(blocks(k)%builders, source=now)
            call read_block(texts(k)(:last), source%delimiter, 0_int64, nulls, blocks(k))
        end subroutine

        subroutine combine(block)
            type(block_t), intent(in) :: block
            if (len(block%err) > 0) return      ! It probably started inside quotes
            do j = 1, size(now)
                if (.not. now(j)%active) cycle
                now(j)%dtype = common_type(now(j)%dtype, block%builders(j)%dtype)
                columns(j)%dtype = now(j)%dtype
                now(j)%active = now(j)%dtype /= DT_STRING       ! It can't change again
            end do
        end subroutine

    end subroutine

    subroutine split(text, nblocks, use_quotes, blocks, has_quotes)
        !! Divide text into blocks of about the same size, that start at what look
        !! like the starts of rows. If use_quotes, newlines after an odd number of quotes
        !! are taken to be inside quotes. That's right unless there are stray quotes, as in
        !! `5" pipe`. If not, every newline is taken to be the end of a row, and has_quotes is
        !! always false
        character(*), intent(in) :: text
        integer, intent(in) :: nblocks
        logical, intent(in) :: use_quotes
        type(block_t), allocatable, intent(out) :: blocks(:)
        logical, intent(out) :: has_quotes
        integer(int64) :: bounds(nblocks + 1), quotes(nblocks), p
        integer :: k
        logical :: quoted(nblocks)

        do k = 1, nblocks + 1
            bounds(k) = 1 + len(text, int64) * (k - 1) / nblocks
        end do
        quotes = 0
        if (use_quotes) then
            !$omp parallel do schedule(static) num_threads(threads_for_blocks(nblocks))
            do k = 1, nblocks
                quotes(k) = count_quotes(text(bounds(k):bounds(k+1)-1))
            end do
            !$omp end parallel do
        end if
        has_quotes = any(quotes > 0)
        do k = 1, nblocks
            quoted(k) = use_quotes .and. mod(sum(quotes(:k-1)), 2_int64) == 1
        end do

        allocate(blocks(nblocks))
        blocks(1)%first = 1
        !$omp parallel do schedule(static) private(p) num_threads(threads_for_blocks(nblocks))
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

    subroutine read_blocks(text, delim, skip, null_values, builders, blocks, ok, ahead, file_size)
        !! Read every block, and then make sure that they agree on the type of each column
        character(*), intent(in) :: text, null_values(:)
        character, intent(in) :: delim
        integer(int64), intent(in) :: skip
        type(builder_t), intent(in) :: builders(:)      !! Empty columns to start from
        type(block_t), intent(inout) :: blocks(:)
        logical, intent(out) :: ok
        type(ahead_t), intent(inout), optional :: ahead
        integer(int64), intent(in), optional :: file_size
        integer :: first, j, k, dtype
        logical :: again

        ok = .true.
        first = 1
        if (present(ahead) .and. size(blocks) > 1) then
            if (ahead%wanted) first = 0
        end if
        !$omp parallel do schedule(dynamic, 1) reduction(.and.: ok) num_threads(threads_for_blocks(size(blocks)))
        do k = first, size(blocks)
            if (k == 0) then
                call read_ahead(ahead, file_size)
                cycle
            end if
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
                    if (b%dtype == DT_DATE .and. dtype == DT_DATETIME) b%active = .false.
                    if (b%active) b%nrows = 0
                    b%dtype = dtype
                    again = again .or. b%active
                end associate
            end do
        end do
        if (.not. again) return
        !$omp parallel do schedule(static, 1) num_threads(threads_for_blocks(size(blocks)))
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
        else if (min(a, b) == DT_DATE .and. max(a, b) == DT_DATETIME) then
            common_type = DT_DATETIME
        else
            common_type = DT_STRING
        end if
    end function

    subroutine read_block(text, delim, skip, null_values, block)
        !! Read the active columns of one block
        character(*), intent(in) :: text, null_values(:)
        character, intent(in) :: delim
        integer(int64), intent(in) :: skip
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
                if (f%row - skip + f%nrows > rows) then     ! There's no room for these
                    block%err = 'the file changed while it was being read'
                    return
                end if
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
        block%nrows = int(f%row - skip)
        block%complete = f%position == block%limit
    end subroutine

    subroutine join(blocks, j, dtype, column)
        !! Put together the parts of column j. The parts are deallocated along the way, to
        !! limit how much memory is needed
        type(block_t), intent(inout) :: blocks(:)
        integer, intent(in) :: j, dtype
        type(column_t), intent(out) :: column
        integer :: rows(size(blocks) + 1)               !! Rows before each block
        integer(int64) :: chars(size(blocks) + 1)       !! Characters before each block
        integer :: k, n

        if (size(blocks) == 1) then
            if (dtype == blocks(1)%builders(j)%dtype) then
                call finish(blocks(1)%builders(j), column)      ! No need to copy it
                return
            end if
        end if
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
        call make_column(column, blocks(1)%builders(j)%name, dtype, n, chars(size(chars)))

        ! Blocks can share a byte of the bitmap, so this isn't in parallel
        if (column%null_count > 0) then
            allocate(column%validity((n + 7) / 8), source=0_int8)
            do k = 1, size(blocks)
                call append_validity(blocks(k)%builders(j)%validity, blocks(k)%nrows, rows(k), column%validity)
            end do
        end if

        !$omp parallel do schedule(static, 1) num_threads(threads_for(n))
        do k = 1, size(blocks)
            call join_values(blocks(k)%builders(j), rows(k), chars(k), column)
        end do
        !$omp end parallel do
    end subroutine

    subroutine join_kept(blocks, which, dtypes, keep, columns)
        !! As join, for several columns at once and only the rows where keep is true
        type(block_t), intent(inout) :: blocks(:)
        integer, intent(in) :: which(:), dtypes(:)      !! The columns to join and their types
        logical, intent(in) :: keep(:)                  !! For the rows of all of the blocks
        type(column_t), intent(inout) :: columns(:)     !! One for each of `which`
        type :: list_t
            integer, allocatable :: rows(:)
        end type
        type(list_t) :: kept(size(blocks))              !! The rows to keep, counted within each block
        integer :: before(size(blocks) + 1)             !! Rows before each block
        integer :: first(size(blocks) + 1)              !! Rows that are kept before each block
        integer(int64) :: chars(size(blocks) + 1, size(which))
        integer :: c, i, k, n, nt

        before(1) = 0
        do k = 1, size(blocks)
            before(k+1) = before(k) + blocks(k)%nrows
        end do
        nt = min(threads_for(size(keep)), size(blocks))
        chars = 0
        !$omp parallel do schedule(static, 1) private(c, i, n) num_threads(nt)
        do k = 1, size(blocks)
            allocate(kept(k)%rows(count(keep(before(k)+1:before(k+1)))))
            n = 0
            do i = 1, blocks(k)%nrows
                if (.not. keep(before(k)+i)) cycle
                n = n + 1
                kept(k)%rows(n) = i
            end do
            do c = 1, size(which)
                associate (b => blocks(k)%builders(which(c)))
                    if (allocated(b%offsets)) then
                        do i = 1, n
                            chars(k+1, c) = chars(k+1, c) + b%offsets(kept(k)%rows(i)+1) - b%offsets(kept(k)%rows(i))
                        end do
                    end if
                end associate
            end do
        end do
        !$omp end parallel do
        first(1) = 0
        do k = 1, size(blocks)
            first(k+1) = first(k) + size(kept(k)%rows)
            chars(k+1, :) = chars(k+1, :) + chars(k, :)
        end do

        do c = 1, size(which)
            call make_column(columns(c), blocks(1)%builders(which(c))%name, dtypes(c), first(size(first)), &
                             chars(size(blocks) + 1, c))
        end do
        !$omp parallel do schedule(static, 1) private(c) num_threads(nt)
        do k = 1, size(blocks)
            do c = 1, size(which)
                call keep_values(blocks(k)%builders(which(c)), kept(k)%rows, first(k), chars(k, c), columns(c))
                ! Free it in the thread that used it, as that's quicker. The nulls are still needed
                if (blocks(k)%builders(which(c))%null_count == 0) call free_values(blocks(k)%builders(which(c)))
            end do
        end do
        !$omp end parallel do

        ! Blocks can share a byte of a bitmap, so each of those is made by a single thread
        !$omp parallel do schedule(dynamic, 1) private(k) num_threads(min(nt, size(which)))
        do c = 1, size(which)
            do k = 1, size(blocks)
                if (blocks(k)%builders(which(c))%null_count == 0) cycle
                call keep_validity(blocks(k)%builders(which(c))%validity, kept(k)%rows, first(k), columns(c))
            end do
        end do
        !$omp end parallel do
    end subroutine

    subroutine make_column(column, name, dtype, nrows, nchars)
        !! A column with room for nrows values, none of them null
        type(column_t), intent(inout) :: column
        character(*), intent(in) :: name
        integer, intent(in) :: dtype, nrows
        integer(int64), intent(in) :: nchars        !! For strings
        column%name = name
        column%dtype = dtype
        if (column%dtype == DT_NONE) column%dtype = DT_STRING       ! Everything is null
        column%nrows = nrows
        select case (column%dtype)
        case (DT_INT64, DT_DATETIME); allocate(column%i64(nrows))
        case (DT_DATE);    allocate(column%i32(nrows))
        case (DT_REAL64);  allocate(column%r64(nrows))
        case (DT_LOGICAL); allocate(column%bool(nrows))
        case (DT_STRING)
            allocate(column%offsets(nrows + 1))
            column%offsets(1) = 0
            allocate(character(len=nchars) :: column%chars)
        end select
    end subroutine

    subroutine keep_values(b, rows, first, char, column)
        !! Copy some of a block's rows to a column, after the first `first` rows and `char`
        !! characters
        type(builder_t), intent(in) :: b
        integer, intent(in) :: rows(:), first
        integer(int64), intent(in) :: char
        type(column_t), intent(inout) :: column
        integer(int64) :: a, n, used
        integer :: i, m

        m = size(rows)
        select case (column%dtype)
        case (DT_DATE)
            if (allocated(b%i64)) then
                column%i32(first+1:first+m) = int(b%i64(rows) / ONE_DAY, int32)
            else
                column%i32(first+1:first+m) = 0
            end if
        case (DT_INT64, DT_DATETIME)
            if (allocated(b%i64)) then
                column%i64(first+1:first+m) = b%i64(rows)
            else
                column%i64(first+1:first+m) = 0
            end if
        case (DT_REAL64)
            if (allocated(b%r64)) then
                column%r64(first+1:first+m) = b%r64(rows)
            else if (allocated(b%i64)) then
                column%r64(first+1:first+m) = real(b%i64(rows), real64)
            else
                column%r64(first+1:first+m) = 0
            end if
        case (DT_LOGICAL)
            if (allocated(b%bool)) then
                column%bool(first+1:first+m) = b%bool(rows)
            else
                column%bool(first+1:first+m) = .false.
            end if
        case (DT_STRING)
            used = char
            do i = 1, m
                if (allocated(b%offsets)) then
                    a = b%offsets(rows(i))
                    n = b%offsets(rows(i)+1) - a
                    column%chars(used+1:used+n) = b%chars(a+1:a+n)
                    used = used + n
                end if
                column%offsets(first+i+1) = used
            end do
        end select
    end subroutine

    subroutine keep_validity(validity, rows, first, column)
        !! Mark the nulls from some of the rows of a block
        integer(int8), intent(in) :: validity(:)
        integer, intent(in) :: rows(:), first
        type(column_t), intent(inout) :: column
        integer :: i, row

        do i = 1, size(rows)
            if (btest(validity((rows(i) - 1) / 8 + 1), mod(rows(i) - 1, 8))) cycle
            if (.not. allocated(column%validity)) then
                allocate(column%validity((column%nrows + 7) / 8), source=-1_int8)
                ! Bits after the last row are zero
                do row = column%nrows, 8 * size(column%validity) - 1
                    column%validity(row / 8 + 1) = ibclr(column%validity(row / 8 + 1), mod(row, 8))
                end do
            end if
            row = first + i - 1
            column%validity(row / 8 + 1) = ibclr(column%validity(row / 8 + 1), mod(row, 8))
            column%null_count = column%null_count + 1
        end do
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
        case (DT_DATE)
            if (allocated(b%i64)) then
                column%i32(row+1:last) = int(b%i64(:b%nrows) / ONE_DAY, int32)
            else
                column%i32(row+1:last) = 0
            end if
        case (DT_INT64, DT_DATETIME)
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
        call free_values(b)
    end subroutine

    subroutine free_values(b)
        type(builder_t), intent(inout) :: b
        if (allocated(b%i64)) deallocate(b%i64)
        if (allocated(b%r64)) deallocate(b%r64)
        if (allocated(b%bool)) deallocate(b%bool)
        if (allocated(b%offsets)) deallocate(b%offsets)
        if (allocated(b%chars)) deallocate(b%chars)
        if (allocated(b%validity)) deallocate(b%validity)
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
                    err = 'column "'//trim(names(k))//'" has been given more than one type'
                end if
                builders(j)%fixed = .true.
                builders(j)%dtype = dtype
            end do
            if (.not. found) err = 'no column called "'//trim(names(k))//'"'
        end do
    end subroutine

    pure integer(int64) function max_rows(text)
        !! The most rows that there could be. This is exact unless there are blank lines,
        !! newlines in quotes, or CR and LF together, which count as two. It's written so that
        !! the compiler can vectorise it
        character(*), intent(in) :: text
        integer(int64) :: i, n, first
        integer(int8) :: lines
        character :: c

        max_rows = 0
        n = len(text, int64)
        if (n == 0) return
        do first = 1, n, 100        ! Small enough that an int8 can't overflow
            lines = 0
            do i = first, min(first + 99, n)
                c = text(i:i)
                lines = lines + merge(1_int8, 0_int8, c == LF .or. c == CR)
            end do
            max_rows = max_rows + lines
        end do
        if (text(n:n) /= LF .and. text(n:n) /= CR) max_rows = max_rows + 1
    end function

    subroutine find_fields(text, delim, chunk, f, err)
        !! Find the start and end of every field in the next `chunk` rows
        character(*), intent(in) :: text
        character, intent(in) :: delim
        integer, intent(in) :: chunk
        type(fields_t), intent(inout) :: f
        character(:), allocatable, intent(inout) :: err
        integer(int64) :: p, n, first, last
        integer :: in_row
        integer(int64) :: window    ! The number of characters before the 64 that `ends` is for
        integer(int64) :: ends      ! Which of them could be the end of a field: 1 bit for each
        integer(int64) :: here      ! The same, without any before p
        logical :: more, simple

        if (.not. allocated(f%first)) allocate(f%first(1024), f%last(1024))
        f%n = 0
        f%nrows = 0
        n = len(text, int64)
        p = f%position
        window = -64
        ends = 0

        do while (p < f%limit .and. f%nrows < chunk)
            ! Blank lines are skipped, unless there's one column, when they are a null
            if ((text(p:p) == LF .or. text(p:p) == CR) .and. f%ncols /= 1) then
                call skip_newline(text, p)
                cycle
            end if

            f%last_row = p
            if (f%ncols > 0) then
                call make_room(f%ncols)
                call find_simple_row(text, delim, p, window, ends, f%first(f%n+1:f%n+f%ncols), &
                                     f%last(f%n+1:f%n+f%ncols), simple)
                if (simple) then
                    f%n = f%n + f%ncols
                    f%nrows = f%nrows + 1
                    cycle
                end if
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
                            f%position = p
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
                            f%position = p
                            return
                        end if
                    end if
                else
                    first = p
                    if (p > window + 64 .or. p <= window) then      ! It can be ahead, after find_simple_row
                        window = iand(p - 1, not(63_int64))
                        ends = find_ends(text(window+1:min(window+64, n)), delim)
                    end if
                    here = iand(ends, shiftl(-1_int64, p - window - 1))
                    do while (here == 0 .and. window + 64 < n)
                        window = window + 64
                        here = find_ends(text(window+1:min(window+64, n)), delim)
                        ends = here
                    end do
                    p = n + 1
                    if (here /= 0) p = window + trailz(here) + 1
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
                f%position = p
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
            call make_room(1)
            f%n = f%n + 1
            f%first(f%n) = first
            f%last(f%n) = last
        end subroutine

        subroutine make_room(extra)
            integer, intent(in) :: extra
            integer(int64), allocatable :: tmp(:)
            integer(int64) :: new
            if (f%n + extra <= size(f%first, kind=int64)) return
            new = 2 * (f%n + extra)
            allocate(tmp(new))
            tmp(1:f%n) = f%first(1:f%n)
            call move_alloc(tmp, f%first)
            allocate(tmp(new))
            tmp(1:f%n) = f%last(1:f%n)
            call move_alloc(tmp, f%last)
        end subroutine

        function row_label() result(s)
            !! Rows are counted from the header, ignoring blank lines
            character(20) :: s
            write(s, '(a,i0)') 'row ', f%row + f%nrows + 1
        end function

    end subroutine

    pure subroutine find_simple_row(text, delim, p, window, ends, first, last, ok)
        !! Find the fields of a row that has the right number of them and no quoted ones. If it
        !! isn't like that, or is near the end of the text, ok is false and p doesn't change.
        !! This does nothing that find_fields can't, but takes half as long
        character(*), intent(in) :: text
        character, intent(in) :: delim
        integer(int64), intent(inout) :: p, window, ends
        integer(int64), contiguous, intent(inout) :: first(:), last(:)
        logical, intent(out) :: ok
        integer(int64) :: at, here, n, w
        integer :: j

        ok = .false.
        n = len(text, int64)
        at = p
        if (at > window + 64) then
            w = iand(at - 1, not(63_int64))
            if (w + 64 >= n) return
            window = w
            ends = find_ends(text(w+1:w+64), delim)
        end if
        w = window
        here = iand(ends, shiftl(-1_int64, at - w - 1))
        do j = 1, size(first)
            if (at > n) return
            if (text(at:at) == QUOTE) return
            do while (here == 0)
                w = w + 64
                if (w + 64 >= n) return
                here = find_ends(text(w+1:w+64), delim)
                window = w
                ends = here
            end do
            first(j) = at
            at = w + trailz(here) + 1
            here = iand(here, here - 1)
            last(j) = at - 1
            if ((text(at:at) == delim) .neqv. (j < size(first))) return
            at = at + 1
        end do
        at = at - 1
        call skip_newline(text, at)
        p = at
        ok = .true.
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

    pure integer(int64) function find_ends(text, delim) result(ends)
        !! Set bit i-1 if character i is a delimiter or part of a newline, for up to 64 characters.
        !! It's much quicker to use bits than to look at each character, as the CPU can't
        !! predict how long fields will be
        character(*), intent(in) :: text
        character, intent(in) :: delim
        integer(int8) :: found(64)
        integer(int64) :: bytes(8)
        integer :: i

        if (len(text) == 64) then       ! So that the compiler knows, and can vectorise it
            do i = 1, 64
                found(i) = merge(1_int8, 0_int8, text(i:i) == delim .or. text(i:i) == LF .or. text(i:i) == CR)
            end do
        else
            found = 0
            do i = 1, len(text)
                if (text(i:i) == delim .or. text(i:i) == LF .or. text(i:i) == CR) found(i) = 1
            end do
        end if
        ends = 0
        if (LITTLE_ENDIAN) then
            bytes = transfer(found, bytes)
            do i = 1, 8     ! Move the bit in each byte next to each other
                bytes(i) = ior(bytes(i), shiftr(bytes(i), 7))
                bytes(i) = ior(bytes(i), shiftr(bytes(i), 14))
                bytes(i) = iand(ior(bytes(i), shiftr(bytes(i), 28)), 255_int64)
            end do
            do i = 1, 8
                ends = ior(ends, shiftl(bytes(i), 8 * (i - 1)))
            end do
        else
            do i = 1, 64
                if (found(i) == 1) ends = ibset(ends, i - 1)
            end do
        end if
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
        logical :: valid(f%nrows)
        integer :: bad      ! The first row in the chunk that doesn't fit the type, or 0

        call find_values(text, f, j, null_values, first, last, valid)
        if (b%nrows == 0) call reset(b)
        do
            bad = 0
            select case (b%dtype)
            case (DT_NONE)      ! Nothing but nulls so far
                if (any(valid)) bad = findloc_true(valid)
            case (DT_INT64)
                call add_integers(text, first, last, valid, b, bad)
            case (DT_REAL64)
                call add_reals(text, first, last, valid, b%r64(b%nrows+1:b%nrows+f%nrows), bad)
            case (DT_LOGICAL)
                call add_logicals(text, first, last, valid, b%bool(b%nrows+1:b%nrows+f%nrows), bad)
            case (DT_DATE, DT_DATETIME)
                call add_times(text, first, last, valid, b%dtype, b%i64(b%nrows+1:b%nrows+f%nrows), bad)
            case (DT_STRING)
                call add_strings(text, f, j, valid, b)
            end select
            if (bad == 0) exit
            if (b%fixed) then
                call bad_value(text(first(bad):last(bad)), f%row + bad)
                return
            end if
            if (f%row + bad > b%misfit_row) then
                ! Not if it's an earlier value, tried as a logical on the way to being a string
                b%misfit_row = f%row + bad
                b%misfit = text(first(bad):last(bad))
            end if
            select case (b%dtype)
            case (DT_NONE); call change_type(b, DT_INT64)
            case (DT_INT64); call change_type(b, DT_REAL64)
            case (DT_REAL64); call change_type(b, merge(DT_STRING, DT_LOGICAL, has_values(b)))
            case (DT_LOGICAL); call change_type(b, merge(DT_STRING, DT_DATE, has_values(b)))
            case (DT_DATE); call change_type(b, DT_DATETIME)
            case (DT_DATETIME); call change_type(b, DT_STRING)
            end select
            if (b%restart) return
        end do
        if (b%sampled) call check_sample(text, first, last, valid, b)
        call add_validity(valid, b)
        b%nrows = b%nrows + f%nrows

      contains

        subroutine bad_value(value, row)
            character(*), intent(in) :: value
            integer(int64), intent(in) :: row
            character(20) :: number
            write(number, '(i0)') row
            err = 'row '//trim(number)//', column "'//b%name//'": "'//value(:min(len(value), 50))//'" '
            select case (b%dtype)
            case (DT_INT64); err = err//'is not an integer (or is too large for int64)'
            case (DT_REAL64); err = err//'is not a number'
            case (DT_LOGICAL); err = err//'is not true or false'
            case (DT_DATE); err = err//'is not a date such as 2024-01-31'
            case (DT_DATETIME); err = err//'is not a date and time such as 2024-01-31 09:30'
            case default; err = err//'is not null'
            end select
            if (b%dtype == DT_NONE) then
                err = err//', but there were no values in a sample of the file. Give the type of the column to read it'
            else if (b%sampled) then
                err = err//', but the column was '//trim(type_word(b%dtype))//' in a sample of the file. Give its type to read it'
            end if
        end subroutine

    end subroutine

    pure character(8) function type_word(dtype)
        !! As dtype_name, which can't be used in a parallel region (see `field`)
        integer, intent(in) :: dtype
        select case (dtype)
        case (DT_INT64); type_word = 'int64'
        case (DT_REAL64); type_word = 'real64'
        case (DT_DATE); type_word = 'date'
        case (DT_DATETIME); type_word = 'datetime'
        case default; type_word = 'logical'
        end select
    end function

    pure integer function findloc_true(l) result(i)
        logical, intent(in) :: l(:)
        do i = 1, size(l)
            if (l(i)) return
        end do
        i = 0
    end function

    subroutine check_sample(text, first, last, valid, b)
        !! Keep track of the type that a column's values need, in case the sample was read
        !! wrongly and gave a type that takes more than that. This stops looking once they
        !! need the type that the column has, which is usually at the first value
        character(*), intent(in) :: text
        integer(int64), intent(in) :: first(:), last(:)
        logical, intent(in) :: valid(:)
        type(builder_t), intent(inout) :: b
        integer :: i
        do i = 1, size(valid)
            if (b%seen == b%dtype) return
            if (valid(i)) b%seen = common_type(b%seen, type_of(text(first(i):last(i))))
        end do
    end subroutine

    integer function type_of(value)
        !! The first type that fits
        character(*), intent(in) :: value
        integer(int64) :: i
        real(real64) :: r
        logical :: l, ok, has_time
        type_of = DT_INT64
        call parse_int(value, i, ok)
        if (ok) return
        type_of = DT_REAL64
        call parse_real(value, r, ok)
        if (ok) return
        call parse_logical(value, l, ok)
        type_of = DT_LOGICAL
        if (ok) return
        call parse_datetime(value, i, has_time, ok)
        type_of = merge(merge(DT_DATETIME, DT_DATE, has_time), DT_STRING, ok)
    end function

    pure logical function has_values(b)
        !! Has the column had anything other than nulls so far?
        type(builder_t), intent(in) :: b
        has_values = b%nrows > b%null_count
    end function

    subroutine reset(b)
        !! Get ready to read a column from the start
        type(builder_t), intent(inout) :: b
        call free_values(b)
        b%null_count = 0
        if (b%dtype /= DT_NONE) call change_type(b, b%dtype)
    end subroutine

    subroutine change_type(b, dtype)
        !! Move on to another type, keeping the rows that have already been read. If that
        !! can't be done, the column will be read again from the start
        type(builder_t), intent(inout) :: b
        integer, intent(in) :: dtype

        b%dtype = dtype
        if (has_values(b)) b%restart = dtype == DT_STRING .or. b%minus_zero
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
        case (DT_DATE, DT_DATETIME)
            if (allocated(b%bool)) deallocate(b%bool)
            if (allocated(b%i64)) return        ! A date is held as its datetime at midnight
            allocate(b%i64(b%capacity))
            b%i64(:b%nrows) = 0
        case (DT_STRING)
            if (allocated(b%bool)) deallocate(b%bool)
            if (allocated(b%i64)) deallocate(b%i64)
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

    subroutine add_integers(text, first, last, valid, b, bad)
        character(*), intent(in) :: text
        integer(int64), intent(in) :: first(:), last(:)
        logical, intent(in) :: valid(:)
        type(builder_t), intent(inout) :: b
        integer, intent(out) :: bad         !! The first value that isn't an integer, or 0
        integer(int64) :: x
        integer :: i
        logical :: ok

        bad = 0
        do i = 1, size(valid)
            x = 0
            if (valid(i)) then
                call quick_int(text, first(i), last(i), x, ok)
                if (.not. ok) call parse_int(text(first(i):last(i)), x, ok)
                if (.not. ok) then
                    bad = i
                    return
                end if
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
            call quick_real(text, first(i), last(i), x(i), ok)
            if (ok) cycle
            call parse_real(text(first(i):last(i)), x(i), ok)
            if (ok) cycle
            bad = i
            return
        end do
    end subroutine

    subroutine add_logicals(text, first, last, valid, x, bad)
        character(*), intent(in) :: text
        integer(int64), intent(in) :: first(:), last(:)
        logical, intent(in) :: valid(:)
        logical, intent(inout) :: x(:)
        integer, intent(out) :: bad         !! The first value that isn't a logical, or 0
        integer :: i
        logical :: ok

        bad = 0
        do i = 1, size(valid)
            x(i) = .false.
            if (.not. valid(i)) cycle
            call parse_logical(text(first(i):last(i)), x(i), ok)
            if (ok) cycle
            bad = i
            return
        end do
    end subroutine

    subroutine add_times(text, first, last, valid, dtype, x, bad)
        !! Add dates or datetimes, both in microseconds. A date is also a datetime, but not
        !! the other way round
        character(*), intent(in) :: text
        integer(int64), intent(in) :: first(:), last(:)
        logical, intent(in) :: valid(:)
        integer, intent(in) :: dtype
        integer(int64), intent(inout) :: x(:)
        integer, intent(out) :: bad         !! The first value that doesn't fit, or 0
        integer :: i
        logical :: ok, has_time

        bad = 0
        do i = 1, size(valid)
            x(i) = 0
            if (.not. valid(i)) cycle
            call parse_datetime(text(first(i):last(i)), x(i), has_time, ok)
            if (ok .and. .not. (has_time .and. dtype == DT_DATE)) cycle
            bad = i
            return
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
        integer(int64) :: a, k, used, need, n, size_chars, size_text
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

        size_chars = len(b%chars, int64)
        size_text = len(text, int64)
        k = j
        do i = 1, f%nrows
            if (valid(i)) then
                if (is_escaped(text, f, k)) then
                    call copy_escaped(text(f%first(k):f%last(k)), b%chars(used+1:), n)
                else
                    n = f%last(k) - f%first(k) + 1
                    a = f%first(k)
                    if (n <= 16 .and. a + 15 <= size_text .and. used + 16 <= size_chars) then
                        ! Copying too much is quicker than working out how much to copy
                        b%chars(used+1:used+16) = text(a:a+15)
                    else
                        b%chars(used+1:used+n) = text(a:a+n-1)
                    end if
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
        if (b%dtype == DT_DATE) then
            column%i32 = int(b%i64 / ONE_DAY, int32)
            deallocate(b%i64)
        end if
        call move_alloc(b%i64, column%i64)
        call move_alloc(b%r64, column%r64)
        call move_alloc(b%bool, column%bool)
        call move_alloc(b%offsets, column%offsets)
        call move_alloc(b%validity, column%validity)
    end subroutine

end module

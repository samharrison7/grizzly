module suite_lazy
    !! Reading in batches, scan_csv and writing CSV files
    use, intrinsic :: iso_fortran_env, only: int64, real32, dp => real64
    use, intrinsic :: iso_c_binding, only: c_ptr, c_associated
    use, intrinsic :: ieee_arithmetic, only: ieee_value, ieee_quiet_nan, ieee_positive_inf
    use testdrive, only: error_type, new_unittest, unittest_type
    use grizzly
    use column_mod, only: DT_DATE, DT_DATETIME
    use csv_reader_mod, only: batch_size, min_block, sample_piece, mapped_batches, map_files
    use mapping_mod, only: map_file, unmap_file
    !$ use omp_lib, only: omp_get_max_threads, omp_set_num_threads
    use helpers, only: check, identical, LF, CRLF, CSV_FILE, same, write_csv, delete_csv
    implicit none
    private
    public :: collect_lazy

    character(*), parameter :: OUT_FILE = 'grizzly_test_out.csv'
    integer :: threads = 0      ! How many there were before small_batches

  contains

    subroutine collect_lazy(tests)
        !! List the tests in this suite
        type(unittest_type), allocatable, intent(out) :: tests(:)
        tests = [ &
            new_unittest('batches', test_batches), &
            new_unittest('batch_errors', test_batch_errors), &
            new_unittest('mapping', test_mapping), &
            new_unittest('columns', test_columns), &
            new_unittest('given_types', test_given_types), &
            new_unittest('steps', test_steps), &
            new_unittest('filter_first', test_filter_first), &
            new_unittest('select', test_select), &
            new_unittest('scan_head_tail', test_scan_head_tail), &
            new_unittest('groups', test_groups), &
            new_unittest('group_edges', test_group_edges), &
            new_unittest('late_types', test_late_types), &
            new_unittest('empty_sample', test_empty_sample), &
            new_unittest('wrong_sample', test_wrong_sample), &
            new_unittest('lazy_errors', test_lazy_errors), &
            new_unittest('write', test_write), &
            new_unittest('write_numbers', test_write_numbers), &
            new_unittest('write_scan', test_write_scan)]
    end subroutine

    subroutine small_batches(batch, piece)
        !! Use tiny batches, so that small files are read in lots of them. Only use a few
        !! threads, as starting them is slow inside test-drive, which has its own parallel region
        integer, intent(in) :: batch
        integer, intent(in), optional :: piece
        batch_size = batch
        mapped_batches = 1
        min_block = max(batch / 3, 1)
        !$ if (threads == 0) threads = omp_get_max_threads()
        !$ call omp_set_num_threads(min(threads, 3))
        if (present(piece)) sample_piece = piece
    end subroutine

    subroutine normal_batches()
        batch_size = 16 * 1024 * 1024
        mapped_batches = 16
        map_files = .true.
        min_block = 262144
        sample_piece = 65536
        !$ if (threads > 0) call omp_set_num_threads(threads)
    end subroutine

    function sample_file(k) result(text)
        !! Files with something awkward about them
        integer, intent(in) :: k
        character(:), allocatable :: text
        character(80) :: row
        integer :: i
        select case (k)
        case (1)        ! Types change late on, and there are nulls
            text = 'i,r,s,l,n'//LF
            do i = 1, 300
                write(row, '(i0,a,i0,a,i3.3,a)') i, ',', i, ',', i, merge(',  ', ',NA', mod(i, 3) == 0)
                if (i == 280) row = '-0,1.5,x,true'
                if (i == 290) row = '280,,NA,false'
                text = text//trim(row)//trim(merge(',5', ', ', i > 200))//LF
            end do
        case (2)        ! Newlines and delimiters in quotes
            text = 'a,"b'//LF//'c",d'//CRLF
            do i = 1, 100
                write(row, '(i0)') i
                text = text//trim(row)//',"x,'//LF//'1,2,3'//CRLF//'""'//trim(row)//'""",'//trim(row)//'.5'//CRLF
            end do
        case (3)        ! Stray quotes, but only an odd number at first
            text = 'size,id'//LF
            do i = 1, 100
                write(row, '(i0)') i
                text = text//merge('5" pipe', 'nothing', mod(i, 7) == 1)//','//trim(row)//LF
            end do
        case (4)        ! Blank lines, and no newline at the end
            text = LF//LF//'a,b'//LF//LF
            do i = 1, 60
                write(row, '(i0)') i
                text = text//trim(row)//','//repeat(LF, mod(i, 4) + 1)
            end do
            text = text//'61,7'
        case (5)        ! One column, where blank lines are nulls
            text = 'a'//LF
            do i = 1, 60
                write(row, '(i0)') i
                text = text//trim(row)//repeat(LF, mod(i, 4) + 1)
            end do
        case (6)        ! Only CR between lines
            text = 'a,b'//achar(13)
            do i = 1, 60
                write(row, '(i0)') i
                text = text//trim(row)//',"'//achar(13)//trim(row)//'"'//achar(13)
            end do
        case (7)        ! A row that's much longer than the others
            text = 'a,b'//LF//'1,2'//LF//repeat('long ', 500)//',"'//repeat('quoted'//LF, 300)//'"'//LF//'3,4'//LF
        case (8)        ! Stray quotes and quoted newlines
            text = 'a,b'//LF
            do i = 1, 60
                write(row, '(i0)') i
                text = text//'5" '//trim(row)//',"'//LF//'q'//trim(row)//'"'//LF//'plain,3" x'//LF
            end do
        case default    ! Just a header
            text = 'a,b,c'//LF
        end select
    end function

    subroutine test_batches(error)
        !! The size of the batches and pieces of the sample mustn't affect the result, whether
        !! it's from read_csv, with or without mapping the file, or scan_csv
        type(error_type), allocatable, intent(out) :: error
        integer, parameter :: sizes(8) = [1, 10, 37, 64, 200, 1000, 3001, 10000]
        type(dataframe_t) :: want, got
        type(lazyframe_t) :: scan
        character(40) :: label
        integer :: i, k

        do k = 1, 9
            call normal_batches()
            call write_csv(sample_file(k))
            want = read_csv(CSV_FILE)
            do i = 1, size(sizes)
                call small_batches(sizes(i), max(1, sizes(i) / 100))
                write(label, '(a,i0,a,i0)') 'file ', k, ', batches of ', sizes(i)
                map_files = .true.
                got = read_csv(CSV_FILE)
                call check(error, identical(want, got), 'read_csv, '//trim(label))
                map_files = .false.
                got = read_csv(CSV_FILE)
                call check(error, identical(want, got), 'read_csv without mapping, '//trim(label))
                scan = scan_csv(CSV_FILE)
                got = scan%collect()
                call check(error, identical(want, got), 'scan_csv, '//trim(label))
            end do
            if (k == 1) then
                call check(error, all(want%columns%dtype == [DT_INT64, DT_REAL64, DT_STRING, DT_LOGICAL, DT_INT64]), &
                           'types of the first file')
            end if
        end do
        call normal_batches()
        call delete_csv()
    end subroutine

    subroutine test_batch_errors(error)
        !! Mistakes give the same message whatever the batch size
        type(error_type), allocatable, intent(out) :: error
        integer, parameter :: sizes(4) = [1, 50, 500, 100000]
        character(:), allocatable :: text, good
        character(200) :: msg, want
        type(dataframe_t) :: df
        type(lazyframe_t) :: scan
        integer :: i, k, stat

        good = repeat('1,"a'//LF//'b"'//LF, 50)
        do k = 1, 3
            select case (k)
            case (1); text = 'a,b'//LF//good//'1,2,3'//LF//good; want = 'row 52 has a different'
            case (2); text = 'a,b'//LF//good//'1,"x"y'//LF//good; want = 'after a closing quote in row 52'
            case (3); text = 'a,b'//LF//good//'1,2'//LF//'3,"x'//LF; want = 'unclosed quote in row 53'
            end select
            call write_csv(text)
            do i = 1, size(sizes)
                call small_batches(sizes(i), 1)
                map_files = .true.
                df = read_csv(CSV_FILE, stat=stat, errmsg=msg)
                call check(error, stat /= 0 .and. index(msg, trim(want)) > 0, 'read_csv: '//trim(msg))
                map_files = .false.
                df = read_csv(CSV_FILE, stat=stat, errmsg=msg)
                call check(error, stat /= 0 .and. index(msg, trim(want)) > 0, 'read_csv without mapping: '//trim(msg))
                scan = scan_csv(CSV_FILE)
                df = scan%collect(stat, msg)
                call check(error, stat /= 0 .and. index(msg, trim(want)) > 0, 'scan_csv: '//trim(msg))
            end do
        end do
        call normal_batches()
        call delete_csv()
    end subroutine

    subroutine test_mapping(error)
        !! Files that can't be mapped give a null address, and then read_csv reads them as usual
        type(error_type), allocatable, intent(out) :: error
        type(c_ptr) :: address

        call write_csv('a'//LF//'1'//LF)
        call map_file(CSV_FILE, 5_int64, address)
        call check(error, .not. c_associated(address), 'the size is wrong')
        call map_file('does_not_exist.csv', 4_int64, address)
        call check(error, .not. c_associated(address), 'no such file')
        call map_file(CSV_FILE, 0_int64, address)
        call check(error, .not. c_associated(address), 'nothing to map')
        call unmap_file(address, 0_int64)
        call map_file(CSV_FILE, 4_int64, address)       ! Null on Windows
        call unmap_file(address, 4_int64)
        call check(error, .not. c_associated(address), 'unmapped')
        call delete_csv()
    end subroutine

    subroutine test_columns(error)
        type(error_type), allocatable, intent(out) :: error
        type(dataframe_t) :: df
        type(lazyframe_t) :: scan
        character(200) :: msg
        integer, allocatable :: i(:)
        integer :: stat

        call write_csv('a,b,c,c'//LF//'1,x,3,4'//LF//'5,y,7,8'//LF)
        df = read_csv(CSV_FILE, columns=['b', 'a'])
        call check(error, all(df%shape == 2) .and. df%column_index('b') == 1 .and. df%column_index('a') == 2, &
                   'columns in the order given')
        call df%get('a', i)
        call check(error, same(i, [1, 5]), 'columns values')
        df = read_csv(CSV_FILE, columns=['a'], real_columns=['a'], string_columns=['b'])
        call check(error, df%ncols == 1 .and. df%columns(1)%dtype == DT_REAL64, 'columns with types')
        scan = scan_csv(CSV_FILE, columns=['b', 'a'])
        df = scan%collect()
        call check(error, df%ncols == 2 .and. df%column_index('b') == 1, 'columns in scan_csv')
        df = read_csv(CSV_FILE, columns=['z'], stat=stat, errmsg=msg)
        call check(error, stat /= 0 .and. index(msg, '"z"') > 0, 'columns missing')
        df = read_csv(CSV_FILE, columns=['a', 'a'], stat=stat, errmsg=msg)
        call check(error, stat /= 0 .and. index(msg, 'twice') > 0, 'columns repeated')
        df = read_csv(CSV_FILE, columns=['c'], stat=stat, errmsg=msg)
        call check(error, stat /= 0 .and. index(msg, 'more than one column') > 0, 'columns duplicate')
        call delete_csv()
    end subroutine

    subroutine test_given_types(error)
        type(error_type), allocatable, intent(out) :: error
        type(dataframe_t) :: df
        type(lazyframe_t) :: scan
        character(200) :: msg
        integer :: stat

        call write_csv('i,l,r'//LF//'1,true,3'//LF//',,'//LF)
        df = read_csv(CSV_FILE, integer_columns=['i'], logical_columns=['l'], real_columns=['r'])
        call check(error, all(df%columns%dtype == [DT_INT64, DT_LOGICAL, DT_REAL64]), 'given types')
        call write_csv('i,l'//LF//'1,true'//LF//'2.5,yes'//LF)
        df = read_csv(CSV_FILE, integer_columns=['i'], stat=stat, errmsg=msg)
        call check(error, stat /= 0 .and. index(msg, 'row 3, column "i": "2.5" is not an integer') > 0, trim(msg))
        scan = scan_csv(CSV_FILE, logical_columns=['l'])
        df = scan%collect(stat, msg)
        call check(error, stat /= 0 .and. index(msg, 'row 3, column "l": "yes" is not true or false') > 0, trim(msg))
        call delete_csv()
    end subroutine

    subroutine write_rivers(n)
        !! A file with n rows and a bit of everything
        integer, intent(in) :: n
        character(6), parameter :: rivers(0:3) = [character(6) :: 'Wye', 'Severn', 'NA', 'Thames']
        character(:), allocatable :: text
        character(80) :: row
        integer :: i, pos
        allocate(character(len=80*(n+1)) :: text)
        text(:22) = 'id,river,flow,n,clean'//LF
        pos = 22
        do i = 1, n
            write(row, '(i0,3a,f0.3,a,i0,2a)') i, ',', trim(rivers(mod(i*i/3, 4))), ',', mod(i*7919, 10007) / 8.0_dp, ',', &
                mod(i*31, 13), ',', trim(merge('true ', 'false', mod(i, 5) < 2))
            if (mod(i, 11) == 0) write(row, '(i0,a)') i, ',Wye,,,'
            if (i > n - 5) write(row, '(i0,a)') i, ',Late,,3,'       ! A group without any flows
            row = trim(row)//LF
            text(pos+1:pos+len_trim(row)) = trim(row)
            pos = pos + len_trim(row)
        end do
        call write_csv(text(:pos))
    end subroutine

    subroutine test_steps(error)
        type(error_type), allocatable, intent(out) :: error
        type(dataframe_t) :: df, want, got
        type(lazyframe_t) :: scan, high
        integer, parameter :: sizes(3) = [100, 3000, 1000000]
        integer :: k

        call write_rivers(2000)
        df = read_csv(CSV_FILE)
        want = df%filter(col('flow') > 600.0_dp .and. col('river') /= 'Wye')
        want = want%with_columns([col('flow') * 2 .as. 'double', col('n') + 1 .as. 'n'])
        want = want%filter(col('n') > 3)
        do k = 1, 3
            call small_batches(sizes(k), 10)
            scan = scan_csv(CSV_FILE)
            high = scan%filter(col('flow') > 600.0_dp .and. col('river') /= 'Wye')
            high = high%with_columns([col('flow') * 2 .as. 'double', col('n') + 1 .as. 'n'])
            high = high%filter(col('n') > 3)
            got = high%collect()
            call check(error, identical(want, got), 'filter and with_columns')
            got = high%collect()
            call check(error, identical(want, got), 'collect twice')
            got = scan%collect()
            call check(error, identical(df, got), 'adding steps leaves the first scan as it was')
            scan = scan%filter(col('flow') < 0)
            got = scan%collect()
            call check(error, all(got%shape == [0, 5]) .and. all(got%columns%dtype == df%columns%dtype), 'no rows left')
        end do
        call normal_batches()
        call delete_csv()
    end subroutine

    subroutine test_filter_first(error)
        !! When the first step is a filter, the other columns are only put together for the rows
        !! that it keeps. That must give the same as filtering everything
        type(error_type), allocatable, intent(out) :: error
        integer, parameter :: ROWS(2) = [700, 60000]
        type(dataframe_t) :: df, want, got
        type(lazyframe_t) :: scan, filtered
        type(expr_t) :: conditions(7)
        character(:), allocatable :: text, newline
        character(200) :: row
        character(40) :: label
        integer(int64) :: used
        integer :: b, c, i, k, n

        conditions(1) = col('i') > 40
        conditions(2) = col('s') == 'name 7'
        conditions(3) = col('r') < 2.5_dp .and. col('l')
        conditions(4) = is_null(col('d'))
        conditions(5) = col('i') > 1000000                      ! Nothing
        conditions(6) = is_not_null(col('n'))
        conditions(7) = .not. is_null(col('i')) .or. col('l')   ! Null in some rows
        do k = 1, size(ROWS)
            n = ROWS(k)
            newline = trim(merge(CRLF, LF//' ', k == 1))
            allocate(character(len=200*n) :: text)
            text(:27) = 'i,r,s,l,d,t,mixed,n,none,z'//LF
            used = 27
            do i = 1, n
                write(row, '(i0,a,f0.3,a,i0,5a,i2.2,a,i2.2,a,i0,3a)') mod(i, 97), ',', 0.01_dp * mod(i, 501), &
                    ',"name ', mod(i, 13), '",', trim(merge('true ', 'false', mod(i, 3) == 0)), ',2024-01-', &
                    merge('0', '1', mod(i, 2) == 0), trim(merge('5', '1', mod(i, 7) < 3)), mod(i, 24), ':', &
                    mod(i, 60), ',', mod(i, 11), trim(merge('.5,', ',  ', i > n / 2)), &
                    trim(merge('4', ' ', mod(i, 50) == 3)), ',,end'
                ! Separate the date from the time, and leave some values out
                associate (date => index(row, '2024'))
                    row = row(:date+9)//',2024-02-03T'//row(date+10:)
                    if (mod(i, 17) == 0) row = row(:date-1)//row(date+10:)
                end associate
                if (mod(i, 19) == 0) row = row(index(row, ','):)
                if (mod(i, 23) == 0) row = row(:index(row, '"')-1)//'"a ""b"", '//newline//'c'//row(index(row, '",'):)
                if (mod(i, 401) == 0) row = trim(row)//newline
                row = trim(row)//newline
                text(used+1:used+len_trim(row)) = trim(row)
                used = used + len_trim(row)
            end do
            call write_csv(text(:used))
            deallocate(text)
            df = read_csv(CSV_FILE)
            call check(error, df%nrows == n .and. df%ncols == 10, 'the file is right')
            call check(error, df%columns(5)%dtype == DT_DATE .and. df%columns(6)%dtype == DT_DATETIME, 'the dates are too')
            if (allocated(error)) return
            do b = 1, 2
                if (k == 1) call small_batches(merge(500, 9000, b == 1))
                if (k == 2) call small_batches(merge(700000, 16000000, b == 1))
                scan = scan_csv(CSV_FILE)
                do c = 1, size(conditions)
                    write(label, '(3(a,i0))') 'condition ', c, ', rows ', n, ', batches ', b
                    want = df%filter(conditions(c))
                    filtered = scan%filter(conditions(c))
                    got = filtered%collect()
                    call check(error, identical(want, got), trim(label))
                    want = want%select('r,s,n')
                    filtered = filtered%select('r,s,n')
                    got = filtered%collect()
                    call check(error, identical(want, got), 'some of the columns, '//trim(label))
                end do
            end do
            call normal_batches()
        end do
        call delete_csv()
    end subroutine

    subroutine test_scan_head_tail(error)
        !! These have to carry on from one batch to the next
        type(error_type), allocatable, intent(out) :: error
        type(dataframe_t) :: df, high, want, got
        type(lazyframe_t) :: scan, step
        integer, parameter :: sizes(3) = [100, 3000, 1000000], rows(11) = &
            [0, 1, 7, 150, 1999, 2000, 5000, -1, -150, -1999, -5000]
        character(300) :: msg
        character(12) :: label
        integer :: k, i, n, stat

        call write_rivers(2000)
        df = read_csv(CSV_FILE)
        high = df%filter(col('flow') > 600.0_dp)
        do k = 1, size(sizes)
            call small_batches(sizes(k), 10)
            scan = scan_csv(CSV_FILE)
            do i = 1, size(rows)
                n = rows(i)
                write(label, '(a, i0)') ' ', n
                step = scan%head(n)
                got = step%collect()
                if (n == 0) then        ! Nothing is read that could correct the types from the tiny sample
                    call check(error, all(got%shape == [0, 5]), 'head'//label)
                else
                    call check(error, identical(df%head(n), got), 'head'//label)
                end if
                call step%write_csv(OUT_FILE)
                got = read_csv(OUT_FILE)
                want = df%head(n)
                call check(error, all(got%shape == want%shape), 'write head'//label)
                if (want%nrows > 0) call check(error, identical(want, got), 'write head'//label)
                step = scan%tail(n)
                got = step%collect()
                call check(error, identical(df%tail(n), got), 'tail'//label)
                call step%write_csv(OUT_FILE)
                got = read_csv(OUT_FILE)
                want = df%tail(n)
                call check(error, all(got%shape == want%shape), 'write tail'//label)

                ! With steps before and after
                step = scan%filter(col('flow') > 600.0_dp)
                step = step%head(n)
                step = step%with_columns([col('flow') * 2 .as. 'double'])
                got = step%collect()
                want = high%head(n)
                want = want%with_columns([col('flow') * 2 .as. 'double'])
                call check(error, identical(want, got), 'filter, head'//label)
                step = scan%filter(col('flow') > 600.0_dp)
                step = step%tail(n)
                step = step%group_by('river', [row_count(), max(col('n'))])
                got = step%collect()
                want = high%tail(n)
                want = want%group_by('river', [row_count(), max(col('n'))])
                call check(error, identical(want, got), 'filter, tail, group'//label)
            end do

            step = scan%head()
            got = step%collect()
            call check(error, identical(df%head(5), got), 'head is 5 rows by default')
            step = scan%tail()
            got = step%collect()
            call check(error, identical(df%tail(5), got), 'tail is 5 rows by default')
            ! Rows 101 to 110, and then all but the first and last of those
            step = scan%tail(-100)
            step = step%head(10)
            step = step%head(-1)
            step = step%tail(-1)
            got = step%collect()
            want = df%head(109)
            call check(error, identical(want%tail(8), got), 'several of them')
            step = scan%group_by('river', [sum(col('n'))])
            step = step%head(2)
            got = step%collect()
            want = df%group_by('river', [sum(col('n'))])
            call check(error, identical(want%head(2), got), 'head after group_by')
        end do

        ! A mistake at the end of the file shows how far it was read
        call small_batches(500, 60)
        call write_csv('a,b'//LF//repeat('1,2'//LF, 3000)//'1,2,3'//LF)
        scan = scan_csv(CSV_FILE)
        step = scan%head(10)
        got = step%collect(stat, msg)
        call check(error, stat == 0 .and. got%nrows == 10, 'head stops early')
        step = scan%tail(10)
        got = step%collect(stat, msg)
        call check(error, stat /= 0, 'tail reads everything')

        ! The type has to change before there are enough rows, or after
        call write_late(3000, '2.5')
        df = read_csv(CSV_FILE)
        scan = scan_csv(CSV_FILE)
        step = scan%head(-10)
        got = step%collect()
        call check(error, identical(df%head(-10), got), 'head when the sample is wrong')
        step = scan%tail(3500)
        got = step%collect()
        call check(error, identical(df%tail(3500), got), 'tail when the sample is wrong')
        call normal_batches()
        call delete_csv()
        call delete_out()
    end subroutine

    subroutine test_select(error)
        type(error_type), allocatable, intent(out) :: error
        type(dataframe_t) :: df, want, got
        type(lazyframe_t) :: scan, step
        character(200) :: msg
        integer, parameter :: sizes(2) = [300, 1000000]
        integer :: k, stat

        call write_rivers(1000)
        df = read_csv(CSV_FILE)
        want = df%select('n, river')
        call check(error, all(want%shape == [1000, 2]) .and. want%column_index('n') == 1 .and. &
                   want%column_index('river') == 2, 'select a list')
        call check(error, identical(want, df%select(['n    ', 'river'])), 'select an array')
        call check(error, identical(want, read_csv(CSV_FILE, columns=['n    ', 'river'])), 'select values')
        got = df%select('n,z', stat=stat, errmsg=msg)
        call check(error, stat /= 0 .and. index(msg, '"z"') > 0, 'select a missing column')
        got = df%select('n,n', stat=stat, errmsg=msg)
        call check(error, stat /= 0 .and. index(msg, 'more than one') > 0, 'select a column twice')
        do k = 1, 2
            call small_batches(sizes(k), 10)
            scan = scan_csv(CSV_FILE)
            step = scan%filter(col('flow') > 600.0_dp)
            step = step%with_columns([col('id') * 2 .as. 'double'])
            step = step%select('double,river')
            got = step%collect()
            want = df%with_columns([col('id') * 2 .as. 'double'])
            want = want%filter(col('flow') > 600.0_dp)
            want = want%select('double,river')
            call check(error, identical(want, got), 'filter on a column and then drop it')
            call step%write_csv(OUT_FILE)
            call check(error, identical(want, read_csv(OUT_FILE)), 'select and write')
            step = step%group_by('river', [sum(col('double'))])
            got = step%collect()
            call check(error, identical(want%group_by('river', [sum(col('double'))]), got), 'select and group')
            step = step%select(['double_sum'])
            got = step%collect()
            want = want%group_by('river', [sum(col('double'))])
            call check(error, identical(want%select('double_sum'), got), 'group and select')
            step = scan%select('id')
            step = step%filter(col('flow') > 600.0_dp)
            got = step%collect(stat, msg)
            call check(error, stat /= 0 .and. index(msg, '"flow"') > 0, 'use a column after dropping it')
            step = scan%select('z')
            got = step%collect(stat, msg)
            call check(error, stat /= 0 .and. index(msg, '"z"') > 0, 'select a missing column in a scan')
        end do
        call normal_batches()
        ! Maths and filling nulls, where only some batches have any
        call write_rivers(1000)
        df = read_csv(CSV_FILE)
        call small_batches(300, 10)
        scan = scan_csv(CSV_FILE)
        step = scan%with_columns([fill_null(col('flow'), 0) .as. 'filled', fill_null(col('river'), '?') .as. 'river', &
                                  sqrt(abs(col('flow'))) .as. 'root', col('n') ** 2 .as. 'square'])
        want = df%with_columns([fill_null(col('flow'), 0) .as. 'filled', fill_null(col('river'), '?') .as. 'river', &
                                sqrt(abs(col('flow'))) .as. 'root', col('n') ** 2 .as. 'square'])
        call check(error, identical(want, step%collect()), 'maths and fill_null')
        call normal_batches()
        ! Columns that aren't used shouldn't be read, so it doesn't matter if they don't fit
        call write_csv('a,b,c'//LF//'1,2,x'//LF//'3,4,y'//LF)
        scan = scan_csv(CSV_FILE, real_columns=['c'])
        step = scan%filter(col('a') > 1)
        step = step%select('b')
        got = step%collect()
        call check(error, all(got%shape == 1), 'only read the columns that are used')
        call delete_csv()
        call delete_out()
    end subroutine

    logical function close_to(a, b)
        !! As identical, but reals can be rounded differently
        type(dataframe_t), intent(in) :: a, b
        type(dataframe_t) :: c
        integer :: j
        c = b
        do j = 1, min(a%ncols, b%ncols)
            if (.not. (allocated(a%columns(j)%r64) .and. allocated(c%columns(j)%r64))) cycle
            if (a%nrows /= b%nrows) exit
            where (abs(a%columns(j)%r64 - c%columns(j)%r64) <= 1e-11_dp * abs(a%columns(j)%r64)) &
                c%columns(j)%r64 = a%columns(j)%r64
        end do
        close_to = identical(a, c)
    end function

    subroutine test_groups(error)
        !! Grouping in batches gives the same as reading everything first
        type(error_type), allocatable, intent(out) :: error
        type(dataframe_t) :: df, want(7), got
        type(lazyframe_t) :: scan, grouped
        type(expr_t), allocatable :: most(:)
        character(20) :: label
        integer, parameter :: sizes(3) = [150, 5000, 1000000]
        integer :: i, k

        most = [sum(col('flow')), mean(col('flow')), min(col('flow')), max(col('flow')), count(col('flow')), &
                std(col('flow')), var(col('n')), first_value(col('flow')), last_value(col('flow')), row_count(), &
                sum(col('n')), mean(col('n') * 2) .as. 'mean2', min(col('river')) .as. 'first_river', &
                max(col('clean')), mean(col('clean')), sum(col('clean')), std(col('flow') / 0) .as. 'nan']
        call write_rivers(3000)
        df = read_csv(CSV_FILE)
        want(1) = df%group_by('river', most)
        want(2) = df%group_by(['clean', 'n    '], most)
        want(3) = df%group_by('river, clean', [median(col('flow')), mean(col('flow'))])
        want(4) = df%with_columns([col('id') / 2 .as. 'half'])
        want(4) = want(4)%filter(col('flow') > 100)
        want(4) = want(4)%group_by('half', [sum(col('flow'))])
        want(4) = want(4)%filter(col('flow_sum') > 500)
        want(4) = want(4)%with_columns([col('flow_sum') * 2 .as. 'double'])
        want(5) = df%aggregate(most)
        want(6) = df%aggregate([median(col('flow')), quantile(col('flow'), 0.9), mean(col('flow'))])
        want(7) = df%filter(col('flow') > 100)
        want(7) = want(7)%aggregate([sum(col('flow')), row_count()])
        want(7) = want(7)%with_columns([col('flow_sum') / col('row_count') .as. 'ratio'])
        do i = 1, 3
            call small_batches(sizes(i), 10)
            scan = scan_csv(CSV_FILE)
            do k = 1, 7
                select case (k)
                case (1); grouped = scan%group_by('river', most)
                case (2); grouped = scan%group_by(['clean', 'n    '], most)
                case (3); grouped = scan%group_by('river, clean', [median(col('flow')), mean(col('flow'))])
                case (4)
                    grouped = scan%with_columns([col('id') / 2 .as. 'half'])
                    grouped = grouped%filter(col('flow') > 100)
                    grouped = grouped%group_by('half', [sum(col('flow'))])
                    grouped = grouped%filter(col('flow_sum') > 500)
                    grouped = grouped%with_columns([col('flow_sum') * 2 .as. 'double'])
                case (5); grouped = scan%aggregate(most)
                case (6); grouped = scan%aggregate([median(col('flow')), quantile(col('flow'), 0.9), mean(col('flow'))])
                case (7)
                    grouped = scan%filter(col('flow') > 100)
                    grouped = grouped%aggregate([sum(col('flow')), row_count()])
                    grouped = grouped%with_columns([col('flow_sum') / col('row_count') .as. 'ratio'])
                end select
                got = grouped%collect()
                write(label, '(a,i0,a,i0)') 'groups ', k, ' size ', i
                call check(error, close_to(want(k), got), label)
            end do
        end do
        call normal_batches()
        call delete_csv()
    end subroutine

    subroutine test_group_edges(error)
        type(error_type), allocatable, intent(out) :: error
        type(dataframe_t) :: df, got
        type(lazyframe_t) :: scan, grouped
        real(dp), allocatable :: x(:)
        integer, allocatable :: n(:)

        call write_rivers(200)
        call small_batches(100, 1)
        scan = scan_csv(CSV_FILE)
        grouped = scan%filter(col('id') < 0)
        grouped = grouped%group_by('river', [mean(col('flow')), min(col('river')) .as. 'r'])
        got = grouped%collect()
        call check(error, all(got%shape == [0, 3]) .and. all(got%columns%dtype == [DT_STRING, DT_REAL64, DT_STRING]), &
                   'groups with no rows')
        grouped = scan%filter(col('id') < 0)
        grouped = grouped%aggregate([mean(col('flow')), row_count(), max(col('river'))])
        got = grouped%collect()
        df = read_csv(CSV_FILE)
        df = df%filter(col('id') < 0)
        call check(error, identical(got, df%aggregate([mean(col('flow')), row_count(), max(col('river'))])), &
                   'aggregate with no rows')
        grouped = scan%aggregate([row_count()])
        got = grouped%collect()
        call check(error, got%columns(1)%i64(1) == 200, 'row_count needs no columns')
        grouped = scan%with_columns([lit(1) .as. 'k'])
        grouped = grouped%group_by('k', [row_count()])
        got = grouped%collect()
        call got%get('row_count', n)
        call check(error, same(n, [200]), 'grouping by a new column')
        ! The sum of these is too large for an integer
        call write_csv('k,x'//LF//repeat('1,9000000000000000000'//LF, 20))
        scan = scan_csv(CSV_FILE)
        grouped = scan%group_by('k', [mean(col('x')), std(col('x'))])
        got = grouped%collect()
        call got%get('x_mean', x)
        call check(error, abs(x(1) - 9e18_dp) <= 0, 'mean of large integers')
        ! Two group_bys
        call write_rivers(500)
        df = read_csv(CSV_FILE)
        df = df%group_by('river,n', [max(col('id')) .as. 'id'])
        df = df%group_by('n', [sum(col('id'))])
        scan = scan_csv(CSV_FILE)
        grouped = scan%group_by('river,n', [max(col('id')) .as. 'id'])
        grouped = grouped%group_by('n', [sum(col('id'))])
        got = grouped%collect()
        call check(error, identical(df, got), 'grouping twice')
        call normal_batches()
        call delete_csv()
    end subroutine

    subroutine write_late(n, late)
        !! n rows of integers and then one that's different. The sample misses it, as it isn't
        !! right at the end
        integer, intent(in) :: n
        character(*), intent(in) :: late
        character(:), allocatable :: text
        character(20) :: row
        integer :: i
        text = 'i,x,s'//LF
        do i = 1, n
            write(row, '(i0,a,i0,a)') i, ',', i, ',a'//LF
            text = text//trim(row)
        end do
        call write_csv(text//'7,'//late//',b'//LF//repeat('1,2,c'//LF, 40))
    end subroutine

    subroutine test_late_types(error)
        !! Values that don't fit the type from the sample
        type(error_type), allocatable, intent(out) :: error
        type(dataframe_t) :: df, got
        type(lazyframe_t) :: scan, step
        character(300) :: msg
        integer :: stat

        call small_batches(500, 60)
        call write_late(3000, '2.5')
        df = read_csv(CSV_FILE)
        scan = scan_csv(CSV_FILE)
        got = scan%collect()
        call check(error, identical(df, got) .and. got%columns(2)%dtype == DT_REAL64, 'read again as real')
        step = scan%group_by('s', [sum(col('x'))])
        got = step%collect()
        call check(error, identical(df%group_by('s', [sum(col('x'))]), got), 'group_by read again')
        call step%write_csv(OUT_FILE)
        call check(error, identical(read_csv(OUT_FILE), got), 'group_by read again and written')
        step = scan%filter(col('i') > 2990)
        call step%write_csv(OUT_FILE)
        call check(error, identical(read_csv(OUT_FILE), df%filter(col('i') > 2990)), 'written again')

        scan = scan_csv(CSV_FILE, reread=.false.)
        got = scan%collect(stat, msg)
        call check(error, stat /= 0 .and. index(msg, 'row 3002, column "x": "2.5" is not an integer') > 0 .and. &
                   index(msg, 'was int64 in a sample') > 0, 'reread=.false.: '//trim(msg))
        scan = scan_csv(CSV_FILE, reread=.false., real_columns=['x'])
        got = scan%collect()
        call check(error, identical(df, got), 'reread=.false. with types')
        scan = scan_csv(CSV_FILE, reread=.false.)
        step = scan%group_by('s', [sum(col('i'))])
        got = step%collect()
        call check(error, got%nrows == 3, 'columns that are not needed do not matter')

        ! A step that doesn't work with the right type
        call write_late(3000, 'oops')
        scan = scan_csv(CSV_FILE)
        step = scan%filter(col('x') > 5)
        got = step%collect(stat, msg)
        call check(error, stat /= 0 .and. index(msg, 'Column "x" is string, because of "oops" in row 3002') > 0, &
                   'why the type changed: '//trim(msg))
        got = scan%collect()
        call check(error, identical(read_csv(CSV_FILE), got), 'read again as string')
        call normal_batches()
        call delete_csv()
        call delete_out()
    end subroutine

    subroutine test_empty_sample(error)
        !! A column with nothing in the sample, that a step needs the type of
        type(error_type), allocatable, intent(out) :: error
        type(dataframe_t) :: df, got
        type(lazyframe_t) :: scan, step
        character(300) :: msg
        character(:), allocatable :: rows
        integer :: stat

        call small_batches(300, 15)
        rows = repeat('1,,'//LF, 2000)
        call write_csv('a,x,l'//LF//rows//'2,3.5,true'//LF//'3,4,false'//LF//rows)
        df = read_csv(CSV_FILE)
        scan = scan_csv(CSV_FILE)
        got = scan%collect()
        call check(error, identical(df, got), 'empty sample')
        step = scan%filter(col('x') > 3.7_dp)
        got = step%collect()
        call check(error, identical(df%filter(col('x') > 3.7_dp), got), 'filter with an empty sample')
        step = scan%filter(col('l'))
        got = step%collect()
        call check(error, identical(df%filter(col('l')), got), 'logical with an empty sample')
        scan = scan_csv(CSV_FILE, reread=.false.)
        step = scan%filter(col('x') > 3.7_dp)
        got = step%collect(stat, msg)
        call check(error, stat /= 0 .and. index(msg, 'no values for column "x"') > 0, 'filter without rereading')
        got = scan%collect(stat, msg)
        call check(error, stat /= 0 .and. index(msg, 'row 2002, column "x": "3.5" is not null') > 0, &
                   'values without rereading: '//trim(msg))
        ! Nothing at all in the file, so it's a string as with read_csv
        call write_csv('a,x'//LF//repeat('1,'//LF, 500))
        scan = scan_csv(CSV_FILE)
        step = scan%filter(col('x') > 3.7_dp)
        got = step%collect(stat, msg)
        call check(error, stat /= 0 .and. index(msg, 'string') > 0, 'filter on an empty column')
        call normal_batches()
        call delete_csv()
    end subroutine

    subroutine test_wrong_sample(error)
        !! Pieces of the sample can start inside quotes, where there's something that looks
        !! like rows but isn't. The result must still be right
        type(error_type), allocatable, intent(out) :: error
        type(dataframe_t) :: df, got
        type(lazyframe_t) :: scan
        character(300) :: msg
        integer :: stat

        call write_csv('a,b'//LF//'1,"'//LF//repeat('x,z'//LF, 3000)//'"'//LF//repeat('2,3'//LF, 100))
        call small_batches(5000, 60)
        df = read_csv(CSV_FILE)
        scan = scan_csv(CSV_FILE)
        got = scan%collect()
        call check(error, identical(df, got) .and. got%columns(1)%dtype == DT_INT64, 'wrong sample')
        scan = scan_csv(CSV_FILE, reread=.false.)
        got = scan%collect(stat, msg)
        call check(error, stat /= 0 .and. index(msg, 'wrong type for column "a"') > 0, 'wrong sample without rereading')
        call normal_batches()
        call delete_csv()
    end subroutine

    subroutine test_lazy_errors(error)
        type(error_type), allocatable, intent(out) :: error
        type(dataframe_t) :: df
        type(lazyframe_t) :: scan, step
        type(expr_t) :: nothing
        character(200) :: msg
        integer :: stat

        df = step%collect(stat, msg)
        call check(error, stat /= 0, 'collect without a scan')
        step = step%filter(col('a') > 1)
        df = step%collect(stat, msg)
        call check(error, stat /= 0, 'steps without a scan')
        scan = scan_csv('does_not_exist.csv', stat=stat)
        call check(error, stat /= 0, 'scan a missing file')
        call write_csv('a,b'//LF//'1,x'//LF)
        scan = scan_csv(CSV_FILE, columns=['z'], stat=stat)
        call check(error, stat /= 0, 'scan a missing column')
        call write_csv('a,a'//LF//'1,x'//LF)
        scan = scan_csv(CSV_FILE, stat=stat)
        call check(error, stat /= 0, 'scan duplicate columns')
        call write_csv('a,b'//LF//'1,x'//LF)
        scan = scan_csv(CSV_FILE)
        step = scan%filter(col('z') > 1)
        df = step%collect(stat, msg)
        call check(error, stat /= 0 .and. index(msg, '"z"') > 0, 'filter on a missing column')
        step = scan%filter(col('b') > 1)
        df = step%collect(stat, msg)
        call check(error, stat /= 0, 'filter with the wrong type')
        step = scan%filter(nothing)
        df = step%collect(stat, msg)
        call check(error, stat /= 0, 'empty filter')
        step = scan%with_columns([col('a') + 1])
        df = step%collect(stat, msg)
        call check(error, stat /= 0, 'with_columns without a name')
        step = scan%group_by('z', [row_count()])
        df = step%collect(stat, msg)
        call check(error, stat /= 0 .and. index(msg, '"z"') > 0, 'group by a missing column')
        step = scan%group_by('a', [sum(col('b'))])
        df = step%collect(stat, msg)
        call check(error, stat /= 0, 'sum of strings')
        step = scan%group_by('a', [col('b')])
        df = step%collect(stat, msg)
        call check(error, stat /= 0, 'group_by without an aggregate')
        step = scan%group_by('a', [row_count() .as. 'n'])
        step = step%filter(col('b') == 'x')
        df = step%collect(stat, msg)
        call check(error, stat /= 0, 'mistake after group_by')
        call scan%write_csv('no/such/directory.csv', stat=stat, errmsg=msg)
        call check(error, stat /= 0 .and. index(msg, 'writing') > 0, 'write to a missing directory')
        call df%write_csv('no/such/directory.csv', stat=stat, errmsg=msg)
        call check(error, stat /= 0 .and. index(msg, 'writing') > 0, 'write a dataframe to a missing directory')
        call delete_csv()
    end subroutine

    subroutine test_write(error)
        type(error_type), allocatable, intent(out) :: error
        type(dataframe_t) :: df, got
        type(column_t) :: columns(5)
        character(20) :: s(5)
        logical :: valid(5)

        s = [character(20) :: 'plain', 'a,b', 'say "hi"', 'two'//LF//'lines', '']
        valid = [.true., .true., .false., .true., .true.]
        columns(1) = column_t([1, -2, 3, 4, -5], 'i', valid)
        columns(2) = column_t([0.5_dp, 2.0_dp, 0.0_dp, -1e-9_dp, 1e300_dp], 'r,x', valid)
        columns(3) = column_t([.true., .false., .false., .true., .false.], 'l', valid)
        columns(4) = column_t(s, 's')
        columns(5) = column_t([0.1, 2.0, 0.0, -1e-9, 1e30], 'r32')
        df = dataframe_t(columns)
        call df%write_csv(OUT_FILE)
        call check(error, contents(OUT_FILE) == 'i,"r,x",l,s,r32'//LF//'1,0.5,true,plain,0.1'//LF// &
                   '-2,2.0,false,"a,b",2.0'//LF//',,,"say ""hi""",0.0'//LF//'4,-1.0e-9,true,"two'//LF//'lines",-1.0e-9'//LF// &
                   '-5,1.0e300,false,"",1.0e30'//LF, 'written text')
        got = read_csv(OUT_FILE)
        call check(error, all(got%columns(4)%offsets == df%columns(4)%offsets) .and. &
                   all(abs(got%columns(2)%r64 - df%columns(2)%r64) <= 0), 'read what was written')
        call df%write_csv(OUT_FILE, delimiter=';', has_header=.false., null_value='-')
        call check(error, index(contents(OUT_FILE), '1;0.5;true;plain;0.1'//LF//'-2;2.0;false;a,b;2.0'//LF//'-;-;-;') == 1, &
                   'write options')
        got = df%filter(col('i') > 100)
        call got%write_csv(OUT_FILE)
        got = read_csv(OUT_FILE)
        call check(error, all(got%shape == [0, 5]), 'write no rows')
        df = dataframe_t([column_t([1, 2, 3], 'only', valid=[.true., .false., .true.])])
        call df%write_csv(OUT_FILE)
        got = read_csv(OUT_FILE)
        call check(error, got%nrows == 3 .and. got%columns(1)%null_count == 1, 'write nulls in a single column')
        call delete_out()
    end subroutine

    subroutine test_write_numbers(error)
        !! Every number must be exactly the same when it's read back
        type(error_type), allocatable, intent(out) :: error
        integer, parameter :: n = 30000
        type(dataframe_t) :: df, got
        type(column_t) :: columns(5)
        real(dp), allocatable :: x(:), y(:)
        real(real32), allocatable :: single(:), z(:)
        integer(int64), allocatable :: big(:)
        integer :: i, k

        call random_seed(size=k)
        call random_seed(put=[(i, i = 1, k)])
        allocate(x(n), y(n), single(n), big(n))
        call random_number(x)
        call random_number(y)
        do i = 1, n
            big(i) = int((x(i) - 0.5_dp) * 1.8e19_dp, int64)
            single(i) = real((x(i) - 0.5_dp) * 10.0_dp**(mod(i, 70) - 35), real32)
            y(i) = nint(y(i) * 1e7_dp) / 10.0_dp**mod(i, 12)
            x(i) = (x(i) - 0.5_dp) * 10.0_dp**(mod(i, 610) - 305)
        end do
        x(:6) = [huge(x), tiny(x), -0.0_dp, 5e-324_dp, 0.30000000000000004_dp, 123456789012345680.0_dp]
        big(:3) = [huge(big), -huge(big) - 1, 0_int64]
        single(:3) = [huge(single), tiny(single), 16777216.0_real32]
        columns(1) = column_t(x, 'x')
        columns(2) = column_t(y, 'y')
        columns(3) = column_t(single, 'single')
        columns(4) = column_t(big, 'big')
        columns(5) = column_t([(sqrt(real(i, dp)), i = 1, n)], 'root')
        df = dataframe_t(columns)
        call df%write_csv(OUT_FILE)
        got = read_csv(OUT_FILE)
        call check(error, all(transfer(got%columns(1)%r64, big) == transfer(x, big)), 'write reals')
        call check(error, all(abs(got%columns(2)%r64 - y) <= 0), 'write decimals')
        call got%get('single', z)
        call check(error, all(abs(z - single) <= 0), 'write real32')
        call check(error, all(got%columns(4)%i64 == big), 'write integers')
        call check(error, all(abs(got%columns(5)%r64 - df%columns(5)%r64) <= 0), 'write square roots')
        x(:2) = [ieee_value(1.0_dp, ieee_quiet_nan), -ieee_value(1.0_dp, ieee_positive_inf)]
        df = dataframe_t([column_t(x(:2), 'x')])
        call df%write_csv(OUT_FILE)
        call check(error, contents(OUT_FILE) == 'x'//LF//'NaN'//LF//'-inf'//LF, 'write NaN and infinity')
        call delete_out()
    end subroutine

    subroutine test_write_scan(error)
        type(error_type), allocatable, intent(out) :: error
        type(dataframe_t) :: df, got
        type(lazyframe_t) :: scan
        integer, parameter :: sizes(2) = [1000, 1000000]
        character(:), allocatable :: text
        integer :: k, stat
        logical :: exists

        call write_rivers(2000)
        df = read_csv(CSV_FILE)
        do k = 1, 2
            call small_batches(sizes(k), 10)
            scan = scan_csv(CSV_FILE)
            scan = scan%filter(col('flow') > 600.0_dp)
            scan = scan%with_columns([col('flow') / 3 .as. 'third'])
            call scan%write_csv(OUT_FILE)
            got = df%filter(col('flow') > 600.0_dp)
            got = got%with_columns([col('flow') / 3 .as. 'third'])
            call check(error, identical(got, read_csv(OUT_FILE)), 'write a scan')
            scan = scan%group_by('river', [max(col('third'))])
            call scan%write_csv(OUT_FILE, delimiter=';')
            call check(error, identical(got%group_by('river', [max(col('third'))]), read_csv(OUT_FILE, delimiter=';')), &
                       'write groups')
            scan = scan_csv(CSV_FILE)
            scan = scan%filter(col('flow') < 0)
            call scan%write_csv(OUT_FILE)
            call check(error, contents(OUT_FILE) == 'id,river,flow,n,clean'//LF, 'write a scan with no rows')
        end do
        ! If it fails, the old file must still be there
        call small_batches(1000, 10)
        text = contents(CSV_FILE)
        call write_csv(text//'1,2'//LF)
        scan = scan_csv(CSV_FILE)
        call scan%write_csv(OUT_FILE, stat=stat)
        inquire(file=OUT_FILE//'.partial', exist=exists)
        call check(error, stat /= 0 .and. .not. exists .and. contents(OUT_FILE) == 'id,river,flow,n,clean'//LF, &
                   'keep the old file after an error')
        ! Replacing the file that's being read, by its own name and another one
        call write_csv(text)
        do k = 1, 2
            scan = scan_csv(CSV_FILE)
            scan = scan%filter(col('id') > 100 * k)
            if (k == 1) call scan%write_csv(CSV_FILE)
            if (k == 2) call scan%write_csv('./'//CSV_FILE)
            got = df%filter(col('id') > 100 * k)
            call check(error, identical(got, read_csv(CSV_FILE)), 'replace the file being read')
        end do
        call normal_batches()
        call delete_csv()
        call delete_out()
    end subroutine

    function contents(path) result(text)
        character(*), intent(in) :: path
        character(:), allocatable :: text
        integer :: n, unit
        open(newunit=unit, file=path, access='stream', form='unformatted', status='old')
        inquire(unit=unit, size=n)
        allocate(character(len=n) :: text)
        read(unit) text
        close(unit)
    end function

    subroutine delete_out()
        integer :: unit
        open(newunit=unit, file=OUT_FILE)
        close(unit, status='delete')
    end subroutine

end module

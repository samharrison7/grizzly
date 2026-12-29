module suite_threads
    !! Results must be the same with any number of threads
    use, intrinsic :: iso_fortran_env, only: int64, dp => real64
    use testdrive, only: error_type, new_unittest, unittest_type
    use grizzly
    use csv_reader_mod, only: batch_size, min_block, map_files, mapped_batches
    use parallel_mod, only: threads_for, threads_for_blocks
    use helpers, only: check, identical, LF, CSV_FILE, same, from_csv, write_csv, delete_csv
    !$ use omp_lib, only: omp_set_num_threads, omp_get_max_threads, omp_in_parallel
    implicit none
    private
    public :: collect_threads

  contains

    subroutine collect_threads(tests)
        !! List the tests in this suite
        type(unittest_type), allocatable, intent(out) :: tests(:)
        tests = [ &
            new_unittest('csv_threads', test_csv_threads), &
            new_unittest('lazy_threads', test_lazy_threads), &
            new_unittest('threads', test_threads), &
            new_unittest('threads_for', test_threads_for)]
    end subroutine

    subroutine test_threads_for(error)
        !! Small dataframes don't use lots of threads. This only asks how many, without starting any
        type(error_type), allocatable, intent(out) :: error
        integer :: before
        call check(error, threads_for(0) == 1 .and. threads_for(49999) == 1, 'one thread for few rows')
        before = 1
        !$ before = omp_get_max_threads()
        !$ call omp_set_num_threads(64)
        !$ call check(error, threads_for(50000) == 16 .and. threads_for(1000000) == 20, 'at least 50000 rows each over 16')
        !$ call check(error, threads_for(3200000) == 64 .and. threads_for(huge(1)) == 64, 'as many as are allowed')
        !$ call check(error, threads_for_blocks(64) == 16 .and. threads_for_blocks(3) == 3, 'blocks of a CSV file')
        !$ call omp_set_num_threads(4)
        !$ call check(error, threads_for(50000) == 4 .and. threads_for_blocks(64) == 4, 'fewer threads than that')
        !$ call omp_set_num_threads(before)
        call check(error, before > 0, 'number of threads')
    end subroutine

    subroutine test_csv_threads(error)
        !! Files big enough to be split between threads. Without OpenMP these still run,
        !! but on one thread
        type(error_type), allocatable, intent(out) :: error
        integer, parameter :: n = 60000
        character(20), parameter :: styles(3) = [character(20) :: 'plain', 'quoted newlines', 'stray quotes']
        type(dataframe_t) :: df
        character(:), allocatable :: text, s(:)
        character(30) :: notes(0:2)
        character(80) :: row
        character(200) :: msg, first_msg
        character(40) :: label
        real(dp), allocatable :: x(:)
        integer, allocatable :: i(:)
        logical, allocatable :: valid(:)
        integer :: k, pos, style, threads, before, stat

        before = 1
        !$ before = omp_get_max_threads()
        !$ call check(error, .not. omp_in_parallel(), 'run the tests one at a time, or Grizzly only uses one thread')
        do style = 1, size(styles)
            select case (style)
            case (1); notes = [character(30) :: 'abc', 'defgh', '-']
            case (2); notes = [character(30) :: '"a,'//LF//'1,2,3,4'//LF//'"', 'b', '"say ""hi"""']
            case (3); notes = [character(30) :: '5" pipe', 'c', 'd']
            end select
            allocate(character(len=80*n) :: text)
            text(1:16) = 'id,x,code,gap,s'//LF
            pos = 16
            do k = 1, n
                ! gap is null for the first half, and code is only a string due to the last row
                write(row, '(i0,a,f0.3,a,i5.5,a)') k, ',', k / 8.0_dp, ',', k, ','
                if (mod(k, 7) == 0) write(row, '(i0,a,i5.5,a)') k, ',,', k, ','
                if (k == n) row = '60000,1,oops,'
                if (k > n / 2) row = trim(row)//'1'
                row = trim(row)//','//trim(notes(mod(k, 3)))//LF
                text(pos+1:pos+len_trim(row)) = trim(row)
                pos = pos + len_trim(row)
            end do
            call write_csv(text(:pos))
            do threads = 1, 7, 3
                !$ call omp_set_num_threads(threads)
                write(label, '(a,i0,a)') trim(styles(style))//', ', threads, ' threads'
                df = read_csv(CSV_FILE)
                call check(error, all(df%shape == [n, 5]), 'csv shape, '//label)
                if (df%nrows /= n) cycle
                call df%get('id', i)
                call check(error, all(i == [(k, k = 1, n)]), 'csv integers, '//label)
                call df%get('x', x, valid)
                call check(error, all(valid .eqv. [(mod(k, 7) /= 0, k = 1, n)]), 'csv nulls, '//label)
                call check(error, all(x == i / 8.0_dp .or. .not. valid .or. i == n), 'csv reals, '//label)
                call df%get('code', s)
                call check(error, s(1) == '00001' .and. s(30001) == '30001' .and. s(n) == 'oops', 'csv strings, &
                           '//label)
                call df%get('gap', i, valid)
                call check(error, all(valid .eqv. [(k > n / 2, k = 1, n)]) .and. sum(i) == n / 2, 'csv half null, &
                           '//label)
                call df%get('s', s)
                select case (style)
                case (1); call check(error, s(n) == 'abc' .and. s(n-1) == '-', 'csv last strings, '//label)
                case (2)
                call check(error, s(n) == 'a,'//LF//'1,2,3,4'//LF .and. s(n-1) == 'say "hi"', 'csv quotes, '//label)
                case (3); call check(error, s(n) == '5" pipe' .and. s(n-1) == 'd', 'csv stray quotes, '//label)
                end select
            end do
            ! Errors must give the right row, whichever block it's in
            text(pos+1:pos+4) = '1,2'//LF
            call write_csv(text(:pos+4))
            do threads = 1, 7, 3
                !$ call omp_set_num_threads(threads)
                df = read_csv(CSV_FILE, stat=stat, errmsg=msg)
                if (threads == 1) first_msg = msg
                call check(error, stat /= 0 .and. msg == first_msg .and. index(msg, 'row 60002 ') > 0, &
                           'csv error row')
            end do
            deallocate(text)
        end do

        ! The first blocks are integers and the last one isn't
        allocate(character(len=20*n) :: text)
        text(1:4) = 'a,b'//LF
        pos = 4
        do k = 1, n
            write(row, '(i0,a)') k, ',-0'
            if (k == n) row = '0.5,0.5'
            row = trim(row)//LF
            text(pos+1:pos+len_trim(row)) = trim(row)
            pos = pos + len_trim(row)
        end do
        !$ call omp_set_num_threads(4)
        df = from_csv(text(:pos))
        call check(error, all(df%columns%dtype == DT_REAL64), 'csv blocks with different types')
        call df%get('a', x)
        call check(error, all(x(:n-1) == [(k, k = 1, n-1)]) .and. x(n) == 0.5_dp, 'csv integer blocks become real')
        call df%get('b', x)
        call check(error, all(sign(1.0_dp, x(:n-1)) < 0) .and. x(n) == 0.5_dp, 'csv minus zero in blocks')
        call delete_csv()
        !$ call omp_set_num_threads(before)
    end subroutine

    subroutine test_lazy_threads(error)
        !! Scans must give exactly the same with any number of threads, and so must writing
        type(error_type), allocatable, intent(out) :: error
        integer, parameter :: n = 60000
        type(dataframe_t) :: df, one(7), many(7)
        type(lazyframe_t) :: scan, step
        integer(int64) :: old_batch, old_block, old_mapped
        character(20) :: label
        integer :: before, i, j, threads

        before = 1
        !$ before = omp_get_max_threads()
        df = dataframe_t([column_t([(i, i = 1, n)], 'id'), column_t([(mod(i, 7), i = 1, n)], 'key'), &
                          column_t([(sin(real(i, dp)) * 1000, i = 1, n)], 'x', valid=[(mod(i, 11) /= 0, i = 1, n)])])
        old_batch = batch_size
        old_block = min_block
        old_mapped = mapped_batches
        batch_size = 300000
        mapped_batches = 2
        min_block = 20000
        do threads = 1, 7, 3
            !$ call omp_set_num_threads(threads)
            call df%write_csv(CSV_FILE)
            scan = scan_csv(CSV_FILE)
            many(1) = scan%collect()
            step = scan%group_by('key', [mean(col('x')), std(col('x')), sum(col('x')), median(col('x')) .as. 'm'])
            many(2) = step%collect()
            step = scan%filter(col('x') > 0)
            step = step%group_by('key', [mean(col('x')), std(col('x')), sum(col('x')), row_count()])
            many(3) = step%collect()
            many(4) = read_csv(CSV_FILE)
            map_files = .false.
            many(5) = read_csv(CSV_FILE)
            map_files = .true.
            step = scan%filter(col('x') > 0)
            step = step%head(-20000)
            many(6) = step%collect()
            step = scan%tail(55000)
            many(7) = step%collect()
            if (threads == 1) one = many
            call check(error, identical(many(4), many(5)), 'mapping the file changed the result')
            do j = 1, size(many)
                write(label, '(i0,a,i0)') threads, ' threads, result ', j
                call check(error, identical(one(j), many(j)), 'scan or read with '//trim(label))
            end do
        end do
        call check(error, all(abs(many(1)%columns(3)%r64 - df%columns(3)%r64) <= 0), 'read what was written')
        batch_size = old_batch
        mapped_batches = old_mapped
        min_block = old_block
        !$ call omp_set_num_threads(before)
        call delete_csv()
    end subroutine

    subroutine test_threads(error)
        !! filter, sort and group_by must give exactly the same with any number of threads.
        !! The numbers of distinct values are chosen to use each method of grouping
        type(error_type), allocatable, intent(out) :: error
        integer, parameter :: n = 200000, distinct(3) = [3, 1000, 150000]
        type(dataframe_t) :: df, one(8), many(8)
        integer, allocatable :: id(:), key(:), total(:)
        real(dp), allocatable :: x(:)
        logical, allocatable :: valid(:)
        character(10), allocatable :: s(:)
        character(40) :: label
        integer :: i, j, k, before, threads

        before = 1
        !$ before = omp_get_max_threads()
        !$ call check(error, .not. omp_in_parallel(), 'run the tests one at a time, or Grizzly only uses one thread')
        id = [(i, i = 1, n)]
        allocate(key(n), x(n), s(n))
        do k = 1, size(distinct)
            do i = 1, n
                key(i) = int(mod(i * 7919_int64, int(distinct(k), int64)))
                x(i) = sin(real(i, dp)) * 1000
                write(s(i), '(a,i0)') 'k', key(i)
            end do
            valid = mod(id, 11) /= 0
            df = dataframe_t([column_t(id, 'id'), column_t(key, 'key'), column_t(x, 'x', valid=valid), &
                              column_t(s, 's', valid=mod(id, 13) /= 0)])
            do threads = 1, 9, 2
                !$ call omp_set_num_threads(threads)
                many(1) = df%filter(col('x') * 2 > 1 .or. col('s') == 'k1')
                many(2) = df%sort('x')
                many(3) = df%sort('s,x', descending=.true.)
                many(4) = df%group_by('key', [sum(col('x')), std(col('x')), median(col('x')), last_value(col('s')), &
                                              min(col('s')), max(col('x')), row_count()])
                many(5) = df%group_by('s', [mean(col('x') * 2) .as. 'm', first_value(col('id')), count(col('x'))])
                many(6) = df%group_by('key,s', [sum(col('id')), var(col('x'))])
                many(7) = df%aggregate([sum(col('x')), std(col('x')), median(col('x')), mean(col('x') * 2) .as. 'm', &
                                        min(col('s')), max(col('x')), last_value(col('id'))])
                many(8) = df%group_by('x', [row_count(), sum(col('id'))])
                if (threads == 1) one = many
                do j = 1, size(many)
                    write(label, '(i0,a,i0,a,i0,a)') distinct(k), ' values, ', threads, ' threads, result ', j
                    call check(error, identical(one(j), many(j)), trim(label))
                end do
            end do
            ! And that it's right
            call many(1)%get('id', total)
            call check(error, same(total, pack(id, (x * 2 > 1 .and. valid) .or. (key == 1 .and. mod(id, 13) /= 0))), &
                       'filter with threads')
            call many(2)%get('id', total)
            i = count(valid)
            call check(error, all(x(total(2:i)) >= x(total(:i-1))) .and. all(total(i+2:) > total(i+1:n-1)), &
                       'sort with threads')
            call many(4)%get('key', total)
            call check(error, all(total(:3) == key(:3)) .and. size(total) == distinct(k), 'group order with threads')
        end do
        !$ call omp_set_num_threads(before)
    end subroutine

end module

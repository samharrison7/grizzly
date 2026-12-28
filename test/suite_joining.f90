module suite_joining
    !! join, for dataframes and scans
    use, intrinsic :: iso_fortran_env, only: int64, dp => real64
    use, intrinsic :: ieee_arithmetic, only: ieee_value, ieee_quiet_nan
    use testdrive, only: error_type, new_unittest, unittest_type
    use grizzly
    use csv_reader_mod, only: batch_size
    use helpers, only: check, delete_csv, from_csv, identical, write_csv, CSV_FILE, LF
    !$ use omp_lib, only: omp_set_num_threads, omp_get_max_threads
    implicit none
    private
    public :: collect_joining

    character(5), parameter :: KINDS(5) = ['inner', 'left ', 'full ', 'semi ', 'anti ']

  contains

    subroutine collect_joining(tests)
        !! List the tests in this suite
        type(unittest_type), allocatable, intent(out) :: tests(:)
        tests = [ &
            new_unittest('kinds', test_kinds), &
            new_unittest('keys', test_keys), &
            new_unittest('names', test_names), &
            new_unittest('empty', test_empty), &
            new_unittest('random', test_random), &
            new_unittest('threads', test_threads), &
            new_unittest('hash_table', test_hash_table), &
            new_unittest('scan', test_scan), &
            new_unittest('scan_errors', test_scan_errors)]
    end subroutine

    function flows() result(df)
        type(dataframe_t) :: df
        df = dataframe_t([column_t(['Wye   ', 'Thames', 'Severn', 'Wye   ', 'none  '], 'river', &
                                   valid=[.true., .true., .true., .true., .false.]), &
                          column_t([1.0_dp, 2.0_dp, 3.0_dp, 4.0_dp, 5.0_dp], 'flow')])
    end function

    function rivers() result(df)
        type(dataframe_t) :: df
        df = dataframe_t([column_t([250, 0, 346, 185, 100], 'length', valid=[.true., .false., .true., .true., .true.]), &
                          column_t(['Wye   ', 'Severn', 'Thames', 'Tweed ', 'none  '], 'river', &
                                   valid=[.true., .true., .true., .true., .false.]), &
                          column_t(['W', '-', 'E', 'N', 'x'], 'side', valid=[.true., .false., .true., .true., .true.])])
    end function

    logical function rows_are(df, want)
        !! Is each row of the dataframe the same as this text?
        type(dataframe_t), intent(in) :: df
        character(*), intent(in) :: want(:)
        character(:), allocatable :: row
        integer :: i, j
        rows_are = df%nrows == size(want)
        if (.not. rows_are) return
        do i = 1, df%nrows
            row = ''
            do j = 1, df%ncols
                row = row//' '//df%columns(j)%format_value(i)
            end do
            rows_are = rows_are .and. row(2:) == want(i)
        end do
    end function

    subroutine test_kinds(error)
        type(error_type), allocatable, intent(out) :: error
        type(dataframe_t) :: a, b, two
        a = flows()
        b = rivers()
        a = dataframe_t([a%columns(1), column_t([1, 2, 3, 4, 5], 'id')])
        call check(error, rows_are(a%join(b, 'river'), [character(40) :: 'Wye 1 250 W', 'Thames 2 346 E', &
                                   'Severn 3 null null', 'Wye 4 250 W']), 'inner')
        call check(error, rows_are(a%join(b, 'river', how='left'), [character(40) :: 'Wye 1 250 W', 'Thames 2 346 E', &
                                   'Severn 3 null null', 'Wye 4 250 W', 'null 5 null null']), 'left')
        call check(error, rows_are(a%join(b, 'river', how='full'), [character(40) :: 'Wye 1 250 W', 'Thames 2 346 E', &
                                   'Severn 3 null null', 'Wye 4 250 W', 'null 5 null null', 'Tweed null 185 N', &
                                   'null null 100 x']), 'full')
        call check(error, rows_are(a%join(b, 'river', how='semi'), &
                                   [character(40) :: 'Wye 1', 'Thames 2', 'Severn 3', 'Wye 4']), 'semi')
        call check(error, rows_are(a%join(b, 'river', how='anti'), [character(40) :: 'null 5']), 'anti')
        ! Several matches on the right
        two = b%join(a, 'river')
        call check(error, rows_are(two, [character(40) :: '250 Wye W 1', '250 Wye W 4', 'null Severn null 3', &
                                         '346 Thames E 2']), 'several matches')
        call check(error, rows_are(b%join(a, 'river', how='semi'), [character(40) :: '250 Wye W', 'null Severn null', &
                                   '346 Thames E']), 'semi with several matches')
        two = b%join(a, 'river', how='left')
        call check(error, two%columns(4)%dtype == DT_INT32 .and. two%columns(4)%null_count == 2, 'the type is kept')
        two = a%join(a, 'river')
        call check(error, two%nrows == 6, 'join to itself')
    end subroutine

    subroutine test_keys(error)
        !! More than one key, and different types
        type(error_type), allocatable, intent(out) :: error
        type(dataframe_t) :: a, b, out
        real(dp) :: nan
        character(200) :: msg
        integer :: stat

        nan = ieee_value(1.0_dp, ieee_quiet_nan)
        a = from_csv('site,date,x'//LF//'a,2024-01-01,1'//LF//'b,2024-01-01,2'//LF//'a,2024-01-02,3'//LF//'a,,4'//LF)
        b = from_csv('date,site,y'//LF//'2024-01-02,a,10'//LF//'2024-01-01,a,20'//LF//',a,30'//LF//'2024-01-02,b,40'//LF)
        call check(error, rows_are(a%join(b, 'site,date'), [character(40) :: 'a 2024-01-01 1 20', 'a 2024-01-02 3 10']), 'list')
        call check(error, identical(a%join(b, ['site', 'date']), a%join(b, 'site, date')), 'array')
        call check(error, rows_are(a%join(b, 'date,site', how='full'), [character(40) :: 'a 2024-01-01 1 20', &
                   'b 2024-01-01 2 null', 'a 2024-01-02 3 10', 'a null 4 null', 'a null null 30', 'b 2024-01-02 null 40']), 'full')

        a = dataframe_t([column_t([1, 2, 3], 'k')])
        b = dataframe_t([column_t([3.0_dp, 1.5_dp, 1.0_dp, nan], 'k'), column_t([1, 2, 3, 4], 'y')])
        out = a%join(b, 'k', how='left')
        call check(error, rows_are(out, [character(40) :: '1 3', '2 null', '3 1']) .and. out%columns(1)%dtype == DT_INT32, &
                   'integers with reals')
        out = a%join(b, 'k', how='full')
        call check(error, out%nrows == 5 .and. out%columns(1)%dtype == DT_REAL64, 'full with integers and reals')
        out = b%join(b, 'k')
        call check(error, out%nrows == 4, 'NaN matches NaN')
        a = from_csv('t,x'//LF//'2024-01-01,1'//LF//'2024-01-02,2'//LF)
        b = from_csv('t,y'//LF//'2024-01-02 00:00,1'//LF//'2024-01-01 09:00,2'//LF)
        out = a%join(b, 't')
        call check(error, rows_are(out, [character(40) :: '2024-01-02 2 1']), 'dates with datetimes')
        a = a%with_columns([col('t') - '2024-01-01' .as. 'd', col('x') > 1 .as. 'l'])
        out = a%join(a, 'd,l')
        call check(error, out%nrows == 2, 'durations and logicals')

        out = a%join(b, 'x', stat=stat, errmsg=msg)
        call check(error, stat /= 0 .and. msg == 'the other dataframe has no column called "x"', 'not in the other')
        out = a%join(b, 'y', stat=stat, errmsg=msg)
        call check(error, stat /= 0 .and. msg == 'no column called "y"', 'not in this one')
        b = b%rename('y', 'x')
        b = b%with_columns([col('t') .as. 'x'])
        out = a%join(b, 'x', stat=stat, errmsg=msg)
        call check(error, stat /= 0 .and. msg == 'column "x" is int64 in one dataframe and datetime in another', 'types')
        out = a%join(b, 't', how='outer', stat=stat, errmsg=msg)
        call check(error, stat /= 0 .and. msg == 'how must be inner, left, full, semi or anti, not "outer"', 'how')
        out = a%join(b, 't', stat=stat)
        call check(error, stat == 0, 'stat')
    end subroutine

    subroutine test_names(error)
        type(error_type), allocatable, intent(out) :: error
        type(dataframe_t) :: a, b, out
        character(200) :: msg
        integer :: stat
        a = dataframe_t([column_t([1, 2], 'id'), column_t([5, 6], 'x')])
        b = dataframe_t([column_t([7, 8], 'x'), column_t([1, 2], 'id'), column_t([9, 9], 'y')])
        out = a%join(b, 'id')
        call check(error, all(out%names() == ['id     ', 'x      ', 'x_right', 'y      ']), 'default suffix')
        out = a%join(b, 'id', suffix='_2')
        call check(error, all(out%names() == ['id ', 'x  ', 'x_2', 'y  ']), 'suffix')
        out = out%join(b, 'id', suffix='_2', stat=stat, errmsg=msg)
        call check(error, stat /= 0 .and. msg == 'more than one column is called "x_2"', 'suffix that is taken')
        out = a%join(b, 'id', suffix='', stat=stat)
        call check(error, stat /= 0, 'no suffix')
        out = a%join(b, 'x,id', how='anti')
        call check(error, identical(out, a), 'anti')
    end subroutine

    subroutine test_empty(error)
        type(error_type), allocatable, intent(out) :: error
        type(dataframe_t) :: a, b, none, out, nothing
        character(200) :: msg
        integer :: k, stat
        a = flows()
        b = rivers()
        none = b%filter(col('length') > 1000)
        do k = 1, size(KINDS)
            out = a%join(none, 'river', how=KINDS(k))
            call check(error, out%nrows == merge(5, 0, any(k == [2, 3, 5])), 'empty right, '//KINDS(k))
            if (any(k == [2, 3])) call check(error, out%columns(3)%null_count == 5 .and. out%columns(4)%null_count == 5 .and. &
                                             out%columns(4)%dtype == DT_STRING, 'nulls, '//KINDS(k))
            out = none%join(a, 'river', how=KINDS(k))
            call check(error, out%nrows == merge(5, 0, k == 3), 'empty left, '//KINDS(k))
            out = none%join(none, 'river', how=KINDS(k))
            call check(error, out%nrows == 0, 'both empty, '//KINDS(k))
        end do
        b = dataframe_t([column_t([1, 2], 'river', valid=[.false., .false.])])
        out = a%join(b, 'river', how='left')
        call check(error, identical(out, a), 'a key that is all null fits any type')
        out = a%join(nothing, 'river', stat=stat, errmsg=msg)
        call check(error, stat /= 0, 'no columns on the right')
        out = nothing%join(a, 'river', stat=stat, errmsg=msg)
        call check(error, stat /= 0, 'no columns on the left')
    end subroutine

    subroutine test_random(error)
        !! Compare with checking every pair of rows
        type(error_type), allocatable, intent(out) :: error
        type(dataframe_t) :: a, b, out
        integer, allocatable :: ka(:), kb(:), la(:), lb(:), want(:,:), i1(:), i2(:)
        logical, allocatable :: va(:), vb(:), valid1(:), valid2(:), hit(:)
        real(dp), allocatable :: r(:)
        character(40) :: label
        integer :: trial, na, nb, i, j, k, n, values
        logical :: any_match

        do trial = 1, 60
            na = mod(trial * 37, 90) + 1
            nb = mod(trial * 53, 70) + 1
            values = 1 + mod(trial * 7, 60)
            allocate(r(3 * (na + nb)))
            call random_number(r)
            ka = int(values * r(:na))
            kb = int(values * r(na+1:na+nb))
            la = int(2 * r(na+nb+1:2*na+nb))
            lb = int(2 * r(2*na+nb+1:2*na+2*nb))
            va = r(2*na+2*nb+1:3*na+2*nb) > 0.1_dp
            vb = r(3*na+2*nb+1:) > 0.1_dp
            deallocate(r)
            a = dataframe_t([column_t(ka, 'k', valid=va), column_t(la, 'l'), column_t([(i, i = 1, na)], 'a')])
            b = dataframe_t([column_t([(i, i = 1, nb)], 'b'), column_t(lb, 'l'), column_t(kb, 'k', valid=vb)])
            do k = 1, size(KINDS)
                allocate(want(2, na * nb + na + nb))
                hit = [(.false., j = 1, nb)]
                n = 0
                do i = 1, na
                    any_match = .false.
                    do j = 1, nb
                        if (.not. (va(i) .and. vb(j) .and. ka(i) == kb(j) .and. la(i) == lb(j))) cycle
                        any_match = .true.
                        hit(j) = .true.
                        if (k > 3) cycle
                        n = n + 1
                        want(:, n) = [i, j]
                    end do
                    if (any_match .and. KINDS(k) /= 'semi') cycle
                    if (.not. any_match .and. any(KINDS(k) == ['inner', 'semi '])) cycle
                    n = n + 1
                    want(:, n) = [i, 0]
                end do
                do j = 1, nb
                    if (KINDS(k) /= 'full' .or. hit(j)) cycle
                    n = n + 1
                    want(:, n) = [0, j]
                end do
                out = a%join(b, 'k,l', how=KINDS(k))
                write(label, '(2a,i0)') KINDS(k), ' trial ', trial
                call check(error, out%nrows == n, 'rows, '//label)
                if (out%nrows == n) then
                    call out%get('a', i1, valid1)
                    call check(error, all(i1 == want(1, :n)) .and. all(valid1 .eqv. want(1, :n) > 0), 'left, '//label)
                    if (k <= 3) then
                        call out%get('b', i2, valid2)
                        call check(error, all(i2 == want(2, :n)) .and. all(valid2 .eqv. want(2, :n) > 0), 'right, '//label)
                    end if
                    call out%get('l', i1)
                    call check(error, all([(i1(i) == merge(la(max(want(1, i), 1)), lb(max(want(2, i), 1)), want(1, i) > 0), &
                                            i = 1, n)]), 'key, '//label)
                end if
                deallocate(want)
            end do
        end do
    end subroutine

    subroutine test_threads(error)
        !! The result must be the same with any number of threads
        type(error_type), allocatable, intent(out) :: error
        integer, parameter :: n = 120000, distinct(2) = [500, 90000]
        type(dataframe_t) :: a, b, one(5), many(5)
        integer, allocatable :: id(:), key(:), x(:), y(:)
        character(8), allocatable :: s(:)
        character(40) :: label
        integer :: before, i, k, m, threads

        before = 1
        !$ before = omp_get_max_threads()
        do m = 1, size(distinct)
            id = [(i, i = 1, n)]
            key = [(int(mod(i * 7919_int64, int(distinct(m), int64))), i = 1, n)]
            if (allocated(s)) deallocate(s)
            allocate(s(n))
            do i = 1, n
                write(s(i), '(a,i0)') 'k', key(i)
            end do
            a = dataframe_t([column_t(s, 'key', valid=mod(id, 13) /= 0), column_t(id, 'x')])
            i = distinct(m) / 2
            b = dataframe_t([column_t(s(:i), 'key', valid=mod(id(:i), 11) /= 0), column_t(key(:i), 'y'), column_t(s(:i), 's')])
            do threads = 1, 7, 3
                !$ call omp_set_num_threads(threads)
                do k = 1, size(KINDS)
                    many(k) = a%join(b, 'key', how=KINDS(k))
                end do
                if (threads == 1) one = many
                do k = 1, size(KINDS)
                    write(label, '(2a,i0,a,i0,a)') KINDS(k), ', ', distinct(m), ' values, ', threads, ' threads'
                    call check(error, identical(one(k), many(k)), trim(label))
                end do
            end do
            call many(1)%get('x', x)
            call many(1)%get('y', y)
            call check(error, all(key(x) == y) .and. size(x) > 10000, 'right values')
            call check(error, many(4)%nrows + many(5)%nrows == n .and. many(4)%nrows == many(1)%nrows, 'semi and anti')
        end do
        !$ call omp_set_num_threads(before)
    end subroutine

    subroutine test_hash_table(error)
        !! Integer keys that are too far apart to look up directly
        type(error_type), allocatable, intent(out) :: error
        integer, parameter :: n = 100000, m = 60000
        integer(int64), parameter :: GAP = 1000003_int64 * 65536
        type(dataframe_t) :: a, b, out, one
        integer(int64), allocatable :: ka(:), kb(:), x(:), y(:)
        integer :: before, copies, i, threads

        before = 1
        !$ before = omp_get_max_threads()
        ka = [(mod(i * 7919_int64, 2 * int(m, int64)) * GAP - 5 * GAP, i = 1, n)]
        do copies = 1, 2
            kb = [((i - 1) / copies * GAP - 5 * GAP, i = 1, m)]
            if (copies == 1) kb(1) = -huge(kb)          ! The range is too large to calculate
            a = dataframe_t([column_t(ka, 'k'), column_t([(i, i = 1, n)], 'x')])
            b = dataframe_t([column_t(kb, 'k', valid=[(mod(i, 9) /= 0, i = 1, m)]), column_t([(i, i = 1, m)], 'y')])
            do threads = 1, 7, 3
                !$ call omp_set_num_threads(threads)
                out = a%join(b, 'k')
                if (threads == 1) one = out
                call check(error, identical(one, out), 'threads')
            end do
            call out%get('x', x)
            call out%get('y', y)
            call check(error, all(ka(x) == kb(y)), 'right values')
            call check(error, all(x(2:) > x(:size(x)-1) .or. (x(2:) == x(:size(x)-1) .and. y(2:) > y(:size(x)-1))), 'order')
            ! ka goes through each of its values at most once, as n < 2m
            call check(error, size(x) == expected(), 'rows')
        end do
        !$ call omp_set_num_threads(before)

      contains

        integer function expected()
            logical, save :: seen(0:2*m)        ! Too large for the stack with some compilers
            integer :: i
            seen = .false.
            do i = 1, n
                seen(ka(i) / GAP + 5) = .true.
            end do
            expected = 0
            do i = 1, m
                if (mod(i, 9) == 0 .or. kb(i) == -huge(kb)) cycle
                if (seen(kb(i) / GAP + 5)) expected = expected + 1
            end do
        end function

    end subroutine

    subroutine test_scan(error)
        !! The same as with dataframes, whatever the batches
        type(error_type), allocatable, intent(out) :: error
        type(dataframe_t) :: df, sites, want
        type(lazyframe_t) :: scan, step
        character(:), allocatable :: text
        character(40) :: line
        integer(int64) :: old_batch
        integer :: i, k

        old_batch = batch_size
        batch_size = 500
        text = 'id,site,flow,area'//LF
        do i = 1, 2000
            write(line, '(i0,a,i0,a,i0,a)') i, ',s', mod(i * 7, 30), ',', mod(i, 17), ',1'
            if (mod(i, 50) == 0) write(line, '(i0,a,i0,a)') i, ',,', i, ',1'
            text = text//trim(line)//LF
        end do
        call write_csv(text)
        sites = from_csv_text('site,area,flow'//LF//'s1,10,a'//LF//'s2,20,b'//LF//'s3,,c'//LF//'s2,30,d'//LF//'s99,5,e'//LF)
        df = read_csv(CSV_FILE)
        scan = scan_csv(CSV_FILE)
        do k = 1, size(KINDS)
            if (KINDS(k) == 'full') cycle
            step = scan%join(sites, 'site', how=KINDS(k))
            call check(error, identical(step%collect(), df%join(sites, 'site', how=KINDS(k))), KINDS(k))
        end do
        ! Only the columns that are needed are read, but the names mustn't change
        step = scan%join(sites, ['site'], suffix='_site')
        step = step%select('id,flow_site')
        want = df%join(sites, 'site', suffix='_site')
        want = want%select('id,flow_site')
        call check(error, identical(step%collect(), want), 'select')
        step = scan%join(sites, 'site', how='left')
        step = step%group_by('flow_right', [sum(col('id')), mean(col('area_right')), row_count()])
        want = df%join(sites, 'site', how='left')
        want = want%group_by('flow_right', [sum(col('id')), mean(col('area_right')), row_count()])
        call check(error, identical(step%collect(), want), 'group')
        ! After the group
        step = scan%group_by('site', [sum(col('flow')) .as. 'total'])
        step = step%join(sites, 'site', how='full')
        want = df%group_by('site', [sum(col('flow')) .as. 'total'])
        want = want%join(sites, 'site', how='full')
        call check(error, identical(step%collect(), want), 'full join of groups')
        step = scan%join(sites, 'site', how='semi')
        call step%write_csv('grizzly_test2.csv')
        call check(error, identical(read_csv('grizzly_test2.csv'), df%join(sites, 'site', how='semi')), 'write')
        open(newunit=i, file='grizzly_test2.csv')
        close(i, status='delete')
        batch_size = old_batch
        call delete_csv()

      contains

        function from_csv_text(text) result(out)
            !! As from_csv, but without using the same file
            character(*), intent(in) :: text
            type(dataframe_t) :: out
            integer :: unit
            open(newunit=unit, file='grizzly_test2.csv', access='stream', form='unformatted', status='replace')
            write(unit) text
            close(unit)
            out = read_csv('grizzly_test2.csv')
        end function

    end subroutine

    subroutine test_scan_errors(error)
        !! Mistakes are found without needing to read the whole file
        type(error_type), allocatable, intent(out) :: error
        type(dataframe_t) :: sites, out
        type(lazyframe_t) :: scan, step
        character(200) :: msg
        integer :: stat

        sites = dataframe_t([column_t([1, 2], 'site'), column_t(['a', 'b'], 'name')])
        call write_csv('site,empty,name'//LF//'1,,x'//LF//'2,,y'//LF)
        scan = scan_csv(CSV_FILE)
        step = scan%join(sites, 'site', how='full')
        out = step%collect(stat, msg)
        call check(error, stat /= 0 .and. index(msg, 'full join after group_by') > 0, 'full')
        step = scan%join(sites, 'name2')
        out = step%collect(stat, msg)
        call check(error, stat /= 0 .and. msg == 'no column called "name2"', 'not in the file')
        step = scan%join(sites, 'empty')
        out = step%collect(stat, msg)
        call check(error, stat /= 0 .and. msg == 'the other dataframe has no column called "empty"', 'not in the dataframe')
        step = scan%join(sites, 'site', how='cross')
        out = step%collect(stat, msg)
        call check(error, stat /= 0 .and. index(msg, 'how must be') > 0, 'how')
        sites = dataframe_t([column_t(['1', '2'], 'site'), column_t([1, 2], 'empty')])
        step = scan%join(sites, 'site')
        out = step%collect(stat, msg)
        call check(error, stat /= 0 .and. msg == 'column "site" is int64 in one dataframe and string in another', 'types')
        ! With no values in the whole file, it's a string unless given a type
        step = scan%join(sites, 'empty', how='anti')
        out = step%collect(stat, msg)
        call check(error, stat /= 0 .and. index(msg, 'column "empty" is string') > 0, 'a key with no values')
        scan = scan_csv(CSV_FILE, integer_columns=['empty'])
        step = scan%join(sites, 'empty', how='anti')
        out = step%collect(stat, msg)
        call check(error, stat == 0 .and. out%nrows == 2, 'a key with no values, but a type')
        call delete_csv()
    end subroutine

end module

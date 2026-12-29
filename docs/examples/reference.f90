program reference
    !! The short examples in the reference pages, checked by running them
    use, intrinsic :: iso_fortran_env, only: dp => real64
    use grizzly
    implicit none
    type(dataframe_t), target :: df
    type(dataframe_t) :: out
    integer :: stat
    character(200) :: errmsg

    call construct()
    df = read_csv('rivers.csv')
    call filter()
    call select_columns()
    call in_place()
    call dates()
    call change_columns()
    call nulls()
    call join_rows()
    call join()
    call head_tail()
    call sort()
    call group_by()
    call aggregate()
    call get()
    call view()
    call calculate()
    call errors()
    call expressions()
    call csv()
    call write_csv()
    call scan_steps()
    call scan_write()
    call scan_types()
    call scan_select()
    call scan_head()

  contains

    subroutine construct()
        ! construct
        type(column_t) :: columns(2)

        columns(1) = column_t([1, 2, 3], 'id')
        columns(2) = column_t([0.5_dp, 0.0_dp, 2.5_dp], 'flow', &
                              valid=[.true., .false., .true.])
        df = dataframe_t(columns)
        ! end construct
        if (any(df%shape /= [3, 2]) .or. df%columns(2)%null_count /= 1) error stop 'construct'
    end subroutine

    subroutine filter()
        logical :: mask(6)
        mask = [.true., .false., .true., .false., .false., .false.]
        ! filter
        out = df%filter(col('flow') > 3.0_dp .and. .not. col('clean'))
        out = df%filter(is_null(col('flow')))
        out = df%filter(mask)       ! A logical array with one element per row
        out = df%filter(col('clean'), columns='river,flow')
        ! end filter
        if (out%nrows /= 3 .or. out%ncols /= 2) error stop 'filter'
    end subroutine

    subroutine calculate()
        ! with_columns
        out = df%with_columns([col('flow') * 1000 .as. 'litres', &
                               is_null(col('flow')) .as. 'missing'])
        ! end with_columns
        if (out%ncols /= 6) error stop 'with_columns'
        call eval()
        call add_arrays()
    end subroutine

    subroutine add_arrays()
        ! with_arrays
        type(column_t) :: new(1)

        new(1) = column_t([10, 20, 30, 40, 50, 60], 'depth')
        out = df%with_columns(new)
        ! end with_arrays
        if (out%ncols /= 5) error stop 'with_arrays'
    end subroutine

    subroutine eval()
        ! eval
        type(column_t) :: litres
        real(dp), allocatable :: x(:)

        litres = df%eval(col('flow') * 1000 .as. 'litres')
        call litres%get(x)
        ! end eval
        if (abs(x(1) - 2500) > 0 .or. litres%name /= 'litres') error stop 'eval'
    end subroutine

    subroutine select_columns()
        ! select
        out = df%select('river,flow')
        out = df%select(['river', 'flow '])
        ! end select
        if (out%ncols /= 2) error stop 'select'
    end subroutine

    subroutine in_place()
        type(dataframe_t) :: df
        df = read_csv('rivers.csv')
        ! in_place
        call df%add_columns([col('flow') * 1000 .as. 'litres'])
        call df%rename_columns('flow', 'discharge')
        call df%drop_columns('clean')
        ! end in_place
        if (df%column_index('litres') /= 4 .or. df%column_index('discharge') == 0) error stop 'in_place'
    end subroutine

    subroutine dates()
        type(dataframe_t) :: levels
        type(datetime_t) :: start
        integer :: hour
        type(datetime_t), allocatable :: times(:)
        type(duration_t), allocatable :: gaps(:)
        type(expr_t) :: gap
        type(column_t) :: new(1)
        character(:), allocatable :: text(:)

        levels = read_csv('levels.csv')
        ! date_filter
        out = levels%filter(col('date') >= '2024-02-01')
        out = levels%filter(col('time') > '2024-01-31 09:00')

        start = datetime_t(2024, 1, 31, 9, 15)
        out = levels%filter(col('time') >= start)
        ! end date_filter
        if (out%nrows /= 3) error stop 'date_filter'
        ! date_group
        out = levels%with_columns([year_of(col('time')) .as. 'year', month_of(col('time')) .as. 'month'])
        out = out%group_by('year,month', [mean(col('level'))])
        ! end date_group
        if (any(out%shape /= [2, 3])) error stop 'date_group'
        ! date_values
        call levels%get('time', times)
        hour = times(1)%hour

        call levels%get('time', text)           ! Or as text

        new(1) = column_t(times, 'copy')
        levels = levels%with_columns(new)
        ! end date_values
        if (hour /= 9 .or. text(1) /= '2024-01-31 09:00:00' .or. levels%ncols /= 4) error stop 'date_values'
        ! duration_add
        out = levels%with_columns([ &
            col('time') + duration_t(minutes=30) .as. 'later', &
            col('date') - duration_t(days=1) .as. 'day_before'])
        ! end duration_add
        if (out%columns(6)%format_value(1) /= '2024-01-30') error stop 'duration_add'
        ! duration_subtract
        gap = col('time') - '2024-01-31 09:00'
        out = levels%with_columns([gap .as. 'gap', total_hours(gap) .as. 'hours'])
        out = out%filter(col('gap') >= duration_t(days=1))
        ! end duration_subtract
        if (out%nrows /= 2) error stop 'duration_subtract'
        ! duration_values
        call out%get('gap', gaps)
        hour = 24 * gaps(1)%days + gaps(1)%hours

        start = start + duration_t(hours=6)
        gaps = times - times(1)
        ! end duration_values
        if (hour /= 24 .or. start%hour /= 15 .or. gaps(2)%minutes /= 15) error stop 'duration_values'
    end subroutine

    subroutine change_columns()
        character(:), allocatable :: names(:)
        ! drop
        out = df%drop('clean')
        ! end drop
        if (out%ncols /= 3) error stop 'drop'
        ! rename
        out = df%rename('flow', 'discharge')
        out = df%rename(['flow ', 'river'], ['discharge', 'name     '])
        ! end rename
        if (out%column_index('name') /= 1) error stop 'rename'
        ! names
        names = df%names()
        ! end names
        if (size(names) /= 4) error stop 'names'
    end subroutine

    subroutine nulls()
        ! drop_nulls
        out = df%drop_nulls()           ! Drop rows with a null in any column
        out = df%drop_nulls('flow')     ! Only look at flow
        ! end drop_nulls
        if (out%nrows /= df%nrows - df%columns(df%column_index('flow'))%null_count) error stop 'drop_nulls'
        ! fill_null
        out = df%with_columns([fill_null(col('flow'), 0) .as. 'flow'])
        ! end fill_null
        if (out%columns(out%column_index('flow'))%null_count /= 0) error stop 'fill_null'
    end subroutine

    subroutine join()
        type(dataframe_t) :: lengths
        ! join
        lengths = dataframe_t([column_t(['Thames', 'Severn', 'Tweed '], 'name'), column_t([346, 354, 156], 'length')])
        lengths = lengths%rename('name', 'river')
        out = df%join(lengths, 'river', how='left')
        ! end join
        if (out%nrows /= df%nrows .or. out%ncols /= df%ncols + 1) error stop 'join'
    end subroutine

    subroutine join_rows()
        ! concat
        type(dataframe_t) :: parts(2)

        parts(1) = read_csv('rivers.csv')
        parts(2) = read_csv('rivers.csv')
        out = concat(parts)
        ! end concat
        if (out%nrows /= 2 * df%nrows) error stop 'concat'
    end subroutine

    subroutine head_tail()
        ! head_tail
        out = df%head()         ! The first 5 rows
        out = df%tail(2)        ! The last 2
        out = df%head(-2)       ! All but the last 2
        out = df%tail(-4)       ! All but the first 4
        ! end head_tail
        if (out%nrows /= 2) error stop 'head_tail'
    end subroutine

    subroutine sort()
        ! sort
        out = df%sort('flow')
        out = df%sort('river,site')
        out = df%sort(['river', 'flow '], descending=[.false., .true.])
        ! end sort
        if (out%nrows /= 6) error stop 'sort'
    end subroutine

    subroutine group_by()
        ! group_by
        out = df%group_by('river', [mean(col('flow')), row_count()])
        out = df%group_by('river,clean', [max(col('flow')) .as. 'highest'])
        ! end group_by
        if (out%ncols /= 3) error stop 'group_by'
    end subroutine

    subroutine aggregate()
        real(dp) :: average
        integer :: n
        ! aggregate
        out = df%aggregate([mean(col('flow')), max(col('flow')) .as. 'highest', row_count()])
        ! end aggregate
        if (out%nrows /= 1 .or. out%ncols /= 3) error stop 'aggregate'
        ! single
        average = df%mean('flow')
        n = df%count('flow')
        ! end single
        if (.not. average > 0 .or. n /= 5) error stop 'single'
    end subroutine

    subroutine get()
        ! get
        real(dp), allocatable :: flow(:)
        integer, allocatable :: site(:)
        character(:), allocatable :: river(:)
        logical, allocatable :: valid(:)

        call df%get('flow', flow)                   ! Nulls are NaN
        call df%get('flow', flow, valid=valid)      ! valid is false for nulls
        call df%get('site', site)
        call df%get('river', river)
        ! end get
        if (len(river) /= 6 .or. count(valid) /= 5 .or. size(site) /= 6) error stop 'get'
    end subroutine

    subroutine view()
        ! view
        ! df is declared as: type(dataframe_t), target :: df
        real(dp), pointer :: flow(:)
        logical, allocatable :: valid(:)

        call df%view('flow', flow, valid=valid)
        flow = flow * 1000      ! Changes df
        ! end view
        if (abs(df%columns(3)%r64(1) - 2500) > 0) error stop 'view'
        flow = flow / 1000
    end subroutine

    subroutine errors()
        ! errors
        out = df%filter(col('depth') > 1, stat=stat, errmsg=errmsg)
        if (stat /= 0) print '(a)', trim(errmsg)
        ! end errors
        if (stat == 0) error stop 'errors'
    end subroutine

    subroutine expressions()
        type(expr_t) :: is_high
        ! reuse
        is_high = col('flow') / col('site') > 2.0_dp
        out = df%filter(is_high .or. col('river') == 'Thames')
        ! end reuse
        if (out%nrows /= 4) error stop 'reuse'
        ! count_where
        out = df%group_by('river', [sum(col('flow') * 0.5_dp) .as. 'half', &
                                    count(col('flow')) .as. 'measured'])
        ! end count_where
        if (out%ncols /= 3) error stop 'count_where'
    end subroutine

    subroutine csv()
        ! csv
        df = read_csv('rivers.csv', null_values=['NA  ', '-999'], &
                      string_columns=['site'], real_columns=['flow'])
        ! end csv
        if (dtype_name(df%columns(2)%dtype) /= 'string') error stop 'csv'
        ! csv_columns
        df = read_csv('rivers.csv', columns=['flow ', 'river'])
        ! end csv_columns
        if (df%ncols /= 2) error stop 'csv_columns'
    end subroutine

    subroutine write_csv()
        ! write_csv
        call df%write_csv('results.csv')
        call df%write_csv('results.txt', delimiter=achar(9), null_value='NA')   ! Tabs
        ! end write_csv
        out = read_csv('results.txt', delimiter=achar(9))
        if (out%nrows /= 6) error stop 'write_csv'
        call remove('results.csv')
        call remove('results.txt')
    end subroutine

    subroutine scan_steps()
        ! scan
        type(lazyframe_t) :: scan

        scan = scan_csv('rivers.csv')
        scan = scan%filter(col('clean'))
        scan = scan%with_columns([col('flow') * 1000 .as. 'litres'])
        scan = scan%group_by('river', [mean(col('litres')), row_count()])
        df = scan%collect()         ! Nothing is read until this line
        ! end scan
        if (df%nrows /= 2) error stop 'scan'
    end subroutine

    subroutine scan_write()
        ! scan_write
        type(lazyframe_t) :: scan

        scan = scan_csv('rivers.csv')
        scan = scan%filter(col('flow') > 3.0_dp)
        call scan%write_csv('high_flows.csv')
        ! end scan_write
        out = read_csv('high_flows.csv')
        if (out%nrows /= 4) error stop 'scan_write'
        call remove('high_flows.csv')
    end subroutine

    subroutine scan_select()
        type(lazyframe_t) :: scan
        scan = scan_csv('rivers.csv')
        ! scan_select
        scan = scan%filter(col('clean'))
        scan = scan%select('river,flow')
        ! end scan_select
        out = scan%collect()
        if (out%ncols /= 2) error stop 'scan_select'
    end subroutine

    subroutine scan_head()
        type(lazyframe_t) :: scan
        ! scan_head
        scan = scan_csv('rivers.csv')
        scan = scan%filter(col('clean'))
        scan = scan%head(2)
        df = scan%collect()         ! Stops reading at the second clean row
        ! end scan_head
        if (df%nrows /= 2) error stop 'scan_head'
        df = read_csv('rivers.csv')
    end subroutine

    subroutine scan_types()
        type(lazyframe_t) :: scan
        ! scan_types
        scan = scan_csv('rivers.csv', columns=['river', 'flow '], &
                        string_columns=['river'], real_columns=['flow'])
        ! end scan_types
        out = scan%collect()
        if (out%ncols /= 2) error stop 'scan_types'
        ! reread
        scan = scan_csv('rivers.csv', reread=.false.)
        ! end reread
        out = scan%collect()
        if (out%ncols /= 4) error stop 'reread'
    end subroutine

    subroutine remove(path)
        character(*), intent(in) :: path
        integer :: unit
        open(newunit=unit, file=path)
        close(unit, status='delete')
    end subroutine

end program

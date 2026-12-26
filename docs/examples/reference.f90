program reference
    !! The short examples in the reference pages, checked by running them
    use, intrinsic :: iso_fortran_env, only: dp => real64
    use grizzly
    implicit none
    type(DataFrame), target :: df
    type(DataFrame) :: out
    integer :: stat
    character(200) :: errmsg

    call construct()
    df = read_csv('rivers.csv')
    call filter()
    call sort()
    call group_by()
    call get()
    call view()
    call calculate()
    call errors()
    call expressions()
    call csv()

  contains

    subroutine construct()
        ! construct
        type(column_t) :: columns(2)

        columns(1) = column_t([1, 2, 3], 'id')
        columns(2) = column_t([0.5_dp, 0.0_dp, 2.5_dp], 'flow', &
                              valid=[.true., .false., .true.])
        df = DataFrame(columns)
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
        ! end filter
        if (out%nrows /= 2) error stop 'filter'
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
        ! df is declared as: type(DataFrame), target :: df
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
    end subroutine

end program

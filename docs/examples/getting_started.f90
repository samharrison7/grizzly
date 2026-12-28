program getting_started
    use, intrinsic :: iso_fortran_env, only: dp => real64
    use grizzly
    implicit none
    type(dataframe_t) :: df, high, summary
    real(dp), allocatable :: flow(:)

    ! Read
    df = read_csv('rivers.csv')
    print *, df

    ! Filter
    high = df%filter(col('flow') > 3.0_dp .and. col('river') /= 'Thames')
    print *, high

    ! Get
    call high%get('flow', flow)
    print '(a, f5.2)', 'Mean of the high flows: ', sum(flow) / size(flow)

    ! Group
    summary = df%group_by('river', [mean(col('flow')), &
                                    max(col('flow') * 2) .as. 'double', &
                                    row_count()])
    summary = summary%sort('flow_mean', descending=.true.)
    print *, summary
    ! End
end program

program describe
    use grizzly
    implicit none
    type(dataframe_t) :: df, stats

    df = read_csv('rivers.csv')
    ! describe
    stats = df%describe()
    call stats%print(width=120)
    ! end describe
end program

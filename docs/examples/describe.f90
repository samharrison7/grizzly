program describe
    use grizzly
    implicit none
    type(dataframe_t) :: df

    df = read_csv('rivers.csv')
    ! describe
    print *, df%describe()
    ! end describe
end program

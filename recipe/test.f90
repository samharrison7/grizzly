! Checks that a program can use the grizzly-fortran package
program test
    use grizzly
    implicit none
    type(dataframe_t) :: df

    df = dataframe_t([column_t([3, 1, 2], 'id')])
    print *, df%sort('id')
end program

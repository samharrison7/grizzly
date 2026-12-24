module grizzly
    !! Grizzly - dataframes for Fortran
    !! 🐻 Because grizzly bears are faster than pandas 🐼
    !!
    !! The public API: `use grizzly` is all that's needed
    use column_mod, only: column_t, dtype_name, DT_INT32, DT_INT64, DT_REAL32, DT_REAL64, &
        DT_LOGICAL, DT_STRING
    use dataframe_mod, only: DataFrame
    use expr_mod, only: expr_t, col, lit, is_null, is_not_null, operator(.as.), &
        sum, mean, min, max, count, std, var, median, first_value, last_value, row_count
    use expr_ops_mod
    use csv_mod, only: read_csv
    implicit none
    public
end module

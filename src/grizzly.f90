module grizzly
    !! Grizzly - dataframes for Fortran
    !! 🐻 Because grizzly bears are faster than pandas 🐼
    !!
    !! The public API: `use grizzly` is all that's needed
    use column_mod, only: column_t, dtype_name, DT_INT32, DT_INT64, DT_REAL32, DT_REAL64, &
        DT_LOGICAL, DT_STRING, DT_DATE, DT_DATETIME, DT_DURATION
    use datetime_mod, only: datetime_t, duration_t, operator(+), operator(-)
    use dataframe_mod, only: dataframe_t, concat
    use expr_mod, only: expr_t, col, lit, is_null, is_not_null, operator(.as.), &
        sqrt, exp, log, log10, abs, sum, mean, min, max, count, std, var, median, quantile, quartile, first_value, &
        last_value, row_count, year_of, month_of, day_of, hour_of, minute_of, second_of, weekday_of, day_of_year, date_of, &
        total_days, total_hours, total_minutes, total_seconds
    use expr_ops_mod
    use csv_mod, only: read_csv
    use lazy_mod, only: scan_csv, lazyframe_t
    implicit none
    public
end module

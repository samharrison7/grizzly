module csv_mod
    !! Read CSV files into dataframes. The work is done by csv_reader_mod.
    use column_mod, only: column_t
    use csv_reader_mod, only: csv_source_t, open_source, read_columns
    use dataframe_mod, only: dataframe_t, move_columns
    use errors_mod, only: raise, clear_error
    implicit none
    private

    public :: read_csv

  contains

    function read_csv(path, delimiter, has_header, null_values, columns, string_columns, &
                      real_columns, integer_columns, logical_columns, date_columns, datetime_columns, &
                      stat, errmsg) result(df)
        !! Read a CSV file. Each column gets the first of these types that fits all of its
        !! values: int64, real64, logical (true/false), date (2024-01-31), datetime
        !! (2024-01-31 09:30), string. Every value is checked, not
        !! just the first few rows. Quoted fields can contain delimiters, newlines and
        !! doubled quotes, but quoting doesn't affect the type.
        character(*), intent(in) :: path
        character, intent(in), optional :: delimiter
            !! Default is a comma
        logical, intent(in), optional :: has_header
            !! Default is true. If false, columns are called column_1, column_2...
        character(*), intent(in), optional :: null_values(:)
            !! Values to read as null, as well as empty fields. Default is ["NA"]
        character(*), intent(in), optional :: columns(:)
            !! Names of the columns to read, in the order you want them. Default is all of
            !! them. Leaving some out saves time and memory
        character(*), intent(in), optional :: string_columns(:)
            !! Names of columns to keep as strings, e.g. for IDs with leading zeros
        character(*), intent(in), optional :: real_columns(:)
            !! Names of columns to read as real64, even if they only contain integers or
            !! nulls. It is an error if they contain anything that isn't a number
        character(*), intent(in), optional :: integer_columns(:)
            !! Names of columns to read as int64. It is an error if they contain anything else
        character(*), intent(in), optional :: logical_columns(:)
            !! Names of columns to read as logical. It is an error if they contain anything else
        character(*), intent(in), optional :: date_columns(:)
            !! Names of columns to read as dates. It is an error if they contain anything else
        character(*), intent(in), optional :: datetime_columns(:)
            !! Names of columns to read as datetimes, even if some or all of them are only
            !! dates. It is an error if they contain anything else
        integer, intent(out), optional :: stat
        character(*), intent(inout), optional :: errmsg
        type(dataframe_t) :: df
        type(csv_source_t) :: source
        type(column_t), allocatable :: read(:)
        character(:), allocatable :: err

        call clear_error(stat)
        err = ''
        call open_source(path, source, err, delimiter, has_header, null_values, columns, &
                         string_columns, real_columns, integer_columns, logical_columns, &
                         date_columns, datetime_columns)
        if (len(err) == 0) call read_columns(source, read, err)
        if (len(err) > 0) then
            call raise('reading "'//trim(path)//'": '//err, stat, errmsg)
            return
        end if
        call move_columns(read, df, stat, errmsg)
    end function

end module

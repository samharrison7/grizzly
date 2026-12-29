<picture>
  <source media="(prefers-color-scheme: dark)" srcset="docs/_static/grizzly-logo-dark.svg">
  <img alt="Grizzly" src="docs/_static/grizzly-logo.svg" height="120">
</picture>

# Grizzly - dataframes for Fortran

🐻 Because grizzly bears are faster than pandas and polar bears 🐼🐻‍❄️

Grizzly is a native Fortran library for analysing and manipulating tabular data, using dataframes like those in Pandas and Polars. It is:

- **Fast**: often faster than Polars, and usually much faster than Pandas. See [our benchmarks](https://github.com/samharrison7/grizzly-benchmark)
- **Efficient**: files that are larger than memory can be processed in batches, with lazy loading
- **Expressive**: filters and calculations are written as expressions, such as `df%filter(col('flow') > 2)`, as concisely as Fortran allows
- **Self-contained**: it doesn't need any other libraries, except (optionally) OpenMP for threading
- **At an early stage**: it only reads and writes CSV files so far. It can filter, sort, group and join, and has integer, real, logical, string, date, datetime and duration columns

## Installation

Grizzly can be built using the Fortran Package Manager (fpm). To use Grizzly in your project, simply add the dependency to your fpm.toml file:

```toml
[dependencies]
grizzly = { git = "https://github.com/samharrison7/grizzly" }
```

If you don't have a compiler or fpm, [Pixi](https://pixi.sh) can install them for you. See [Installation](docs/installation.md#without-a-compiler).

## Usage

```fortran
program example
    use, intrinsic :: iso_fortran_env, only: dp => real64
    use grizzly
    implicit none
    type(dataframe_t) :: df, high
    real(dp), allocatable :: flow(:)

    df = read_csv('rivers.csv')
    high = df%filter(col('flow') > 2.0_dp .and. col('river') == 'Wye')
    call high%get('flow', flow)
    print *, high
end program
```

Dataframes print as tables:

```
┌────────┬───────┬────────┬─────────┐
│ river  │  site │   flow │ clean   │
│ string │ int64 │ real64 │ logical │
├────────┼───────┼────────┼─────────┤
│ Wye    │     1 │   2.50 │ true    │
│ Wye    │     3 │   3.50 │ false   │
└────────┴───────┴────────┴─────────┘
[2 rows x 4 columns]
```

Dataframes can also be made from arrays. `valid` is optional, and marks nulls where it is false:

```fortran
type(column_t) :: columns(2)
columns(1) = column_t([1, 2, 3], 'id')
columns(2) = column_t([0.5_dp, 0.0_dp, 2.5_dp], 'flow', valid=[.true., .false., .true.])
df = dataframe_t(columns)
```

`dataframe_t([column_t(...), column_t(...)])` works too, but before version 15 gfortran leaks the memory of the temporary columns, so avoid it for large data.

### Calculating new columns

```fortran
df = df%with_columns([col('flow') * 1000 .as. 'litres'])
```

A new column with the same name as an existing one replaces it. All of the expressions use the original columns. `with_columns` also takes an array of `column_t`, for adding your own data. To get a single column without adding it to a dataframe, use `new_column = df%eval(col('flow') * 1000)`, where `new_column` is a `type(column_t)`.

Expressions can use `+ - * / **`, comparisons, `.and.`, `.or.`, `.not.`, `sqrt`, `exp`, `log`, `log10`, `abs`, `is_null`, `is_not_null` and `fill_null`.

### Changing columns and rows

```fortran
df = df%select('river,flow')                                ! Keep only these columns
df = df%drop('clean')                                       ! Remove a column
df = df%rename('flow', 'discharge')
df = df%drop_nulls()                                        ! Or drop_nulls('flow') to only look at flow
df = df%with_columns([fill_null(col('flow'), 0) .as. 'flow'])
df = concat([df_2024, df_2025])                             ! Rows of one after the other
df = df%head(10)                                            ! The first 10 rows. tail gives the last ones
```

`df%names()` gives an array of the column names.

### Dates and times

ISO dates and times in CSV files, such as `2024-01-31` and `2024-01-31 09:30`, become `date` and `datetime` columns. Compare them with text or a `datetime_t`, and use `year_of`, `month_of`, `day_of`, `hour_of`, `minute_of`, `second_of`, `weekday_of`, `day_of_year` and `date_of` to get parts of them:

```fortran
df = df%filter(col('time') >= '2024-01-01')
df = df%with_columns([month_of(col('time')) .as. 'month'])
summary = df%group_by('month', [mean(col('flow'))])
```

`type(datetime_t), allocatable :: times(:)` works with `call df%get('time', times)`, and `column_t(times, 'time')` makes a column. There are no time zones or other formats yet: values with a time zone are left as strings.

Subtracting two times gives a `duration`, and adding a `duration_t` moves a time:

```fortran
df = df%with_columns([col('end') - col('start') .as. 'length'])
df = df%with_columns([total_hours(col('length')) .as. 'hours', col('end') + duration_t(days=1) .as. 'next'])
```

### Sorting and grouping

```fortran
df = df%sort('river')
df = df%sort(['river', 'flow '], descending=[.false., .true.])

summary = df%group_by('river', [mean(col('flow')), &
                                max(col('flow') * 2) .as. 'double', &
                                row_count()])
```

The columns of `summary` are `river`, `flow_mean`, `double` and `row_count`. Keys can be an array of names or a comma-separated list, such as `'river,site'`. The aggregates are `sum`, `mean`, `median`, `quantile`, `quartile`, `min`, `max`, `std`, `var`, `count`, `first_value`, `last_value` and `row_count`.

For totals of the whole dataframe, use `aggregate`, or get a single number from a column:

```fortran
totals = df%aggregate([sum(col('flow')), max(col('flow')) .as. 'highest'])      ! One row
average = df%mean('flow')                                                       ! A real64
high = df%quantile('flow', 0.9_dp)                                              ! 90th percentile
```

`print *, df%describe()` shows the count, mean, standard deviation, quartiles and range of every column.

### Joining

```fortran
df = df%join(sites, 'site')                         ! Only rows with a match
df = df%join(sites, 'site,date', how='left')        ! All rows of df
```

`how` can be `inner`, `left`, `full`, `semi` or `anti`. The last two filter `df` by whether there's a match, without adding columns. Null keys never match.

### Files that are too large for memory

`scan_csv` reads a file in batches, and only keeps what's needed for the result:

```fortran
type(lazyframe_t) :: scan

scan = scan_csv('big.csv')
scan = scan%filter(col('flow') > 2.0_dp)
scan = scan%group_by('river', [mean(col('flow')), row_count()])
df = scan%collect()                     ! Nothing is read until here
```

The steps are `filter`, `with_columns`, `select`, `group_by`, `aggregate`, `join` (to a dataframe that fits in memory), `head` and `tail`. `head` stops reading once it has enough rows. Finish with `collect` to get a dataframe, or `call scan%write_csv('out.csv')` to write the result straight to a file. Without `group_by`, that can be larger than memory too.

Column types come from a sample spread through the file. **If a value elsewhere doesn't fit, the file is read again with the right types**, so the result is still correct but takes up to about twice as long. To avoid that:

- **Give the types** of the columns you use, with `string_columns`, `real_columns`, `integer_columns`, `logical_columns`, `date_columns` and `datetime_columns`. There's then no need for a sample, and a value that doesn't fit is an error.
- **Or stop with an error** instead of reading again, with `scan_csv('big.csv', reread=.false.)`. The message gives the row, column and value.

### Writing files

```fortran
call df%write_csv('out.csv')
```

Reals have enough digits to be exactly the same when they're read back. See also `delimiter`, `has_header` and `null_value`.

### Avoiding copies

`with_columns`, `select`, `drop` and `rename` give a new dataframe, so they copy the columns that don't change. If you don't need the original, change it in place instead. That's much faster for large dataframes:

```fortran
call df%add_columns([col('flow') * 1000 .as. 'litres'])     ! As with_columns
call df%keep_columns('site,litres')                         ! As select
call df%drop_columns('site')                                ! As drop
call df%rename_columns('litres', 'volume')                  ! As rename
```

To filter on columns that you don't need afterwards, choose the ones to keep: `df%filter(col('flow') > 2, columns='site')`.

### Using columns without copying

`view` points at the data inside a dataframe, so you can pass it straight to other code. Changing the values changes the dataframe:

```fortran
type(dataframe_t), target :: df
real(dp), pointer :: flow(:)
call df%view('flow', flow)
flow = flow * 1000
```

The dataframe must be a `target`, and the pointer is only usable until the dataframe is next assigned to. The type must match the column exactly, and strings can't be viewed.

### Things to know

- **Types:** int32, int64, real32, real64, logical, string, date, datetime and duration.
- **`get`** converts to the type of the array you pass. It is an error if values don't fit, or for real to integer. Nulls become NaN in reals; for other types, ask for them with `call df%get('id', id, valid=valid)`.
- **`filter`** takes an expression or a logical array. Comparisons with null are null, and those rows are dropped. Use `is_null(col('x'))` to find them. Dividing integers gives a real. As usual in Fortran, trailing blanks are ignored when comparing strings.
- **`sort`** keeps equal rows in order. Nulls are always last, and NaN counts as larger than any number.
- **`group_by`** gives groups in the order they first appear. Null is a group of its own. Aggregates ignore nulls, except `first_value`, `last_value` and `row_count`; `min` and `max` also ignore NaN. `std` and `var` divide by n-1.
- **Names:** `use grizzly` brings in some short names: `col`, `lit`, `mean`, `std`, `var`, `median`, `quantile`, `quartile` and `concat`, as well as versions of `sum`, `min`, `max`, `count`, `sqrt`, `exp`, `log`, `log10` and `abs` for columns. Fortran's own versions of those still work as usual. You can't have a variable with one of these names in the same program or procedure as `use grizzly`, but you can rename Grizzly's: `use grizzly, gz_mean => mean`.
- **`read_csv`** makes each column int64, real64, logical, date, datetime or string, whichever fits first. Every value is checked, so a surprise in the last row changes the column's type rather than being an error. Empty fields and `NA` are null. IDs like `007` are read as integers unless you pass `string_columns=['id']`. Use `real_columns=['flow']` for columns that must be real64: they stay real even if they only contain integers or nulls, and anything that isn't a number is an error. `integer_columns`, `logical_columns`, `date_columns` and `datetime_columns` work in the same way. Use `columns=['river', 'flow ']` to only read some of the columns. See also `delimiter`, `has_header` and `null_values`.
- **Threads:** `read_csv`, `scan_csv`, `write_csv`, `filter`, `with_columns`, `select`, `eval`, `sort`, `group_by`, `aggregate` and `join` use OpenMP to share work between threads, for files over about 0.5 MB and dataframes with at least 50,000 rows. More than 16 threads are only used if there are at least 50,000 rows for each, and never to read a CSV file, as they'd spend too long waiting for each other. fpm turns this on for you, but check the note on Flang below; with other build systems, compile with `-fopenmp` (`-qopenmp` for ifx; without it, everything still works on one thread). Set the `OMP_NUM_THREADS` environment variable to choose how many threads to use. Results are exactly the same however many there are. If you have OpenMP threads of your own, don't call Grizzly from them with gfortran 15.2 or older, or 16.1: [a bug in those](https://gcc.gnu.org/bugzilla/show_bug.cgi?id=125059) makes threads share dataframes that should be separate.
- **Errors** stop the program, unless you pass `stat` (and optionally `errmsg`, a fixed-length character variable).
- **Compilers:** gfortran (11 to 16), Intel ifx (2026.0 to 2026.3) and LLVM Flang (20 to 23) are supported, and tested on Linux. With fpm:
  - **ifx** also needs Intel's C compiler, `icx`, to be installed. Add `--flag "-assume minus0"` if you need to keep the sign of minus zero.
  - **Flang** needs `--flag "-O3 -fopenmp"`. `--profile release` doesn't optimise with it, and fpm leaves out OpenMP without saying so if Flang's `omp_lib` module is missing. With `-fopenmp`, that's an error instead. The packages from [apt.llvm.org](https://apt.llvm.org) have the module (install `libomp-<version>-dev` too), but conda-forge's Flang 23 doesn't. [The Pixi environment](docs/developers.md) works around that.
  - **LFortran** is experimental, and only works on one thread. Version 0.71 passes all of the tests with `--flag "--realloc-lhs-arrays --cpp --separate-compilation"`. Add `--fast --no-fast-math` to make it much faster, but not `--fast` on its own, which gets NaN wrong. It can't compile Grizzly with OpenMP, so you need your own copy of Grizzly without the `openmp` line in `fpm.toml`. It can also run Grizzly in [Jupyter notebooks](docs/notebooks/index.md).

## Tests

The tests use [test-drive](https://github.com/fortran-lang/test-drive), which fpm downloads the first time.

```bash
fpm test                    # Everything
fpm test -- csv             # One suite: the test/suite_*.f90 files
fpm test -- csv numbers     # One test
```

Or let [Pixi](https://pixi.sh) install fpm and a compiler for you. gfortran is the default, and `-e` chooses another:

```bash
pixi run test
pixi run -e ifx test
pixi run -e flang test
```

[Developers](docs/developers.md) has more about this, and about working on Grizzly.

## Design

Each column owns its memory as ordinary Fortran allocatable arrays, laid out as [Apache Arrow](https://arrow.apache.org/docs/format/Columnar.html) specifies: a validity bitmap for nulls, and offsets plus one byte buffer for strings. The exception is logicals, which are Fortran `logical` arrays rather than bits. There is no dependency on Arrow.

Dataframes never share columns, unlike in Polars. That would need each column to count how many dataframes use it, through Fortran's `final` procedures and defined assignment. No version of gfortran that we support does those reliably, so it could leak memory or free columns that are still in use. `add_columns`, `keep_columns`, `drop_columns` and `rename_columns` avoid copying instead.

`src/expr_ops_mod.f90` is generated by `tools/generate_expr_ops.py`, and `src/powers_mod.f90` by `tools/generate_powers.py`.

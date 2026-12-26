# Grizzly - dataframes for Fortran

🐻 Because grizzly bears are faster than pandas 🐼

Grizzly is a native Fortran library for tabular data analysis and manipulation using pandas-, Polars- and Arrow-like dataframes.

## Installation

Grizzly can be built using the Fortran Package Manager (fpm). To use Grizzly in your project, simply add the dependency to your fpm.toml file:

```toml
[dependencies]
grizzly = { git = "https://github.com/samharrison7/grizzly" }
```

## Usage

```fortran
program example
    use, intrinsic :: iso_fortran_env, only: dp => real64
    use grizzly
    implicit none
    type(DataFrame) :: df, high
    real(dp), allocatable :: flow(:)

    df = read_csv('rivers.csv')
    high = df%filter(col('flow') > 2.0_dp .and. col('river') == 'Wye')
    call high%get('flow', flow)
    print *, high
end program
```

Dataframes can also be made from arrays. `valid` is optional, and marks nulls where it is false:

```fortran
type(column_t) :: columns(2)
columns(1) = column_t([1, 2, 3], 'id')
columns(2) = column_t([0.5_dp, 0.0_dp, 2.5_dp], 'flow', valid=[.true., .false., .true.])
df = DataFrame(columns)
```

`DataFrame([column_t(...), column_t(...)])` works too, but before version 15 gfortran leaks the memory of the temporary columns, so avoid it for large data.

### Calculating new columns

```fortran
df = df%with_columns([col('flow') * 1000 .as. 'litres'])
```

A new column with the same name as an existing one replaces it. All of the expressions use the original columns. `with_columns` also takes an array of `column_t`, for adding your own data. To get a single column without adding it to a dataframe, use `new_column = df%eval(col('flow') * 1000)`, where `new_column` is a `type(column_t)`.

### Sorting and grouping

```fortran
df = df%sort('river')
df = df%sort(['river', 'flow '], descending=[.false., .true.])

summary = df%group_by('river', [mean(col('flow')), &
                                max(col('flow') * 2) .as. 'double', &
                                row_count()])
```

The columns of `summary` are `river`, `flow_mean`, `double` and `row_count`. Keys can be an array of names or a comma-separated list, such as `'river,site'`. The aggregates are `sum`, `mean`, `median`, `min`, `max`, `std`, `var`, `count`, `first_value`, `last_value` and `row_count`.

### Using columns without copying

`view` points at the data inside a dataframe, so you can pass it straight to other code. Changing the values changes the dataframe:

```fortran
type(DataFrame), target :: df
real(dp), pointer :: flow(:)
call df%view('flow', flow)
flow = flow * 1000
```

The dataframe must be a `target`, and the pointer is only usable until the dataframe is next assigned to. The type must match the column exactly, and strings can't be viewed.

### Things to know

- **Types:** int32, int64, real32, real64, logical and string.
- **`get`** converts to the type of the array you pass. It is an error if values don't fit, or for real to integer. Nulls become NaN in reals; for other types, ask for them with `call df%get('id', id, valid=valid)`.
- **`filter`** takes an expression or a logical array. Comparisons with null are null, and those rows are dropped. Use `is_null(col('x'))` to find them. Dividing integers gives a real. As usual in Fortran, trailing blanks are ignored when comparing strings.
- **`sort`** keeps equal rows in order. Nulls are always last, and NaN counts as larger than any number.
- **`group_by`** gives groups in the order they first appear. Null is a group of its own. Aggregates ignore nulls, except `first_value`, `last_value` and `row_count`; `min` and `max` also ignore NaN. `std` and `var` divide by n-1.
- **Names:** `use grizzly` brings in some short names: `col`, `lit`, `mean`, `std`, `var` and `median`, as well as versions of `sum`, `min`, `max` and `count` for columns. Fortran's own `sum`, `min`, `max` and `count` still work as usual. You can't have a variable with one of these names in the same program or procedure as `use grizzly`, but you can rename Grizzly's: `use grizzly, gz_mean => mean`.
- **`read_csv`** makes each column int64, real64, logical or string, whichever fits first. Every value is checked, so a surprise in the last row changes the column's type rather than being an error. Empty fields and `NA` are null. IDs like `007` are read as integers unless you pass `string_columns=['id']`. Use `real_columns=['flow']` for columns that must be real64: they stay real even if they only contain integers or nulls, and anything that isn't a number is an error. See also `delimiter`, `has_header` and `null_values`.
- **Threads:** `read_csv`, `filter`, `with_columns`, `eval`, `sort` and `group_by` use OpenMP to share work between threads, for files over about 0.5 MB and dataframes with at least 50,000 rows. fpm turns this on for you; with other build systems, compile with `-fopenmp` (`-qopenmp` for ifx; without it, everything still works on one thread). Set the `OMP_NUM_THREADS` environment variable to choose how many threads to use. Results are exactly the same however many there are.
- **Errors** stop the program, unless you pass `stat` (and optionally `errmsg`, a fixed-length character variable).
- **Compilers:** gfortran (11 to 16), Intel ifx (2026.0 to 2026.3) and LLVM Flang (20 to 23) are supported, and tested on Linux. With fpm:
  - **ifx** also needs Intel's C compiler, `icx`, to be installed. Add `--flag "-assume minus0"` if you need to keep the sign of minus zero.
  - **Flang** isn't optimised by `--profile release`, so add `--flag -O3`.
  - **LFortran** isn't supported yet. Version 0.71 works with `--realloc-lhs-arrays`, but only on one thread (without `--openmp`), and `--fast` gives wrong results.

## Tests

The tests use [test-drive](https://github.com/fortran-lang/test-drive), which fpm downloads the first time.

```bash
fpm test                    # Everything
fpm test -- csv             # One suite: the test/suite_*.f90 files
fpm test -- csv numbers     # One test
```

## Design

Each column owns its memory as ordinary Fortran allocatable arrays, laid out as [Apache Arrow](https://arrow.apache.org/docs/format/Columnar.html) specifies: a validity bitmap for nulls, and offsets plus one byte buffer for strings. The exception is logicals, which are Fortran `logical` arrays rather than bits. There is no dependency on Arrow.

`src/expr_ops_mod.f90` is generated by `tools/generate_expr_ops.py`, and `src/powers_mod.f90` by `tools/generate_powers.py`.

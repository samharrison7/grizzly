# Reference

Everything here is available from `use grizzly`.

| Page | Covers |
|---|---|
| [](dataframe.md) | Making, changing, filtering, stacking, sorting and grouping dataframes, calculating columns, and getting values out |
| [](expressions.md) | `col`, operators and aggregates such as `mean` |
| [](dates.md) | Date, datetime and duration columns |
| [](read-csv.md) | Reading CSV files |
| [](scan-csv.md) | Working through files that are too large for memory |

```{toctree}
:hidden:

dataframe
expressions
dates
read-csv
scan-csv
```

## Names

`use grizzly` brings in some short names, such as `col`, `mean` and `var`. You can't have a variable with one of these names in the same program or procedure, but you can rename Grizzly's:

```fortran
use grizzly, gz_mean => mean
```

Fortran's own versions of `sum`, `min`, `max`, `count`, `sqrt`, `exp`, `log`, `log10` and `abs` still work as usual.

## Errors

An error stops the program with a message. To handle it yourself, pass `stat`, which is zero if all went well. You can also pass `errmsg`, a fixed-length character variable, to get the message:

```{literalinclude} ../examples/reference.f90
:start-after: "! errors"
:end-before: "! end errors"
:dedent:
```

```{literalinclude} ../examples/reference.txt
:language: text
```

## Threads

`read_csv`, `scan_csv`, `write_csv`, `filter`, `with_columns`, `eval`, `sort`, `group_by`, `aggregate` and `join` share work between threads, for files over about 0.5 MB and dataframes with at least 50,000 rows. More than 16 threads are only used if there are at least 50,000 rows for each, and never to read a CSV file. Set the `OMP_NUM_THREADS` environment variable to choose how many. The results are exactly the same.

fpm turns threads on for you. With other build systems, compile with `-fopenmp` (`-qopenmp` for ifx).

**Don't call Grizzly from inside your own OpenMP parallel regions if you use gfortran 15.2 or older, or 16.1.** A [bug in those versions](https://gcc.gnu.org/bugzilla/show_bug.cgi?id=125059) makes threads share variables that should be separate, for any type that has its own way of printing, like `dataframe_t`. Results could be wrong, or the program could crash. It's fixed in 15.3 and 16.2. Grizzly works around it for its own threads.

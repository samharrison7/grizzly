# Reference

Everything here is available from `use grizzly`.

| Page | Covers |
|---|---|
| [](dataframe.md) | Making, filtering, sorting and grouping dataframes, calculating columns, and getting values out |
| [](expressions.md) | `col`, operators and aggregates such as `mean` |
| [](read-csv.md) | Reading CSV files |

```{toctree}
:hidden:

dataframe
expressions
read-csv
```

## Names

`use grizzly` brings in some short names, such as `col`, `mean` and `var`. You can't have a variable with one of these names in the same program or procedure, but you can rename Grizzly's:

```fortran
use grizzly, gz_mean => mean
```

Fortran's own `sum`, `min`, `max` and `count` still work as usual.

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

`read_csv`, `filter`, `with_columns`, `eval`, `sort` and `group_by` share work between threads, for files over about 0.5 MB and dataframes with at least 50,000 rows. Set the `OMP_NUM_THREADS` environment variable to choose how many. The results are exactly the same.

fpm turns threads on for you. With other build systems, compile with `-fopenmp` (`-qopenmp` for ifx).

# read_csv

```{literalinclude} ../examples/reference.f90
:start-after: "! csv"
:end-before: "! end csv"
:dedent:
```

Every value is checked before choosing a column's type, so a surprise in the last row changes the type rather than being an error. IDs like `007` are read as integers unless you use `string_columns`.

To save time and memory, only read the columns that you need:

```{literalinclude} ../examples/reference.f90
:start-after: "! csv_columns"
:end-before: "! end csv_columns"
:dedent:
```

Dates such as `2024-01-31`, with or without a time, are recognised too: see [](dates.md).

The file is read in batches, so it's never all in memory at once, but the dataframe is. If that's too large, use [`scan_csv`](scan-csv.md).

The rest of this page is generated from the comments in the source code.

```{f:module} csv_mod
```

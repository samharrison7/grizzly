# read_csv

```{literalinclude} ../examples/reference.f90
:start-after: "! csv"
:end-before: "! end csv"
:dedent:
```

Every value is checked before choosing a column's type, so a surprise in the last row changes the type rather than being an error. IDs like `007` are read as integers unless you use `string_columns`.

The rest of this page is generated from the comments in the source code.

```{f:module} csv_mod
```

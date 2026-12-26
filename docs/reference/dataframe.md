# DataFrame

A dataframe is an ordered set of named columns, all with the same number of rows. It owns its data, so assigning one dataframe to another makes a copy.

`print *, df` shows the first 20 rows. The number of rows and columns are in `df%nrows` and `df%ncols`, and `df%shape` has both.

Everything on this page except `column_t` also takes [`stat` and `errmsg`](index.md#errors).

## Making a dataframe

```fortran
df = DataFrame(columns)
column = column_t(data, name, valid)
```

Make a dataframe from an array of columns, each made from an array of data. To read one from a file, see [](read-csv.md).

| Argument | Type | Meaning |
|---|---|---|
| `columns` | `type(column_t)`, array | Columns, with different names and the same length |
| `data` | array | int32, int64, real32, real64, logical or character values |
| `name` | character, optional | The column's name |
| `valid` | logical array, optional | False for the rows that are null |

```{literalinclude} ../examples/reference.f90
:start-after: "! construct"
:end-before: "! end construct"
:dedent:
```

:::{note}
`DataFrame([column_t(...), column_t(...)])` works too, but before version 15 gfortran leaks the memory of the temporary columns. Avoid it for large data.
:::

## filter

```fortran
out = df%filter(condition)
```

Keep the rows where a condition is true. Rows where it is null are dropped.

| Argument | Type | Meaning |
|---|---|---|
| `condition` | [expression](expressions.md), or logical array | An array needs one element per row |

```{literalinclude} ../examples/reference.f90
:start-after: "! filter"
:end-before: "! end filter"
:dedent:
```

## with_columns

```fortran
out = df%with_columns(expressions)
out = df%with_columns(columns)
```

Add columns, either calculated or made from arrays. A new column with the same name as an existing one replaces it.

| Argument | Type | Meaning |
|---|---|---|
| `expressions` | array of [expressions](expressions.md) | One for each new column, named with [`.as.`](expressions.md#naming-results) |
| `columns` | `type(column_t)`, array | The new columns, which must be as long as the dataframe |

```{literalinclude} ../examples/reference.f90
:start-after: "! with_columns"
:end-before: "! end with_columns"
:dedent:
```

All of the expressions use the original columns, so to build on a new column, call `with_columns` again.

To add your own data, make columns from arrays:

```{literalinclude} ../examples/reference.f90
:start-after: "! with_arrays"
:end-before: "! end with_arrays"
:dedent:
```

## eval

```fortran
column = df%eval(expression)
```

Calculate a single column, as a `type(column_t)`, without adding it to the dataframe. It has no name unless you use [`.as.`](expressions.md#naming-results).

| Argument | Type | Meaning |
|---|---|---|
| `expression` | [expression](expressions.md) | What to calculate |

```{literalinclude} ../examples/reference.f90
:start-after: "! eval"
:end-before: "! end eval"
:dedent:
```

A column's `get` works like the [dataframe's](#get), without the name.

## sort

```fortran
out = df%sort(names, descending)
```

Sort by one or more columns. Equal rows stay in order. Nulls are always last, and NaN counts as larger than any number.

| Argument | Type | Meaning |
|---|---|---|
| `names` | character, or character array | Column names. A single string can be a comma-separated list |
| `descending` | logical, optional | An array if `names` is, with one element per name. Default is false |

```{literalinclude} ../examples/reference.f90
:start-after: "! sort"
:end-before: "! end sort"
:dedent:
```

## group_by

```fortran
out = df%group_by(names, aggregates)
```

Summarise each group of rows that have the same keys. Groups are in the order that they first appear, and null is a key like any other.

| Argument | Type | Meaning |
|---|---|---|
| `names` | character, or character array | Columns to group by. A single string can be a comma-separated list |
| `aggregates` | array of expressions | [Aggregates](expressions.md#aggregates), such as `mean(col('flow'))` |

The result has the key columns, then one for each aggregate. These are named like `flow_mean`, unless you use [`.as.`](expressions.md#naming-results).

```{literalinclude} ../examples/reference.f90
:start-after: "! group_by"
:end-before: "! end group_by"
:dedent:
```

## get

```fortran
call df%get(name, x, valid)
```

Copy a column to an array, converting it to the array's type.

| Argument | Type | Meaning |
|---|---|---|
| `name` | character | The column's name |
| `x` | allocatable array, output | int32, int64, real32, real64, logical or `character(:)` |
| `valid` | allocatable logical array, output, optional | False for the rows that are null |

Integers can be converted to reals, and either can be converted to a different size. It is an error if a value is too big for the new type. Reals can't be converted to integers.

Nulls become NaN in reals. For any other type, it is an error not to pass `valid` if there are nulls.

```{literalinclude} ../examples/reference.f90
:start-after: "! get"
:end-before: "! end get"
:dedent:
```

## view

```fortran
call df%view(name, p, valid)
```

Point at the data in a column, without copying it. Changing the values changes the dataframe.

| Argument | Type | Meaning |
|---|---|---|
| `name` | character | The column's name |
| `p` | pointer to an array, output | Must be exactly the column's type. Strings can't be viewed |
| `valid` | allocatable logical array, output, optional | False for the rows that are null, which are zero or false in `p` |

It is an error not to pass `valid` if there are nulls.

```{literalinclude} ../examples/reference.f90
:start-after: "! view"
:end-before: "! end view"
:dedent:
```

:::{warning}
The dataframe must be a `target`, and the pointer is only usable until the dataframe is next assigned to.
:::

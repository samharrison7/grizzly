# Dataframes

A dataframe is an ordered set of named columns, all with the same number of rows. It owns its data, so assigning one dataframe to another makes a copy.

`print *, df` shows a dataframe as a table, and [`print`](#print) has more options. The number of rows and columns are in `df%nrows` and `df%ncols`, and `df%shape` has both.

Most functions here give a new dataframe and leave the original alone, which means copying the columns that stay the same. [Changing a dataframe in place](#changing-a-dataframe-in-place) avoids that.

Everything on this page except `column_t`, `names`, `head` and `tail` also takes [`stat` and `errmsg`](index.md#errors).

## Making a dataframe

```fortran
df = dataframe_t(columns)
column = column_t(data, name, valid)
```

Make a dataframe from an array of columns, each made from an array of data. To read one from a file, see [](read-csv.md).

| Argument | Type | Meaning |
|---|---|---|
| `columns` | `type(column_t)`, array | Columns, with different names and the same length |
| `data` | array | int32, int64, real32, real64, logical, character, [`datetime_t` or `duration_t`](dates.md) values |
| `name` | character, optional | The column's name |
| `valid` | logical array, optional | False for the rows that are null |

```{literalinclude} ../examples/reference.f90
:start-after: "! construct"
:end-before: "! end construct"
:dedent:
```

:::{note}
`dataframe_t([column_t(...), column_t(...)])` works too, but before version 15 gfortran leaks the memory of the temporary columns. Avoid it for large data.
:::

## filter

```fortran
out = df%filter(condition, columns)
```

Keep the rows where a condition is true. Rows where it is null are dropped.

| Argument | Type | Meaning |
|---|---|---|
| `condition` | [expression](expressions.md), or logical array | An array needs one element per row |
| `columns` | character, or character array, optional | Columns to keep. A single string can be a comma-separated list. Default is all of them |

`columns` can leave out the ones in the condition. It's quicker than using `select` afterwards, as the other columns are never copied.

```{literalinclude} ../examples/reference.f90
:start-after: "! filter"
:end-before: "! end filter"
:dedent:
```

## select

```fortran
out = df%select(names)
```

Keep only some of the columns, in the order given.

| Argument | Type | Meaning |
|---|---|---|
| `names` | character, or character array | Column names. A single string can be a comma-separated list |

```{literalinclude} ../examples/reference.f90
:start-after: "! select"
:end-before: "! end select"
:dedent:
```

## drop

```fortran
out = df%drop(names)
```

Remove columns. This is the opposite of [`select`](#select).

| Argument | Type | Meaning |
|---|---|---|
| `names` | character, or character array | Column names. A single string can be a comma-separated list |

```{literalinclude} ../examples/reference.f90
:start-after: "! drop"
:end-before: "! end drop"
:dedent:
```

## rename

```fortran
out = df%rename(old, new)
```

Change the names of one or more columns.

| Argument | Type | Meaning |
|---|---|---|
| `old` | character, or character array | Names to change. Unlike elsewhere, a single string is always one name |
| `new` | the same as `old` | The new name for each one |

```{literalinclude} ../examples/reference.f90
:start-after: "! rename"
:end-before: "! end rename"
:dedent:
```

## names

```fortran
names = df%names()
```

An array of the column names. It's best to declare it as `character(:), allocatable :: names(:)`. As with any Fortran character array, shorter names are padded with blanks.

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

## Changing a dataframe in place

```fortran
call df%add_columns(new)
call df%keep_columns(names)
call df%drop_columns(names)
call df%rename_columns(old, new)
```

These do the same as [`with_columns`](#with_columns), [`select`](#select), [`drop`](#drop) and [`rename`](#rename), and take the same arguments, but they change the dataframe rather than making a new one. Columns that stay the same aren't copied, so for large dataframes they are much faster and need less memory. Use them unless you still need the original.

```{literalinclude} ../examples/reference.f90
:start-after: "! in_place"
:end-before: "! end in_place"
:dedent:
```

If there's an error, the dataframe doesn't change.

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

## drop_nulls

```fortran
out = df%drop_nulls(names)
```

Remove rows that have nulls. To replace nulls instead, use [`fill_null`](expressions.md#nulls).

| Argument | Type | Meaning |
|---|---|---|
| `names` | character, or character array, optional | Only look for nulls in these columns. A single string can be a comma-separated list. Default is every column |

```{literalinclude} ../examples/reference.f90
:start-after: "! drop_nulls"
:end-before: "! end drop_nulls"
:dedent:
```

## head and tail

```fortran
out = df%head(n)
out = df%tail(n)
```

Get the first or last rows, in the same order. If there are fewer than `n`, you get all of them.

| Argument | Type | Meaning |
|---|---|---|
| `n` | integer, optional | How many rows. Default is 5. If it's negative, `head(-n)` is all but the last `n` rows, and `tail(-n)` is all but the first `n` |

```{literalinclude} ../examples/reference.f90
:start-after: "! head_tail"
:end-before: "! end head_tail"
:dedent:
```

To see the start and end of a dataframe without copying them, use [`print`](#print).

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

## aggregate

```fortran
out = df%aggregate(aggregates)
```

Summarise the whole dataframe. The result has one row, with a column for each [aggregate](expressions.md#aggregates). They're named in the same way as for `group_by`.

```{literalinclude} ../examples/reference.f90
:start-after: "! aggregate"
:end-before: "! end aggregate"
:dedent:
```

## describe

```fortran
out = df%describe()
```

Summarise every column. The result is a dataframe with a row for each one, so you can print it, filter it or write it to a file. If it has long names or large numbers, `std` is the first to be left out: use [`print`](#print) with a larger `width` to see it.

```{literalinclude} ../examples/describe.f90
:start-after: "! describe"
:end-before: "! end describe"
:dedent:
```

```{literalinclude} ../examples/describe.txt
:language: text
```

`q25` and `q75` are the first and third [quartiles](expressions.md#aggregates). Columns that aren't numbers only have a `count` and `nulls`, and the rest is null. `count` doesn't include nulls.

## sum, mean, min, max, std, var, median, quantile, quartile and count

```fortran
x = df%mean(name)
```

Get a single number from a column. Nulls are ignored.

| Function | Result |
|---|---|
| `sum`, `mean`, `min`, `max`, `std`, `var`, `median`, `quantile`, `quartile` | real64. NaN if there's no answer, such as the mean of a column that only has nulls |
| `count` | integer: how many values aren't null |

```{literalinclude} ../examples/reference.f90
:start-after: "! single"
:end-before: "! end single"
:dedent:
```

`quantile` and `quartile` need to know which one: `df%quantile('flow', 0.9_dp)` or `df%quartile('flow', 1)`. See [](expressions.md#aggregates) for how they're worked out.

Apart from `count`, these only work on numbers and logicals. For strings, dates and durations, and for an exact `sum` of integers above 2<sup>53</sup>, use `aggregate`. To get several values, one `aggregate` is quicker than calling these one at a time.

## join

```fortran
out = df%join(other, on, how, suffix)
```

Add the columns of another dataframe, matching rows that have the same keys.

| Argument | Type | Meaning |
|---|---|---|
| `other` | `type(dataframe_t)` | The dataframe to join to |
| `on` | character, or character array | Key columns, which both dataframes must have. A single string can be a comma-separated list |
| `how` | character, optional | Which rows to keep, from the table below. Default is `'inner'` |
| `suffix` | character, optional | Added to the name of a column from `other` if `df` already has one with that name. Default is `'_right'` |

| `how` | Keeps |
|---|---|
| `'inner'` | Rows with a match |
| `'left'` | Every row of `df`, with nulls where there's no match |
| `'full'` | Every row of both, with nulls where there's no match |
| `'semi'` | Rows of `df` that have a match, without adding any columns |
| `'anti'` | Rows of `df` that don't have a match, without adding any columns |

```{literalinclude} ../examples/reference.f90
:start-after: "! join"
:end-before: "! end join"
:dedent:
```

- **Repeated keys give a row for each pair.** If a key is in 3 rows of `df` and 2 rows of `other`, the result has 6 rows for it. A semi join never repeats rows.
- **Rows stay in the order of `df`**, and then of `other` for those with the same row of `df`. A full join ends with the rows of `other` that didn't match.
- **Null keys never match**, even with each other. This is different to `group_by`, where nulls are a group.
- **Different types of number can match**, and so can dates and datetimes, with dates as midnight. Any other mixture, such as strings and numbers, is an error. Keys keep their type from `df`, apart from in a full join, which uses a type that fits both.
- **If the keys have different names**, use [`rename`](#rename) first, as in the example.

## concat

```fortran
out = concat(frames)
```

Put the rows of several dataframes together, one after another.

| Argument | Type | Meaning |
|---|---|---|
| `frames` | `type(dataframe_t)`, array | Dataframes with the same column names, in any order. The result has the order of the first |

```{literalinclude} ../examples/reference.f90
:start-after: "! concat"
:end-before: "! end concat"
:dedent:
```

If a column has different types of number, they're converted to one that fits: int64 for integers, and real64 if any are real. Dates become datetimes if any are. A column that's entirely null, as you get from an empty column in a CSV file, fits any type. Any other mixture, such as strings and numbers, is an error.

## print

```fortran
print *, df
call df%print(rows=50, width=200)
```

Shows the dataframe as a table. `print *, df` leaves a blank line first, and `call df%print()` doesn't. Both leave out the middle of a large dataframe, and mark the gap with `…`.

| Argument | Type | Meaning |
|---|---|---|
| `rows` | integer, optional | The most rows to show. Use -1 for all of them. The default is up to 20, or the first and last 5 if there are more |
| `width` | integer, optional | The most characters in a line. Use -1 for no limit. The default is the `COLUMNS` environment variable if that's set, or 100 |
| `style` | character, optional | `'box'` (the default), `'plain'` or `'html'` |
| `unit` | integer, optional | Print to this unit, such as an open file, rather than the screen |

- **`'plain'`** has no lines or types. Use it if `│` and `…` don't show properly.
- **`'html'`** is a table for a web page, such as `call df%print(style='html', unit=unit)`. The default width is 200, whatever `COLUMNS` is. In a [notebook](../notebooks/index.md), this is the default style, and shows the table itself.
- **Reals** in a column all have the same number of decimals: enough for 6 significant figures of the largest, and at least 3 of the smallest. Use `get` or `write_csv` for exact values. Columns with very large or small values are shown like `1.5e+20`.
- **Text** over 30 characters is cut short. New lines are shown as `\n` and tabs as `\t`.
- **Emoji and wide characters**, such as Chinese, can put the lines slightly out.

To print a single column, use `call df%columns(2)%print()`. That takes the same arguments, apart from `width`.

## write_csv

```fortran
call df%write_csv(path, delimiter, has_header, null_value)
```

Write a CSV file, replacing any that's already there.

| Argument | Type | Meaning |
|---|---|---|
| `path` | character | The file to write |
| `delimiter` | one character, optional | Default is a comma |
| `has_header` | logical, optional | Whether to write the column names. Default is true |
| `null_value` | character, optional | What to write for nulls. Default is nothing |

```{literalinclude} ../examples/reference.f90
:start-after: "! write_csv"
:end-before: "! end write_csv"
:dedent:
```

Numbers are written with enough digits to get exactly the same value back. Reals always have a decimal point, so they're still reals when they're read. A few things do change when you read the file again:

- Strings that look like numbers, such as `007`, need `string_columns`.
- Empty strings and `NA` are read as nulls.
- int32 becomes int64, and real32 becomes real64.

## get

```fortran
call df%get(name, x, valid)
```

Copy a column to an array, converting it to the array's type.

| Argument | Type | Meaning |
|---|---|---|
| `name` | character | The column's name |
| `x` | allocatable array, output | int32, int64, real32, real64, logical, `character(:)`, [`datetime_t` or `duration_t`](dates.md) |
| `valid` | allocatable logical array, output, optional | False for the rows that are null |

Integers can be converted to reals, and either can be converted to a different size. It is an error if a value is too big for the new type. Reals can't be converted to integers. Dates, datetimes and durations can be converted to text.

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
| `p` | pointer to an array, output | Must be exactly the column's type. Strings, dates, datetimes and durations can't be viewed |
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

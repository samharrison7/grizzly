# scan_csv

`scan_csv` works through a CSV file without holding it all in memory. You say what to do with the data, then ask for the result:

```{literalinclude} ../examples/reference.f90
:start-after: "! scan"
:end-before: "! end scan"
:dedent:
```

The file is read a batch of rows at a time. Only what's needed for the result is kept, and only the columns that are used are read.

## Starting a scan

```fortran
scan = scan_csv(path, delimiter, has_header, null_values, columns, &
                string_columns, real_columns, integer_columns, logical_columns, &
                date_columns, datetime_columns, reread)
```

The arguments are the same as for [`read_csv`](read-csv.md), plus `reread`, which is [explained below](#when-the-sample-is-wrong). The result is a `type(lazyframe_t)`. This only looks at the first row, to get the column names.

## Adding steps

| Step | Meaning |
|---|---|
| `scan%filter(condition)` | Keep the rows where an [expression](expressions.md) is true |
| `scan%with_columns(expressions)` | Calculate new columns |
| `scan%select(names)` | Keep only some of the columns |
| `scan%group_by(names, aggregates)` | Summarise groups |
| `scan%aggregate(aggregates)` | Summarise all of the rows, as a single row |
| `scan%join(other, on, how, suffix)` | Add the columns of a dataframe |
| `scan%head(n)` | Keep the first rows |
| `scan%tail(n)` | Keep the last rows |

These work like the [dataframe versions](dataframe.md), except that `filter` and `with_columns` only take expressions, not arrays, and `filter` has no `columns`. Each one gives a new `lazyframe_t` and leaves the original as it was, so several results can start from the same scan. Fortran doesn't allow `scan%filter(...)%group_by(...)`, so put each step on its own line.

Use `select` to filter on a column that you don't want in the result:

```{literalinclude} ../examples/reference.f90
:start-after: "! scan_select"
:end-before: "! end scan_select"
:dedent:
```

It also saves time, as columns that aren't used by it or an earlier step are never read.

`join` is to a dataframe, which must fit in memory. It's matched with each batch separately, so it can't be a full join unless it comes after `group_by` or `tail(n)`. To save time, only include the rows and columns of the dataframe that you need.

### head and tail

`head(n)` stops reading once it has enough rows, so it's a quick way to look at the start of a very large file. Any `filter` before it is done first:

```{literalinclude} ../examples/reference.f90
:start-after: "! scan_head"
:end-before: "! end scan_head"
:dedent:
```

As the rest of the file isn't read:

- **Types** come from the [sample](#column-types), and the rows that were read. A rare value later on could give `read_csv` a different type.
- **Mistakes** later in the file, such as a row with too many values, aren't found.

`tail(n)` has to read the whole file, but only the last `n` rows are kept in memory. As with [dataframes](dataframe.md#head-and-tail), `head(-n)` is all but the last `n` rows and `tail(-n)` is all but the first `n`. These read the whole file too.

## Getting the result

```fortran
df = scan%collect()
call scan%write_csv(path, delimiter, has_header, null_value)
```

`collect` gives a dataframe, so the result must fit in memory. `write_csv` writes it to a file instead, with the same arguments as for a [dataframe](dataframe.md#write_csv). Without `group_by`, `aggregate` or `tail(n)`, it writes each batch as it goes, so the result can be any size:

```{literalinclude} ../examples/reference.f90
:start-after: "! scan_write"
:end-before: "! end scan_write"
:dedent:
```

The output goes to a temporary file, `path.partial`, which replaces `path` once it's finished. So if something goes wrong, any file that was already there is left as it was.

Both of these read the file from the start each time. They also take [`stat` and `errmsg`](index.md#errors), as does `scan_csv`. The steps don't, as mistakes in them are only found when you ask for the result, but before the file is read.

## Column types

`read_csv` checks every value before settling on a column's type. For a large file that could mean reading it twice, so `scan_csv` looks at a **sample** instead: 100 pieces of 64 KB, spread evenly from the start of the file to the end. Files under about 6 MB are checked in full.

This works well when a column is empty for the first thousand rows, for example. But it can miss a rare value, such as a single `n/a` in the middle of a column of numbers.

### When the sample is wrong

By default, **the file is read again**:

1. Grizzly finds a value that doesn't fit the type from the sample.
2. It checks the rest of the file, so that it knows the right type for every column.
3. It starts again from the beginning with those types.

So the types are always the same as `read_csv` would give, unless [`head`](#head-and-tail) stops early, and surprises never cause an error by themselves. The cost is that the scan takes up to about twice as long.

### Avoiding a second read

**Give the types**, if you know them. This skips the sample as well, as long as you give the type of every column that's used:

```{literalinclude} ../examples/reference.f90
:start-after: "! scan_types"
:end-before: "! end scan_types"
:dedent:
```

It's then an error if a value doesn't fit, and the message gives its row and column. If a value like `n/a` should be null, add it to `null_values`.

**Or stop with an error** as soon as a value doesn't fit the type from the sample, with `reread=.false.`:

```{literalinclude} ../examples/reference.f90
:start-after: "! reread"
:end-before: "! end reread"
:dedent:
```

Use this if you'd rather fix the types yourself than wait for a very large file to be read twice. It's also an error if a column had no values at all in the sample, but does have some elsewhere.

| | Value doesn't fit the type |
|---|---|
| Default | Reads the file again with the right type |
| `reread=.false.` | Error, with the row, column and value |
| You gave the column's type | Error, with the row, column and value |

### When a type change breaks a step

If `flow` looks like a number in the sample but has an `n/a` somewhere, it turns out to be a string, and `col('flow') > 2` no longer makes sense. That is an error, as it would be with `read_csv`, and the message says which value caused it. Give `flow` a type, or add `n/a` to `null_values`.

It can also happen the other way round. Steps are checked against the types from the sample before anything is read, so `col('code') == 'x1'` is an error if every `code` in the sample is a number. Use `string_columns=['code']`.

## Memory

| Result | What has to fit in memory |
|---|---|
| `collect` without `group_by` or `aggregate` | The rows and columns that are left |
| `group_by`, `aggregate` | A few numbers for each group |
| Either of them with `median`, `quantile` or `quartile` | Every row of the columns that are used, after any `filter` |
| `tail(n)` | `n` rows |
| `head(-n)` with `write_csv` | `n` rows |
| `write_csv` without any of these | A batch of rows |

There's also about 20 to 100 MB for the batch that's being worked on.

## Differences from read_csv

Batches are added up separately, so sums, means and standard deviations of reals can differ from `read_csv` followed by `group_by` or `aggregate` in the last digit or so. They don't depend on the number of threads.

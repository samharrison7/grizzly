# Expressions

An expression describes a calculation on columns, such as `col('flow') * 2`. Nothing is calculated until you pass it to [`filter`](dataframe.md#filter), [`with_columns`](dataframe.md#with_columns), [`eval`](dataframe.md#eval) [`group_by`](dataframe.md#group_by) or [`aggregate`](dataframe.md#aggregate) (or the same steps of a [scan](scan-csv.md)), so you can store one and use it again:

```{literalinclude} ../examples/reference.f90
:start-after: "! reuse"
:end-before: "! end reuse"
:dedent:
```

Here, `is_high` is declared as `type(expr_t)`.

## Columns and constants

| Function | Meaning |
|---|---|
| `col(name)` | The column with this name |
| `lit(value)` | A constant. Only needed where there is no column on either side of an operator |

## Operators

| Operators | Work on | Result |
|---|---|---|
| `+` `-` `*` | Numbers, or [dates and durations](dates.md#durations) | For numbers, an integer if both sides are, otherwise a real |
| `/` | Numbers, or a [duration](dates.md#durations) divided by a number or duration | A real for numbers, so 1 / 2 is 0.5 |
| `**` | Numbers | An integer if the left side is and the right side is a constant integer that isn't negative, otherwise a real |
| `==` `/=` | Two numbers, strings, logicals, [dates or durations](dates.md) | Logical |
| `<` `<=` `>` `>=` | Two numbers, strings, [dates or durations](dates.md) | Logical |
| `.and.` `.or.` `.not.` | Logicals | Logical |

Calculations use int64 and real64, whatever the types of the columns. As usual in Fortran, trailing blanks are ignored when comparing strings.

## Maths

| Function | Meaning |
|---|---|
| `sqrt(a)` | Square root |
| `exp(a)` | Exponential |
| `log(a)`, `log10(a)` | Natural and base 10 logarithms |
| `abs(a)` | Absolute value. An integer or [duration](dates.md#durations) if `a` is |

Apart from `abs`, these only work on numbers. As with ordinary reals in Fortran, something impossible such as `sqrt` of a negative number gives NaN, which isn't the same as null. Fortran's own versions of these functions still work as usual.

For the parts of a date, such as `year_of(a)`, and `total_hours(a)` for durations, see [](dates.md).

## Nulls

Calculations and comparisons with null give null. With `.and.` and `.or.`, the result is only null if it depends on the missing value: `null .and. false` is false, and `null .or. true` is true.

| Function | Meaning |
|---|---|
| `is_null(a)` | True where `a` is null |
| `is_not_null(a)` | True where `a` isn't null |
| `fill_null(a, b)` | `a`, but with its nulls replaced by `b`, which can be a constant or an expression |

```{literalinclude} ../examples/reference.f90
:start-after: "! fill_null"
:end-before: "! end fill_null"
:dedent:
```

`a` and `b` must both be numbers, logicals, strings, dates or durations. If one is an integer and the other a real, the result is real. For strings, `a` must be a column and `b` a column or constant, and the result can't be used directly in a larger expression: make a new column from it first.

## Aggregates

These are for use in [`group_by`](dataframe.md#group_by) and [`aggregate`](dataframe.md#aggregate), and must be on the outside of an expression: `sum(col('x') * 2)`, not `sum(col('x')) * 2`.

| Function | Meaning |
|---|---|
| `sum(a)` | Sum. Zero if every value is null |
| `mean(a)` | Mean |
| `median(a)` | Median |
| `quantile(a, q)` | The value that a fraction `q` of the others are below, such as `0.9` for the 90th percentile |
| `quartile(a, n)` | The same as `quantile(a, n/4)`: 1 is the first quartile, 2 the median and 3 the third quartile |
| `min(a)`, `max(a)` | Smallest and largest values, ignoring NaN |
| `std(a)`, `var(a)` | Standard deviation and variance, dividing by n − 1. Null if there are fewer than two values |
| `count(a)` | Number of values that aren't null |
| `first_value(a)`, `last_value(a)` | Value in the first or last row of the group, even if it is null |
| `row_count()` | Number of rows, including nulls |

All except the last two rows of the table ignore nulls. Strings and dates only work with `min`, `max`, `count`, `first_value` and `last_value`. Durations work with everything except `var`.

If a quantile falls between two values, it's worked out from how far it is between them: the 0.25 quantile of 1, 2, 3 and 4 is 1.75. NumPy, Pandas and R do the same unless you ask for something else, but Polars gives the nearest value. The names of the results are like `flow_q25` and `flow_q99.9`, and `q` can be single or double precision.

## Naming results

`a .as. name` sets the name of a new column:

```{literalinclude} ../examples/reference.f90
:start-after: "! count_where"
:end-before: "! end count_where"
:dedent:
```

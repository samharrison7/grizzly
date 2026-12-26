# Expressions

An expression describes a calculation on columns, such as `col('flow') * 2`. Nothing is calculated until you pass it to [`filter`](dataframe.md#filter), [`with_columns`](dataframe.md#with_columns), [`eval`](dataframe.md#eval) or [`group_by`](dataframe.md#group_by), so you can store one and use it again:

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
| `+` `-` `*` | Numbers | An integer if both sides are, otherwise a real |
| `/` | Numbers | Always a real, so 1 / 2 is 0.5 |
| `==` `/=` | Two numbers, strings or logicals | Logical |
| `<` `<=` `>` `>=` | Two numbers or strings | Logical |
| `.and.` `.or.` `.not.` | Logicals | Logical |

Calculations use int64 and real64, whatever the types of the columns. As usual in Fortran, trailing blanks are ignored when comparing strings.

## Nulls

Calculations and comparisons with null give null. With `.and.` and `.or.`, the result is only null if it depends on the missing value: `null .and. false` is false, and `null .or. true` is true.

| Function | Meaning |
|---|---|
| `is_null(a)` | True where `a` is null |
| `is_not_null(a)` | True where `a` isn't null |

## Aggregates

These are for use in [`group_by`](dataframe.md#group_by), and must be on the outside of an expression: `sum(col('x') * 2)`, not `sum(col('x')) * 2`.

| Function | Meaning |
|---|---|
| `sum(a)` | Sum. Zero if every value is null |
| `mean(a)` | Mean |
| `median(a)` | Median |
| `min(a)`, `max(a)` | Smallest and largest values, ignoring NaN |
| `std(a)`, `var(a)` | Standard deviation and variance, dividing by n − 1. Null if there are fewer than two values |
| `count(a)` | Number of values that aren't null |
| `first_value(a)`, `last_value(a)` | Value in the first or last row of the group, even if it is null |
| `row_count()` | Number of rows, including nulls |

All except the last two rows of the table ignore nulls. Strings only work with `min`, `max`, `count`, `first_value` and `last_value`.

## Naming results

`a .as. name` sets the name of a new column:

```{literalinclude} ../examples/reference.f90
:start-after: "! count_where"
:end-before: "! end count_where"
:dedent:
```

# Dates and times

There are three types of column for these:

| Type | Holds | Stored as |
|---|---|---|
| `date` | A day | int32 days since 1970-01-01 |
| `datetime` | A day and a time, to the nearest microsecond | int64 microseconds since the start of 1970-01-01 |
| `duration` | The time between two of them, which can be negative | int64 microseconds |

Years can be from 1 to 9999. There are **no time zones** yet: a time is just what the clock said.

## Reading and writing

[`read_csv`](read-csv.md) and [`scan_csv`](scan-csv.md) recognise ISO dates and times:

| Text | Type |
|---|---|
| `2024-01-31` | `date` |
| `2024-01-31 09:30` or `2024-01-31T09:30` | `datetime` |
| `2024-01-31 09:30:15` | `datetime` |
| `2024-01-31 09:30:15.25` | `datetime`, with up to six decimal places |

A column with some dates and some datetimes becomes a `datetime`, and the dates are at midnight. Anything else makes the column a string. That includes other formats such as `31/01/2024`, dates that don't exist, and times with a zone such as `2024-01-31T09:30Z`.

To choose the type yourself, use `date_columns`, `datetime_columns`, or `string_columns` to leave them as text.

`write_csv` and `print` use the forms `2024-01-31` and `2024-01-31 09:30:15`, with six decimal places if it isn't a whole second.

## Comparing

Compare a column with text in any of the forms above, or with a `datetime_t`:

```{literalinclude} ../examples/reference.f90
:start-after: "! date_filter"
:end-before: "! end date_filter"
:dedent:
```

Here, `start` is declared as `type(datetime_t)`. When comparing a date with a datetime, the date is taken as midnight. So `col('time') <= '2024-01-31'` leaves out most of that day: use `col('time') < '2024-02-01'` instead.

`fill_null` takes the same constants, such as `fill_null(col('date'), '2000-01-01')`.

## Parts of a date

| Function | Gives |
|---|---|
| `year_of(a)`, `month_of(a)`, `day_of(a)` | Year, month (1 to 12) and day of the month |
| `hour_of(a)`, `minute_of(a)`, `second_of(a)` | Time of day. Seconds are rounded down |
| `weekday_of(a)` | Day of the week, from 1 for Monday to 7 for Sunday |
| `day_of_year(a)` | Day of the year, from 1 |
| `date_of(a)` | The date, without the time |

All are integers, apart from `date_of`. To summarise by month, make columns to group by:

```{literalinclude} ../examples/reference.f90
:start-after: "! date_group"
:end-before: "! end date_group"
:dedent:
```

You can also group by and sort by a date column itself. The aggregates that work on dates are `min`, `max`, `count`, `first_value` and `last_value`.

## Values in your own code

A `datetime_t` has the components `year`, `month`, `day`, `hour`, `minute`, `second` and `microsecond`, all default integers. Leave out any at the end that are zero: `datetime_t(2024, 1, 31, 9, 30)`.

```{literalinclude} ../examples/reference.f90
:start-after: "! date_values"
:end-before: "! end date_values"
:dedent:
```

Here, `times` is `type(datetime_t), allocatable :: times(:)` and `text` is `character(:), allocatable :: text(:)`. `get` works for both types of column, and `column_t` makes a `datetime`.

## Durations

Subtract one date or datetime from another to get a `duration`. In your own code, a length of time is a `duration_t`, such as `duration_t(days=1)` or `duration_t(hours=1, minutes=30)`. Add or subtract one to move a date:

```{literalinclude} ../examples/reference.f90
:start-after: "! duration_add"
:end-before: "! end duration_add"
:dedent:
```

Text works as a date when subtracting, as it does when comparing. Use `total_hours` and similar to turn a duration into a number:

```{literalinclude} ../examples/reference.f90
:start-after: "! duration_subtract"
:end-before: "! end duration_subtract"
:dedent:
```

Here, `gap` is declared as `type(expr_t)`.

| Expression | Gives |
|---|---|
| time − time | `duration` |
| time + duration, duration + time, time − duration | `datetime`, or `date` as described below |
| duration + duration, duration − duration, `-duration`, `abs(duration)` | `duration` |
| duration * number, number * duration, duration / number | `duration`, to the nearest microsecond |
| duration / duration | real64 |
| `total_days(a)`, `total_hours(a)`, `total_minutes(a)`, `total_seconds(a)` | real64, including the fraction |

In the table, a time is a date or a datetime. Some things to know:

- **A date stays a date** if you add or subtract a `duration_t` that's a whole number of days. With anything else, including a column of durations, it becomes a datetime. Use `date_of` to turn it back.
- **Turn a column of numbers into durations** by multiplying it by the unit: `col('days') * duration_t(days=1)`.
- **A plain number isn't a duration**, so `col('date') + 1` is an error.
- **There are no months or years**, as they vary in length.
- **Results that can't be stored are null**, such as a date after the year 9999, or a duration that's divided by zero or longer than about 290,000 years.

You can compare durations with each other, sort and group by them, and use `fill_null`. All of the [aggregates](expressions.md#aggregates) work on them apart from `var`, as there's no type for the square of a time. The rest give a duration, other than `count`. It's an error if a `sum` is too long to store.

They're printed and written to CSV files as `02:30:00`, or `1d 02:30:00` if they're at least a day. A minus sign at the start applies to all of it. `read_csv` reads these as strings, so write `total_hours(a)` or similar if you need to read them again.

### In your own code

A `duration_t` has the components `days`, `hours`, `minutes`, `seconds` and `microseconds`, all default integers. It's the sum of them, so `duration_t(minutes=90)` is fine. `get` splits a duration into them, with hours below 24 and so on. If it's negative, so are all of them, other than those that are zero.

```{literalinclude} ../examples/reference.f90
:start-after: "! duration_values"
:end-before: "! end duration_values"
:dedent:
```

Here, `gaps` is `type(duration_t), allocatable :: gaps(:)`. As this shows, `+` and `-` also work on a `datetime_t` and `duration_t` themselves, or arrays of them. `column_t` makes a column from an array of durations.

## What isn't there yet

Time zones, other formats, and rounding times to the nearest hour, day or month.

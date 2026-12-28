# Getting started

## Install

Grizzly is built with the [Fortran Package Manager](https://fpm.fortran-lang.org) (fpm). Add it to your project's `fpm.toml`:

```toml
[dependencies]
grizzly = { git = "https://github.com/samharrison7/grizzly" }
```

It works with gfortran (11 to 16), Intel ifx (2026.0 to 2026.3) and LLVM Flang (20 to 23).

If you don't have a compiler, or want to know more about the options for each one, see [](installation.md). To work on Grizzly itself, see [](developers.md).

## Read a file

Save this as `rivers.csv`. One of the flows is missing:

```{literalinclude} examples/rivers.csv
:language: text
```

Then read it and print it. The extra variables are for the later steps:

```{literalinclude} examples/getting_started.f90
:end-before: "! Filter"
:append: "end program"
```

```{literalinclude} examples/getting_started.txt
:language: text
:lines: 2-13
```

Grizzly works out the type of each column from its values. The missing flow is **null**, which is how a dataframe marks a value that isn't there.

## Filter rows

Add this to the program, before `end program`. It describes the rows that you want, using `col` to refer to a column:

```{literalinclude} examples/getting_started.f90
:start-after: "! Filter"
:end-before: "! Get"
:dedent:
```

```{literalinclude} examples/getting_started.txt
:language: text
:lines: 15-23
```

`filter` returns a new dataframe and leaves `df` as it was. The row with the missing flow isn't included, because there's no telling whether it is above 3.

:::{tip}
Write real constants in double precision, such as `0.1_dp`. A plain `0.1` is single precision in Fortran, so isn't equal to the 0.1 in a column of real64 values.
:::

## Get the values

`get` copies a column to an allocatable array, for use in the rest of your code:

```{literalinclude} examples/getting_started.f90
:start-after: "! Get"
:end-before: "! Group"
:dedent:
```

```{literalinclude} examples/getting_started.txt
:language: text
:lines: 24
```

## Summarise groups

`group_by` gives one row for each river. Use `.as.` to choose a column's name:

```{literalinclude} examples/getting_started.f90
:start-after: "! Group"
:end-before: "! End"
:dedent:
```

```{literalinclude} examples/getting_started.txt
:language: text
:lines: 26-34
```

## Next steps

- [](reference/dataframe.md): everything that you can do with a dataframe
- [](reference/expressions.md): what you can write inside `filter`, `group_by` and `aggregate`
- [](reference/read-csv.md): options for reading files
- [](reference/scan-csv.md): working with files that are too large for memory

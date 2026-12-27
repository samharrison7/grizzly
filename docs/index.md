# Grizzly

🐻 Because grizzly bears are faster than pandas 🐼

Grizzly is a native Fortran library for working with tables of data, using dataframes like those in pandas and Polars.

```fortran
df = read_csv('rivers.csv')
high = df%filter(col('flow') > 3.0_dp .and. col('river') /= 'Thames')
summary = high%group_by('river', [mean(col('flow')), row_count()])
```

- **Reads, filters, sorts and groups** using several threads, with the same results however many there are.
- **Handles missing values** in columns of any type.
- **Works through CSV files that are larger than memory**, a batch of rows at a time.
- **Works with your existing code:** copy a column to an ordinary array, or point at it without copying.
- **Only needs a Fortran compiler:** gfortran, Intel ifx or LLVM Flang.

New to Grizzly? Start with [](getting-started.md). To look something up, see the [reference](reference/index.md).

```{toctree}
:hidden:

getting-started
reference/index
```

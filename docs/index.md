# Grizzly

🐻 Because grizzly bears are faster than pandas and polar bears 🐼🐻‍❄️

Grizzly is a native Fortran library for analysing and manipulating tabular data, using dataframes like those in Pandas and Polars. It is:

- **Fast**: often faster than Polars, and usually much faster than Pandas. See [our benchmarks](https://github.com/samharrison7/grizzly-benchmark)
- **Efficient**: files that are larger than memory can be processed in batches, with lazy loading
- **Expressive**: filters and calculations are written as expressions, such as `df%filter(col('flow') > 2)`, as concisely as Fortran allows
- **Self-contained**: it doesn't need any other libraries, except (optionally) OpenMP for threading
- **At an early stage**: it only reads and writes CSV files so far. It can filter, sort, group and join, and has integer, real, logical, string, date, datetime and duration columns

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

New to Grizzly? Start with [](getting-started.md). To try it in a Jupyter notebook, see [](notebooks/index.md). To look something up, see the [reference](reference/index.md). To work on Grizzly itself, see [](developers.md).

```{toctree}
:hidden:

getting-started
installation
notebooks/index
reference/index
developers
```

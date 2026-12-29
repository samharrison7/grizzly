# Things to work on

Ideas for later, in no particular order within each section. Delete them when they're done.

## Speed

- **Find out why long text is slow to read with ifx and Flang.** `read_csv` on `text_1e6x10` from grizzly-benchmark (684 MB), with 8 threads on an 8-core Xeon W-2145, best of 6 reads (December 2026):

    | Compiler | Long text | Reals |
    |---|---|---|
    | gfortran 16 | 207 ms | 108 ms |
    | ifx | 639 ms | 205 ms |
    | Flang 23 | 1245 ms | 418 ms |

    It isn't caused by mapping the file, as they were just as far behind without it. The cause isn't known yet. Start by timing each stage of `csv_reader_mod`: finding the fields, copying the text in `add_strings`, and `join`. These were built with `-O3`, plus `FPM_FFLAGS` from `pixi.toml`.
- **Read reals faster.** With gfortran and 16 threads on a 64-CPU VM, Polars takes about 60 ms for `real_1e6x10` and Grizzly about 100 ms. Most of our time goes on converting text to numbers.
- **Avoid the last copy of strings in `read_csv`.** Each thread's text is copied into the final column by `join`, which takes about 50 to 70 ms for `text_1e6x10`.
- **Check how data with 10 million rows does with 64 threads.** `threads_for` in `parallel_mod` has only been tuned with 1 million rows. If 64 threads are much slower than 32, `ROWS_EACH_OF_MANY` should be higher.
- **Run the steps of a scan on each thread's own rows**, rather than sharing out each step in turn.

## Features

- Time zones, other date formats, and rounding times to the nearest hour, day or month.

## Notebooks

- **Plotting.** Build simple charts into Grizzly, such as lines, points and bars from the columns of a dataframe. LFortran can show SVG in a notebook, with `lfortran_display_data`.
- **Report LFortran's problems** in `docs/notebooks/index.md`: `use` of a compiled module after the first cell, and `x ** n`.

## Compilers and testing

- **Try Windows and macOS.** Grizzly has only been tested on Linux. `mapping_mod` has separate code for Windows, which has never been compiled there.
- **Report compiler bugs** that we've worked around: OpenMP in gfortran and Flang, and LFortran's wrong results for tables of `int8` with `--fast`. Search for existing reports first.
- **Test the Pixi commands in CI**, in a container with nothing else installed.

## Releases

- **Publish the packages** in `recipe` ready-made: a channel of our own on prefix.dev first, then conda-forge. People could then install them without building them or turning on Pixi's preview. conda-forge already has a different `grizzly`, so they're called `grizzly-fortran` for now.
- **Add Grizzly to the fpm registry.**
- Decide what the first alpha release needs, such as a changelog and version number.

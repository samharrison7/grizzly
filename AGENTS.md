# Working on Grizzly

Grizzly is a dataframe library in modern Fortran, similar to Pandas and Polars. This file is for coding agents, but people may find it useful too. `docs/developers.md` has more about setting up, and `TODO.md` lists things to work on later.

## Commands

[Pixi](https://pixi.sh) installs everything, including the compiler:

```bash
pixi run test                 # gfortran, optimised
pixi run test csv numbers     # One suite, or one test in it
pixi run test-debug           # With debugging checks
pixi run -e ifx test          # Or -e flang. Each is a download of a few GB
pixi run docs                 # Any warning is an error
```

Before you finish a change to `src`, run all of the tests with `test` and `test-debug`. Optimised builds have had bugs that debug builds don't, and the other way round. If you change OpenMP code, derived types or strings, also use ifx and Flang if you can. Say which compilers you tested with.

## Where things are

| Path | What it has |
|---|---|
| `src/grizzly.f90` | The public API. Anything users need has to be exported here |
| `src/column_mod.f90`, `src/dataframe_mod.f90` | `column_t` and `dataframe_t` |
| `src/expr_mod.f90`, `src/eval_mod.f90` | Expressions like `col('x') > 2`, and working them out |
| `src/codes_mod.f90`, `group_mod`, `aggregate_mod`, `join_mod`, `order_mod` | Grouping, joining and sorting |
| `src/csv_mod.f90`, `csv_reader_mod`, `csv_writer_mod`, `numbers_mod` | CSV files, and converting text to numbers |
| `src/mapping_mod.F90` | Mapping files into memory, for `read_csv`. It's preprocessed, as Windows can't do this |
| `src/lazy_mod.f90` | `scan_csv`, for files that are larger than memory |
| `src/print_mod.f90` | Printing tables |
| `src/notebook_mod.F90` | What's different in a Jupyter notebook |
| `recipe/` | The Conda packages: `grizzly-fortran`, built by gfortran, and `grizzly-fortran-notebook`, built by LFortran |
| `src/parallel_mod.f90` | How work is shared between threads |
| `test/suite_*.f90` | The tests, a file for each suite |

Each module starts with a comment about how it works. Read that before you change it.

**Don't edit `src/expr_ops_mod.f90` or `src/powers_mod.f90`**, as they're generated. Change `tools/generate_expr_ops.py` or `tools/generate_powers.py` and run it.

## Rules that must always hold

- **Results don't depend on the number of threads**, including the order of rows and groups, and the last digit of sums.
- **Groups are in the order that they first appear**, and sorting keeps equal rows in order.
- **Nulls aren't NaN.** Aggregates ignore nulls, sorting puts them last, and comparing with one gives null.
- **A real that's written to a file and read again is exactly the same number.**
- **Columns are laid out as Apache Arrow specifies**, apart from logicals. See `column_mod`.
- **Dataframes never share columns.** Assigning one copies it. Use `move_alloc` or `move_columns` to avoid copies.
- **No dependencies**, other than OpenMP, which is optional, and C functions that the system already has. It must still build without it, so put `!$` in front of anything that uses `omp_lib`.

## Fortran style

- Free form, 4 spaces, and lines of up to about 120 characters. gfortran 11 stops at 132 bytes, and characters like `│` take three. Lower case, apart from `PARAMETERS`.
- `implicit none` and `private` in every module (apart from `grizzly`), with a `public ::` list. `intent` on every argument.
- Modules are called `*_mod` and derived types `*_t`, with no exceptions. A type can't have the same name as a variable, so this leaves names like `dataframe` for users.
- **Kinds** come from `iso_fortran_env`, never from numbers like `real(8)`:
    - In `src`, use their own names: `real(real64)`, `1.0_real64`, `integer(int64)`. The number of bits matters there, as columns can be `real32` or `real64`.
    - In tests, examples and docs, use `dp => real64`, as most users' code does. Integers are still `int64`.
- Default integers are fine for row numbers, as a dataframe can have up to 2,147,483,647 rows. Use `int64` for anything that can be larger, such as sizes in bytes or products of row numbers.
- Comments that start with `!!` are documentation, and go after the line that they describe. Some of these are used to make the docs. Explain why, not what, and mention the compiler and version for any workaround.
- Every public procedure that can fail has optional `stat` and `errmsg` arguments. Call `raise` from `errors_mod`, then return. Without `stat`, it stops the program. If there's no `stat` to pass, call `stop_with`, not `error stop`, which would end a notebook's session.
- Avoid names that clash with Fortran's own or that users are likely to use for variables, as `use grizzly` brings in everything that's public.

## Compiler problems to avoid

Grizzly supports gfortran 11 to 16, ifx 2026.0 to 2026.3 and Flang 20 to 23. These have all caused real bugs:

- **In a parallel region, don't have a local `column_t` or `dataframe_t`**, including pointers and `associate` names. gfortran before 15.3, and 16.1, shares it between threads. Pass it to a procedure as an argument instead.
- **In a parallel region, don't call functions that return an allocatable character.** gfortran shares its length between threads.
- **Use `schedule(static, 1)` unless the work is very uneven.** With ifx and Flang, a `schedule(dynamic)` loop can skip iterations if it's inside another one. The CSV reader has a few that aren't, which is fine.
- **Make large local arrays allocatable, not automatic.** ifx and Flang put automatic arrays on the stack, which can overflow.
- **If gfortran itself crashes** ("internal compiler error"), it might be from a function that returns an array of strings, such as `self%names()`, even if it reports another line. Fill in an array with a loop instead, as `describe` does.
- **Don't rely on `final` procedures or defined assignment** to look after memory. No gfortran that we support gets those right every time.

If code looks odd, check for a comment before you simplify it, as it might be a workaround.

## Tests

- Add a test for every fix and feature, to the suite that fits best and to the list at the top of its file. For a fix, check that the test fails without it.
- Use `check` from `test/helpers.f90`, not test-drive's own, which forgets earlier failures.
- Don't run the tests twice at once in the same folder, such as with two compilers, as they write the same files.
- Work is only shared between threads for at least 50,000 rows, and between more than 16 for at least 50,000 rows each, so test anything parallel with more than that, and with different numbers of threads.

## Speed

Grizzly aims to be at least as fast as Polars. Measure any change that's meant to be faster, with an optimised build on a quiet computer, and give the times from before and after. [grizzly-benchmark](https://github.com/samharrison7/grizzly-benchmark) has the full benchmarks, and expects to be in the folder next to this one.

## Docs

- If something that users see changes, update `README.md` and the page in `docs`.
- The examples in `docs/examples` have their output next to them, in a `.txt` file. If you change one, or how Grizzly prints, update them with `pixi run bash docs/examples/run.sh`. Do the same for the notebooks in `docs/notebooks`, with `pixi run -e notebooks run-notebooks`.
- If you add a file to `src`, add it to `tools/sources.sh` too.
- Use British spelling, short sentences and plain words.

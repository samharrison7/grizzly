# Developers

This is for working on Grizzly itself. To use it in your own project, see [](installation.md).

## Get set up

Clone the repository:

```bash
git clone https://github.com/samharrison7/grizzly
cd grizzly
```

Its `pixi.toml` lists everything that you need to build and test Grizzly, including the compilers. [Install Pixi](https://pixi.sh/latest/installation/), then run the tests:

```bash
pixi run test
```

The first time, this installs fpm and gfortran in `.pixi`, inside the repository. You don't need to have a compiler already, and if you do, it isn't used or changed. This works on Linux on x86-64.

(choose-a-compiler)=
### Choose a compiler

There's an environment for each compiler, which `-e` chooses:

```bash
pixi run test             # gfortran
pixi run -e ifx test
pixi run -e flang test
```

| Environment | Compiler | Disk |
|---|---|---:|
| `default` | gfortran | 1 GB |
| `ifx` | Intel ifx | 3 GB |
| `flang` | LLVM Flang | 2.4 GB |

Each one is only installed when you first use it. To install them all at once, use `pixi install --all`.

These tasks work with every compiler:

| Task | What it does |
|---|---|
| `build` | Build Grizzly, with optimisation |
| `test` | Run the tests, with optimisation |
| `test-debug` | Run the tests, with the compiler's debugging checks where fpm turns them on |

For anything else, start a shell where `fpm` uses the compiler that you choose, and `exit` when you've finished:

```bash
pixi shell -e ifx
fpm build --profile debug
```

### How the environments work

- **They set fpm's compiler and flags** with variables like `FPM_FC`, which replace any that you've set yourself. An option such as `--flag` replaces the environment's flags, so include `$FPM_FFLAGS` in it.
- **Each one has a build folder**, such as `build/pixi-ifx`. fpm doesn't notice if a different version of the same compiler made the files that are there, so sharing a folder can fail.
- **Every program that fpm uses has to be in `pixi.toml`**, even those that most computers have, such as `g++` and `ar`. Otherwise it only works for people who already have them.
- **Flang needs `tools/pixi_flang.sh`**, as conda-forge's packages leave out its `omp_lib` module.
- **`pixi.lock` has the exact versions.** To move to newer ones, run `pixi update` and commit the result.

### Without Pixi

If you already have fpm and a compiler, use them directly. [](installation.md#compilers) lists the versions and options for each:

```bash
fpm test --profile release
```

## Tests

The tests use [test-drive](https://github.com/fortran-lang/test-drive), which fpm downloads the first time. There's a suite in each `test/suite_*.f90`. To run some of them, give the name of a suite, then of a test:

```bash
pixi run test csv
pixi run test csv numbers
```

Without Pixi, that's `fpm test -- csv numbers`.

To add a test, write it in the suite that fits best, and add it to the list at the top of that file. A new suite also needs adding to `test/main.f90`.

GitHub runs all of the tests for each push to `main` or `develop`, and for each pull request. It uses the oldest and newest version of each compiler that Grizzly supports, with and without optimisation.

## Generated files

Don't edit these by hand. Change the script, then run it from the top of the repository:

| Files | Script |
|---|---|
| `src/expr_ops_mod.f90` | `python3 tools/generate_expr_ops.py` |
| `src/powers_mod.f90` | `python3 tools/generate_powers.py` |

## Documentation

These pages are in `docs`, and parts of the reference come from comments in the source. To build them:

```bash
pixi run docs
```

Then open `docs/_build/index.html`. Any warning, such as a broken link between pages, stops the build with an error. If a page's menu is out of date, use `pixi run docs -E -a` to build everything again.

This has an environment of its own, `docs`, which doesn't include a compiler.

## Benchmarks

[grizzly-benchmark](https://github.com/samharrison7/grizzly-benchmark) compares Grizzly with other libraries, and can show what a change did to its speed.

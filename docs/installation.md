# Installation

You need the [Fortran Package Manager](https://fpm.fortran-lang.org) (fpm) and a [Fortran compiler](#compilers). If you don't have them, [Pixi can install both](#without-a-compiler).

## With fpm

Add Grizzly to your project's `fpm.toml`:

```toml
[dependencies]
grizzly = { git = "https://github.com/samharrison7/grizzly" }
```

fpm downloads and builds Grizzly the next time that you build your project. Use the release profile for anything large, as the default is much slower:

```bash
fpm run --profile release
```

Grizzly is at an early stage, so it might change in ways that affect your code. To stay on one version, add the commit that you want:

```toml
grizzly = { git = "https://github.com/samharrison7/grizzly", rev = "<commit>" }
```

(compilers)=
## Compilers

Grizzly is tested with these compilers on Linux:

| Compiler | Versions | Extra options for fpm |
|---|---|---|
| gfortran | 11 to 16 | None |
| Intel ifx | 2026.0 to 2026.3 | `--compiler ifx`, and `--flag "-assume minus0"` to keep the sign of minus zero |
| LLVM Flang | 20 to 23 | `--compiler flang --flag "-O3 -fopenmp"` |

- **gfortran:** if your own code uses OpenMP threads, avoid 15.2 and older, and 16.1. See [Threads](reference/index.md#threads).
- **ifx** also needs Intel's C compiler, `icx`.
- **Flang** isn't optimised by fpm's release profile, so it needs `-O3`. It also needs its `omp_lib` module. The packages from [apt.llvm.org](https://apt.llvm.org) have this, if you install `libomp-<version>-dev` too. conda-forge's Flang 23 doesn't, but [there's a way around that](#flang).

(without-a-compiler)=
## Without a compiler

[Pixi](https://pixi.sh) installs fpm and a compiler in a folder inside your project, called `.pixi`. You don't need to be an administrator, and nothing else on your computer changes. To undo it, delete the folder.

This works on Linux on x86-64. First, [install Pixi](https://pixi.sh/latest/installation/). If you already have it, `pixi self-update` makes sure that it's recent.

### Set up your project

To start a new project:

```bash
pixi init my_project
cd my_project
pixi add fpm gfortran gxx binutils git
pixi run fpm new . --backfill --app
```

If you already have an fpm project, run these in its folder instead:

```bash
pixi init
pixi add fpm gfortran gxx binutils git
```

That takes about 1 GB of disk. Include all of the packages, even if you already have some of the programs:

| Package | Why it's needed |
|---|---|
| `fpm` | Builds your project and Grizzly |
| `gfortran` | The Fortran compiler |
| `gxx` | fpm uses the C++ compiler to check that OpenMP works |
| `binutils` | fpm uses `ar` to make libraries |
| `git` | fpm uses it to download Grizzly |

If one is missing, fpm either stops or uses whatever is on your computer, which might not work with the rest.

### Add Grizzly and run it

Add Grizzly to `fpm.toml`, [as above](#with-fpm). Then replace `app/main.f90` with this, to check that it works:

```fortran
program main
    use grizzly
    implicit none
    type(dataframe_t) :: df

    df = dataframe_t([column_t([3, 1, 2], 'id')])
    print *, df%sort('id')
end program
```

Put `pixi run` in front of any fpm command, so that it uses Pixi's compiler:

```bash
pixi run fpm run --profile release
```

Or use `pixi shell` to start a shell where you can use `fpm` by itself, and `exit` to leave it.

Commit `pixi.toml` and `pixi.lock` with your project. Anyone else can then use `pixi run` straight away, and gets the same versions as you.

(without-fpm)=
### Without fpm

If you use Make, CMake or just a compiler, Pixi can build Grizzly as a library instead. This is in a new project, but the last three lines work in one that you already have:

```bash
pixi init my_project
cd my_project
pixi workspace preview add pixi-build
pixi add pkg-config
pixi add grizzly-fortran --git https://github.com/samharrison7/grizzly
```

The package is called `grizzly-fortran`, as there's already a `grizzly` on conda-forge that isn't this one. In Fortran, it's still `use grizzly`. It comes with gfortran 16, as other compilers and older versions can't use the library.

`pkg-config` gives the options that a compiler needs. Start a shell with `pixi shell`, then:

```bash
gfortran main.f90 $(pkg-config --cflags --libs grizzly-fortran) -o main
./main
```

In CMake, use `pkg_check_modules(GRIZZLY REQUIRED IMPORTED_TARGET grizzly-fortran)` from its `FindPkgConfig` module, and link to `PkgConfig::GRIZZLY`. Add `-D CMAKE_Fortran_COMPILER=gfortran` when you configure it, as it might otherwise find another compiler on your computer.

For Jupyter, there's [another package](notebooks/index.md).

### Intel ifx

Add these packages instead of `gfortran` and `gxx`. They take about 3 GB:

```bash
pixi add fpm ifx_linux-64 dpcpp_linux-64 binutils git
```

Then add this to `pixi.toml`, to tell fpm to use them:

```toml
[activation.env]
FPM_FC = "ifx"
FPM_CC = "icx"
FPM_CXX = "icpx"
FPM_FFLAGS = "-assume minus0"
LD_LIBRARY_PATH = "$CONDA_PREFIX/lib"
```

Everything else is the same as for gfortran.

(flang)=
### Flang

Add these packages instead of `gfortran` and `gxx`. They take about 2.4 GB:

```bash
pixi add fpm flang_linux-64 clangxx_linux-64 llvm-openmp binutils git
```

conda-forge, where Pixi gets its packages, leaves out the `omp_lib` module. Copy [`pixi_flang.sh`](https://github.com/samharrison7/grizzly/blob/main/tools/pixi_flang.sh) and [`omp_lib.f90`](https://github.com/samharrison7/grizzly/blob/main/tools/omp_lib.f90) from Grizzly into a folder called `tools` in your project, to add it. Then add this to `pixi.toml`:

```toml
[activation]
scripts = ["tools/pixi_flang.sh"]

[activation.env]
FPM_FC = "flang"
FPM_CC = "clang"
FPM_CXX = "clang++"
LD_LIBRARY_PATH = "$CONDA_PREFIX/lib"
```

fpm's release profile doesn't optimise with Flang. The simplest way to do that is with a task, which also goes in `pixi.toml`. If there's already a `[tasks]` heading, put the second line under it:

```toml
[tasks]
start = 'fpm run --profile release --flag "$FPM_FFLAGS -O3"'
```

Then use `pixi run start`.

### More than one compiler

Pixi can keep several compilers in one project, each in an environment of its own. Grizzly does this itself, so you can copy its [`pixi.toml`](https://github.com/samharrison7/grizzly/blob/main/pixi.toml). [](developers.md#choose-a-compiler) shows how to use it.

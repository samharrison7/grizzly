# Notebooks

You can use Grizzly in [Jupyter](https://jupyter.org) notebooks, so you can work through your data in Fortran a step at a time and see the results as you go. [LFortran](https://lfortran.org) makes this possible, as it can run Fortran without compiling a whole program first.

**This is experimental.** Both LFortran and this way of using it are new, so expect some [problems](#notebook-problems).

| Notebook | What it shows |
|---|---|
| [](first-steps.ipynb) | Reading, filtering, calculating and summarising |
| [](river-flows.ipynb) | Dates, grouping by month and joins |
| [](large-files.ipynb) | Working through a large file with `scan_csv` |

## Start a notebook

[Install Pixi](https://pixi.sh/latest/installation/), then run these. You don't need to have Jupyter or a compiler:

```bash
pixi init my_notebooks
cd my_notebooks
pixi workspace preview add pixi-build
pixi add grizzly-fortran-notebook \
    --git https://github.com/samharrison7/grizzly
```

That installs LFortran, JupyterLab and Grizzly in the new folder, and nothing else on your computer changes. It uses about 1 GB of disk, and takes about a minute after the downloads. The third line lets Pixi build packages from source, as Grizzly isn't available ready-made yet.

Then start JupyterLab, and choose **Fortran with Grizzly** for a new notebook:

```bash
pixi run jupyter lab
```

Put this in the first cell to check that it works:

```fortran
use grizzly
type(dataframe_t) :: df
df = dataframe_t([column_t([3, 1, 2], 'id')])
call df%print()
```

This only works on Linux on x86-64 so far. If a command isn't recognised, update Pixi with `pixi self-update`. To get a newer version of Grizzly later, use `pixi update grizzly-fortran-notebook`.

### In VS Code or another Jupyter

To use the kernel outside that folder, add it for your user:

```bash
pixi run jupyter kernelspec install --user \
    --name grizzly .pixi/envs/default/share/jupyter/kernels/grizzly
```

It still uses the files in the folder, so don't move or delete it.

## How it differs from a program

- **Dataframes are shown as HTML tables.** Use `call df%print(style='box')` for the text version.
- **An error from Grizzly stops the cell**, not the whole session. Variables keep the values that they had, unless you pass [`stat`](../reference/index.md#errors) and carry on.

(notebook-problems)=
## Known problems

These are with LFortran 0.71:

- **`use grizzly` has to be in the first cell that you run.** Otherwise, later cells give a long list of "undefined reference" errors. Restart the kernel, then run that cell first. Running it again later is fine.
- **`stop` and `error stop` in your own code end the session**, so you lose your variables. Errors from Grizzly only stop the cell.
- **If a cell fails, declare its variables again.** Anything that it declared can't be used until you do. Running the corrected cell is enough.
- **There's only one thread**, as LFortran can't compile Grizzly with OpenMP. For large files, a program compiled with [another compiler](../installation.md#compilers) is much faster.
- **`x ** n` fails if `x` is real and `n` is an integer variable.** Use `x ** real(n, dp)`.
- **`df` by itself on the last line doesn't show it**, although that works for numbers. Use `call df%print()`. `print *, df` works too, but leaves an empty line after the table, and puts any text from the same `print` below it.

```{toctree}
:hidden:

first-steps
river-flows
large-files
```

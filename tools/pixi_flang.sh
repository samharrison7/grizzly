# Pixi runs this when it activates the flang environment. conda-forge's Flang doesn't come with the omp_lib module,
# and doesn't look for its other modules in the folder that they're in, so sort out both
_grizzly_modules="$CONDA_PREFIX/lib/grizzly-modules"
_grizzly_source="$PIXI_PROJECT_ROOT/tools/omp_lib.f90"
if [ ! "$_grizzly_modules/omp_lib.mod" -nt "$_grizzly_source" ]; then
    mkdir -p "$_grizzly_modules"
    "$CONDA_PREFIX/bin/flang" -fsyntax-only -module-dir "$_grizzly_modules" "$_grizzly_source"
fi
_grizzly_own=$(find "$CONDA_PREFIX/lib/clang" -name iso_fortran_env.mod | head -n 1)
export FPM_FFLAGS="-fopenmp -I$_grizzly_modules -fintrinsic-modules-path $(dirname "$_grizzly_own")"
unset _grizzly_modules _grizzly_source _grizzly_own

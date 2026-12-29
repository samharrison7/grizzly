#!/usr/bin/env bash
# Build Grizzly with LFortran, and add a Jupyter kernel that loads it. Pixi runs this, through
# recipe.yaml. PREFIX is the environment that it's for
set -euo pipefail
lib="$PREFIX/lib/grizzly-fortran-notebook"
kernel="$PREFIX/share/jupyter/kernels/grizzly"
mkdir -p "$lib" "$kernel"

root=.
source sources.sh
objects=()
for source in "${sources[@]}"; do
    object=$(basename "${source%.*}").o
    # --fast on its own gets NaN wrong
    lfortran --realloc-lhs-arrays --cpp --separate-compilation --fast --no-fast-math -fPIC -D GRIZZLY_NOTEBOOK \
        --no-warnings --no-style-suggestions -c "$source" -o "$object"
    objects+=("$object")
done
lfortran --shared "${objects[@]}" -o "$lib/libgrizzly.so"
cp ./*.mod "$lib"

# LFortran can't be told to load a library, so it's loaded before LFortran starts. -I is for
# the .mod files, and has to be before `kernel`. LD_LIBRARY_PATH is for LFortran's own library
cat > "$kernel/kernel.json" <<JSON
{
    "display_name": "Fortran with Grizzly",
    "language": "fortran",
    "interrupt_mode": "message",
    "argv": ["$PREFIX/bin/lfortran", "--realloc-lhs-arrays", "-I", "$lib", "kernel", "-f", "{connection_file}"],
    "env": {"LD_PRELOAD": "$lib/libgrizzly.so", "LD_LIBRARY_PATH": "$PREFIX/share/lfortran/lib"}
}
JSON

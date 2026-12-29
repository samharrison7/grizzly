#!/usr/bin/env bash
# Build Grizzly with gfortran, as a shared library. recipe.yaml runs this. PREFIX is the environment
# that it's for
set -euo pipefail
include="$PREFIX/include/grizzly-fortran"
mkdir -p "$PREFIX/lib/pkgconfig" "$include"

root=.
source sources.sh
# The same options as fpm's release profile. FFLAGS from Conda isn't used, as it has -O2
gfortran -O3 -funroll-loops -fPIC -fopenmp -shared "${sources[@]}" -o "$PREFIX/lib/libgrizzly.so"
cp ./*.mod "$include"

# So that programs can find it with pkg-config
cat > "$PREFIX/lib/pkgconfig/grizzly-fortran.pc" <<PC
prefix=$PREFIX
libdir=\${prefix}/lib
includedir=\${prefix}/include/grizzly-fortran

Name: grizzly-fortran
Description: Dataframes for Fortran
Version: $PKG_VERSION
Cflags: -I\${includedir}
Libs: -L\${libdir} -Wl,-rpath,\${libdir} -lgrizzly
PC

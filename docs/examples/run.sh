#!/usr/bin/env bash
# Compile and run the examples used in the docs, and save their output for the pages to
# include. Needs gfortran. Run it after changing an example or how Grizzly prints
set -euo pipefail
cd "$(dirname "$0")"
build=$(mktemp -d)
trap 'rm -rf "$build"' EXIT

root=../..
source ../../tools/sources.sh
for example in getting_started describe reference; do
    gfortran -g -fcheck=all -fopenmp -J "$build" "${sources[@]}" \
        "$example.f90" -o "$build/$example"
    "$build/$example" > "$example.txt"
done

#!/usr/bin/env bash
# Compile and run the examples used in the docs, and save their output for the pages to
# include. Needs gfortran. Run it after changing an example or how Grizzly prints
set -euo pipefail
cd "$(dirname "$0")"
build=$(mktemp -d)
trap 'rm -rf "$build"' EXIT

sources=()
for module in errors parallel print powers numbers datetime column expr expr_ops eval codes order group aggregate join csv_writer \
        dataframe csv_reader csv lazy; do
    sources+=("../../src/${module}_mod.f90")
done
for example in getting_started describe reference; do
    gfortran -g -fcheck=all -fopenmp -J "$build" "${sources[@]}" ../../src/grizzly.f90 \
        "$example.f90" -o "$build/$example"
    "$build/$example" > "$example.txt"
done

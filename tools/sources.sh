# The files in src, in an order that compiles, for scripts that don't use fpm. Set root first
sources=()
for file in notebook_mod.F90 errors_mod.f90 parallel_mod.f90 print_mod.f90 powers_mod.f90 mapping_mod.F90 numbers_mod.f90 \
        datetime_mod.f90 column_mod.f90 expr_mod.f90 expr_ops_mod.f90 eval_mod.f90 codes_mod.f90 order_mod.f90 \
        group_mod.f90 aggregate_mod.f90 join_mod.f90 csv_writer_mod.f90 dataframe_mod.f90 csv_reader_mod.f90 \
        csv_mod.f90 lazy_mod.f90 grizzly.f90; do
    sources+=("$root/src/$file")
done

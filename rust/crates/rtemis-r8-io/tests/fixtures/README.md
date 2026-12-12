# Parquet files of other writers

Written on 2026-11-25 with R 4.6.2 by arrow (`arrow_*.parquet`, one for each of snappy, zstd, and gzip), nanoparquet (`nano.parquet`), and duckdb (`duck_*.parquet`), from the same columns: `tests/parquet.rs` states each column and its values.

`arrow_unread.parquet` was written on 2026-12-12 with R 4.6.2 by arrow 26.0.1.1 with `use_deprecated_int96_timestamps = TRUE`, from the columns `id` (integers), `s` (a struct of `a` and `b`), `x` (doubles), `l` (a list of integers), and `ts` (date-times stored as INT96): the file that R8 refuses for three columns that it does not read.

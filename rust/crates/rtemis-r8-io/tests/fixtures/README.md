# Parquet files of other writers

Written on 2026-11-25 with R 4.6.2 by arrow (`arrow_*.parquet`, one for each of snappy, zstd, and gzip), nanoparquet (`nano.parquet`), and duckdb (`duck_*.parquet`), from the same columns: `tests/parquet.rs` states each column and its values.

`arrow_unread.parquet` was written on 2026-12-12 with R 4.6.2 by arrow 26.0.1.1 with `use_deprecated_int96_timestamps = TRUE`, from the columns `id` (integers), `s` (a struct of `a` and `b`), `x` (doubles), `l` (a list of integers), and `ts` (date-times stored as INT96): the file that R8 refuses for three columns that it does not read.

`pandas_null_half.parquet` was written on 2026-12-27 with Python by pandas 3.1.2 and pyarrow 27.0.0, from the columns `id` (integers), `none` (a column of `None`, of Arrow's type Null), and `half` (16-bit floats and a null).

`factors_*.parquet` were written on 2026-12-27 with factor columns that the key `ARROW:schema` marks: `stage`, ordered, of the levels `low`, `mid`, `high`, and `none`, which no cell has, and `arm`, unordered. `factors_arrow.parquet` is by R's arrow 26.0.1.1, `factors_pandas.parquet` by pandas 3.1.2, and `factors_polars.parquet` by Polars. The others are by pyarrow 27.0.0: `factors_groups.parquet` has row groups that list the levels differently, `factors_plain.parquet` has no list of levels (`use_dictionary=False`), and `factors_no_rows.parquet` has no row.

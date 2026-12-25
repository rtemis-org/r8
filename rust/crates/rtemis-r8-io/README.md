# rtemis-r8-io

Readers and writers of table files for the R8 type system: CSV and TSV, and Parquet under the feature `parquet`. A cell is read as the type that its column declares, and each text that does not read is collected with its count and its first rows. A column without a declared type has the type that all its cells have, and is text otherwise; in a Parquet file, the type that the file stores.

A cell of a typed format is a `Stored` value. One that is not of its column's declared type exactly is read by its canonical text, the text that a CSV holds for it, so that missing codes, given values of texts, and the report are the same for every format. A date-time without an offset is the clock reading of a time zone, which the crate converts with its own IANA database, the same on every platform.

Under `Kind::Smart`, samples spread through a file decide a column's type, which 90% of the sampled cells fit; a text without a digit that does not fit is missing and counted, and a limit such as `<0.3` reads as its number times a factor. A read reports each text it replaced, with its count and first row, describes each column for a report, and keeps, where a column asks, the original text of each cell that did not read as written.

The crate depends on no host language: it gives columns of numbers and texts, and a host makes its vectors of them. The R package `R8` reads and writes table files with it.

## Features

- `gzip`: reading CSV and TSV files compressed by gzip, all in Rust. On by default.
- `parquet`: reading and writing Parquet files, with the codecs snappy, gzip, and lz4, all in Rust.
- `parquet-zstd`: `parquet` with the codec zstd, whose C code `zstd-sys` compiles.

`parquet` and `parquet-zstd` are off by default.

## License

BSD-3-Clause.

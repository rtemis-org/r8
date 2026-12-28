# Benchmarks

The benchmarks of R8, with the reports that the guide publishes: [values and types](https://docs.rtemis.org/r/r8/benchmarks.html), [table operations](https://docs.rtemis.org/r/r8/benchmarks-tables.html), and [files](https://docs.rtemis.org/r/r8/benchmarks-files.html). A comparison holds only between runs on one machine.

| Recipe, at the root | Files | Measures |
|---|---|---|
| `just bench` | `run.R`, `rows/`, `types.R`, `checks.R` | Values and types in R8, S3, S4, Reference Classes, R6, and S7, each with the same checks |
| `just bench-tables` | `tables/` | Table operations in R8, base R, data.table, and other packages |
| `just bench-tables-compare` | `tables/compare.R` | Two builds of R8 on the same table operations |
| `just bench-files` | `files/` | The write and the read of table files |
| `just bench-wide` | `wide.R` | Tables of up to 16,000 columns |
| `just bench-import-ir` | `import-ir.sh`, `import-ir/` | The import of declaration documents, at each commit given |
| `sh bench/text-layouts.sh` | `text-layouts/` | Layouts of a column of texts in Rust under the core's table operations, and a chain of them |
| `sh bench/owned-tables.sh <library>` | `owned-tables/`, `owned-tables.R` | The table that the core owns beside R8 in R and polars, on the data and the operations of `tables/` |
| `sh bench/owned-chain.sh <library>` | `owned-tables/src/bin/chain.rs`, `owned-chain.R` | A chain of operations over the table that the core owns, from `.r8d` files to one, with its peak of memory |
| `bench/owned-tables/src/bin/text.rs`, whose header states its arguments | `owned-tables/` | The functions of text over a column of texts and over a factor, in the core and polars |
| `bench/owned-tables/src/bin/correlation.rs`, whose header states its arguments | `owned-tables/` | The correlations of columns in the core beside their means, and beside a correlation of rounded sums |
| `bench/map-columns/src/main.rs`, whose header states its arguments | `map-columns/` | The map of a function over the columns of a table beside a summary and an assignment with one expression for each column |
| `bench/map-columns/src/bin/distinct.rs`, whose header states its arguments | `map-columns/` | The count of the distinct texts of a column, as the bytes of each cell and as codes, over every row and by group |
| `bench/map-columns/src/bin/order.rs`, whose header states its arguments | `map-columns/` | The order of the rows by a column of texts, few to one for each row, as the bytes of each cell and as codes, and by a text and a number |
| `bench/owned-tables/src/bin/distribution.rs`, whose header states its arguments | `owned-tables/` | The distributions of columns in the core, one kind of column at a time |
| `sh bench/owned-values.sh` | `owned-values/` | The values of a struct that the core owns: time, memory, file, and the stack that the deepest one needs |

`just --usage <recipe>` lists the options of a recipe, such as the library or the tier.

The other scripts each time one part of R8, such as a typed call (`typed.R`), the dispatch of a generic (`dispatch.R`), the crossing into a package's Rust code (`compiled.R`) or into R8's own (`crossings.R`), or the load of R8 (`load.R`). `sample.R` holds the profile by macOS's `sample` that `parts.R` and `crossings.R` print. A script's header states what it measures and how to run it, against an installed release build of R8.

`r8bench/r8benchR/` is the R package that holds the benchmark's types in Rust. `results/`, which git ignores, holds the results of each run by its commit.

# R8 <img src="man/figures/logo.svg" align="right" height="139" alt="" />

R8 is a type system for R whose runtime is written in Rust. Types are structs, enums, tables, and traits; values are immutable and checked once, at construction; and one declaration drives validation, JSON documents, and content hashes.

```r
library(R8)

Dose <- new_struct(
  "Dose",
  fields = list(
    drug = type_character(),
    mg = type_double(min = 0),
    route = type_character(values = c("oral", "iv"))
  )
)

Dose(drug = "aspirin", mg = -5, route = "oral")
#> Error in Dose(drug = "aspirin", mg = -5, route = "oral") :
#>   `global::Dose` has 1 invalid field. [value_problems]
#>   `mg` [below_min]
#>     Expected: a number at least 0
#>     Received: -5
```

- [Guide](https://docs.rtemis.org/r/r8/)
- [Reference](https://docs.rtemis.org/r/r8-api/)

## Installation from a checkout

The build needs R 4.5 or later, Rust 1.89 or later, `xz`, and [`just`](https://just.systems). On Windows with Rtools45, Rust must be earlier than 1.101: `rustup toolchain install 1.100.1 --target x86_64-pc-windows-gnu`, then `Sys.setenv(RUSTUP_TOOLCHAIN = "1.100.1")` in R.

```sh
git clone https://github.com/rtemis-org/r8
cd r8/r
just deps       # the R packages that the build and the tests use, with pak
just install
```

`just install` builds the package against the crates of the checkout. `R CMD INSTALL`, `remotes`, and `pak` build it against the releases of the crates on crates.io, which the branch `main` requires and a version in development may precede.

## Development

`just --list` lists every recipe. The most used are:

```sh
just document     # build, and write R/extendr-wrappers.R, NAMESPACE, and man/
just test         # the tests in R
just check-cran   # R CMD check --as-cran, as CRAN runs it
```

[`tests/scenarios.md`](https://github.com/rtemis-org/r8/blob/devel/r/tests/scenarios.md) lists the tests and what each one shows.

## License

BSD 3-Clause.

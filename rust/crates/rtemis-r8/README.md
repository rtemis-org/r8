# rtemis-r8

Runtime of the R8 type system. R8 declares structs, enums, traits, and impls once, in an intermediate representation (IR) that every host language reads, and validates, encodes, and hashes values against those declarations.

The crate holds the IR and its declaration checks; validation, with every error carrying a stable code and a JSON Pointer; the rule dialect, strict JSONLogic compiled against the declared types; the value-access trait, through which validation, rules, encoding, and hashing read a value in any host form; the RFC 8785 canonical form, documents, and SHA-256 content hashes; the JSON Schema of a type's values; and the types of the interface between R8 and the crate `rtemis-r8-api` (`R8.h`).

The R package `R8`, in the [same repository](https://github.com/rtemis-org/r8), binds it through extendr. An R package's Rust code reaches R8 through [`rtemis-r8-api`](https://crates.io/crates/rtemis-r8-api); the part [Packages in Rust](https://docs.rtemis.org/r/r8/rust-extendr.html) of the R8 guide builds such a package. The conformance corpus in `conformance/` pins the behavior every host shares.

## Features

- `macros`: re-exports the procedural macros of [`rtemis-r8-macros`](https://crates.io/crates/rtemis-r8-macros), `#[derive(R8)]`. The generated code names the crate `::rtemis_r8`, so depend on `rtemis-r8` under that name.
- `schema`: generates the JSON Schema of the IR document with `schemars`.

## Stability

Before 1.0, a new minor version may change the IR, the value-access trait (`rtemis_r8::access::Access`), and the C interface (`rtemis_r8::abi`). The workspace crates and the R package R8 share the major and minor version.

## License

BSD-3-Clause.

# rtemis-r8

Runtime of the R8 type system. R8 declares structs, enums, table types, traits, impls, and typed functions once, in an intermediate representation (IR) that every host language reads. One declaration drives the validation of a value, its documents, its content hash, and the operations on its tables.

The crate holds:

- **Declarations**: the IR and its checks, the registry of a session's declarations, and the binary record that a host saves with its type objects.
- **Validation**: a value against its type, every error with a stable code and a JSON Pointer. The value-access trait reads a value in any host form, for validation, rules, documents, and hashes alike.
- **Rules**: R8's rule text, such as `lo <= hi`, compiled against the declared types and evaluated over a value or over the rows of a table.
- **Hashes and equality**: the content hash of a value is the SHA-256 of `R8V2`, a tagged canonical binary form of the value; the hashes of types, functions, traits, and rules read a tagged binary form of the typed IR.
- **Tables**: filters, computed columns, summaries of groups, joins, and changes of shape, with the type and the facts of each column, and `.r8d`, R8's data file.
- **Documents**: JSON for readers that need JSON. A value's document has the canonical text of RFC 8785; the crate also writes the JSON Schema of a type's values, and reads the document of a call of a typed function.
- **Messages**: every error, warning, and message of R8, worded once for every host.
- **The C interface**: the types that R8 shares with the crate `rtemis-r8-api` (`R8.h`).

The R package `R8`, in the [same repository](https://github.com/rtemis-org/r8), binds it through extendr, and a Python binding is in development there. An R package's Rust code reaches R8 through [`rtemis-r8-api`](https://crates.io/crates/rtemis-r8-api); the part [Packages in Rust](https://docs.rtemis.org/r/r8/rust-extendr.html) of the R8 guide builds such a package. The conformance corpus in `conformance/` pins the behavior every host shares.

## Features

- `macros`: re-exports the procedural macros of [`rtemis-r8-macros`](https://crates.io/crates/rtemis-r8-macros), `#[derive(R8)]`. The generated code names the crate `::rtemis_r8`, so depend on `rtemis-r8` under that name.
- `schema`: generates the JSON Schema of the IR document with `schemars`.
- `resources`: reads the CPU time and the memory of the process, for a benchmark of a run.

Every feature is off by default.

## Stability

Before 1.0, a new minor version may change the IR, the value-access trait (`rtemis_r8::access::Access`), and the C interface (`rtemis_r8::abi`). The workspace crates and the R package R8 share the major and minor version.

## License

BSD-3-Clause.

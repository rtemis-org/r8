# The Rust workspace of R8

The crates that hold everything of R8 that no host language decides: declarations, validation, rules, hashes, documents, table files, and the wording of every message. Each host's binding is built over them.

| Crate | Contents |
|---|---|
| [`rtemis-r8`](crates/rtemis-r8) | The runtime |
| [`rtemis-r8-parser`](crates/rtemis-r8-parser) | The parser of rule text |
| [`rtemis-r8-macros`](crates/rtemis-r8-macros) | The procedural macros, `#[derive(R8)]` among them |
| [`rtemis-r8-api`](crates/rtemis-r8-api) | R8's C services for the Rust code of an R package |
| [`rtemis-r8-io`](crates/rtemis-r8-io) | Readers and writers of table files: CSV, TSV, and Parquet |
| [`rtemis-r8-abi-check`](crates/rtemis-r8-abi-check) | Tests alone: the C header `R8.h` matches the Rust types |
| [`rtemis-r8-lang`](crates/rtemis-r8-lang) | The grammar of r8's statements: bindings, pipelines, and calls. Unpublished |
| [`rtemis-r8-run`](crates/rtemis-r8-run) | Command line programs as steps of a workflow: their start, their pipes, and how each ended. Unpublished |
| [`rtemis-r8-tests`](crates/rtemis-r8-tests) | Tests alone: the public interface of `rtemis-r8` |

The bindings are Cargo workspaces of their own: R's in [`r/src/rust`](../r/src/rust), and Python's in [`python/`](../python).

## Checks

```sh
just rust-check                                # at the root: every check of the workspace
cargo test -p rtemis-r8 -p rtemis-r8-tests --all-features   # here: the tests of the runtime
just msrv                                      # at the root: the minimum Rust version, 1.89
```

[`rust-toolchain.toml`](rust-toolchain.toml) fixes the toolchain of the formatter, the lints, and the tests. The crate `rtemis-r8-tests` runs the [conformance corpus](../conformance).

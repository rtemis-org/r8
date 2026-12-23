# rtemis-r8-macros

The procedural macros of the R8 type system. `#[derive(R8)]` declares a Rust struct or enum as an R8 type: it implements `rtemis_r8::derive::FieldValue` and `rtemis_r8::derive::R8`, which give the type's declaration, in the same IR a declaration in R produces, and the conversion of its values to and from the typed values that `rtemis-r8` validates, hashes, and writes as documents. A rule is R8's rule text, such as `rule(id = "ordered", invariant = "lo <= hi")`, which is checked when the crate compiles. `register()` adds the declaration, and those of the types its fields reach, to an `rtemis_r8::rules::DocumentSet`. A struct extends another by embedding it as its first field, marked `#[r8(extends)]`; the parent, declared with `#[r8(extensible)]`, has an interface trait that every struct that extends it implements.

The crate also holds the macros of an R package's Rust code, which [`rtemis-r8-api`](https://crates.io/crates/rtemis-r8-api) re-exports: `#[r8::function]` marks the Rust body of a typed function declared in R, `#[r8::methods(trait = "ns::Trait")]` makes a Rust trait the Rust side of an R8 trait, and `r8::exports!` lists a package's types, traits, impls, and functions and emits its initialization function.

Use `#[derive(R8)]` through `rtemis-r8` with the `macros` feature, which re-exports it. The code it generates names the crate `::rtemis_r8`, so a crate that uses the derive depends on `rtemis-r8` under that name, without `package =` renaming.

## License

BSD-3-Clause.

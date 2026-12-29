//! Runtime of the R8 type system.
//!
//! R8 declares structs, enums, traits, and impls once, in an intermediate
//! representation (IR) that every host language reads.
//!
//! # Tables in Rust
//!
//! [`table::owned`] holds the tables of a program in Rust: a
//! [`Table`](table::owned::Table) of a declared type, its operations, and [`Error`],
//! which prints the message of a refusal. The crate `rtemis-r8-io` reads one from a
//! CSV, TSV, or Parquet file.
//!
//! ```
//! use std::sync::Arc;
//!
//! use rtemis_r8::hash::SensitiveMode;
//! use rtemis_r8::ir::build::{DoubleSpec, double, rule};
//! use rtemis_r8::ir::{ColumnDef, FieldDef, FieldType, TableDef};
//! use rtemis_r8::metadata::TableMetadata;
//! use rtemis_r8::name::{Name, QualifiedName};
//! use rtemis_r8::registry::Registry;
//! use rtemis_r8::rules::{ExprPlace, NoSession, parse};
//! use rtemis_r8::table::owned::{Aggregate, ColumnNames, ConvertOptions, OwnedColumn, Settings, Table};
//!
//! # fn main() -> Result<(), Box<dyn std::error::Error>> {
//! // A table type: its columns, and a rule that every row satisfies.
//! let column = |name: &str, ty| Name::new(name).map(|n| ColumnDef::new(FieldDef::new(n, ty)));
//! let crp = double(DoubleSpec { min: Some(0.0), ..Default::default() })?;
//! let columns = vec![
//!     column("site", FieldType::Character(Default::default()))?,
//!     column("crp", crp)?,
//!     column("dilution", FieldType::Integer(Default::default()))?,
//! ];
//! let diluted = parse("crp <= 500 || dilution > 1", ExprPlace::Rule, &NoSession)?;
//! let mut labs = TableDef::new(Name::new("Labs")?, columns);
//! labs.rules = vec![rule(diluted, None, None, None)?];
//! let registry = Registry::new();
//! let declared = registry.declare_type(&Name::new("lab")?, labs.into())?;
//! assert!(declared.problems.is_empty());
//! let labs = registry.snapshot().table_type(&QualifiedName::parse("lab::Labs")?)?;
//!
//! // Columns, as a table that no type describes, and then as a value of the type.
//! let names = Arc::new(ColumnNames::from_iter(["site", "crp", "dilution"]));
//! let columns = vec![
//!     OwnedColumn::Character(["north", "south", "north"].map(Some).into_iter().collect()),
//!     OwnedColumn::Double(vec![12.0, 0.4, 640.0].into()),
//!     OwnedColumn::Integer(vec![1, 1, 2].into()),
//! ];
//! let settings = Settings::default();
//! let raven = Table::new(3, names, columns, Arc::new(TableMetadata::empty(3)))?;
//! let (x, _) = raven.convert(&labs, &ConvertOptions::default(), &settings)?;
//!
//! // Each operation gives a table, and the notes of what the call has to state.
//! let high = parse("crp > 10", ExprPlace::Filter, &NoSession)?;
//! let mean = parse("mean(crp)", ExprPlace::Calculation, &NoSession)?;
//! let (high, _) = x.filter(&high, &settings)?;
//! let mean = Aggregate { name: "crp_mean", expr: &mean, ty: None };
//! let (means, _) = high.summarize(&[mean], &["site"], &settings)?;
//! assert_eq!(means.columns()[1], OwnedColumn::Double(vec![326.0].into()));
//!
//! // A cell that the type does not admit is refused, and the error says why.
//! let below = OwnedColumn::Double(vec![-1.0].into());
//! let error = x.write_cells(&[0], &[("crp", &below)], &settings).unwrap_err();
//! println!("{error:#}");
//! assert_eq!(error.code(), "value_problems");
//!
//! // Two tables of one type and equal cells are equal, and have one content hash.
//! let (y, _) = raven.convert(&labs, &ConvertOptions::default(), &settings)?;
//! let hash = |x: &Table| x.content_hash(SensitiveMode::Refuse, &settings).unwrap();
//! assert!(x == y && hash(&x) == hash(&y));
//! # Ok(())
//! # }
//! ```
//!
//! # Modules
//!
//! Declarations:
//!
//! - [`ir`]: the IR of declarations, its JSON form, and the declaration
//!   checks;
//! - [`name`]: names and qualified names, with the reserved words of each
//!   host;
//! - [`record`]: the declaration record, a compact binary encoding of
//!   declarations that a host persists with its type objects;
//! - [`registry`]: the declarations of a session, by namespace;
//! - [`refine`]: whether a registered declaration refines the one that code
//!   was compiled against;
//! - [`update`]: what differs between the declaration that a value was made
//!   under and the registered one;
//! - [`arguments`]: the declared types of the arguments of R8's functions that
//!   hold one value.
//!
//! Values:
//!
//! - [`access`]: the value-access trait, through which validation, rules,
//!   encoding, and hashing read a value in any host form; [`access::Json`]
//!   reads the JSON form, and a host binding implements the trait for its own
//!   values;
//! - [`validate`]: validation of a value against its type, every error with a
//!   stable code and a JSON Pointer;
//! - [`problem`]: the parts of a validation problem, from which each host
//!   writes its message;
//! - [`canonical`]: the documents of values, and the canonical text of JSON
//!   (RFC 8785) that they are written in;
//! - [`hash`]: the content hash of a value, the SHA-256 of its canonical
//!   binary form;
//! - [`identity`]: the identity of declarations, a tagged canonical binary
//!   form of the stripped IR, and the hashes of types, functions, traits, and
//!   rules that read it;
//! - [`equal`]: equality of two values by their normalized forms;
//! - [`value_schema`]: the JSON Schema of a type's values;
//! - [`civil`]: civil date-times, and their conversions to and from instants;
//! - [`cell_text`]: the numbers and the dates that a text reads as;
//! - [`zone`]: the names of time zones, from the IANA database bundled in the
//!   crate;
//! - [`tree`]: the compact tree of a document read;
//! - [`reader`]: an [`abi::Reader`] over that tree, for the codec of a
//!   Rust-stored type;
//! - [`r8d`]: the R8 data file, `.r8d`;
//! - [`kept_hashes`]: the hashes of files that a computer keeps between processes,
//!   as the bytes of their store;
//! - [`file`](mod@file): the write of a file through a new file that
//!   replaces its target, the refusal of a target that exists, and the
//!   message of a write.
//!
//! Tables:
//!
//! - [`rules`]: R8's rules, read from their text and compiled against the
//!   declared types, and their evaluator, with the groups and summaries of a
//!   table's rows;
//! - [`table::owned`]: the tables that the core holds, and their operations;
//! - [`table`]: operations on tables that take no expression: the keys of
//!   cells, the distinct values of a vector, the order of rows, and joins;
//! - [`metadata`]: the metadata of a table value, the type that each column
//!   stores and its facts, by position;
//! - [`index`]: the positions that an index of a table asks for;
//! - [`report`]: a check of a table that counts the rows that satisfy each
//!   column's type and each rule;
//! - [`plan`]: the plan of a call of a table function, a graph of its stages;
//! - [`math`]: the powers, exponentials, and logarithms of R8's expressions.
//!
//! Functions and packages:
//!
//! - [`call`]: documents of a call of a typed function, and the JSON Schema of
//!   its arguments;
//! - [`callable`]: the text of a typed function, a generic, a trait, and a
//!   converter;
//! - [`impl_signature`]: the signatures of a compiled impl's methods and of a
//!   function's compiled body, against their declarations;
//! - [`rust_signature`]: the Rust signature of a typed function whose body
//!   moves to Rust;
//! - [`exports`]: the host-neutral checks of a package's compiled exports;
//! - [`derive`](mod@derive): the traits behind `#[derive(R8)]`, which the
//!   `macros` feature re-exports;
//! - [`abi`]: the types of the interface between R8 and the compiled code of R
//!   packages, which the crate `rtemis-r8-api` implements.
//!
//! Output and the host:
//!
//! - [`text`]: text output, lines of spans tagged with roles, through which
//!   every interface of R8 prints;
//! - [`layout`]: R8's default layout of a value;
//! - [`diagnostic`]: the record of an error or a warning, its catalog of codes,
//!   and its text in a host's syntax;
//! - [`message`]: the messages of R8's functions, worded once for every host;
//! - [`settings`]: R8's settings, the values that R8's functions take where
//!   an argument whose default the function decides is `NULL`;
//! - [`progress`]: the hook through which a host ends a long walk of a value,
//!   such as on the user's interrupt, and the progress line of the open maps,
//!   which a host's console draws;
//! - `resources`, with the feature `resources`: the CPU time and memory of the
//!   process, for a benchmark of a run.
//!
//! The R package `R8` binds the crate through extendr. Before 1.0, a new minor
//! version may change the trait of [`access`].
//!
//! Features: `macros` re-exports the procedural macros of `rtemis-r8-macros`,
//! `#[derive(R8)]`; `schema` generates the JSON Schema of the IR document with
//! `schemars`; `resources` adds the module `resources`.

#![warn(missing_docs)]

pub mod abi;
pub mod access;
pub mod arguments;
pub mod assertion;
pub mod call;
pub mod callable;
pub mod canonical;
pub mod cell_text;
pub mod civil;
pub mod command_line;
pub mod compiled;
pub mod conform;
pub mod consent;
pub mod declared;
pub mod derive;
pub mod diagnostic;
pub mod duration;
mod emit;
pub mod equal;
pub mod exports;
pub mod file;
pub mod file_format;
pub mod file_value;
pub mod hash;
pub mod identity;
pub mod impl_signature;
pub mod index;
pub mod ir;
pub mod kept_hashes;
pub mod layout;
mod marks;
pub mod math;
pub mod memory;
pub mod message;
pub mod metadata;
pub mod name;
pub mod name_index;
mod node_de;
mod open;
#[cfg(test)]
mod peak;
pub mod plan;
pub mod problem;
pub mod progress;
pub mod r8d;
pub mod reader;
pub mod record;
pub mod refine;
pub mod registry;
pub mod report;
pub mod resolution;
#[cfg(feature = "resources")]
pub mod resources;
pub mod rules;
pub mod rust_signature;
pub mod script;
pub mod semi_structured;
pub mod settings;
pub mod table;
mod table_type;
pub mod text;
pub mod tree;
pub mod update;
pub mod validate;
pub mod value;
pub mod value_schema;
#[cfg(test)]
mod wide;
pub mod workflow_text;
pub mod zone;

/// `#[derive(R8)]`, with the `macros` feature.
#[cfg(feature = "macros")]
pub use rtemis_r8_macros::R8;

pub use table::chart;
pub use table::owned::Error;

/// Version of this crate.
pub const VERSION: &str = env!("CARGO_PKG_VERSION");

#[cfg(test)]
mod tests {
    #[test]
    fn version_is_the_package_version() {
        assert_eq!(super::VERSION, env!("CARGO_PKG_VERSION"));
        assert!(!super::VERSION.is_empty());
    }
}

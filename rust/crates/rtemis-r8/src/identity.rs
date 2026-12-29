//! The identity of declarations: a tagged canonical binary form of the
//! stripped IR, its SHA-256 digests, and the hashes of types, functions, and
//! traits that hosts compare and persist.
//!
//! # The form
//!
//! One walker ([`Form`]) writes each node of the typed IR in a specified,
//! tagged form; a hash is the SHA-256 of a preimage that starts with a
//! four-byte magic. Integers are little-endian. A count is a `u64`. A string
//! is its UTF-8 byte length as a `u64`, then its bytes. A flag is a `u8`, 0
//! or 1. An optional member is a `u8` 0 where it is absent, and 1 followed by
//! the member where it is present. A qualified name is the string
//! `namespace::Name`. A digest is the 32 bytes of a SHA-256.
//!
//! A double is its `f64` bits, `-0` as `+0`: a constraint of `type_double()`,
//! which the declaration checks keep finite, a literal, such as a default,
//! and a rule's constant, which [`crate::ir::Double::constant`] holds so.
//!
//! What the form leaves out, by [`Strip`]: in every form, the descriptions of
//! types, fields, variants, functions, traits, methods, parameters, and
//! required fields; extensions; a struct's `extends`; and the
//! `inherited_from` marks of fields and rules, so that a type enters as its
//! flattened declaration. [`Strip::Value`] also leaves out defaults,
//! `sensitive`, and the IDs and descriptions of rules, which have no part in a
//! value that holds every field.
//!
//! ## Types
//!
//! A struct is the tag 1, its name, its version (`u32`), its fields (a count,
//! then each), and its rules. A table is the tag 2, its name, its version,
//! the flag `open`, its columns, and its rules. An enum is the tag 3, its
//! name, its tag member (a string), its version, and its variants: each its
//! name and its kind, 0 for a unit variant, 1 for a struct variant with its
//! fields and its rules, and 2 for a newtype variant with the qualified name
//! that it wraps.
//!
//! A field is its name, its type, its default (an optional literal), the
//! flag `sensitive`, its unit (an optional string), and its policy of
//! resolution: 0 none, 1 an expression with the expression, and 2 the
//! context. A column is its field, then the flags `unique` and `required`.
//!
//! A field type is a tag and its members:
//!
//! | Tag | Type | Then |
//! |---|---|---|
//! | 1 | logical | |
//! | 2 | integer | optional `min` and `max` (`i32`), optional `values` (a count, each `i32`), the flag `whole_doubles` |
//! | 3 | position | |
//! | 4 | double | optional lower and upper bounds (the double, then the flag `exclusive`), optional `values` (a count, each double), the flag `integers` |
//! | 5 | character | the constraints of a string: an optional pattern (its text), optional `values` (a count, each string) |
//! | 6 | raw | |
//! | 7 | date | |
//! | 8 | date-time of `type_posixct()` | an optional zone, the flag `round_to_microsecond` |
//! | 9 | date-time of `type_posixct_open()` | the flag `round_to_microsecond` |
//! | 10 | civil date-time | |
//! | 11 | factor | its levels (a count, each string), the flag `ordered` |
//! | 12 | open factor | the flag `ordered` |
//! | 13 | matrix | the element type, optional `nrow` and `ncol` (`u32`) |
//! | 14 | array | the element type, optional `dim` (a count, each `u32`) |
//! | 15 | sparse matrix | the element type, optional `nrow` and `ncol` |
//! | 16 | matrix of a struct | its qualified name |
//! | 17 | table | the flag `open`, its columns, its rules |
//! | 18 | table of a struct | its qualified name |
//! | 19 | free-form value, `type_semi_structured()` | |
//! | 20 | host class | the host, the package, and the class (strings), and the class system: 0 S3, 1 S4, 2 implicit, 3 S7 |
//! | 21 | vector | the element type, optional `min_length` and `max_length` (`u64`), the flag `unique` |
//! | 22 | option | the inner type |
//! | 23 | `btree_map()` | the value type, the constraints of its keys as a string's |
//! | 24 | `index_map()` | the value type, the constraints of its keys |
//! | 25 | named type | its qualified name |
//! | 26 | `dyn()` | the trait's qualified name |
//! | 27 | `subtype()` | the qualified name |
//! | 30 | a type that admits a missing value | the type |
//!
//! A rule is its invariant, its condition `when` (an optional expression),
//! its ID, and its description (optional strings). An expression is a tag and
//! its members: 0 `null`; 1 a logical (a flag); 2 an integer (`i32`); 3 a
//! double; 4 a string; 5 an array (a count, then each item); 6 a path (a
//! count, then each name); 7 an operation, its operator's name (a string),
//! then its operands (a count, then each).
//!
//! A literal is a tag and its members: 0 null; 1 a logical (a flag); 2 an
//! integer (`i32`); 3 a double; 4 a string; 5 bytes (a count, then the
//! bytes); 6 a date (`i32` days); 7 a date-time (`i64` microseconds, then an
//! optional zone); 8 a civil date-time (`i64` microseconds); 9 an open factor
//! (its levels, then its codes, a count and each `i32`); 10 a list (a count,
//! then each item); 11 a dense matrix or array (its shape, a count and each
//! `u64`; its items; optional names of its dimensions, each a literal); 12 a
//! record and 14 a map (a count, then each member's name and literal); 13 an
//! enum's value (its variant's name, then 0 for a unit variant, 1 for a
//! struct variant, or 2 for a newtype variant, followed by its members); 15 a
//! value of a concrete type (its qualified name, then the literal). A default
//! enters as its literal, built through its field's type where the IR is
//! built.
//!
//! ## Functions and traits
//!
//! A parameter is 0 and its name where it holds nothing beyond its name and
//! its description, and otherwise 1, its name, the flag `dispatch`, an
//! optional type, an optional default (a literal), an optional default of a
//! host (its host and its text), the flag `decided_default`, an optional
//! expression `compute`, and an optional `columns_of`. A return type is 0
//! where there is none, 1 for `Self`, and 2 followed by the type. A function
//! is its name, its version (`u32`), its parameters, an optional count of positional parameters
//! (`u64`), its return type, its rules, its guarantees (a count, then each
//! as a rule), 0 for a mixed and 1 for a strict function, the flag
//! `stochastic`, and an optional `on` (a qualified name). A method is its
//! name, its parameters, an optional count of positional parameters, its
//! return type, the flags `stochastic` and `has_default_impl`, its rules, and
//! its guarantees. A trait is its name, its methods, its
//! required fields (each its name and type), its supertraits (a count, then
//! each qualified name), an optional tag member, the flag `generic`, and
//! `extra_type_params` (`u8`).
//!
//! ## Hashes
//!
//! - A type's own digest is the SHA-256 of `"R8TD"` and its declaration, or
//!   of `"R8TV"` and its declaration under [`Strip::Value`].
//! - A set of reached types is a count, then, in the order of the UTF-8 bytes
//!   of the qualified names, each qualified name followed by 0 where the
//!   lookup holds no declaration of it, and by 1 and the type's own digest
//!   where it does.
//! - The declaration hash of a type is the SHA-256 of `"R8DH"` and the set
//!   of the types that it reaches, itself included ([`declaration_hash`]);
//!   the value-declaration hash is that of `"R8VH"` and the same set under
//!   [`Strip::Value`] ([`value_declaration_hash`]).
//! - The hash of a typed function is the SHA-256 of `"R8FH"`, the function,
//!   and the set of the named types that its parameters and its return type
//!   reach ([`function_hash`]).
//! - A typed function's own digest is the SHA-256 of `"R8FD"` and the
//!   function without the descriptions of its rules and guarantees, those of
//!   the tables among its types included ([`function_own_digest`]). A named
//!   type enters as its qualified name.
//! - The digest of a method's formals is the SHA-256 of `"R8MF"`, its
//!   parameters (a count, then each: its name, an optional default as a
//!   literal, an optional default of a host, and the flag `decided_default`),
//!   and an optional count of positional parameters
//!   ([`method_formals_digest`]).
//! - The hash of a trait is the SHA-256 of `"R8TH"` and the trait
//!   ([`trait_hash`]).
//! - The digest of a workflow is the SHA-256 of `"R8WD"` and the workflow
//!   ([`workflow_digest`]), whose form [`workflow`] states. The hash of a
//!   workflow is the SHA-256 of `"R8WH"`, that digest, and the types, the
//!   functions, the generics, and the traits that it reaches, each with its
//!   own digest, which [`reached`] states ([`workflow_hash`]).
//! - A function's own digest is the SHA-256 of `"R8FD"` and the function
//!   ([`function_digest`]); a generic's is that of `"R8GD"`, its qualified name,
//!   and its method ([`generic_digest`]).
//! - The digest of a rule is the SHA-256 of `"R8RL"` and the rule, its ID
//!   and description included ([`rule_digest`]); the digest of what a rule
//!   requires is that of `"R8RQ"` and its invariant and condition alone
//!   ([`requirement_digest`]); the digest of a field type is the SHA-256 of
//!   `"R8FT"` and the type ([`type_digest`]).
//! - The key of a step that starts programs is the SHA-256 of `"R8SK"` and what the
//!   programs get, and the hash of its programs that of `"R8SP"` and their files, whose
//!   forms [`step`] states ([`step::step_key`], [`step::programs_hash`]). That of a step that
//!   calls a function of tables is the SHA-256 of `"R8SF"` and what the function gets
//!   ([`step::function_key`]).
//!
//! Two declarations whose forms are equal are equal by `==` once stripped
//! ([`same_declaration`]), and the reverse: the tests of the module check
//! both over every declaration of the corpus.

use std::collections::BTreeMap;
use std::fmt;

use sha2::{Digest as _, Sha256};

use crate::ir::{
    Bound, CharacterType, ClassSystem, ColumnDef, DoubleType, FieldDef, FieldType, FunctionDef,
    HostDefault, IntegerType, Literal, Logic, MethodDef, Param, ParamDef, Resolve, ReturnType,
    RuleDef, TraitDef, TypeDef, Typed, VariantKind, VariantValue,
};
use crate::name::QualifiedName;
use crate::rules::TypeLookup;

pub mod reached;
pub mod step;
#[cfg(test)]
mod tests;
pub mod workflow;
pub use reached::{
    Provider, Reached, ReachedKind, function_digest, generic_digest, workflow_hash,
    workflow_hash_preimage,
};
pub use workflow::{workflow_digest, workflow_preimage};

/// A SHA-256 digest, written `sha256:<hex>` at export.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct Digest(pub [u8; 32]);

impl Digest {
    /// The SHA-256 of `bytes`.
    pub fn of(bytes: &[u8]) -> Digest {
        Digest(Sha256::digest(bytes).into())
    }

    /// The 32 bytes.
    pub fn bytes(&self) -> &[u8; 32] {
        &self.0
    }

    /// The 64 lowercase hexadecimal digits of the bytes.
    pub fn hex(&self) -> String {
        hex(&self.0)
    }

    /// The digest written `sha256:<hex>`, as [`Digest`]'s `Display` writes it:
    /// `sha256:` and exactly 64 digits of `0-9` and `a-f`; `None` for another
    /// text. Each digit is read by itself, since `u8::from_str_radix` takes a
    /// leading `+`.
    pub fn parse(text: &str) -> Option<Digest> {
        let h = text.strip_prefix("sha256:")?.as_bytes();
        if h.len() != 64 {
            return None;
        }
        let digit = |c: u8| match c {
            b'0'..=b'9' => Some(c - b'0'),
            b'a'..=b'f' => Some(c - b'a' + 10),
            _ => None,
        };
        let mut out = [0u8; 32];
        for (b, [hi, lo]) in out.iter_mut().zip(h.as_chunks::<2>().0) {
            *b = digit(*hi)? << 4 | digit(*lo)?;
        }
        Some(Digest(out))
    }
}

/// The SHA-256 of bytes given in parts, such as those of a file.
#[derive(Default)]
pub struct Digester(Sha256);

impl Digester {
    /// Adds `bytes` after those given.
    pub fn update(&mut self, bytes: &[u8]) {
        self.0.update(bytes);
    }

    /// The digest of every byte given.
    pub fn finish(self) -> Digest {
        Digest(self.0.finalize().into())
    }
}

impl fmt::Display for Digest {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "sha256:{}", self.hex())
    }
}

impl fmt::Debug for Digest {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt::Display::fmt(self, f)
    }
}

impl From<Digest> for String {
    fn from(d: Digest) -> String {
        d.to_string()
    }
}

/// The lowercase hexadecimal digits of `bytes`.
pub fn hex(bytes: &[u8]) -> String {
    const DIGITS: &[u8; 16] = b"0123456789abcdef";
    let mut out = String::with_capacity(2 * bytes.len());
    for b in bytes {
        out.push(DIGITS[usize::from(b >> 4)] as char);
        out.push(DIGITS[usize::from(b & 15)] as char);
    }
    out
}

/// What a form leaves out of a declaration, beside descriptions,
/// extensions, `extends`, and the marks of inheritance, which every form
/// leaves out.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Strip {
    /// The declaration as a type's identity: its defaults, `sensitive`, and
    /// the IDs and descriptions of its rules kept.
    Declaration,
    /// What a declaration says about a value that holds every field: defaults,
    /// `sensitive`, and the IDs and descriptions of rules left out.
    Value,
}

/// The writer of the form into a preimage.
pub struct Form {
    out: Vec<u8>,
    strip: Strip,
    /// Whether [`Strip::Declaration`] keeps the descriptions of rules, which
    /// a function's own digest leaves out.
    rule_descriptions: bool,
}

impl Form {
    /// A preimage that starts with `magic`, its nodes stripped by `strip`.
    pub fn new(magic: &[u8; 4], strip: Strip) -> Form {
        let mut out = Vec::with_capacity(256);
        out.extend_from_slice(magic);
        Form {
            out,
            strip,
            rule_descriptions: true,
        }
    }

    /// The preimage.
    pub fn into_bytes(self) -> Vec<u8> {
        self.out
    }

    /// The SHA-256 of the preimage.
    pub fn digest(&self) -> Digest {
        Digest::of(&self.out)
    }

    pub(crate) fn u8(&mut self, x: u8) {
        self.out.push(x);
    }

    pub(crate) fn flag(&mut self, x: bool) {
        self.u8(u8::from(x));
    }

    pub(crate) fn u32(&mut self, x: u32) {
        self.out.extend_from_slice(&x.to_le_bytes());
    }

    fn u64(&mut self, x: u64) {
        self.out.extend_from_slice(&x.to_le_bytes());
    }

    pub(crate) fn count(&mut self, n: usize) {
        self.u64(n as u64);
    }

    pub(crate) fn i32(&mut self, x: i32) {
        self.out.extend_from_slice(&x.to_le_bytes());
    }

    fn i64(&mut self, x: i64) {
        self.out.extend_from_slice(&x.to_le_bytes());
    }

    fn bits(&mut self, bits: u64) {
        self.u64(bits);
    }

    /// A double of a constraint or of a literal: its bits, `-0` as `+0`.
    pub(crate) fn double(&mut self, x: f64) {
        self.bits(if x == 0.0 { 0 } else { x.to_bits() });
    }

    pub(crate) fn str(&mut self, s: &str) {
        self.count(s.len());
        self.out.extend_from_slice(s.as_bytes());
    }

    fn qn(&mut self, q: &QualifiedName) {
        self.str(&q.to_string());
    }

    /// The 32 bytes of `d`.
    pub fn put_digest(&mut self, d: &Digest) {
        self.out.extend_from_slice(&d.0);
    }

    pub(crate) fn option<T>(&mut self, x: Option<T>, f: impl FnOnce(&mut Self, T)) {
        match x {
            None => self.u8(0),
            Some(x) => {
                self.u8(1);
                f(self, x);
            }
        }
    }

    pub(crate) fn seq<T>(&mut self, xs: &[T], mut f: impl FnMut(&mut Self, &T)) {
        self.count(xs.len());
        for x in xs {
            f(self, x);
        }
    }

    pub(crate) fn strs<S: AsRef<str>>(&mut self, xs: &[S]) {
        self.seq(xs, |w, s| w.str(s.as_ref()));
    }

    fn keeps_values(&self) -> bool {
        self.strip == Strip::Declaration
    }

    // ------------------------------------------------------------- types

    /// A type's declaration.
    pub fn type_def(&mut self, def: &TypeDef) {
        match def {
            TypeDef::Struct(s) => {
                self.u8(1);
                self.str(s.name.as_str());
                self.u32(s.version);
                self.seq(&s.fields, Self::field);
                self.seq(&s.rules, Self::rule);
            }
            TypeDef::Table(t) => {
                self.u8(2);
                self.str(t.name.as_str());
                self.u32(t.version);
                self.flag(t.open);
                self.seq(&t.columns, Self::column);
                self.seq(&t.rules, Self::rule);
            }
            TypeDef::Enum(e) => {
                self.u8(3);
                self.str(e.name.as_str());
                self.str(e.tag.as_str());
                self.u32(e.version);
                self.seq(&e.variants, |w, v| {
                    w.str(v.name.as_str());
                    match &v.kind {
                        VariantKind::Unit => w.u8(0),
                        VariantKind::Struct { fields, rules } => {
                            w.u8(1);
                            w.seq(fields, Self::field);
                            w.seq(rules, Self::rule);
                        }
                        VariantKind::Newtype { of } => {
                            w.u8(2);
                            w.qn(of);
                        }
                    }
                });
            }
        }
    }

    fn field(&mut self, f: &FieldDef) {
        self.str(f.name.as_str());
        self.field_type(&f.ty);
        if self.keeps_values() {
            self.option(f.default.as_deref(), Self::literal);
            self.flag(f.sensitive);
        }
        self.option(f.unit.as_deref(), Self::str);
        match &f.resolve {
            None => self.u8(0),
            Some(Resolve::Computed { expr }) => {
                self.u8(1);
                self.logic(expr);
            }
            Some(Resolve::Context) => self.u8(2),
        }
    }

    fn column(&mut self, c: &ColumnDef) {
        self.field(&c.field);
        self.flag(c.unique);
        self.flag(c.required);
    }

    fn character(&mut self, c: &CharacterType) {
        self.option(c.pattern_text(), Self::str);
        self.option(c.values.as_deref(), |w, v| w.strs(v));
    }

    fn dims(&mut self, a: Option<u32>, b: Option<u32>) {
        self.option(a, Self::u32);
        self.option(b, Self::u32);
    }

    fn bound(&mut self, b: Option<Bound<f64>>) {
        self.option(b, |w, b| {
            w.double(b.value);
            w.flag(b.exclusive);
        });
    }

    /// A field type.
    pub fn field_type(&mut self, t: &FieldType) {
        match t {
            FieldType::Logical => self.u8(1),
            FieldType::Integer(IntegerType {
                min,
                max,
                values,
                whole_doubles,
            }) => {
                self.u8(2);
                self.option(*min, Self::i32);
                self.option(*max, Self::i32);
                self.option(values.as_deref(), |w, v| w.seq(v, |w, x| w.i32(*x)));
                self.flag(*whole_doubles);
            }
            FieldType::Position => self.u8(3),
            FieldType::Double(DoubleType {
                lower,
                upper,
                values,
                integers,
            }) => {
                self.u8(4);
                self.bound(*lower);
                self.bound(*upper);
                self.option(values.as_deref(), |w, v| w.seq(v, |w, x| w.double(*x)));
                self.flag(*integers);
            }
            FieldType::Character(c) => {
                self.u8(5);
                self.character(c);
            }
            FieldType::Raw => self.u8(6),
            FieldType::Date => self.u8(7),
            FieldType::Posixct {
                zone,
                round_to_microsecond,
            } => {
                self.u8(8);
                self.option(zone.as_deref(), Self::str);
                self.flag(*round_to_microsecond);
            }
            FieldType::PosixctOpen {
                round_to_microsecond,
            } => {
                self.u8(9);
                self.flag(*round_to_microsecond);
            }
            FieldType::CivilDatetime => self.u8(10),
            FieldType::Factor { levels, ordered } => {
                self.u8(11);
                self.strs(levels);
                self.flag(*ordered);
            }
            FieldType::FactorOpen { ordered } => {
                self.u8(12);
                self.flag(*ordered);
            }
            FieldType::Matrix {
                element,
                nrow,
                ncol,
            } => {
                self.u8(13);
                self.field_type(element);
                self.dims(*nrow, *ncol);
            }
            FieldType::Array { element, dim } => {
                self.u8(14);
                self.field_type(element);
                self.option(dim.as_deref(), |w, d| w.seq(d, |w, x| w.u32(*x)));
            }
            FieldType::SparseMatrix {
                element,
                nrow,
                ncol,
            } => {
                self.u8(15);
                self.field_type(element);
                self.dims(*nrow, *ncol);
            }
            FieldType::MatrixOf { of } => {
                self.u8(16);
                self.qn(of);
            }
            FieldType::Table {
                columns,
                open,
                rules,
            } => {
                self.u8(17);
                self.flag(*open);
                self.seq(columns, Self::column);
                self.seq(rules, Self::rule);
            }
            FieldType::TableOf { of } => {
                self.u8(18);
                self.qn(of);
            }
            FieldType::SemiStructured => self.u8(19),
            FieldType::File {
                format,
                secondary_files,
            } => {
                self.u8(28);
                self.u8(u8::from(format.is_some()));
                if let Some(f) = format {
                    self.str(f);
                }
                self.strs(secondary_files);
            }
            FieldType::Directory { must_contain } => {
                self.u8(29);
                self.u8(0);
                self.strs(must_contain);
            }
            FieldType::HostClass {
                host,
                package,
                class,
                system,
            } => {
                self.u8(20);
                self.str(host);
                self.str(package);
                self.str(class);
                self.u8(match system {
                    ClassSystem::S3 => 0,
                    ClassSystem::S4 => 1,
                    ClassSystem::Implicit => 2,
                    ClassSystem::S7 => 3,
                });
            }
            FieldType::Vec {
                element,
                min_length,
                max_length,
                unique,
            } => {
                self.u8(21);
                self.field_type(element);
                self.option(min_length.map(u64::from), Self::u64);
                self.option(max_length.map(u64::from), Self::u64);
                self.flag(*unique);
            }
            FieldType::Option { inner } => {
                self.u8(22);
                self.field_type(inner);
            }
            FieldType::AllowMissing { inner } => {
                self.u8(30);
                self.field_type(inner);
            }
            FieldType::BtreeMap { value, keys } => {
                self.u8(23);
                self.field_type(value);
                self.character(keys);
            }
            FieldType::IndexMap { value, keys } => {
                self.u8(24);
                self.field_type(value);
                self.character(keys);
            }
            FieldType::Named { name } => {
                self.u8(25);
                self.qn(name);
            }
            FieldType::Dyn { r#trait } => {
                self.u8(26);
                self.qn(r#trait);
            }
            FieldType::Subtype { of } => {
                self.u8(27);
                self.qn(of);
            }
        }
    }

    // ------------------------------------------------------- rules, values

    /// A rule: its invariant and condition, and, where the form keeps them,
    /// its ID and description.
    pub fn rule(&mut self, r: &RuleDef) {
        self.logic(&r.invariant);
        self.option(r.when.as_ref(), Self::logic);
        if self.keeps_values() {
            self.option(r.id.as_ref().map(|i| i.as_str()), Self::str);
            if self.rule_descriptions {
                self.option(r.description.as_deref(), Self::str);
            }
        }
    }

    /// An expression of the rule dialect.
    pub fn logic(&mut self, l: &Logic) {
        match l {
            Logic::Null => self.u8(0),
            Logic::Bool(b) => {
                self.u8(1);
                self.flag(*b);
            }
            Logic::Integer(i) => {
                self.u8(2);
                self.i32(*i);
            }
            Logic::Double(d) => {
                self.u8(3);
                self.bits(d.to_bits());
            }
            Logic::String(s) => {
                self.u8(4);
                self.str(s);
            }
            Logic::Array(a) => {
                self.u8(5);
                self.seq(a, Self::logic);
            }
            Logic::Path(p) => {
                self.u8(6);
                self.strs(p.names());
            }
            Logic::Call { op, args } => {
                self.u8(7);
                self.str(op.as_str());
                self.seq(args, Self::logic);
            }
            // The name that the user gave the element is no part of the identity.
            Logic::Closure(c) => {
                self.u8(8);
                self.logic(c.body());
            }
            Logic::Element(x) => {
                self.u8(9);
                self.u8(x.depth());
                self.strs(x.members());
            }
            Logic::Source(p) => {
                self.u8(10);
                self.strs(p.names());
            }
        }
    }

    fn members(&mut self, m: &[(Box<str>, Literal)]) {
        self.seq(m, |w, (k, x)| {
            w.str(k);
            w.literal(x);
        });
    }

    /// A literal.
    pub fn literal(&mut self, l: &Literal) {
        match l {
            Literal::Null => self.u8(0),
            Literal::Logical(b) => {
                self.u8(1);
                self.flag(*b);
            }
            Literal::Integer(x) => {
                self.u8(2);
                self.i32(*x);
            }
            Literal::Double(d) => {
                self.u8(3);
                self.double(d.get());
            }
            Literal::Character(s) => {
                self.u8(4);
                self.str(s);
            }
            Literal::Raw(b) => {
                self.u8(5);
                self.count(b.len());
                self.out.extend_from_slice(b);
            }
            Literal::Date(d) => {
                self.u8(6);
                self.i32(*d);
            }
            Literal::Datetime { micros, zone } => {
                self.u8(7);
                self.i64(*micros);
                self.option(zone.as_deref(), Self::str);
            }
            Literal::CivilDatetime(m) => {
                self.u8(8);
                self.i64(*m);
            }
            Literal::Factor { levels, codes } => {
                self.u8(9);
                self.strs(levels);
                self.seq(codes, |w, c| w.i32(*c));
            }
            Literal::List(xs) => {
                self.u8(10);
                self.seq(xs, Self::literal);
            }
            Literal::Dense {
                shape,
                data,
                dimnames,
            } => {
                self.u8(11);
                self.seq(shape, |w, x| w.u64(*x));
                self.seq(data, Self::literal);
                self.option(dimnames.as_deref(), |w, d| w.seq(d, Self::literal));
            }
            Literal::Record(m) => {
                self.u8(12);
                self.members(m);
            }
            Literal::Variant { name, value } => {
                self.u8(13);
                self.str(name);
                match value {
                    VariantValue::Unit => self.u8(0),
                    VariantValue::Struct(m) => {
                        self.u8(1);
                        self.members(m);
                    }
                    VariantValue::Newtype(m) => {
                        self.u8(2);
                        self.members(m);
                    }
                }
            }
            Literal::Map(m) => {
                self.u8(14);
                self.members(m);
            }
            Literal::Concrete { ty, value } => {
                self.u8(15);
                self.qn(ty);
                self.literal(value);
            }
        }
    }

    // --------------------------------------------------- functions, traits

    fn param(&mut self, p: &ParamDef) {
        let full = match p {
            ParamDef::Name(n) => return self.name_param(n),
            ParamDef::Full(full) => full,
        };
        let Param {
            name,
            dispatch,
            ty,
            default,
            host_default,
            decided_default,
            compute,
            description: _,
            columns_of,
        } = full;
        if !dispatch
            && ty.is_none()
            && default.is_none()
            && host_default.is_none()
            && !decided_default
            && compute.is_none()
            && columns_of.is_none()
        {
            return self.name_param(name);
        }
        self.u8(1);
        self.str(name);
        self.flag(*dispatch);
        self.option(ty.as_ref(), Self::field_type);
        self.option(default.as_deref(), Self::literal);
        self.option(host_default.as_ref(), Self::host_default);
        self.flag(*decided_default);
        self.option(compute.as_ref(), Self::logic);
        self.option(columns_of.as_deref(), Self::str);
    }

    /// A parameter as the formals of a generic hold it: its name and default.
    fn formal(&mut self, p: &ParamDef) {
        let (default, host, decided) = match p {
            ParamDef::Name(_) => (None, None, false),
            ParamDef::Full(p) => (
                p.default.as_deref(),
                p.host_default.as_ref(),
                p.decided_default,
            ),
        };
        self.str(p.name());
        self.option(default, Self::literal);
        self.option(host, Self::host_default);
        self.flag(decided);
    }

    fn host_default(&mut self, h: &HostDefault) {
        self.str(&h.host);
        self.str(&h.text);
    }

    fn name_param(&mut self, name: &str) {
        self.u8(0);
        self.str(name);
    }

    fn return_type(&mut self, r: Option<&ReturnType>) {
        match r {
            None => self.u8(0),
            Some(ReturnType::SelfType(_)) => self.u8(1),
            Some(ReturnType::Type(t)) => {
                self.u8(2);
                self.field_type(t);
            }
        }
    }

    /// A typed function's declaration.
    pub fn function(&mut self, f: &FunctionDef) {
        self.str(f.name.as_str());
        self.u32(f.version);
        self.seq(&f.params, Self::param);
        self.option(f.positional, |w, k| w.count(k));
        self.return_type(f.return_type.as_ref());
        self.seq(&f.rules, Self::rule);
        self.seq(&f.ensures, Self::rule);
        self.u8(match f.typed {
            Typed::Mixed => 0,
            Typed::Strict => 1,
        });
        self.flag(f.stochastic);
        self.option(f.on.as_ref(), Self::qn);
    }

    fn method(&mut self, m: &MethodDef) {
        self.str(m.name.as_str());
        self.seq(&m.params, Self::param);
        self.option(m.positional, |w, k| w.count(k));
        self.return_type(m.return_type.as_ref());
        self.flag(m.stochastic);
        self.flag(m.has_default_impl);
        self.seq(&m.rules, Self::rule);
        self.seq(&m.ensures, Self::rule);
    }

    /// A trait's declaration.
    pub fn trait_def(&mut self, t: &TraitDef) {
        self.str(t.name.as_str());
        self.seq(&t.methods, Self::method);
        self.seq(&t.required_fields, |w, f| {
            w.str(f.name.as_str());
            w.field_type(&f.ty);
        });
        self.seq(&t.supertraits, Self::qn);
        self.option(t.tag.as_ref().map(|t| t.as_str()), Self::str);
        self.flag(t.generic);
        self.u8(t.extra_type_params);
    }

    /// A set of reached types, each with its own digest under this form's
    /// strip, or absent.
    fn reached(&mut self, set: &BTreeMap<String, Option<Digest>>) {
        self.count(set.len());
        for (name, d) in set {
            self.str(name);
            self.option(d.as_ref(), Self::put_digest);
        }
    }
}

// ------------------------------------------------------------------ hashes

/// The preimage of a type's own digest under `strip`.
pub fn own_preimage(def: &TypeDef, strip: Strip) -> Vec<u8> {
    let mut w = Form::new(own_magic(strip), strip);
    w.type_def(def);
    w.into_bytes()
}

/// A type's own digest under `strip`: the SHA-256 of its declaration's
/// form, named types as their qualified names.
pub fn own_digest(def: &TypeDef, strip: Strip) -> Digest {
    let mut w = Form::new(own_magic(strip), strip);
    w.type_def(def);
    w.digest()
}

fn own_magic(strip: Strip) -> &'static [u8; 4] {
    match strip {
        Strip::Declaration => b"R8TD",
        Strip::Value => b"R8TV",
    }
}

/// The types that `roots` reach through fields, variants, and type
/// arguments, `roots` included, each with its own digest under `strip`, by
/// qualified name; `None` for a name outside the lookup.
fn reached_set(
    roots: &[&QualifiedName],
    lookup: &dyn TypeLookup,
    strip: Strip,
) -> BTreeMap<String, Option<Digest>> {
    let mut seen = BTreeMap::new();
    for ty in roots {
        walk(ty, lookup, &mut |q, def| {
            let key = q.to_string();
            if seen.contains_key(&key) {
                return false;
            }
            seen.insert(key, def.map(|d| own_digest(d, strip)));
            true
        });
    }
    seen
}

/// The preimage of the declaration hash of `ty` under `strip`.
pub fn declaration_preimage(ty: &QualifiedName, lookup: &dyn TypeLookup, strip: Strip) -> Vec<u8> {
    let magic = match strip {
        Strip::Declaration => b"R8DH",
        Strip::Value => b"R8VH",
    };
    let mut w = Form::new(magic, strip);
    w.reached(&reached_set(&[ty], lookup, strip));
    w.into_bytes()
}

/// The declaration hash of a type: the SHA-256 of `"R8DH"` and the set of
/// the types that it reaches, itself included, each with its own digest.
pub fn declaration_hash(ty: &QualifiedName, lookup: &dyn TypeLookup) -> Digest {
    Digest::of(&declaration_preimage(ty, lookup, Strip::Declaration))
}

/// The hash of what a declaration says about a value: the declaration hash
/// under [`Strip::Value`], with the magic `"R8VH"`.
pub fn value_declaration_hash(ty: &QualifiedName, lookup: &dyn TypeLookup) -> Digest {
    Digest::of(&declaration_preimage(ty, lookup, Strip::Value))
}

/// The preimage of a typed function's hash.
pub fn function_preimage(def: &FunctionDef, lookup: &dyn TypeLookup) -> Vec<u8> {
    let mut names = Vec::new();
    for p in &def.params {
        if let Some(ty) = p.ty() {
            ty.collect_named_types(false, &mut names);
        }
    }
    if let Some(ReturnType::Type(t)) = &def.return_type {
        t.collect_named_types(false, &mut names);
    }
    let mut w = Form::new(b"R8FH", Strip::Declaration);
    w.function(def);
    w.reached(&reached_set(&names, lookup, Strip::Declaration));
    w.into_bytes()
}

/// The hash of a typed function's declaration: the SHA-256 of `"R8FH"`, the
/// function, and the set of the named types that its parameters and return
/// type reach.
pub fn function_hash(def: &FunctionDef, lookup: &dyn TypeLookup) -> Digest {
    Digest::of(&function_preimage(def, lookup))
}

/// A typed function's own digest: the SHA-256 of `"R8FD"` and what a call of
/// the function reads of its declaration. It covers the function's name and
/// version; its parameters in order, each with its name, type, default,
/// `compute`, and `columns_of`; the count of its positional parameters; its
/// return type; its rules and guarantees with their IDs; and `typed`,
/// `stochastic`, and `on`. It leaves out every description, and a named type
/// enters as its qualified name, so a new declaration of that type keeps the
/// digest.
///
/// A host writes the digest into the function that it makes and compares it at
/// each call with that of the registered declaration. An installed package
/// keeps its functions while R8 changes under it, so the form of this digest
/// is the same in every patch version of one minor version.
pub fn function_own_digest(def: &FunctionDef) -> Digest {
    let mut w = Form::new(b"R8FD", Strip::Declaration);
    w.rule_descriptions = false;
    w.function(def);
    w.digest()
}

/// The digest of what the generic of a method holds of its declaration: the
/// SHA-256 of `"R8MF"` and the parameters in order, each with its name and
/// its default (a literal, a host's text, or the default that the method
/// decides), and the count of its positional parameters. The generic takes
/// everything else from the registry at each call, such as the types, the
/// rules, and the impl, so a declaration that changes those alone keeps the
/// digest.
///
/// A host compares it as [`function_own_digest`] states, and its form is the
/// same in every patch version of one minor version.
pub fn method_formals_digest(def: &MethodDef) -> Digest {
    let mut w = Form::new(b"R8MF", Strip::Declaration);
    w.seq(&def.params, Form::formal);
    w.option(def.positional, |w, k| w.count(k));
    w.digest()
}

/// The preimage of a trait's hash.
pub fn trait_preimage(def: &TraitDef) -> Vec<u8> {
    let mut w = Form::new(b"R8TH", Strip::Declaration);
    w.trait_def(def);
    w.into_bytes()
}

/// The hash of a trait's declaration: the SHA-256 of `"R8TH"` and the trait.
pub fn trait_hash(def: &TraitDef) -> Digest {
    Digest::of(&trait_preimage(def))
}

/// The digest of a rule, its identity in a table's rules: the SHA-256 of
/// `"R8RL"` and the rule, its ID and description included.
pub fn rule_digest(r: &RuleDef) -> Digest {
    let mut w = Form::new(b"R8RL", Strip::Declaration);
    w.rule(r);
    w.digest()
}

/// The digest of what a rule requires: the SHA-256 of `"R8RQ"` and its
/// invariant and condition, without its ID and description.
pub fn requirement_digest(r: &RuleDef) -> Digest {
    let mut w = Form::new(b"R8RQ", Strip::Value);
    w.rule(r);
    w.digest()
}

/// The digest of a field type: the SHA-256 of `"R8FT"` and the type.
pub fn type_digest(t: &FieldType) -> Digest {
    let mut w = Form::new(b"R8FT", Strip::Declaration);
    w.field_type(t);
    w.digest()
}

/// Visits `ty` and the named types that its fields reach: `visit` receives
/// each name with its declaration, `None` for a name outside the lookup, and
/// returns whether to go on to the types that the declaration reaches.
pub(crate) fn walk(
    ty: &QualifiedName,
    lookup: &dyn TypeLookup,
    visit: &mut dyn FnMut(&QualifiedName, Option<&TypeDef>) -> bool,
) {
    let def = lookup.find(ty);
    if !visit(ty, def) {
        return;
    }
    let Some(def) = def else { return };
    let mut names = Vec::new();
    match def {
        TypeDef::Struct(s) => s
            .fields
            .iter()
            .for_each(|f| f.ty.collect_named_types(false, &mut names)),
        TypeDef::Enum(e) => {
            for v in &e.variants {
                match &v.kind {
                    VariantKind::Unit => {}
                    VariantKind::Struct { fields, .. } => fields
                        .iter()
                        .for_each(|f| f.ty.collect_named_types(false, &mut names)),
                    VariantKind::Newtype { of } => names.push(of),
                }
            }
        }
        TypeDef::Table(_) => {}
    }
    for n in names {
        walk(n, lookup, visit);
    }
}

/// The types whose values a value of one type may hold ([`reach()`]).
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Reach {
    /// The types that the declaration names, the type itself included.
    pub types: std::collections::BTreeSet<QualifiedName>,
    /// Whether a field may hold a value of a type that the declaration does
    /// not name ([`FieldType::may_hold_unnamed()`]).
    pub unnamed: bool,
}

/// `(ty, declarations) -> Reach`: the types whose values a value of `ty` may
/// hold, by which a host finds the codecs that a value of `ty` depends on.
/// The set of [`declaration_hash()`] is `types` alone, since a declaration
/// does not depend on the types that implement a trait or extend a struct.
pub fn reach(ty: &QualifiedName, lookup: &dyn TypeLookup) -> Reach {
    let mut found = Reach {
        types: Default::default(),
        unnamed: false,
    };
    walk(ty, lookup, &mut |q, def| {
        if !found.types.insert(q.clone()) {
            return false;
        }
        let unnamed = |fields: &[FieldDef]| fields.iter().any(|f| f.ty.may_hold_unnamed());
        found.unnamed |= match def {
            Some(TypeDef::Struct(s)) => unnamed(&s.fields),
            Some(TypeDef::Enum(e)) => e
                .variants
                .iter()
                .any(|v| matches!(&v.kind, VariantKind::Struct { fields, .. } if unnamed(fields))),
            Some(TypeDef::Table(_)) | None => false,
        };
        true
    });
    found
}

// -------------------------------------------------------------- comparison

/// Whether two declarations of a type are the same: equal by `==` once each
/// is stripped as its form strips it ([`Strip::Declaration`]). The types
/// that they reach are not compared.
pub fn same_declaration(a: &TypeDef, b: &TypeDef) -> bool {
    a == b || stripped(a) == stripped(b)
}

/// The declaration as its form under [`Strip::Declaration`] reads it:
/// descriptions emptied, extensions, `extends`, and the marks of inheritance
/// removed, and the sign of each zero of a default cleared, at every depth.
pub(crate) fn stripped(def: &TypeDef) -> TypeDef {
    cleared(def, true)
}

/// Whether two declarations of a type are equal by `==` once the sign of
/// each zero of a default is cleared, at every depth: the relation under
/// which a default of `-0` and one of `0` are one declaration, as
/// [`same_declaration`] holds them, with descriptions, extensions, and the
/// marks of inheritance compared.
pub fn equal_declaration(a: &TypeDef, b: &TypeDef) -> bool {
    a == b || cleared(a, false) == cleared(b, false)
}

/// The declaration with the sign of each zero of a default cleared, at every
/// depth, and with `strip`, as its form under [`Strip::Declaration`] reads it
/// ([`stripped`]).
fn cleared(def: &TypeDef, strip: bool) -> TypeDef {
    fn ty(t: &mut FieldType, strip: bool) {
        match t {
            FieldType::Table { columns, rules, .. } => {
                columns.iter_mut().for_each(|c| field(&mut c.field, strip));
                rules.iter_mut().for_each(|r| rule(r, strip));
            }
            FieldType::Option { inner } | FieldType::AllowMissing { inner } => ty(inner, strip),
            FieldType::Matrix { element, .. }
            | FieldType::Array { element, .. }
            | FieldType::SparseMatrix { element, .. }
            | FieldType::Vec { element, .. } => ty(element, strip),
            FieldType::BtreeMap { value, .. } | FieldType::IndexMap { value, .. } => {
                ty(value, strip)
            }
            _ => {}
        }
    }
    fn field(f: &mut FieldDef, strip: bool) {
        if strip {
            f.description = Box::default();
            f.extensions = None;
            f.inherited_from = None;
        }
        if let Some(d) = f.default.as_deref_mut() {
            d.clear_zero_signs();
        }
        ty(&mut f.ty, strip);
    }
    fn rule(r: &mut RuleDef, strip: bool) {
        if strip {
            r.inherited_from = None;
        }
    }
    let mut def = def.clone();
    match &mut def {
        TypeDef::Struct(s) => {
            if strip {
                s.description.clear();
                s.extensions.clear();
                s.extends = None;
            }
            s.fields.iter_mut().for_each(|f| field(f, strip));
            s.rules.iter_mut().for_each(|r| rule(r, strip));
        }
        TypeDef::Enum(e) => {
            if strip {
                e.description.clear();
                e.extensions.clear();
            }
            for v in &mut e.variants {
                if strip {
                    v.description.clear();
                }
                if let VariantKind::Struct { fields, rules } = &mut v.kind {
                    fields.iter_mut().for_each(|f| field(f, strip));
                    rules.iter_mut().for_each(|r| rule(r, strip));
                }
            }
        }
        TypeDef::Table(t) => {
            let t = std::sync::Arc::make_mut(t);
            if strip {
                t.description.clear();
                t.extensions.clear();
            }
            t.columns
                .iter_mut()
                .for_each(|c| field(&mut c.field, strip));
            t.rules.iter_mut().for_each(|r| rule(r, strip));
        }
    }
    def
}

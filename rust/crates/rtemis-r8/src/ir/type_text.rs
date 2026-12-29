//! The text of a type in r8: `double(min = 0.0)`, `Array<double, 2>(dim = [_, 3])`,
//! `BTreeMap<string, Array<integer>>`, `optional(Array<double>)`.
//!
//! [`parse()`] reads a text into a [`FieldType`], [`read()`] a type that a
//! grammar of statements has parsed ([`rtemis_r8_parser::Tokens::type_expression`]),
//! and [`print()`] writes the text of a type, which reads back to the same type.
//! A type of one value is lowercase, and one that is made of other types begins
//! with a capital. `<>` holds what a type is made of, and `()` its limits, by the
//! names that the IR gives them; `allow_missing = true` admits missing values.
//!
//! `categorical` and `ordinal` without `levels` admit any levels. The number of
//! dimensions of an array stands after its element, one where it is absent, and
//! `_` in `dim` is any size; the IR holds the sizes of three or more dimensions
//! together, so that each is stated.
//!
//! A type whose text is not settled is refused by the reader, and has no text:
//! a date-time, `raw`, a position, a semi-structured value, a sparse matrix, a
//! table, a matrix or a table of a struct's columns, a class of a host, an
//! implementor of a trait, and a subtype.

use rtemis_r8_parser::{LimitValue, ParsedLimit, ParsedType, ParsedTypeKind, SourceSpan};

use super::build::{self, BuildError};
use super::files::{self, FileFault};
use super::types::{CharacterType, FieldType};
use crate::diagnostic::messages::build::{Described, refusal};
use crate::diagnostic::{Diagnostic, Object, Received};
use crate::name::{QualifiedName, nearest};
use crate::problem::{Neutral, Syntax};
use crate::rules::fault::{Fault, Part, Phrase, Shape, code, must, phrase};
use crate::rules::{ExprPlace, ParseFault};

/// The qualified name of a declared type from its name in the text, `Patient` or
/// `trial::Patient`; `None` where no such type is declared.
pub type DeclaredTypes<'a> = &'a dyn Fn(&str) -> Option<QualifiedName>;

/// The names of r8's types.
pub const NAMES: [&str; 13] = [
    "logical",
    "integer",
    "double",
    "string",
    "date",
    "categorical",
    "ordinal",
    "Array",
    "BTreeMap",
    "IndexMap",
    "File",
    "Directory",
    "optional",
];

/// The names of types in other languages, in lowercase, with r8's.
const FOREIGN: [(&str, &str); 24] = [
    ("bool", "logical"),
    ("boolean", "logical"),
    ("int", "integer"),
    ("int32", "integer"),
    ("i32", "integer"),
    ("float", "double"),
    ("float64", "double"),
    ("f64", "double"),
    ("numeric", "double"),
    ("number", "double"),
    ("str", "string"),
    ("character", "string"),
    ("text", "string"),
    ("factor", "categorical"),
    ("category", "categorical"),
    ("vec", "Array<double>"),
    ("vector", "Array<double>"),
    ("list", "Array<double>"),
    ("matrix", "Array<double, 2>"),
    ("dict", "IndexMap<string, double>"),
    ("hashmap", "IndexMap<string, double>"),
    ("map", "IndexMap<string, double>"),
    ("option", "optional(Array<double>)"),
    ("path", "File"),
];

/// The names of other languages and of R8's functions for a date-time.
const DATE_TIMES: [&str; 7] = [
    "datetime",
    "timestamp",
    "instant",
    "posixct",
    "posixct_open",
    "civil_datetime",
    "time",
];

/// The names by which other languages and R call a table, in lowercase. A type in r8's text
/// describes no table.
const TABLES: [&str; 6] = [
    "table",
    "raven",
    "dataframe",
    "data_frame",
    "tibble",
    "type_table",
];

/// The refusal of the text of a type.
#[derive(Debug, Clone, PartialEq)]
pub enum TypeFault {
    /// The form of the text, a name, or a limit that the type lacks.
    Text(Box<ParseFault>),
    /// A limit that the type's constructor refuses.
    Limit {
        /// The refusal of the constructor.
        error: Box<BuildError>,
        /// What the text gives for the limit.
        received: Object,
        /// The place of the limit, or of the type.
        at: SourceSpan,
    },
}

impl TypeFault {
    /// The code, an entry of the catalog.
    pub fn code(&self) -> &'static str {
        match self {
            TypeFault::Text(f) => f.code,
            TypeFault::Limit { error, .. } => error.code(),
        }
    }

    /// The place in the text.
    pub fn at(&self) -> SourceSpan {
        match self {
            TypeFault::Text(f) => f.at,
            TypeFault::Limit { at, .. } => *at,
        }
    }

    /// The record of a constructor's refusal in the syntax `s`; `None` for a
    /// fault of the text, which a host words with its line.
    pub fn record(&self, s: &dyn Syntax) -> Option<Diagnostic> {
        match self {
            TypeFault::Text(_) => None,
            TypeFault::Limit {
                error, received, ..
            } => Some(refusal(error, "", &Given(*received), s)),
        }
    }

    /// The first sentence of the refusal in the syntax `s`.
    pub fn sentence(&self, s: &dyn Syntax) -> String {
        match (self, self.record(s)) {
            (TypeFault::Text(f), _) => f.fault.sentence(s),
            (_, d) => d.map(|d| d.headline).unwrap_or_default(),
        }
    }
}

impl std::fmt::Display for TypeFault {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(&self.sentence(&Neutral))
    }
}

impl std::error::Error for TypeFault {}

impl From<Box<ParseFault>> for TypeFault {
    fn from(f: Box<ParseFault>) -> TypeFault {
        TypeFault::Text(f)
    }
}

/// The value that the text gives for a limit, as a message describes it.
struct Given(Object);

impl Described for Given {
    fn received(&self, _name: &str) -> Received {
        Received::of(self.0)
    }
}

type Read<T> = Result<T, TypeFault>;

/// `(text, declared types) -> type`: the type that `text` states, or its first
/// refusal.
pub fn parse(text: &str, declared: DeclaredTypes<'_>) -> Read<FieldType> {
    let ty = rtemis_r8_parser::parse_type(text).map_err(|e| refused(&e))?;
    read(&ty, declared)
}

/// The worded refusal `e` of the form of a type, also within a statement.
pub fn refused(e: &rtemis_r8_parser::ParseError) -> TypeFault {
    use rtemis_r8_parser::ParseErrorKind as K;
    if matches!(e.kind(), K::RecursionLimitExceeded) {
        let levels = Part::Count(crate::validate::MAX_NESTING as usize, "level", "levels");
        let fault = must("a type", "must nest", phrase!["at most ", levels]);
        return text_fault(e.kind().code(), e.span(), fault);
    }
    ParseFault::of(e, ExprPlace::Calculation).into()
}

/// `(form, declared types) -> type`: the type of the form `ty`, or its first
/// refusal.
pub fn read(ty: &ParsedType, declared: DeclaredTypes<'_>) -> Read<FieldType> {
    let (name, name_span, members, n_dims, limits) = match &ty.kind {
        ParsedTypeKind::Optional(inner) => return optional(inner, declared),
        ParsedTypeKind::Table { .. } => return Err(unknown("Table", ty.span)),
        ParsedTypeKind::Named {
            namespace: Some(namespace),
            name,
            name_span,
            ..
        } => {
            return match declared(&format!("{namespace}::{name}")) {
                Some(q) => declared_type(ty, q),
                None => Err(unknown(&format!("{namespace}::{name}"), *name_span)),
            };
        }
        ParsedTypeKind::Named {
            name,
            name_span,
            members,
            n_dims,
            limits,
            ..
        } => (&**name, *name_span, &members[..], *n_dims, &limits[..]),
    };
    let limits = |allowed: &'static [&'static str]| Limits::new(ty, name, limits, allowed);
    let one_value = || no_members(ty, name);
    match name {
        "logical" => {
            one_value()?;
            limits(&["allow_missing"])?.atomic(Ok(build::logical()))
        }
        "date" => {
            one_value()?;
            limits(&["allow_missing"])?.atomic(Ok(FieldType::Date))
        }
        "integer" => {
            one_value()?;
            let l = limits(&["min", "max", "values", "whole_doubles", "allow_missing"])?;
            let values = l.numbers("values")?;
            l.atomic(build::integer(
                l.number("min")?,
                l.number("max")?,
                values.as_deref(),
                l.flag("whole_doubles")?,
            ))
        }
        "double" => {
            one_value()?;
            let l = limits(&[
                "min",
                "max",
                "exclusive_min",
                "exclusive_max",
                "values",
                "integers",
                "allow_missing",
            ])?;
            let values = l.numbers("values")?;
            l.atomic(build::double(build::DoubleSpec {
                min: l.number("min")?,
                max: l.number("max")?,
                exclusive_min: l.number("exclusive_min")?,
                exclusive_max: l.number("exclusive_max")?,
                values: values.as_deref(),
                integers: l.flag("integers")?,
            }))
        }
        "string" => {
            one_value()?;
            let l = limits(&["pattern", "values", "allow_missing"])?;
            l.atomic(build::character(l.string("pattern")?, l.strings("values")?))
        }
        "categorical" | "ordinal" => {
            one_value()?;
            let l = limits(&["levels", "allow_missing"])?;
            let is_ordered = name == "ordinal";
            l.atomic(match l.strings("levels")? {
                Some(levels) => build::factor(levels, is_ordered, false),
                None => Ok(build::factor_open(is_ordered, false)),
            })
        }
        "File" => {
            one_value()?;
            let l = limits(&["format", files::SECONDARY_FILES])?;
            let beside = l.strings(files::SECONDARY_FILES)?.unwrap_or_default();
            l.built(build::file(l.string("format")?, beside))
        }
        "Directory" => {
            one_value()?;
            let l = limits(&[files::MUST_CONTAIN])?;
            let held = l.strings(files::MUST_CONTAIN)?.unwrap_or_default();
            l.built(build::directory(held))
        }
        "BTreeMap" | "IndexMap" => {
            let example = match name {
                "BTreeMap" => "BTreeMap<string, double>",
                _ => "IndexMap<string, double>",
            };
            let wrong = || {
                let holds = phrase![
                    code("string"),
                    " and the type of its values inside ",
                    code("<>")
                ];
                members_fault(ty, name, holds, example)
            };
            let ([key, value], None) = (members, n_dims) else {
                return Err(wrong());
            };
            limits(&[])?;
            let key = read(key, declared)?;
            if !matches!(key, FieldType::Character(_)) {
                return Err(wrong());
            }
            let value = read(value, declared)?;
            let made = match name {
                "BTreeMap" => build::btree_map(value, Some(key)),
                _ => build::index_map(value, Some(key)),
            };
            made.map_err(|e| limit_fault(e, Object::FieldType, ty.span))
        }
        "Array" => {
            let [element] = members else {
                let holds = phrase!["the type of its elements inside ", code("<>")];
                return Err(members_fault(ty, name, holds, "Array<double>"));
            };
            let element = read(element, declared)?;
            let n = n_dims.map_or(1, |(n, _)| n);
            if let Some((n, at)) = n_dims.filter(|(n, _)| *n < 1) {
                let fault = Fault::wrong(
                    Shape::Form,
                    "the number of dimensions of an array",
                    "must be",
                    "1 or more",
                );
                let found = Part::Integer(n.into());
                return Err(text_fault("type_members_invalid", at, fault.found(found)));
            }
            if n == 1 {
                let l = limits(&["length", "min_length", "max_length", "unique"])?;
                return array(&l, element);
            }
            dimensions(&limits(&["dim"])?, element, n as usize)
        }
        _ => match declared(name) {
            Some(q) => declared_type(ty, q),
            None => Err(unknown(name, name_span)),
        },
    }
}

/// The type `optional(inner)`. The option of a type of one value is that type
/// with its missing value in the IR, so that `optional()` refuses it.
fn optional(inner: &ParsedType, declared: DeclaredTypes<'_>) -> Read<FieldType> {
    let ty = read(inner, declared)?;
    if let Err(e) = build::check_option(&ty) {
        let written = build::with_missing(ty.split_missing().0.clone(), true);
        let mut fault = Fault::wrong(
            Shape::Form,
            code("optional()"),
            "must hold",
            phrase![
                "a type such as ",
                code("Array<double>"),
                " or a declared type"
            ],
        );
        if let Some(t) = print(&ty) {
            fault = fault.found(code(&t));
        }
        if let Some(t) = print(&written) {
            fault = fault.hint(phrase![
                "to admit a missing value, write ",
                code(&t),
                " without ",
                code("optional()")
            ]);
        }
        return Err(text_fault(e.code(), inner.span, fault));
    }
    build::option(ty).map_err(|e| limit_fault(e, Object::FieldType, inner.span))
}

/// The type of the declaration `q`, which takes no members and no limits: its
/// declaration states them.
fn declared_type(ty: &ParsedType, q: QualifiedName) -> Read<FieldType> {
    let name = q.name.to_string();
    no_members(ty, &name)?;
    if let ParsedTypeKind::Named { limits, .. } = &ty.kind {
        Limits::new(ty, &name, limits, &[])?;
    }
    Ok(build::named_type(q))
}

/// An array of one dimension.
fn array(l: &Limits<'_>, element: FieldType) -> Read<FieldType> {
    let length = l.number("length")?;
    if length.is_some()
        && let Some(other) = l.get("min_length").or(l.get("max_length"))
    {
        let fault = must(
            code("length"),
            "must stand",
            phrase!["without ", code("min_length"), " and ", code("max_length")],
        )
        .hint(phrase![
            "write ",
            code("length"),
            " for an exact number of elements, or the others for a range"
        ]);
        return Err(text_fault("type_limit_invalid", other.name_span, fault));
    }
    if let Some(n) = length {
        l.built(build::count(n, "length"))?;
    }
    let min = length.or(l.number("min_length")?);
    let max = length.or(l.number("max_length")?);
    l.built(build::vec(element, min, max, l.flag("unique")?))
}

/// An array of at least two dimensions, `n`.
fn dimensions(l: &Limits<'_>, element: FieldType, n: usize) -> Read<FieldType> {
    let sizes = l.sizes("dim")?;
    let wrong = |at, expected: Phrase, example| {
        let fault = must(code("dim"), "must state", expected);
        let example = phrase!["write it as in ", code(example)];
        text_fault("type_limit_invalid", at, fault.hint(example))
    };
    let at = l.get("dim").map_or(l.ty.span, |l| l.value_span);
    if let Some(d) = &sizes
        && d.len() != n
    {
        let count = Part::Count(n, "size", "sizes");
        let fault = Fault::wrong(
            Shape::Form,
            code("dim"),
            "must state",
            phrase![count, ", one for each dimension"],
        );
        return Err(text_fault(
            "type_limit_invalid",
            at,
            fault.found(Part::Integer(d.len() as i128)),
        ));
    }
    if n == 2 {
        let (nrow, ncol) = sizes.map_or((None, None), |d| (d[0], d[1]));
        return l.built(build::matrix(element, nrow, ncol));
    }
    let sizes: Option<Vec<f64>> = sizes.and_then(|d| d.into_iter().collect());
    let Some(sizes) = sizes else {
        let expected = "the size of each dimension of an array of three or more";
        let example = "Array<double, 3>(dim = [2, 3, 4])";
        return Err(wrong(at, expected.into(), example));
    };
    l.built(build::array(element, Some(&sizes)))
}

/// The limits that a type states, each one that the type takes and each once.
struct Limits<'t> {
    ty: &'t ParsedType,
    given: &'t [ParsedLimit],
}

impl<'t> Limits<'t> {
    fn new(
        ty: &'t ParsedType,
        name: &str,
        given: &'t [ParsedLimit],
        allowed: &'static [&'static str],
    ) -> Read<Limits<'t>> {
        for (i, l) in given.iter().enumerate() {
            let at = l.name_span;
            if !allowed.contains(&&*l.name) {
                let Some((last, others)) = allowed.split_last() else {
                    let fault = must(
                        code(name),
                        "must have",
                        phrase!["no limits in ", code("()")],
                    );
                    return Err(text_fault("type_limit_unknown", at, fault));
                };
                // The words of other languages for the missing value.
                let near = match &*l.name {
                    "na" | "nullable" | "missing" => {
                        Some("allow_missing").filter(|m| allowed.contains(m))
                    }
                    n => nearest(n, allowed.iter().copied()),
                };
                let mut listed: Vec<Part> = others.iter().map(|n| Part::Token(n)).collect();
                listed.push(Part::Token(last));
                let expected = match listed.len() {
                    1 => phrase![Part::Token(last)],
                    _ => phrase![Part::Series(listed, "or")],
                };
                let subject = phrase!["a limit of ", code(name)];
                let fault = Fault::wrong(Shape::Form, subject, "must be", expected)
                    .found(Part::Name(l.name.to_string()))
                    .hint_of(near.map(|n| phrase!["write ", Part::Token(n)]));
                return Err(text_fault("type_limit_unknown", at, fault));
            }
            if given[..i].iter().any(|e| e.name == l.name) {
                let fault = must(code(&l.name), "must be written", "once in a type")
                    .hint("keep one of the two");
                return Err(text_fault("type_limit_invalid", at, fault));
            }
        }
        Ok(Limits { ty, given })
    }

    fn get(&self, name: &str) -> Option<&'t ParsedLimit> {
        self.given.iter().find(|l| *l.name == *name)
    }

    /// The limit `name` by `read`, which gives `None` for a value of another
    /// kind, refused with `error`.
    fn value<T>(
        &self,
        name: &'static str,
        error: fn(String) -> BuildError,
        read: impl Fn(&'t LimitValue) -> Option<T>,
    ) -> Read<Option<T>> {
        let Some(l) = self.get(name) else {
            return Ok(None);
        };
        let wrong = || limit_fault(error(name.to_string()), object(&l.value), l.value_span);
        read(&l.value).map(Some).ok_or_else(wrong)
    }

    fn number(&self, name: &'static str) -> Read<Option<f64>> {
        self.value(name, |arg| BuildError::NotOneNumber { arg }, number)
    }

    fn numbers(&self, name: &'static str) -> Read<Option<Vec<f64>>> {
        let error = |arg| BuildError::NotFinite { arg };
        self.value(name, error, |v| items(v, number))
    }

    fn flag(&self, name: &'static str) -> Read<bool> {
        let error = |arg| BuildError::NotFlag { arg };
        let flag = self.value(name, error, |v| match v {
            LimitValue::Logical(b) => Some(*b),
            _ => None,
        });
        flag.map(Option::unwrap_or_default)
    }

    fn string(&self, name: &'static str) -> Read<Option<&'t str>> {
        self.value(name, |arg| BuildError::NotOneString { arg }, string)
    }

    fn strings(&self, name: &'static str) -> Read<Option<Vec<String>>> {
        let error = |arg| BuildError::NotStrings { arg };
        self.value(name, error, |v| items(v, |v| string(v).map(str::to_string)))
    }

    /// The sizes of dimensions, `None` for `_`.
    fn sizes(&self, name: &'static str) -> Read<Option<Vec<Option<f64>>>> {
        let size = |v: &LimitValue| match v {
            LimitValue::AnySize => Some(None),
            v => number(v)
                .filter(|x| build::count(*x, "dim").is_ok())
                .map(Some),
        };
        let error = |arg| BuildError::NotCount { arg };
        self.value(name, error, |v| items(v, size))
    }

    /// What a constructor made, or its refusal at the limit that it names, or at
    /// the type where it names none.
    fn built<T>(&self, made: Result<T, BuildError>) -> Read<T> {
        made.map_err(|e| {
            let named = match &e {
                BuildError::Pattern { .. } => Some("pattern"),
                BuildError::LevelsEmpty | BuildError::LevelDuplicate { .. } => Some("levels"),
                BuildError::FileType(f) => Some(match f {
                    FileFault::Format { .. } => "format",
                    FileFault::Ending { .. } => files::SECONDARY_FILES,
                    FileFault::Path { .. } => files::MUST_CONTAIN,
                    FileFault::Repeated { argument, .. } | FileFault::Unordered { argument } => {
                        argument
                    }
                }),
                e => e.argument(),
            };
            match named.and_then(|n| self.get(n)) {
                Some(l) => limit_fault(e, object(&l.value), l.value_span),
                None => limit_fault(e, Object::Value, self.ty.span),
            }
        })
    }

    /// The type of one value that a constructor made, with its missing value
    /// where the text states it.
    fn atomic(&self, made: Result<FieldType, BuildError>) -> Read<FieldType> {
        Ok(build::with_missing(
            self.built(made)?,
            self.flag("allow_missing")?,
        ))
    }
}

/// The items of a list, and one value as a list of one.
fn items<'t, T>(v: &'t LimitValue, read: impl Fn(&'t LimitValue) -> Option<T>) -> Option<Vec<T>> {
    match v {
        LimitValue::List(items) => items.iter().map(|(v, _)| read(v)).collect(),
        v => read(v).map(|v| vec![v]),
    }
}

fn number(v: &LimitValue) -> Option<f64> {
    match v {
        LimitValue::Integer(i) => Some(f64::from(*i)),
        LimitValue::Double(x) => Some(*x),
        _ => None,
    }
}

fn string(v: &LimitValue) -> Option<&str> {
    match v {
        LimitValue::String(s) => Some(s),
        _ => None,
    }
}

fn object(v: &LimitValue) -> Object {
    match v {
        LimitValue::Logical(_) => Object::Logical,
        LimitValue::Integer(_) | LimitValue::Double(_) => Object::Number,
        LimitValue::String(_) => Object::Text,
        LimitValue::AnySize => Object::Other,
        LimitValue::List(_) => Object::List,
    }
}

fn limit_fault(error: BuildError, received: Object, at: SourceSpan) -> TypeFault {
    TypeFault::Limit {
        error: Box::new(error),
        received,
        at,
    }
}

fn text_fault(code: &'static str, at: SourceSpan, fault: Fault) -> TypeFault {
    let fault = Box::new(fault);
    TypeFault::Text(Box::new(ParseFault { code, at, fault }))
}

/// The refusal of a type whose `<>` holds other than `holds`, with `example`.
fn members_fault(ty: &ParsedType, name: &str, holds: Phrase, example: &'static str) -> TypeFault {
    let fault = must(code(name), "must have", holds);
    let fault = fault.hint(phrase!["write it as in ", code(example)]);
    text_fault("type_members_invalid", ty.span, fault)
}

/// Refuses `<>` after the name of a type that is made of no other.
fn no_members(ty: &ParsedType, name: &str) -> Read<()> {
    match &ty.kind {
        ParsedTypeKind::Named { members, .. } if !members.is_empty() => {
            let fault = must(
                code(name),
                "must have",
                phrase!["no other type in ", code("<>")],
            );
            let fault = fault.hint(phrase!["write ", code(name)]);
            Err(text_fault("type_members_invalid", ty.span, fault))
        }
        _ => Ok(()),
    }
}

/// The refusal of the name `name`, which is no type.
fn unknown(name: &str, at: SourceSpan) -> TypeFault {
    let lower = name.to_ascii_lowercase();
    let must_be = |found: Part, hint: Phrase| {
        let expected = "one of r8's types or a declared one";
        let fault = Fault::wrong(Shape::Form, "a type", "must be", expected);
        text_fault("type_unknown", at, fault.found(found).hint(hint))
    };
    if DATE_TIMES.contains(&&*lower) {
        let hint = phrase![
            "write ",
            code("string"),
            ", and read the text with ",
            code("parse_instant(x)")
        ];
        return must_be(Part::Words("a date with a time"), hint);
    }
    if TABLES.contains(&&*lower) {
        let hint = phrase![
            "write ",
            code("File"),
            " for a file that holds the table, and read it in a step with ",
            code("read_table()")
        ];
        return must_be(Part::Words("a table"), hint);
    }
    let foreign = FOREIGN.iter().find(|(n, _)| *n == lower).map(|(_, r8)| *r8);
    let hint = match foreign.or_else(|| nearest(name, NAMES)) {
        Some(n) => phrase!["write ", code(n)],
        None => phrase![
            "write a type such as ",
            code("double"),
            ", ",
            code("string"),
            ", or ",
            code("Array<double>"),
            ", or declare the type"
        ],
    };
    must_be(Part::Name(name.to_string()), hint)
}

/// `type -> text`: the text of the type `ty` in r8, which [`parse()`] reads back
/// to the same type; `None` where the type or a part of it has no text.
pub fn print(ty: &FieldType) -> Option<String> {
    let (present, missing) = ty.split_missing();
    let mut limits = Printed::default();
    let name = match present {
        FieldType::Logical => "logical".to_string(),
        FieldType::Date => "date".to_string(),
        FieldType::Integer(t) => {
            limits.add("min", t.min.map(integer));
            limits.add("max", t.max.map(integer));
            let values = t.values.as_deref();
            limits.add(
                "values",
                values.map(|v| list(v.iter().map(|x| integer(*x)))),
            );
            limits.flag("whole_doubles", t.whole_doubles);
            "integer".to_string()
        }
        FieldType::Double(t) => {
            limits.add("min", t.min().map(double));
            limits.add("max", t.max().map(double));
            limits.add("exclusive_min", t.exclusive_min().map(double));
            limits.add("exclusive_max", t.exclusive_max().map(double));
            let values = t.values.as_deref();
            limits.add("values", values.map(|v| list(v.iter().map(|x| double(*x)))));
            limits.flag("integers", t.integers);
            "double".to_string()
        }
        FieldType::Character(t) => {
            limits.of_string(t);
            "string".to_string()
        }
        FieldType::Factor {
            levels, ordered, ..
        } => {
            limits.add("levels", Some(strings(levels)));
            factor(*ordered)
        }
        FieldType::FactorOpen { ordered, .. } => factor(*ordered),
        FieldType::File {
            format,
            secondary_files,
        } => {
            limits.add("format", format.as_deref().map(quoted));
            limits.add_strings(files::SECONDARY_FILES, secondary_files);
            "File".to_string()
        }
        FieldType::Directory { must_contain } => {
            limits.add_strings(files::MUST_CONTAIN, must_contain);
            "Directory".to_string()
        }
        FieldType::Vec {
            element,
            min_length,
            max_length,
            unique,
        } => {
            match (min_length, max_length) {
                (Some(a), Some(b)) if a == b => limits.add("length", Some(a.to_string())),
                (a, b) => {
                    limits.add("min_length", a.map(|n| n.to_string()));
                    limits.add("max_length", b.map(|n| n.to_string()));
                }
            }
            limits.flag("unique", *unique);
            format!("Array<{}>", print(element)?)
        }
        FieldType::Matrix {
            element,
            nrow,
            ncol,
        } => {
            if nrow.is_some() || ncol.is_some() {
                let size = |n: &Option<u32>| n.map_or("_".to_string(), |n| n.to_string());
                limits.add("dim", Some(list([size(nrow), size(ncol)].into_iter())));
            }
            format!("Array<{}, 2>", print(element)?)
        }
        FieldType::Array {
            element,
            dim: Some(dim),
        } if dim.len() > 2 => {
            limits.add("dim", Some(list(dim.iter().map(u32::to_string))));
            format!("Array<{}, {}>", print(element)?, dim.len())
        }
        FieldType::BtreeMap { value, keys } => map("BTreeMap", value, keys)?,
        FieldType::IndexMap { value, keys } => map("IndexMap", value, keys)?,
        FieldType::Option { inner } | FieldType::AllowMissing { inner } => {
            return Some(format!("optional({})", print(inner)?));
        }
        FieldType::Named { name } => name.to_string(),
        FieldType::Raw
        | FieldType::Position
        | FieldType::Posixct { .. }
        | FieldType::PosixctOpen { .. }
        | FieldType::CivilDatetime
        | FieldType::Array { .. }
        | FieldType::SparseMatrix { .. }
        | FieldType::MatrixOf { .. }
        | FieldType::Table { .. }
        | FieldType::TableOf { .. }
        | FieldType::SemiStructured
        | FieldType::HostClass { .. }
        | FieldType::Dyn { .. }
        | FieldType::Subtype { .. } => return None,
    };
    limits.flag("allow_missing", missing);
    Some(limits.after(name))
}

/// The word of r8's text for the base type `base` of a column
/// ([`crate::metadata::ColumnKind::BASE_TYPES`]): `string` for `character`.
pub fn base_type_word(base: &str) -> &str {
    let found = BASE_TYPES.iter().find(|(b, _)| *b == base);
    found.map_or(base, |(_, word)| word)
}

/// The base type of a column that `word` names in r8's text, or, as the error, the word
/// for the base type that `word` is.
pub(crate) fn base_type_of(word: &str) -> Result<&str, &'static str> {
    match BASE_TYPES.iter().find(|(b, w)| *b == word || *w == word) {
        Some((base, w)) if *w == word => Ok(base),
        Some((_, w)) => Err(w),
        None => Ok(word),
    }
}

/// The base types of columns whose word in r8's text is another.
const BASE_TYPES: [(&str, &str); 2] = [("character", "string"), ("factor", "categorical")];

/// The limits of a type as its text writes them, in order.
#[derive(Default)]
struct Printed(Vec<String>);

impl Printed {
    fn add(&mut self, name: &str, value: Option<String>) {
        self.0.extend(value.map(|v| format!("{name} = {v}")));
    }

    fn flag(&mut self, name: &str, value: bool) {
        self.add(name, value.then(|| "true".to_string()));
    }

    fn add_strings(&mut self, name: &str, items: &[Box<str>]) {
        self.add(name, (!items.is_empty()).then(|| strings(items)));
    }

    fn of_string(&mut self, t: &CharacterType) {
        self.add("pattern", t.pattern_text().map(quoted));
        self.add("values", t.values.as_deref().map(strings));
    }

    fn after(self, name: String) -> String {
        match self.0.is_empty() {
            true => name,
            false => format!("{name}({})", self.0.join(", ")),
        }
    }
}

fn map(name: &str, value: &FieldType, keys: &CharacterType) -> Option<String> {
    let mut limits = Printed::default();
    limits.of_string(keys);
    let key = limits.after("string".to_string());
    Some(format!("{name}<{key}, {}>", print(value)?))
}

/// The word of a factor type: `ordinal` where it is ordered.
pub(crate) fn factor(is_ordered: bool) -> String {
    let name = if is_ordered { "ordinal" } else { "categorical" };
    name.to_string()
}

fn integer(x: i32) -> String {
    Syntax::integer(&Neutral, x)
}

fn double(x: f64) -> String {
    Neutral.double(x)
}

fn quoted(s: &str) -> String {
    Syntax::string(&Neutral, s)
}

fn strings(items: &[Box<str>]) -> String {
    list(items.iter().map(|s| quoted(s)))
}

fn list(items: impl Iterator<Item = String>) -> String {
    format!("[{}]", items.collect::<Vec<_>>().join(", "))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::identity::type_digest;
    use crate::problem::R8Syntax;
    use serde_json::{Value, json};
    use std::path::Path;

    fn none(_: &str) -> Option<QualifiedName> {
        None
    }

    fn read_json(p: &Path) -> Value {
        let text = std::fs::read_to_string(p).unwrap_or_else(|e| panic!("{}: {e}", p.display()));
        serde_json::from_str(&text).unwrap_or_else(|e| panic!("{}: {e}", p.display()))
    }

    /// The cases of `conformance/type_text/`: a text reads to the case's type,
    /// whose text is the case's and reads back, or is refused with the case's
    /// code at its bytes.
    #[test]
    fn the_corpus_reads_and_writes_types() {
        let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../../../conformance");
        let hosts = read_json(&root.join("hosts.json"));
        let runner = &hosts["hosts"]["rust"]["runners"]["rtemis-r8-types"];
        assert_eq!(runner["path"], "rust/crates/rtemis-r8/src/ir/type_text.rs");
        assert_eq!(runner["runs"], json!(["type_text"]));
        let suite = read_json(&root.join("type_text/types.json"));
        let mut failures = Vec::new();
        let mut report = Vec::new();
        for case in suite["cases"].as_array().expect("cases") {
            let text = case["input"]["text"].as_str().expect("`input.text`");
            let declared = |n: &str| {
                let q = case["input"]["declared"][n].as_str()?;
                Some(QualifiedName::parse(q).expect("a qualified name"))
            };
            // A qualified name reads back wherever its type is declared.
            let again = |n: &str| QualifiedName::parse(n).ok();
            let expect = &case["expect"];
            let got = match parse(text, &declared) {
                Ok(ty) => {
                    let written = print(&ty);
                    let back = written.as_deref().map(|t| parse(t, &again));
                    assert_eq!(back, Some(Ok(ty.clone())), "{text}");
                    let want = serde_json::from_value(expect["type"].clone()).ok();
                    match want == Some(ty.clone()) {
                        true => json!({"type": expect["type"], "text": written}),
                        false => json!({"type": ty, "text": written}),
                    }
                }
                Err(e) => json!({"code": e.code(), "at": [e.at().start, e.at().end]}),
            };
            let mut line = json!({"suite": "type_text/types.json", "id": case["id"], "op": "type_text", "status": "passed"});
            if got != *expect {
                line["status"] = json!("failed");
                line["reason"] = json!(format!("gives {got}"));
                failures.push(format!("{text}: gives {got}, expected {expect}"));
            }
            report.push(line.to_string());
        }
        let out = root.join("../target/conformance/rtemis-r8-types");
        std::fs::create_dir_all(&out).expect("the report's directory");
        std::fs::write(out.join("report.jsonl"), report.join("\n") + "\n").expect("the report");
        assert!(failures.is_empty(), "{failures:#?}");
    }

    /// Types as the constructors of R build them, at least one of each kind that
    /// has a text.
    fn constructed() -> Vec<FieldType> {
        let double = |spec| build::double(spec).unwrap();
        let texts = |t: &[&str]| t.iter().map(|s| s.to_string()).collect::<Vec<_>>();
        let limited = double(build::DoubleSpec {
            exclusive_min: Some(-0.1),
            max: Some(1e300),
            values: Some(&[0.1, 5e-324]),
            integers: true,
            ..Default::default()
        });
        let strings = build::character(Some("^\"\\s$"), Some(texts(&["\n", "é"]))).unwrap();
        let integers = build::integer(Some(-3.0), Some(9.0), Some(&[1.0]), true).unwrap();
        let atomic = [
            build::logical(),
            FieldType::Date,
            integers,
            double(Default::default()),
            limited,
            strings.clone(),
            build::factor(texts(&["b", "a"]), false, false).unwrap(),
            build::factor(texts(&["b", "a"]), true, false).unwrap(),
            build::factor_open(false, false),
            build::factor_open(true, false),
        ];
        let mut all = vec![
            build::file(None, vec![]).unwrap(),
            build::file(Some("bam"), texts(&[".bai", "^.dict"])).unwrap(),
            build::directory(texts(&["a/b"])).unwrap(),
            build::named_type(QualifiedName::parse("ns::Type").unwrap()),
        ];
        for t in atomic {
            all.push(build::with_missing(t.clone(), true));
            all.push(t);
        }
        for t in all.clone() {
            all.extend([
                build::vec(t.clone(), None, Some(2.0), true).unwrap(),
                build::vec(t.clone(), Some(2.0), Some(2.0), false).unwrap(),
                build::matrix(t.clone(), Some(0.0), None).unwrap(),
                build::array(t.clone(), Some(&[1.0, 2.0, 3.0])).unwrap(),
                build::btree_map(t.clone(), None).unwrap(),
                build::index_map(t.clone(), Some(strings.clone())).unwrap(),
                build::option(build::vec(t, None, None, false).unwrap()).unwrap(),
            ]);
        }
        all
    }

    /// The text of a type that a constructor built reads to an equal type, with
    /// the digest that a declaration of it holds.
    #[test]
    fn the_text_of_a_constructed_type_reads_back_to_its_digest() {
        let all = constructed();
        assert!(all.len() > 150, "{}", all.len());
        for ty in all {
            let text = print(&ty).unwrap_or_else(|| panic!("no text of {ty:?}"));
            let read = parse(&text, &|n| QualifiedName::parse(n).ok());
            let read = read.unwrap_or_else(|e| panic!("{text}: {e}"));
            assert_eq!(read, ty, "{text}");
            assert_eq!(type_digest(&read), type_digest(&ty), "{text}");
        }
    }

    /// Every name of a type that r8 prints is a type of its text: the notation in a
    /// message reads back to the same type, and the header of a column to the same type
    /// without its limits.
    #[test]
    fn a_type_that_r8_prints_reads_back() {
        let read = |text: &str| {
            let read = parse(text, &|n| QualifiedName::parse(n).ok());
            read.unwrap_or_else(|e| panic!("{text}: {e}"))
        };
        for ty in constructed() {
            let printed = crate::ir::notation::notation(&ty, &R8Syntax);
            assert_eq!(read(printed.trim_matches('`')), ty, "{printed}");
            let header = crate::layout::short_type(&ty, None, &R8Syntax);
            let name = header.split(" (").next().unwrap_or_default();
            // The sizes of three dimensions are no part of a name.
            if name.contains(", 3>") {
                continue;
            }
            assert_eq!(
                crate::layout::short_type(&read(name), None, &R8Syntax)
                    .split(" (")
                    .next(),
                Some(name)
            );
        }
        // The levels and the values beyond the first are counted.
        let levels = ["a", "b", "c", "d", "e", "f"].map(String::from).to_vec();
        let many = build::with_missing(build::factor(levels, true, false).unwrap(), true);
        assert_eq!(
            crate::ir::notation::notation(&many, &R8Syntax),
            "ordinal(allow_missing = true) of 6 levels"
        );
    }

    /// The base types of columns in `each()` and those of the text are the same words.
    #[test]
    fn a_base_type_is_a_word_of_the_text() {
        for base in crate::metadata::ColumnKind::BASE_TYPES {
            let word = base_type_word(base);
            assert_eq!(base_type_of(word), Ok(base));
            let is_date_time = matches!(base, "posixct" | "civil_datetime");
            assert_eq!(parse(word, &none).is_ok(), !is_date_time, "{word}");
        }
        assert_eq!(base_type_of("character"), Err("string"));
        assert_eq!(base_type_of("factor"), Err("categorical"));
    }

    /// A type whose text is not settled has none, also inside another type.
    #[test]
    fn a_type_without_a_text_is_not_written() {
        for ty in [
            json!({"kind": "raw"}),
            json!({"kind": "position"}),
            json!({"kind": "posixct", "zone": "UTC"}),
            json!({"kind": "posixct_open"}),
            json!({"kind": "civil_datetime"}),
            json!({"kind": "semi_structured"}),
            json!({"kind": "sparse_matrix", "element": {"kind": "double"}}),
            json!({"kind": "array", "element": {"kind": "double"}}),
            json!({"kind": "array", "element": {"kind": "double"}, "dim": [2, 3]}),
            json!({"kind": "matrix_of", "of": "ns::T"}),
            json!({"kind": "table_of", "of": "ns::T"}),
            json!({"kind": "dyn", "trait": "ns::T"}),
            json!({"kind": "subtype", "of": "ns::T"}),
        ] {
            let t: FieldType = serde_json::from_value(ty.clone()).unwrap();
            assert_eq!(print(&t), None, "{ty}");
            let inside = build::vec(t, None, None, false).unwrap();
            assert_eq!(print(&inside), None, "{ty}");
        }
    }

    #[test]
    fn a_refusal_states_the_requirement_and_what_to_write() {
        for (text, sentence) in [
            (
                "list",
                "a type must be one of r8's types or a declared one, not `list`; \
                 write `Array<double>`",
            ),
            (
                "Foo",
                "a type must be one of r8's types or a declared one, not `Foo`; write \
                 a type such as `double`, `string`, or `Array<double>`, or declare \
                 the type",
            ),
            (
                "timestamp",
                "a type must be one of r8's types or a declared one, not a date with \
                 a time; write `string`, and read the text with `parse_instant(x)`",
            ),
            (
                "DataFrame",
                "a type must be one of r8's types or a declared one, not a table; write \
                 `File` for a file that holds the table, and read it in a step with \
                 `read_table()`",
            ),
            (
                "Array",
                "`Array` must have the type of its elements inside `<>`; write it as \
                 in `Array<double>`",
            ),
            (
                "double<integer>",
                "`double` must have no other type in `<>`; write `double`",
            ),
            (
                "double(na = true)",
                "a limit of `double` must be `min`, `max`, `exclusive_min`, \
                 `exclusive_max`, `values`, `integers`, or `allow_missing`, \
                 not `na`; write `allow_missing`",
            ),
            (
                "File(size = 3)",
                "a limit of `File` must be `format` or `secondary_files`, not `size`",
            ),
            (
                "double(min = 1, min = 2)",
                "`min` must be written once in a type; keep one of the two",
            ),
            (
                "Array<double>(length = 2, max_length = 3)",
                "`length` must stand without `min_length` and `max_length`; write \
                 `length` for an exact number of elements, or the others for a range",
            ),
            (
                "Array<double, 3>(dim = [2, 3])",
                "`dim` must state 3 sizes, one for each dimension, not 2",
            ),
            (
                "Array<double, 3>",
                "`dim` must state the size of each dimension of an array of three or \
                 more; write it as in `Array<double, 3>(dim = [2, 3, 4])`",
            ),
            (
                "Array<double, 0>",
                "the number of dimensions of an array must be 1 or more, not 0",
            ),
            (
                "optional(double(min = 0.0))",
                "`optional()` must hold a type such as `Array<double>` or a declared \
                 type, not `double(min = 0.0)`; to admit a missing value, write \
                 `double(min = 0.0, allow_missing = true)` without `optional()`",
            ),
            (
                "double(min = \"a\")",
                "`min` must be one finite number, not a string.",
            ),
            (
                "string(pattern = \"(\")",
                "`pattern` is not a regular expression.",
            ),
            (
                "File(format = \".bam\")",
                "`format` must be \"bam\", the name of this format in r8, not \".bam\".",
            ),
            (
                "double(min 1)",
                "a type must go on with `=` and the value of the limit, not a number",
            ),
            (
                "double(min = x)",
                "a type must go on with a number, a string, `true`, `false`, or a \
                 list of them, not `x`",
            ),
            (
                "Array<",
                "a type must go on with the name of a type, such as `double` or \
                 `Array<double>`, not the end of the text",
            ),
            (
                "double double",
                "the text must end after the type, not go on with `double`",
            ),
        ] {
            let e = parse(text, &none).expect_err(text);
            assert_eq!(e.sentence(&R8Syntax), sentence, "{text}");
        }
        let deep = format!("{}double{}", "Array<".repeat(200), ">".repeat(200));
        let e = parse(&deep, &none).unwrap_err();
        assert_eq!(e.code(), "too_deep");
        assert_eq!(e.sentence(&R8Syntax), "a type must nest at most 100 levels");
    }
}

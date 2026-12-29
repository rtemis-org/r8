//! The notation of a field type: one line of text that a host's printed
//! signatures and documentation show, such as `integer [0, Inf)` or
//! `optional vector of double`. A type that admits a missing value ends in `or`
//! and the host's word for it ([`Syntax::missing_value()`]), before the first
//! clause after a comma: `date-time in UTC or NA, rounded to the microsecond`.
//! `optional` is an option of a whole object, whose absence is the host's null.
//! The names of types, classes, and patterns are in backticks, which a host
//! writes as code or as a link.

use super::decl::ColumnDef;
use super::type_text::print;
use super::types::{CharacterType, DoubleType, FieldType, IntegerType};
use crate::metadata::{ColumnKind, is_default};
use crate::problem::{LISTED, Syntax, column_levels, hides_content, number_text};

/// The notation of `t` in the words of the host whose syntax is `s`.
///
/// Bounds are an interval, closed `[` or open `(` at each end; allowed values
/// are a set, of which the first [`LISTED`] are listed.
pub fn notation(t: &FieldType, s: &dyn Syntax) -> String {
    written(t, false, s)
}

/// The notation of `t`, with the number of the levels of a factor in their
/// place where `withheld`. The type of an element or of a table's column is
/// written whole.
fn written(t: &FieldType, withheld: bool, s: &dyn Syntax) -> String {
    if s.has_type_text()
        && !matches!(t, FieldType::Named { .. })
        && let Some(text) = type_text(t, withheld)
    {
        return text;
    }
    let (present, missing) = t.split_missing();
    if missing {
        return atom(&present, Some(s.missing_value()), withheld);
    }
    match t {
        FieldType::Raw => "raw".into(),
        FieldType::Position => "position".into(),
        FieldType::Matrix {
            element,
            nrow,
            ncol,
        } => matrix("matrix", element, *nrow, *ncol, s),
        FieldType::SparseMatrix {
            element,
            nrow,
            ncol,
        } => matrix("sparse matrix", element, *nrow, *ncol, s),
        FieldType::Array { element, dim } => {
            let extents = dim.as_ref().map_or_else(String::new, |d| {
                let d: Vec<String> = d.iter().map(u32::to_string).collect();
                format!("{} ", d.join(" x "))
            });
            format!("{extents}array of {}", item(element, s))
        }
        FieldType::MatrixOf { of } => format!("matrix with the columns of `{of}`"),
        FieldType::TableOf { of } => format!("table with the columns of `{of}`"),
        FieldType::Table { columns, open, .. } => table(columns, *open, s),
        FieldType::SemiStructured => "semi-structured".into(),
        FieldType::File {
            format,
            secondary_files,
        } => {
            let format = (format.as_ref()).map_or_else(String::new, |f| format!("{f} "));
            let with = match secondary_files.is_empty() {
                true => String::new(),
                false => format!(" with{}", string_set(secondary_files)),
            };
            format!("{format}file{with}")
        }
        FieldType::Directory { must_contain } if must_contain.is_empty() => "directory".into(),
        FieldType::Directory { must_contain } => {
            format!("directory with{}", string_set(must_contain))
        }
        FieldType::HostClass { class, .. } => format!("object of class `{class}`"),
        FieldType::Vec {
            element,
            min_length,
            max_length,
            unique,
        } => {
            let length = match (min_length, max_length) {
                (Some(a), Some(b)) if a == b => format!(", length {a}"),
                (Some(a), Some(b)) => format!(", length {a} to {b}"),
                (Some(a), None) => format!(", length {a} or more"),
                (None, Some(b)) => format!(", length {b} or less"),
                (None, None) => String::new(),
            };
            let distinct = if *unique { ", distinct" } else { "" };
            format!("{}{length}{distinct}", s.vector_of(&item(element, s)))
        }
        FieldType::Option { inner } => format!("optional {}", written(inner, withheld, s)),
        FieldType::BtreeMap { value, keys } => map("map", value, keys, s),
        FieldType::IndexMap { value, keys } => map("ordered map", value, keys, s),
        FieldType::Named { name } => format!("`{name}`"),
        FieldType::Dyn { r#trait } => format!("implementor of `{trait}`"),
        FieldType::Subtype { of } => format!("subtype of `{of}`"),
        FieldType::Logical
        | FieldType::Integer(_)
        | FieldType::Double(_)
        | FieldType::Character(_)
        | FieldType::Date
        | FieldType::Posixct { .. }
        | FieldType::PosixctOpen { .. }
        | FieldType::CivilDatetime
        | FieldType::Factor { .. }
        | FieldType::FactorOpen { .. } => atom(t, None, withheld),
    }
}

/// `(&FieldType, bool, &dyn Syntax) -> String`: the notation of the type of a
/// column in a message of a table, with the number of a factor's levels, `factor
/// of 2 levels`, where the column is `sensitive` or `s` hides values.
pub fn column_notation(t: &FieldType, sensitive: bool, s: &dyn Syntax) -> String {
    written(t, sensitive || hides_content(s), s)
}

/// The notation of the type `t` that the cells of a value have where no
/// declaration states it, those of a column or of a constant: `double`, `factor
/// {"a", "b"}`. Every such cell can be missing, and every such
/// double can be infinite or NaN, which the notation leaves out; the notation
/// of a declared type ([`notation()`]) states them.
pub fn held_notation(t: &FieldType, s: &dyn Syntax) -> String {
    match t {
        t if ColumnKind::of(t) == Some(ColumnKind::Double) && is_default(t) => "double".into(),
        t => notation(&t.split_missing().0, s),
    }
}

/// The notation of a list whose values have the types of the notations `kinds`:
/// `list of integer and character`. Each kind has the word of one value.
pub fn list_notation(kinds: &[String]) -> String {
    format!("list of {}", crate::problem::series(kinds, "and"))
}

/// The text of `t` in r8, with the number of the levels of a factor, `categorical of 2
/// levels`, where they are `withheld`, and with that of more levels or values than
/// [`LISTED`]; `None` for a type that has no text.
fn type_text(t: &FieldType, withheld: bool) -> Option<String> {
    let mut open = t.clone();
    let inner = match &mut open {
        FieldType::Option { inner } => &mut **inner,
        t => t,
    };
    let is_long = |n: usize| n > LISTED;
    let (n, one, many) = match inner {
        FieldType::Factor {
            levels,
            ordered,
            missing,
        } if withheld || is_long(levels.len()) => {
            let (n, ordered, missing) = (levels.len(), *ordered, *missing);
            *inner = FieldType::FactorOpen { ordered, missing };
            (n, "level", "levels")
        }
        FieldType::Character(c) if c.values.as_ref().is_some_and(|v| is_long(v.len())) => {
            (c.values.take()?.len(), "value", "values")
        }
        FieldType::Integer(i) if i.values.as_ref().is_some_and(|v| is_long(v.len())) => {
            (i.values.take()?.len(), "value", "values")
        }
        FieldType::Double(d) if d.values.as_ref().is_some_and(|v| is_long(v.len())) => {
            (d.values.take()?.len(), "value", "values")
        }
        _ => return print(t),
    };
    let count = crate::message::pluralize(n as u64, one, many);
    Some(format!("{} of {count}", print(&open)?))
}

/// The notation of `t` as the element of a vector, a matrix, an array, or a
/// map, in parentheses where it admits a missing value.
fn item(t: &FieldType, s: &dyn Syntax) -> String {
    if t.admits_missing() && !s.has_type_text() {
        format!("({})", notation(t, s))
    } else {
        notation(t, s)
    }
}

/// The notation of the atomic type or the factor type `t`, which admits the
/// missing value `missing`: the type with its constraints, the missing value,
/// and its clauses. A factor whose levels are `withheld` has their
/// number, `factor of 2 levels`.
fn atom(t: &FieldType, missing: Option<&str>, withheld: bool) -> String {
    let mut clauses = "";
    let mut out = match t {
        FieldType::Logical => "logical".into(),
        FieldType::Integer(i) => {
            if i.whole_doubles {
                clauses = ", whole doubles admitted";
            }
            integer(i)
        }
        FieldType::Double(d) => {
            if d.integers {
                clauses = ", integers admitted";
            }
            double(d)
        }
        FieldType::Character(c) => format!("character{}", strings(c)),
        FieldType::Date => "date".into(),
        FieldType::Posixct {
            zone,
            round_to_microsecond,
        } => {
            clauses = match (zone, round_to_microsecond) {
                (None, false) => ", zone unset",
                (None, true) => ", zone unset, rounded to the microsecond",
                (Some(_), false) => "",
                (Some(_), true) => ", rounded to the microsecond",
            };
            zone.as_ref()
                .map_or_else(|| "date-time".into(), |z| format!("date-time in {z}"))
        }
        FieldType::PosixctOpen {
            round_to_microsecond,
        } => {
            if *round_to_microsecond {
                clauses = ", rounded to the microsecond";
            }
            "date-time in any zone".into()
        }
        FieldType::CivilDatetime => "civil date-time".into(),
        FieldType::Factor {
            levels, ordered, ..
        } if withheld => format!("{} of {}", factor(*ordered), column_levels(levels, true)),
        FieldType::Factor {
            levels, ordered, ..
        } => format!("{}{}", factor(*ordered), string_set(levels)),
        FieldType::FactorOpen { ordered, .. } => format!("{} of any levels", factor(*ordered)),
        // `split_missing()` and `notation()` give an atomic type or a factor.
        _ => return String::new(),
    };
    if let Some(missing) = missing {
        out.push_str(&format!(" or {missing}"));
    }
    out.push_str(clauses);
    out
}

fn factor(ordered: bool) -> &'static str {
    if ordered { "ordered factor" } else { "factor" }
}

/// An interval with the ends `lower` and `upper`, each its text and whether
/// it is excluded.
fn interval(
    lower: Option<(String, bool)>,
    upper: Option<(String, bool)>,
    infinite: bool,
) -> String {
    // An end without a bound admits every number of the type, and the infinity
    // where the type holds it, as a double's does.
    let open = if infinite { ('[', ']') } else { ('(', ')') };
    let (a, a_open) = match lower {
        Some((t, excluded)) => (t, if excluded { '(' } else { '[' }),
        None => ("-Inf".into(), open.0),
    };
    let (b, b_open) = match upper {
        Some((t, excluded)) => (t, if excluded { ')' } else { ']' }),
        None => ("Inf".into(), open.1),
    };
    format!(" {a_open}{a}, {b}{b_open}")
}

/// The items of a set, the first [`LISTED`] of them.
fn set(items: impl ExactSizeIterator<Item = String>) -> String {
    let total = items.len();
    let mut shown: Vec<String> = items.take(LISTED).collect();
    if total > shown.len() {
        shown.push(crate::problem::more(total - shown.len()));
    }
    format!(" {{{}}}", shown.join(", "))
}

fn string_set(values: &[Box<str>]) -> String {
    set(values.iter().map(|v| format!("{v:?}")))
}

fn integer(t: &IntegerType) -> String {
    let mut out = String::from("integer");
    if t.min.is_some() || t.max.is_some() {
        out.push_str(&interval(
            t.min.map(|v| (v.to_string(), false)),
            t.max.map(|v| (v.to_string(), false)),
            false,
        ));
    }
    if let Some(v) = &t.values {
        out.push_str(&set(v.iter().map(i32::to_string)));
    }
    out
}

fn double(t: &DoubleType) -> String {
    let mut out = String::from("double");
    let bounded = t.lower.is_some() || t.upper.is_some();
    if bounded {
        out.push_str(&interval(
            t.lower.map(|b| (number_text(b.value), b.exclusive)),
            t.upper.map(|b| (number_text(b.value), b.exclusive)),
            true,
        ));
    }
    if let Some(v) = &t.values {
        out.push_str(&set(v.iter().map(|x| number_text(*x))));
    }
    out
}

/// The constraints of a string: its values and its pattern.
fn strings(t: &CharacterType) -> String {
    let mut out = t
        .values
        .as_ref()
        .map_or_else(String::new, |v| string_set(v));
    if let Some(p) = &t.pattern {
        out.push_str(&format!(" matching `{p}`"));
    }
    out
}

fn matrix(
    what: &str,
    element: &FieldType,
    nrow: Option<u32>,
    ncol: Option<u32>,
    s: &dyn Syntax,
) -> String {
    let of = item(element, s);
    let count = |n: u32, one: &str| format!("{n} {one}{}", if n == 1 { "" } else { "s" });
    match (nrow, ncol) {
        (Some(r), Some(c)) => format!("{r} x {c} {what} of {of}"),
        (Some(r), None) => format!("{what} of {of} with {}", count(r, "row")),
        (None, Some(c)) => format!("{what} of {of} with {}", count(c, "column")),
        (None, None) => format!("{what} of {of}"),
    }
}

fn table(columns: &[ColumnDef], open: bool, s: &dyn Syntax) -> String {
    let what = if open { "open table" } else { "table" };
    if columns.is_empty() {
        return what.into();
    }
    let items: Vec<String> = columns
        .iter()
        .map(|c| format!("{} ({})", c.field.name, notation(&c.field.ty, s)))
        .collect();
    let word = if items.len() == 1 {
        "column"
    } else {
        "columns"
    };
    format!("{what} with the {word} {}", items.join(", "))
}

fn map(what: &str, value: &FieldType, keys: &CharacterType, s: &dyn Syntax) -> String {
    let k = strings(keys);
    let keys = if k.is_empty() {
        String::new()
    } else {
        format!(" with keys{k}")
    };
    format!("{what} of {}{keys}", item(value, s))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::problem::{Neutral, RSyntax};
    use serde_json::json;

    #[test]
    fn notations() {
        let cases = [
            (json!({"kind": "logical"}), "logical"),
            (json!({"kind": "integer"}), "integer"),
            (json!({"kind": "integer", "min": 0}), "integer [0, Inf)"),
            (
                json!({"kind": "integer", "min": 1, "max": 10}),
                "integer [1, 10]",
            ),
            (
                json!({"kind": "integer", "values": [1, 2, 3, 4, 5, 6, 7]}),
                "integer {1, 2, 3, 4, 5, and 2 more}",
            ),
            (json!({"kind": "double"}), "double"),
            (
                json!({"kind": "double", "exclusive_min": 0.0, "max": 1.0}),
                "double (0, 1]",
            ),
            (
                json!({"kind": "double", "exclusive_min": "-Infinity", "exclusive_max": "Infinity"}),
                "double (-Inf, Inf)",
            ),
            (json!({"kind": "double", "max": "Infinity"}), "double"),
            (json!({"kind": "double", "min": 0.5}), "double [0.5, Inf]"),
            (
                json!({"kind": "double", "min": 0.0, "max": 1.0}),
                "double [0, 1]",
            ),
            (
                json!({"kind": "double", "values": [1.0, 2.0]}),
                "double {1, 2}",
            ),
            (
                json!({"kind": "character", "values": ["a", "b"]}),
                "character {\"a\", \"b\"}",
            ),
            (
                json!({"kind": "character", "pattern": "^[a-z]+$"}),
                "character matching `^[a-z]+$`",
            ),
            (json!({"kind": "posixct"}), "date-time, zone unset"),
            (
                json!({"kind": "posixct", "zone": "Asia/Tokyo"}),
                "date-time in Asia/Tokyo",
            ),
            (json!({"kind": "posixct_open"}), "date-time in any zone"),
            (
                json!({"kind": "posixct", "zone": "UTC", "round_to_microsecond": true}),
                "date-time in UTC, rounded to the microsecond",
            ),
            (
                json!({"kind": "posixct_open", "round_to_microsecond": true}),
                "date-time in any zone, rounded to the microsecond",
            ),
            (
                json!({"kind": "integer", "min": 0, "whole_doubles": true}),
                "integer [0, Inf), whole doubles admitted",
            ),
            (
                json!({"kind": "double", "integers": true}),
                "double, integers admitted",
            ),
            (json!({"kind": "factor_open"}), "factor of any levels"),
            (
                json!({"kind": "factor_open", "ordered": true}),
                "ordered factor of any levels",
            ),
            (
                json!({"kind": "factor", "levels": ["lo", "hi"], "ordered": true}),
                "ordered factor {\"lo\", \"hi\"}",
            ),
            (
                json!({"kind": "matrix", "element": {"kind": "double"}, "ncol": 1}),
                "matrix of double with 1 column",
            ),
            (
                json!({"kind": "matrix", "element": {"kind": "double"}, "nrow": 2, "ncol": 3}),
                "2 x 3 matrix of double",
            ),
            (
                json!({"kind": "array", "element": {"kind": "integer"}, "dim": [2, 3, 4]}),
                "2 x 3 x 4 array of integer",
            ),
            (
                json!({"kind": "sparse_matrix", "element": {"kind": "logical"}, "nrow": 2}),
                "sparse matrix of logical with 2 rows",
            ),
            (
                json!({"kind": "table_of", "of": "ns::P"}),
                "table with the columns of `ns::P`",
            ),
            (
                json!({"kind": "table", "open": true, "columns": [
                    {"name": "k", "type": {"kind": "integer"}},
                    {"name": "l", "type": {"kind": "option", "inner": {"kind": "character"}}},
                ]}),
                "open table with the columns k (integer), l (character or missing)",
            ),
            (
                json!({"kind": "host_class", "host": "r", "class": "lm", "system": "s3"}),
                "object of class `lm`",
            ),
            (
                json!({"kind": "vec", "element": {"kind": "double", "min": 0.0}, "min_length": 1, "unique": true}),
                "vector of double [0, Inf], length 1 or more, distinct",
            ),
            (
                json!({"kind": "option", "inner": {"kind": "subtype", "of": "ns::R"}}),
                "optional subtype of `ns::R`",
            ),
            (
                json!({"kind": "index_map", "value": {"kind": "semi_structured"}, "keys": {"pattern": "^k"}}),
                "ordered map of semi-structured with keys matching `^k`",
            ),
            (json!({"kind": "file"}), "file"),
            (
                json!({"kind": "vec", "element": {"kind": "file", "format": "bam", "secondary_files": [".csi", ".bai"]}}),
                "vector of bam file with {\".bai\", \".csi\"}",
            ),
            (json!({"kind": "directory"}), "directory"),
            (
                json!({"kind": "option", "inner": {"kind": "directory", "must_contain": ["quant.sf"]}}),
                "optional directory with {\"quant.sf\"}",
            ),
            (
                json!({"kind": "dyn", "trait": "ns::Fit"}),
                "implementor of `ns::Fit`",
            ),
            (json!({"kind": "named", "name": "ns::R"}), "`ns::R`"),
            (
                json!({"kind": "option", "inner": {"kind": "double", "min": 0.0}}),
                "double [0, Inf] or missing",
            ),
            (
                json!({"kind": "option", "inner": {"kind": "double", "integers": true}}),
                "double or missing, integers admitted",
            ),
            (
                json!({"kind": "option", "inner": {"kind": "integer", "whole_doubles": true}}),
                "integer or missing, whole doubles admitted",
            ),
            (
                json!({"kind": "option", "inner": {"kind": "posixct", "zone": "UTC", "round_to_microsecond": true}}),
                "date-time in UTC or missing, rounded to the microsecond",
            ),
            (
                json!({"kind": "option", "inner": {"kind": "posixct"}}),
                "date-time or missing, zone unset",
            ),
            (
                json!({"kind": "factor", "levels": ["I", "II"], "missing": true}),
                "factor {\"I\", \"II\"} or missing",
            ),
            (
                json!({"kind": "factor_open", "missing": true}),
                "factor of any levels or missing",
            ),
            (
                json!({"kind": "option", "inner": {"kind": "factor_open", "missing": true}}),
                "optional factor of any levels or missing",
            ),
            (
                json!({"kind": "vec", "element": {"kind": "option", "inner": {"kind": "double"}}, "min_length": 3, "max_length": 3}),
                "vector of (double or missing), length 3",
            ),
            (
                json!({"kind": "matrix", "element": {"kind": "option", "inner": {"kind": "double"}}, "ncol": 2}),
                "matrix of (double or missing) with 2 columns",
            ),
            (
                json!({"kind": "index_map", "value": {"kind": "option", "inner": {"kind": "character"}}}),
                "ordered map of (character or missing)",
            ),
        ];
        for (ir, want) in cases {
            let t: FieldType = serde_json::from_value(ir).unwrap();
            assert_eq!(notation(&t, &Neutral), want);
            assert_eq!(notation(&t, &RSyntax), want.replace("missing", "NA"));
        }
    }
}

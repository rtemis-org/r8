//! The message of a read, which every host writes alike.
//!
//! spec: R8/io#the-crate

use rtemis_r8::message::counted;

use crate::read::{Kind, Read, Replacement, Scalar};
use crate::stored::number_text;

/// The most names of one kind, and of texts, that a message lists.
const LISTED: usize = 8;

/// The message of a read under `"smart"`, `None` where the samples decided no
/// column's kind: the rows and the columns by kind; the texts read as missing and
/// the limits read as numbers; the columns read again as text; and the first rows
/// that stood for the sample where too few places split.
pub fn smart_read(label: &str, header: &[String], read: &Read) -> Option<String> {
    if read.decided.is_empty() {
        return None;
    }
    let mut lines = Vec::new();
    let mut kinds: Vec<(&str, Vec<&str>)> = Vec::new();
    for (k, column) in read.columns.iter().enumerate() {
        let name = match read.categoricals.iter().find(|(c, _)| *c == k) {
            Some(_) => "categorical",
            None => kind_name(&column.kind()),
        };
        match kinds.iter_mut().find(|(n, _)| *n == name) {
            Some((_, names)) => names.push(&header[k]),
            None => kinds.push((name, vec![&header[k]])),
        }
    }
    let by_kind: Vec<String> = kinds
        .iter()
        .map(|(kind, names)| format!("{kind}: {}", names_of(names)))
        .collect();
    lines.push(format!(
        "{label}: {}. {}.",
        counted(read.rows, "row", "rows"),
        by_kind.join("; ")
    ));
    let decided = |k: usize| read.decided.iter().any(|d| d.column == k);
    let shown: Vec<String> = read
        .replaced
        .iter()
        .filter(|r| decided(r.column) && matches!(r.why, Replacement::Residue | Replacement::Limit))
        .map(|r| {
            let became = match &r.value {
                None => "missing".to_string(),
                Some(v) => value_text(v),
            };
            format!(
                "{} \"{}\" ({}) as {became}",
                header[r.column],
                r.text,
                counted(r.cells, "cell", "cells")
            )
        })
        .collect();
    if !shown.is_empty() {
        let more = shown.len().saturating_sub(LISTED);
        let mut said = shown[..shown.len().min(LISTED)].join("; ");
        if more > 0 {
            said.push_str(&format!(
                "; and {}",
                counted(more as u64, "other text", "other texts")
            ));
        }
        lines.push(format!("Read {said}."));
    }
    let again: Vec<&str> = read
        .decided
        .iter()
        .filter(|d| d.again)
        .map(|d| header[d.column].as_str())
        .collect();
    if !again.is_empty() {
        lines.push(format!(
            "Read again as text, where fewer than 90% of the cells fit or a number marks identifiers: {}.",
            names_of(&again)
        ));
    }
    if let Some(p) = read.places
        && p.first_rows()
    {
        lines.push(format!(
            "The sample is the first 10,000 rows: {} of {} places split.",
            p.taken, p.of
        ));
    }
    Some(lines.join("\n  "))
}

/// The name of a kind as a message writes it.
fn kind_name(kind: &Kind) -> &'static str {
    match kind {
        Kind::Logical => "logical",
        Kind::Integer => "integer",
        Kind::Double => "double",
        Kind::Date => "date",
        Kind::DateTime => "date-time",
        Kind::Factor(_) => "categorical",
        Kind::Text | Kind::Infer | Kind::Smart => "text",
    }
}

/// At most [`LISTED`] names, then a count of the others.
fn names_of(names: &[&str]) -> String {
    let mut said = names[..names.len().min(LISTED)].join(", ");
    if names.len() > LISTED {
        said.push_str(&format!(", and {} more", names.len() - LISTED));
    }
    said
}

/// A value as a message writes it.
fn value_text(v: &Scalar) -> String {
    match v {
        Scalar::Integer(i) => i.to_string(),
        Scalar::Double(d) => number_text(*d),
        Scalar::Logical(b) => (if *b { "TRUE" } else { "FALSE" }).to_string(),
        Scalar::Text(t) => format!("\"{t}\""),
        Scalar::Date(d) => rtemis_r8::canonical::date_text(i64::from(*d)),
        Scalar::DateTime(m) => rtemis_r8::canonical::datetime_text(*m),
    }
}

//! The message of a read, which every host writes alike.
//!
//! spec: R8/io#the-crate

use rtemis_r8::message::{counted, duration};

use crate::read::{ColumnSpec, Decision, Kind, Read, Refusal, Refused, Replacement, Scalar};
use crate::stored::number_text;

/// The most names of one kind, and of texts, that a message lists.
const LISTED: usize = 8;

/// The seconds from which the message of a read states its time, the time
/// after which `r8map()` reports a map.
pub const TIMED: f64 = 0.2;

/// The message of a read of a table from a file: the file, the type of the
/// value, its rows and columns, and the time of the read where it is [`TIMED`]
/// or more, then the lines of `"smart"` ([`smart_read()`]), each on a line of
/// its own: `Read source.csv as a raven: 200 rows x 4 columns.`, or
/// `Read labs.parquet as demo::Labs: 1,204,883 rows x 12 columns, in 2.4 s.`
///
/// `value` is the qualified name of the table type, or `None` for a raven.
pub fn table_read(
    label: &str,
    value: Option<&str>,
    rows: u64,
    columns: u64,
    seconds: f64,
    smart: &[String],
) -> String {
    let time = if seconds >= TIMED {
        format!(", in {}", duration(seconds))
    } else {
        String::new()
    };
    let mut text = format!(
        "Read {label} as {}: {} x {}{time}.",
        value.unwrap_or("a raven"),
        counted(rows, "row", "rows"),
        counted(columns, "column", "columns")
    );
    for line in smart {
        text.push_str("\n  ");
        text.push_str(line);
    }
    text
}

/// The message of `r8set_types()` under `"smart"`, `None` where `smart` is
/// empty: the table and its rows, then the lines of `"smart"`
/// ([`smart_read()`]): `x: 40 rows. integer: age; text: id.`
pub fn types_set(label: &str, rows: u64, smart: &[String]) -> Option<String> {
    let (first, rest) = smart.split_first()?;
    let mut text = format!("{label}: {}. {first}", counted(rows, "row", "rows"));
    for line in rest {
        text.push_str("\n  ");
        text.push_str(line);
    }
    Some(text)
}

/// The lines of a read under `"smart"`, none where the samples decided no
/// column's kind: the columns by kind; the texts read as missing and the
/// limits read as numbers; the columns read again as text; and the first rows
/// that stood for the sample where too few places split.
pub fn smart_read(header: &[String], read: &Read) -> Vec<String> {
    let mut lines = Vec::new();
    if read.decided.is_empty() {
        return lines;
    }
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
    lines.push(format!("{}.", by_kind.join("; ")));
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
    lines
}

/// The name of a kind as a message writes it.
pub(crate) fn kind_name(kind: &Kind) -> &'static str {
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

/// The most texts that a message or a report lists, then a count of the others.
const SHOWN: usize = 10;

/// A text in quotes, its characters escaped, and cut to 37 characters and `...`
/// where it has more than 40.
pub fn quoted(t: &str) -> String {
    let cut: String = if t.chars().count() > 40 {
        t.chars().take(37).chain("...".chars()).collect()
    } else {
        t.to_string()
    };
    let mut out = String::from("\"");
    for c in cut.chars() {
        match c {
            '"' => out.push_str("\\\""),
            '\\' => out.push_str("\\\\"),
            '\n' => out.push_str("\\n"),
            '\r' => out.push_str("\\r"),
            '\t' => out.push_str("\\t"),
            c if c.is_control() => out.push_str(&format!("\\u{:04x}", c as u32)),
            c => out.push(c),
        }
    }
    out.push('"');
    out
}

/// The texts padded with spaces to the width of the widest.
fn padded(texts: &[String]) -> Vec<String> {
    let width = texts.iter().map(|t| t.chars().count()).max().unwrap_or(0);
    texts
        .iter()
        .map(|t| format!("{t}{}", " ".repeat(width - t.chars().count())))
        .collect()
}

/// A text that does not read, as a report holds it: `None` for the others past the
/// most that a column lists.
#[derive(Debug, Clone, PartialEq)]
pub struct UnreadRow {
    /// The column.
    pub column: String,
    /// The text.
    pub text: Option<String>,
    /// Its cells.
    pub cells: u64,
    /// Its first row, from 1.
    pub first_row: u64,
    /// The kind of a column of dates or date-times, `"date"` or `"date-time"`, whose
    /// texts the message states.
    pub form: Option<String>,
}

/// A text of `recode_in`, as a report holds it.
#[derive(Debug, Clone, PartialEq)]
pub struct RecodedRow {
    /// The column.
    pub column: String,
    /// The text.
    pub text: String,
    /// Its value, as the host writes it.
    pub value: String,
    /// Its cells.
    pub cells: u64,
}

/// A replaced text, as a report holds it.
#[derive(Debug, Clone, PartialEq)]
pub struct ReplacedRow {
    /// The column.
    pub column: String,
    /// The text.
    pub text: String,
    /// Its value, as the host writes it; `None` for a missing cell.
    pub value: Option<String>,
    /// Its cells.
    pub cells: u64,
    /// The reason it is replaced: `missing code`, `missing by smart`, `limit`, or
    /// `recoded`.
    pub why: String,
}

/// A column of a report: its type as the host writes it, how the type was
/// reached, its missing cells, the share of its cells that fit, and its distinct
/// values.
#[derive(Debug, Clone, PartialEq)]
pub struct ColumnRow {
    /// The column.
    pub column: String,
    /// Its type.
    pub kind: String,
    /// The basis of its type ([`crate::TypeBasis::name`]).
    pub type_basis: String,
    /// Its missing cells.
    pub missing: u64,
    /// The share of its cells that fit.
    pub fits: Option<f64>,
    /// Its distinct values.
    pub distinct: u64,
}

/// The lines of the texts that do not read: column, text, cells, and first row.
fn unread_lines(unread: &[UnreadRow]) -> Vec<String> {
    let shown = &unread[..unread.len().min(SHOWN)];
    let columns = padded(&shown.iter().map(|u| u.column.clone()).collect::<Vec<_>>());
    let texts = padded(
        &shown
            .iter()
            .map(|u| u.text.as_deref().map_or("other texts".to_string(), quoted))
            .collect::<Vec<_>>(),
    );
    let mut out: Vec<String> = shown
        .iter()
        .zip(columns.iter().zip(&texts))
        .map(|(u, (c, t))| {
            format!(
                "  {c}  {t}  {}, first in row {}",
                counted(u.cells, "cell", "cells"),
                rtemis_r8::message::grouped(u.first_row)
            )
        })
        .collect();
    if unread.len() > SHOWN {
        out.push(format!(
            "  and {}",
            counted((unread.len() - SHOWN) as u64, "other text", "other texts")
        ));
    }
    out
}

/// The message of a file or a table whose texts do not read: the texts, the
/// arguments that complete the read, written by the host's syntax `syntax`, such
/// as R's `recode_in = list(crp = c("<0.3" = ))`, and the factors of the limits
/// among them. The host adds the call that gives a report.
pub fn unread_error(
    label: &str,
    type_name: Option<&str>,
    rows: u64,
    unread: &[UnreadRow],
    syntax: &dyn rtemis_r8::problem::Syntax,
) -> String {
    use rtemis_r8::diagnostic::call::{Map, Value, call, hole};
    let cells: u64 = unread.iter().map(|u| u.cells).sum();
    let mut lines = vec![format!(
        "`{label}` does not read{}: {} of {}",
        type_name.map_or(String::new(), |t| format!(" as `{t}`")),
        counted(cells, "cell", "cells"),
        counted(rows, "row", "rows")
    )];
    lines.extend(unread_lines(unread));
    let has = |form: &str| unread.iter().any(|u| u.form.as_deref() == Some(form));
    if has("date") {
        lines.push("A date reads as 2024-01-31.".to_string());
    }
    if has("date-time") {
        lines.push(
            "A date-time reads as 2024-01-31 10:00:00 or 2024-01-31 10:00, and with an \
             offset, 2024-01-31T10:00:00Z or 2024-01-31 10:00:00+01:00."
                .to_string(),
        );
    }
    // An infinite value or NaN is a number that a column whose kind is inferred,
    // which is finite, does not hold, and a declared type that admits it reads.
    let non_finite: Vec<&str> = {
        let mut cols: Vec<&str> = unread
            .iter()
            .filter(|u| u.text.as_deref().is_some_and(crate::text::non_finite))
            .map(|u| u.column.as_str())
            .collect();
        cols.dedup();
        cols
    };
    if !non_finite.is_empty() {
        let mut columns = Map::new();
        for c in &non_finite {
            columns.insert(
                (*c).to_string(),
                call(
                    "R8::option",
                    &[(
                        "type",
                        call(
                            "R8::double",
                            &[("infinite", Value::Bool(true)), ("nan", Value::Bool(true))],
                        ),
                    )],
                ),
            );
        }
        let declared = call(
            "R8::table",
            &[
                ("columns", Value::Object(columns)),
                ("open", Value::Bool(true)),
            ],
        );
        lines.push(format!(
            "A column whose type is inferred is finite; a declared type admits infinite values and NaN: type = {}.",
            syntax.call(&declared)
        ));
    }
    lines.push(
        "`recode_in` gives what each text reads as, and `na_strings_in` those that are missing:"
            .to_string(),
    );
    let mut by: Vec<(&str, Vec<&str>)> = Vec::new();
    for u in unread {
        let Some(t) = u.text.as_deref() else {
            continue;
        };
        match by.iter_mut().find(|(c, _)| *c == u.column) {
            Some((_, texts)) => texts.push(t),
            None => by.push((&u.column, vec![t])),
        }
    }
    let mut recode = Map::new();
    for (c, texts) in &by {
        let mut values = Map::new();
        for t in texts.iter().take(4) {
            values.insert((*t).to_string(), hole("value"));
        }
        if texts.len() > 4 {
            values.insert("...".to_string(), Value::Bool(true));
        }
        recode.insert((*c).to_string(), Value::Object(values));
    }
    lines.push(format!(
        "  recode_in = {}",
        syntax.call(&Value::Object(recode))
    ));
    let limits: Vec<crate::text::Side> = by
        .iter()
        .flat_map(|(_, texts)| texts.iter())
        .filter_map(|t| crate::text::limit(crate::text::trimmed(t)).map(|(side, _)| side))
        .collect();
    let mut sides = Vec::new();
    if limits.contains(&crate::text::Side::Below) {
        sides.push("below = ");
    }
    if limits.contains(&crate::text::Side::Above) {
        sides.push("above = ");
    }
    if !sides.is_empty() {
        lines.push(format!(
            "`limits` reads a limit as its number times a factor: limits = limits({})",
            sides.join(", ")
        ));
    }
    lines.join("\n")
}

/// The message of a file whose lines have another number of cells than its
/// header: the number of such lines, and the first three.
pub fn lines_error(label: &str, width: usize, lines: &[(u64, usize)], other: u64) -> String {
    let shown: Vec<String> = lines
        .iter()
        .take(3)
        .map(|(line, cells)| format!("line {} has {cells}", rtemis_r8::message::grouped(*line)))
        .collect();
    format!(
        "`{label}` has {} with another number of cells than the {width} of the header: {}{}.",
        counted(other, "line", "lines"),
        shown.join(", "),
        if other > shown.len() as u64 {
            ", ..."
        } else {
            ""
        }
    )
}

/// The lines of the replaced texts: the column, the text with its value, the cells,
/// and the reason.
fn replaced_lines(replaced: &[ReplacedRow]) -> Vec<String> {
    let shown = &replaced[..replaced.len().min(SHOWN)];
    let columns = padded(&shown.iter().map(|r| r.column.clone()).collect::<Vec<_>>());
    let became = padded(
        &shown
            .iter()
            .map(|r| {
                format!(
                    "{} as {}",
                    quoted(&r.text),
                    r.value.as_deref().unwrap_or("missing")
                )
            })
            .collect::<Vec<_>>(),
    );
    let cells = padded(
        &shown
            .iter()
            .map(|r| counted(r.cells, "cell", "cells"))
            .collect::<Vec<_>>(),
    );
    let mut out: Vec<String> = shown
        .iter()
        .enumerate()
        .map(|(i, r)| format!("  {}  {}  {}  {}", columns[i], became[i], cells[i], r.why))
        .collect();
    if replaced.len() > SHOWN {
        out.push(format!(
            "  and {}",
            counted((replaced.len() - SHOWN) as u64, "other text", "other texts")
        ));
    }
    out
}

/// The lines that a report of a file adds to those of its check: the lines of
/// another width left out, the texts that do not read, the inferred columns with
/// the residues and limits of `"smart"`, and the texts of `recode_in`.
pub fn file_report(
    other_lines: u64,
    unread: &[UnreadRow],
    columns: &[ColumnRow],
    replaced: &[ReplacedRow],
    recoded: &[RecodedRow],
) -> Vec<String> {
    let mut out = Vec::new();
    if other_lines > 0 {
        out.push(format!(
            "{} with another number of cells than the header {} left out ($lines)",
            counted(other_lines, "line", "lines"),
            if other_lines == 1 { "is" } else { "are" }
        ));
    }
    if !unread.is_empty() {
        out.push("Texts that do not read ($unread)".to_string());
        out.extend(unread_lines(unread));
    }
    let inferred: Vec<&ColumnRow> = columns
        .iter()
        .filter(|c| c.type_basis != "declared")
        .collect();
    if inferred.iter().any(|c| c.type_basis != "kept") {
        out.push("Inferred columns ($columns)".to_string());
        let names = padded(
            &inferred
                .iter()
                .map(|c| c.column.clone())
                .collect::<Vec<_>>(),
        );
        let kinds = padded(&inferred.iter().map(|c| c.kind.clone()).collect::<Vec<_>>());
        for (i, c) in inferred.iter().enumerate() {
            out.push(format!("  {}  {}  {}", names[i], kinds[i], c.type_basis));
        }
        let decided: Vec<ReplacedRow> = replaced
            .iter()
            .filter(|r| matches!(r.why.as_str(), "missing by smart" | "limit"))
            .cloned()
            .collect();
        if !decided.is_empty() {
            out.push("Texts read as missing or as limits ($replaced)".to_string());
            out.extend(replaced_lines(&decided));
        }
    }
    if !recoded.is_empty() {
        out.push("Texts that read as given values ($recoded)".to_string());
        let columns = padded(&recoded.iter().map(|r| r.column.clone()).collect::<Vec<_>>());
        let became = padded(
            &recoded
                .iter()
                .map(|r| format!("{} as {}", quoted(&r.text), r.value))
                .collect::<Vec<_>>(),
        );
        for (i, r) in recoded.iter().enumerate() {
            out.push(format!(
                "  {}  {}  {}",
                columns[i],
                became[i],
                counted(r.cells, "cell", "cells")
            ));
        }
    }
    out
}

/// The lines of the report of an inference: its rows and columns, a table of each
/// column's type, how it was reached, its missing cells, the share that fits, and
/// its distinct values; the texts read as missing or as values; and the texts that
/// do not read.
pub fn inference_report(
    rows: u64,
    columns: &[ColumnRow],
    replaced: &[ReplacedRow],
    unread: &[UnreadRow],
) -> Vec<String> {
    let mut out = vec![format!(
        "<R8io::InferenceReport> {}, {}",
        counted(rows, "row", "rows"),
        counted(columns.len() as u64, "column", "columns")
    )];
    let mut table: Vec<[String; 6]> = vec![[
        "column".to_string(),
        "type".to_string(),
        "type_basis".to_string(),
        "missing".to_string(),
        "fits".to_string(),
        "distinct".to_string(),
    ]];
    for c in columns {
        table.push([
            c.column.clone(),
            c.kind.clone(),
            c.type_basis.clone(),
            rtemis_r8::message::grouped(c.missing),
            c.fits.map_or("-".to_string(), |f| format!("{f:.2}")),
            rtemis_r8::message::grouped(c.distinct),
        ]);
    }
    let widths: Vec<usize> = (0..6)
        .map(|j| {
            table
                .iter()
                .map(|r| r[j].chars().count())
                .max()
                .unwrap_or(0)
        })
        .collect();
    for r in &table {
        let cells: Vec<String> = (0..6)
            .map(|j| {
                let pad = " ".repeat(widths[j] - r[j].chars().count());
                if j < 3 {
                    format!("{}{pad}", r[j])
                } else {
                    format!("{pad}{}", r[j])
                }
            })
            .collect();
        out.push(format!("  {}", cells.join("  ")));
    }
    let shown: Vec<ReplacedRow> = replaced
        .iter()
        .filter(|r| r.why != "missing code")
        .cloned()
        .collect();
    if !shown.is_empty() {
        out.push("Texts read as missing or as values ($replaced)".to_string());
        out.extend(replaced_lines(&shown));
    }
    if !unread.is_empty() {
        out.push("Texts that do not read, which stop r8set_types() ($unread)".to_string());
        out.extend(unread_lines(unread));
    }
    out
}

/// What the samples of `"smart"` decided, as a refusal says it.
pub(crate) fn decision_text(decision: &Decision) -> String {
    match decision {
        Decision::Kind(kind) => format!(
            "which `infer_types = \"smart\"` reads as {}",
            kind_name(kind)
        ),
        Decision::FewCells => "which has fewer than 10 sampled cells and is read as \
            `infer_types = \"strict\"` reads it"
            .to_string(),
        Decision::Kept => "which keeps the type that the file stores".to_string(),
    }
}

/// The message of an argument of a read that does not apply ([`Refusal`]), without
/// a final period: `header` names the columns, and `specs` hold the texts of
/// `recode`.
pub fn refusal(header: &[String], specs: &[ColumnSpec], r: &Refusal) -> String {
    let nowhere = || {
        "`limits` gives the factors of limits, and no column holds numbers: a type declares \
         a column of numbers, or `infer_types = \"smart\"` decides one"
            .to_string()
    };
    let Some(k) = r.column else {
        return nowhere();
    };
    let h = &header[k];
    let text = |i: usize| quoted(&specs[k].recode[i].0);
    let decided = r.decision.as_ref().map(decision_text);
    match (r.why, decided) {
        (Refused::Inferred(_), None) => format!(
            "`recode_in` names `{h}`, whose type is not declared; a value is of a declared column"
        ),
        (Refused::Inferred(_), Some(d)) | (Refused::Kind(_), Some(d)) => {
            format!("`recode_in` names `{h}`, {d}; a value is of a declared column")
        }
        (Refused::Twice(i), _) => format!("`recode_in` gives {} of `{h}` two values", text(i)),
        (Refused::Missing(i), _) => format!(
            "`recode_in` gives a value for {} of `{h}`, which `na_strings` or `na_strings_in` \
             makes missing",
            text(i)
        ),
        (Refused::Reads(i), None) => format!(
            "`recode_in` gives a value for {} of `{h}`, which reads as it is",
            text(i)
        ),
        (Refused::Reads(i), Some(_)) => format!(
            "`recode_in` gives a value for {} of `{h}`, which reads as it is: \
             `infer_types = \"smart\"` reads `{h}` as {}",
            text(i),
            match &r.decision {
                Some(Decision::Kind(kind)) => kind_name(kind),
                _ => "text",
            }
        ),
        (Refused::Kind(i), None) => recode_of_another_type(&specs[k].recode[i].0, h),
        (Refused::Limits, None) => format!(
            "`limits_in` names `{h}`, which is not a declared column of numbers or one that \
             `infer_types = \"smart\"` decides"
        ),
        (Refused::Limits, Some(d)) => format!("`limits_in` names `{h}`, {d}"),
        (Refused::LimitsNowhere, _) => nowhere(),
    }
}

/// The message of a value of `recode_in` of another type than its column's,
/// without a final period.
pub fn recode_of_another_type(text: &str, column: &str) -> String {
    format!(
        "`recode_in` gives a value of another type for {} of `{column}`",
        quoted(text)
    )
}

/// The refusal of `keep_text_in`, without a final period, or `None`: a name given
/// twice, a name that is no column of `header`, a column whose column of original
/// texts ([`crate::text_column_name()`]) is in `header` already, and a closed type,
/// which holds no column that it does not declare.
pub fn keep_text_refused(header: &[String], keep: &[String], open: bool) -> Option<String> {
    keep.iter().enumerate().find_map(|(i, k)| {
        let t = crate::text_column_name(k);
        if keep[..i].contains(k) {
            Some(format!("`keep_text_in` names `{k}` twice"))
        } else if !header.contains(k) {
            Some(format!(
                "`keep_text_in` names `{k}`, which is not a column of the file"
            ))
        } else if header.contains(&t) {
            Some(format!(
                "`keep_text_in` names `{k}`, whose column of original texts, `{t}`, is a column \
                 of the file already"
            ))
        } else if !open {
            Some(format!(
                "`keep_text_in` adds the column `{t}`, which a closed table type does not hold; a \
                 type declared with `open = TRUE` holds it"
            ))
        } else {
            None
        }
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    /// The message of a read states the file, the type of the value, its rows
    /// and columns, and its time from [`TIMED`], then the lines of `"smart"`.
    #[test]
    fn states_what_a_read_gives() {
        assert_eq!(
            table_read("source.csv", None, 200, 4, 0.01, &[]),
            "Read source.csv as a raven: 200 rows x 4 columns."
        );
        assert_eq!(
            table_read("labs.parquet", Some("demo::Labs"), 1_204_883, 12, 2.43, &[]),
            "Read labs.parquet as demo::Labs: 1,204,883 rows x 12 columns, in 2.4 s."
        );
        assert_eq!(
            table_read("a.csv", None, 1, 1, TIMED, &[]),
            "Read a.csv as a raven: 1 row x 1 column, in 200 ms."
        );
        let smart = [
            "integer: id; double: crp.".to_string(),
            "Read crp \"<0.1\" (5 cells) as 0.05.".to_string(),
        ];
        assert_eq!(
            table_read("source.csv", None, 200, 2, 0.0, &smart),
            "Read source.csv as a raven: 200 rows x 2 columns.\n  integer: id; double: crp.\n  Read crp \"<0.1\" (5 cells) as 0.05."
        );
        assert_eq!(
            types_set("x", 40, &smart).as_deref(),
            Some("x: 40 rows. integer: id; double: crp.\n  Read crp \"<0.1\" (5 cells) as 0.05.")
        );
        assert_eq!(types_set("x", 40, &[]), None);
    }

    /// The arguments that complete a read are written in the host's syntax; the
    /// neutral syntax writes the shell's typed calls.
    #[test]
    fn writes_the_arguments_of_a_read_in_the_hosts_syntax() {
        let unread = |text: &str| UnreadRow {
            column: "lab".into(),
            text: Some(text.into()),
            cells: 1,
            first_row: 2,
            form: None,
        };
        let m = unread_error(
            "f.csv",
            None,
            3,
            &[unread("<0.1"), unread("Inf")],
            &rtemis_r8::problem::Neutral,
        );
        assert!(
            m.contains("type = table(columns = {lab: option(double(infinite = true, nan = true))}, open = true)."),
            "{m}"
        );
        assert!(
            m.contains("  recode_in = {lab: {\"<0.1\": ?, Inf: ?}}"),
            "{m}"
        );
    }
}

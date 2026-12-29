//! The message of a read, which every host writes alike.

use rtemis_r8::diagnostic::call::CallExpr;
use rtemis_r8::diagnostic::progress::Progress;
use rtemis_r8::diagnostic::{Diagnostic, Suggestion};
use rtemis_r8::ir::FieldType;
use rtemis_r8::ir::Logic;
use rtemis_r8::message::{group_digits, pluralize};
use rtemis_r8::problem::Syntax;
use rtemis_r8::report::field_of_report;
use rtemis_r8::rules::Shown;
use rtemis_r8::text::escape_controls;

use crate::first_lines::delimiters;
use crate::format::Format;
use crate::read::{
    ColumnSpec, ColumnsRead, Decision, Kind, Limits, Refusal, Refused, Replacement, Scalar,
    UnreadCell,
};
use crate::stored::number_text;

/// The most texts that the lines of an inference list.
const LISTED: usize = 8;

/// The record `types_inferred` of the line of `r8set_types()` where it inferred a
/// column of text, `None` where `inference` is empty: the table and its rows,
/// then the lines of the inference ([`inference_lines()`]), the first in the
/// headline: ``x: 40 rows. integer: `age`; text: `id`.``
pub fn types_inferred(label: &str, rows: u64, inference: &[String]) -> Option<Diagnostic> {
    let (first, rest) = inference.split_first()?;
    let first = format!("{label}: {}. {first}", pluralize(rows, "row", "rows"));
    Some(Progress::TypesInferred.record_with(first, rest))
}

/// The record `texts_missing` of a read of the file `label` that made the text
/// `text` missing by default in columns of texts or of factors, where it can be a
/// value: `columns` holds each such column with its cells.
///
/// ```text
/// `sites.csv`: "NA" was read as a missing value in 3 cells of `country`. [texts_missing]
///   Suggestion: missing_strings = "" in the call keeps "NA" as a text, and `missing_strings_in` names the columns where it is a missing value
/// ```
pub fn texts_missing(
    label: &str,
    text: &str,
    columns: &[(String, u64)],
    s: &dyn rtemis_r8::problem::Syntax,
) -> Diagnostic {
    let of = |(name, cells): &(String, u64)| {
        format!("{} of {}", pluralize(*cells, "cell", "cells"), s.name(name))
    };
    let mut said: Vec<String> = columns.iter().take(LISTED).map(of).collect();
    if columns.len() > LISTED {
        let more = (columns.len() - LISTED) as u64;
        said.push(pluralize(more, "other column", "other columns"));
    }
    let headline = format!(
        "`{}`: {} was read as a missing value in {}.",
        escape_controls(label),
        quote(text),
        rtemis_r8::problem::series(&said, "and")
    );
    let empty = Logic::Array([Logic::String("".into())].into());
    let empty = s.call(&CallExpr::Expression(empty));
    Diagnostic {
        suggestions: vec![Suggestion::words(format!(
            "missing_strings = {empty} in the call keeps {} as a text, and `missing_strings_in` names the columns where it is a missing value",
            quote(text)
        ))],
        ..Progress::TextsMissing.record(headline, None)
    }
}

/// The rows of a file that a read with a condition kept, read, and left out.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct RowsOfFile {
    /// The rows of the result.
    pub kept: u64,
    /// The rows of the parts of the file that the bounds of their cells exclude, which the
    /// read skipped.
    pub skipped: u64,
    /// The rows of the file.
    pub of_file: u64,
    /// Whether a descriptor states the cells of the file, which a read of some rows does
    /// not compare with them.
    pub is_described: bool,
}

/// The record `rows_read` of a read of the file `label` whose condition left rows out.
///
/// ```text
/// `visits.parquet`: `filter` kept 1,204 of 14,500 rows. [rows_read]
///     The read skipped 12,500 rows: ...
/// ```
pub fn rows_read(label: &str, rows: RowsOfFile) -> Diagnostic {
    let headline = format!(
        "`{}`: `filter` kept {} of {}.",
        escape_controls(label),
        group_digits(rows.kept),
        pluralize(rows.of_file, "row", "rows"),
    );
    let mut lines = Vec::new();
    if rows.skipped > 0 {
        lines.push(format!(
            "The read skipped {}: the file stores the lowest and the highest values of its columns, and they show that none of these rows meets the condition.",
            pluralize(rows.skipped, "row", "rows")
        ));
    }
    lines.push("Cells of the rows left out were not checked, apart from those that the condition reads, so a wrong cell there gives no error.".to_string());
    if rows.is_described {
        lines.push("The read did not check whether the cells changed after the file was written, since that takes every row.".to_string());
    }
    lines.push("To check every cell, read the file without `filter`.".to_string());
    Progress::RowsRead.record_with(headline, &lines)
}

/// The line of a read that found `delimiter` between the cells of a CSV file
/// ([`crate::text_form()`]).
///
/// ```text
/// The cells are separated by semicolons (`delimiter = ";"`).
/// ```
pub(crate) fn delimiter_line(delimiter: u8, s: &dyn Syntax) -> String {
    let text = Logic::String(char::from(delimiter).to_string().into());
    format!(
        "The cells are separated by {} (`delimiter = {}`).",
        delimiters(delimiter),
        s.call(&CallExpr::Expression(text))
    )
}

/// The line of a read of a file of one line, which holds the names of the columns.
pub(crate) fn header_only_line(s: &dyn Syntax) -> String {
    format!(
        "The file has one line, which was read as the names of the columns, so the table has no row. `header = {}` reads the line as a row.",
        s.call(&CallExpr::Logical(false))
    )
}

/// The sentence `line` about the file `label`.
pub(crate) fn of_file(label: &str, line: &str) -> String {
    format!("`{}`: {line}", escape_controls(label))
}

/// The lines of a read that inferred the kinds of columns of text, none where
/// the samples of `"smart"` decided no column's kind and `"strict"` read no
/// host's texts ([`ColumnsRead::inferred_texts`]): the columns by kind; the texts read
/// as missing and the limits read as numbers; the columns read again as text;
/// and the first rows that stood for the sample where too few places split.
/// Each list of columns is the core's ([`rtemis_r8::problem::listed_names()`]),
/// each name written by the host's syntax `s`.
pub fn inference_lines(
    header: &[String],
    read: &ColumnsRead,
    s: &dyn rtemis_r8::problem::Syntax,
) -> Vec<String> {
    let mut lines = Vec::new();
    if read.decided.is_empty() && read.inferred_texts.is_empty() {
        return lines;
    }
    let mut kinds: Vec<(&str, Vec<&str>)> = Vec::new();
    for (k, column) in read.columns.iter().enumerate() {
        let name = match read.categoricals.iter().find(|c| **c == k) {
            Some(_) => "categorical",
            None => kind_name(&Kind::of_column(column)),
        };
        match kinds.iter_mut().find(|(n, _)| *n == name) {
            Some((_, names)) => names.push(&header[k]),
            None => kinds.push((name, vec![&header[k]])),
        }
    }
    let by_kind: Vec<String> = kinds
        .iter()
        .map(|(kind, names)| format!("{kind}: {}", names_of(names, s)))
        .collect();
    lines.push(format!("{}.", by_kind.join("; ")));
    let decided = |k: usize| read.decided.iter().any(|d| d.column == k);
    let shown: Vec<String> = read
        .replaced
        .iter()
        .filter(|r| decided(r.column) && matches!(r.why, Replacement::Residue | Replacement::Limit))
        .map(|r| {
            let became = match (&r.value, read.withheld_value(r)) {
                (Some(v), _) => value_text(v, s),
                (None, Some(kind)) => s.shown(&kind),
                (None, None) => "missing".to_string(),
            };
            format!(
                "{} {} ({}) as {became}",
                s.name(&header[r.column]),
                r.text
                    .as_ref()
                    .map_or("texts".to_string(), |t| format!("\"{t}\"")),
                pluralize(r.cells, "cell", "cells")
            )
        })
        .collect();
    if !shown.is_empty() {
        let more = shown.len().saturating_sub(LISTED);
        let mut said = shown[..shown.len().min(LISTED)].join("; ");
        if more > 0 {
            said.push_str(&format!(
                "; and {}",
                pluralize(more as u64, "other text", "other texts")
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
            names_of(&again, s)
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

/// `(&ColumnsRead, &UnreadCell, header, &dyn Syntax) -> text`: what a report states as
/// found in a cell that does not read, ``crp = "<0.3"``: the mark in the place
/// of the text of a `sensitive` column, ``crp = <sensitive>``, and nothing
/// where the host hides values, as [`rtemis_r8::report`] states a value.
pub fn found_text(
    read: &ColumnsRead,
    cell: &UnreadCell,
    header: &[String],
    s: &dyn rtemis_r8::problem::Syntax,
) -> String {
    let column = &header[cell.column];
    match &cell.text {
        Some(t) => format!("{column} = {}", quote(t)),
        None if read.sensitive.contains(&cell.column) => {
            format!("{column} = {}", s.shown(&Shown::Sensitive))
        }
        None => String::new(),
    }
}

/// `(&FieldType, bool, &dyn Syntax) -> Option<text>`: the type of a column whose
/// levels a report withholds, `factor of 2 levels`, where the column is
/// `sensitive` or `s` hides values; `None` for a type that a report writes in
/// full.
pub fn withheld_type(
    ty: &FieldType,
    sensitive: bool,
    s: &dyn rtemis_r8::problem::Syntax,
) -> Option<String> {
    let factor = match ty {
        FieldType::Option { inner } => inner,
        ty => ty,
    };
    let withheld = sensitive || rtemis_r8::problem::hides_content(s);
    (withheld && matches!(factor, FieldType::Factor { .. }))
        .then(|| rtemis_r8::ir::notation::column_notation(ty, sensitive, s))
}

/// The name of a kind as a message writes it.
pub(crate) fn kind_name(kind: &Kind) -> &'static str {
    match kind {
        Kind::Logical => "logical",
        Kind::Integer => "integer",
        Kind::Double => "double",
        Kind::Date => "date",
        Kind::DateTime => "date-time",
        Kind::Civil => "civil date-time",
        Kind::Factor { .. } | Kind::FactorOpen { .. } => "categorical",
        Kind::Text | Kind::Infer | Kind::Smart => "text",
    }
}

/// The names as every message of R8 lists them
/// (`rtemis_r8::problem::listed_names()`): the first five, each written by
/// `s`, then the number of the others, `` `a`, `b`, and 3 others ``.
fn names_of(names: &[&str], s: &dyn rtemis_r8::problem::Syntax) -> String {
    let names: Vec<String> = names.iter().map(|n| (*n).to_string()).collect();
    rtemis_r8::problem::and_list(&rtemis_r8::problem::listed_names(&names, s))
}

/// A value as a message writes it, a logical one in the words of `s`.
fn value_text(v: &Scalar, s: &dyn rtemis_r8::problem::Syntax) -> String {
    match v {
        Scalar::Integer(i) => i.to_string(),
        Scalar::Double(d) => number_text(*d),
        Scalar::Logical(b) => s.shown(&rtemis_r8::rules::Shown::Bool(*b)),
        Scalar::Text(t) => format!("\"{t}\""),
        Scalar::Date(d) => rtemis_r8::canonical::date_text(i64::from(*d)),
        Scalar::DateTime(m) => rtemis_r8::canonical::datetime_text(*m),
        Scalar::Civil(m) => rtemis_r8::canonical::civil_datetime_text(*m),
    }
}

/// The most texts that a message or a report lists, then a count of the others.
const SHOWN: usize = 10;

/// A text in quotes, cut to 37 characters and `...` where it has more than 40,
/// with `"` and `\` escaped by a backslash and its control characters as
/// `rtemis_r8::text::escape_controls()` writes them (`\t`, `\u{1b}`).
pub fn quote(t: &str) -> String {
    let cut = rtemis_r8::message::cut_text(t, 40);
    let mut out = String::from("\"");
    for c in cut.chars() {
        match c {
            '"' => out.push_str("\\\""),
            '\\' => out.push_str("\\\\"),
            c => out.push(c),
        }
    }
    out.push('"');
    rtemis_r8::text::escape_controls(&out).into_owned()
}

/// The texts padded with spaces to the width of the widest.
fn pad_to_widest(texts: &[String]) -> Vec<String> {
    let width = texts.iter().map(|t| t.chars().count()).max().unwrap_or(0);
    texts
        .iter()
        .map(|t| format!("{t}{}", " ".repeat(width - t.chars().count())))
        .collect()
}

/// A text that does not read, as a report holds it: `None` for the others past the
/// most that a column lists, and for those of a column whose texts are withheld,
/// which has no other row.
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
    /// The kind of a column of dates or date-times, `"date"`, `"date-time"`, or
    /// `"civil date-time"`, whose texts the message states.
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
    /// The text; `None` for those of the reason `why` that are withheld.
    pub text: Option<String>,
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
    let columns = pad_to_widest(
        &shown
            .iter()
            .map(|u| escape_controls(&u.column).into_owned())
            .collect::<Vec<_>>(),
    );
    let texts = pad_to_widest(
        &shown
            .iter()
            .enumerate()
            .map(|(i, u)| match u.text.as_deref() {
                Some(t) => quote(t),
                // The others of a column follow its listed texts.
                None if i > 0 && shown[i - 1].column == u.column => "other texts".to_string(),
                None => "texts".to_string(),
            })
            .collect::<Vec<_>>(),
    );
    let mut out: Vec<String> = shown
        .iter()
        .zip(columns.iter().zip(&texts))
        .map(|(u, (c, t))| {
            format!(
                "  {c}  {t}  {}, first in row {}",
                pluralize(u.cells, "cell", "cells"),
                rtemis_r8::message::group_digits(u.first_row)
            )
        })
        .collect();
    if unread.len() > SHOWN {
        out.push(format!(
            "  and {}",
            pluralize((unread.len() - SHOWN) as u64, "other text", "other texts")
        ));
    }
    out
}

/// The reason that the message and the reports of texts that do not read give
/// where a text is a limit of a negative number
/// ([`crate::read::negative_limit()`]), which reads under no factor; `None`
/// where no text is one.
fn negative_limit_reason(unread: &[UnreadRow]) -> Option<String> {
    unread
        .iter()
        .filter_map(|u| u.text.as_deref())
        .any(crate::read::negative_limit)
        .then(|| {
            "A limit of a negative number does not read, since a factor other than 1 \
             moves its value across the limit: <-5 times 0.5 is -2.5."
                .to_string()
        })
}

/// The message of a file or a table whose texts do not read: the texts, the
/// arguments that complete the read, written by the host's syntax `syntax`, such
/// as R's `recode_in = list(crp = c("<0.3" = ))`, and the factors of the limits
/// among them. Where the texts are withheld, the message names the arguments
/// alone. `limits` holds the factors below and above that the call gave,
/// which the suggested `limits(below = 0.5, above = )` keeps, so that the call
/// pasted keeps them. The host adds the call that gives a report.
pub fn unread_error(
    label: &str,
    type_name: Option<&str>,
    rows: u64,
    unread: &[UnreadRow],
    limits: Limits,
    syntax: &dyn rtemis_r8::problem::Syntax,
) -> String {
    use rtemis_r8::diagnostic::call::{CallExpr, hole};
    let cells: u64 = unread.iter().map(|u| u.cells).sum();
    let mut lines = vec![format!(
        "`{}` does not read{}: {} of {}",
        escape_controls(label),
        type_name.map_or(String::new(), |t| format!(" as `{t}`")),
        pluralize(cells, "cell", "cells"),
        pluralize(rows, "row", "rows")
    )];
    lines.extend(unread_lines(unread));
    let has = |form: &str| unread.iter().any(|u| u.form.as_deref() == Some(form));
    if has("date") {
        lines.push("A date reads as 2024-01-31.".to_string());
    }
    if has("date-time") {
        lines.push(
            "A date-time reads with an offset, as 2024-01-31T10:00:00Z or \
             2024-01-31 10:00:00+01:00, and without one, as 2024-01-31 10:00:00 or \
             2024-01-31 10:00, in the zone of `time_zone`."
                .to_string(),
        );
    }
    if has("civil date-time") {
        lines.push(
            "A civil date-time reads as 2024-01-31 10:00:00 or 2024-01-31 10:00, \
             without an offset."
                .to_string(),
        );
    }
    lines.extend(negative_limit_reason(unread));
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
    // A host without the arguments that give a text a value has the missing one.
    if !syntax.has("R8::read_table(recode_in)") {
        let mut others = false;
        let missing = CallExpr::record(by.iter().map(|(c, texts)| {
            let mut distinct: Vec<&str> = Vec::new();
            for t in texts {
                if !distinct.contains(t) {
                    distinct.push(t);
                }
            }
            others |= distinct.len() > 4;
            let first = distinct.into_iter().take(4).map(CallExpr::from);
            ((*c).to_string(), CallExpr::Vector(first.collect()))
        }));
        lines.push(match (by.is_empty(), others) {
            (true, _) => {
                "To read such texts as missing values, name them in `missing_strings_in`.".to_string()
            }
            (false, others) => format!(
                "To read these texts as missing values, add{} to the call:\n  missing_strings_in = {}",
                if others { " them all" } else { "" },
                syntax.call(&missing)
            ),
        });
        if type_name.is_none() {
            lines.push(format!(
                "To read the whole column as texts, write `infer_types = {}` in the call.",
                syntax.string("strict")
            ));
        }
        return lines.join("\n");
    }
    let arguments = "`recode_in` gives what each text reads as, and `missing_strings_in` those that are missing";
    // The arguments by their texts, which a read of withheld texts leaves out.
    if by.is_empty() {
        lines.push(format!("{arguments}."));
        return lines.join("\n");
    }
    lines.push(format!("{arguments}:"));
    let recode = CallExpr::record(by.iter().map(|(c, texts)| {
        let mut members: Vec<(String, CallExpr)> = Vec::new();
        for t in texts.iter().take(4) {
            if !members.iter().any(|(m, _)| m == t) {
                members.push(((*t).to_string(), hole("value")));
            }
        }
        let values = CallExpr::Record {
            members,
            more: texts.len() > 4,
        };
        ((*c).to_string(), values)
    }));
    lines.push(format!("  recode_in = {}", syntax.call(&recode)));
    // The sides of the limits among the texts that do not read, without the
    // limits of negative numbers, which no factor reads.
    let unread_sides: Vec<crate::text::Side> = by
        .iter()
        .flat_map(|(_, texts)| texts.iter())
        .filter_map(|t| crate::text::limit(crate::text::trim(t)))
        .filter(|(_, v)| *v >= 0.0)
        .map(|(side, _)| side)
        .collect();
    let side = |name: &str, given: Option<f64>, needed: bool| match given {
        Some(f) => Some(format!("{name} = {}", number_text(f))),
        None => needed.then(|| format!("{name} = ")),
    };
    let sides: Vec<String> = [
        side(
            "below",
            limits.below(),
            unread_sides.contains(&crate::text::Side::Below),
        ),
        side(
            "above",
            limits.above(),
            unread_sides.contains(&crate::text::Side::Above),
        ),
    ]
    .into_iter()
    .flatten()
    .collect();
    if !unread_sides.is_empty() {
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
        .map(|(line, cells)| {
            format!(
                "line {} has {cells}",
                rtemis_r8::message::group_digits(*line)
            )
        })
        .collect();
    format!(
        "`{label}` has {} with another number of cells than the {width} of the header: {}{}.",
        pluralize(other, "line", "lines"),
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
    let columns = pad_to_widest(&shown.iter().map(|r| r.column.clone()).collect::<Vec<_>>());
    let became = pad_to_widest(
        &shown
            .iter()
            .map(|r| {
                format!(
                    "{} as {}",
                    r.text.as_deref().map_or("texts".to_string(), quote),
                    r.value.as_deref().unwrap_or("missing")
                )
            })
            .collect::<Vec<_>>(),
    );
    let cells = pad_to_widest(
        &shown
            .iter()
            .map(|r| pluralize(r.cells, "cell", "cells"))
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
            pluralize((replaced.len() - SHOWN) as u64, "other text", "other texts")
        ));
    }
    out
}

/// The lines that a report of a file adds to those of its check: the lines of
/// another width left out, the texts that do not read, the inferred columns with
/// the residues and limits of `"smart"`, and the texts of `recode_in`, each with
/// the field of the report that holds them, as the syntax `s` writes it.
pub fn file_report(
    other_lines: u64,
    unread: &[UnreadRow],
    columns: &[ColumnRow],
    replaced: &[ReplacedRow],
    recoded: &[RecodedRow],
    s: &dyn Syntax,
) -> Vec<String> {
    let field = |name: &str| field_of_report(name, s);
    let mut out = Vec::new();
    if other_lines > 0 {
        out.push(format!(
            "{} with another number of cells than the header {} left out ({})",
            pluralize(other_lines, "line", "lines"),
            if other_lines == 1 { "is" } else { "are" },
            field("lines")
        ));
    }
    if !unread.is_empty() {
        out.push(format!("Texts that do not read ({})", field("unread")));
        out.extend(unread_lines(unread));
        out.extend(negative_limit_reason(unread).map(|r| format!("  {r}")));
    }
    let inferred: Vec<&ColumnRow> = columns
        .iter()
        .filter(|c| c.type_basis != "declared")
        .collect();
    if inferred.iter().any(|c| c.type_basis != "kept") {
        out.push(format!("Inferred columns ({})", field("columns")));
        let names = pad_to_widest(
            &inferred
                .iter()
                .map(|c| c.column.clone())
                .collect::<Vec<_>>(),
        );
        let kinds = pad_to_widest(&inferred.iter().map(|c| c.kind.clone()).collect::<Vec<_>>());
        for (i, c) in inferred.iter().enumerate() {
            out.push(format!("  {}  {}  {}", names[i], kinds[i], c.type_basis));
        }
        let decided: Vec<ReplacedRow> = replaced
            .iter()
            .filter(|r| matches!(r.why.as_str(), "missing by smart" | "limit"))
            .cloned()
            .collect();
        if !decided.is_empty() {
            out.push(format!(
                "Texts read as missing or as limits ({})",
                field("replaced")
            ));
            out.extend(replaced_lines(&decided));
        }
    }
    if !recoded.is_empty() {
        out.push(format!(
            "Texts that read as given values ({})",
            field("recoded")
        ));
        let columns = pad_to_widest(&recoded.iter().map(|r| r.column.clone()).collect::<Vec<_>>());
        let became = pad_to_widest(
            &recoded
                .iter()
                .map(|r| format!("{} as {}", quote(&r.text), r.value))
                .collect::<Vec<_>>(),
        );
        for (i, r) in recoded.iter().enumerate() {
            out.push(format!(
                "  {}  {}  {}",
                columns[i],
                became[i],
                pluralize(r.cells, "cell", "cells")
            ));
        }
    }
    out
}

/// The lines of the report of an inference: its rows and columns, a table of each
/// column's type, how it was reached, its missing cells, the share that fits, and
/// its distinct values; the texts read as missing or as values; and the texts that
/// do not read; the texts with the field of the report that holds them, as the
/// syntax `s` writes it.
pub fn inference_report(
    rows: u64,
    columns: &[ColumnRow],
    replaced: &[ReplacedRow],
    unread: &[UnreadRow],
    s: &dyn Syntax,
) -> Vec<String> {
    let field = |name: &str| field_of_report(name, s);
    let mut out = vec![format!(
        "<R8::InferenceReport> {}, {}",
        pluralize(rows, "row", "rows"),
        pluralize(columns.len() as u64, "column", "columns")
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
            rtemis_r8::message::group_digits(c.missing),
            c.fits.map_or("-".to_string(), |f| format!("{f:.2}")),
            rtemis_r8::message::group_digits(c.distinct),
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
        out.push(format!(
            "Texts read as missing or as values ({})",
            field("replaced")
        ));
        out.extend(replaced_lines(&shown));
    }
    if !unread.is_empty() {
        out.push(format!(
            "Texts that do not read, which stop {} ({})",
            s.function("R8::set_types"),
            field("unread")
        ));
        out.extend(unread_lines(unread));
        out.extend(negative_limit_reason(unread).map(|r| format!("  {r}")));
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
    let text = |i: usize| quote(&specs[k].recode[i].0);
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
            "`recode_in` gives a value for {} of `{h}`, which `missing_strings` or `missing_strings_in` \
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
        (Refused::Zone, _) => format!(
            "The zone of `{h}` must be a name of {}, not {}",
            rtemis_r8::zone::database_text(),
            quote(specs[k].zone.as_deref().unwrap_or_default())
        ),
        // The levels of a sensitive column are withheld.
        (Refused::Level(i), _) => match &specs[k].kind {
            Kind::Factor { levels, .. } if !specs[k].sensitive => format!(
                "The levels of `{h}` must be distinct, and {} was given twice",
                quote(&levels[i])
            ),
            _ => format!("The levels of `{h}` must be distinct, and one was given twice"),
        },
    }
}

/// The message `descriptor_kept` of a write of `file` in the format `format`,
/// by the function `caller`, by its qualified name, without a descriptor: the
/// write keeps the `.r8h` file `descriptor` of an earlier write beside it. A
/// read of `file` takes that descriptor by default, and refuses cells other
/// than those it describes. The write that it suggests states the format where
/// the name of `file` does not give it.
///
/// ```text
/// The descriptor `visits.csv.r8h` (the column types that an earlier write wrote) is kept beside `visits.csv`: a read of `visits.csv` takes it, and refuses cells other than those it describes. [descriptor_kept]
///   Suggestion: r8write_table(x, "visits.csv", descriptor = TRUE, overwrite = TRUE) writes the descriptor of these cells;
///               remove `visits.csv.r8h`
/// ```
pub fn descriptor_kept(file: &str, descriptor: &str, caller: &str, format: Format) -> Diagnostic {
    use rtemis_r8::diagnostic::call::{CallExpr, call, logical, reference};
    use rtemis_r8::diagnostic::{Kind, Severity, Suggestion};
    let mut args = vec![
        ("x", reference("x")),
        ("", CallExpr::Text(file.to_string())),
    ];
    if Format::of_name(file) != Some(format) {
        args.push(("format", CallExpr::Text(format.name().to_string())));
    }
    args.push(("descriptor", logical(true)));
    args.push(("overwrite", logical(true)));
    Diagnostic {
        function: Some(caller.to_string()),
        suggestions: vec![
            Suggestion::call(call(caller, &args), "writes the descriptor of these cells"),
            Suggestion::words(format!("remove `{descriptor}`")),
        ],
        ..Diagnostic::new(
            "descriptor_kept",
            Kind::Cost,
            Severity::Info,
            format!(
                "The descriptor `{descriptor}` (the column types that an earlier write wrote) is kept beside `{file}`: a read of `{file}` takes it, and refuses cells other than those it describes."
            ),
        )
    }
    .checked()
}

/// The record of `state`, a descriptor that a write does not place after it placed the
/// cells of `file`: the cells are written, and, where `kept`, the `.r8h` file that the
/// write leaves beside them, which a read of `file` takes.
///
/// ```text
/// `visits.csv.r8h` is not written: Permission denied. [file_not_written]
///   `visits.csv` is written, without its descriptor.
///   The earlier `visits.csv.r8h` is still beside it: a read of `visits.csv` uses the column types in it, and refuses the file where its cells are not those that it describes.
///   Suggestion: write both files again once `visits.csv.r8h` can be written, with overwrite = true in the call
/// ```
pub(crate) fn descriptor_not_placed(
    state: &rtemis_r8::file::NotWritten,
    file: &str,
    kept: bool,
    s: &dyn rtemis_r8::problem::Syntax,
) -> Diagnostic {
    let mut d = state.record(Some(file), s);
    if kept {
        let descriptor = crate::descriptor::path_beside(file);
        d.detail.get_or_insert_default().push_str(&format!(
            "\n  The earlier `{descriptor}` is still beside it: a read of `{file}` uses the column types in it, and refuses the file where its cells are not those that it describes."
        ));
    }
    d.suggestions = vec![Suggestion::words(format!(
        "write both files again once `{}` can be written, with overwrite = {} in the call",
        crate::descriptor::path_beside(file),
        s.call(&CallExpr::Logical(true))
    ))];
    d
}

/// The message of a value of `recode_in` of another type than its column's,
/// without a final period.
pub fn recode_of_another_type(text: &str, column: &str) -> String {
    format!(
        "`recode_in` gives a value of another type for {} of `{column}`",
        quote(text)
    )
}

#[cfg(test)]
mod tests {
    use super::*;
    use rtemis_r8::problem::{R8Syntax, RSyntax};

    /// `R8`'s own table type `name` has the columns `expected`, in any order.
    fn holds(name: &str, mut expected: Vec<&str>) {
        use rtemis_r8::ir::TypeDef;
        use rtemis_r8::rules::TypeLookup;
        let name = rtemis_r8::name::QualifiedName::parse(&format!("R8::{name}")).unwrap();
        let snapshot = rtemis_r8::registry::Registry::new().snapshot();
        let Some(TypeDef::Table(t)) = snapshot.find(&name) else {
            panic!("{name}");
        };
        let mut columns: Vec<&str> = t.columns.iter().map(|c| c.field.name.as_str()).collect();
        columns.sort_unstable();
        expected.sort_unstable();
        assert_eq!(columns, expected, "{name}");
    }

    /// The bounds that `Limits::new()` checks are those of `R8::Limits`.
    #[test]
    fn the_factors_of_the_limits_have_the_bounds_of_their_type() {
        use crate::read::{LIMITS_ABOVE_MIN, LIMITS_BELOW};
        use rtemis_r8::ir::{FieldType, TypeDef};
        use rtemis_r8::rules::TypeLookup;
        let name = rtemis_r8::name::QualifiedName::parse("R8::Limits").unwrap();
        let snapshot = rtemis_r8::registry::Registry::new().snapshot();
        let Some(TypeDef::Struct(limits)) = snapshot.find(&name) else {
            panic!("{name}");
        };
        let sides = limits.fields.iter().map(|f| {
            let FieldType::Option { inner } = &f.ty else {
                panic!("{f:?}");
            };
            let FieldType::Double(d) = &**inner else {
                panic!("{f:?}");
            };
            (f.name.as_str(), d.min(), d.max(), d.exclusive_max())
        });
        let (low, high) = LIMITS_BELOW;
        let below = ("below", Some(low), Some(high), None);
        let above = ("above", Some(LIMITS_ABOVE_MIN), None, Some(f64::INFINITY));
        assert_eq!(sides.collect::<Vec<_>>(), [below, above]);
    }

    /// Each row of a report is a row of its type of R8: a field that a pattern
    /// lacks does not compile.
    #[test]
    fn the_rows_of_a_report_have_the_columns_of_their_types() {
        let _ = |r: &UnreadRow| {
            let UnreadRow {
                column: _,
                text: _,
                cells: _,
                first_row: _,
                // The type of the column, which the message alone states.
                form: _,
            } = r;
        };
        holds("Unread", vec!["column", "text", "cells", "first_row"]);
        let _ = |r: &RecodedRow| {
            let RecodedRow {
                column: _,
                text: _,
                value: _,
                cells: _,
            } = r;
        };
        holds("Recoded", vec!["column", "text", "value", "cells"]);
        let _ = |r: &ReplacedRow| {
            let ReplacedRow {
                column: _,
                text: _,
                value: _,
                cells: _,
                why: _,
            } = r;
        };
        // The host adds the first row.
        let replaced = vec!["column", "text", "value", "cells", "first_row", "why"];
        holds("Replaced", replaced);
        let _ = |r: &ColumnRow| {
            let ColumnRow {
                column: _,
                // `type`
                kind: _,
                type_basis: _,
                missing: _,
                fits: _,
                distinct: _,
            } = r;
        };
        // The host adds the cells that are not missing.
        let columns = vec![
            "column",
            "type",
            "type_basis",
            "cells",
            "missing",
            "fits",
            "distinct",
        ];
        holds("ColumnProfiles", columns);
    }

    /// The line of an inference states the table and its rows, and takes the
    /// further lines of the inference as its detail.
    #[test]
    fn states_the_types_that_an_inference_gives() {
        let smart = [
            "integer: `id`; double: `crp`.".to_string(),
            "Read `crp` \"<0.1\" (5 cells) as 0.05.".to_string(),
        ];
        let d = types_inferred("x", 40, &smart).unwrap();
        assert_eq!(d.code, "types_inferred");
        assert_eq!(d.headline, "x: 40 rows. integer: `id`; double: `crp`.");
        let detail = "  Read `crp` \"<0.1\" (5 cells) as 0.05.";
        assert_eq!(d.detail.as_deref(), Some(detail));
        assert_eq!(types_inferred("x", 40, &[]), None);
    }

    /// The message of a descriptor that a write keeps suggests the write of
    /// another, with the format where the file's name does not give it.
    #[test]
    fn states_the_descriptor_that_a_write_keeps() {
        let s = rtemis_r8::problem::RSyntax;
        let w = "R8::write_table";
        let d = descriptor_kept("v.csv", "v.csv.r8h", w, Format::Csv);
        assert_eq!(
            d.render(&s),
            "The descriptor `v.csv.r8h` (the column types that an earlier write wrote) is kept beside `v.csv`: a read of `v.csv` takes it, and refuses cells other than those it describes. [descriptor_kept]\n  Suggestion: r8write_table(x, \"v.csv\", descriptor = TRUE, overwrite = TRUE) writes the descriptor of these cells;\n              remove `v.csv.r8h`"
        );
        let d = descriptor_kept("v.txt", "v.txt.r8h", w, Format::Tsv);
        let call =
            "r8write_table(x, \"v.txt\", format = \"tsv\", descriptor = TRUE, overwrite = TRUE) ";
        assert!(d.suggestions[0].text(&s).starts_with(call));
    }

    /// A list of columns is the core's: five names, then the number of the
    /// others.
    #[test]
    fn lists_names_as_the_core_does() {
        let s = rtemis_r8::problem::RSyntax;
        assert_eq!(names_of(&["a"], &s), "`a`");
        assert_eq!(names_of(&["a", "b"], &s), "`a` and `b`");
        assert_eq!(
            names_of(&["a", "b", "c", "d", "e", "f", "g", "h"], &s),
            "`a`, `b`, `c`, `d`, `e`, and 3 others"
        );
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
            "f\n.csv",
            None,
            3,
            &[unread("<0.1"), unread("pending")],
            Limits::default(),
            &rtemis_r8::problem::Neutral,
        );
        assert!(m.starts_with(r"`f\n.csv` does not read: "), "{m}");
        assert!(
            m.contains("  recode_in = {lab: {\"<0.1\": ?, pending: ?}}"),
            "{m}"
        );
    }

    /// The suggested `limits()` keeps the factors that the call gave, so that
    /// the call pasted keeps them, and adds each side that a text needs.
    #[test]
    fn the_suggested_limits_keep_the_factors_given() {
        let unread = |text: &str| UnreadRow {
            column: "lab".into(),
            text: Some(text.into()),
            cells: 1,
            first_row: 2,
            form: None,
        };
        let last = |limits| {
            unread_error(
                "f.csv",
                None,
                3,
                &[unread(">100")],
                limits,
                &rtemis_r8::problem::RSyntax,
            )
            .lines()
            .last()
            .unwrap()
            .to_string()
        };
        let line = "`limits` reads a limit as its number times a factor: limits = limits(";
        assert_eq!(
            last(Limits::new(Some(0.5), None).unwrap()),
            format!("{line}below = 0.5, above = )")
        );
        assert_eq!(last(Limits::default()), format!("{line}above = )"));
        let above = unread_error(
            "f.csv",
            None,
            3,
            &[unread("<5")],
            Limits::new(None, Some(2.0)).unwrap(),
            &rtemis_r8::problem::RSyntax,
        );
        assert!(
            above.ends_with(&format!("{line}below = , above = 2)")),
            "{above}"
        );
        let none = unread_error(
            "f.csv",
            None,
            3,
            &[unread("pending")],
            Limits::new(Some(0.5), None).unwrap(),
            &rtemis_r8::problem::RSyntax,
        );
        assert!(!none.contains("`limits`"), "{none}");
    }

    /// Texts withheld are named as such: the message keeps the column, the
    /// cells, and the names of the arguments, and suggests none of their
    /// values; "other texts" stands for those past the listed ones alone.
    #[test]
    fn a_withheld_text_is_left_out_of_the_message_and_the_reports() {
        let row = |column: &str, text: Option<&str>| UnreadRow {
            column: column.into(),
            text: text.map(str::to_string),
            cells: 3,
            first_row: 2,
            form: None,
        };
        let s = rtemis_r8::problem::RSyntax;
        let limits = Limits::new(Some(0.5), None).unwrap();
        let m = unread_error("f.csv", None, 9, &[row("lab", None)], limits, &s);
        assert_eq!(
            m,
            "`f.csv` does not read: 3 cells of 9 rows\n  \
             lab  texts  3 cells, first in row 2\n\
             `recode_in` gives what each text reads as, and `missing_strings_in` those that are missing."
        );
        let mixed = [row("crp", None), row("lab", Some("odd")), row("lab", None)];
        assert_eq!(
            unread_lines(&mixed),
            [
                "  crp  texts        3 cells, first in row 2",
                "  lab  \"odd\"        3 cells, first in row 2",
                "  lab  other texts  3 cells, first in row 2"
            ]
        );
        let m = unread_error("f.csv", None, 9, &mixed, limits, &s);
        assert!(m.contains("recode_in = list(lab = c(\"odd\" = ))"), "{m}");
        let replaced = ReplacedRow {
            column: "crp".into(),
            text: None,
            value: Some("a number".into()),
            cells: 2,
            why: "limit".into(),
        };
        assert_eq!(
            replaced_lines(&[replaced]),
            ["  crp  texts as a number  2 cells  limit"]
        );
    }

    /// A limit of a negative number does not read under any factor: the message
    /// gives the reason and suggests no factor for it, and the reports give the
    /// reason under their texts.
    #[test]
    fn a_limit_of_a_negative_number_is_reported_with_its_reason() {
        let unread = |text: &str| UnreadRow {
            column: "lab".into(),
            text: Some(text.into()),
            cells: 1,
            first_row: 2,
            form: None,
        };
        let reason = "A limit of a negative number does not read, since a factor other than 1 \
                      moves its value across the limit: <-5 times 0.5 is -2.5.";
        let m = unread_error(
            "f.csv",
            None,
            3,
            &[unread("<-5")],
            Limits::new(Some(0.5), None).unwrap(),
            &rtemis_r8::problem::RSyntax,
        );
        assert!(m.lines().any(|l| l == reason), "{m}");
        assert!(!m.contains("`limits` reads a limit"), "{m}");
        let report = file_report(0, &[unread("<-5")], &[], &[], &[], &R8Syntax);
        assert_eq!(report.last().unwrap(), &format!("  {reason}"));
        assert_eq!(report[0], "Texts that do not read (.unread)");
        let inferred = inference_report(3, &[], &[], &[unread("> -1")], &RSyntax);
        assert_eq!(inferred.last().unwrap(), &format!("  {reason}"));
        assert_eq!(
            inferred[2],
            "Texts that do not read, which stop r8set_types() ($unread)"
        );
        let other = unread_error(
            "f.csv",
            None,
            3,
            &[unread("<5")],
            Limits::default(),
            &rtemis_r8::problem::RSyntax,
        );
        assert!(!other.contains(reason), "{other}");
    }
}

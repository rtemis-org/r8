//! The records and the lines of the messages of a file, worded by
//! `rtemis_r8_io` from R's facts and lists.

use extendr_api::Result;
use extendr_api::prelude::*;
use rtemis_r8::diagnostic::Received;
use rtemis_r8::diagnostic::messages::{FactError, FactProblem, FactSource, MessageRefusal};

use super::vectors::{NA_INTEGER, factors};

/// What is refused: its kind and the parts that R's message names.
pub(super) fn refusal(kind: &str, message: String) -> Robj {
    list!(refused = kind, message = message).into()
}

/// The JSON text of a record, worded in R's syntax, which R raises with
/// `.raise()`.
pub(super) fn record_json(d: &rtemis_r8::diagnostic::Diagnostic) -> String {
    d.to_json(&rtemis_r8::problem::RSyntax).to_string()
}

/// What is refused as a record: its kind and the record's JSON text.
pub(super) fn record_refusal(kind: &str, d: &rtemis_r8::diagnostic::Diagnostic) -> Robj {
    list!(refused = kind, record = record_json(d)).into()
}

/// The record of an argument that a read refuses, of the core's records or of `rtemis_r8_io`'s.
pub(super) fn argument_record(r: &dyn rtemis_r8::diagnostic::Refusal) -> Robj {
    record_refusal(
        "argument",
        &rtemis_r8::diagnostic::Diagnostic::refusal(r, &rtemis_r8::problem::RSyntax),
    )
}

/// The record of a header of the file `label` in which a column has no name
/// (`header_unnamed`), or in which a name repeats (`header_repeated`)
/// (`rtemis_r8_io::records::header_state()`).
pub(super) fn header_refusal(header: &[String], label: &str) -> Option<Robj> {
    rtemis_r8_io::records::header_state(label, header).map(|state| {
        record_refusal(
            "header",
            &rtemis_r8::diagnostic::Diagnostic::condition(&state, &rtemis_r8::problem::RSyntax),
        )
    })
}

/// The record of the refusal of `keep_text_in`, or `None`: a name given twice,
/// a name that is no column of `header`, a column whose column of original
/// texts is in `header` already, and a closed type, which holds no column that
/// it does not declare.
pub(super) fn keep_text_record(header: &[String], keep: &[String], open: bool) -> Option<Robj> {
    use rtemis_r8::diagnostic::facts::UnknownColumn;
    use rtemis_r8::diagnostic::relations::{ColumnOf, Relation};
    use rtemis_r8_io::records::{IoRefusal, text};
    let argument = "keep_text_in".to_string();
    if let Some(k) = rtemis_r8::tree::first_repeated(keep.iter()) {
        return Some(argument_record(&Relation::NameRepeated {
            argument,
            name: k.clone(),
            received: text(k),
        }));
    }
    keep.iter().find_map(|k| {
        let t = rtemis_r8_io::text_column_name(k);
        if !header.contains(k) {
            Some(argument_record(&UnknownColumn {
                name: k.clone(),
                columns: header.to_vec(),
                received: text(k),
            }))
        } else if header.contains(&t) {
            Some(argument_record(&Relation::ColumnExists {
                argument: argument.clone(),
                name: t.clone(),
                of: ColumnOf::Table,
                received: text(&t),
            }))
        } else if !open {
            Some(argument_record(&IoRefusal::KeepTextClosed {
                column: t.clone(),
                received: text(&t),
            }))
        } else {
            None
        }
    })
}

/// The texts of the element `name` of a list of columns, `None` for `NA`.
fn column_texts(l: &List, name: &str) -> Vec<Option<String>> {
    let x = rview_element(l, name);
    x.as_str_iter()
        .map(|it| {
            it.map(|s| if s.is_na() { None } else { Some(s.to_string()) })
                .collect()
        })
        .unwrap_or_default()
}

/// The numbers of the element `name` of a list of columns, `NaN` for `NA`.
fn column_numbers(l: &List, name: &str) -> Vec<f64> {
    let x = rview_element(l, name);
    if let Some(s) = x.as_real_slice() {
        return s.to_vec();
    }
    x.as_integer_slice()
        .map(|s| {
            s.iter()
                .map(|&v| {
                    if v == NA_INTEGER {
                        f64::NAN
                    } else {
                        f64::from(v)
                    }
                })
                .collect()
        })
        .unwrap_or_default()
}

fn rview_element(l: &List, name: &str) -> Robj {
    l.iter()
        .find(|(n, _)| *n == name)
        .map(|(_, v)| v)
        .unwrap_or_else(|| Robj::from(()))
}

fn unread_rows(l: &List) -> Vec<rtemis_r8_io::message::UnreadRow> {
    let (column, text) = (column_texts(l, "column"), column_texts(l, "text"));
    let (cells, first) = (column_numbers(l, "cells"), column_numbers(l, "first_row"));
    let form = column_texts(l, "form");
    (0..column.len())
        .map(|i| rtemis_r8_io::message::UnreadRow {
            column: column[i].clone().unwrap_or_default(),
            text: text[i].clone(),
            cells: cells[i] as u64,
            first_row: first[i] as u64,
            form: form.get(i).cloned().flatten(),
        })
        .collect()
}

fn replaced_rows(l: &List) -> Vec<rtemis_r8_io::message::ReplacedRow> {
    let (column, text) = (column_texts(l, "column"), column_texts(l, "text"));
    let (value, why) = (column_texts(l, "value"), column_texts(l, "why"));
    let cells = column_numbers(l, "cells");
    (0..column.len())
        .map(|i| rtemis_r8_io::message::ReplacedRow {
            column: column[i].clone().unwrap_or_default(),
            text: text[i].clone().unwrap_or_default(),
            value: value[i].clone(),
            cells: cells[i] as u64,
            why: why[i].clone().unwrap_or_default(),
        })
        .collect()
}

fn column_rows(l: &List) -> Vec<rtemis_r8_io::message::ColumnRow> {
    let (column, kind) = (column_texts(l, "column"), column_texts(l, "type"));
    let type_basis = column_texts(l, "type_basis");
    let (missing, fits) = (column_numbers(l, "missing"), column_numbers(l, "fits"));
    let distinct = column_numbers(l, "distinct");
    (0..column.len())
        .map(|i| rtemis_r8_io::message::ColumnRow {
            column: column[i].clone().unwrap_or_default(),
            kind: kind[i].clone().unwrap_or_default(),
            type_basis: type_basis[i].clone().unwrap_or_default(),
            missing: missing[i] as u64,
            fits: Some(fits[i]).filter(|f| !f.is_nan()),
            distinct: distinct[i] as u64,
        })
        .collect()
}

/// The record of the texts that do not read (`cells_unread`): its headline,
/// the texts and the arguments that complete the read as its detail, and the
/// call that gives a report as its suggestion.
///
/// @param label Character: The name of the file or the table.
/// @param type_name Character: The type, or `NA` for none.
/// @param rows Double: The rows read.
/// @param unread List: `column`, `text`, `cells`, and `first_row` of the texts.
/// @param limits Double: The two factors of `limits` in the call, the factor
///   below first, each `NA` where the call gives none; the suggested
///   `limits()` keeps them.
/// @param received Character: The file or the table, as R8 describes it in JSON
///   (`.received_json()`); a text that does not read is refused.
/// @param report Character: The call that gives a report, with its gloss.
/// @return Character: The record's JSON text.
/// @keywords internal
/// @noRd
#[extendr]
fn unread_record(
    label: &str,
    type_name: Robj,
    rows: f64,
    unread: List,
    limits: Robj,
    received: &str,
    report: &str,
) -> Result<String> {
    let received = Received::from_fact("cells_unread", "received", Some(received));
    let type_name = type_name
        .as_str()
        .filter(|_| !type_name.is_na())
        .map(str::to_string);
    let text = rtemis_r8_io::message::unread_error(
        label,
        type_name.as_deref(),
        rows as u64,
        &unread_rows(&unread),
        factors(&limits),
        &rtemis_r8::problem::RSyntax,
    );
    let record = match received {
        Ok(r) => rtemis_r8_io::records::unread_record(&text, r, report),
        Err(e) => MessageRefusal::Fact(e).record(&rtemis_r8::problem::RSyntax),
    };
    Ok(record_json(&record))
}

/// R's list of facts as the core reads them: each fact a character vector, a
/// missing string written `"NA"` among strings, and a flag `TRUE`; a fact of
/// another type is [`FactProblem::NotStrings`], and a count
/// [`FactProblem::NotNumber`].
struct Facts<'a> {
    key: &'a str,
    list: &'a List,
}

impl Facts<'_> {
    /// The strings of the fact `name`, `None` for a missing string; `None`
    /// where the list holds no fact `name`, or `NULL`.
    fn texts(&self, name: &str) -> std::result::Result<Option<Vec<Option<String>>>, FactError> {
        let Some((_, x)) = self.list.iter().find(|(n, x)| *n == name && !x.is_null()) else {
            return Ok(None);
        };
        if !x.is_string() {
            return Err(FactError::new(self.key, name, FactProblem::NotStrings));
        }
        // An empty vector's data pointer is no slice.
        let texts = (x.len() > 0).then(|| x.as_str_iter()).flatten();
        Ok(Some(texts.map_or_else(Vec::new, |it| {
            it.map(|t| (!t.is_na()).then(|| t.to_string())).collect()
        })))
    }

    /// The fact `name` where it holds one value.
    fn one(&self, name: &str) -> std::result::Result<Option<Option<String>>, FactError> {
        match self.texts(name)? {
            Some(v) if v.len() > 1 => Err(FactError::new(
                self.key,
                name,
                FactProblem::Values(v.len() as u64),
            )),
            v => Ok(v.map(|v| v.into_iter().next().flatten())),
        }
    }
}

impl FactSource for Facts<'_> {
    fn key(&self) -> &str {
        self.key
    }
    fn string(&self, name: &str) -> std::result::Result<String, FactError> {
        let t = self
            .one(name)?
            .ok_or_else(|| FactError::new(self.key, name, FactProblem::Missing))?;
        Ok(t.unwrap_or_else(|| "NA".to_string()))
    }
    fn strings(&self, name: &str) -> std::result::Result<Vec<String>, FactError> {
        let v = self.optional_strings(name)?;
        Ok(v.into_iter()
            .map(|t| t.unwrap_or_else(|| "NA".to_string()))
            .collect())
    }
    fn count(&self, name: &str) -> std::result::Result<i64, FactError> {
        Err(FactError::new(self.key, name, FactProblem::NotNumber))
    }
    fn flag(&self, name: &str) -> std::result::Result<bool, FactError> {
        let x = self.list.iter().find(|(n, x)| *n == name && !x.is_null());
        rtemis_r8::diagnostic::messages::flag_of(self.key, name, x.map(|(_, x)| x.as_bool()))
    }
    fn one_string(&self, name: &str) -> std::result::Result<Option<String>, FactError> {
        Ok(self.one(name).ok().flatten().flatten())
    }
    fn optional_string(&self, name: &str) -> std::result::Result<Option<String>, FactError> {
        Ok(self.one(name)?.flatten().filter(|t| !t.is_empty()))
    }
    fn optional_strings(&self, name: &str) -> std::result::Result<Vec<Option<String>>, FactError> {
        Ok(self.texts(name)?.unwrap_or_default())
    }
    fn counts(&self, name: &str) -> std::result::Result<Vec<i64>, FactError> {
        self.count(name).map(|n| vec![n])
    }
}

/// The record of the message `key` of a file from its facts, as R raises it with
/// `.raise()` (`rtemis_r8_io::records::from_facts()`): an argument of a
/// read or a write that does not apply, or a file that does not read; a key
/// or a fact that the core refuses gives the record of code `internal`.
///
/// @param key Character: The record's code.
/// @param facts List: The facts, by name; `received` is the JSON text of
///   `.received_json()`.
/// @return Character: The record's JSON text.
/// @keywords internal
/// @noRd
#[extendr]
fn io_record(key: &str, facts: List) -> String {
    let s = rtemis_r8::problem::RSyntax;
    let facts = Facts { key, list: &facts };
    let d = rtemis_r8_io::records::from_facts(key, &facts, &s);
    record_json(&d.unwrap_or_else(|e| e.record(&s)))
}

/// The lines of the message of a read of a table from a file
/// (`rtemis_r8_io::message::table_read()`): the file, the type of the value,
/// its rows and columns, the time of the read from 0.2 s, and the lines of
/// the inference.
///
/// @param label Character: The name of the file.
/// @param value Optional character: The qualified name of the table type, or
///   `NULL` for a raven.
/// @param rows,columns Double: The rows and the columns of the value.
/// @param seconds Double: The time of the read.
/// @param inference Character: The lines of the inference, as the read gives
///   them.
/// @return Character.
/// @keywords internal
/// @noRd
#[extendr]
fn table_read_message(
    label: &str,
    value: Robj,
    rows: f64,
    columns: f64,
    seconds: f64,
    inference: Vec<String>,
) -> Vec<String> {
    rtemis_r8_io::message::table_read(
        label,
        value.as_str(),
        rows as u64,
        columns as u64,
        seconds,
        &inference,
    )
}

/// The lines of the message of `r8set_types()` where it inferred a column of text
/// (`rtemis_r8_io::message::types_set()`): the table, its rows, and the lines
/// of the inference.
///
/// @param label Character: The table, as the call writes it.
/// @param rows Double: The rows of the table.
/// @param inference Character: The lines of the inference, as the read gives
///   them.
/// @return Character, or `NULL` where `inference` is empty.
/// @keywords internal
/// @noRd
#[extendr]
fn types_set_message(label: &str, rows: f64, inference: Vec<String>) -> Robj {
    match rtemis_r8_io::message::types_set(label, rows as u64, &inference) {
        Some(lines) => lines.into(),
        None => ().into(),
    }
}

/// The description of the file of a read in a record, as `.received_json()`
/// describes an object in JSON (`rtemis_r8_io::records::file()`).
///
/// @param label Character: The name of the file.
/// @param rows,columns Double: The rows and the columns of the file.
/// @return Character: The JSON text.
/// @keywords internal
/// @noRd
#[extendr]
fn file_received(label: &str, rows: f64, columns: f64) -> String {
    rtemis_r8_io::records::file(label, rows as u64, columns as u64)
        .to_json()
        .to_string()
}

/// The record of the lines of another width than the header
/// (`lines_unequal`).
///
/// @param label Character: The name of the file.
/// @param width Integer: The cells of the header.
/// @param lines List: `line` and `cells` of the first lines, and `all`, their number.
/// @return Character: The record's JSON text.
/// @keywords internal
/// @noRd
#[extendr]
fn lines_record(label: &str, width: i32, lines: List) -> String {
    let (line, cells) = (
        column_numbers(&lines, "line"),
        column_numbers(&lines, "cells"),
    );
    let all = column_numbers(&lines, "all")
        .first()
        .copied()
        .unwrap_or(0.0);
    let shown: Vec<(u64, usize)> = line
        .iter()
        .zip(&cells)
        .map(|(&l, &c)| (l as u64, c as usize))
        .collect();
    record_json(&rtemis_r8::diagnostic::Diagnostic::condition(
        &rtemis_r8_io::records::FileState::LinesUnequal {
            file: label.to_string(),
            width: width.max(0) as usize,
            lines: shown,
            other: all as u64,
        },
        &rtemis_r8::problem::RSyntax,
    ))
}

/// The lines that a report of a file adds to those of its check.
///
/// @param other_lines Double: The lines of another width.
/// @param unread,columns,replaced,recoded List: The columns of the report's tables.
/// @return Character: Lines.
/// @keywords internal
/// @noRd
#[extendr]
fn file_report_lines(
    other_lines: f64,
    unread: List,
    columns: List,
    replaced: List,
    recoded: List,
) -> Vec<String> {
    let (column, text) = (
        column_texts(&recoded, "column"),
        column_texts(&recoded, "text"),
    );
    let (value, cells) = (
        column_texts(&recoded, "value"),
        column_numbers(&recoded, "cells"),
    );
    let recoded: Vec<rtemis_r8_io::message::RecodedRow> = (0..column.len())
        .map(|i| rtemis_r8_io::message::RecodedRow {
            column: column[i].clone().unwrap_or_default(),
            text: text[i].clone().unwrap_or_default(),
            value: value[i].clone().unwrap_or_default(),
            cells: cells[i] as u64,
        })
        .collect();
    rtemis_r8_io::message::file_report(
        other_lines as u64,
        &unread_rows(&unread),
        &column_rows(&columns),
        &replaced_rows(&replaced),
        &recoded,
    )
}

/// The lines of the report of an inference.
///
/// @param rows Double: The rows of the table.
/// @param columns,replaced,unread List: The columns of the report's tables.
/// @return Character: Lines.
/// @keywords internal
/// @noRd
#[extendr]
fn inference_report_lines(rows: f64, columns: List, replaced: List, unread: List) -> Vec<String> {
    rtemis_r8_io::message::inference_report(
        rows as u64,
        &column_rows(&columns),
        &replaced_rows(&replaced),
        &unread_rows(&unread),
    )
}

extendr_module! {
    mod records;
    fn unread_record;
    fn io_record;
    fn table_read_message;
    fn types_set_message;
    fn file_received;
    fn lines_record;
    fn file_report_lines;
    fn inference_report_lines;
}

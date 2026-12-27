//! The records and the lines of the messages of a file, worded by
//! `rtemis_r8_io` from R's facts and lists.

use extendr_api::prelude::*;
use rtemis_r8::diagnostic::messages::{FactError, FactProblem, FactSource};
use rtemis_r8_io::format::Format;
use rtemis_r8_io::records::FileState;
use rtemis_r8_io::{Encoding, Kind};

use super::vectors::{NA_INTEGER, factors};
use crate::diagnostic::{received_of, record_r};
use crate::utf8::{Utf8, Utf8s};

/// The refusal of a file that does not read, `file_unreadable`, for the
/// reader's reason `why`; `encoding`, where its text is in another encoding.
pub(super) fn unreadable(label: &str, why: String, encoding: bool) -> Robj {
    state_refusal(&FileState::Unreadable {
        file: label.to_string(),
        why,
        encoding,
    })
}

/// The refusal of a file in the state `state`.
pub(super) fn state_refusal(state: &FileState) -> Robj {
    record_refusal(
        "file",
        &rtemis_r8::diagnostic::Diagnostic::condition(state, &rtemis_r8::problem::RSyntax),
    )
}

/// What is refused as a record: its kind and the record, which R raises with
/// `r8_raise()`.
pub(super) fn record_refusal(kind: &str, d: &rtemis_r8::diagnostic::Diagnostic) -> Robj {
    list!(refused = kind, record = record_r(d)).into()
}

/// The record of a refusal in R's syntax.
fn record_of(r: &rtemis_r8_io::records::IoRefusal) -> List {
    record_r(&rtemis_r8::diagnostic::Diagnostic::refusal(
        r,
        &rtemis_r8::problem::RSyntax,
    ))
}

/// A refusal in place of a decision: `list(record =)`, which R raises with
/// `r8_raise()`.
fn refused(r: &rtemis_r8_io::records::IoRefusal) -> List {
    list!(record = record_of(r))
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

/// The first row of each text of a list of columns: `first_row`, or the first
/// of its `rows`.
fn first_rows(l: &List) -> Vec<f64> {
    let first = |rows: Robj| {
        let row = rows.as_integer_slice().and_then(|s| s.first().copied());
        row.map_or(f64::NAN, f64::from)
    };
    match rview_element(l, "rows") {
        rows if rows.is_null() => column_numbers(l, "first_row"),
        rows => (rows.as_list().into_iter())
            .flat_map(|l| l.values().collect::<Vec<_>>())
            .map(first)
            .collect(),
    }
}

fn unread_rows(l: &List) -> Vec<rtemis_r8_io::message::UnreadRow> {
    let (column, text) = (column_texts(l, "column"), column_texts(l, "text"));
    let cells = column_numbers(l, "cells");
    let first = first_rows(l);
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
            text: text[i].clone(),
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

/// The record of what a read of a file or a table does not read
/// (`rtemis_r8_io::outcome::Outcome::failure()`): lines of another width than
/// the header, or the texts that do not read, with the call that gives a
/// report as the suggestion.
///
/// @param label Character: The name of the file or the table.
/// @param type_name Optional character: The type, or `NULL` for none.
/// @param read List: What the read gives; without its `unread`, a failure of
///   the lines alone.
/// @param limits Double: The two factors of `limits` in the call, the factor
///   below first, each `NA` where the call gives none.
/// @param received The table that the call takes, which the line Received
///   describes, or `NULL` for the file `label`.
/// @param report Character: The call that gives a report, `"infer_file"`,
///   `"check_file"`, or `"infer_table"`, then the code of its arguments; or
///   empty for none.
/// @return `NULL` where every cell reads, or the record, which `r8_raise()`
///   raises.
/// @keywords internal
/// @noRd
#[extendr]
fn read_failure(
    label: Utf8,
    type_name: Robj,
    read: List,
    limits: Robj,
    received: Robj,
    report: Utf8s,
) -> Robj {
    use rtemis_r8_io::outcome::{Outcome, ReportCall};
    let number = |l: &List, name: &str| column_numbers(l, name).first().copied().unwrap_or(0.0);
    let part = |name: &str| rview_element(&read, name).as_list().unwrap_or_default();
    let lines = part("lines");
    let type_name = Utf8::try_from(&type_name).ok();
    let outcome = Outcome {
        label: &label,
        type_name: type_name.as_deref(),
        rows: number(&read, "rows") as u64,
        columns: rview_element(&read, "columns").len() as u64,
        width: number(&lines, "width") as usize,
        lines: column_numbers(&lines, "line")
            .iter()
            .zip(column_numbers(&lines, "cells"))
            .map(|(&l, c)| (l as u64, c as usize))
            .collect(),
        other_lines: number(&lines, "all") as u64,
        unread: unread_rows(&part("unread")),
        limits: factors(&limits),
    };
    let report = match &report[..] {
        [kind, file] if kind == "infer_file" => Some(ReportCall::InferFile { file }),
        [kind, file, ty] if kind == "check_file" => Some(ReportCall::CheckFile { file, ty }),
        [kind, table] if kind == "infer_table" => Some(ReportCall::InferTable { table }),
        _ => None,
    };
    let received = (!received.is_null()).then(|| received_of(unsafe { received.get() }));
    outcome
        .failure(received, report, &rtemis_r8::problem::RSyntax)
        .map_or(().into(), |d| record_r(&d).into())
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
/// `r8_raise()` (`rtemis_r8_io::records::from_facts()`): an argument of a
/// read or a write that does not apply, or a file that does not read; a key
/// or a fact that the core refuses gives the record of code `internal`.
///
/// @param key Character: The record's code.
/// @param facts List: The facts, by name; `received` is the object at
///   fault, which the line Received describes.
/// @return List: The record, which `r8_raise()` raises.
/// @keywords internal
/// @noRd
#[extendr]
fn io_record(key: &str, facts: List) -> List {
    let s = rtemis_r8::problem::RSyntax;
    let received = (facts.iter())
        .find(|(n, _)| *n == "received")
        .map(|(_, x)| received_of(unsafe { x.get() }));
    let facts = Facts { key, list: &facts };
    let d = rtemis_r8_io::records::from_facts(key, &facts, received.as_ref(), &s);
    record_r(&d.unwrap_or_else(|e| e.record(&s)))
}

/// The form of a table file, from its name and the arguments of the call
/// (`rtemis_r8_io::format::file_form()`).
///
/// @param file Character: The file's name.
/// @param write Logical: Whether the call writes the file.
/// @param format,delimiter,encoding The arguments, any object.
/// @param header Optional logical: Whether the first line holds the names of the columns.
/// @param na_quoted Logical: Whether a quoted cell is read as an unquoted one.
/// @param descriptor Logical: Whether a write writes a descriptor.
/// @return List: `format`, and, of a CSV or TSV file, `delimiter`, an
///   integer, or `NULL` where the read finds it, and `encoding`; `argument` and `values`, where
///   `format` or `encoding` is none of its names, `values`; or `record`, the
///   refusal, which `r8_raise()` raises.
/// @keywords internal
/// @noRd
#[allow(clippy::too_many_arguments)]
#[extendr]
fn table_file_form(
    file: Robj,
    write: bool,
    format: Robj,
    delimiter: Robj,
    encoding: Robj,
    header: Robj,
    na_quoted: bool,
    descriptor: bool,
) -> extendr_api::Result<List> {
    use rtemis_r8_io::format::{Access, FileForm, FormArguments, file_form};
    let name = Utf8::try_from(&file)?;
    let text = |x: &Robj| (!x.is_null()).then(|| Utf8::try_from(x).ok());
    let separator = text(&delimiter);
    let of_format = text(&format).map(|t| t.and_then(|t| Format::from_name(&t)));
    if of_format == Some(None) {
        let values = Format::ALL.map(Format::name);
        return Ok(list!(argument = "format", values = values));
    }
    let of_encoding = text(&encoding).map(|t| t.and_then(|t| Encoding::from_name(&t)));
    if of_encoding == Some(None) {
        let values = Encoding::ALL.map(Encoding::name);
        return Ok(list!(argument = "encoding", values = values));
    }
    let given = FormArguments {
        format: of_format.flatten(),
        header: header.as_bool(),
        delimiter: separator.as_ref().map(|t| t.as_deref().unwrap_or("")),
        encoding: of_encoding.flatten(),
        na_quoted: Some(na_quoted),
        descriptor,
    };
    let quoted = Robj::from(na_quoted);
    let received = |argument: &str| {
        let x = match argument {
            "delimiter" => &delimiter,
            "encoding" => &encoding,
            "header" => &header,
            "na_quoted" => &quoted,
            _ => &file,
        };
        received_of(unsafe { x.get() })
    };
    let access = if write { Access::Write } else { Access::Read };
    Ok(match file_form(&name, access, given, &received) {
        Ok(FileForm::Parquet) => list!(format = Format::Parquet.name()),
        Ok(FileForm::Delimited {
            format,
            delimiter,
            encoding,
            ..
        }) => list!(
            format = format.name(),
            delimiter = delimiter.map_or_else(|| Robj::from(()), |d| i32::from(d).into()),
            encoding = encoding.name()
        ),
        Err(r) => refused(&r),
    })
}

/// Where a read of a table file looks for its descriptor, and how a read by
/// it takes the cells (`rtemis_r8_io::descriptor::descriptor_place()`,
/// `DescribedCells`). R looks at the disk.
///
/// @param path Character: The path of the file.
/// @param format Character \{"csv", "tsv", "parquet"\}: Its format.
/// @param descriptor The argument `descriptor`, any object: `TRUE`, `FALSE`, or
///   the path of a `.r8h` file.
/// @return `NULL` for a read of the cells alone; `list(record =)`, the refusal
///   of another `descriptor`, which `r8_raise()` raises; or a list: `path`, the
///   `.r8h` file, or `NULL` for the key `r8` of the Parquet file; `named`,
///   whether the call names the file; and `na_strings`, `na_quoted`, and
///   `limit`, as `read_file()` takes them.
/// @keywords internal
/// @noRd
#[extendr]
fn table_descriptor_place(path: Utf8, format: Robj, descriptor: Robj) -> extendr_api::Result<Robj> {
    use rtemis_r8_io::descriptor::{
        DescribedCells, DescriptorChoice, DescriptorPlace, descriptor_place,
    };
    let text = Utf8::try_from(&descriptor).ok();
    let choice = match (&text, descriptor.as_bool()) {
        (Some(d), _) => DescriptorChoice::File(d),
        (None, Some(true)) => DescriptorChoice::Own,
        (None, Some(false)) => DescriptorChoice::Ignored,
        (None, None) => {
            let r = rtemis_r8_io::records::IoRefusal::DescriptorInvalid {
                received: received_of(unsafe { descriptor.get() }),
            };
            return Ok(refused(&r).into());
        }
    };
    let format = Utf8::try_from(&format)
        .ok()
        .and_then(|f| Format::from_name(&f))
        .ok_or(extendr_api::Error::ExpectedString(format))?;
    let (path, named) = match descriptor_place(&path, format, choice) {
        None => return Ok(().into()),
        Some(DescriptorPlace::File { path, named }) => (Robj::from(path), named),
        Some(DescriptorPlace::Key) => (().into(), false),
    };
    let cells = DescribedCells::of(format);
    Ok(list!(
        path = path,
        named = named,
        na_strings = cells.missing.to_vec(),
        na_quoted = cells.na_quoted,
        limit = cells.limit as i32
    )
    .into())
}

/// The refusal of the first argument of a read of the cells that a read by a
/// descriptor is given (`rtemis_r8_io::descriptor::refused_argument()`).
///
/// @param given Named list: The arguments that the call states, by name.
/// @param file Character: The file's name.
/// @param named Optional character: The name of the `.r8h` file, or `NULL` for
///   the key `r8` of a Parquet file.
/// @return `NULL`, or the record, which `r8_raise()` raises.
/// @keywords internal
/// @noRd
#[extendr]
fn descriptor_argument(given: List, file: Utf8, named: Robj) -> Robj {
    use rtemis_r8::r8d::Found;
    let named = Utf8::try_from(&named).ok();
    let found = named.as_deref().map_or(Found::Key, Found::File);
    let names: Vec<&str> = given.iter().map(|(n, _)| n).collect();
    let received = |argument: &str| {
        let x = given.iter().find(|(n, _)| *n == argument).map(|(_, x)| x);
        let x = x.unwrap_or_default();
        let flag = x.as_bool().filter(|_| x.len() == 1);
        rtemis_r8::diagnostic::Received {
            text: flag.map(|v| if v { "TRUE" } else { "FALSE" }.to_string()),
            ..received_of(unsafe { x.get() })
        }
    };
    match rtemis_r8_io::descriptor::refused_argument(&names, &file, found, &received) {
        None => ().into(),
        Some(r) => record_of(&r).into(),
    }
}

/// The record `file_read` of the line of a read of a table from a file
/// (`rtemis_r8::r8d::read_message()`): the file, the type of the value, its
/// rows and columns, the time of the read from 0.2 s, and the lines of the
/// inference.
///
/// @param label Character: The name of the file.
/// @param value Optional character: The qualified name of the table type, or
///   `NULL` for a raven.
/// @param rows,columns Double: The rows and the columns of the value.
/// @param seconds Double: The time of the read.
/// @param inference Character: The lines of the inference, as the read gives
///   them.
/// @return List: The record, which `.message()` signals.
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
) -> List {
    let shape = Some((rows as u64, columns as u64));
    let value = value.as_str();
    let d = rtemis_r8::r8d::read_message(label, value, None, shape, None, seconds, &inference);
    record_r(&d)
}

/// The record `types_inferred` of the line of `r8set_types()` where it inferred
/// a column of text (`rtemis_r8_io::message::types_inferred()`): the table, its
/// rows, and the lines of the inference.
///
/// @param label Character: The table, as the call writes it.
/// @param rows Double: The rows of the table.
/// @param inference Character: The lines of the inference, as the read gives
///   them.
/// @return List: The record, which `.message()` signals, or `NULL` where
///   `inference` is empty.
/// @keywords internal
/// @noRd
#[extendr]
fn types_inferred_message(label: &str, rows: f64, inference: Vec<String>) -> Robj {
    match rtemis_r8_io::message::types_inferred(label, rows as u64, &inference) {
        Some(d) => record_r(&d).into(),
        None => ().into(),
    }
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
        &rtemis_r8::problem::RSyntax,
    )
}

/// How the cells that do not read enter the rules and the problems of a check
/// (`rtemis_r8_io::report::merge_unread()`).
///
/// @param rules Character: The rules of the check.
/// @param problems List: `rule`, `columns`, `code`, and `row` of its problems.
/// @param read List: What the read gives, with `unread` and `cells`.
/// @param declared List: What R's `declared_columns()` gives.
/// @param limit Integer: The problems listed for each rule.
/// @return List: `failed`, the failures that each rule gains; `problems`, the
///   places of the report's problems among those of the check and then
///   `read$cells`; and `message`, what is said of each of these cells.
/// @keywords internal
/// @noRd
#[extendr]
fn unread_merged(rules: Utf8s, problems: List, read: List, declared: List, limit: i32) -> List {
    use rtemis_r8::report::is_of_rule;
    use rtemis_r8_io::report::{CheckedProblem, UnreadCells, merge_unread, unread_message};
    let part = |name: &str| rview_element(&read, name).as_list().unwrap_or_default();
    let (unread, cells) = (part("unread"), part("cells"));
    let declaring = super::declared::Declaring::of(&declared.into());
    let declared = declaring.by_name();
    // The columns of the texts, whose order is that of their columns.
    let columns = column_texts(&unread, "column");
    let mut totals: Vec<UnreadCells<'_>> = Vec::new();
    for (column, n) in columns
        .iter()
        .flatten()
        .zip(column_numbers(&unread, "cells"))
    {
        match totals.last_mut().filter(|t| t.column == column) {
            Some(t) => t.cells += n as u64,
            None => totals.push(UnreadCells {
                column,
                cells: n as u64,
                optional: declared.get(column.as_str()).is_some_and(|c| c.optional),
            }),
        }
    }
    let texts = |name: &str| column_texts(&problems, name);
    let (rule, of, codes) = (texts("rule"), texts("columns"), texts("code"));
    let checked: Vec<CheckedProblem<'_>> = (rule.iter().zip(of.iter().zip(&codes)))
        .zip(column_numbers(&problems, "row"))
        .map(|((rule, (columns, code)), row)| CheckedProblem {
            rule: rule.as_deref().unwrap_or_default(),
            of_rule: is_of_rule(
                columns.as_deref().unwrap_or_default(),
                code.as_deref().unwrap_or_default(),
            ),
            row: (!row.is_nan()).then_some(row as u64),
        })
        .collect();
    let at = column_texts(&cells, "column");
    let listed: Vec<(&str, u64)> = (at.iter().flatten().map(String::as_str))
        .zip(column_numbers(&cells, "row"))
        .map(|(column, row)| (column, row as u64))
        .collect();
    let messages: std::collections::HashMap<&str, &'static str> = totals
        .iter()
        .filter_map(|t| {
            let kind = Kind::of_declared(declared.get(t.column)?);
            Some((t.column, unread_message(&kind)))
        })
        .collect();
    let rules: Vec<&str> = rules.iter().map(String::as_str).collect();
    let limit = usize::try_from(limit).unwrap_or(0);
    let merged = merge_unread(&rules, &checked, &totals, &listed, limit);
    list!(
        failed = merged.failed.iter().map(|&n| n as i32).collect::<Vec<_>>(),
        problems = merged
            .problems
            .iter()
            .map(|&i| i as i32 + 1)
            .collect::<Vec<_>>(),
        message = listed
            .iter()
            .map(|(column, _)| messages.get(column).copied().unwrap_or_default())
            .collect::<Vec<_>>()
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
        &rtemis_r8::problem::RSyntax,
    )
}

extendr_module! {
    mod records;
    fn read_failure;
    fn io_record;
    fn table_file_form;
    fn table_descriptor_place;
    fn descriptor_argument;
    fn table_read_message;
    fn types_inferred_message;
    fn file_report_lines;
    fn unread_merged;
    fn inference_report_lines;
}

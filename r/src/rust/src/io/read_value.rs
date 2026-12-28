//! The reads of a file as a value of R and for its report: `rtemis_r8_io::ReadCall` reads, checks, and makes the
//! table, and this module gives it R's arguments and R the value, whose columns it frees one
//! by one as their vectors are made.

use std::path::Path;
use std::sync::Arc;

use extendr_api::Result;
use extendr_api::prelude::*;
use rtemis_r8::ir::{FieldType, Logic};
use rtemis_r8::name::QualifiedName;
use rtemis_r8::rules::TypeLookup;
use rtemis_r8::table::owned::{Error, Table, TableError, TableType};
use rtemis_r8_io::arguments::{InferTypes, recode_value};
use rtemis_r8_io::format::Format;
use rtemis_r8_io::memory::{Layout, Source};
use rtemis_r8_io::outcome::ReportCall;
use rtemis_r8_io::records::IoRefusal;
use rtemis_r8_io::{
    Categoricals, ColumnSpec, Encoding, Kind, ReadCall, ReadMessage, ReadTableOptions,
};

use super::read::{admitted, condition_of, read_to_list, settings_of};
use super::records::{argument_record, record_refusal};
use super::vectors::{factors, named_elements, non_na_strings, scalar, strings, vector};
use crate::declare::registry;
use crate::diagnostic::{received_of, record_r};
use crate::interrupt::interruptible_if;
use crate::rview::{element, refusal_syntax};

/// The type of the argument `type`, a registered table type or a `type_table()`, which R
/// checks, or the refusal of a type that the registry lacks.
fn type_of(x: &Robj) -> std::result::Result<Option<TableType>, Robj> {
    if x.is_null() {
        return Ok(None);
    }
    let ty = match crate::fieldtype::field_type(unsafe { x.get() }) {
        Ok(FieldType::Named { name }) => registry().snapshot().table_type(&name),
        Ok(ty) => Ok(TableType::unnamed(&ty).unwrap_or_else(|| unreachable!())),
        Err(_) => unreachable!(),
    };
    ty.map(Some)
        .map_err(|e| record_refusal("read", &e.diagnostic(&refusal_syntax())))
}

/// The options that `given` states, a list by the names of R's arguments in which `NULL` is
/// an argument that the call leaves out, or the refusal of a value of `recode_in`.
fn options_of(
    given: &List,
    ty: Option<&TableType>,
    filter: Option<Logic>,
) -> std::result::Result<ReadTableOptions, Robj> {
    let given = Robj::from(given.clone());
    let of = |name: &str| Some(element(&given, name)).filter(|x| !x.is_null());
    let text = |name: &str| of(name).and_then(|x| x.as_str().map(str::to_string));
    let flag = |name: &str| of(name).and_then(|x| x.as_bool());
    let by_column = |name: &str| of(name).map_or_else(Vec::new, |x| named_elements(&x));
    let mut o = ReadTableOptions::default();
    if let Some(x) = of("columns") {
        o = o.columns(non_na_strings(&x));
    }
    if let Some(rule) = filter {
        o = o.filter(rule);
    }
    if let Some(format) = text("format").and_then(|x| Format::from_name(&x)) {
        o = o.format(format);
    }
    if let Some(header) = flag("header") {
        o = o.header(header);
    }
    if let Some(delimiter) = text("delimiter") {
        o = o.delimiter(delimiter);
    }
    if let Some(encoding) = text("encoding").and_then(|x| Encoding::from_name(&x)) {
        o = o.encoding(encoding);
    }
    let infer = text("infer_types").and_then(|x| InferTypes::from_name(&x));
    if let Some(infer) = infer {
        o = o.infer_types(infer);
    }
    if let Some(x) = of("missing_strings") {
        o = o.missing_strings(non_na_strings(&x));
    }
    for (column, x) in by_column("missing_strings_in") {
        o = o.missing_strings_in(column, non_na_strings(&x));
    }
    if let Some(missing_if_quoted) = flag("missing_if_quoted") {
        o = o.missing_if_quoted(missing_if_quoted);
    }
    if let Some(x) = of("limits") {
        o = o.limits(factors(&x));
    }
    for (column, x) in by_column("limits_in") {
        o = o.limits_in(column, factors(&x));
    }
    let categoricals = of("categoricals").and_then(|x| x.as_integer_vector());
    let most = |i: usize| {
        let of = categoricals.as_ref().and_then(|c| c.get(i).copied());
        of.and_then(|n| usize::try_from(n).ok()).unwrap_or(0)
    };
    let categoricals = Categoricals::new(most(0), most(1));
    o = o.categoricals(categoricals);
    if let Some(x) = of("keep_text_in") {
        o = o.keep_text_in(non_na_strings(&x));
    }
    if let Some(zone) = text("time_zone") {
        o = o.time_zone(zone);
    }
    o = match (flag("descriptor"), text("descriptor"), of("descriptor")) {
        (Some(own), ..) => o.descriptor(own),
        (_, Some(path), _) => o.descriptor_file(path),
        (.., Some(other)) => {
            let received = received_of(unsafe { other.get() });
            return Err(argument_record(&IoRefusal::DescriptorInvalid { received }));
        }
        _ => o,
    };
    // A value of `recode_in` is one of its column's kind; the read refuses `categoricals`
    // that `infer_types` does not admit.
    let undeclared = infer.unwrap_or(InferTypes::Strict);
    let undeclared = undeclared.kind(categoricals, Source::File);
    let undeclared = undeclared.unwrap_or(Kind::Infer);
    let declared = ty.map_or(&[][..], |t| &t.def().columns);
    for (column, x) in by_column("recode_in") {
        let of = rtemis_r8::declared::of_columns(declared).find(|c| c.name == column);
        let kind = of.as_ref().map(|c| ColumnSpec::of_declared(c).kind);
        let kind = kind.unwrap_or_else(|| undeclared.clone());
        let mut values = Vec::new();
        for (i, text) in x.names().into_iter().flatten().enumerate() {
            let value = recode_value(&column, text, scalar(&x, i, &kind), &kind);
            let value = value.map_err(|r| argument_record(&*r))?;
            if kind != Kind::Infer {
                admitted(&column, text, &x, i, &value, of.as_ref().map(|c| c.ty))?;
            }
            values.push((text.to_string(), value));
        }
        o = o.recode_in(column, values);
    }
    Ok(o)
}

/// What R gets for the refusal `e` of a read as `ty`: the problems of the table under its
/// type, as a constructor gives them, whose suggestions correct a `type_table()` in the
/// user's call, or a record.
fn refusal_of(e: &Error, ty: Option<&TableType>) -> Result<Robj> {
    match e.why() {
        TableError::Invalid(errors) => match ty.filter(|t| t.is_unnamed()) {
            Some(ty) => {
                let columns = rtemis_r8::declared::of_columns(&ty.def().columns);
                let types = columns
                    .map(|c| (c.name.to_string(), c.ty.clone()))
                    .collect();
                let errors = crate::caller::with_table_type("R8::read_table", errors, &types);
                crate::construct::problems(&errors)
            }
            None => crate::construct::problems(errors),
        },
        _ => Ok(record_refusal("read", &e.diagnostic(&refusal_syntax()))),
    }
}

/// The value of `table`, under the registered declaration of its type or the one that a
/// descriptor holds, and the message `said` of the read, with a line on that declaration.
/// Each column is freed once its vector is made.
fn value_of(table: Table, said: &ReadMessage) -> Result<(Robj, Robj)> {
    let ty = table.table_type().clone();
    let q: &QualifiedName = ty.name();
    let docs = registry().snapshot();
    let is_registered = docs.find(q).is_some()
        && crate::construct::registry_declaration_hash(q, &*docs) == ty.hash();
    let rows = table.rows() as u64;
    let names = Arc::clone(table.names());
    let names: Vec<&str> = names.iter().collect();
    let meta = table.metadata().as_ref().clone();
    let columns = table.into_columns().into_iter();
    let columns = columns.map(|c| vector(&c)).collect::<Result<Vec<_>>>()?;
    let width = columns.len() as u64;
    let list = Robj::from(List::from_values(columns));
    let names = strings(names.len(), |i| Some(names[i]));
    // SAFETY: a call of R runs on its main thread, and `list` and `names` are protected.
    let x = unsafe {
        let (list, names) = (list.get(), names.get());
        match is_registered {
            true => crate::table::value_of_list(q, list, names, meta, &*docs, rows),
            false => {
                let own = ty.snapshot();
                crate::table::value_under(q, ty.hash(), list, names, meta, &own, rows)
            }
        }
    }?;
    let line = crate::r8d::declaration_line(unsafe { x.get() }, q, &docs);
    let said = said.record(&ty, (rows, width), line, &refusal_syntax());
    Ok((x, record_r(&said).into()))
}

/// Reads a CSV, TSV, or Parquet file as a value, by `rtemis_r8_io::ReadCall`.
///
/// @param path Character: The file.
/// @param label Character: The file as the call of the user names it.
/// @param type Optional: A registered table type, or a `type_table()`, whose value is a raven
///   with its types, facts, and rules.
/// @param given List: The arguments that the call states, checked by R and by their names in
///   `r8read_table()`, `NULL` for one that it leaves out: `limits` and the elements of
///   `limits_in` as the factors below and above, and `categoricals` as the levels of a column
///   of text and of integer codes.
/// @param filter Optional `rule()`: The condition of the rows to read.
/// @param limit Integer: The cells that do not read that a report lists for each column.
/// @param report Character: The code of the arguments `file` and, with a type, `type`, for
///   the call that gives a report.
/// @param memory_limit Optional double: The setting `memory_limit`, as `.memory_limit()`
///   gives it.
/// @return List: `value`; `notes`, the records of what the call has to state; and `message`,
///   that of the read; or `refused` and `record`, with `read`, what was read, for a report where cells
///   do not read as `type` declares; or the problems of the table under `type`.
/// @keywords internal
/// @noRd
#[extendr]
#[allow(clippy::too_many_arguments)]
fn read_table_value(
    path: &str,
    label: &str,
    r#type: Robj,
    given: List,
    filter: Robj,
    limit: i32,
    report: Robj,
    memory_limit: Robj,
) -> Result<Robj> {
    interruptible_if(true, move || {
        let s = refusal_syntax();
        let ty = or_refused!(type_of(&r#type));
        let filter = or_refused!(condition_of(&filter));
        let reports = ty.is_some() && filter.is_none();
        let mut options = or_refused!(options_of(&given, ty.as_ref(), filter));
        if reports {
            options = options.report(usize::try_from(limit).unwrap_or(0));
        }
        let settings = settings_of(&memory_limit);
        let call = ReadCall {
            function: "R8::read_table",
            path: Path::new(path),
            label,
            ty: ty.as_ref(),
            options: &options,
        };
        let mut read = match call.cells(&settings) {
            Ok(read) => read,
            Err(e) => return refusal_of(&e, ty.as_ref()),
        };
        let code = non_na_strings(&report);
        let report = match &code[..] {
            [file] => Some(ReportCall::InferFile { file }),
            [file, ty] => Some(ReportCall::CheckFile { file, ty }),
            _ => None,
        };
        if let Some(failed) = read.failure(report) {
            let record = record_r(&failed.diagnostic(&s));
            let read = match reports {
                true => {
                    let (header, specs, columns, form) = read.into_read();
                    read_to_list(&header, &specs, columns, true, None, form)?
                }
                false => ().into(),
            };
            return Ok(list!(refused = "cells", record = record, read = read).into());
        }
        if let Err(r) = read.admit(Layout::R) {
            return Ok(record_refusal("memory", &r.diagnostic(&s)));
        }
        let (table, notes, said) = match read.into_table_and_message(&settings) {
            Ok(made) => made,
            Err(e) => return refusal_of(&e, ty.as_ref()),
        };
        let messages = notes.diagnostics(&s);
        let notes = List::from_values(messages.iter().map(record_r));
        let (value, message) = value_of(table, &said)?;
        Ok(list!(value = value, notes = notes, message = message).into())
    })
}

/// Reads a CSV, TSV, or Parquet file for its report, with the cells that do not read as
/// missing cells.
///
/// @param path,label,type,given,filter,memory_limit As `read_table_value()` takes them.
/// @param limit Integer: The cells that do not read that each column lists.
/// @return List: What was read, with `memory`, the record of the message `memory_share`, or
///   `NULL`; or `refused` and `record`.
/// @keywords internal
/// @noRd
#[extendr]
fn read_table_cells(
    path: &str,
    label: &str,
    r#type: Robj,
    given: List,
    filter: Robj,
    limit: i32,
    memory_limit: Robj,
) -> Result<Robj> {
    interruptible_if(true, move || {
        let s = refusal_syntax();
        let ty = or_refused!(type_of(&r#type));
        let filter = or_refused!(condition_of(&filter));
        let options = or_refused!(options_of(&given, ty.as_ref(), filter));
        let options = options.report(usize::try_from(limit).unwrap_or(0));
        let call = ReadCall {
            function: "R8::check_file",
            path: Path::new(path),
            label,
            ty: ty.as_ref(),
            options: &options,
        };
        let mut read = match call.cells(&settings_of(&memory_limit)) {
            Ok(read) => read,
            Err(e) => return refusal_of(&e, ty.as_ref()),
        };
        if let Err(r) = read.admit(Layout::R) {
            return Ok(record_refusal("memory", &r.diagnostic(&s)));
        }
        let share = read.memory_share().map(|m| record_r(&m.record(&s)));
        let (header, specs, columns, form) = read.into_read();
        read_to_list(&header, &specs, columns, true, share, form)
    })
}

extendr_module! {
    mod read_value;
    fn read_table_cells;
    fn read_table_value;
}

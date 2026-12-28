//! The reads of delimited files and of the vectors of a table in memory, and the
//! list that a read gives R.

use std::collections::HashSet;
use std::path::Path;

use extendr_api::Result;
use extendr_api::prelude::*;
use rtemis_r8::canonical::{date_text, datetime_text};
use rtemis_r8::ir::{FieldType, Logic};
use rtemis_r8::memory::MemoryLimit;
use rtemis_r8::metadata::ColumnKind;
use rtemis_r8::table::owned::{OwnedColumn, Settings};
use rtemis_r8_io::arguments::{
    Held, InferTypes, NamedColumns, column_not_read, is_read, keep_text_refusal,
    recode_not_admitted, recode_value, recoded_type, text_column_exists, unknown_column,
};
use rtemis_r8_io::memory::{Layout, MemoryRefused, ReadMemory, Source};
use rtemis_r8_io::{
    Categoricals, ColumnSpec, ColumnsRead, Condition, Csv, Encoding, Header, KeptRows, Kind,
    Limits, NotKept, NotLoaded, NotRead, Placed, ReadError, ReadOptions, Replacement, Scalar,
    StatedForm, TextForm, Zone, decode, load_bytes, number_text, read_stored, text_form,
};

use super::declared::Declaring;
use super::records::{argument_record, header_refusal, record_refusal, state_refusal, unreadable};
use super::vectors::{
    Form, Vector, factors, named_elements, non_na_strings, scalar, strings, texts, vector,
};
use crate::interrupt::interruptible_if;

/// The names of the columns that each argument of a read gives.
fn named_columns<'a>(of: &[(&'a str, &'a [(String, Robj)])]) -> Vec<NamedColumns<'a>> {
    of.iter()
        .map(|(argument, x)| (*argument, x.iter().map(|(k, _)| k.as_str()).collect()))
        .collect()
}

/// Refuses the element `i` of `v`, which `recode_in` gives the text `of` of
/// `column`, where it is no value of the column's type
/// (`rtemis_r8_io::arguments::recode_not_admitted()`).
fn admitted(
    column: &str,
    of: &str,
    v: &Robj,
    i: usize,
    value: &Scalar,
    declared: Option<&FieldType>,
) -> std::result::Result<(), Robj> {
    let Some(ty) = recoded_type(declared, value) else {
        return Ok(());
    };
    let docs = crate::declare::registry().snapshot();
    // The one value as R gives it, since the element of a vector is read
    // without the checks of a whole object, such as that of its microseconds.
    let one = call!("base::`[`", v, i as i32 + 1)
        .and_then(|x| call!("base::unname", x))
        .unwrap_or_else(|_| v.clone());
    let xs = unsafe { one.get() };
    let errors = crate::construct::with_cache(|cache| {
        let whole = crate::rview::RView::Whole(xs);
        crate::checks::validate_field_access(whole, &ty, &*docs, cache)
    });
    let received = || crate::diagnostic::received_of(xs);
    let s = rtemis_r8::problem::RSyntax;
    match recode_not_admitted(column, of, &errors, &received, &s) {
        Some(r) => Err(argument_record(&r)),
        None => Ok(()),
    }
}

/// The kind of the columns that no type declares, by `infer_types`
/// ([`InferTypes::kind()`]).
pub(super) fn undeclared_kind(
    infer_types: &str,
    options: &ReadOptions,
    source: Source,
) -> std::result::Result<Kind, Robj> {
    InferTypes::from_name(infer_types)
        .unwrap_or(InferTypes::None)
        .kind(options.categoricals, source)
        .map_err(|r| argument_record(&*r))
}

/// How the columns of a header are read, or what is refused. A declared
/// date-time column has the zone of its type, which `read_vectors()` replaces
/// for a date-time of R by its own; another has the zone that the read gives it
/// ([`ColumnsRead::zone_of`]).
#[allow(clippy::too_many_arguments)]
pub(super) fn column_specs(
    header: &[String],
    declared: &Robj,
    undeclared: &Kind,
    na_strings: &Robj,
    na_strings_in: &Robj,
    recode_in: &Robj,
    limits: &Robj,
    limits_in: &Robj,
    keep_text_in: &Robj,
    open: bool,
) -> std::result::Result<Vec<ColumnSpec>, Robj> {
    let declaring = Declaring::of(declared);
    let declared = declaring.by_name();
    let keep = non_na_strings(keep_text_in);
    if let Some(r) = keep_text_refusal(header, &keep, open) {
        return Err(argument_record(&*r));
    }
    let missing = non_na_strings(na_strings);
    let missing_in = named_elements(na_strings_in);
    let recode_in = named_elements(recode_in);
    let limits_in = named_elements(limits_in);
    let all_limits = factors(limits);
    let named = named_columns(&[
        ("na_strings_in", &missing_in),
        ("recode_in", &recode_in),
        ("limits_in", &limits_in),
    ]);
    if let Some(r) = unknown_column(&named, header) {
        return Err(argument_record(&r));
    }
    let mut specs = Vec::with_capacity(header.len());
    for h in header {
        let of = declared.get(h.as_str());
        let spec = match of {
            Some(c) => ColumnSpec::of_declared(c),
            None => ColumnSpec::new(undeclared.clone()).declared(false),
        };
        let k = &spec.kind;
        let mut recode = Vec::new();
        if let Some((_, v)) = recode_in.iter().find(|(n, _)| n == h) {
            for (i, t) in v.names().into_iter().flatten().enumerate() {
                let value = recode_value(h, t, scalar(v, i, k), k);
                let value = value.map_err(|r| argument_record(&*r))?;
                if *k != Kind::Infer {
                    admitted(h, t, v, i, &value, of.map(|c| c.ty))?;
                }
                recode.push((t.to_string(), value));
            }
        }
        let spec = spec
            .missing(missing.clone())
            .missing_here(
                missing_in
                    .iter()
                    .filter(|(n, _)| n == h)
                    .flat_map(|(_, v)| non_na_strings(v)),
            )
            .recode(recode)
            .limits(all_limits)
            .limits_here(
                limits_in
                    .iter()
                    .find(|(n, _)| n == h)
                    .map_or(Limits::default(), |(_, l)| factors(l)),
            )
            .keep_text(keep.contains(h));
        specs.push(spec);
    }
    Ok(specs)
}

/// The options of a read, or the refusal of the time zone; `time_zone` `None`
/// reads a date-time without an offset as a civil date-time.
pub(super) fn read_options(
    limit: i32,
    time_zone: Option<&str>,
    categoricals: &Robj,
    every_cell: bool,
    profile: bool,
    na_quoted: bool,
) -> std::result::Result<ReadOptions, Robj> {
    let zone = match time_zone.map(Zone::from_name) {
        None => None,
        Some(Ok(z)) => Some(z),
        Some(Err(_)) => {
            let zone = time_zone.unwrap_or_default();
            return Err(argument_record(
                &rtemis_r8_io::records::IoRefusal::TimeZoneUnknown {
                    zone: zone.to_string(),
                    nearest: rtemis_r8::zone::nearest(zone),
                    received: rtemis_r8_io::records::text(zone),
                },
            ));
        }
    };
    let most = |i: usize| -> usize {
        categoricals
            .as_integer_slice()
            .and_then(|s| s.get(i).copied())
            .and_then(|v| usize::try_from(v).ok())
            .unwrap_or(0)
    };
    Ok(ReadOptions::default()
        .limit(usize::try_from(limit).unwrap_or(0))
        .zone(zone)
        .every_cell(every_cell)
        .profile(profile)
        .na_quoted(na_quoted)
        .categoricals(Categoricals::new(most(0), most(1))))
}

/// The setting `memory_limit` as `.memory_limit()` gives it: `NULL` for
/// the built-in limit, the memory available at the call; a number of bytes;
/// or `Inf`.
pub(super) fn limit_of(x: &Robj) -> MemoryLimit {
    x.as_real()
        .and_then(MemoryLimit::of_number)
        .unwrap_or_default()
}

/// The record of the refusal `read_memory`, which R raises with
/// `r8_raise()`.
pub(super) fn memory_refusal(r: &MemoryRefused) -> Robj {
    record_refusal(
        "memory",
        &rtemis_r8::diagnostic::Diagnostic::refusal(r, &rtemis_r8::problem::RSyntax),
    )
}

/// What was read, or what is refused, for R; with the record of the column
/// types where `profile` is set. A column that the allocator refused, and a
/// need of R's vectors above the limit, are the refusal `read_memory` of a
/// read of at most `rows` rows; the record of the message `memory_share` of
/// the read's largest need above half the limit is `memory`. `of` holds the names of
/// the columns of the file, and those that the read takes; `form` is the form of a delimited text.
#[allow(clippy::too_many_arguments)]
pub(super) fn outcome(
    of: &Header,
    specs: &[ColumnSpec],
    read: std::result::Result<ColumnsRead, ReadError>,
    label: &str,
    profile: bool,
    memory: &mut ReadMemory,
    rows: u64,
    of_rows: OfRows<'_>,
    form: Option<TextForm>,
) -> Result<Robj> {
    let header = of.names();
    let columns = header.len() as u64;
    // The report and the messages of the call state what did not read.
    let read = match read.or_else(ReadError::into_columns) {
        Ok(r) => r,
        Err(ReadError::Memory(e)) => {
            return Ok(memory_refusal(&memory.refused(e, rows, columns)));
        }
        Err(ReadError::Argument(r)) => {
            return Ok(record_refusal(
                "argument",
                &rtemis_r8_io::records::read_refusal(
                    header,
                    specs,
                    &r,
                    &rtemis_r8::problem::RSyntax,
                ),
            ));
        }
        Err(e) => return Ok(unreadable(label, e.to_string(), false)),
    };
    if let Some(k) = read.factor_without_levels(specs) {
        return Ok(argument_record(
            &rtemis_r8_io::records::IoRefusal::FactorNoLevels {
                column: header[k].clone(),
                received: rtemis_r8_io::records::factor_without_levels(),
            },
        ));
    }
    if read.rows > i32::MAX as u64 {
        return Ok(record_refusal(
            "rows",
            &rtemis_r8::diagnostic::Diagnostic::condition(
                &rtemis_r8_io::records::FileState::TooManyRows {
                    file: label.to_string(),
                    rows: read.rows,
                },
                &rtemis_r8::problem::RSyntax,
            ),
        ));
    }
    let result = read.result_need(Layout::R);
    if let Err(r) = memory.admit(&result, read.rows, columns) {
        return Ok(memory_refusal(&r));
    }
    let share = memory
        .share()
        .map(|m| crate::diagnostic::record_r(&m.record(&rtemis_r8::problem::RSyntax)));
    read_to_list(of, specs, read, profile, share, (label, of_rows, form))
}

/// The rows of a file whose cells a read gives.
#[derive(Clone, Copy)]
pub(super) enum OfRows<'a> {
    /// Every row.
    Every,
    /// Those that a condition keeps, and whether a descriptor states the cells of the file.
    Kept(&'a KeptRows, bool),
}

/// The condition of the argument `filter`, `None` for `NULL`, or its refusal.
pub(super) fn condition_of(filter: &Robj) -> std::result::Result<Option<Logic>, Robj> {
    if filter.is_null() {
        return Ok(None);
    }
    let rule = crate::table::condition(filter, "filter");
    rule.map(Some).map_err(|d| record_refusal("argument", &d))
}

/// Whether `declared`, the declared columns of a read, are those of a descriptor.
pub(super) fn is_described(declared: &Robj) -> bool {
    matches!(Declaring::of(declared), Declaring::Descriptor(_))
}

/// The settings under which a condition is taken, with the setting `memory_limit` as
/// `limit_of()` reads it.
pub(super) fn settings_of(memory_limit: &Robj) -> Settings {
    Settings::default()
        .with_memory_limit(limit_of(memory_limit))
        .with_threads(crate::table::call_threads_now())
}

/// What R gets where a condition gives no rows: its refusal, or the cells of its columns that
/// did not read, as `outcome()` gives them.
pub(super) fn not_kept(
    e: NotKept,
    of: &Header,
    specs: &[ColumnSpec],
    label: &str,
    memory: &mut ReadMemory,
    rows: u64,
    form: Option<TextForm>,
) -> Result<Robj> {
    match e {
        NotKept::Cells { columns, error } => {
            let specs: Vec<ColumnSpec> = columns.iter().map(|&k| specs[k].clone()).collect();
            let (of, read) = (of.only(&columns), Err(error));
            outcome(
                &of,
                &specs,
                read,
                label,
                false,
                memory,
                rows,
                OfRows::Every,
                form,
            )
        }
        NotKept::Memory(r) => Ok(memory_refusal(&r)),
        NotKept::Refused(e) => Ok(record_refusal(
            "filter",
            &e.diagnostic(&rtemis_r8::problem::RSyntax),
        )),
    }
}

/// The names of the columns that a read takes, `None` for `NULL`, every column.
pub(super) fn chosen(columns: &Robj) -> Option<Vec<String>> {
    (!columns.is_null()).then(|| non_na_strings(columns))
}

/// Reads a delimited file.
///
/// @param path Character: The file, decompressed where it is a gzip stream.
/// @param columns Optional character: The columns to read, by name, each once, in the
///   order of the result; `NULL` reads every column.
/// @param filter Optional `rule()`: The condition of the rows to read, over any column of
///   the file; `NULL` reads every row.
/// @param delimiter Optional integer: The byte between two cells; `NULL` finds it from
///   the first lines (`rtemis_r8_io::text_form()`), and a line of `inference` states it.
/// @param header Optional logical: Whether the first line holds the names of the columns;
///   `NULL` decides it from the first lines, and refuses one that looks like a row.
/// @param encoding Character: `"UTF-8"`, `"latin1"`, or `"windows-1252"`.
/// @param declared List: What R's `declared_columns()` or `.descriptor_type()`
///   gives, or `NULL` for none.
/// @param infer_types Character \{"none", "strict", "smart"\}: How the other
///   columns read.
/// @param na_strings Character: The texts of missing cells.
/// @param na_strings_in List: Those of columns, by name.
/// @param recode_in List: The values of texts of columns, by name, named vectors.
/// @param limits Double: The factors of a limit below and above, `NA` for none.
/// @param limits_in List: Those of columns, by name.
/// @param keep_text_in Character: The columns whose original texts are kept, each
///   in a column `<name>.text` after it in `columns`.
/// @param open Logical: Whether the type is open, or there is none.
/// @param categoricals Integer: The most levels of an inferred column of text and
///   of integer codes read as categorical, 0 for none.
/// @param limit Integer: The cells that do not read that each column lists.
/// @param time_zone Optional character: The zone of the date-times without an
///   offset; `NULL` reads them as civil date-times.
/// @param label Character: The name of the file in a message, as the call
///   gave it.
/// @param profile Logical: Whether the read describes each column for a report.
/// @param na_quoted Logical: Whether a missing code makes a quoted cell missing.
/// @param memory_limit Optional double: The setting `memory_limit`, as
///   `.memory_limit()` gives it: `NULL` for the built-in limit, a number of
///   bytes, or `Inf`.
/// @param caller Character: The qualified name of the function that reads,
///   such as `"R8::read_table"`, which the messages of its memory name.
/// @return List: what was read, with `memory`, the record of the message
///   `memory_share` or `NULL`; or `refused` and `record`. The
///   text's need is checked from the file's size before it is loaded, the
///   columns' from the bound of the rows before they are built, and R's
///   vectors' before they are built, with the text freed
///   (`rtemis_r8_io::memory`).
/// @keywords internal
/// @noRd
#[extendr]
#[allow(clippy::too_many_arguments)]
fn read_delimited(
    path: &str,
    columns: Robj,
    filter: Robj,
    delimiter: Option<i32>,
    header: Option<bool>,
    encoding: &str,
    declared: Robj,
    infer_types: &str,
    na_strings: Robj,
    na_strings_in: Robj,
    recode_in: Robj,
    limits: Robj,
    limits_in: Robj,
    keep_text_in: Robj,
    open: bool,
    categoricals: Robj,
    limit: i32,
    time_zone: Option<&str>,
    label: &str,
    profile: bool,
    na_quoted: bool,
    memory_limit: Robj,
    caller: &str,
) -> Result<Robj> {
    interruptible_if(true, move || {
        let options = or_refused!(read_options(
            limit,
            time_zone,
            &categoricals,
            false,
            profile,
            na_quoted
        ));
        let undeclared = or_refused!(undeclared_kind(infer_types, &options, Source::File));
        let rule = or_refused!(condition_of(&filter));
        let mut memory = ReadMemory::new(limit_of(&memory_limit), caller, label, Source::File);
        let encoding = Encoding::from_name(encoding).unwrap_or_default();
        let loaded = load_bytes(Path::new(path), label, encoding, &mut memory);
        let mut held: Vec<u8> = match loaded {
            Ok(bytes) => bytes,
            Err(NotLoaded::File(state)) => return Ok(state_refusal(&state)),
            Err(NotLoaded::Memory(r)) => return Ok(memory_refusal(&r)),
        };
        // A text decoded into another string frees the file's bytes; a text of
        // UTF-8 is the bytes.
        let (owned, borrowed) = {
            match decode(&held, encoding) {
                Ok(std::borrow::Cow::Owned(t)) => (Some(t), 0..0),
                Ok(std::borrow::Cow::Borrowed(t)) => {
                    let at = t.as_ptr() as usize - held.as_ptr() as usize;
                    (None, at..at + t.len())
                }
                Err(e) => return Ok(unreadable(label, e.to_string(), true)),
            }
        };
        if owned.is_some() {
            held = Vec::new();
        }
        let text: &str = match &owned {
            Some(t) => t,
            // SAFETY: `decode()` checked these bytes as UTF-8.
            None => unsafe { std::str::from_utf8_unchecked(&held[borrowed]) },
        };
        let held_bytes = held.len() as u64 + owned.as_ref().map_or(0, |t| t.len() as u64);
        let declaring = Declaring::of(&declared);
        let by_column = [&na_strings_in, &recode_in, &limits_in].map(named_elements);
        let mut given = non_na_strings(&columns);
        given.extend(non_na_strings(&keep_text_in));
        given.extend(rule.as_ref().map_or_else(Vec::new, rtemis_r8::rules::reads));
        given.extend(by_column.into_iter().flatten().map(|(name, _)| name));
        let codes = non_na_strings(&na_strings);
        let stated = StatedForm {
            delimiter: delimiter.map(|d| u8::try_from(d).unwrap_or(0)),
            header,
            names: (declaring.columns().iter().map(|c| c.name))
                .chain(given.iter().map(String::as_str))
                .collect(),
            missing: codes.iter().map(String::as_str).collect(),
        };
        let form = match text_form(text, label, &stated, true) {
            Ok(form) => form,
            Err(state) => return Ok(state_refusal(&state)),
        };
        let csv = match Csv::new(text, form.options()) {
            Ok(c) => c,
            Err(e) => return Ok(unreadable(label, e.to_string(), false)),
        };
        let columns = chosen(&columns);
        let csv = match &columns {
            Some(columns) => match csv.choose_for(columns, rule.as_ref()) {
                Ok(c) => c,
                Err(r) => return Ok(argument_record(&*r)),
            },
            None => csv,
        };
        let header = csv.columns().clone();
        if let Some(r) = header_refusal(header.names(), label) {
            return Ok(r);
        }
        let mut specs = or_refused!(column_specs(
            header.names(),
            &declared,
            &undeclared,
            &na_strings,
            &na_strings_in,
            &recode_in,
            &limits,
            &limits_in,
            &keep_text_in,
            open
        ));
        let rows = csv.rows_bound();
        let settings = settings_of(&memory_limit);
        // The columns of the condition alone stand after those that the call names.
        let taken = columns.map_or(specs.len(), |c| c.len());
        let (kept, read) = match &rule {
            None => {
                // The columns' need, from the bound of the rows, before they are built.
                let columns_need = csv.need(&specs, held_bytes);
                if let Err(r) = memory.admit(&columns_need, rows, specs.len() as u64) {
                    return Ok(memory_refusal(&r));
                }
                (None, csv.read(&specs, &options))
            }
            Some(rule) => {
                let condition = Condition {
                    rule,
                    settings: &settings,
                    label,
                };
                let read =
                    csv.read_filtered(&specs, taken, &options, condition, held_bytes, &mut memory);
                match read {
                    Ok((kept, Ok(read))) => (Some(kept), Ok(read)),
                    Ok((kept, Err(NotRead::Cells(e)))) => (Some(kept), Err(e)),
                    Ok((_, Err(NotRead::Memory(r)))) => return Ok(memory_refusal(&r)),
                    Err(e) => {
                        let form = Some(form);
                        return not_kept(e, &header, &specs, label, &mut memory, rows, form);
                    }
                }
            }
        };
        specs.truncate(taken);
        let header = match header.is_chosen() {
            true => header.only(&(0..taken).collect::<Vec<_>>()),
            false => header,
        };
        // The text is freed before R's vectors are built.
        drop(csv);
        drop(owned);
        drop(held);
        let of_rows = kept
            .as_ref()
            .map_or(OfRows::Every, |k| OfRows::Kept(k, is_described(&declared)));
        outcome(
            &header,
            &specs,
            read,
            label,
            profile,
            &mut memory,
            rows,
            of_rows,
            Some(form),
        )
    })
}

/// Reads the vectors of a table in memory as the columns of a file: a character
/// vector as texts, which an undeclared column reads by the grammar of a file's
/// cells, and a vector of another type as stored values, which a declared kind
/// reads where they are of it exactly. `"smart"` decides on every cell.
///
/// @param columns List: The vectors, by name.
/// @param declared,infer_types,na_strings,na_strings_in,recode_in,limits,limits_in,keep_text_in,open,categoricals,limit,time_zone,label,profile,memory_limit,caller
///   As `read_delimited()` takes them.
/// @param sensitive Logical, or `NULL`: Whether the table marks each of `columns` as
///   sensitive.
/// @return List: what was read, with `memory`, or `refused` and `record`. The columns are reserved for the rows, and R's vectors' need
///   is checked before they are built (`rtemis_r8_io::memory`).
/// @keywords internal
/// @noRd
#[extendr]
#[allow(clippy::too_many_arguments)]
fn read_vectors(
    columns: List,
    declared: Robj,
    infer_types: &str,
    na_strings: Robj,
    na_strings_in: Robj,
    recode_in: Robj,
    limits: Robj,
    limits_in: Robj,
    keep_text_in: Robj,
    sensitive: Robj,
    open: bool,
    categoricals: Robj,
    limit: i32,
    time_zone: Option<&str>,
    label: &str,
    profile: bool,
    memory_limit: Robj,
    caller: &str,
) -> Result<Robj> {
    interruptible_if(true, move || {
        let options = or_refused!(read_options(
            limit,
            time_zone,
            &categoricals,
            true,
            profile,
            true
        ));
        let undeclared = or_refused!(undeclared_kind(infer_types, &options, Source::Table));
        let mut memory = ReadMemory::new(limit_of(&memory_limit), caller, label, Source::Table);
        let header: Vec<String> = columns.iter().map(|(k, _)| k.to_string()).collect();
        let held: Vec<Robj> = columns.values().collect();
        let vectors = held.iter().map(Vector::of).collect::<Result<Vec<_>>>()?;
        let rows = held.first().map_or(0, |c| c.len());
        let (missing_in, recoded, limited, kept) = (
            named_elements(&na_strings_in),
            named_elements(&recode_in),
            named_elements(&limits_in),
            non_na_strings(&keep_text_in),
        );
        let mut named = named_columns(&[
            ("na_strings_in", &missing_in),
            ("recode_in", &recoded),
            ("limits_in", &limited),
        ]);
        named.push(("keep_text_in", kept.iter().map(String::as_str).collect()));
        if let Some(r) = column_not_read(&named, &header) {
            return Ok(argument_record(&r));
        }
        let mut specs = or_refused!(column_specs(
            &header,
            &declared,
            &undeclared,
            &na_strings,
            &na_strings_in,
            &recode_in,
            &limits,
            &limits_in,
            &keep_text_in,
            open
        ));
        // A column that the table marks is withheld as one that a type marks.
        if let Some(marks) = sensitive.as_logical_slice() {
            // `columns` can be some of the table's columns: a mark at another column's
            // position would show the cells of this one.
            assert_eq!(marks.len(), specs.len());
            for (spec, mark) in specs.iter_mut().zip(marks) {
                spec.sensitive |= mark.is_true();
            }
        }
        // Every column of date-times keeps its zone: a declared
        // type of another zone refuses it (`zone_mismatch`), an open one takes
        // its zone, and a date is its midnight there. A factor that no type
        // declares keeps its levels and its ordered flag, and a civil
        // date-time its kind, which `time_zone` does not change; a column of
        // text reads as a file's cells.
        for (spec, v) in specs.iter_mut().zip(&vectors) {
            if v.form == Form::DateTime {
                spec.zone = v.zone.clone();
                spec.date_zone = v.zone.clone();
            }
            if spec.declared {
                continue;
            }
            match v.form {
                Form::Factor => {
                    spec.kind = Kind::Factor {
                        levels: v.levels.clone(),
                        ordered: v.ordered,
                    }
                }
                Form::Civil => spec.kind = Kind::Civil,
                Form::Text => spec.infer_texts = true,
                _ => {}
            }
        }
        let read = read_stored(
            &specs,
            rows as u64,
            |k| {
                let v = &vectors[k];
                (0..rows).map(move |i| v.stored_cell(i))
            },
            |k| vectors[k].kind(),
            &options,
        );
        outcome(
            &Header::new(header),
            &specs,
            read,
            label,
            profile,
            &mut memory,
            rows as u64,
            OfRows::Every,
            None,
        )
    })
}

/// What was read, as R's vectors; with `types`, the record of each column's type
/// ([`ColumnsRead::column_type`], `rtemis_r8::record::encode_column_types()`), where
/// `profile` is set, and `NULL` otherwise; with `rows_of`, the rows of the file where a
/// condition left some of them out, `rows_kept`, an external pointer to the rows kept, which
/// `errors_of_file()` takes, and `kept`, the records of the condition's messages; and
/// `memory`, the record of the message `memory_share`, or `NULL`. `inference` begins with what
/// `form` states of a delimited text. Each column of the read is freed once
/// its vector is built, as `ColumnsRead::result_need()` counts.
fn read_to_list(
    of_file: &Header,
    specs: &[ColumnSpec],
    mut read: ColumnsRead,
    profile: bool,
    memory: Option<List>,
    (label, of_rows, form): (&str, OfRows<'_>, Option<TextForm>),
) -> Result<Robj> {
    let header = of_file.names();
    let row = |r: u64| r as i32 + 1;
    use rtemis_r8::problem::Syntax;
    let s = crate::rview::refusal_syntax();
    // The texts that `"smart"` read as missing, by column. A report states of
    // the data what is not withheld, and holds in full what the next call
    // takes as its argument, `na_strings_in` as `types`, so that they are
    // taken before the texts are removed.
    let mut residues: Vec<(String, Vec<String>)> = Vec::new();
    for r in &read.replaced {
        let Some(text) = r.text.as_ref().filter(|_| r.why == Replacement::Residue) else {
            continue;
        };
        let column = &header[r.column];
        match residues.iter_mut().find(|(c, _)| c == column) {
            Some((_, texts)) => texts.push(text.clone()),
            None => residues.push((column.clone(), vec![text.clone()])),
        }
    }
    read.withhold(specs, s.hidden);
    let mut inference = rtemis_r8_io::message::inference_lines(header, &read, &s);
    if let Some(form) = form {
        // What the read found of the file, and the columns whose form it left as text.
        inference.splice(..0, form.sentences(&s));
        let unread = rtemis_r8_io::unread_forms(header, specs, &read);
        inference.extend(unread.iter().map(|f| f.sentence(&s)));
    }
    inference.extend(rtemis_r8_io::factor_sentences(header, &read.factors, &s));
    // The kinds of the columns whose texts a message states.
    let forms: Vec<Option<&str>> = read
        .columns
        .iter()
        .map(|c| match c.kind() {
            ColumnKind::Date => Some("date"),
            ColumnKind::DateTime => Some("date-time"),
            ColumnKind::CivilDatetime => Some("civil date-time"),
            _ => None,
        })
        .collect();
    let mut withheld_types: Vec<Option<String>> = Vec::new();
    let types: Robj = if profile {
        let types: Vec<rtemis_r8::ir::FieldType> =
            (0..header.len()).map(|k| read.column_type(k)).collect();
        withheld_types.extend(
            (types.iter().zip(specs))
                .map(|(t, spec)| rtemis_r8_io::message::withheld_type(t, spec.sensitive, &s)),
        );
        Raw::from_bytes(&rtemis_r8::record::encode_column_types(
            header.iter().map(String::as_str).zip(&types),
        ))
        .into()
    } else {
        ().into()
    };
    let placed = read.table_columns(header);
    let (mut columns, mut names): (Vec<Robj>, Vec<String>) = (
        Vec::with_capacity(placed.len()),
        Vec::with_capacity(placed.len()),
    );
    let mut of: Vec<(String, String)> = Vec::new();
    for (name, place) in placed {
        match place {
            Placed::Column(k) => {
                let empty = OwnedColumn::Integer(Default::default());
                let cells = std::mem::replace(&mut read.columns[k], empty);
                columns.push(vector(&cells)?);
            }
            Placed::Texts(k) => {
                let at = read
                    .texts
                    .iter()
                    .position(|(c, _)| *c == k)
                    .expect("the texts of a placed column");
                let t = std::mem::take(&mut read.texts[at].1);
                columns.push(texts(&t));
                of.push((name.clone(), header[k].clone()));
            }
            _ => unreachable!("a column of the header or of its texts"),
        }
        names.push(name);
    }
    read.columns.clear();
    let mut columns: Robj = List::from_values(columns).into();
    columns.set_attrib("names", strings(names.len(), |i| Some(&names[i])))?;
    let of: Robj = if of.is_empty() {
        ().into()
    } else {
        let mut v = strings(of.len(), |i| Some(&of[i].1));
        v.set_attrib("names", strings(of.len(), |i| Some(&of[i].0)))?;
        v
    };
    let unread = &read.unread;
    let unread: Robj = list!(
        column = strings(unread.len(), |i| Some(&header[unread[i].column])),
        text = strings(unread.len(), |i| unread[i].text.as_deref()),
        cells = unread.iter().map(|u| u.cells as f64).collect::<Vec<_>>(),
        form = strings(unread.len(), |i| forms[unread[i].column]),
        rows = List::from_values(
            unread
                .iter()
                .map(|u| u.rows.iter().map(|&r| row(r)).collect::<Vec<_>>())
        )
    )
    .into();
    let cells = &read.unread_cells;
    let cells: Robj = list!(
        column = strings(cells.len(), |i| Some(&header[cells[i].column])),
        row = cells.iter().map(|c| row(c.row)).collect::<Vec<_>>(),
        found = cells
            .iter()
            .map(|c| rtemis_r8_io::message::found_text(&read, c, header, &s))
            .collect::<Vec<_>>()
    )
    .into();
    let recoded = &read.recoded;
    let recoded: Robj = list!(
        column = strings(recoded.len(), |i| Some(&header[recoded[i].column])),
        text = strings(recoded.len(), |i| Some(
            &specs[recoded[i].column].recode[recoded[i].text].0
        )),
        value = recoded
            .iter()
            .map(|r| value_text(&specs[r.column].recode[r.text].1))
            .collect::<Vec<_>>(),
        cells = recoded.iter().map(|r| r.cells as f64).collect::<Vec<_>>()
    )
    .into();
    let lines: Robj = list!(
        line = read
            .widths
            .iter()
            .map(|w| w.line as f64)
            .collect::<Vec<_>>(),
        cells = read
            .widths
            .iter()
            .map(|w| w.cells as i32)
            .collect::<Vec<_>>(),
        all = read.other_widths as f64,
        width = of_file.of_file().len() as i32
    )
    .into();
    let replaced = &read.replaced;
    let values: Vec<Option<String>> = replaced
        .iter()
        .map(|r| {
            let withheld = || read.withheld_value(r).map(|kind| s.shown(&kind));
            r.value.as_ref().map(value_text).or_else(withheld)
        })
        .collect();
    let replaced: Robj = list!(
        column = strings(replaced.len(), |i| Some(&header[replaced[i].column])),
        text = strings(replaced.len(), |i| replaced[i].text.as_deref()),
        value = strings(replaced.len(), |i| values[i].as_deref()),
        cells = replaced.iter().map(|r| r.cells as f64).collect::<Vec<_>>(),
        first_row = replaced
            .iter()
            .map(|r| row(r.first_row))
            .collect::<Vec<_>>(),
        why = replaced
            .iter()
            .map(|r| match r.why {
                Replacement::Missing => "missing code",
                Replacement::Residue => "missing by smart",
                Replacement::Limit => "limit",
                Replacement::Recoded => "recoded",
            })
            .collect::<Vec<_>>()
    )
    .into();
    let decided = &read.decided;
    let decided: Robj = list!(
        column = strings(decided.len(), |i| Some(&header[decided[i].column])),
        sampled = decided.iter().map(|d| d.sampled as f64).collect::<Vec<_>>(),
        sample_fits = decided
            .iter()
            .map(|d| d.sample_fits as f64)
            .collect::<Vec<_>>(),
        cells = decided.iter().map(|d| d.cells as f64).collect::<Vec<_>>(),
        fits = decided.iter().map(|d| d.fits as f64).collect::<Vec<_>>(),
        again = decided.iter().map(|d| d.again).collect::<Vec<_>>(),
        identifiers = decided.iter().map(|d| d.identifiers).collect::<Vec<_>>()
    )
    .into();
    let profiles = &read.profiles;
    let profiles: Robj = list!(
        column = strings(profiles.len(), |i| Some(&header[i])),
        type_basis = profiles
            .iter()
            .map(|p| p.type_basis.name())
            .collect::<Vec<_>>(),
        missing = profiles
            .iter()
            .map(|p| p.missing as f64)
            .collect::<Vec<_>>(),
        distinct = profiles
            .iter()
            .map(|p| p.distinct as f64)
            .collect::<Vec<_>>(),
        fits = profiles
            .iter()
            .map(|p| p.fits.unwrap_or(f64::NAN))
            .collect::<Vec<_>>(),
        withheld_type = strings(profiles.len(), |i| {
            withheld_types.get(i).and_then(|t| t.as_deref())
        })
    )
    .into();
    let na_strings_in: Robj = {
        let mut l = List::from_values(residues.iter().map(|(_, t)| Robj::from(t.clone())));
        l.set_names(residues.iter().map(|(c, _)| c.as_str()))?;
        l.into()
    };
    let places: Robj = match read.places {
        Some(p) => list!(taken = p.taken as i32, of = p.of as i32).into(),
        None => ().into(),
    };
    let of_file: Robj = match of_file.is_chosen() {
        true => of_file.of_file().to_vec().into(),
        false => ().into(),
    };
    let (rows_of, rows_kept, kept) = match of_rows {
        OfRows::Kept(k, is_described) => {
            let messages = [
                k.rows_missing().map(|note| note.record(&s)),
                k.rows_read(label, is_described),
            ];
            let messages = messages.iter().flatten().map(crate::diagnostic::record_r);
            let messages: Vec<List> = messages.collect();
            let rows_of: Robj = match k.is_every() {
                true => ().into(),
                false => (k.of_file() as f64).into(),
            };
            let rows_kept: Robj = match k.is_every() {
                true => ().into(),
                false => ExternalPtr::new(k.clone()).into(),
            };
            (rows_of, rows_kept, List::from_values(messages))
        }
        OfRows::Every => (().into(), ().into(), List::new(0)),
    };
    Ok(list!(
        rows = read.rows as i32,
        rows_of = rows_of,
        kept = kept,
        rows_kept = rows_kept,
        of_file = of_file,
        columns = columns,
        unread = unread,
        cells = cells,
        recoded = recoded,
        lines = lines,
        replaced = replaced,
        decided = decided,
        places = places,
        profiles = profiles,
        na_strings_in = na_strings_in,
        of = of,
        inference = inference,
        types = types,
        memory = memory.map_or_else(|| Robj::from(()), Robj::from)
    )
    .into())
}

/// The columns of a table that `r8set_types()` reads
/// (`rtemis_r8_io::arguments::is_read()`).
///
/// @param columns List: The vectors, by name.
/// @param declared,infer_types,na_strings,keep_text_in As `read_delimited()`
///   takes them.
/// @param named Character: The columns that an argument by column names.
/// @return Logical: For each column, whether it is read; or a list, `refused`
///   and `record`, where `keep_text_in` names a column whose column of original
///   texts is in the table.
/// @keywords internal
/// @noRd
#[extendr]
fn table_columns_read(
    columns: Robj,
    declared: Robj,
    infer_types: &str,
    na_strings: Robj,
    keep_text_in: Robj,
    named: Robj,
) -> Robj {
    let names = crate::utf8::names(&columns).unwrap_or_default();
    let keep = non_na_strings(&keep_text_in);
    if let Some(r) = text_column_exists(&keep, &names) {
        return argument_record(&r);
    }
    let declaring = Declaring::of(&declared);
    let declared = declaring.by_name();
    let infer = InferTypes::from_name(infer_types).unwrap_or(InferTypes::None);
    let missing = non_na_strings(&na_strings);
    let mut named: HashSet<String> = non_na_strings(&named).into_iter().collect();
    named.extend(keep);
    let vectors = columns.as_list().unwrap_or_default();
    let read = names.iter().zip(vectors.values()).map(|(name, x)| {
        let kind = declared.get(name.as_str()).map(Kind::of_declared);
        let held = if x.is_string() {
            Held::Text
        } else if kind.is_some() && x.inherits("factor") {
            let levels = x.get_attrib("levels");
            Held::Factor(levels.map(|l| non_na_strings(&l)).unwrap_or_default())
        } else {
            Held::Other
        };
        is_read(&held, kind.as_ref(), infer, named.contains(name), &missing)
    });
    read.collect::<Logicals>().into()
}

/// A value as R writes it.
fn value_text(v: &Scalar) -> String {
    match v {
        Scalar::Logical(b) => (if *b { "TRUE" } else { "FALSE" }).to_string(),
        Scalar::Integer(i) => i.to_string(),
        Scalar::Double(d) => number_text(*d),
        Scalar::Text(t) => format!("{t:?}"),
        Scalar::Date(d) => date_text(i64::from(*d)),
        Scalar::DateTime(m) => datetime_text(*m),
        Scalar::Civil(m) => rtemis_r8::civil::display(*m),
    }
}

/// The problems of a table of some rows of a file, each at its row of the file.
///
/// @param errors What `r8_check_object()` gives as `errors`.
/// @param rows_kept External pointer: The rows of the table, which a read gives as
///   `rows_kept`.
/// @return `errors`, with the rows of the file.
/// @keywords internal
/// @noRd
#[extendr]
fn errors_of_file(errors: Robj, rows_kept: ExternalPtr<KeptRows>) -> Robj {
    crate::value_errors::with_rows(&errors, &|k| rows_kept.row(k))
}

extendr_module! {
    mod read;
    fn read_delimited;
    fn read_vectors;
    fn errors_of_file;
    fn table_columns_read;
}

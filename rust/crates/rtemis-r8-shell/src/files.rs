//! `read_table()` and `write_table()`: the options of a call, given to the
//! readers and the writers of `rtemis-r8-io`.

use rtemis_r8::diagnostic::{Diagnostic, Suggestion};
use rtemis_r8::ir::{Logic, ParamDef};
use rtemis_r8::name::nearest;
use rtemis_r8_io::arguments::InferTypes;
use rtemis_r8_io::format::Format;
use rtemis_r8_io::{Encoding, ReadTableOptions, WriteTableOptions, read_table, write_table};

use crate::call::Arguments;
use crate::tables::{Made, settings};
use crate::value::Value;

/// The table of the file `file`: the one that its descriptor describes, or a raven
/// whose column types are those of its cells.
pub(crate) fn read(a: &Arguments) -> Made {
    let options = ReadTableOptions::default();
    let mut options = match a.string("descriptor") {
        Some(path) => options.descriptor_file(path),
        None => options.descriptor(!a.is_written("descriptor") || a.flag("descriptor")),
    };
    if let Some(f) = a.string("format").and_then(Format::from_name) {
        options = options.format(f);
    }
    if let Some(d) = a.string("delimiter") {
        options = options.delimiter(d);
    }
    if let Some(e) = a.string("encoding").and_then(Encoding::from_name) {
        options = options.encoding(e);
    }
    // An option that the call writes is refused where a descriptor states the types.
    let infer = a
        .string("infer_types")
        .filter(|_| a.is_written("infer_types"));
    if let Some(i) = infer.and_then(InferTypes::from_name) {
        options = options.infer_types(i);
    }
    // A read states the texts `NA` that it made missing where no call names them.
    if a.is_written("na_strings") {
        options = options.na_strings(a.strings("na_strings"));
    }
    for (column, texts) in a.entries("na_strings_in") {
        let Logic::Array(texts) = texts else { continue };
        let texts = texts.iter().filter_map(|t| match t {
            Logic::String(t) => Some(&**t),
            _ => None,
        });
        options = options.na_strings_in(&**column, texts);
    }
    if a.is_written("na_quoted") {
        options = options.na_quoted(a.flag("na_quoted"));
    }
    options = options.keep_text_in(a.strings_given("keep_text_in").unwrap_or_default());
    if let Some(z) = a.string("time_zone") {
        options = options.time_zone(z);
    }
    let file = a.string("file").expect("a path");
    let (table, notes) = read_table(file, None, &options, &settings(a))?;
    Ok((Value::Table(table), notes))
}

/// The path of the file `file`, which takes the cells of the table `x`.
pub(crate) fn write(a: &Arguments) -> Made {
    let mut options = WriteTableOptions::default()
        .descriptor(a.flag("descriptor"))
        .overwrite(a.flag("overwrite"));
    if let Some(f) = a.string("format").and_then(Format::from_name) {
        options = options.format(f);
    }
    if let Some(d) = a.string("delimiter") {
        options = options.delimiter(d);
    }
    let file = a.string("file").expect("a path");
    let notes = write_table(a.table("x"), file, &options)?;
    Ok((Value::Constant(Logic::String(file.into())), notes))
}

/// The file beside the missing file `path` whose name is the nearest to its name, as
/// the call writes a path.
pub(crate) fn nearest_file(path: &str) -> Option<String> {
    let path = std::path::Path::new(path);
    let name = path.file_name()?.to_str()?;
    let beside = path.parent().filter(|p| !p.as_os_str().is_empty());
    let entries = std::fs::read_dir(beside.unwrap_or(".".as_ref())).ok()?;
    let mut names: Vec<String> = entries
        .filter_map(|e| e.ok()?.file_name().into_string().ok())
        .collect();
    names.sort();
    let near = nearest(name, names.iter().map(String::as_str))?;
    Some(path.with_file_name(near).to_str()?.to_string())
}

/// The paths of the directories, each with `/` after it, and of the table files in
/// the directory of `path`, as `path` begins, in code-point order.
pub(crate) fn beside(path: &str) -> impl Iterator<Item = String> {
    let directory = path.rfind('/').map_or("", |i| &path[..=i]);
    let place = if directory.is_empty() { "." } else { directory };
    let entries = std::fs::read_dir(place).into_iter().flatten().flatten();
    let named = entries.filter_map(|e| {
        let name = e.file_name().into_string().ok()?;
        if name.starts_with('.') {
            return None;
        }
        // A link to a directory is one.
        if e.path().is_dir() {
            return Some(format!("{directory}{name}/"));
        }
        let whole = name.strip_suffix(".gz").unwrap_or(&name);
        let is_table = [".csv", ".tsv", ".parquet"]
            .iter()
            .any(|e| whole.ends_with(e));
        is_table.then(|| format!("{directory}{name}"))
    });
    let mut found: Vec<String> = named.collect();
    found.sort();
    found.into_iter()
}

/// Says what to do with the file `path`, which a read or a write refuses by `error`,
/// where the core's words leave it open.
pub(crate) fn advise(error: &mut Diagnostic, path: Option<&str>) {
    let excel = path.is_some_and(|p| p.ends_with(".xlsx") || p.ends_with(".xls"));
    let hint = match &*error.code {
        "format_unknown" if excel => {
            "use a CSV file in place of an Excel file: Excel saves a sheet as one, and opens one"
        }
        "lines_unequal" => {
            "correct the line in the file, where a cell that holds the delimiter stands in double quotes"
        }
        _ => return,
    };
    error.suggestions = vec![Suggestion::words(hint)];
}

/// Whether the shell carries out the argument `p` of the function `function`. A call
/// that gives another one is refused.
pub(crate) fn is_carried(function: &str, p: &ParamDef) -> bool {
    let left: &[&str] = match function {
        "read_table" => &[
            "categorical_text_max_levels",
            "categorical_integer_max_levels",
        ],
        "set" => &["reorder_levels", "round_to_microsecond", "convert_zones"],
        _ => &[],
    };
    !left.contains(&p.name())
}

//! `read()` and `write()`, of the `.r8d` files of the core, and `read_table()` and
//! `write_table()`: the options of a call, given to the readers and the writers of
//! `rtemis-r8-io`.

use std::borrow::Cow;
use std::path::Path;

use rtemis_r8::Error;
#[cfg(feature = "program")]
use rtemis_r8::chart::Chart;
use rtemis_r8::diagnostic::{Diagnostic, Suggestion};
#[cfg(feature = "program")]
use rtemis_r8::file::NotWritten;
use rtemis_r8::ir::{Logic, ParamDef};
use rtemis_r8::name::nearest;
use rtemis_r8::r8d::{FileRefused, R8dError, open_file};
use rtemis_r8::registry::Registry;
use rtemis_r8::table::owned::{Notes, TableError, Worded};
use rtemis_r8_io::arguments::InferTypes;
use rtemis_r8_io::format::Format;
use rtemis_r8_io::{
    Categoricals, Encoding, ReadTableOptions, WriteTableOptions, read_table, write_table,
};

use crate::call::Arguments;
use crate::file_values::{DIRECTORY, FILE};
use crate::tables::{Made, as_written, settings};
use crate::value::{Table, Value};

/// The path `path` with the user's home directory in place of `~`, alone or before
/// a `/`, as R and a system shell read it. `~name`, another user's directory, is a
/// path like any other.
pub(crate) fn expanded(path: &str) -> Cow<'_, str> {
    let rest = path
        .strip_prefix('~')
        .filter(|r| r.is_empty() || r.starts_with('/'));
    let home = rest.and_then(|_| std::env::home_dir()?.into_os_string().into_string().ok());
    match (rest, home) {
        (Some(rest), Some(home)) if !home.is_empty() => {
            Cow::Owned(format!("{}{rest}", home.trim_end_matches('/')))
        }
        _ => Cow::Borrowed(path),
    }
}

/// Whether the parameter `name` takes the path of a file or of a directory.
pub(crate) fn is_path(name: &str) -> bool {
    matches!(name, "file" | "path")
}

/// The path of the call, whose declaration has checked it.
fn path(a: &Arguments) -> &str {
    a.string("file").expect("a path")
}

/// The table that the `.r8d` file `file` holds, or its columns `columns`, with its type,
/// its facts, and its rules.
pub(crate) fn read(a: &Arguments) -> Made {
    let (table, notes) = read_file(path(a), a.strings_given("columns").as_deref())?;
    Ok((Value::Table(table), notes))
}

/// `(file, columns) -> (table, notes)`: the table that the `.r8d` file `file` holds, or its
/// columns `columns`, as the shell's `read()` gives it.
pub fn read_file(file: &str, columns: Option<&[&str]>) -> Result<(Table, Notes), Error> {
    let refused = |error: &R8dError| {
        let (error, file) = (error.clone(), format!("`{file}`"));
        let word = Worded::new(move |s| {
            let (error, file) = (&error, file.clone());
            let descriptor = false;
            FileRefused {
                error,
                file,
                descriptor,
            }
            .record(s)
        });
        word.error("R8::read")
    };
    let mut reader = open_file(Path::new(&*expanded(file))).map_err(|e| refused(&e))?;
    let made = Table::from_file(&mut reader, columns, &Registry::new().snapshot());
    // The core names a file that it reads from its bytes "the file".
    made.map_err(|e: Error| match e.why() {
        TableError::File(why) => refused(why),
        _ => e,
    })
}

/// The path of the `.r8d` file `file`, which takes the table `x` with its type.
pub(crate) fn write(a: &Arguments) -> Made {
    let file = path(a);
    let place = expanded(file);
    a.table("x")
        .write_file(Path::new(&*place), a.flag("overwrite"))?;
    Ok((
        Value::Constant(Logic::String(file.into())),
        Notes::default(),
    ))
}

/// Whether `file` names a page, which takes a chart.
pub(crate) fn is_page(file: &str) -> bool {
    rtemis_r8::file::page_stem(file).is_some()
}

/// The path of the page `file`, which draws `chart`.
#[cfg(feature = "program")]
pub(crate) fn write_page(chart: &Chart, a: &Arguments) -> Made {
    let file = path(a);
    let place = expanded(file);
    let page = crate::chart_page(chart);
    crate::write_whole(Path::new(&*place), &page, a.flag("overwrite")).map_err(|e| {
        let refused = NotWritten::of(&e, |_| file.to_string());
        Worded::new(move |s| refused.record(None, s)).error("R8::write")
    })?;
    Ok((
        Value::Constant(Logic::String(file.into())),
        Notes::default(),
    ))
}

/// The table of the file `file`: the one that its descriptor describes, or a raven
/// whose column types are those of its cells.
pub(crate) fn read_cells(a: &Arguments) -> Made {
    let options = ReadTableOptions::default();
    let options = match a.string("descriptor") {
        Some(path) => options.descriptor_file(&*expanded(path)),
        None => options.descriptor(!a.is_written("descriptor") || a.flag("descriptor")),
    };
    let options = cell_options(options, a);
    let options = match a.strings_given("columns") {
        Some(columns) => options.columns(columns),
        None => options,
    };
    let (options, written) = match a.condition_given("filter") {
        Some((rule, written)) => (options.filter(rule.clone()), written),
        None => (options, None),
    };
    let file = path(a);
    let (table, notes) = read_table(&*expanded(file), None, &options, &settings(a))?;
    Ok((Value::Table(table), as_written(notes, written)))
}

/// `options` with those of the call that state how the file reads, but its descriptor.
pub(crate) fn cell_options(mut options: ReadTableOptions, a: &Arguments) -> ReadTableOptions {
    if let Some(f) = a.string("format").and_then(Format::from_name) {
        options = options.format(f);
    }
    if let Some(h) = a.logical("header") {
        options = options.header(h);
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
    let most = |name| a.integer(name).map_or(0, |n| n as usize);
    options = options.categoricals(Categoricals::new(
        most("categorical_text_max_levels"),
        most("categorical_integer_max_levels"),
    ));
    // A read states the texts `NA` that it made missing where no call names them.
    if a.is_written("na_strings") {
        options = options.na_strings(a.strings("na_strings"));
    }
    for (column, texts) in a.entries("na_strings_in") {
        let (Some(column), Logic::Array(texts)) = (column, texts) else {
            continue;
        };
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
    options
}

/// The path of the file `file`, which takes the cells of the table `x`.
pub(crate) fn write_cells(a: &Arguments) -> Made {
    let mut options = WriteTableOptions::default()
        .descriptor(a.flag("descriptor"))
        .overwrite(a.flag("overwrite"));
    if let Some(f) = a.string("format").and_then(Format::from_name) {
        options = options.format(f);
    }
    if let Some(d) = a.string("delimiter") {
        options = options.delimiter(d);
    }
    let file = path(a);
    let notes = write_table(a.table("x"), &*expanded(file), &options)?;
    Ok((Value::Constant(Logic::String(file.into())), notes))
}

/// The file beside the missing file `path` whose name is the nearest to its name, as
/// the call writes a path.
pub(crate) fn nearest_file(path: &str) -> Option<String> {
    let path = Path::new(path);
    let name = path.file_name()?.to_str()?;
    let beside = path.parent().filter(|p| !p.as_os_str().is_empty());
    let beside = beside.and_then(Path::to_str).unwrap_or(".");
    let entries = std::fs::read_dir(&*expanded(beside)).ok()?;
    let mut names: Vec<String> = entries
        .filter_map(|e| e.ok()?.file_name().into_string().ok())
        .collect();
    names.sort();
    let near = nearest(name, names.iter().map(String::as_str))?;
    Some(path.with_file_name(near).to_str()?.to_string())
}

/// The paths of the directories, each with `/` after it, and of the files that
/// `function`, or the command `:run`, reads or writes in the directory of `path`, as `path` begins, in
/// code-point order: `.r8d` files, pages, scripts, table files, every file for `File()`, or
/// none for `Directory()`. A relative path begins in `folder`.
pub(crate) fn beside(folder: &Path, path: &str, function: &str) -> impl Iterator<Item = String> {
    let directory = path.rfind('/').map_or("", |i| &path[..=i]);
    let place = if directory.is_empty() { "." } else { directory };
    let entries = std::fs::read_dir(folder.join(&*expanded(place)))
        .into_iter()
        .flatten()
        .flatten();
    let ends: &[&str] = match function {
        "read" => &[".r8d"],
        "write" => &[".r8d", ".html"],
        ":run" => &[".r8"],
        FILE => &[""],
        DIRECTORY => &[],
        _ => &[".csv", ".tsv", ".parquet"],
    };
    let named = entries.filter_map(|e| {
        let name = e.file_name().into_string().ok()?;
        if name.starts_with('.') {
            return None;
        }
        // A link to a directory is one.
        if e.path().is_dir() {
            return Some(format!("{directory}{name}/"));
        }
        let lower = name.to_ascii_lowercase();
        let whole = lower.strip_suffix(".gz").unwrap_or(&lower);
        let is_read = ends.iter().any(|e| whole.ends_with(e));
        is_read.then(|| format!("{directory}{name}"))
    });
    let mut found: Vec<String> = named.collect();
    found.sort();
    found.into_iter()
}

/// Says what to do with a file, which a read or a write refuses by `error`,
/// where the core's words leave it open.
pub(crate) fn advise(error: &mut Diagnostic) {
    if error.code == "lines_unequal" {
        error.suggestions = vec![Suggestion::words(
            "correct the line in the file, where a cell that holds the delimiter stands in double quotes",
        )];
    }
}

/// Whether the shell carries out the argument `p` of the function `function`. A call
/// that gives another one is refused.
pub(crate) fn is_carried(function: &str, p: &ParamDef) -> bool {
    let left: &[&str] = match function {
        "set" => &["reorder_levels", "round_to_microsecond", "convert_zones"],
        _ => &[],
    };
    !left.contains(&p.name())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_path_from_the_home_directory_is_expanded() {
        let home = std::env::home_dir().expect("a home directory");
        let home = home.to_str().expect("a text").trim_end_matches('/');
        assert_eq!(expanded("~"), home);
        assert_eq!(expanded("~/a/labs.csv"), format!("{home}/a/labs.csv"));
        for path in ["~name/a.csv", "a/~/b.csv", "./~/a.csv", "a~", ""] {
            assert_eq!(expanded(path), path);
        }
        let here = Path::new("");
        let of_home = |p: &String| p.starts_with("~/") && p.len() > 2;
        assert!(beside(here, "~/", "read").all(|p| of_home(&p)));
        assert!(beside(here, "~", "read").all(|p| !p.starts_with('~')));
    }
}

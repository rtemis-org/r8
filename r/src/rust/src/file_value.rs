//! A file and a directory in R, `r8file()` and `r8directory()`: a character vector of one
//! element, the absolute path, `NA` for a value of another machine, of class `r8_file` or
//! `r8_directory`, whose attribute `r8_record` holds the core's record of the value as raw
//! bytes (`rtemis_r8::record::encode_file_value()`). R's own readers take the path. Every
//! read of the value decodes the record, which the core refuses beside another path.

use std::cell::RefCell;
use std::path::Path;
use std::sync::Arc;

use extendr_api::Result;
use extendr_api::prelude::*;
use extendr_ffi::{SEXP, SEXPTYPE};
use rtemis_r8::access::{Access, Form, JsonOf, Node, Read};
use rtemis_r8::diagnostic::records::RecordHolder;
use rtemis_r8::diagnostic::relations::{Operation, OperationRefused, Relation};
use rtemis_r8::diagnostic::{Diagnostic, r_text};
use rtemis_r8::ir::{FieldType, build};
use rtemis_r8::problem::RSyntax;
use rtemis_r8::record::{FileValue, RecordError, decode_file_value, encode_file_value};
use rtemis_r8::rules::Shown;
use rtemis_r8::value::{DirectoryEntry, FileContents, not_a_file};
use rtemis_r8_io::records::FileState;
use rtemis_r8_io::{KeptHashes, UserHashes, read_directory, read_file, read_size};

use crate::construct::name_received;
use crate::fieldtype::{Arg, constructor_refusal, strings};
use crate::progress::ReadShown;
use crate::rview::{
    attr, data, inherits, is_null, r_found, sexptype, string_elt, sym_class, sym_r8_record, xlen,
};
use crate::values::fail;

thread_local! {
    /// The hashes of files that the user's computer keeps between sessions.
    static HASHES: RefCell<UserHashes> = RefCell::new(UserHashes::of_user());
}

/// The one string of the character vector `x` without a class, or the path of a file or of a
/// directory.
fn text(x: SEXP) -> Option<String> {
    let is_text = sexptype(x) == SEXPTYPE::STRSXP && xlen(x) == 1;
    is_text.then(|| string_elt(x, 0)).flatten().map(Into::into)
}

/// `(object, type) -> value`: the value of the R object `x` for a field of the type `ty`, or
/// the refusal of an object of another class, and of a record that does not read.
pub(crate) fn of(x: SEXP, ty: &FieldType) -> Read<FileValue> {
    let is_directory = matches!(ty, FieldType::Directory { .. });
    let class = if is_directory {
        "r8_directory"
    } else {
        "r8_file"
    };
    if inherits(x, class) {
        return recorded(x, is_directory).map_err(|e| {
            let (code, why) = RecordHolder::FileValue { is_directory }.fault(&e, &RSyntax);
            Form::new(code, why)
        });
    }
    let given = text(x).filter(|_| is_null(attr(x, sym_class())));
    let found = match &given {
        Some(t) => Shown::string(t),
        None => r_found(x),
    };
    Err(not_a_file(ty, given.as_deref(), found))
}

/// The value that the record of `x` holds, an object of class `r8_file`, or `r8_directory`
/// where `is_directory`.
fn recorded(x: SEXP, is_directory: bool) -> std::result::Result<FileValue, RecordError> {
    let record = attr(x, sym_r8_record());
    let bytes = (sexptype(record) == SEXPTYPE::RAWSXP).then(|| data::<u8>(record));
    let bytes = bytes.flatten().unwrap_or_default();
    decode_file_value(bytes, is_directory, text(x).as_deref())
}

/// The value of the argument `x` of a method, or the record of its refusal.
fn method_value(x: &Robj) -> std::result::Result<FileValue, Robj> {
    let x = unsafe { x.get() };
    let is_directory = inherits(x, "r8_directory");
    recorded(x, is_directory).map_err(|e| {
        let holder = RecordHolder::FileValue { is_directory };
        crate::table::refusal(&holder.record(&e, &RSyntax))
    })
}

/// `value -> object`: the R object of the value.
pub(crate) fn object(x: &FileValue) -> Result<Robj> {
    let mut out: Robj = x.path().map_or(Rstr::na(), Rstr::from).into();
    out.set_attrib("r8_record", Raw::from_bytes(&encode_file_value(x)))?;
    out.set_class([match x {
        FileValue::File(_) => "r8_file",
        FileValue::Directory(_) => "r8_directory",
    }])?;
    Ok(out)
}

/// `(node, type) -> object`: the object of the value that the document `v` holds.
pub(crate) fn of_document<'a, N: Node<'a>>(v: N, ty: &FieldType) -> Result<Robj> {
    let v = JsonOf::of(v);
    let read = match ty {
        FieldType::File { .. } => v.file(ty).map(|x| FileValue::File(Arc::unwrap_or_clone(x))),
        _ => (v.directory(ty)).map(|x| FileValue::Directory(Arc::unwrap_or_clone(x))),
    };
    object(&read.map_err(|f| fail(f.message()))?)
}

/// What one read gives: the value, and its messages.
type Made = std::result::Result<(FileValue, Vec<Diagnostic>), FileState>;

/// `(label, size, console, read) -> list(value, messages)`: what `read` gives, or the record
/// of its refusal. The user's interrupt and R's time limits end the read. `label` is the path
/// as the call gives it.
fn made(
    label: &str,
    size: Option<u64>,
    console: &Robj,
    read: impl FnOnce(&mut dyn KeptHashes, &mut dyn FnMut(u64)) -> Made,
) -> Result<Robj> {
    crate::interrupt::interruptible_if(true, || {
        let mut line = ReadShown::new(label, size, console)?;
        let made = HASHES.with_borrow_mut(|h| read(h, &mut |bytes| line.add(bytes)));
        drop(line);
        match made {
            Ok((x, messages)) => {
                let messages = messages.iter().map(crate::diagnostic::record_r);
                Ok(list!(value = object(&x)?, messages = List::from_values(messages)).into())
            }
            Err(state) => {
                let mut d = Diagnostic::condition(&state, &RSyntax);
                d.suggestions.extend(state.other_call(label, &RSyntax));
                Ok(crate::table::refusal(&d))
            }
        }
    })
}

/// The value of the file `path`, read with its secondary files.
///
/// @param path Character: The path, expanded.
/// @param label Character: The path as the call gave it.
/// @param secondary_files Optional Character: The endings of the files beside it.
/// @param console Optional List: The facts of `progress_console()`; `NULL` shows no progress.
/// @return `list(value =, messages = <records>)`, or an object of class `r8_refused` or
///   `r8_problems`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_file(path: &str, label: &str, secondary_files: Robj, console: Robj) -> Result<Robj> {
    let built = strings(unsafe { secondary_files.get() }, "secondary_files")
        .and_then(|e| build::file(None, e.unwrap_or_default()));
    let endings = match built {
        Ok(FieldType::File {
            secondary_files, ..
        }) => secondary_files,
        Ok(_) => unreachable!(),
        Err(e) => {
            let given = Arg {
                name: "secondary_files",
                key: "strings",
                value: &secondary_files,
            };
            return Ok(constructor_refusal("R8::File", &[given], e));
        }
    };
    let here = Path::new("");
    made(
        label,
        read_size(path, here, &endings),
        &console,
        |hashes, report| {
            let (x, messages) = read_file(path, here, &endings, hashes, report)?;
            Ok((FileValue::File(x), messages))
        },
    )
}

/// The value of the directory `path`, as [`r8_file()`] gives that of a file.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_directory(path: &str, label: &str, console: Robj) -> Result<Robj> {
    made(label, None, &console, |hashes, report| {
        let (x, messages) = read_directory(path, Path::new(""), hashes, report)?;
        Ok((FileValue::Directory(x), messages))
    })
}

/// The members of a file beside or inside a value: its name, the hash of its contents, and
/// its size in bytes, a double.
fn contents(x: &FileContents) -> Robj {
    list!(
        basename = &*x.basename,
        digest = x.digest.to_string(),
        size = x.size as f64
    )
    .into()
}

/// A named list of `each`.
fn named<'x>(each: impl Iterator<Item = (&'x str, Robj)>) -> Robj {
    let (names, values): (Vec<&str>, Vec<Robj>) = each.unzip();
    let mut out = List::from_values(values);
    // Without elements the list has empty names, as a named list of R.
    let _ = out.set_names(names);
    out.into()
}

/// The members that `$` gives of a file, and of a directory.
const MEMBERS: [&[&str]; 2] = [
    &[
        "basename",
        "path",
        "digest",
        "size",
        "format",
        "secondary_files",
    ],
    &["basename", "path", "digest", "size", "entries"],
];

/// A member of a file or of a directory.
///
/// @param x An `r8_file` or an `r8_directory`.
/// @param name Character: The name of the member.
/// @return The member, or an object of class `r8_refused`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_file_member(x: Robj, name: &str) -> Robj {
    let value = match method_value(&x) {
        Ok(value) => value,
        Err(refused) => return refused,
    };
    let entry = |(at, entry): &'_ (Box<str>, DirectoryEntry)| match *entry {
        DirectoryEntry::File { digest, size } => contents(&FileContents {
            basename: at.rsplit('/').next().unwrap_or(at).into(),
            digest,
            size,
        }),
        DirectoryEntry::Directory => ().into(),
    };
    match (name, &value) {
        ("path", x) => x.path().map_or(Rstr::na(), Rstr::from).into(),
        ("basename", FileValue::File(x)) => (&*x.contents().basename).into(),
        ("basename", FileValue::Directory(x)) => x.basename().into(),
        ("digest", FileValue::File(x)) => x.contents().digest.to_string().into(),
        ("digest", FileValue::Directory(x)) => x.digest().to_string().into(),
        ("size", FileValue::File(x)) => (x.contents().size as f64).into(),
        ("size", FileValue::Directory(x)) => (x.files().1 as f64).into(),
        ("format", FileValue::File(x)) => x.format().map_or(().into(), |f| f.name().into()),
        ("secondary_files", FileValue::File(x)) => {
            named((x.secondary_files().iter()).map(|(ending, x)| (&**ending, contents(x))))
        }
        ("entries", FileValue::Directory(x)) => {
            named(x.entries().iter().map(|e| (&*e.0, entry(e))))
        }
        _ => {
            let (class, own) = match value {
                FileValue::File(_) => ("r8_file", MEMBERS[0]),
                FileValue::Directory(_) => ("r8_directory", MEMBERS[1]),
            };
            let unknown = Relation::UnknownField {
                type_name: class.to_string(),
                name: name.to_string(),
                fields: own.iter().map(|m| m.to_string()).collect(),
                received: name_received(name),
            };
            crate::table::refusal(&Diagnostic::refusal(&unknown, &RSyntax))
        }
    }
}

/// The text of a file or of a directory, as `print()` gives it, worded by the core.
///
/// @param x An `r8_file` or an `r8_directory`.
/// @return Character, or an object of class `r8_refused`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_file_text(x: Robj) -> Robj {
    method_value(&x).map_or_else(|e| e, |x| r_text::file_value_text(&x).into())
}

/// The comparison of two files, or of two directories, by their contents.
///
/// @param x,y Each an `r8_file` or an `r8_directory`.
/// @param operator Character: `==` or `!=`; the core refuses every other one.
/// @return Logical, or an object of class `r8_refused`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_files_compared(x: Robj, y: Robj, operator: &str) -> Robj {
    if !matches!(operator, "==" | "!=") {
        let refused = OperationRefused {
            operation: Operation::OperatorOfFile,
            what: Some(operator.to_string()),
            name: None,
        };
        return crate::table::refusal(&Diagnostic::condition(&refused, &RSyntax));
    }
    let is_equal = method_value(&x).and_then(|x| Ok(x == method_value(&y)?));
    match is_equal.map(|e| e == (operator == "==")) {
        Ok(is_equal) => is_equal.into(),
        Err(refused) => refused,
    }
}

extendr_module! {
    mod file_value;
    fn r8_file;
    fn r8_directory;
    fn r8_file_member;
    fn r8_file_text;
    fn r8_files_compared;
}

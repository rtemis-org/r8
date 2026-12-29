//! The text of Python's objects of R8, as `repr()` gives it, and the class of the
//! exception that a refused file raises.

use crate::diagnostic::call::type_text;
use crate::diagnostic::{Diagnostic, Kind};
use crate::file_value::{FileContents, OwnedDirectory, OwnedFile};
use crate::ir::FieldType;
use crate::layout::{directory_note, file_note, shape_text};
use crate::message::more_items;
use crate::name::QualifiedName;
use crate::problem::{PythonSyntax, Syntax};
use crate::text::format_size;
use crate::validate::ValueError;

/// The text of a missing value.
pub const MISSING: &str = "missing";

/// The items that a longer vector shows.
const SHOWN: usize = 6;

/// `count -> shown`: the number of items that the text of a vector of `n` items shows
/// ([`vec_text()`]).
pub fn items_shown(n: usize) -> usize {
    if n > SHOWN + 1 { SHOWN } else { n }
}

/// `(items, count) -> text`: `Vec([1.0, 2.0])`, of the texts of the first
/// [`items_shown()`] of `n` items. A longer one ends with the count of the others, in a
/// text that is no code: `Vec([1.0, ... 994 more])`.
pub fn vec_text(items: &[String], n: usize) -> String {
    format!("Vec({})", list_text(items, n))
}

/// `(ordered, items, count, levels, count) -> text`:
/// `Categorical(['drug'], levels=['placebo', 'drug'])`, of the texts of the first
/// [`items_shown()`] of `n` labels and of `n_levels` levels, `Ordinal` where `ordered`.
/// Longer lists end as in [`vec_text()`].
pub fn labels_text(
    ordered: bool,
    items: &[String],
    n: usize,
    levels: &[String],
    n_levels: usize,
) -> String {
    let class = if ordered { "Ordinal" } else { "Categorical" };
    let (items, levels) = (list_text(items, n), list_text(levels, n_levels));
    format!("{class}({items}, levels={levels})")
}

/// The first of `n` items in brackets, with the count of the others.
fn list_text(items: &[String], n: usize) -> String {
    let mut items = items.join(", ");
    if n > items_shown(n) {
        items += &format!(", ... {}", more_items((n - items_shown(n)) as u64));
    }
    format!("[{items}]")
}

/// `(class, fields) -> text`: `GBM(n_trees=500, learning_rate=0.1)`, the call that makes
/// a value, of each field's attribute and text, `None` for the content of a `sensitive`
/// field, which is withheld.
pub fn value_text(class: &str, fields: &[(String, Option<String>)]) -> String {
    let field = |(name, x): &(String, Option<String>)| {
        format!("{name}={}", x.as_deref().unwrap_or("<sensitive>"))
    };
    let fields: Vec<String> = fields.iter().map(field).collect();
    format!("{class}({})", fields.join(", "))
}

/// `(type, rows, columns) -> text`: a table within the text of a value, in a text that is
/// no code: `<demo::Visits: 3 rows × 2 columns>`.
pub fn table_text(name: &QualifiedName, rows: usize, columns: usize) -> String {
    format!(
        "<{name}: {}>",
        shape_text(rows as u64, columns as u64, true)
    )
}

/// The text of a file: its name, its size, and the endings of its secondary files, in a text
/// that is no code, since the file on the drive can change:
/// `<File: "s1.bam" (11 B, with .bai)>`.
pub fn file_text(x: &OwnedFile) -> String {
    let name = PythonSyntax.string(&x.contents().basename);
    format!("<File: {name} {}>", file_note(x))
}

/// The text of what a value states of a file beside or inside it:
/// `<FileContents: "s1.bam.bai" (3 B)>`.
pub fn contents_text(x: &FileContents) -> String {
    let name = PythonSyntax.string(&x.basename);
    format!("<FileContents: {name} ({})>", format_size(x.size))
}

/// The text of a directory, as [`file_text()`] gives that of a file:
/// `<Directory: "run" (2 files, 11 B)>`.
pub fn directory_text(x: &OwnedDirectory) -> String {
    let name = PythonSyntax.string(x.basename());
    format!("<Directory: {name} {}>", directory_note(x))
}

/// `(class, attribute) -> text`: the attribute by which a class reads a field.
pub fn member_text(class: &str, attribute: &str) -> String {
    format!("<field {class}.{attribute}>")
}

/// The text of a value of the type `ty`, which Python does not build, in a text that is
/// no code: `<r8.type_factor(["a", "b"])>`.
pub fn unbuilt_text(ty: &FieldType) -> String {
    match type_text(ty, &PythonSyntax) {
        // A type without a call has a text that is no code already.
        text if text.starts_with('<') => text,
        text => format!("<{text}>"),
    }
}

/// `name -> attribute`: the attribute of the field `name`, which ends in an underscore
/// where `is_keyword`, the name being a keyword of Python: `lambda_`.
pub fn attribute(name: &str, is_keyword: bool) -> String {
    format!("{name}{}", if is_keyword { "_" } else { "" })
}

/// `problems -> bool`: whether a JSON document is refused for itself, which raises
/// `r8.DocumentError`: a text that is no document, or a problem of its members `"$type"`,
/// `"$types"`, `"$declarations"`, and `"$ir"`, such as another declaration. The problems
/// of the value that a document holds raise `r8.ValidationError`.
pub fn is_document_refused(errors: &[ValueError]) -> bool {
    errors.iter().any(|e| {
        let member = e.path.split('/').nth(1).unwrap_or_default();
        e.code.starts_with("document_")
            || matches!(member, "$type" | "$types" | "$declarations" | "$ir")
    })
}

/// The example of the refusal of an argument `missing_strings_in` that is no dictionary.
pub const MISSING_STRINGS_IN: &str =
    r#"r8.read_table("labs.csv", missing_strings_in={"crp": "-9"})"#;

/// The class of the exception that a refused file raises in Python.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum FileException {
    /// `FileNotFoundError`, or `IsADirectoryError` where the path is a directory.
    NotFound,
    /// `FileNotFoundError`, or `NotADirectoryError` where the path is a file.
    NoDirectory,
    /// `FileExistsError`.
    Exists,
    /// `OSError`, a refusal of the file system.
    System,
    /// `OSError`, or `r8.DocumentError` for a table file that opens and whose contents do not
    /// read, such as a CSV file with a quote that is not closed.
    Unreadable,
    /// `r8.DocumentError`, a file that R8 does not read.
    Document,
    /// `r8.Error`, such as the refusal of the memory of a column.
    Other,
}

impl FileException {
    /// `record -> class`: the class for the refusal `d` of a read or a write.
    pub fn of(d: &Diagnostic) -> FileException {
        match &*d.code {
            "r8d_not_file" | "file_missing" => FileException::NotFound,
            "directory_missing" => FileException::NoDirectory,
            "file_exists" => FileException::Exists,
            "file_not_written" | "r8d_io" => FileException::System,
            "file_unreadable" => FileException::Unreadable,
            _ if d.kind == Kind::File => FileException::Document,
            _ => FileException::Other,
        }
    }
}

//! The write of a table of the core to a file.

use std::io::{BufWriter, Write};
use std::path::Path;

use rtemis_r8::Error;
use rtemis_r8::canonical::{date_text, datetime_text};
use rtemis_r8::diagnostic::{Object, Received};
use rtemis_r8::file::{NotWritten, Replacement, WriteError, check, write_message};
use rtemis_r8::table::owned::{Notes, OwnedColumn, Table, Worded};

use crate::descriptor::path_beside;
use crate::format::{Access, FileForm, FormArguments, Format, file_form};
use crate::message::descriptor_kept;
use crate::records::text;
use crate::{Cells, MISSING_DATETIME, MISSING_INTEGER, is_missing_double, number_text, write};

/// The function that the errors and the messages of a write name.
const FUNCTION: &str = "R8::write_table";

/// How [`write_table()`] writes a file, by default as R's `r8write_table()` does:
/// the format by the file's name, its own delimiter, and no file replaced. A host
/// builds it from `default()` and its setters.
#[derive(Debug, Clone, Default)]
#[non_exhaustive]
pub struct WriteTableOptions {
    format: Option<Format>,
    delimiter: Option<String>,
    overwrite: bool,
}

impl WriteTableOptions {
    /// With the format of the file, in place of the one that its name ends in.
    pub fn format(mut self, format: Format) -> Self {
        self.format = Some(format);
        self
    }

    /// With the character between two cells of a CSV or TSV file.
    pub fn delimiter(mut self, delimiter: impl Into<String>) -> Self {
        self.delimiter = Some(delimiter.into());
        self
    }

    /// With whether the write replaces a file that exists.
    pub fn overwrite(mut self, overwrite: bool) -> Self {
        self.overwrite = overwrite;
        self
    }
}

/// `(table, path, options) -> notes`: writes the cells of the table `x` to a CSV,
/// TSV, or Parquet file at `path`, through a new file that takes its place once it
/// is whole, so that a write that fails leaves the target as it was.
///
/// The file holds the names and the cells, and not the types, the units, and the
/// rules: a factor is written as its labels, a date-time as its instant in UTC, and
/// a missing cell of a CSV or TSV file as an empty one. The cells of a `sensitive`
/// column are written.
///
/// The notes state the file with its size, and a descriptor of an earlier write
/// that is kept beside it. The refusals: a file that exists, without `overwrite`
/// (`file_exists`); a file that is not written (`file_not_written`); and an option
/// or a name that does not apply.
pub fn write_table(
    x: &Table,
    path: impl AsRef<Path>,
    options: &WriteTableOptions,
) -> Result<Notes, Error> {
    let path = path.as_ref();
    let label = path.display().to_string();
    written(x, path, &label, options).map_err(|w| w.error(FUNCTION))
}

/// The notes of [`write_table()`], or the message of a file that is not written.
fn written(
    x: &Table,
    path: &Path,
    label: &str,
    options: &WriteTableOptions,
) -> Result<Notes, Worded> {
    let given = FormArguments {
        format: options.format,
        delimiter: options.delimiter.as_deref(),
        ..FormArguments::default()
    };
    let received = |argument: &str| match argument {
        "delimiter" => text(options.delimiter.as_deref().unwrap_or_default()),
        _ => text(label),
    };
    let form =
        file_form(label, Access::Write, given, &received).map_err(|r| Worded::refusal(*r))?;
    let refused = |e: WriteError| {
        let state = NotWritten::of(&e, |_| label.to_string());
        Worded::new(move |s| state.record(None, s))
    };
    check(&[path], options.overwrite).map_err(refused)?;
    #[cfg(not(feature = "parquet"))]
    if form == FileForm::Parquet {
        let label = label.to_string();
        return Err(Worded::new(move |s| {
            crate::records::parquet_not_written(&label, s)
        }));
    }
    let failed = |why: String| refused(WriteError::Io(path.to_path_buf(), why));
    let (file, new) = Replacement::open(path, options.overwrite).map_err(refused)?;
    let mut out = BufWriter::new(file);
    let format = match form {
        FileForm::Delimited {
            format, delimiter, ..
        } => {
            let names: Vec<&str> = x.names().iter().collect();
            let columns: Vec<ColumnCells<'_>> = x.columns().iter().map(ColumnCells).collect();
            let columns: Vec<&dyn Cells> = columns.iter().map(|c| c as &dyn Cells).collect();
            write(&mut out, &names, &columns, x.rows(), delimiter)
                .map_err(|e| failed(e.to_string()))?;
            format
        }
        FileForm::Parquet => {
            #[cfg(feature = "parquet")]
            parquet_cells(x, &mut out).map_err(|e| failed(e.to_string()))?;
            Format::Parquet
        }
    };
    out.flush().map_err(|e| failed(e.to_string()))?;
    drop(out);
    let size = new.place().map_err(refused)?;
    let mut notes = Notes::default();
    let what = Received {
        rows: Some(x.rows() as u64),
        columns: Some(x.columns().len() as u64),
        ..Received::of(Object::Table)
    };
    let file = label.to_string();
    notes.worded.push(Worded::new(move |s| {
        write_message(&file, &what, format.name(), size, None, s)
    }));
    let beside = path_beside(&path.to_string_lossy());
    if form != FileForm::Parquet && Path::new(&beside).exists() {
        let (file, beside) = (label.to_string(), path_beside(label));
        notes.worded.push(Worded::new(move |_| {
            // This write has no argument for a descriptor, so that the message keeps
            // the suggestion to remove the file alone.
            let mut kept = descriptor_kept(&file, &beside, FUNCTION, format);
            kept.suggestions.remove(0);
            kept
        }));
    }
    Ok(notes)
}

/// The cells of a column of the core, each with the text that every host writes.
struct ColumnCells<'a>(&'a OwnedColumn);

impl Cells for ColumnCells<'_> {
    fn is_text(&self) -> bool {
        matches!(self.0, OwnedColumn::Character(_) | OwnedColumn::Factor(_))
    }

    fn text(&self, row: usize, out: &mut String) -> bool {
        let whole = |v: i32| (v != MISSING_INTEGER).then_some(v);
        let micros = |v: i64| (v != MISSING_DATETIME).then_some(v);
        let text = match self.0 {
            OwnedColumn::Logical(x) => {
                whole(x.cells()[row]).map(|v| if v != 0 { "TRUE" } else { "FALSE" }.to_string())
            }
            OwnedColumn::Integer(x) => whole(x[row]).map(|v| v.to_string()),
            OwnedColumn::Double(x) => (!is_missing_double(x[row])).then(|| number_text(x[row])),
            OwnedColumn::Date(x) => whole(x[row]).map(|v| date_text(i64::from(v))),
            OwnedColumn::DateTime(x) => micros(x.cells()[row]).map(datetime_text),
            OwnedColumn::CivilDatetime(x) => micros(x[row]).map(rtemis_r8::civil::display),
            OwnedColumn::Character(x) => {
                return x.get(row).map(|t| out.push_str(t)).is_some();
            }
            OwnedColumn::Factor(x) => {
                let level = whole(x.codes()[row]).map(|k| &x.levels()[k as usize - 1]);
                return level.map(|l| out.push_str(l)).is_some();
            }
            _ => unreachable!("a column of another kind"),
        };
        text.map(|t| out.push_str(&t)).is_some()
    }
}

/// Writes the cells of the table `x` as a Parquet file.
#[cfg(feature = "parquet")]
fn parquet_cells(
    x: &Table,
    out: &mut BufWriter<std::fs::File>,
) -> Result<(), crate::parquet::ParquetError> {
    use crate::parquet::{Column, TextCells, write_parquet};
    use rtemis_r8::table::owned::TextColumn;

    struct Texts<'a>(&'a TextColumn);
    impl TextCells for Texts<'_> {
        fn text(&self, i: usize) -> Option<&str> {
            self.0.get(i)
        }
    }
    // The texts and the levels of each column in the form that the writer takes.
    let held = x.columns().iter().map(|c| match c {
        OwnedColumn::Character(x) => (Some(Texts(x)), Vec::new()),
        OwnedColumn::Factor(x) => (None, x.levels().iter().map(|l| l.to_string()).collect()),
        _ => (None, Vec::new()),
    });
    let held: Vec<(Option<Texts<'_>>, Vec<String>)> = held.collect();
    let cells = x
        .columns()
        .iter()
        .zip(&held)
        .map(|(c, (texts, levels))| match c {
            OwnedColumn::Logical(x) => Column::Logical(x.cells()),
            OwnedColumn::Integer(x) => Column::Integer(x),
            OwnedColumn::Double(x) => Column::Double(x),
            OwnedColumn::Character(_) => Column::Text(texts.as_ref().expect("the texts held")),
            OwnedColumn::Date(x) => Column::Date(x),
            OwnedColumn::DateTime(x) => Column::DateTime(x.cells()),
            OwnedColumn::CivilDatetime(x) => Column::Civil(x),
            OwnedColumn::Factor(x) => Column::Factor {
                codes: x.codes(),
                levels,
            },
            _ => unreachable!("a column of another kind"),
        });
    let cells: Vec<Column<'_>> = cells.collect();
    let names: Vec<&str> = x.names().iter().collect();
    write_parquet(out, &names, &cells, x.rows(), &[])
}

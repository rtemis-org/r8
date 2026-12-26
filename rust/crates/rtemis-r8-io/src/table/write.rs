//! The write of a table of the core to a file.

use std::io::{BufWriter, Write};
use std::path::Path;

use rtemis_r8::Error;
#[cfg(feature = "parquet")]
use rtemis_r8::access::base64_encode;
use rtemis_r8::canonical::{date_text, datetime_text};
use rtemis_r8::declared::of_columns;
use rtemis_r8::diagnostic::{Object, Received};
use rtemis_r8::file::{
    DescriptorWritten, NotWritten, Replacement, WriteError, check, write_message,
};
use rtemis_r8::name_index::Found;
use rtemis_r8::problem::Syntax;
#[cfg(feature = "parquet")]
use rtemis_r8::r8d::Described;
use rtemis_r8::r8d::{describe, key_message};
use rtemis_r8::table::owned::{Notes, OwnedColumn, OwnedView, Settings, Table, Worded};

use super::file_refused;
use crate::descriptor::path_beside;
use crate::format::{Access, FileForm, FormArguments, Format, file_form};
use crate::message::{descriptor_kept, descriptor_not_placed};
use crate::records::{IoRefusal, text};
use crate::{Cells, MISSING_DATETIME, MISSING_INTEGER, is_missing_double, number_text, write};

/// The function that the errors and the messages of a write name.
const FUNCTION: &str = "R8::write_table";

/// How [`write_table()`] writes a file, by default as R's `r8write_table()` does:
/// the format by the file's name, its own delimiter, no descriptor, and no file
/// replaced. A host builds it from `default()` and its setters.
#[derive(Debug, Clone, Default)]
#[non_exhaustive]
pub struct WriteTableOptions {
    format: Option<Format>,
    delimiter: Option<String>,
    descriptor: bool,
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

    /// With whether the write writes the descriptor of the table: under the key `r8` of
    /// a Parquet file, and beside a CSV or TSV file in the file of its name and `.r8h`.
    pub fn descriptor(mut self, descriptor: bool) -> Self {
        self.descriptor = descriptor;
        self
    }

    /// With whether the write replaces the files that exist.
    pub fn overwrite(mut self, overwrite: bool) -> Self {
        self.overwrite = overwrite;
        self
    }
}

/// `(table, path, options) -> notes`: writes the cells of the table `x` to a CSV,
/// TSV, or Parquet file at `path`, and with [`WriteTableOptions::descriptor()`] its
/// descriptor. Each file is written as a new one, and they take their places once all
/// are whole, the cells first, so that a write that fails before leaves every target
/// as it was.
///
/// The cells hold no type, no unit, and no rule, which the descriptor holds, so that
/// [`super::read_table()`] gives the table written: a factor is written as its labels, a date-time as its instant in UTC, and
/// a missing cell of a CSV or TSV file as an empty one.
///
/// The notes state the files with their sizes, a descriptor that is large for the key
/// of a Parquet file, and a descriptor of an earlier write that is kept beside the
/// file. The refusals: a table without columns (`no_columns`), or with a column that
/// its type marks `sensitive` (`columns_sensitive`); a file that exists, without `overwrite`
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
        descriptor: options.descriptor,
        ..FormArguments::default()
    };
    let received = |argument: &str| match argument {
        "delimiter" => text(options.delimiter.as_deref().unwrap_or_default()),
        _ => text(label),
    };
    let form =
        file_form(label, Access::Write, given, &received).map_err(|r| Worded::refusal(*r))?;
    let of_table = || Received {
        rows: Some(x.rows() as u64),
        columns: Some(x.columns().len() as u64),
        class: Some(x.type_name().to_string()),
        ..Received::of(Object::Value)
    };
    if let Some(r) = IoRefusal::of_columns(x.columns().len(), of_table) {
        return Err(Worded::refusal(r));
    }
    let columns: Vec<String> = of_columns(&x.table_type().def().columns)
        .filter(|c| c.sensitive && x.names().find(c.name) != Found::Absent)
        .map(|c| c.name.to_string())
        .collect();
    if !columns.is_empty() {
        return Err(Worded::refusal(IoRefusal::ColumnsSensitive {
            others: columns.len() < x.columns().len(),
            columns,
            received: of_table(),
        }));
    }
    let refused = |e: WriteError| {
        let state = NotWritten::of(&e, |p| match p == path {
            true => label.to_string(),
            false => path_beside(label),
        });
        Worded::new(move |s| state.record(None, s))
    };
    let beside = path_beside(&path.to_string_lossy());
    let beside = Path::new(&beside);
    let is_parquet = form == FileForm::Parquet;
    let targets = [path, beside];
    let targets = &targets[..if options.descriptor && !is_parquet {
        2
    } else {
        1
    }];
    check(targets, options.overwrite).map_err(refused)?;
    #[cfg(not(feature = "parquet"))]
    if is_parquet {
        let label = label.to_string();
        return Err(Worded::new(move |s| {
            crate::records::parquet_not_written(&label, s)
        }));
    }
    let described = options.descriptor.then(|| {
        let threads = Settings::default().threads;
        describe(OwnedView::new(x), x.type_name(), x.table_type(), threads)
    });
    let described = described
        .transpose()
        .map_err(|e| file_refused(e, format!("`{label}`"), false))?;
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
            parquet_cells(x, described.as_ref(), &mut out).map_err(|e| failed(e.to_string()))?;
            Format::Parquet
        }
    };
    out.flush().map_err(|e| failed(e.to_string()))?;
    drop(out);
    let mut new_beside = None;
    if let Some(d) = described.as_ref().filter(|_| !is_parquet) {
        let (mut file, new) =
            Replacement::open_beside(beside, path, options.overwrite).map_err(refused)?;
        file.write_all(&d.bytes)
            .map_err(|e| refused(WriteError::Io(beside.to_path_buf(), e.to_string())))?;
        new_beside = Some(new);
    }
    let (size, descriptor_size) = placed(new, new_beside, path, label)?;
    let mut notes = Notes::default();
    if let Some(large) =
        (described.as_ref().filter(|_| is_parquet)).and_then(|d| key_message(label, FUNCTION, d))
    {
        notes.worded.push(Worded::new(move |_| large.clone()));
    }
    let what = of_table();
    let (file, r8h, has_key) = (label.to_string(), path_beside(label), described.is_some());
    notes.worded.push(Worded::new(move |s| {
        let descriptor = match descriptor_size {
            Some(n) => Some(DescriptorWritten::File(&r8h, n)),
            None => has_key.then_some(DescriptorWritten::Key),
        };
        write_message(&file, &what, format.name(), size, descriptor, s)
    }));
    if !options.descriptor && !is_parquet && beside.is_file() {
        let (file, r8h) = (label.to_string(), path_beside(label));
        let kept = move |_: &dyn Syntax| descriptor_kept(&file, &r8h, FUNCTION, format);
        notes.worded.push(Worded::new(kept));
    }
    Ok(notes)
}

/// Puts the new file `cells` in the place of `path`, which messages name `label`, then
/// that of its descriptor beside it, and gives their sizes. The data of both is on the
/// drive before the first takes its place. Where the descriptor's place
/// fails, the cells have theirs: the refusal states it, and the descriptor that this
/// write leaves beside them, which a read of the cells takes.
pub(super) fn placed(
    cells: Replacement,
    descriptor: Option<Replacement>,
    path: &Path,
    label: &str,
) -> Result<(u64, Option<u64>), Worded> {
    let refused = |e: WriteError, name: String| {
        let state = NotWritten::of(&e, |_| name.clone());
        Worded::new(move |s| state.record(None, s))
    };
    if let Some(d) = &descriptor {
        cells.flush().map_err(|e| refused(e, label.to_string()))?;
        d.flush().map_err(|e| refused(e, path_beside(label)))?;
    }
    let placed = cells.place();
    let size = placed.map_err(|e| refused(e, label.to_string()))?;
    let descriptor_size = descriptor.map(Replacement::place).transpose();
    let descriptor_size = descriptor_size.map_err(|e| {
        let state = NotWritten::of(&e, |_| path_beside(label));
        let kept = Path::new(&path_beside(&path.to_string_lossy())).is_file();
        let label = label.to_string();
        Worded::new(move |s| descriptor_not_placed(&state, &label, kept, s))
    })?;
    Ok((size, descriptor_size))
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

/// Writes the cells of the table `x` as a Parquet file, whose key `r8` holds the
/// descriptor `described`.
#[cfg(feature = "parquet")]
fn parquet_cells(
    x: &Table,
    described: Option<&Described>,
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
    let key = described.map(|d| base64_encode(&d.bytes));
    let keys: Vec<(&str, &str)> = key.iter().map(|k| ("r8", k.as_str())).collect();
    write_parquet(out, &names, &cells, x.rows(), &keys)
}

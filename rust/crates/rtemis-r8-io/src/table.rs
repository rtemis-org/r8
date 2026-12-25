//! The table of a file, for a host whose tables are the core's.

use std::path::Path;
use std::sync::Arc;

use rtemis_r8::Error;
use rtemis_r8::access::ColumnFacts;
use rtemis_r8::declared::of_columns;
use rtemis_r8::diagnostic::Diagnostic;
use rtemis_r8::memory::MemoryShare;
use rtemis_r8::metadata::{ColumnKind, TableMetadata};
use rtemis_r8::problem::{Syntax, hides_content};
use rtemis_r8::table::owned::{
    ColumnBuilder, ColumnNames, ConvertOptions, Notes, OwnedColumn, Settings, Table, TableType,
    Worded,
};

use crate::arguments::{InferTypes, NamedColumns, recode_value, unknown_column};
use crate::descriptor::path_beside;
use crate::format::{Access, FileForm, FormArguments, Format, file_form};
use crate::memory::{ReadMemory, Source, text_need};
use crate::message::{UnreadRow, inference_lines, texts_missing, types_inferred};
use crate::outcome::Outcome;
use crate::records::{
    FileState, IoRefusal, factor_without_levels, header_state, read_refusal, text,
};
use crate::{
    ColumnSpec, ColumnsRead, Csv, Encoding, Limits, Options, ReadError, ReadOptions, Replacement,
    Scalar, Zone, decode,
};

mod write;

pub use write::{WriteTableOptions, write_table};

/// The text other than the empty one that is missing by default, which can be a value
/// of a column of texts, such as the code of a country.
const DEFAULT_MISSING: &str = "NA";

/// The function that the errors and the messages of a read name.
const FUNCTION: &str = "R8::read_table";

/// How [`read_table()`] reads a file, by default as R's `r8read_table()` does: the
/// format by the file's name, UTF-8, a type for each undeclared column that every
/// cell has, and `""` and `"NA"` as the texts of a missing cell. A host builds it
/// from `default()` and its setters.
#[derive(Debug, Clone)]
#[non_exhaustive]
pub struct ReadTableOptions {
    format: Option<Format>,
    delimiter: Option<String>,
    encoding: Option<Encoding>,
    infer_types: InferTypes,
    na_strings: Option<Vec<String>>,
    na_strings_in: Vec<(String, Vec<String>)>,
    recode_in: Vec<(String, Vec<(String, Scalar)>)>,
    limits: Limits,
    time_zone: Option<String>,
    descriptor: bool,
}

impl Default for ReadTableOptions {
    fn default() -> Self {
        ReadTableOptions {
            format: None,
            delimiter: None,
            encoding: None,
            infer_types: InferTypes::Strict,
            na_strings: None,
            na_strings_in: Vec::new(),
            recode_in: Vec::new(),
            limits: Limits::default(),
            time_zone: None,
            descriptor: true,
        }
    }
}

impl ReadTableOptions {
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

    /// With the encoding of a CSV or TSV file.
    pub fn encoding(mut self, encoding: Encoding) -> Self {
        self.encoding = Some(encoding);
        self
    }

    /// With how the columns that no type declares are read.
    pub fn infer_types(mut self, infer_types: InferTypes) -> Self {
        self.infer_types = infer_types;
        self
    }

    /// With the texts of a missing cell of any column.
    pub fn na_strings<T: Into<String>>(mut self, texts: impl IntoIterator<Item = T>) -> Self {
        self.na_strings = Some(texts.into_iter().map(Into::into).collect());
        self
    }

    /// With further texts of a missing cell of the column `column`.
    pub fn na_strings_in<T: Into<String>>(
        mut self,
        column: impl Into<String>,
        texts: impl IntoIterator<Item = T>,
    ) -> Self {
        let texts = texts.into_iter().map(Into::into).collect();
        self.na_strings_in.push((column.into(), texts));
        self
    }

    /// With the values that texts of the column `column` are read as.
    pub fn recode_in<T: Into<String>>(
        mut self,
        column: impl Into<String>,
        values: impl IntoIterator<Item = (T, Scalar)>,
    ) -> Self {
        let values = values.into_iter().map(|(t, v)| (t.into(), v)).collect();
        self.recode_in.push((column.into(), values));
        self
    }

    /// With the factors by which a limit such as `<0.3` is read as a number.
    pub fn limits(mut self, limits: Limits) -> Self {
        self.limits = limits;
        self
    }

    /// With the IANA name of the zone of the date-times without an offset, which
    /// are read as civil date-times without one.
    pub fn time_zone(mut self, zone: impl Into<String>) -> Self {
        self.time_zone = Some(zone.into());
        self
    }

    /// With whether a descriptor of the file counts. A file that has one is refused
    /// by default; `false` reads its cells alone, without the types, the units, and
    /// the rules that the descriptor states.
    pub fn descriptor(mut self, descriptor: bool) -> Self {
        self.descriptor = descriptor;
        self
    }
}

/// `(path, type, options, settings) -> (table, notes)`: the table that a CSV, TSV,
/// or Parquet file holds, every line and every cell of it, as a table of the type
/// `ty`, or without one a raven whose column types are those of the cells.
///
/// The notes state the texts `NA` of columns of texts and of factors that were read as
/// missing where the call does not name them, the types that samples of
/// the cells decided ([`InferTypes::Smart`]), and a use of memory above half the
/// limit.
///
/// The refusals: a path that is no file (`file_missing`); a file that is not read
/// (`file_unreadable`), a compressed one and one with a descriptor among them
/// ([`ReadTableOptions::descriptor()`]); an option that does not apply; a header
/// with an unnamed or a repeated column; lines of another number of cells than the
/// header (`lines_unequal`); cells that are not of their column's type
/// (`cells_unread`), which `recode_in`, `na_strings_in`, and `limits` complete; the
/// problems of the table under `ty` (`value_problems`); and the memory
/// (`read_memory`).
///
/// ```
/// use rtemis_r8::table::owned::Settings;
/// use rtemis_r8_io::{ReadTableOptions, read_table};
///
/// # let dir = std::env::temp_dir().join(format!("r8-read-table-{}", std::process::id()));
/// # std::fs::create_dir_all(&dir)?;
/// let path = dir.join("labs.csv");
/// std::fs::write(&path, "id,crp\na,0.3\nb,NA\n")?;
/// let (labs, notes) = read_table(&path, None, &ReadTableOptions::default(), &Settings::default())?;
/// assert_eq!((labs.rows(), labs.columns().len()), (2, 2));
/// assert!(notes.is_empty());
/// # std::fs::remove_dir_all(&dir)?;
/// # Ok::<(), Box<dyn std::error::Error>>(())
/// ```
pub fn read_table(
    path: impl AsRef<Path>,
    ty: Option<&TableType>,
    options: &ReadTableOptions,
    settings: &Settings,
) -> Result<(Table, Notes), Error> {
    let label = path.as_ref().display().to_string();
    let call = Call {
        path: path.as_ref(),
        label: &label,
        ty,
        options,
    };
    let mut memory = ReadMemory::new(settings.memory_limit, FUNCTION, &label, Source::File);
    let read = call.cells(&mut memory).map_err(|w| w.error(FUNCTION))?;
    let (raven, notes) = call.raven(read, memory.share())?;
    let Some(ty) = ty else {
        return Ok((raven, notes));
    };
    // The raven is no table of the caller, so the notes state none of what the type
    // replaces in it.
    let (made, mut converted) = raven.convert(ty, &ConvertOptions::default(), settings)?;
    converted.replaced = None;
    converted.memory_share = notes.memory_share;
    converted.worded = notes.worded;
    Ok((made, converted))
}

/// A call of [`read_table()`].
struct Call<'a> {
    path: &'a Path,
    label: &'a str,
    ty: Option<&'a TableType>,
    options: &'a ReadTableOptions,
}

/// The cells of a file whose every line and cell was read.
struct Cells {
    header: Vec<String>,
    specs: Vec<ColumnSpec>,
    read: ColumnsRead,
}

impl Call<'_> {
    /// The cells of the file, or the message of what was not read.
    fn cells(&self, memory: &mut ReadMemory) -> Result<Cells, Worded> {
        let (o, file) = (self.options, || self.label.to_string());
        let given = FormArguments {
            format: o.format,
            delimiter: o.delimiter.as_deref(),
            encoding: o.encoding,
            ..FormArguments::default()
        };
        let received = |argument: &str| match argument {
            "delimiter" => text(o.delimiter.as_deref().unwrap_or_default()),
            "encoding" => text(o.encoding.unwrap_or_default().name()),
            _ => text(self.label),
        };
        let form = file_form(self.label, Access::Read, given, &received)
            .map_err(|r| Worded::refusal(*r))?;
        if !self.path.is_file() {
            return Err(Worded::condition(FileState::Missing { file: file() }));
        }
        let read_options = ReadOptions::default().zone(self.zone()?);
        match form {
            FileForm::Delimited {
                compressed: true, ..
            } => Err(Worded::condition(FileState::Compressed { file: file() })),
            FileForm::Delimited {
                delimiter,
                encoding,
                ..
            } => self.delimited(delimiter, encoding, &read_options, memory),
            FileForm::Parquet => self.parquet(&read_options, memory),
        }
    }

    /// The zone of the date-times without an offset.
    fn zone(&self) -> Result<Option<Zone>, Worded> {
        let Some(name) = self.options.time_zone.as_deref() else {
            return Ok(None);
        };
        Zone::from_name(name).map(Some).map_err(|_| {
            Worded::refusal(IoRefusal::TimeZoneUnknown {
                zone: name.to_string(),
                nearest: rtemis_r8::zone::nearest(name),
                received: text(name),
            })
        })
    }

    /// The refusal of a file that is not read, and whether its text is in another
    /// encoding.
    fn unreadable(&self, why: impl ToString, encoding: bool) -> Worded {
        Worded::condition(FileState::Unreadable {
            file: self.label.to_string(),
            why: why.to_string(),
            encoding,
        })
    }

    /// The cells of a CSV or TSV file.
    fn delimited(
        &self,
        delimiter: u8,
        encoding: Encoding,
        options: &ReadOptions,
        memory: &mut ReadMemory,
    ) -> Result<Cells, Worded> {
        let beside = path_beside(self.label);
        if self.options.descriptor
            && Path::new(&path_beside(&self.path.to_string_lossy())).is_file()
        {
            return Err(self.described(Some(beside)));
        }
        let mut file = std::fs::File::open(self.path).map_err(|e| self.unreadable(e, false))?;
        let size = file
            .metadata()
            .map_err(|e| self.unreadable(e, false))?
            .len();
        let mut bytes = Vec::new();
        let mut take = |n: u64, bytes: &mut Vec<u8>| {
            use std::io::Read;
            (&mut file).take(n).read_to_end(bytes)
        };
        // The need of the text is admitted from the file's size and its first bytes,
        // which tell its encoding, before the file is loaded.
        take(2, &mut bytes).map_err(|e| self.unreadable(e, false))?;
        let need = text_need(size, &bytes, encoding);
        memory
            .admit_unshaped(&need)
            .map_err(|r| Worded::refusal(*r))?;
        bytes.reserve_exact(usize::try_from(size).unwrap_or(0));
        take(u64::MAX, &mut bytes).map_err(|e| self.unreadable(e, false))?;
        let decoded = decode(&bytes, encoding).map_err(|e| self.unreadable(e, true))?;
        let held = match &decoded {
            std::borrow::Cow::Owned(t) => (bytes.len() + t.len()) as u64,
            std::borrow::Cow::Borrowed(_) => bytes.len() as u64,
        };
        let csv = Csv::new(&decoded, Options::default().delimiter(delimiter))
            .map_err(|e| self.unreadable(e, false))?;
        let specs = self.specs(csv.header())?;
        let (rows, columns) = (csv.rows_bound(), specs.len() as u64);
        memory
            .admit(&csv.need(&specs, held), rows, columns)
            .map_err(|r| Worded::refusal(*r))?;
        let header = csv.header().to_vec();
        match csv.read(&specs, options) {
            Ok(read) => self.whole(header, specs, read),
            Err(e) => Err(self.failed(header, specs, e, memory, rows)),
        }
    }

    /// The cells of a Parquet file.
    #[cfg(feature = "parquet")]
    fn parquet(&self, options: &ReadOptions, memory: &mut ReadMemory) -> Result<Cells, Worded> {
        use crate::parquet::{Parquet, ParquetError};
        use crate::records::columns_unread_record;
        let label = self.label.to_string();
        let refused = |e: ParquetError| match e {
            ParquetError::Memory(r) => Worded::refusal(*r),
            ParquetError::Columns { unread, read, .. } => {
                Worded::new(move |s| columns_unread_record(&label, &unread, read, s))
            }
            e => self.unreadable(e, false),
        };
        let path = self.path.to_str();
        let path = path.ok_or_else(|| self.unreadable("its path is not UTF-8", false))?;
        let file = match Parquet::open(path) {
            Ok(file) => file,
            Err(e) => return Err(refused(e)),
        };
        if self.options.descriptor && file.key("r8").is_some() {
            return Err(self.described(None));
        }
        let header = file.header().to_vec();
        let specs = self.specs(&header)?;
        match file.read_within(&specs, options, memory) {
            Ok(read) => self.whole(header, specs, read),
            Err(ReadError::Parquet(e)) => Err(refused(e)),
            Err(e) => Err(self.failed(header, specs, e, memory, file.rows())),
        }
    }

    /// The refusal of a Parquet file by a build without Parquet.
    #[cfg(not(feature = "parquet"))]
    fn parquet(&self, _options: &ReadOptions, _memory: &mut ReadMemory) -> Result<Cells, Worded> {
        Err(Worded::condition(FileState::ParquetLeftOut {
            file: self.label.to_string(),
        }))
    }

    /// The refusal of a file with a descriptor, the file `descriptor` or the key `r8`.
    fn described(&self, descriptor: Option<String>) -> Worded {
        Worded::condition(FileState::Described {
            file: self.label.to_string(),
            descriptor,
        })
    }

    /// How each column of `header` is read: a declared one as its type declares, and
    /// another as the options state.
    fn specs(&self, header: &[String]) -> Result<Vec<ColumnSpec>, Worded> {
        if let Some(state) = header_state(self.label, header) {
            return Err(Worded::condition(state));
        }
        let o = self.options;
        let missing: Vec<&str> = match &o.na_strings {
            Some(given) => given.iter().map(String::as_str).collect(),
            None => vec!["", DEFAULT_MISSING],
        };
        let named: [NamedColumns<'_>; 2] = [
            (
                "na_strings_in",
                o.na_strings_in.iter().map(|(c, _)| &**c).collect(),
            ),
            ("recode_in", o.recode_in.iter().map(|(c, _)| &**c).collect()),
        ];
        if let Some(r) = unknown_column(&named, header) {
            return Err(Worded::refusal(r));
        }
        let undeclared = o
            .infer_types
            .kind(Default::default(), Source::File)
            .map_err(|r| Worded::refusal(*r))?;
        let columns = self.ty.map_or(&[][..], |t| &t.def().columns);
        let declared: std::collections::HashMap<&str, ColumnSpec> = of_columns(columns)
            .map(|c| (c.name, ColumnSpec::of_declared(&c)))
            .collect();
        let spec = |name: &String| {
            let spec = declared.get(&**name).cloned();
            let spec = spec.unwrap_or_else(|| ColumnSpec::new(undeclared.clone()).declared(false));
            let of = |c: &str| c == name;
            let own = o.na_strings_in.iter().filter(|(c, _)| of(c));
            let mut recode = Vec::new();
            for (t, v) in o
                .recode_in
                .iter()
                .filter(|(c, _)| of(c))
                .flat_map(|(_, v)| v)
            {
                let value = recode_value(name, t, Some(v.clone()), &spec.kind);
                recode.push((t.clone(), value.map_err(|r| Worded::refusal(*r))?));
            }
            Ok(spec
                .missing(missing.iter().copied())
                .missing_here(own.flat_map(|(_, texts)| texts.iter().cloned()))
                .recode(recode)
                .limits(o.limits))
        };
        header.iter().map(spec).collect()
    }

    /// The cells `read`, every one of the file.
    fn whole(
        &self,
        header: Vec<String>,
        specs: Vec<ColumnSpec>,
        read: ColumnsRead,
    ) -> Result<Cells, Worded> {
        if let Some(k) = read.factor_without_levels(&specs) {
            return Err(Worded::refusal(IoRefusal::FactorNoLevels {
                column: header[k].clone(),
                received: factor_without_levels(),
            }));
        }
        if read.rows > i32::MAX as u64 {
            return Err(Worded::condition(FileState::TooManyRows {
                file: self.label.to_string(),
                rows: read.rows,
            }));
        }
        Ok(Cells {
            header,
            specs,
            read,
        })
    }

    /// The message of the error `e` of a read of at most `rows` rows.
    fn failed(
        &self,
        header: Vec<String>,
        specs: Vec<ColumnSpec>,
        e: ReadError,
        memory: &ReadMemory,
        rows: u64,
    ) -> Worded {
        let mut read = match e {
            ReadError::Incomplete(e) => e.into_columns(),
            ReadError::Memory(e) => {
                return Worded::refusal(memory.refused(e, rows, header.len() as u64));
            }
            ReadError::Argument(r) => {
                return Worded::new(move |s| read_refusal(&header, &specs, &r, s));
            }
            e => return self.unreadable(e, false),
        };
        read.columns = read.columns.iter().map(empty).collect();
        read.texts.clear();
        let (label, limits) = (self.label.to_string(), self.options.limits);
        let ty = self.ty.map(|t| t.name().to_string());
        Worded::new(move |s| {
            let mut read = read.clone();
            read.withhold(&specs, hides_content(s));
            unread(&label, ty.as_deref(), limits, &header, &read, s)
        })
    }

    /// The raven of the cells `cells`, with the messages of the read.
    fn raven(&self, cells: Cells, share: Option<&MemoryShare>) -> Result<(Table, Notes), Error> {
        let Cells {
            header,
            specs,
            mut read,
        } = cells;
        let rows = read.rows as usize;
        let columns = std::mem::take(&mut read.columns);
        let mut metadata = TableMetadata::builder(columns.len());
        for c in &columns {
            metadata.push(c.stored_type(), ColumnFacts::default());
        }
        read.columns = columns.iter().map(empty).collect();
        let names = Arc::new(header.iter().map(String::as_str).collect::<ColumnNames>());
        let raven = Table::new(rows, names, columns, Arc::new(metadata.finish()))?;
        let mut notes = Notes::default();
        notes.memory_share = share.cloned();
        // The cells of texts and of factors that hold the default text, which a call
        // that names the text has asked for.
        let of_text = |k: usize| {
            matches!(
                read.columns[k].kind(),
                ColumnKind::Character | ColumnKind::Factor { .. }
            ) && !specs[k].missing_here.iter().any(|t| t == DEFAULT_MISSING)
        };
        let made_missing: Vec<(String, u64)> = (read.replaced.iter())
            .filter(|r| r.why == Replacement::Missing && of_text(r.column))
            .filter(|r| r.text.as_deref() == Some(DEFAULT_MISSING))
            .map(|r| (header[r.column].clone(), r.cells))
            .collect();
        if !read.decided.is_empty() {
            let (label, header, read) = (self.label.to_string(), header.clone(), read.clone());
            notes.worded.push(Worded::new(move |s| {
                let mut read = read.clone();
                read.withhold(&specs, hides_content(s));
                types_inferred(&label, read.rows, &inference_lines(&header, &read, s))
                    .expect("the lines of the columns that samples decided")
            }));
        }
        if self.options.na_strings.is_none() && !made_missing.is_empty() {
            let label = self.label.to_string();
            notes.worded.push(Worded::new(move |s| {
                texts_missing(&label, DEFAULT_MISSING, &made_missing, s)
            }));
        }
        Ok((raven, notes))
    }
}

/// The message of the lines and the cells that `read` lacks.
fn unread(
    label: &str,
    type_name: Option<&str>,
    limits: Limits,
    header: &[String],
    read: &ColumnsRead,
    s: &dyn Syntax,
) -> Diagnostic {
    let row = |u: &crate::Unread| UnreadRow {
        column: header[u.column].clone(),
        text: u.text.clone(),
        cells: u.cells,
        first_row: u.rows.first().map_or(1, |r| r + 1),
        form: match read.columns[u.column].kind() {
            ColumnKind::Date => Some("date".to_string()),
            ColumnKind::DateTime => Some("date-time".to_string()),
            ColumnKind::CivilDatetime => Some("civil date-time".to_string()),
            _ => None,
        },
    };
    let outcome = Outcome {
        label,
        type_name,
        rows: read.rows,
        columns: header.len() as u64,
        width: header.len(),
        lines: read.widths.iter().map(|w| (w.line, w.cells)).collect(),
        other_lines: read.other_widths,
        unread: read.unread.iter().map(row).collect(),
        limits,
    };
    outcome
        .failure(None, None, s)
        .expect("the lines or the cells of an incomplete read")
}

/// A column of the kind of `column` without a cell, for a message that states the
/// kind alone and so holds no cell of the table.
fn empty(column: &OwnedColumn) -> OwnedColumn {
    ColumnBuilder::with_capacity(column.kind(), 0, "a column without a cell")
        .ok()
        .and_then(|b| b.finish().ok())
        .unwrap_or_else(|| OwnedColumn::Integer(Default::default()))
}

#[cfg(test)]
mod tests;

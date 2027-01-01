//! The table of a file, for a host whose tables are the core's.

use std::collections::{HashMap, HashSet};
use std::path::Path;
use std::sync::Arc;
use std::time::Instant;

use rtemis_r8::Error;
use rtemis_r8::access::ColumnFacts;
#[cfg(feature = "parquet")]
use rtemis_r8::access::base64_decode;
use rtemis_r8::compiled::Snapshot;
use rtemis_r8::declared::of_columns;
use rtemis_r8::diagnostic::rules_dropped::RulesDropped;
use rtemis_r8::diagnostic::tables::IndexRefusal;
use rtemis_r8::diagnostic::{Diagnostic, Object, Received, Suggestion};
use rtemis_r8::ir::Logic;
use rtemis_r8::memory::MemoryShare;
use rtemis_r8::metadata::{ColumnKind, TableMetadata};
use rtemis_r8::problem::{Neutral, Syntax, hides_content};
use rtemis_r8::r8d::{self, Descriptor, Differ, FileRefused, Found, R8dError, TypeRefused};
use rtemis_r8::rules;
use rtemis_r8::table::owned::{
    ColumnBuilder, ColumnNames, ConvertOptions, DescribedPart, Notes, OwnedColumn, Settings, Table,
    TableError, TableType, Worded,
};

use crate::arguments::{InferTypes, NamedColumns, keep_text_refusal, recode_value, unknown_column};
use crate::descriptor::{
    DescribedCells, DescriptorChoice, DescriptorPlace, descriptor_place, refused_argument,
};
use crate::first_lines::{StatedForm, TextForm, text_form};
use crate::format::{Access, FileForm, FormArguments, Format, file_form};
use crate::load::{NotLoaded, load_bytes};
use crate::memory::{Layout, ReadMemory, Source};
use crate::message::{UnreadRow, inference_lines, texts_missing, types_inferred};
use crate::outcome::{Outcome, ReportCall};
#[cfg(feature = "parquet")]
use crate::parquet::{Parquet, ParquetError};
#[cfg(feature = "parquet")]
use crate::records::ColumnsUnread;
use crate::records::{
    FileState, IoRefusal, UnreadColumn, factor_without_levels, header_state, logical, number,
    read_refusal, text,
};
use crate::{
    Categoricals, ColumnSpec, ColumnsRead, Csv, Encoding, Header, Limits, Placed, ReadError,
    ReadOptions, Replacement, Scalar, UnreadForm, Zone, decode, factor_records, factor_sentences,
    read_as_text, unread_forms,
};

mod filtered;
mod start;
mod write;

use filtered::Text;
pub use filtered::{Condition, KeptRows, NotKept, NotRead};
pub use start::{TableStart, read_table_start};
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
#[derive(Debug, Clone, PartialEq)]
#[non_exhaustive]
pub struct ReadTableOptions {
    columns: Option<Vec<String>>,
    filter: Option<Logic>,
    format: Option<Format>,
    header: Option<bool>,
    delimiter: Option<String>,
    encoding: Option<Encoding>,
    infer_types: Option<InferTypes>,
    missing_strings: Option<Vec<String>>,
    missing_strings_in: Vec<(String, Vec<String>)>,
    missing_if_quoted: Option<bool>,
    recode_in: Vec<(String, Vec<(String, Scalar)>)>,
    limits: Limits,
    limits_in: Vec<(String, Limits)>,
    categoricals: Categoricals,
    keep_text_in: Vec<String>,
    time_zone: Option<String>,
    descriptor: Given,
    report: Option<usize>,
}

/// Which descriptor of the file a read takes.
#[derive(Debug, Clone, PartialEq)]
enum Given {
    Own,
    Ignored,
    File(String),
}

impl Default for ReadTableOptions {
    fn default() -> Self {
        ReadTableOptions {
            columns: None,
            filter: None,
            format: None,
            header: None,
            delimiter: None,
            encoding: None,
            infer_types: None,
            missing_strings: None,
            missing_strings_in: Vec::new(),
            missing_if_quoted: None,
            recode_in: Vec::new(),
            limits: Limits::default(),
            limits_in: Vec::new(),
            categoricals: Categoricals::default(),
            keep_text_in: Vec::new(),
            time_zone: None,
            descriptor: Given::Own,
            report: None,
        }
    }
}

impl ReadTableOptions {
    /// With the columns that are read, by name, in the order given; every column by
    /// default. The table has these columns alone, and an argument by column and a type meet
    /// a file of them. Another column refuses nothing and is not read, but one that the
    /// condition of [`ReadTableOptions::filter()`] reads.
    pub fn columns<T: Into<String>>(mut self, columns: impl IntoIterator<Item = T>) -> Self {
        self.columns = Some(columns.into_iter().map(Into::into).collect());
        self
    }

    /// With the condition of the rows that are read: the table is the one that a read of
    /// the whole file and [`Table::filter()`] give, each column with the type that every
    /// cell of the file gives it. The condition reads any column of the file, also one that
    /// [`ReadTableOptions::columns()`] leaves out.
    ///
    /// Of a Parquet file the row groups whose statistics exclude the condition stay unread,
    /// and of the columns that the condition does not read, those without a row that it
    /// keeps. A condition that is missing in a row is refused. A cell of a row that the condition
    /// leaves out is not checked, where another
    /// column holds it, and refuses nothing.
    pub fn filter(mut self, condition: Logic) -> Self {
        self.filter = Some(condition);
        self
    }

    /// With the format of the file, in place of the one that its name ends in.
    pub fn format(mut self, format: Format) -> Self {
        self.format = Some(format);
        self
    }

    /// With whether the first line of a CSV or TSV file holds the names of the columns, in
    /// place of what the first lines show ([`crate::text_form()`]). Without them every line is
    /// a row, and the columns are `x_1`, `x_2`, and so on.
    pub fn header(mut self, header: bool) -> Self {
        self.header = Some(header);
        self
    }

    /// With the character between two cells of a CSV or TSV file, in place of the one that
    /// the first lines of a CSV file show and of the tab of a TSV file.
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
        self.infer_types = Some(infer_types);
        self
    }

    /// With the texts of a missing cell of any column.
    pub fn missing_strings<T: Into<String>>(mut self, texts: impl IntoIterator<Item = T>) -> Self {
        self.missing_strings = Some(texts.into_iter().map(Into::into).collect());
        self
    }

    /// With further texts of a missing cell of the column `column`.
    pub fn missing_strings_in<T: Into<String>>(
        mut self,
        column: impl Into<String>,
        texts: impl IntoIterator<Item = T>,
    ) -> Self {
        let texts = texts.into_iter().map(Into::into).collect();
        self.missing_strings_in.push((column.into(), texts));
        self
    }

    /// With whether a text of a missing cell makes a quoted cell of a CSV or TSV file
    /// missing, as it does by default; with `false`, a quoted cell of a column of text is a
    /// text, unless [`ReadTableOptions::missing_strings_in()`] names it.
    pub fn missing_if_quoted(mut self, missing_if_quoted: bool) -> Self {
        self.missing_if_quoted = Some(missing_if_quoted);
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

    /// With the factors of the limits of `column`, each in place of that of
    /// [`ReadTableOptions::limits()`]. Repeated for another column.
    pub fn limits_in(mut self, column: impl Into<String>, limits: Limits) -> Self {
        self.limits_in.push((column.into(), limits));
        self
    }

    /// With the columns of few values that are read as factors, none by default.
    /// [`InferTypes::None`] refuses them, since it reads every column as text.
    pub fn categoricals(mut self, categoricals: Categoricals) -> Self {
        self.categoricals = categoricals;
        self
    }

    /// With the columns whose original texts the table holds: beside `crp` a column
    /// `crp.text`, whose fact `of` names `crp`, with the text of each cell that did not
    /// read as written, such as `-99` where it is missing. It is sensitive where the
    /// type of the read marks `crp` so.
    pub fn keep_text_in<T: Into<String>>(mut self, columns: impl IntoIterator<Item = T>) -> Self {
        self.keep_text_in = columns.into_iter().map(Into::into).collect();
        self
    }

    /// With the IANA name of the zone of the date-times without an offset, which
    /// are read as civil date-times without one.
    pub fn time_zone(mut self, zone: impl Into<String>) -> Self {
        self.time_zone = Some(zone.into());
        self
    }

    /// With whether the descriptor that the file has counts, as it does by default;
    /// `false` reads the cells alone, without the types, the units, and the rules
    /// that the descriptor states.
    pub fn descriptor(mut self, descriptor: bool) -> Self {
        self.descriptor = match descriptor {
            true => Given::Own,
            false => Given::Ignored,
        };
        self
    }

    /// With the descriptor of the `.r8h` file at `path`, in place of the file's own.
    pub fn descriptor_file(mut self, path: impl Into<String>) -> Self {
        self.descriptor = Given::File(path.into());
        self
    }

    /// With what a report of the file states: a profile of each column
    /// ([`ColumnsRead::profiles`]), and at most `limit` cells of a column that do not
    /// read, with their rows. A read by a descriptor gives neither.
    pub fn report(mut self, limit: usize) -> Self {
        self.report = Some(limit);
        self
    }

    /// The options given that state how the cells read, by their names in a call.
    fn of_cells(&self) -> Vec<&'static str> {
        [
            ("infer_types", self.infer_types.is_some()),
            ("missing_strings", self.missing_strings.is_some()),
            ("missing_strings_in", !self.missing_strings_in.is_empty()),
            ("missing_if_quoted", self.missing_if_quoted.is_some()),
            ("recode_in", !self.recode_in.is_empty()),
            ("limits", self.limits != Limits::default()),
            ("limits_in", !self.limits_in.is_empty()),
            ("categorical_text_max_levels", self.categoricals.text > 0),
            (
                "categorical_integer_max_levels",
                self.categoricals.integer > 0,
            ),
            ("keep_text_in", !self.keep_text_in.is_empty()),
            ("header", self.header.is_some()),
            ("delimiter", self.delimiter.is_some()),
            ("encoding", self.encoding.is_some()),
            ("time_zone", self.time_zone.is_some()),
        ]
        .into_iter()
        .filter_map(|(name, given)| given.then_some(name))
        .collect()
    }
}

/// `(path, type, options, settings) -> (table, notes)`: the table that a CSV, TSV,
/// or Parquet file holds, every line and every cell of it, as a table of the type
/// `ty`, or without one a raven whose column types are those of the cells.
///
/// A file that a write described has a descriptor: under the key `r8` of a Parquet
/// file, and beside a CSV or TSV file in the file of its name and `.r8h`. The read
/// gives the table that it describes, with its type, its units, and its rules, under
/// the declaration that the descriptor holds: a host whose declarations can differ
/// calls [`Table::with_registered_type()`].
///
/// A CSV or TSV file that is a gzip stream is decompressed, by its first two bytes,
/// whatever its name ([`crate::load_bytes()`]).
///
/// With [`ReadTableOptions::columns()`] the table has the columns named, those that its
/// type declares in declared order and then the others in the order given. Of a file with
/// a descriptor it is what [`Table::select()`] gives of the whole table: a raven where the
/// type requires a column left out.
///
/// The character between two cells of a CSV file is that of
/// [`ReadTableOptions::delimiter()`], or the one that its first lines show
/// ([`crate::text_form()`]). The first line of a CSV or TSV file holds the names of the
/// columns, or a row under [`ReadTableOptions::header()`] `false`; a file whose first line
/// looks like a row is refused where the call does not state which it is.
///
/// The notes state a character between the cells that is no comma and that no option
/// states, a file of one line, columns read as text whose every cell is a number with a
/// decimal comma or a date such as `31/12/2024` ([`crate::unread_forms()`]), the texts `NA` of columns of texts and of factors that were read as
/// missing where the call does not name them, the types that samples of
/// the cells decided ([`InferTypes::Smart`]), the descriptor that the read took, and a
/// use of memory above half the limit.
///
/// A column that a Parquet file marks as a factor, in the key `ARROW:schema` that arrow,
/// pandas, and Polars write, reads as a factor of the levels that the file lists, in their
/// order and with those that no cell has. An ordered factor whose lists differ between parts
/// of the file, and a column without a whole list, read as text. A note states each of
/// these, and the order of each ordered factor. The call decides over the file: with
/// `infer_types` of [`InferTypes::None`] the column is text, and a declared factor has the
/// levels of its type, which must not turn the order of an ordered factor of the file
/// (`levels_reversed`). A declared open factor has the levels of the file, and the ordered
/// flag of its type. A text of `recode_in` renames its level, and joins it to a level that
/// has the new name.
///
/// The refusals: a path that is no file (`file_missing`); a file that is not read
/// (`file_unreadable`), as one of columns that no r8 type holds, where the call does not
/// leave them out; a name of a column that the file lacks (`unknown_column`); a damaged
/// gzip stream (`file_not_decompressed`); an option that
/// does not apply, as none that states how the cells read applies to a file with a
/// descriptor (`descriptor_option`); a type other than the descriptor's
/// (`descriptor_type`); a file other than the one that its descriptor describes
/// (`descriptor_columns`, `descriptor_rows`, `descriptor_cells`); more than one character
/// that can stand between the cells (`delimiter_unclear`); a first line that looks like a
/// row (`header_unclear`); a header
/// with an unnamed or a repeated column; lines of another number of cells than the
/// header (`lines_unequal`); cells that are not of their column's type
/// (`cells_unread`), which `recode_in`, `missing_strings_in`, and `limits` complete; the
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
    let call = ReadCall {
        function: FUNCTION,
        path: path.as_ref(),
        label: &label,
        ty,
        options,
    };
    let read = call.cells(settings)?;
    match read.failure(None) {
        Some(why) => Err(why.error(FUNCTION)),
        None => read.into_table(settings),
    }
}

/// `(path, options) -> columns`: the columns of a file that [`read_table()`] refuses to
/// read, each with its form, such as `lists or records`, in the order of the file, or of
/// the columns that `options` names; none for a CSV or TSV file. A host lists them, and
/// reads the others by [`ReadTableOptions::columns()`]. No cell is read. The refusals are
/// those of [`read_table()`] for a file that does not open and for a name of `columns`.
pub fn unread_columns(
    path: impl AsRef<Path>,
    options: &ReadTableOptions,
) -> Result<Vec<UnreadColumn>, Error> {
    let label = path.as_ref().display().to_string();
    let call = ReadCall {
        function: FUNCTION,
        path: path.as_ref(),
        label: &label,
        ty: None,
        options,
    };
    call.unread_columns().map_err(|w| w.error(FUNCTION))
}

/// A read of a file in two steps, for a host that reports the cells that do not read:
/// [`ReadCall::cells()`] reads the file, and [`ReadCells::into_table()`] makes the table of
/// what [`read_table()`] gives. The fields other than the first and the third are the
/// arguments of [`read_table()`].
#[derive(Debug, Clone, Copy)]
pub struct ReadCall<'a> {
    /// The qualified name of the function that the errors and the messages name, such as
    /// `R8::check_file`.
    pub function: &'static str,
    /// The path of the file.
    pub path: &'a Path,
    /// The file as the call of the user names it, which the messages state.
    pub label: &'a str,
    /// The type of the table.
    pub ty: Option<&'a TableType>,
    /// How the file is read.
    pub options: &'a ReadTableOptions,
}

/// What [`ReadCall::cells()`] reads of a file: every cell, those that do not read as
/// missing cells.
#[derive(Debug)]
pub struct ReadCells<'a> {
    call: ReadCall<'a>,
    cells: Cells,
    memory: ReadMemory,
    start: Instant,
}

/// The one message of a read that gave a table, but for the table and the time, which
/// [`ReadMessage::record()`] takes at the end of the read.
#[derive(Debug)]
pub struct ReadMessage {
    label: String,
    /// The descriptor that the read takes, as the message names it.
    by: Option<String>,
    /// The columns of the file, where the read takes some of them.
    of: Option<u64>,
    /// What the read found, `None` for a read by a descriptor.
    facts: Option<ReadFacts>,
    start: Instant,
}

impl ReadMessage {
    /// `(message, type, shape, lines, syntax) -> diagnostic`: the message `file_read` of the
    /// table of the type `ty` and of the rows and the columns `shape`, with the time since
    /// the read began. Below it stand what the read found of the file, such as the types that
    /// samples decided, in one message, so that a host that counts repeated messages shows
    /// them whole with the file; and `said`, such as a line on the declaration of `ty`.
    pub fn record(
        &self,
        ty: &TableType,
        (rows, columns): (u64, u64),
        said: impl IntoIterator<Item = String>,
        s: &dyn Syntax,
    ) -> Diagnostic {
        let mut lines = self.facts.as_ref().map_or_else(Vec::new, |f| f.lines(s));
        lines.extend(said);
        let value = (!ty.is_raven()).then(|| ty.name().to_string());
        r8d::read_message(
            &self.label,
            value.as_deref(),
            self.by.as_deref(),
            Some((rows, columns)),
            self.of,
            self.start.elapsed().as_secs_f64(),
            &lines,
        )
    }
}

/// What a read without a descriptor found of a file, which its messages state.
#[derive(Debug)]
struct ReadFacts {
    header: Vec<String>,
    specs: Vec<ColumnSpec>,
    /// The read with a column of each kind without a cell.
    read: ColumnsRead,
    form: Option<TextForm>,
    /// The columns of a CSV or TSV file whose form stayed text.
    unread: Vec<UnreadForm>,
}

impl ReadFacts {
    /// The lines of the one message of the read.
    fn lines(&self, s: &dyn Syntax) -> Vec<String> {
        let mut read = self.read.clone();
        read.withhold(&self.specs, hides_content(s));
        let mut lines = self.form.map_or_else(Vec::new, |f| f.sentences(s));
        lines.extend(inference_lines(&self.header, &read, s));
        lines.extend(self.unread.iter().map(|f| f.sentence(s)));
        lines.extend(factor_sentences(&self.header, &read.factors, s));
        lines
    }

    /// The messages of the read, each on its own, for a host that states no message of a read
    /// without a descriptor; `kept` are those of its condition, and `na_by_default` is
    /// whether the call leaves the texts of a missing cell to the default.
    fn apart(self, label: &str, kept: Vec<Worded>, na_by_default: bool) -> Vec<Worded> {
        let ReadFacts {
            header,
            specs,
            mut read,
            form,
            unread,
        } = self;
        let mut out = Vec::new();
        let factors = std::mem::take(&mut read.factors);
        for k in 0..factor_records(label, &header, &factors, &Neutral).len() {
            let (label, header, factors) = (label.to_string(), header.clone(), factors.clone());
            let said =
                move |s: &dyn Syntax| factor_records(&label, &header, &factors, s).swap_remove(k);
            out.push(Worded::new(said));
        }
        out.extend(kept);
        if let Some(form) = form {
            for k in 0..form.records(label, &Neutral).len() {
                let label = label.to_string();
                let said = move |s: &dyn Syntax| form.records(&label, s).swap_remove(k);
                out.push(Worded::new(said));
            }
        }
        for form in unread {
            let label = label.to_string();
            let said = move |s: &dyn Syntax| read_as_text(&label, &form.sentence(s));
            out.push(Worded::new(said));
        }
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
            let (label, header, read) = (label.to_string(), header.clone(), read.clone());
            out.push(Worded::new(move |s| {
                let mut read = read.clone();
                read.withhold(&specs, hides_content(s));
                types_inferred(&label, read.rows, &inference_lines(&header, &read, s))
                    .expect("the lines of the columns that samples decided")
            }));
        }
        if na_by_default && !made_missing.is_empty() {
            let label = label.to_string();
            out.push(Worded::new(move |s| {
                texts_missing(&label, DEFAULT_MISSING, &made_missing, s)
            }));
        }
        out
    }
}

impl<'a> ReadCells<'a> {
    /// The columns of the file, and those that the read takes.
    pub fn header(&self) -> &Header {
        &self.cells.header
    }

    /// The character between two cells and the header, as the call states them or as the
    /// first lines show them; `None` for a Parquet file.
    pub fn form(&self) -> Option<TextForm> {
        self.cells.form
    }

    /// How each column of the read was read.
    pub fn specs(&self) -> &[ColumnSpec] {
        &self.cells.specs
    }

    /// The columns, with the lines and the cells that do not read, and with each recoded cell
    /// and each replaced one.
    pub fn columns(&self) -> &ColumnsRead {
        &self.cells.read
    }

    /// The rows of the file that the condition of the read keeps, where it has one.
    pub fn rows_kept(&self) -> Option<&KeptRows> {
        self.cells.filtered.as_ref()
    }

    /// The message of the lines and the cells that do not read (`lines_unequal`,
    /// `cells_unread`), `None` where all of them read. It suggests the call `report`.
    pub fn failure(&self, report: Option<ReportCall<'_>>) -> Option<Worded> {
        let read = &self.cells.read;
        if read.other_widths == 0 && read.unread.is_empty() {
            return None;
        }
        // What the message states: the message holds no cell of the table.
        let read = ColumnsRead {
            rows: read.rows,
            columns: read.columns.iter().map(empty).collect(),
            unread: read.unread.clone(),
            widths: read.widths.clone(),
            other_widths: read.other_widths,
            ..ColumnsRead::default()
        };
        let (label, limits) = (self.call.label.to_string(), self.call.options.limits);
        let ty = self.call.ty.cloned();
        let (header, specs) = (&self.cells.header, self.cells.specs.clone());
        let (names, width) = (header.names().to_vec(), header.of_file().len());
        let report = report.map(|r| r.suggestion());
        Some(Worded::new(move |s| {
            let mut read = read.clone();
            read.withhold(&specs, hides_content(s));
            let report = report.clone();
            let ty = ty.as_ref().map(|t| match t.is_unnamed() {
                true => s.function(&t.name().to_string()),
                false => t.name().to_string(),
            });
            unread(
                &label,
                ty.as_deref(),
                limits,
                (&names, width),
                &read,
                report,
                s,
            )
        }))
    }

    /// Admits the memory of the host's vectors of the columns in the layout `layout`, for a
    /// host that frees each column once its vector is built
    /// ([`ColumnsRead::result_need()`]), or gives the message of its refusal
    /// (`read_memory`). The notes of the table state the largest need of the read.
    pub fn admit(&mut self, layout: Layout) -> Result<(), Worded> {
        let read = &self.cells.read;
        let (need, columns) = (read.result_need(layout), read.columns.len() as u64);
        let admitted = self.memory.admit(&need, read.rows, columns);
        admitted.map_err(|r| Worded::refusal(*r))
    }

    /// The facts of the message `memory_share` of the largest need so far, for a host that
    /// reports a read without a table; `None` where no need was above half the limit.
    pub fn memory_share(&self) -> Option<&MemoryShare> {
        self.memory.share()
    }

    /// The columns of the file, how each column was read, the cells, and the form of a CSV or
    /// TSV file, for a host that reports a read without a table.
    pub fn into_read(self) -> (Header, Vec<ColumnSpec>, ColumnsRead, Option<TextForm>) {
        let c = self.cells;
        (c.header, c.specs, c.read, c.form)
    }

    /// The table of the cells, with the notes, as [`read_table()`] gives them. A cell that
    /// does not read is missing in it, so a caller reads [`ReadCells::failure()`] first.
    pub fn into_table(self, settings: &Settings) -> Result<(Table, Notes), Error> {
        let na_by_default = self.call.options.missing_strings.is_none();
        let (table, mut notes, mut said) = self.into_table_and_message(settings)?;
        match said.facts.take() {
            Some(facts) => {
                let kept = std::mem::take(&mut notes.worded);
                notes.worded = facts.apart(&said.label, kept, na_by_default);
            }
            None => {
                let shape = (table.rows() as u64, table.columns().len() as u64);
                let said = said.record(table.table_type(), shape, None, &Neutral);
                notes.worded.push(Worded::new(move |_| said.clone()));
            }
        }
        Ok((table, notes))
    }

    /// [`ReadCells::into_table()`] for a host that states one message of each read: the notes
    /// leave out what the message states, and the host words it once its own columns are made.
    pub fn into_table_and_message(
        self,
        settings: &Settings,
    ) -> Result<(Table, Notes, ReadMessage), Error> {
        let ReadCells {
            call,
            cells,
            memory,
            start,
        } = self;
        let of = &cells.header;
        let mut said = ReadMessage {
            label: call.label.to_string(),
            by: cells.described.as_ref().map(|by| by.found().by()),
            of: of.is_chosen().then(|| of.of_file().len() as u64),
            facts: None,
            start,
        };
        if cells.described.is_some() {
            let (table, notes) = call.described(cells, memory.share(), settings)?;
            return Ok((table, notes, said));
        }
        let kept = cells.filtered.clone();
        let (raven, notes, facts) = call.raven(cells, memory.share())?;
        said.facts = Some(facts);
        let Some(ty) = call.ty else {
            return Ok((raven, notes, said));
        };
        // The raven is no table of the caller, so the notes state none of what the type
        // replaces in it.
        let (made, mut converted) = raven
            .convert(ty, &ConvertOptions::default(), settings)
            .map_err(|e| match &kept {
                Some(kept) => e.map_rows(|k| kept.row(k)),
                None => e,
            })?;
        let made = match ty.is_unnamed() {
            true => {
                let (made, dropped) = as_raven(&made, &raven, settings)?;
                converted.rules_dropped = dropped;
                made
            }
            false => made,
        };
        converted.replaced = None;
        converted.memory_share = notes.memory_share;
        converted.rows_missing = notes.rows_missing;
        converted.comparisons_nan = notes.comparisons_nan;
        converted.worded = notes.worded;
        Ok((made, converted, said))
    }
}

/// The cells of a file.
#[derive(Debug)]
struct Cells {
    header: Header,
    specs: Vec<ColumnSpec>,
    read: ColumnsRead,
    described: Option<By>,
    /// What the condition of the read left out, where it has one.
    filtered: Option<KeptRows>,
    /// The form of the text of a CSV or TSV file.
    form: Option<TextForm>,
}

/// The descriptor by which a file is read.
#[derive(Debug)]
struct By {
    descriptor: Descriptor,
    /// Its `.r8h` file, `None` for the key `r8` of the file of the cells.
    file: Option<String>,
}

impl By {
    fn found(&self) -> Found<'_> {
        self.file.as_deref().map_or(Found::Key, Found::File)
    }
}

impl<'a> ReadCall<'a> {
    /// Reads the cells of the file. The refusals are those of [`read_table()`] but for the
    /// lines and the cells that do not read, which [`ReadCells::failure()`] states; a file
    /// with a descriptor is refused for its cells here (`descriptor_cells`).
    pub fn cells(&self, settings: &Settings) -> Result<ReadCells<'a>, Error> {
        let start = Instant::now();
        let limit = settings.memory_limit;
        let mut memory = ReadMemory::new(limit, self.function, self.label, Source::File);
        let cells = self.read_file(&mut memory, settings)?;
        Ok(ReadCells {
            call: *self,
            cells,
            memory,
            start,
        })
    }

    /// The form of the file, by its name and the options.
    fn form(&self) -> Result<FileForm, Worded> {
        let o = self.options;
        let given = FormArguments {
            format: o.format,
            header: o.header,
            delimiter: o.delimiter.as_deref(),
            encoding: o.encoding,
            missing_if_quoted: o.missing_if_quoted,
            ..FormArguments::default()
        };
        let received = |argument: &str| match argument {
            "delimiter" => text(o.delimiter.as_deref().unwrap_or_default()),
            "encoding" => text(o.encoding.unwrap_or_default().name()),
            "header" => logical(o.header.unwrap_or_default()),
            _ => crate::records::path(self.label),
        };
        let form = file_form(self.label, Access::Read, given, &received)
            .map_err(|r| Worded::refusal(*r))?;
        if !self.path.is_file() {
            let file = self.label.to_string();
            let directory = self.path.is_dir();
            return Err(Worded::condition(FileState::Missing { file, directory }));
        }
        Ok(form)
    }

    /// How the options read the cells.
    fn read_options(&self) -> Result<ReadOptions, Worded> {
        let o = self.options;
        let options = ReadOptions::default()
            .zone(self.zone()?)
            .missing_if_quoted(o.missing_if_quoted.unwrap_or(true))
            .categoricals(o.categoricals);
        Ok(match o.report {
            Some(limit) => options.profile(true).limit(limit),
            None => options,
        })
    }

    /// The descriptor that the options take.
    fn choice(&self) -> DescriptorChoice<'_> {
        match &self.options.descriptor {
            Given::Own => DescriptorChoice::Own,
            Given::Ignored => DescriptorChoice::Ignored,
            Given::File(path) => DescriptorChoice::File(path),
        }
    }

    /// The cells of the file, or the message of what was not read.
    fn read_file(&self, memory: &mut ReadMemory, settings: &Settings) -> Result<Cells, Error> {
        let of = |w: Worded| w.error(self.function);
        let form = self.form().map_err(of)?;
        let read_options = self.read_options().map_err(of)?;
        let choice = self.choice();
        match form {
            FileForm::Delimited {
                format,
                delimiter,
                encoding,
                header,
            } => {
                let by = self.beside(format, choice).map_err(of)?;
                let form = (delimiter, header);
                self.delimited(form, encoding, by, &read_options, (memory, settings))
            }
            FileForm::Parquet => {
                let by = self.beside(Format::Parquet, choice).map_err(of)?;
                let of_key = matches!(choice, DescriptorChoice::Own);
                self.parquet(by, of_key, &read_options, (memory, settings))
            }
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

    /// The form of `text` ([`text_form()`]), of which the call states `delimiter` and
    /// `header`; that of a file with a descriptor, which a write writes, has a comma and the
    /// names of the columns.
    fn text_form(
        &self,
        (delimiter, header): (Option<u8>, Option<bool>),
        by: Option<&By>,
        text: &str,
        is_whole: bool,
    ) -> Result<TextForm, Worded> {
        let o = self.options;
        let declared = self.ty.map_or(&[][..], |t| &t.def().columns);
        let of_filter = o.filter.as_ref().map_or_else(Vec::new, rules::reads);
        let named = (o.columns.iter().flatten())
            .chain(&of_filter)
            .chain(o.missing_strings_in.iter().map(|(c, _)| c))
            .chain(o.recode_in.iter().map(|(c, _)| c))
            .chain(o.limits_in.iter().map(|(c, _)| c))
            .chain(&o.keep_text_in);
        let stated = StatedForm {
            delimiter: delimiter.or(by.map(|_| b',')),
            header: header.or(by.map(|_| true)),
            names: (of_columns(declared).map(|c| c.name))
                .chain(named.map(String::as_str))
                .collect(),
            missing: o
                .missing_strings
                .iter()
                .flatten()
                .map(String::as_str)
                .collect(),
        };
        text_form(text, self.label, &stated, is_whole).map_err(Worded::condition)
    }

    /// The cells of a CSV or TSV file.
    fn delimited(
        &self,
        stated: (Option<u8>, Option<bool>),
        encoding: Encoding,
        by: Option<By>,
        options: &ReadOptions,
        (memory, settings): (&mut ReadMemory, &Settings),
    ) -> Result<Cells, Error> {
        let of = |w: Worded| w.error(self.function);
        let loaded = load_bytes(self.path, self.label, encoding, memory);
        let bytes = loaded.map_err(|e| match e {
            NotLoaded::File(state) => of(Worded::condition(state)),
            NotLoaded::Memory(r) => of(Worded::refusal(*r)),
        })?;
        let decoded = decode(&bytes, encoding).map_err(|e| of(self.unreadable(e, true)))?;
        let held = match &decoded {
            std::borrow::Cow::Owned(t) => (bytes.len() + t.len()) as u64,
            std::borrow::Cow::Borrowed(_) => bytes.len() as u64,
        };
        let form = self
            .text_form(stated, by.as_ref(), &decoded, true)
            .map_err(of)?;
        let csv = Csv::new(&decoded, form.options()).map_err(|e| of(self.unreadable(e, false)))?;
        let csv = self.choose(csv).map_err(of)?;
        let options = self.reading(Format::Csv, by.as_ref(), options);
        let text = Text { csv: &csv, held };
        let cells = self.read(&text, csv.columns(), by, &options, (memory, settings))?;
        Ok(Cells {
            form: Some(form),
            ..cells
        })
    }

    /// The text with the columns that the options name, and those of the condition.
    fn choose<'t>(&self, csv: Csv<'t>) -> Result<Csv<'t>, Worded> {
        match &self.options.columns {
            Some(columns) => csv
                .choose_for(columns, self.options.filter.as_ref())
                .map_err(not_chosen),
            None => Ok(csv),
        }
    }

    /// The columns that a read refuses ([`unread_columns()`]).
    fn unread_columns(&self) -> Result<Vec<UnreadColumn>, Worded> {
        match self.form()? {
            FileForm::Delimited { .. } => Ok(Vec::new()),
            #[cfg(feature = "parquet")]
            FileForm::Parquet => match self.open_file()? {
                Ok(_) => Ok(Vec::new()),
                Err(ParquetError::Columns(c)) => Ok(c.unread),
                Err(e) => Err(self.parquet_refused(e)),
            },
            #[cfg(not(feature = "parquet"))]
            FileForm::Parquet => Err(Worded::condition(FileState::ParquetLeftOut {
                file: self.label.to_string(),
            })),
        }
    }

    /// The Parquet file, with the columns that the options name and those of the condition,
    /// or why it does not open.
    #[cfg(feature = "parquet")]
    fn open_file(&self) -> Result<Result<Parquet, ParquetError>, Worded> {
        let path = self.path.to_str();
        let path = path.ok_or_else(|| self.unreadable("its path is not UTF-8", false))?;
        let columns = self.options.columns.as_deref();
        Ok(Parquet::open_for(
            path,
            columns,
            self.options.filter.as_ref(),
        ))
    }

    /// The open Parquet file, with the columns that the options name.
    #[cfg(feature = "parquet")]
    fn open_parquet(&self) -> Result<Parquet, Worded> {
        self.open_file()?.map_err(|e| self.parquet_refused(e))
    }

    /// The message of a Parquet file that does not read.
    #[cfg(feature = "parquet")]
    fn parquet_refused(&self, e: ParquetError) -> Worded {
        match e {
            ParquetError::Memory(r) => Worded::refusal(*r),
            ParquetError::Choice(r) => not_chosen(r),
            // The label, by which the call names the file, in place of its path.
            ParquetError::Columns(c) => {
                let c = ColumnsUnread {
                    file: self.label.to_string(),
                    ..c
                };
                Worded::new(move |s| crate::records::columns_unread_record(&c, s))
            }
            e => self.unreadable(e, false),
        }
    }

    /// The cells of a Parquet file.
    #[cfg(feature = "parquet")]
    fn parquet(
        &self,
        mut by: Option<By>,
        of_key: bool,
        options: &ReadOptions,
        of_call: (&mut ReadMemory, &Settings),
    ) -> Result<Cells, Error> {
        let of = |w: Worded| w.error(self.function);
        let file = self.open_parquet().map_err(of)?;
        if let Some(key) = file.key("r8").filter(|_| of_key) {
            by = Some(self.by(&base64_decode(key), None).map_err(of)?);
        }
        if by.is_none() {
            self.check_order(&file, of_call.0).map_err(of)?;
        }
        let options = self.reading(Format::Parquet, by.as_ref(), options);
        self.read(&file, file.columns(), by, &options, of_call)
    }

    /// The refusal of a type that turns the order of a factor of the file.
    #[cfg(feature = "parquet")]
    fn check_order(&self, file: &Parquet, memory: &mut ReadMemory) -> Result<(), Worded> {
        if self.ty.is_none() {
            return Ok(());
        }
        let refused = file.order_refusal(&self.specs(file.columns(), None)?, memory);
        match refused.map_err(|e| self.parquet_refused(e))? {
            Some(r) => Err(Worded::refusal(*r)),
            None => Ok(()),
        }
    }

    /// The refusal of a Parquet file by a build without Parquet.
    #[cfg(not(feature = "parquet"))]
    fn parquet(
        &self,
        _by: Option<By>,
        _of_key: bool,
        _options: &ReadOptions,
        _of_call: (&mut ReadMemory, &Settings),
    ) -> Result<Cells, Error> {
        let file = self.label.to_string();
        Err(Worded::condition(FileState::ParquetLeftOut { file }).error(self.function))
    }

    /// The descriptor of the `.r8h` file that the read of a file of `format` takes.
    fn beside(&self, format: Format, choice: DescriptorChoice<'_>) -> Result<Option<By>, Worded> {
        let of = self.path.to_string_lossy();
        let Some(DescriptorPlace::File { path, named }) = descriptor_place(&of, format, choice)
        else {
            return Ok(None);
        };
        if !Path::new(&path).is_file() {
            return match named {
                true => Err(Worded::new(move |s| {
                    let directory = Path::new(&path).is_dir();
                    let missing = FileState::Missing {
                        file: path.clone(),
                        directory,
                    };
                    let mut error = Diagnostic::condition(&missing, s);
                    error.argument = Some("descriptor".into());
                    error
                })),
                false => Ok(None),
            };
        }
        let bytes = std::fs::read(&path);
        let bytes = bytes.map_err(|e| {
            let error = R8dError::Io(e.to_string());
            file_refused(error, format!("`{path}`"), true)
        })?;
        // The messages name the descriptor by its name alone, since they name the file by
        // the path of the call.
        let name = Path::new(&path).file_name();
        let name = name.map_or(path.clone(), |n| n.to_string_lossy().into_owned());
        self.by(&bytes, Some(name)).map(Some)
    }

    /// The descriptor of `bytes`, of the `.r8h` file `file` or of the key `r8`, by which
    /// a call without an option of the cells and without another type reads.
    fn by(&self, bytes: &[u8], file: Option<String>) -> Result<By, Worded> {
        let found = file.as_deref().map_or(Found::Key, Found::File);
        let descriptor = Descriptor::decode(bytes)
            .map_err(|e| file_refused(e, found.subject(self.label), true))?;
        let o = self.options;
        let received = |argument: &str| match argument {
            "infer_types" => text(o.infer_types.unwrap_or(InferTypes::Strict).name()),
            "delimiter" => text(o.delimiter.as_deref().unwrap_or_default()),
            "encoding" => text(o.encoding.unwrap_or_default().name()),
            "header" => logical(o.header.unwrap_or_default()),
            "categorical_text_max_levels" => number(o.categoricals.text as f64),
            "categorical_integer_max_levels" => number(o.categoricals.integer as f64),
            "time_zone" => text(o.time_zone.as_deref().unwrap_or_default()),
            _ => Received::of(Object::Other),
        };
        if let Some(r) = refused_argument(&o.of_cells(), self.label, found, &received) {
            return Err(Worded::refusal(r));
        }
        let by = By { descriptor, file };
        let contents = by.descriptor.contents();
        if let Some(ty) = self.ty
            && (*ty.name() != contents.type_name || ty.hash() != contents.declaration_hash)
        {
            let (given, described) = (ty.name().to_string(), contents.type_name.clone());
            let (label, file, is_named) = (self.label.to_string(), by.file, !ty.is_unnamed());
            return Err(Worded::new(move |s| {
                let refused = TypeRefused {
                    given: is_named.then_some(&*given),
                    described: &described,
                    file: &label,
                    found: &file.as_deref().map_or(Found::Key, Found::File),
                };
                Diagnostic::refusal(&refused, s)
            }));
        }
        Ok(by)
    }

    /// The refusal of the file by `e`, what differs from the descriptor `by`.
    fn differs(&self, e: R8dError, by: &By) -> Worded {
        let e = e.with_descriptor(&by.found().label());
        file_refused(e, format!("`{}`", self.label), true)
    }

    /// The options of the read of a file of `format`, by the descriptor `by` as a write
    /// writes the cells.
    fn reading(&self, format: Format, by: Option<&By>, options: &ReadOptions) -> ReadOptions {
        let cells = DescribedCells::of(format);
        match by {
            Some(_) => options
                .clone()
                .categoricals(Categoricals::default())
                .profile(false)
                .limit(cells.limit)
                .missing_if_quoted(cells.missing_if_quoted),
            None => options.clone(),
        }
    }

    /// How each column of `header` is read: by a descriptor as it declares the column,
    /// a declared one as its type declares, and another as the options state. A descriptor
    /// is held against every column of the file.
    fn specs(&self, columns: &Header, by: Option<&By>) -> Result<Vec<ColumnSpec>, Worded> {
        let header = columns.names();
        if let Some(state) = header_state(self.label, header) {
            return Err(Worded::condition(state));
        }
        if let Some(by) = by {
            let names: Vec<&str> = columns.of_file().iter().map(String::as_str).collect();
            let d = &by.descriptor;
            d.check_shape(&names, d.table().rows)
                .map_err(|e| self.differs(e, by))?;
            let missing = DescribedCells::of(Format::Csv).missing;
            let spec = |c| ColumnSpec::of_declared(c).missing(missing);
            let declared = d.declared_columns();
            let taken = 0..header.len();
            return Ok(taken.map(|k| spec(&declared[columns.place(k)])).collect());
        }
        let o = self.options;
        let missing: Vec<&str> = match &o.missing_strings {
            Some(given) => given.iter().map(String::as_str).collect(),
            None => vec!["", DEFAULT_MISSING],
        };
        let named: [NamedColumns<'_>; 3] = [
            (
                "missing_strings_in",
                o.missing_strings_in.iter().map(|(c, _)| &**c).collect(),
            ),
            ("recode_in", o.recode_in.iter().map(|(c, _)| &**c).collect()),
            ("limits_in", o.limits_in.iter().map(|(c, _)| &**c).collect()),
        ];
        if let Some(r) = unknown_column(&named, header) {
            let argument = named.iter().find(|(_, n)| n.contains(&&*r.name));
            let argument = argument.map(|(a, _)| a.to_string());
            return Err(Worded::new(move |s| Diagnostic {
                argument: argument.clone(),
                ..Diagnostic::refusal(&r, s)
            }));
        }
        let open = self.ty.is_none_or(|t| t.def().open);
        if keep_text_refusal(header, &o.keep_text_in, open).is_some() {
            let (header, keep) = (header.to_vec(), o.keep_text_in.clone());
            return Err(Worded::new(move |s| {
                let refused = keep_text_refusal(&header, &keep, open).expect("the refusal");
                Diagnostic {
                    argument: Some("keep_text_in".to_string()),
                    ..Diagnostic::refusal(&*refused, s)
                }
            }));
        }
        let undeclared = o
            .infer_types
            .unwrap_or(InferTypes::Strict)
            .kind(o.categoricals, Source::File)
            .map_err(|r| Worded::refusal(*r))?;
        let columns = self.ty.map_or(&[][..], |t| &t.def().columns);
        let declared: HashMap<&str, ColumnSpec> = of_columns(columns)
            .map(|c| (c.name, ColumnSpec::of_declared(&c)))
            .collect();
        let keep: HashSet<&str> = o.keep_text_in.iter().map(String::as_str).collect();
        let missing_strings = by_column(&o.missing_strings_in);
        let recoded = by_column(&o.recode_in);
        let limits_in = by_column(&o.limits_in);
        let spec = |name: &String| {
            let spec = declared.get(&**name).cloned();
            let spec = spec.unwrap_or_else(|| ColumnSpec::new(undeclared.clone()).declared(false));
            let own_limits = limits_in.get(&**name).and_then(|l| l.first());
            let own_limits = own_limits.map_or(Limits::default(), |l| **l);
            let own = missing_strings.get(&**name).into_iter().flatten();
            let mut recode = Vec::new();
            for (t, v) in recoded
                .get(&**name)
                .into_iter()
                .flatten()
                .copied()
                .flatten()
            {
                let value = recode_value(name, t, Some(v.clone()), &spec.kind);
                recode.push((t.clone(), value.map_err(|r| Worded::refusal(*r))?));
            }
            Ok(spec
                .missing(missing.iter().copied())
                .missing_here(own.flat_map(|texts| texts.iter().cloned()))
                .recode(recode)
                .limits(o.limits)
                .limits_here(own_limits)
                .keep_text(keep.contains(&**name)))
        };
        header.iter().map(spec).collect()
    }

    /// The cells of a read of at most `rows` rows that ends in the error `e`, those that do
    /// not read as missing cells, or the message of an error that leaves no cells. By the
    /// descriptor `by`, a cell that does not read differs from those that it describes.
    fn incomplete(
        &self,
        columns: Header,
        specs: Vec<ColumnSpec>,
        e: ReadError,
        memory: &ReadMemory,
        rows: u64,
        by: Option<&By>,
    ) -> Result<Cells, Worded> {
        let header = columns.names();
        let read = match e {
            ReadError::Incomplete(e) => e.into_columns(),
            ReadError::Memory(e) => {
                return Err(Worded::refusal(memory.refused(
                    e,
                    rows,
                    header.len() as u64,
                )));
            }
            ReadError::Argument(r) => {
                let header = header.to_vec();
                return Err(Worded::new(move |s| read_refusal(&header, &specs, &r, s)));
            }
            #[cfg(feature = "parquet")]
            ReadError::Parquet(e) => return Err(self.parquet_refused(e)),
            e => return Err(self.unreadable(e, false)),
        };
        if let Some(by) = by.filter(|_| read.widths.is_empty()) {
            let unread = |k: &usize| read.unread.iter().any(|u| u.column == *k);
            let names = (0..header.len()).filter(unread).map(|k| header[k].clone());
            let cells = Differ::Cells(names.collect());
            return Err(self.differs(R8dError::Differs(String::new(), cells), by));
        }
        whole(self.label, header, &specs, &read)?;
        Ok(Cells {
            header: columns,
            specs,
            read,
            described: None,
            filtered: None,
            form: None,
        })
    }

    /// The table that the descriptor of the cells `cells` describes.
    fn described(
        &self,
        cells: Cells,
        share: Option<&MemoryShare>,
        settings: &Settings,
    ) -> Result<(Table, Notes), Error> {
        let by = cells.described.expect("the descriptor of the read");
        let part = DescribedPart {
            is_part: cells.header.is_chosen(),
            rows_of: (cells.filtered.as_ref())
                .map(KeptRows::of_file)
                .filter(|of_file| *of_file != cells.read.rows),
        };
        let names: Vec<&str> = cells.header.names().iter().map(String::as_str).collect();
        let (rows, columns) = (cells.read.rows, cells.read.columns);
        let docs = Snapshot::default();
        let made = Table::from_descriptor(
            &by.descriptor,
            &names,
            part,
            rows as usize,
            columns,
            &docs,
            settings,
        );
        let (made, mut notes) = made.map_err(|e| match e.why() {
            TableError::File(why) => self.differs((**why).clone(), &by).error(self.function),
            _ => e,
        })?;
        notes.memory_share = share.cloned();
        if let Some(filtered) = cells.filtered {
            filtered.add_to(&mut notes, self.label, true);
        }
        Ok((made, notes))
    }

    /// The raven of the cells `cells`, with the notes of the condition, and what the read
    /// found.
    fn raven(
        &self,
        cells: Cells,
        share: Option<&MemoryShare>,
    ) -> Result<(Table, Notes, ReadFacts), Error> {
        let Cells {
            header,
            specs,
            mut read,
            filtered,
            form,
            ..
        } = cells;
        let header = header.names().to_vec();
        let unread = form.map_or(Vec::new(), |_| unread_forms(&header, &specs, &read));
        let raven = table_of(&header, &specs, &mut read)?;
        let mut notes = Notes::default();
        notes.memory_share = share.cloned();
        if let Some(filtered) = filtered {
            filtered.add_to(&mut notes, self.label, false);
        }
        let facts = ReadFacts {
            header,
            specs,
            read,
            form,
            unread,
        };
        Ok((raven, notes, facts))
    }
}

/// `(made, read, settings) -> (raven, rules)`: the table `made`, of the type that a call states
/// without a name, as a raven with the types, the facts, and the rules of that type, and with
/// its columns in the order of `read`, the raven of the file; and the rules that read a
/// column that the file lacks, which a raven does not keep.
fn as_raven(
    made: &Table,
    read: &Table,
    settings: &Settings,
) -> Result<(Table, Option<RulesDropped>), Error> {
    let (raven, notes) = made.convert(TableType::raven(), &ConvertOptions::default(), settings)?;
    if raven.names().iter().eq(read.names().iter()) {
        return Ok((raven, notes.rules_dropped));
    }
    let names: Vec<&str> = read.names().iter().collect();
    Ok((raven.select(&names, settings)?.0, notes.rules_dropped))
}

/// Whether the cells `read` of the columns `header` of the file `label` make a table: each
/// factor has a level, and the rows are at most those of a table.
fn whole(
    label: &str,
    header: &[String],
    specs: &[ColumnSpec],
    read: &ColumnsRead,
) -> Result<(), Worded> {
    if let Some(k) = read.factor_without_levels(specs) {
        return Err(Worded::refusal(IoRefusal::FactorNoLevels {
            column: header[k].clone(),
            received: factor_without_levels(),
        }));
    }
    if read.rows > i32::MAX as u64 {
        return Err(Worded::condition(FileState::TooManyRows {
            file: label.to_string(),
            rows: read.rows,
        }));
    }
    Ok(())
}

/// The table of the cells `read` of the columns `header`, which leaves in `read` a column
/// of each kind without a cell.
fn table_of(
    header: &[String],
    specs: &[ColumnSpec],
    read: &mut ColumnsRead,
) -> Result<Table, Error> {
    let rows = read.rows as usize;
    let placed = read.table_columns(header);
    let held = std::mem::take(&mut read.columns);
    read.columns = held.iter().map(empty).collect();
    let mut held = held.into_iter();
    let mut texts = std::mem::take(&mut read.texts).into_iter();
    let mut metadata = TableMetadata::builder(placed.len());
    let mut columns = Vec::with_capacity(placed.len());
    // Both lists are in the order of the header, as the columns placed are.
    for (_, place) in &placed {
        let mut facts = ColumnFacts::default();
        let (Placed::Texts(k) | Placed::Column(k)) = place;
        facts.sensitive = specs[*k].sensitive;
        let column = match place {
            Placed::Texts(k) => {
                facts.of = Some(header[*k].clone());
                texts.next().map(|(_, t)| OwnedColumn::Character(t))
            }
            Placed::Column(_) => held.next(),
        };
        let column = column.expect("the cells of a column placed");
        metadata.push(column.stored_type(), facts);
        columns.push(column);
    }
    let names = Arc::new(placed.iter().map(|(n, _)| &**n).collect::<ColumnNames>());
    Table::new(rows, names, columns, Arc::new(metadata.finish()))
}

/// The refusal of the file or of the descriptor `file`, as a message names it, by
/// `error`.
fn file_refused(error: R8dError, file: String, descriptor: bool) -> Worded {
    Worded::new(move |s| {
        let refused = FileRefused {
            error: &error,
            file: file.clone(),
            descriptor,
        };
        refused.record(s)
    })
}

/// The refusal of a choice of columns.
fn not_chosen(r: Box<IndexRefusal>) -> Worded {
    Worded::new(move |s| r.record(s))
}

/// The message of the lines and the cells that `read` lacks, of the columns `header` of a
/// file of `width` columns.
fn unread(
    label: &str,
    type_name: Option<&str>,
    limits: Limits,
    (header, width): (&[String], usize),
    read: &ColumnsRead,
    report: Option<Suggestion>,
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
        width,
        lines: read.widths.iter().map(|w| (w.line, w.cells)).collect(),
        other_lines: read.other_widths,
        unread: read.unread.iter().map(row).collect(),
        limits,
    };
    outcome
        .refused(None, report, s)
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

/// The values that an option gives each column, by the column's name.
fn by_column<T>(option: &[(String, T)]) -> HashMap<&str, Vec<&T>> {
    let mut out: HashMap<&str, Vec<&T>> = HashMap::new();
    for (column, value) in option {
        out.entry(column).or_default().push(value);
    }
    out
}

#[cfg(test)]
mod tests;

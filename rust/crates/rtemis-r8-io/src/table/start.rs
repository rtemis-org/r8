//! The columns of a file from its start, for an editor that shows them before a run.

use rtemis_r8::Error;

use super::*;
use crate::csv::whole_lines;
use crate::decode::whole_characters;
use crate::load::load_start;

/// The table of a file without its rows.
#[derive(Debug, Clone)]
#[non_exhaustive]
pub struct TableStart {
    /// The columns, their types, and their facts, without a row.
    pub table: Table,
    /// Whether the types are those of the first cells, which a read of every cell can
    /// change; `false` where the file or its descriptor states them, or where the start
    /// is the whole file.
    pub is_guessed: bool,
}

/// `(path, options, size) -> start`: the table that [`read_table()`] gives of the file,
/// without its rows, from the first `size` bytes of the text of a CSV or TSV file, and
/// from what a Parquet file or a descriptor states. No cell of a Parquet file is read.
///
/// The names of the columns are those of a read: a header that `size` bytes do not hold
/// whole is refused. A last line that `size` cuts is left out. The types of a CSV or TSV
/// file without a descriptor are those of the lines that end within the start, so that a
/// later cell can give a column another type, and an open factor holds no levels of the
/// later cells. The refusals are those of [`read_table()`] that the start shows. How many
/// rows the file has is unknown: `table` has none.
///
/// ```
/// use rtemis_r8_io::{ReadTableOptions, read_table_start};
///
/// # let dir = std::env::temp_dir().join(format!("r8-table-start-{}", std::process::id()));
/// # std::fs::create_dir_all(&dir)?;
/// let path = dir.join("labs.csv");
/// std::fs::write(&path, "id,crp\na,0.3\nb,NA\n")?;
/// let labs = read_table_start(&path, &ReadTableOptions::default(), 64 * 1024)?;
/// assert_eq!((labs.table.rows(), labs.table.columns().len()), (0, 2));
/// assert!(!labs.is_guessed);
/// # std::fs::remove_dir_all(&dir)?;
/// # Ok::<(), Box<dyn std::error::Error>>(())
/// ```
pub fn read_table_start(
    path: impl AsRef<Path>,
    options: &ReadTableOptions,
    size: usize,
) -> Result<TableStart, Error> {
    let label = path.as_ref().display().to_string();
    let call = Call {
        path: path.as_ref(),
        label: &label,
        ty: None,
        options,
    };
    let (cells, is_guessed) = call.first_cells(size).map_err(|w| w.error(FUNCTION))?;
    let table = match &cells.described {
        Some(by) => Table::without_rows(by.descriptor.contents(), None, &Snapshot::default())?,
        None => call.raven(cells, None)?.0.slice(0..0),
    };
    Ok(TableStart { table, is_guessed })
}

impl Call<'_> {
    /// The cells of the lines that end in the first `size` bytes, and whether the file
    /// has others that decide a type.
    fn first_cells(&self, size: usize) -> Result<(Cells, bool), Worded> {
        let options = self.read_options()?;
        match self.form()? {
            FileForm::Delimited {
                format,
                delimiter,
                encoding,
                ..
            } => {
                let by = self.beside(format, self.choice())?;
                let (bytes, is_whole) =
                    load_start(self.path, size).map_err(|e| self.unreadable(e, false))?;
                let bytes = match is_whole {
                    true => &bytes[..],
                    false => whole_characters(&bytes, encoding),
                };
                let text = decode(bytes, encoding).map_err(|e| self.unreadable(e, true))?;
                let text = match is_whole {
                    true => &*text,
                    false => whole_lines(&text, delimiter),
                };
                let csv = Csv::new(text, Options::default().delimiter(delimiter))
                    .map_err(|e| self.unreadable(e, false))?;
                let specs = self.specs(csv.header(), by.as_ref())?;
                if by.is_some() {
                    let read = ColumnsRead::default();
                    return Ok((self.whole(csv.header().to_vec(), specs, read, by)?, false));
                }
                let header = csv.header().to_vec();
                let read = csv.read(&specs, &self.reading(Format::Csv, None, &options));
                let read = read.map_err(|e| self.unreadable(e, false))?;
                Ok((self.whole(header, specs, read, by)?, !is_whole))
            }
            FileForm::Parquet => self.no_cells(&options),
        }
    }

    /// The columns of a Parquet file, which its schema types.
    #[cfg(feature = "parquet")]
    fn no_cells(&self, options: &ReadOptions) -> Result<(Cells, bool), Worded> {
        let mut by = self.beside(Format::Parquet, self.choice())?;
        let path = self.path.to_str();
        let path = path.ok_or_else(|| self.unreadable("its path is not UTF-8", false))?;
        let file = crate::parquet::Parquet::open(path).map_err(|e| self.unreadable(e, false))?;
        let of_key = matches!(self.choice(), DescriptorChoice::Own);
        if let Some(key) = file.key("r8").filter(|_| of_key) {
            by = Some(self.by(&base64_decode(key), None)?);
        }
        let header = file.header().to_vec();
        let specs = self.specs(&header, by.as_ref())?;
        let read = file
            .read_no_rows(&specs, options)
            .map_err(|e| self.unreadable(e, false))?;
        let is_guessed = by.is_none();
        Ok((self.whole(header, specs, read, by)?, is_guessed))
    }

    #[cfg(not(feature = "parquet"))]
    fn no_cells(&self, _: &ReadOptions) -> Result<(Cells, bool), Worded> {
        let file = self.label.to_string();
        Err(Worded::condition(FileState::ParquetLeftOut { file }))
    }
}

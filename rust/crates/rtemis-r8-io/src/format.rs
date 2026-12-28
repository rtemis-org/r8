//! The format of a table file, decided from its name and the arguments of the
//! call that reads or writes it, once for every host.

use rtemis_r8::diagnostic::Received;

use crate::decode::Encoding;
use crate::records::IoRefusal;

/// A format of table files.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Format {
    /// Cells set apart by commas.
    Csv,
    /// Cells set apart by tabs.
    Tsv,
    /// Apache Parquet.
    Parquet,
}

impl Format {
    /// Every format.
    pub const ALL: [Format; 3] = [Format::Csv, Format::Tsv, Format::Parquet];

    /// The format's name, which is the extension of its files.
    pub fn name(self) -> &'static str {
        match self {
            Format::Csv => "csv",
            Format::Tsv => "tsv",
            Format::Parquet => "parquet",
        }
    }

    /// The format of the name `name`.
    pub fn from_name(name: &str) -> Option<Format> {
        Format::ALL.into_iter().find(|f| f.name() == name)
    }

    /// The formats that this build reads and writes: every one, but Parquet in a build
    /// without the feature `parquet`.
    pub(crate) fn built() -> impl Iterator<Item = Format> {
        let is_built = |f: &Format| *f != Format::Parquet || cfg!(feature = "parquet");
        Format::ALL.into_iter().filter(is_built)
    }

    /// The format that the name of the file `file` ends in, in either case,
    /// before `.gz` where it ends so.
    pub fn of_name(file: &str) -> Option<Format> {
        let name = if is_gzip(file) {
            &file[..file.len() - ".gz".len()]
        } else {
            file
        };
        (Format::ALL.into_iter()).find(|f| ends_with(name, &format!(".{}", f.name())))
    }
}

/// What a call does with a file.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Access {
    /// It reads the file.
    Read,
    /// It writes the file.
    Write,
}

/// The arguments of a call that decide the form of its file, each `None` where
/// the call leaves it out.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub struct FormArguments<'a> {
    /// The format, in place of the one that the file's name ends in.
    pub format: Option<Format>,
    /// Whether the first line of the text holds the names of the columns, of a read.
    pub header: Option<bool>,
    /// The text that sets the cells apart. A host gives an empty text for an
    /// argument that is not one text, which [`file_form()`] refuses.
    pub delimiter: Option<&'a str>,
    /// The encoding of the text.
    pub encoding: Option<Encoding>,
    /// Whether a quoted cell is read as an unquoted one, as a Parquet file's
    /// texts without quotes are.
    pub missing_if_quoted: Option<bool>,
    /// Whether a write describes the file by its descriptor.
    pub descriptor: bool,
}

/// How the bytes of a table file hold its cells.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum FileForm {
    /// A text of cells, a CSV or TSV file.
    Delimited {
        /// [`Format::Csv`] or [`Format::Tsv`].
        format: Format,
        /// The byte between two cells; `None` for a read of a CSV file that states none,
        /// which [`crate::text_form()`] finds in the text.
        delimiter: Option<u8>,
        /// The encoding of the text.
        encoding: Encoding,
        /// Whether the first line holds the names of the columns; `None` for a call that does
        /// not state it, which [`crate::text_form()`] decides by the text.
        header: Option<bool>,
    },
    /// A Parquet file.
    Parquet,
}

/// Whether a file's name ends in `.gz`, in either case.
fn is_gzip(file: &str) -> bool {
    ends_with(file, ".gz")
}

/// Whether `name` ends in the ASCII text `end`, in either case.
fn ends_with(name: &str, end: &str) -> bool {
    let (name, end) = (name.as_bytes(), end.as_bytes());
    name.len() >= end.len() && name[name.len() - end.len()..].eq_ignore_ascii_case(end)
}

/// The byte of a text that sets cells apart: one ASCII character other than a
/// quote, the end of a line, and NUL.
fn delimiter_byte(text: &str) -> Option<u8> {
    match text.as_bytes() {
        [d] if crate::csv::separates(*d) => Some(*d),
        _ => None,
    }
}

/// The form of the file `file`, by its name alone: the format of `given`, or
/// the one that the name ends in, before `.gz` where it ends so; a tab between
/// two cells of a TSV file, a comma between those of a CSV file that is written, and
/// UTF-8, where `given` states none.
///
/// Refused, in this order: a name that ends in no format, without a format
/// given (`format_unknown`); a header, a delimiter, an encoding, or a false `missing_if_quoted`
/// given for a Parquet file (`argument_of_delimited`); a Parquet file whose name ends in `.gz`
/// (`parquet_compressed`); a delimiter that sets no cells apart
/// (`delimiter_invalid`); a write of a CSV or TSV file whose name ends in
/// `.gz` (`delimited_compressed`); and a delimiter given to a write of a
/// descriptor (`descriptor_delimiter`). `received` describes the argument of the
/// name it takes, `file`, `header`, `delimiter`, `encoding`, or `missing_if_quoted`, as the
/// host's caller gave it, and is called for a refusal alone.
pub fn file_form(
    file: &str,
    access: Access,
    given: FormArguments<'_>,
    received: &dyn Fn(&str) -> Received,
) -> Result<FileForm, Box<IoRefusal>> {
    let compressed = is_gzip(file);
    let format = (given.format)
        .or_else(|| Format::of_name(file))
        .ok_or_else(|| {
            Box::new(IoRefusal::FormatUnknown {
                file: file.to_string(),
                write: access == Access::Write,
                received: received("file"),
            })
        })?;
    let default = match format {
        Format::Csv => (access == Access::Write).then_some(b','),
        Format::Tsv => Some(b'\t'),
        Format::Parquet => {
            let other = [
                ("header", given.header.is_some()),
                ("delimiter", given.delimiter.is_some()),
                ("encoding", given.encoding.is_some()),
                ("missing_if_quoted", given.missing_if_quoted == Some(false)),
            ];
            if let Some((argument, _)) = other.into_iter().find(|(_, is_given)| *is_given) {
                return Err(Box::new(IoRefusal::ArgumentOfDelimited {
                    argument: argument.to_string(),
                    received: received(argument),
                }));
            }
            if compressed {
                return Err(Box::new(IoRefusal::ParquetCompressed {
                    received: received("file"),
                }));
            }
            return Ok(FileForm::Parquet);
        }
    };
    let delimiter = match given.delimiter {
        None => default,
        Some(d) => Some(delimiter_byte(d).ok_or_else(|| {
            Box::new(IoRefusal::DelimiterInvalid {
                received: received("delimiter"),
            })
        })?),
    };
    if compressed && access == Access::Write {
        return Err(Box::new(IoRefusal::DelimitedCompressed {
            received: received("file"),
        }));
    }
    if access == Access::Write && given.descriptor && given.delimiter.is_some() {
        return Err(Box::new(IoRefusal::DescriptorDelimiter {
            received: received("delimiter"),
        }));
    }
    Ok(FileForm::Delimited {
        format,
        delimiter,
        encoding: given.encoding.unwrap_or_default(),
        header: given.header,
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use rtemis_r8::diagnostic::Refusal;

    fn form(file: &str, access: Access, given: FormArguments<'_>) -> Result<FileForm, String> {
        let received = |name: &str| crate::records::text(name);
        file_form(file, access, given, &received).map_err(|r| {
            let of = r.received(&rtemis_r8::problem::Neutral).text;
            format!("{} of {}", r.code(), of.unwrap_or_default())
        })
    }

    fn delimited(format: Format, delimiter: Option<u8>) -> Result<FileForm, String> {
        Ok(FileForm::Delimited {
            format,
            delimiter,
            encoding: Encoding::Utf8,
            header: None,
        })
    }

    #[test]
    fn a_name_gives_the_format() {
        let of = |file| form(file, Access::Read, FormArguments::default());
        assert_eq!(of("a.csv"), delimited(Format::Csv, None));
        let written = form("a.csv", Access::Write, FormArguments::default());
        assert_eq!(written, delimited(Format::Csv, Some(b',')));
        assert_eq!(of("d.x/A.TSV"), delimited(Format::Tsv, Some(b'\t')));
        assert_eq!(of("é.csv.GZ"), delimited(Format::Csv, None));
        assert_eq!(of("a.parquet"), Ok(FileForm::Parquet));
        for file in ["", "é", "csv", "a.txt", "a.gz", "a.csv.bz2", "a.csv/b"] {
            assert_eq!(of(file), Err("format_unknown of file".into()), "{file}");
        }
        assert_eq!(of("a.parquet.gz"), Err("parquet_compressed of file".into()));
    }

    #[test]
    fn an_argument_takes_the_place_of_the_name() {
        let given = FormArguments {
            format: Some(Format::Csv),
            header: Some(false),
            delimiter: Some(";"),
            encoding: Some(Encoding::Latin1),
            missing_if_quoted: Some(false),
            descriptor: false,
        };
        assert_eq!(
            form("a.txt.gz", Access::Read, given),
            Ok(FileForm::Delimited {
                format: Format::Csv,
                delimiter: Some(b';'),
                encoding: Encoding::Latin1,
                header: Some(false),
            })
        );
        let parquet = FormArguments {
            format: Some(Format::Parquet),
            header: None,
            ..given
        };
        let header = FormArguments {
            header: Some(true),
            ..parquet
        };
        assert_eq!(
            form("a.csv", Access::Read, header),
            Err("argument_of_delimited of header".into())
        );
        assert_eq!(
            form("a.csv", Access::Read, parquet),
            Err("argument_of_delimited of delimiter".into())
        );
        let encoding = FormArguments {
            delimiter: None,
            ..parquet
        };
        assert_eq!(
            form("a.csv", Access::Read, encoding),
            Err("argument_of_delimited of encoding".into())
        );
        let mut quoted = FormArguments {
            encoding: None,
            ..encoding
        };
        assert_eq!(
            form("a.csv", Access::Read, quoted),
            Err("argument_of_delimited of missing_if_quoted".into())
        );
        quoted.missing_if_quoted = Some(true);
        assert_eq!(form("a.csv", Access::Read, quoted), Ok(FileForm::Parquet));
    }

    #[test]
    fn a_delimiter_is_one_character_that_sets_cells_apart() {
        for d in ["", ";;", "é", "\"", "\n", "\r", "\0"] {
            let given = FormArguments {
                delimiter: Some(d),
                ..FormArguments::default()
            };
            assert_eq!(
                form("a.csv", Access::Read, given),
                Err("delimiter_invalid of delimiter".into()),
                "{d:?}"
            );
        }
    }

    #[test]
    fn a_write_compresses_no_text() {
        let given = FormArguments::default();
        assert_eq!(
            form("a.csv", Access::Write, given),
            delimited(Format::Csv, Some(b','))
        );
        assert_eq!(
            form("a.csv.gz", Access::Write, given),
            Err("delimited_compressed of file".into())
        );
    }

    #[test]
    fn a_write_of_a_descriptor_takes_the_delimiter_of_the_format() {
        let plain = FormArguments {
            descriptor: true,
            ..FormArguments::default()
        };
        assert_eq!(
            form("a.tsv", Access::Write, plain),
            delimited(Format::Tsv, Some(b'\t'))
        );
        let given = FormArguments {
            delimiter: Some(";"),
            ..plain
        };
        assert_eq!(
            form("a.csv", Access::Write, given),
            Err("descriptor_delimiter of delimiter".into())
        );
        assert_eq!(
            form("a.csv", Access::Read, given),
            delimited(Format::Csv, Some(b';'))
        );
    }

    #[test]
    fn every_name_reads_back() {
        for f in Format::ALL {
            assert_eq!(Format::from_name(f.name()), Some(f));
        }
        for e in Encoding::ALL {
            assert_eq!(Encoding::from_name(e.name()), Some(e));
        }
        assert_eq!(Format::from_name("xls"), None);
        assert_eq!(Encoding::from_name("utf8"), None);
    }
}

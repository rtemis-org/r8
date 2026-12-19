//! The records of R8.io's errors, worded once for every host
//! (`rtemis_r8::diagnostic`): the arguments of a read or a write that do not
//! apply ([`IoRefusal`]), each with Expected and Received, and the files that do
//! not read ([`FileState`]), errors of state of the kind `file`. A file that a
//! write does not write is a record of R8's ([`rtemis_r8::file::NotWritten`]).
//!
//! spec: R8/io#the-crate

use rtemis_r8::diagnostic::call::CallExpr;
use rtemis_r8::diagnostic::messages::{FactSource, MessageRefusal};
use rtemis_r8::diagnostic::{
    Condition, Diagnostic, Object, PairKind, Received, Refusal, Severity, StateKind, Suggestion,
};
use rtemis_r8::message::pluralize;
use rtemis_r8::problem::{Lit, Syntax, action::HostAction};

use crate::message::quote;
use crate::read::{ColumnSpec, Refused};
use crate::text::Side;

/// The description of the text `t`, as a host describes one string.
pub fn text(t: &str) -> Received {
    Received {
        length: Some(1),
        text: Some(t.chars().take(40).collect()),
        ..Received::of(Object::Text)
    }
}

/// The description of the number `v`, as a host describes one double.
pub fn number(v: f64) -> Received {
    Received {
        length: Some(1),
        text: Some(crate::number_text(v)),
        ..Received::of(Object::Number)
    }
}

/// The description of a column that reads as a factor of no levels.
pub fn factor_without_levels() -> Received {
    Received {
        text: Some("a factor of no levels".to_string()),
        ..Received::of(Object::Other)
    }
}

/// The description of a file that a read took, by its name, its rows, and its
/// columns: `the file `source.csv` of 200 rows and 4 columns`.
pub fn file(label: &str, rows: u64, columns: u64) -> Received {
    Received {
        text: Some(format!(
            "the file `{label}` of {} and {}",
            pluralize(rows, "row", "rows"),
            pluralize(columns, "column", "columns")
        )),
        ..Received::of(Object::Other)
    }
}

/// An argument of a read or a write that does not apply.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum IoRefusal {
    /// A table without columns.
    NoColumns {
        /// The table, as the host describes it.
        received: Received,
    },
    /// A column that is no vector of one element for each row.
    ColumnNotVector {
        /// The column.
        column: String,
        /// The column, as the host describes it.
        received: Received,
    },
    /// A text of `recode_in` whose value is missing.
    RecodeMissing {
        /// The column.
        column: String,
        /// The text.
        text: String,
        /// The value, as the host describes it.
        received: Received,
    },
    /// A value of `recode_in` that the column's type does not take.
    RecodeNotAdmitted {
        /// The column.
        column: String,
        /// The text.
        text: String,
        /// What the column's type takes.
        expected: String,
        /// The value, as the host describes it.
        received: Received,
    },
    /// A file name that ends in no format that R8.io reads and writes.
    FormatUnknown {
        /// The file's name.
        file: String,
        /// Whether the call writes the file; otherwise it reads it.
        write: bool,
        /// The name, as the host describes it.
        received: Received,
    },
    /// An argument of a CSV or TSV file given for a Parquet file.
    ArgumentOfDelimited {
        /// The argument.
        argument: String,
        /// The argument, as the host describes it.
        received: Received,
    },
    /// An option of a read of the cells, given to a read that takes a table's
    /// descriptor, which reads the cells as they were written.
    DescriptorOption {
        /// The argument.
        argument: String,
        /// The file that the read reads.
        file: String,
        /// The descriptor, as a refusal names it after the file, such as
        /// `` its descriptor `visits.csv.r8h` ``
        /// (`rtemis_r8::r8d::Found::citation()`).
        descriptor: String,
        /// The argument, as the host describes it.
        received: Received,
    },
    /// A delimiter given to a write of a descriptor, by which a read reads a
    /// CSV file of commas and a TSV file of tabs.
    DescriptorDelimiter {
        /// The delimiter, as the host describes it.
        received: Received,
    },
    /// A value of `descriptor` of a read other than `TRUE`, `FALSE`, and the path
    /// of a `.r8h` file.
    DescriptorInvalid {
        /// The value, as the host describes it.
        received: Received,
    },
    /// A Parquet file whose name ends in `.gz`.
    ParquetCompressed {
        /// The name, as the host describes it.
        received: Received,
    },
    /// A CSV or TSV file written to a name that ends in `.gz`.
    DelimitedCompressed {
        /// The name, as the host describes it.
        received: Received,
    },
    /// A delimiter that is not one ASCII character other than a quote and the
    /// end of a line.
    DelimiterInvalid {
        /// The delimiter, as the host describes it.
        received: Received,
    },
    /// A name of `time_zone` that is no IANA time zone: R8's condition
    /// `zone_unknown`, under its code.
    TimeZoneUnknown {
        /// The name as given.
        zone: String,
        /// The database's name nearest to `zone` (`rtemis_r8::zone::nearest()`).
        nearest: Option<String>,
        /// The name, as the host describes it.
        received: Received,
    },
    /// Categorical columns asked for where every column reads as text.
    CategoricalWithoutInference {
        /// `infer_types`, as the host describes it.
        received: Received,
    },
    /// A name of an argument by column that is no column that is read.
    ColumnNotRead {
        /// The argument.
        argument: String,
        /// The name.
        name: String,
        /// The columns that are read.
        read: Vec<String>,
        /// The name, as the host describes it.
        received: Received,
    },
    /// A column of `keep_text_in` that a closed table type does not hold.
    KeepTextClosed {
        /// The column of original texts.
        column: String,
        /// The column's name, as the host describes it.
        received: Received,
    },
    /// A column that reads as a factor of no levels
    /// ([`crate::Read::factor_without_levels`]).
    FactorNoLevels {
        /// The column.
        column: String,
        /// The column, as the host describes it.
        received: Received,
    },
    /// A factor of `limits()` outside its bounds: `below` in [0, 1], `above` in
    /// [1, Inf) ([`crate::Limits::new()`]).
    LimitsFactor {
        /// The side of the factor.
        side: Side,
        /// The factor, as the host describes it.
        received: Received,
    },
    /// A text of `recode_in` or of `limits_in` that a read refuses.
    Read {
        /// Why the read refuses it.
        why: Refused,
        /// The sentence of the refusal ([`crate::message::refusal`]), without
        /// its period.
        sentence: String,
        /// The text or the column, as the host describes it.
        received: Received,
    },
}

impl Refusal for IoRefusal {
    fn code(&self) -> String {
        match self {
            IoRefusal::NoColumns { .. } => "no_columns",
            IoRefusal::ColumnNotVector { .. } => "column_not_vector",
            IoRefusal::RecodeMissing { .. } => "recode_missing",
            IoRefusal::RecodeNotAdmitted { .. } => "recode_not_admitted",
            IoRefusal::FormatUnknown { .. } => "format_unknown",
            IoRefusal::ArgumentOfDelimited { .. } => "argument_of_delimited",
            IoRefusal::DescriptorOption { .. } => "descriptor_option",
            IoRefusal::DescriptorDelimiter { .. } => "descriptor_delimiter",
            IoRefusal::DescriptorInvalid { .. } => "descriptor_invalid",
            IoRefusal::ParquetCompressed { .. } => "parquet_compressed",
            IoRefusal::DelimitedCompressed { .. } => "delimited_compressed",
            IoRefusal::DelimiterInvalid { .. } => "delimiter_invalid",
            IoRefusal::TimeZoneUnknown { .. } => "zone_unknown",
            IoRefusal::CategoricalWithoutInference { .. } => "categorical_without_inference",
            IoRefusal::KeepTextClosed { .. } => "keep_text_closed",
            IoRefusal::ColumnNotRead { .. } => "column_not_read",
            IoRefusal::FactorNoLevels { .. } => "factor_no_levels",
            IoRefusal::LimitsFactor { .. } => "limits_factor",
            IoRefusal::Read { why, .. } => match why {
                Refused::Inferred(_) => "recode_undeclared",
                Refused::Twice(_) => "recode_twice",
                Refused::Missing(_) => "recode_of_missing",
                Refused::Reads(_) => "recode_reads",
                Refused::Kind(_) => "recode_of_another_type",
                Refused::Limits => "limits_undeclared",
                Refused::LimitsNowhere => "limits_nowhere",
            },
        }
        .to_string()
    }

    fn kind(&self) -> PairKind {
        PairKind::Argument
    }

    fn headline(&self, s: &dyn Syntax) -> String {
        match self {
            IoRefusal::NoColumns { .. } => "`x` has no column.".to_string(),
            IoRefusal::ColumnNotVector { column, .. } => format!(
                "The column {} of `x` is no vector of one element for each row.",
                s.name(column)
            ),
            IoRefusal::RecodeMissing { column, text, .. } => format!(
                "`recode_in` gives NA for {} of {}.",
                quote(text),
                s.name(column)
            ),
            IoRefusal::RecodeNotAdmitted { column, text, .. } => format!(
                "`recode_in` gives a value that {} does not admit for {}.",
                s.name(column),
                quote(text)
            ),
            IoRefusal::FormatUnknown { file, .. } => {
                format!("The name of `{file}` ends in no format of R8.io.")
            }
            IoRefusal::ArgumentOfDelimited { argument, .. } => format!(
                "{} is an argument of a CSV or TSV file, and the file is a Parquet file.",
                s.name(argument)
            ),
            IoRefusal::DescriptorOption {
                argument,
                file,
                descriptor,
                ..
            } => format!(
                "{} is an option of a read of the cells, and the read of `{file}` takes {descriptor}, which reads the cells as they were written.",
                s.name(argument)
            ),
            IoRefusal::DescriptorDelimiter { .. } => "`delimiter` sets the cells of the file apart, and a read by the descriptor that `descriptor = TRUE` writes reads a CSV file of commas and a TSV file of tabs.".to_string(),
            IoRefusal::DescriptorInvalid { .. } => {
                "`descriptor` is the descriptor that a read takes.".to_string()
            }
            IoRefusal::ParquetCompressed { .. } => {
                "A Parquet file compresses its own pages, and its name ends in .gz.".to_string()
            }
            IoRefusal::DelimitedCompressed { .. } => {
                "A CSV or TSV file is written without compression, and its name ends in .gz."
                    .to_string()
            }
            IoRefusal::DelimiterInvalid { .. } => {
                "`delimiter` is no delimiter of cells.".to_string()
            }
            IoRefusal::TimeZoneUnknown { zone, .. } => format!(
                "{} is {}, which names no time zone of {}.",
                s.name("time_zone"),
                s.lit(&Lit::Str(zone.clone())),
                rtemis_r8::zone::database_text()
            ),
            IoRefusal::CategoricalWithoutInference { .. } => {
                "`infer_types = \"none\"` reads every column as text, and categorical columns are asked for."
                    .to_string()
            }
            IoRefusal::ColumnNotRead { argument, name, .. } => format!(
                "{} names {}, which is not a column that is read.",
                s.name(argument),
                s.name(name)
            ),
            IoRefusal::KeepTextClosed { column: c, .. } => format!(
                "`keep_text_in` adds the column {}, which a closed table type does not hold.",
                s.name(c)
            ),
            IoRefusal::FactorNoLevels { column, .. } => format!(
                "The column {} reads as a factor of no levels, which admits no value.",
                s.name(column)
            ),
            IoRefusal::LimitsFactor {
                side: Side::Below,
                ..
            } => format!(
                "`limits()` takes {} from 0 to 1, so that a limit below its number reads as a value at most that number.",
                s.name("below")
            ),
            IoRefusal::LimitsFactor {
                side: Side::Above,
                ..
            } => format!(
                "`limits()` takes {} of 1 or more, so that a limit above its number reads as a value at least that number.",
                s.name("above")
            ),
            IoRefusal::Read { sentence, .. } => format!("{sentence}."),
        }
    }

    fn expected(&self, s: &dyn Syntax) -> String {
        match self {
            IoRefusal::NoColumns { .. } => "a table of one column or more".to_string(),
            IoRefusal::ColumnNotVector { .. } => "a vector of one element for each row".to_string(),
            IoRefusal::RecodeMissing { .. } => {
                "a value for each text; `na_strings_in` makes a text missing".to_string()
            }
            IoRefusal::RecodeNotAdmitted { expected, .. } => expected.clone(),
            IoRefusal::FormatUnknown { .. } => {
                "a name that ends in .csv, .tsv, or .parquet, .gz after .csv or .tsv, or `format`"
                    .to_string()
            }
            IoRefusal::ArgumentOfDelimited { argument, .. } => {
                format!("no {} for a Parquet file", s.name(argument))
            }
            IoRefusal::DescriptorOption { argument, .. } => {
                format!("{} left out, or `descriptor = FALSE`", s.name(argument))
            }
            IoRefusal::DescriptorDelimiter { .. } => {
                "the delimiter of the format, or `descriptor = FALSE`".to_string()
            }
            IoRefusal::DescriptorInvalid { .. } => {
                "TRUE, FALSE, or the path of a `.r8h` file".to_string()
            }
            IoRefusal::ParquetCompressed { .. } | IoRefusal::DelimitedCompressed { .. } => {
                "a name that does not end in .gz".to_string()
            }
            IoRefusal::DelimiterInvalid { .. } => {
                "one ASCII character other than a quote and the end of a line, such as \";\""
                    .to_string()
            }
            IoRefusal::TimeZoneUnknown { .. } => {
                "the IANA name of a time zone, such as \"America/New_York\"".to_string()
            }
            IoRefusal::CategoricalWithoutInference { .. } => {
                "`infer_types = \"strict\"` or `\"smart\"` where categorical columns are inferred"
                    .to_string()
            }
            IoRefusal::KeepTextClosed { .. } => {
                "a table type declared with `open = TRUE`".to_string()
            }
            IoRefusal::ColumnNotRead { read, .. } => {
                if read.is_empty() {
                    "a column that is read; the call reads none, without `types` or `infer_types`"
                        .to_string()
                } else {
                    format!(
                        "one of the columns that are read: {}",
                        rtemis_r8::problem::series(
                            &rtemis_r8::problem::listed_names(read, s),
                            "or"
                        )
                    )
                }
            }
            IoRefusal::FactorNoLevels { .. } => "a factor of at least one level".to_string(),
            IoRefusal::LimitsFactor {
                side: Side::Below, ..
            } => "a number from 0 to 1, such as 0.5".to_string(),
            IoRefusal::LimitsFactor {
                side: Side::Above, ..
            } => "a finite number of 1 or more, such as 1".to_string(),
            IoRefusal::Read { why, .. } => match why {
                Refused::Inferred(_) => {
                    "a declared column, whose type the values of `recode_in` take".to_string()
                }
                Refused::Twice(_) => "one value for each text".to_string(),
                Refused::Missing(_) => "a text that is not missing".to_string(),
                Refused::Reads(_) => "a text that does not read as the column's type".to_string(),
                Refused::Kind(_) => "a value of the column's type".to_string(),
                Refused::Limits | Refused::LimitsNowhere => {
                    "a column of numbers, declared or decided by `infer_types = \"smart\"`"
                        .to_string()
                }
            },
        }
    }

    fn received(&self, _s: &dyn Syntax) -> Received {
        match self {
            IoRefusal::NoColumns { received }
            | IoRefusal::ColumnNotVector { received, .. }
            | IoRefusal::RecodeMissing { received, .. }
            | IoRefusal::RecodeNotAdmitted { received, .. }
            | IoRefusal::FormatUnknown { received, .. }
            | IoRefusal::ArgumentOfDelimited { received, .. }
            | IoRefusal::DescriptorOption { received, .. }
            | IoRefusal::DescriptorDelimiter { received }
            | IoRefusal::DescriptorInvalid { received }
            | IoRefusal::ParquetCompressed { received }
            | IoRefusal::DelimitedCompressed { received }
            | IoRefusal::DelimiterInvalid { received }
            | IoRefusal::TimeZoneUnknown { received, .. }
            | IoRefusal::CategoricalWithoutInference { received }
            | IoRefusal::KeepTextClosed { received, .. }
            | IoRefusal::ColumnNotRead { received, .. }
            | IoRefusal::FactorNoLevels { received, .. }
            | IoRefusal::LimitsFactor { received, .. }
            | IoRefusal::Read { received, .. } => received.clone(),
        }
    }

    fn suggestions(&self, s: &dyn Syntax) -> Vec<Suggestion> {
        match self {
            IoRefusal::RecodeMissing { column, text, .. } => vec![Suggestion::words(format!(
                "make the cells missing with na_strings_in = {}",
                s.call(&rtemis_r8::diagnostic::call::call(
                    "list",
                    &[(column.as_str(), CallExpr::from(text.as_str()))]
                ))
            ))],
            IoRefusal::FormatUnknown { file, write, .. } => {
                use rtemis_r8::diagnostic::call::{call, reference};
                let lower = file.to_ascii_lowercase();
                let own = if lower.ends_with(".r8d") {
                    Some(("R8::write", "R8::read", "R8's file of one value"))
                } else if lower.ends_with(".rds") {
                    Some(("R8::write_rds", "R8::read_rds", "R's file of one object"))
                } else {
                    None
                };
                match own {
                    Some((writer, _, what)) if *write => vec![Suggestion::call(
                        call(
                            writer,
                            &[
                                ("x", reference("x")),
                                ("file", CallExpr::from(file.as_str())),
                            ],
                        ),
                        format!("writes {what}"),
                    )],
                    Some((_, reader, what)) => vec![Suggestion::call(
                        call(reader, &[("file", CallExpr::from(file.as_str()))]),
                        format!("reads {what}"),
                    )],
                    None => vec![Suggestion::words(
                        "give the format, such as format = \"csv\"",
                    )],
                }
            }
            IoRefusal::DescriptorOption { argument, .. } => {
                use rtemis_r8::diagnostic::call::{call, reference};
                vec![Suggestion::call(
                    call(
                        "R8io::read_table",
                        &[
                            ("file", reference("file")),
                            (argument.as_str(), reference(argument)),
                            ("descriptor", CallExpr::Logical(false)),
                        ],
                    ),
                    format!("reads the cells alone, with `{argument}`"),
                )]
            }
            IoRefusal::FactorNoLevels { .. } => vec![Suggestion::words(
                "state the column's levels with type_factor(levels = ), or read it as text with type_character()",
            )],
            IoRefusal::TimeZoneUnknown {
                nearest: Some(n), ..
            } => vec![Suggestion::words(format!(
                "time_zone = {} in the call names the zone nearest to it",
                s.lit(&Lit::Str(n.clone()))
            ))],
            _ => Vec::new(),
        }
    }
}

/// The record of a reader's refusal of an argument ([`crate::Refusal`]):
/// `header` names the columns, and `specs` hold the texts of `recode`.
pub fn read_refusal(
    header: &[String],
    specs: &[ColumnSpec],
    r: &crate::Refusal,
    s: &dyn Syntax,
) -> Diagnostic {
    let column = r.column.map(|k| header[k].clone());
    let recoded = r.column.and_then(|k| match r.why {
        Refused::Inferred(i)
        | Refused::Twice(i)
        | Refused::Missing(i)
        | Refused::Reads(i)
        | Refused::Kind(i) => specs[k].recode.get(i).map(|(t, _)| t.clone()),
        _ => None,
    });
    let received = match (recoded, column) {
        (Some(t), _) => text(&t),
        (None, Some(c)) => text(&c),
        (None, None) => Received::of(Object::Null),
    };
    Diagnostic::refusal(
        &IoRefusal::Read {
            why: r.why,
            sentence: crate::message::refusal(header, specs, r),
            received,
        },
        s,
    )
}

/// The record of the texts of a file or a table that do not read
/// (`cells_unread`, a value error): the first line of `text`
/// ([`crate::message::unread_error`]) as its headline and the others as its
/// detail, `received` the file or the table, and `report`, the call that gives a
/// report with its gloss, as its suggestion.
pub fn unread_record(text: &str, received: Received, report: &str) -> Diagnostic {
    let (first, rest) = text.split_once('\n').unwrap_or((text, ""));
    Diagnostic {
        code: "cells_unread".to_string(),
        kind: rtemis_r8::diagnostic::Kind::Value,
        severity: Severity::Error,
        function: None,
        headline: format!("{first}."),
        detail: (!rest.is_empty()).then(|| {
            rest.lines()
                .map(|l| format!("  {l}"))
                .collect::<Vec<_>>()
                .join("\n")
        }),
        expected: Some("texts that read as the types of their columns".to_string()),
        received: Some(received),
        suggestions: (!report.is_empty())
            .then(|| Suggestion::words(report.trim_end_matches('.')))
            .into_iter()
            .collect(),
        problems: Vec::new(),
        cause: None,
    }
}

/// A column of a Parquet file that R8 does not read.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct UnreadColumn {
    /// The column's name.
    pub name: String,
    /// Its form, as the refusal names it: `a nested group`, `a repeated
    /// field`, `INT96`, `TIME`, `a raw BYTE_ARRAY`, or another physical type
    /// with its logical type.
    pub form: String,
    /// The Arrow type that a reader through Arrow gives it.
    pub arrow: rtemis_r8::problem::ArrowType,
}

/// The columns that a refusal of a Parquet file names before it counts the
/// others.
const UNREAD_COLUMNS_NAMED: usize = 10;

/// The record of a Parquet file that holds columns that R8 does not read
/// (`file_unreadable`, `crate::parquet::ParquetError::Columns` of the feature
/// `parquet`): the headline counts them and the columns that read, the detail
/// names the first ten, each with its form, and counts the others, and the
/// suggestion is the action that reads through Arrow every column whose Arrow
/// type has an R8 kind, the columns that R8 reads and those of INT96 and
/// FLOAT16 among them, and sets their types (`HostAction::ParquetReadExcept`),
/// with the host's code where it has some. A file whose every column is left
/// out has no suggestion.
/// spec: R8/io#parquet
pub fn columns_unread_record(
    file: &str,
    unread: &[UnreadColumn],
    read: u64,
    s: &dyn Syntax,
) -> Diagnostic {
    let named = &unread[..unread.len().min(UNREAD_COLUMNS_NAMED)];
    let widest = named
        .iter()
        .map(|u| s.name(&u.name).chars().count())
        .max()
        .unwrap_or(0);
    let mut lines: Vec<String> = named
        .iter()
        .map(|u| {
            let name = s.name(&u.name);
            let pad = " ".repeat(widest - name.chars().count());
            format!("  {name}{pad}  {}", u.form)
        })
        .collect();
    if unread.len() > named.len() {
        lines.push(format!(
            "  and {}",
            pluralize(
                (unread.len() - named.len()) as u64,
                "other column",
                "other columns"
            )
        ));
    }
    let left_out: Vec<(String, rtemis_r8::problem::ArrowType)> = unread
        .iter()
        .filter(|u| !u.arrow.has_kind())
        .map(|u| (u.name.clone(), u.arrow))
        .collect();
    let any_kept = read > 0 || left_out.len() < unread.len();
    Diagnostic {
        code: "file_unreadable".to_string(),
        kind: rtemis_r8::diagnostic::Kind::File,
        severity: Severity::Error,
        function: None,
        headline: format!(
            "`{file}` holds {} that R8 does not read, and {} that it reads.",
            pluralize(unread.len() as u64, "column", "columns"),
            match read {
                0 => "none".to_string(),
                n => n.to_string(),
            }
        ),
        detail: Some(lines.join("\n")),
        expected: None,
        received: None,
        suggestions: any_kept
            .then(|| {
                Suggestion::action(HostAction::ParquetReadExcept {
                    file: file.to_string(),
                    left_out,
                })
            })
            .into_iter()
            .collect(),
        problems: Vec::new(),
        cause: None,
    }
}

/// A file that does not read. A file that a write does not write is a record
/// of R8's, [`rtemis_r8::file::NotWritten`].
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum FileState {
    /// A path that is no file.
    Missing {
        /// The path.
        file: String,
    },
    /// A file that does not read, with the reader's reason.
    Unreadable {
        /// The file's name.
        file: String,
        /// Why it does not read.
        why: String,
        /// Whether its text is in another encoding.
        encoding: bool,
    },
    /// A compressed file that does not decompress.
    NotDecompressed {
        /// The file's name.
        file: String,
        /// Why it does not decompress.
        why: String,
    },
    /// A header with a column without a name.
    HeaderUnnamed {
        /// The file's name.
        file: String,
        /// The column, from 1.
        column: u64,
    },
    /// A header that names a column twice.
    HeaderRepeated {
        /// The file's name.
        file: String,
        /// The name.
        name: String,
    },
    /// A file of more rows than a table holds.
    TooManyRows {
        /// The file's name.
        file: String,
        /// Its rows.
        rows: u64,
    },
    /// A file whose lines have another number of cells than its header.
    LinesUnequal {
        /// The file's name.
        file: String,
        /// The cells of the header.
        width: usize,
        /// The first lines, each with its cells.
        lines: Vec<(u64, usize)>,
        /// The number of such lines.
        other: u64,
    },
}

impl Condition for FileState {
    fn code(&self) -> String {
        match self {
            FileState::Missing { .. } => "file_missing",
            FileState::Unreadable { .. } => "file_unreadable",
            FileState::NotDecompressed { .. } => "file_not_decompressed",
            FileState::HeaderUnnamed { .. } => "header_unnamed",
            FileState::HeaderRepeated { .. } => "header_repeated",
            FileState::TooManyRows { .. } => "file_too_many_rows",
            FileState::LinesUnequal { .. } => "lines_unequal",
        }
        .to_string()
    }
    fn kind(&self) -> StateKind {
        StateKind::File
    }
    fn severity(&self) -> Severity {
        Severity::Error
    }
    fn headline(&self, s: &dyn Syntax) -> String {
        match self {
            FileState::Missing { file } => format!("`{file}` is not a file."),
            FileState::Unreadable { file, why, .. } => format!("`{file}` does not read: {why}."),
            FileState::NotDecompressed { file, why } => {
                format!("`{file}` does not decompress: {why}.")
            }
            FileState::HeaderUnnamed { file, column } => {
                format!("Column {column} of the header of `{file}` has no name.")
            }
            FileState::HeaderRepeated { file, name } => {
                format!("The header of `{file}` names {} twice.", s.name(name))
            }
            FileState::TooManyRows { file, rows } => format!(
                "`{file}` has {}, and a table has at most 2,147,483,647.",
                pluralize(*rows, "row", "rows")
            ),
            FileState::LinesUnequal {
                file,
                width,
                lines,
                other,
            } => {
                let shown: Vec<String> = lines
                    .iter()
                    .take(3)
                    .map(|(line, cells)| {
                        format!(
                            "line {} has {cells}",
                            rtemis_r8::message::group_digits(*line)
                        )
                    })
                    .collect();
                format!(
                    "`{file}` has {} with another number of cells than the {width} of the header: {}{}.",
                    pluralize(*other, "line", "lines"),
                    shown.join(", "),
                    if *other > shown.len() as u64 {
                        ", ..."
                    } else {
                        ""
                    }
                )
            }
        }
    }
    fn suggestions(&self, _s: &dyn Syntax) -> Vec<Suggestion> {
        match self {
            FileState::Unreadable { encoding: true, .. } => vec![Suggestion::words(
                "give the encoding of the file, such as encoding = \"latin1\"",
            )],
            _ => Vec::new(),
        }
    }
}

/// The state of the header `header` of the file `file`, as the host names
/// it, where a column has no name (`header_unnamed`, the first such column)
/// or a name repeats (`header_repeated`, the first name that repeats); `None`
/// for a header whose columns have names, each once.
pub fn header_state(file: &str, header: &[String]) -> Option<FileState> {
    if let Some(k) = header.iter().position(String::is_empty) {
        return Some(FileState::HeaderUnnamed {
            file: file.to_string(),
            column: k as u64 + 1,
        });
    }
    rtemis_r8::tree::first_repeated(header.iter()).map(|name| FileState::HeaderRepeated {
        file: file.to_string(),
        name: name.clone(),
    })
}

/// The record of R8.io's message `key` from the facts that `src` gives, in the
/// syntax `s`, as a host raises it: an argument of a read or a write that does
/// not apply ([`IoRefusal`]), or a file that does not read ([`FileState`]).
/// The fact `received` is the JSON text of [`Received::to_json`]; `call`
/// `"write"` marks a write of [`IoRefusal::FormatUnknown`]; an empty or absent
/// `descriptor` of [`IoRefusal::DescriptorOption`] is the key `r8` of the
/// file; and `encoding`, a flag, a file of [`FileState::Unreadable`] whose
/// text is in another encoding. A key that R8.io does not raise this way is
/// [`MessageRefusal::Key`], and a fact that differs from its declaration
/// [`MessageRefusal::Fact`].
/// spec: R8/io#the-crate
pub fn from_facts(
    key: &str,
    src: &dyn FactSource,
    s: &dyn Syntax,
) -> Result<Diagnostic, MessageRefusal> {
    let text = |name: &str| src.string(name);
    let received =
        || Received::from_fact(key, "received", src.optional_string("received")?.as_deref());
    let refusal = match key {
        "no_columns" => IoRefusal::NoColumns {
            received: received()?,
        },
        "column_not_vector" => IoRefusal::ColumnNotVector {
            column: text("column")?,
            received: received()?,
        },
        "recode_missing" => IoRefusal::RecodeMissing {
            column: text("column")?,
            text: text("text")?,
            received: received()?,
        },
        "recode_not_admitted" => IoRefusal::RecodeNotAdmitted {
            column: text("column")?,
            text: text("text")?,
            expected: text("expected")?,
            received: received()?,
        },
        "format_unknown" => IoRefusal::FormatUnknown {
            file: text("file")?,
            write: src.optional_string("call")?.as_deref() == Some("write"),
            received: received()?,
        },
        "argument_of_delimited" => IoRefusal::ArgumentOfDelimited {
            argument: text("argument")?,
            received: received()?,
        },
        "parquet_compressed" => IoRefusal::ParquetCompressed {
            received: received()?,
        },
        "descriptor_option" => IoRefusal::DescriptorOption {
            argument: text("argument")?,
            file: text("file")?,
            descriptor: match src.optional_string("descriptor")? {
                Some(d) => rtemis_r8::r8d::Found::File(&d).citation(),
                None => rtemis_r8::r8d::Found::Key.citation(),
            },
            received: received()?,
        },
        "descriptor_delimiter" => IoRefusal::DescriptorDelimiter {
            received: received()?,
        },
        "descriptor_invalid" => IoRefusal::DescriptorInvalid {
            received: received()?,
        },
        "delimited_compressed" => IoRefusal::DelimitedCompressed {
            received: received()?,
        },
        "delimiter_invalid" => IoRefusal::DelimiterInvalid {
            received: received()?,
        },
        "categorical_without_inference" => IoRefusal::CategoricalWithoutInference {
            received: received()?,
        },
        "column_not_read" => IoRefusal::ColumnNotRead {
            argument: text("argument")?,
            name: text("name")?,
            read: src.strings("read")?,
            received: received()?,
        },
        _ => {
            let state = match key {
                "file_missing" => FileState::Missing {
                    file: text("file")?,
                },
                "file_unreadable" => FileState::Unreadable {
                    file: text("file")?,
                    why: text("why")?,
                    encoding: src.flag("encoding")?,
                },
                "file_not_decompressed" => FileState::NotDecompressed {
                    file: text("file")?,
                    why: text("why")?,
                },
                _ => return Err(MessageRefusal::Key(key.to_string())),
            };
            return Ok(Diagnostic::condition(&state, s));
        }
    };
    Ok(Diagnostic::refusal(&refusal, s))
}

/// The codes of the records of R8.io, each with its kind's name. A record
/// whose condition is one of R8's carries R8's code, which R8's catalog holds:
/// `zone_unknown` ([`IoRefusal::TimeZoneUnknown`]), and the message
/// `memory_share` of a read ([`crate::memory::ReadMemory::share()`]).
pub const CODES: [(&str, &str); 33] = [
    ("no_columns", "argument"),
    ("column_not_vector", "argument"),
    ("factor_no_levels", "argument"),
    ("recode_missing", "argument"),
    ("recode_not_admitted", "argument"),
    ("format_unknown", "argument"),
    ("argument_of_delimited", "argument"),
    ("parquet_compressed", "argument"),
    ("delimited_compressed", "argument"),
    ("delimiter_invalid", "argument"),
    ("descriptor_option", "argument"),
    ("descriptor_delimiter", "argument"),
    ("descriptor_invalid", "argument"),
    ("categorical_without_inference", "argument"),
    ("keep_text_closed", "argument"),
    ("column_not_read", "argument"),
    ("recode_undeclared", "argument"),
    ("recode_twice", "argument"),
    ("recode_of_missing", "argument"),
    ("recode_reads", "argument"),
    ("recode_of_another_type", "argument"),
    ("limits_undeclared", "argument"),
    ("limits_nowhere", "argument"),
    ("limits_factor", "argument"),
    ("cells_unread", "value"),
    ("read_memory", "value"),
    ("file_missing", "file"),
    ("file_unreadable", "file"),
    ("file_not_decompressed", "file"),
    ("header_unnamed", "file"),
    ("header_repeated", "file"),
    ("file_too_many_rows", "file"),
    ("lines_unequal", "file"),
];

#[cfg(test)]
mod tests {
    use super::*;
    use rtemis_r8::diagnostic::messages::{FactError, FactProblem};
    use rtemis_r8::problem::Neutral;

    #[test]
    fn a_refusal_of_r8io_reads_as_a_record() {
        let d = Diagnostic::refusal(
            &IoRefusal::FormatUnknown {
                file: "f.txt".into(),
                write: false,
                received: text("f.txt"),
            },
            &Neutral,
        );
        assert_eq!(
            d.render(&Neutral),
            "The name of `f.txt` ends in no format of R8.io. [format_unknown]\n    \
             Expected: a name that ends in .csv, .tsv, or .parquet, .gz after .csv or .tsv, or `format`\n    \
             Received: the text \"f.txt\"\n  \
             Suggestion: give the format, such as format = \"csv\""
        );
        let d = Diagnostic::condition(
            &FileState::Missing {
                file: "f.csv".into(),
            },
            &Neutral,
        );
        assert_eq!(d.kind, rtemis_r8::diagnostic::Kind::File);
        assert!(CODES.iter().any(|(c, _)| *c == d.code));
    }

    /// Each variant once; the match has no wildcard, so that a variant added
    /// to [`IoRefusal`] or [`FileState`] fails to compile until it is here.
    fn every_record() -> Vec<Diagnostic> {
        let r = || text("x");
        let refusals = vec![
            IoRefusal::NoColumns { received: r() },
            IoRefusal::ColumnNotVector {
                column: "a".into(),
                received: r(),
            },
            IoRefusal::RecodeMissing {
                column: "a".into(),
                text: "t".into(),
                received: r(),
            },
            IoRefusal::RecodeNotAdmitted {
                column: "a".into(),
                text: "t".into(),
                expected: "an integer".into(),
                received: r(),
            },
            IoRefusal::FormatUnknown {
                file: "f.txt".into(),
                write: false,
                received: r(),
            },
            IoRefusal::ArgumentOfDelimited {
                argument: "delimiter".into(),
                received: r(),
            },
            IoRefusal::DescriptorOption {
                argument: "na_strings".into(),
                file: "f.csv".into(),
                descriptor: "its descriptor `f.csv.r8h`".into(),
                received: r(),
            },
            IoRefusal::DescriptorDelimiter { received: r() },
            IoRefusal::DescriptorInvalid { received: r() },
            IoRefusal::ParquetCompressed { received: r() },
            IoRefusal::DelimitedCompressed { received: r() },
            IoRefusal::DelimiterInvalid { received: r() },
            IoRefusal::TimeZoneUnknown {
                zone: "Mars/Olympus".into(),
                nearest: None,
                received: r(),
            },
            IoRefusal::CategoricalWithoutInference { received: r() },
            IoRefusal::ColumnNotRead {
                argument: "recode_in".into(),
                name: "z".into(),
                read: vec!["a".into()],
                received: r(),
            },
            IoRefusal::KeepTextClosed {
                column: "a.text".into(),
                received: r(),
            },
            IoRefusal::FactorNoLevels {
                column: "a".into(),
                received: factor_without_levels(),
            },
            IoRefusal::LimitsFactor {
                side: Side::Below,
                received: number(2.0),
            },
            IoRefusal::LimitsFactor {
                side: Side::Above,
                received: number(0.5),
            },
        ];
        let reads = [
            Refused::Inferred(0),
            Refused::Twice(0),
            Refused::Missing(0),
            Refused::Reads(0),
            Refused::Kind(0),
            Refused::Limits,
            Refused::LimitsNowhere,
        ]
        .map(|why| IoRefusal::Read {
            why,
            sentence: "s".into(),
            received: r(),
        });
        let states = vec![
            FileState::Missing { file: "f".into() },
            FileState::Unreadable {
                file: "f".into(),
                why: "w".into(),
                encoding: false,
            },
            FileState::NotDecompressed {
                file: "f".into(),
                why: "w".into(),
            },
            FileState::HeaderUnnamed {
                file: "f".into(),
                column: 2,
            },
            FileState::HeaderRepeated {
                file: "f".into(),
                name: "a".into(),
            },
            FileState::TooManyRows {
                file: "f".into(),
                rows: 1 << 31,
            },
            FileState::LinesUnequal {
                file: "f".into(),
                width: 2,
                lines: vec![(3, 1)],
                other: 1,
            },
        ];
        for x in &refusals {
            match x {
                IoRefusal::NoColumns { .. }
                | IoRefusal::ColumnNotVector { .. }
                | IoRefusal::RecodeMissing { .. }
                | IoRefusal::RecodeNotAdmitted { .. }
                | IoRefusal::FormatUnknown { .. }
                | IoRefusal::ArgumentOfDelimited { .. }
                | IoRefusal::DescriptorOption { .. }
                | IoRefusal::DescriptorDelimiter { .. }
                | IoRefusal::DescriptorInvalid { .. }
                | IoRefusal::ParquetCompressed { .. }
                | IoRefusal::DelimitedCompressed { .. }
                | IoRefusal::DelimiterInvalid { .. }
                | IoRefusal::TimeZoneUnknown { .. }
                | IoRefusal::CategoricalWithoutInference { .. }
                | IoRefusal::ColumnNotRead { .. }
                | IoRefusal::KeepTextClosed { .. }
                | IoRefusal::FactorNoLevels { .. }
                | IoRefusal::LimitsFactor { .. }
                | IoRefusal::Read { .. } => {}
            }
        }
        for x in &states {
            match x {
                FileState::Missing { .. }
                | FileState::Unreadable { .. }
                | FileState::NotDecompressed { .. }
                | FileState::HeaderUnnamed { .. }
                | FileState::HeaderRepeated { .. }
                | FileState::TooManyRows { .. }
                | FileState::LinesUnequal { .. } => {}
            }
        }
        let mut out: Vec<Diagnostic> = refusals
            .iter()
            .chain(&reads)
            .map(|x| Diagnostic::refusal(x, &Neutral))
            .collect();
        out.extend(states.iter().map(|x| Diagnostic::condition(x, &Neutral)));
        out.push(unread_record("`f.csv` does not read", r(), ""));
        out.push(columns_unread_record(
            "f.parquet",
            &[UnreadColumn {
                name: "s".into(),
                form: "a nested group".into(),
                arrow: rtemis_r8::problem::ArrowType::Nested,
            }],
            2,
            &Neutral,
        ));
        let mut memory = crate::memory::ReadMemory::new(
            rtemis_r8::memory::MemoryLimit::Bytes(10),
            "R8io::read_table",
            "f.csv",
            crate::memory::Source::File,
        );
        let need = rtemis_r8::memory::Need::default().part(crate::memory::TEXT, 8);
        memory.admit(&need, 1, 1).unwrap();
        let share = memory.share().unwrap().record(&Neutral);
        out.push(share);
        let refused = memory.admit(&need.part(crate::memory::COLUMNS, 8), 1, 1);
        out.push(Diagnostic::refusal(&*refused.unwrap_err(), &Neutral));
        out
    }

    /// The code of every record of R8.io is in [`CODES`], with its kind, or is
    /// R8's code of its condition, in R8's catalog; every entry of [`CODES`]
    /// names a record.
    #[test]
    fn every_code_is_listed_once() {
        let records = every_record();
        for d in &records {
            let kind = d.kind.name();
            match CODES.iter().find(|(c, _)| *c == d.code) {
                Some((_, k)) => assert_eq!(*k, kind, "{}", d.code),
                None => assert_eq!(
                    rtemis_r8::diagnostic::catalog::of_code(&d.code),
                    Some((d.kind, d.severity)),
                    "`{}` is neither in CODES nor in R8's catalog",
                    d.code
                ),
            }
        }
        for (c, _) in CODES {
            assert!(records.iter().any(|d| d.code == c), "`{c}` names no record");
            assert!(
                rtemis_r8::diagnostic::catalog::record_entry(c).is_none(),
                "`{c}` is R8's code"
            );
        }
        let mut codes: Vec<&str> = CODES.iter().map(|(c, _)| *c).collect();
        codes.sort_unstable();
        codes.dedup();
        assert_eq!(codes.len(), CODES.len());
    }

    /// A name of `time_zone` outside the database is R8's `zone_unknown`, with
    /// the database's nearest name.
    #[test]
    fn an_unknown_zone_is_r8s_condition() {
        let d = Diagnostic::refusal(
            &IoRefusal::TimeZoneUnknown {
                zone: "america/new_york".into(),
                nearest: rtemis_r8::zone::nearest("america/new_york"),
                received: text("america/new_york"),
            },
            &rtemis_r8::problem::RSyntax,
        );
        assert_eq!(d.code, "zone_unknown");
        assert_eq!(
            d.headline,
            format!(
                "`time_zone` is \"america/new_york\", which names no time zone of {}.",
                rtemis_r8::zone::database_text()
            )
        );
        assert_eq!(
            d.suggestions[0].text(&rtemis_r8::problem::RSyntax),
            "time_zone = \"America/New_York\" in the call names the zone nearest to it"
        );
    }

    /// A header with a column without a name, or a name twice, is a state of
    /// the file, which names the first such column or name.
    #[test]
    fn a_header_without_a_name_or_with_a_name_twice_is_refused() {
        let h = |names: &[&str]| -> Vec<String> { names.iter().map(|n| n.to_string()).collect() };
        assert_eq!(header_state("f.csv", &h(&["a", "b"])), None);
        let d = Diagnostic::condition(
            &header_state("f.csv", &h(&["a", "", "b", "a"])).unwrap(),
            &Neutral,
        );
        assert_eq!(d.code, "header_unnamed");
        assert_eq!(d.headline, "Column 2 of the header of `f.csv` has no name.");
        let d = Diagnostic::condition(
            &header_state("f.csv", &h(&["a", "b", "b", "a"])).unwrap(),
            &Neutral,
        );
        assert_eq!(d.code, "header_repeated");
        assert_eq!(d.headline, "The header of `f.csv` names `b` twice.");
    }

    /// Facts by name, each one string, and the flags that are true.
    struct Given<'a> {
        key: &'a str,
        facts: &'a [(&'a str, &'a str)],
        flags: &'a [&'a str],
    }

    impl FactSource for Given<'_> {
        fn key(&self) -> &str {
            self.key
        }
        fn string(&self, name: &str) -> Result<String, FactError> {
            self.optional_string(name)?
                .ok_or_else(|| FactError::new(self.key, name, FactProblem::Missing))
        }
        fn strings(&self, name: &str) -> Result<Vec<String>, FactError> {
            Ok(self.optional_string(name)?.into_iter().collect())
        }
        fn count(&self, name: &str) -> Result<i64, FactError> {
            Err(FactError::new(self.key, name, FactProblem::NotNumber))
        }
        fn flag(&self, name: &str) -> Result<bool, FactError> {
            Ok(self.flags.contains(&name))
        }
        fn one_string(&self, name: &str) -> Result<Option<String>, FactError> {
            self.optional_string(name)
        }
        fn optional_string(&self, name: &str) -> Result<Option<String>, FactError> {
            Ok(self
                .facts
                .iter()
                .find(|(n, _)| *n == name)
                .map(|(_, v)| v.to_string()))
        }
        fn optional_strings(&self, name: &str) -> Result<Vec<Option<String>>, FactError> {
            Ok(vec![self.optional_string(name)?])
        }
        fn counts(&self, name: &str) -> Result<Vec<i64>, FactError> {
            self.count(name).map(|n| vec![n])
        }
    }

    #[test]
    fn a_record_reads_from_its_facts() {
        let received = text("f.txt").to_json().to_string();
        fn given(
            key: &str,
            facts: &[(&str, &str)],
            flags: &[&str],
        ) -> Result<Diagnostic, MessageRefusal> {
            from_facts(key, &Given { key, facts, flags }, &Neutral)
        }
        let d = given(
            "format_unknown",
            &[
                ("file", "f.txt"),
                ("call", "write"),
                ("received", &received),
            ],
            &[],
        );
        let r = IoRefusal::FormatUnknown {
            file: "f.txt".into(),
            write: true,
            received: text("f.txt"),
        };
        assert_eq!(d, Ok(Diagnostic::refusal(&r, &Neutral)));
        let d = given(
            "descriptor_option",
            &[
                ("argument", "skip"),
                ("file", "v.parquet"),
                ("received", &received),
            ],
            &[],
        )
        .unwrap();
        assert!(
            d.headline.contains("the descriptor in its key `r8`"),
            "{}",
            d.headline
        );
        let d = given(
            "file_unreadable",
            &[("file", "f.csv"), ("why", "invalid UTF-8")],
            &["encoding"],
        )
        .unwrap();
        let state = FileState::Unreadable {
            file: "f.csv".into(),
            why: "invalid UTF-8".into(),
            encoding: true,
        };
        assert_eq!(d, Diagnostic::condition(&state, &Neutral));
        assert_eq!(d.suggestions.len(), 1);
        assert_eq!(
            given("no_record", &[], &[]),
            Err(MessageRefusal::Key("no_record".into()))
        );
        assert_eq!(
            given("file_missing", &[], &[]),
            Err(MessageRefusal::Fact(FactError::new(
                "file_missing",
                "file",
                FactProblem::Missing
            )))
        );
        assert!(matches!(
            given("no_columns", &[("received", "{")], &[]),
            Err(MessageRefusal::Fact(FactError {
                problem: FactProblem::NotReceived,
                ..
            }))
        ));
    }
}

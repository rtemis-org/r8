//! The records of R8.io's errors, worded once for every host
//! (`rtemis_r8::diagnostic`): the arguments of a read or a write that do not
//! apply ([`IoRefusal`]), each with Expected and Received, and the files that do
//! not read or write ([`FileState`]), errors of state of the kind `file`.
//!
//! spec: R8/io#the-crate

use rtemis_r8::diagnostic::call::Value;
use rtemis_r8::diagnostic::{
    Condition, Diagnostic, Object, PairKind, Received, Refusal, Severity, StateKind, Suggestion,
};
use rtemis_r8::message::pluralize;
use rtemis_r8::problem::Syntax;

use crate::message::quote;
use crate::read::{ColumnSpec, Refused};

/// The description of the text `t`, as a host describes one string.
pub fn text(t: &str) -> Received {
    Received {
        length: Some(1),
        text: Some(t.chars().take(40).collect()),
        ..Received::of(Object::Text)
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
    /// A name that is no IANA time zone.
    TimeZoneUnknown {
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
            IoRefusal::TimeZoneUnknown { .. } => "time_zone_unknown",
            IoRefusal::CategoricalWithoutInference { .. } => "categorical_without_inference",
            IoRefusal::KeepTextClosed { .. } => "keep_text_closed",
            IoRefusal::ColumnNotRead { .. } => "column_not_read",
            IoRefusal::FactorNoLevels { .. } => "factor_no_levels",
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
            IoRefusal::TimeZoneUnknown { .. } => "`time_zone` names no time zone.".to_string(),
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
                    let n: Vec<String> = read.iter().map(|r| s.name(r)).collect();
                    format!("one of the columns that are read: {}", n.join(", "))
                }
            }
            IoRefusal::FactorNoLevels { .. } => "a factor of at least one level".to_string(),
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
            | IoRefusal::TimeZoneUnknown { received }
            | IoRefusal::CategoricalWithoutInference { received }
            | IoRefusal::KeepTextClosed { received, .. }
            | IoRefusal::ColumnNotRead { received, .. }
            | IoRefusal::FactorNoLevels { received, .. }
            | IoRefusal::Read { received, .. } => received.clone(),
        }
    }

    fn suggestions(&self, s: &dyn Syntax) -> Vec<Suggestion> {
        match self {
            IoRefusal::RecodeMissing { column, text, .. } => vec![Suggestion::words(format!(
                "make the cells missing with na_strings_in = {}",
                s.call(&rtemis_r8::diagnostic::call::call(
                    "list",
                    &[(column.as_str(), Value::from(text.as_str()))]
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
                            &[("x", reference("x")), ("file", Value::from(file.as_str()))],
                        ),
                        format!("writes {what}"),
                    )],
                    Some((_, reader, what)) => vec![Suggestion::call(
                        call(reader, &[("file", Value::from(file.as_str()))]),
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
                            ("descriptor", Value::Bool(false)),
                        ],
                    ),
                    format!("reads the cells alone, with `{argument}`"),
                )]
            }
            IoRefusal::FactorNoLevels { .. } => vec![Suggestion::words(
                "state the column's levels with type_factor(levels = ), or read it as text with type_character()",
            )],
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

/// A file that does not read or write.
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
    /// A file that is not written.
    NotWritten {
        /// The path.
        file: String,
        /// Why it is not written.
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
            FileState::NotWritten { .. } => "file_not_written",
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
    fn headline(&self, _s: &dyn Syntax) -> String {
        match self {
            FileState::Missing { file } => format!("`{file}` is not a file."),
            FileState::Unreadable { file, why, .. } => format!("`{file}` does not read: {why}."),
            FileState::NotDecompressed { file, why } => {
                format!("`{file}` does not decompress: {why}.")
            }
            FileState::NotWritten { file, why } => format!("`{file}` is not written: {why}."),
            FileState::HeaderUnnamed { file, column } => {
                format!("Column {column} of the header of `{file}` has no name.")
            }
            FileState::HeaderRepeated { file, name } => {
                format!("The header of `{file}` names `{name}` twice.")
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

/// The codes of the records of R8.io, each with its kind's name.
pub const CODES: [(&str, &str); 30] = [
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
    ("time_zone_unknown", "argument"),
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
    ("cells_unread", "value"),
    ("file_missing", "file"),
    ("file_unreadable", "file"),
    ("file_not_decompressed", "file"),
    ("file_not_written", "file"),
    ("header_unnamed", "file"),
    ("header_repeated", "file"),
    ("file_too_many_rows", "file"),
    ("lines_unequal", "file"),
];

#[cfg(test)]
mod tests {
    use super::*;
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
}

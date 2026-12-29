//! The records of the errors of table files, worded once for every host
//! (`rtemis_r8::diagnostic`): the arguments of a read or a write that do not
//! apply ([`IoRefusal`]), each with Expected and Received, and the files that do
//! not read ([`FileState`]), errors of state of the kind `file`. A file that a
//! write does not write is a record of R8's ([`rtemis_r8::file::NotWritten`]).

use std::collections::HashMap;

use rtemis_r8::diagnostic::call::{CallExpr, call, reference};
use rtemis_r8::diagnostic::exits::{Exit, SensitiveExit};
use rtemis_r8::diagnostic::messages::{FactError, FactProblem, FactSource, MessageRefusal};
use rtemis_r8::diagnostic::{
    Condition, Diagnostic, Object, PairKind, Received, Refusal, Severity, StateKind, Suggestion,
};
use rtemis_r8::message::{group_digits, pluralize};
use rtemis_r8::problem::{Lit, Syntax, action::HostAction, hides_content, series};
use rtemis_r8::r8d::descriptor_words;

use crate::first_lines::{delimiters, split_line};
use crate::format::Format;
use crate::memory::Source;
use crate::message::quote;
use crate::read::{ColumnSpec, Kind, Refused};
use crate::text::Side;

/// The description of the text `t`, as a host describes one string.
pub fn text(t: &str) -> Received {
    Received {
        length: Some(1),
        text: Some(t.chars().take(40).collect()),
        ..Received::of(Object::Text)
    }
}

/// The description of the path `path`: the name of its file where the path is longer than
/// [`text()`] shows, since the start of a long path holds directories alone.
pub(crate) fn path(path: &str) -> Received {
    let name = std::path::Path::new(path).file_name();
    let name = name.and_then(std::ffi::OsStr::to_str);
    match name.filter(|_| path.chars().count() > 40) {
        Some(name) => text(name),
        None => text(path),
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

/// The description of the logical `b`, as a host describes one.
pub fn logical(b: bool) -> Received {
    Received {
        length: Some(1),
        text: Some(b.to_string()),
        ..Received::of(Object::Logical)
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
#[non_exhaustive]
pub enum IoRefusal {
    /// A table without columns.
    NoColumns {
        /// The table, as the host describes it.
        received: Received,
    },
    /// A write of cells of columns that a type marks `sensitive`, which leave R8 in
    /// its binary records alone.
    ColumnsSensitive(SensitiveExit),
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
    /// A file name that ends in no format that R8 reads and writes.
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
    /// Categorical columns asked for where no column's type is inferred.
    CategoricalWithoutInference {
        /// What the call reads: every column of a file reads as text, and a
        /// column of a table that no type declares stays as it is.
        source: Source,
        /// The argument that limits the levels.
        limit: String,
        /// `infer_types` for a file, and the limit for a table, as the host
        /// describes it.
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
    /// ([`crate::ColumnsRead::factor_without_levels`]).
    FactorNoLevels {
        /// The column.
        column: String,
        /// The column, as the host describes it.
        received: Received,
    },
    /// An ordered factor of the type whose levels stand in another order than those of the
    /// ordered factor of the file.
    OrderOfFile {
        /// The column.
        column: String,
        /// The levels of the file and those of the type, each in order; `None` for a
        /// sensitive column.
        orders: Option<[String; 2]>,
        /// The number of levels of the type.
        levels: usize,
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

impl IoRefusal {
    /// `(columns, table) -> refusal`: that of a write or a report of a table of
    /// `columns` columns, `None` where it has one or more. A file of no column has
    /// no header, which a read needs.
    pub fn of_columns(columns: usize, table: impl FnOnce() -> Received) -> Option<IoRefusal> {
        (columns == 0).then(|| IoRefusal::NoColumns { received: table() })
    }

    /// `(sensitive, columns, table) -> refusal`: that of a write of a table of `columns`
    /// columns, those of `sensitive` among them, each with whether the table's type
    /// declares it; `None` where none is sensitive.
    pub fn of_sensitive(
        sensitive: Vec<(String, bool)>,
        columns: usize,
        table: impl FnOnce() -> Received,
    ) -> Option<IoRefusal> {
        SensitiveExit::of(Exit::File, sensitive, columns, table).map(IoRefusal::ColumnsSensitive)
    }
}

impl Refusal for IoRefusal {
    fn argument(&self) -> Option<&str> {
        match self {
            IoRefusal::ArgumentOfDelimited { argument, .. }
            | IoRefusal::DescriptorOption { argument, .. } => Some(argument),
            IoRefusal::DescriptorDelimiter { .. } | IoRefusal::DelimiterInvalid { .. } => {
                Some("delimiter")
            }
            IoRefusal::TimeZoneUnknown { .. } => Some("time_zone"),
            IoRefusal::NoColumns { .. } | IoRefusal::ColumnsSensitive(_) => Some("x"),
            IoRefusal::OrderOfFile { .. } => Some("type"),
            _ => None,
        }
    }
    fn code(&self) -> String {
        match self {
            IoRefusal::NoColumns { .. } => "no_columns",
            IoRefusal::ColumnsSensitive(r) => return r.code(),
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
            IoRefusal::OrderOfFile { .. } => "levels_reversed",
            IoRefusal::LimitsFactor { .. } => "limits_factor",
            IoRefusal::Read { why, .. } => match why {
                Refused::Inferred(_) => "recode_undeclared",
                Refused::Twice(_) => "recode_twice",
                Refused::Missing(_) => "recode_of_missing",
                Refused::Reads(_) => "recode_reads",
                Refused::Kind(_) => "recode_of_another_type",
                Refused::Limits => "limits_undeclared",
                Refused::LimitsNowhere => "limits_nowhere",
                Refused::Zone => "zone_unknown",
                Refused::Level(_) => "level_repeated",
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
            IoRefusal::ColumnsSensitive(r) => r.headline(s),
            IoRefusal::ColumnNotVector { column, .. } => format!(
                "The column {} of `x` is not a vector of one element for each row.",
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
                format!("The name of `{file}` must end in {}.", endings(Format::built()))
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
                "{} has no effect where `{file}` is read with {descriptor} {}.",
                s.name(argument),
                descriptor_words(s)
            ),
            IoRefusal::DescriptorDelimiter { .. } => format!(
                "`delimiter` must be a comma for a CSV file, and a tab for a TSV file, where the file has a descriptor {}.",
                descriptor_words(s)
            ),
            IoRefusal::DescriptorInvalid { .. } => format!(
                "`descriptor` must be {}, {}, or the path of a descriptor {}, a `.r8h` file.",
                s.call(&CallExpr::Logical(true)),
                s.call(&CallExpr::Logical(false)),
                descriptor_words(s)
            ),
            IoRefusal::ParquetCompressed { .. } => {
                "A Parquet file compresses its own pages, and its name ends in .gz.".to_string()
            }
            IoRefusal::DelimitedCompressed { .. } => {
                "A CSV or TSV file is written without compression, and its name ends in .gz."
                    .to_string()
            }
            IoRefusal::DelimiterInvalid { .. } => {
                "`delimiter` is not a delimiter of cells.".to_string()
            }
            IoRefusal::TimeZoneUnknown { zone, .. } => format!(
                "{} is {}, which names no time zone of {}.",
                s.name("time_zone"),
                s.lit(&Lit::Str(zone.clone())),
                rtemis_r8::zone::database_text()
            ),
            IoRefusal::CategoricalWithoutInference {
                source: Source::Table,
                limit,
                ..
            } => format!(
                "{} limits the levels of columns whose types are inferred, and the call infers none.",
                s.name(limit)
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
            IoRefusal::OrderOfFile { column, orders, .. } => {
                let orders = match orders.as_ref().filter(|_| !hides_content(s)) {
                    Some([of_file, of_type]) => format!(", {of_file}, not {of_type}"),
                    None => String::new(),
                };
                format!(
                    "`type` must list the levels of {} in the order in which the file lists them{orders}.",
                    s.name(column)
                )
            }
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
            IoRefusal::ColumnsSensitive(r) => r.expected(s),
            IoRefusal::ColumnNotVector { .. } => "a vector of one element for each row".to_string(),
            IoRefusal::RecodeMissing { .. } => {
                "a value for each string; `missing_strings_in` makes a string missing".to_string()
            }
            IoRefusal::RecodeNotAdmitted { expected, .. } => expected.clone(),
            // The cells of an Excel file are of none of the formats that `format` names.
            IoRefusal::FormatUnknown { file, write, .. } => {
                let ends = format!("a name that ends in {}", endings(Format::built()));
                // A read alone takes a compressed file, and a Parquet file is none.
                let texts = endings(Format::built().filter(|f| *f != Format::Parquet));
                match (is_excel(file), write) {
                    (true, true) => ends,
                    (true, false) => format!("{ends}, or .gz after {texts}"),
                    (false, true) => format!("{ends}, or the argument `format`"),
                    (false, false) => {
                        format!("{ends}, .gz after {texts}, or the argument `format`")
                    }
                }
            }
            IoRefusal::ArgumentOfDelimited { argument, .. } => {
                format!("no {} for a Parquet file", s.name(argument))
            }
            IoRefusal::DescriptorOption { argument, .. } => {
                format!(
                    "no {}, or `descriptor = {}`",
                    s.name(argument),
                    s.call(&CallExpr::Logical(false))
                )
            }
            IoRefusal::DescriptorDelimiter { .. } => format!(
                "the delimiter of the format, or `descriptor = {}`",
                s.call(&CallExpr::Logical(false))
            ),
            IoRefusal::DescriptorInvalid { .. } => format!(
                "{}, {}, or the path of a `.r8h` file",
                s.call(&CallExpr::Logical(true)),
                s.call(&CallExpr::Logical(false))
            ),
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
            IoRefusal::CategoricalWithoutInference {
                source: Source::Table,
                limit,
                ..
            } => format!(
                "`infer_types = \"strict\"` or `\"smart\"`, or {} left out",
                s.name(limit)
            ),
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
                        series(&rtemis_r8::problem::listed_names(read, s), "or")
                    )
                }
            }
            IoRefusal::FactorNoLevels { .. } => "a factor of at least one level".to_string(),
            IoRefusal::OrderOfFile { orders, .. } => {
                match orders.as_ref().filter(|_| !hides_content(s)) {
                    Some([of_file, _]) => format!("the order {of_file}"),
                    None => "the order of the file".to_string(),
                }
            }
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
                Refused::Twice(_) => "one value for each string".to_string(),
                Refused::Missing(_) => "a string that is not missing".to_string(),
                Refused::Reads(_) => "a string that does not read as the column's type".to_string(),
                Refused::Kind(_) => "a value of the column's type".to_string(),
                Refused::Limits | Refused::LimitsNowhere => {
                    "a column of numbers, declared or decided by `infer_types = \"smart\"`"
                        .to_string()
                }
                Refused::Zone => {
                    "the IANA name of a time zone, such as \"America/New_York\"".to_string()
                }
                Refused::Level(_) => "each level once".to_string(),
            },
        }
    }

    fn received(&self, s: &dyn Syntax) -> Received {
        match self {
            IoRefusal::ColumnsSensitive(r) => r.received(s),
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
            | IoRefusal::CategoricalWithoutInference { received, .. }
            | IoRefusal::KeepTextClosed { received, .. }
            | IoRefusal::ColumnNotRead { received, .. }
            | IoRefusal::FactorNoLevels { received, .. }
            | IoRefusal::LimitsFactor { received, .. }
            | IoRefusal::Read { received, .. } => received.clone(),
            IoRefusal::OrderOfFile { orders, levels, .. } => Received {
                text: Some(match orders.as_ref().filter(|_| !hides_content(s)) {
                    Some([_, of_type]) => format!("the order {of_type}"),
                    None => format!("another order of {} levels", group_digits(*levels as u64)),
                }),
                ..Received::of(Object::Other)
            },
        }
    }

    fn suggestions(&self, s: &dyn Syntax) -> Vec<Suggestion> {
        match self {
            IoRefusal::ColumnsSensitive(r) => r.suggestions(s),
            IoRefusal::RecodeMissing { column, text, .. } => vec![Suggestion::words(format!(
                "make the cells missing with missing_strings_in = {}",
                s.call(&call(
                    "list",
                    &[(column.as_str(), CallExpr::from(text.as_str()))]
                ))
            ))],
            IoRefusal::FormatUnknown { file, write, .. } => {
                if is_excel(file) {
                    return vec![Suggestion::words(match write {
                        true => "write a CSV file, which Excel opens",
                        false => "save the sheet in Excel as a CSV file, and read that file",
                    })];
                }
                let lower = file.to_ascii_lowercase();
                let own = if lower.ends_with(".r8d") {
                    Some(("R8::write", "R8::read", "an R8 data file"))
                } else if lower.ends_with(".rds") {
                    Some(("R8::write_rds", "R8::read_rds", "an RDS file"))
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
            IoRefusal::DescriptorOption {
                argument, received, ..
            } => {
                use rtemis_r8::diagnostic::Object;
                // The value of one text or logical, and another as `argument`.
                let value = match (&received.object, received.length, &received.text) {
                    (Object::Text, Some(1), Some(t)) if t.chars().count() < 40 => {
                        CallExpr::from(t.as_str())
                    }
                    (Object::Logical, Some(1), Some(t)) => CallExpr::Logical(t == "TRUE"),
                    _ => reference(argument),
                };
                vec![Suggestion::call(
                    call(
                        "R8::read_table",
                        &[
                            ("file", reference("file")),
                            (argument.as_str(), value),
                            ("descriptor", CallExpr::Logical(false)),
                        ],
                    ),
                    "reads the file without its descriptor",
                )]
            }
            IoRefusal::FactorNoLevels { .. } => vec![Suggestion::words(
                "state the column's levels with type_factor(levels = ), or read it as text with type_character()",
            )],
            IoRefusal::OrderOfFile { column, .. } => vec![Suggestion::call(
                call(
                    "R8::set_levels",
                    &[
                        ("x", reference("x")),
                        ("column", CallExpr::from(column.as_str())),
                        ("levels", reference("levels")),
                    ],
                ),
                "changes the order of the levels in a table `x` that you read without `type`",
            )],
            IoRefusal::TimeZoneUnknown {
                nearest: Some(n), ..
            } => vec![Suggestion::words(format!(
                "time_zone = {} in the call names the zone nearest to it",
                s.lit(&Lit::Str(n.clone()))
            ))],
            IoRefusal::CategoricalWithoutInference {
                source: Source::Table,
                ..
            } => vec![Suggestion::words(
                "infer_types = \"smart\" in the call infers the columns of text that `types` does not name",
            )],
            _ => Vec::new(),
        }
    }
}

/// The record of a reader's refusal of an argument ([`crate::Refusal`]):
/// `header` names the columns, and `specs` hold the texts of `recode`, the
/// zones, and the levels.
pub fn read_refusal(
    header: &[String],
    specs: &[ColumnSpec],
    r: &crate::Refusal,
    s: &dyn Syntax,
) -> Diagnostic {
    let column = r.column.map(|k| header[k].clone());
    let given = r.column.and_then(|k| match r.why {
        Refused::Inferred(i)
        | Refused::Twice(i)
        | Refused::Missing(i)
        | Refused::Reads(i)
        | Refused::Kind(i) => specs[k].recode.get(i).map(|(t, _)| t.clone()),
        Refused::Zone => specs[k].zone.clone(),
        Refused::Level(i) => match &specs[k].kind {
            Kind::Factor { levels, .. } if !specs[k].sensitive => levels.get(i).cloned(),
            _ => None,
        },
        _ => None,
    });
    let received = match (given, column) {
        (Some(t), _) => text(&t),
        (None, Some(c)) => text(&c),
        (None, None) => Received::of(Object::Null),
    };
    let f = IoRefusal::Read {
        why: r.why,
        sentence: crate::message::refusal(header, specs, r),
        received,
    };
    if !matches!(r.why, Refused::Level(_)) {
        return Diagnostic::refusal(&f, s);
    }
    // A repeated level is an error of the declaration, as `type_factor()`
    // refuses it, which no `PairKind` holds.
    Diagnostic {
        expected: Some(f.expected(s)),
        received: Some(f.received(s)),
        ..Diagnostic::new(
            f.code(),
            rtemis_r8::diagnostic::Kind::Declaration,
            Severity::Error,
            f.headline(s),
        )
    }
    .checked()
}

/// The record of the texts of a file or a table that do not read
/// (`cells_unread`, a value error): the first line of `text`
/// ([`crate::message::unread_error`]) as its headline and the others as its
/// detail, `received` the file or the table, and `report`, the call that gives a
/// report, as its suggestion ([`crate::outcome::ReportCall`]).
pub fn unread_record(text: &str, received: Received, report: Option<Suggestion>) -> Diagnostic {
    let (first, rest) = text.split_once('\n').unwrap_or((text, ""));
    Diagnostic {
        detail: (!rest.is_empty()).then(|| {
            rest.lines()
                .map(|l| format!("  {l}"))
                .collect::<Vec<_>>()
                .join("\n")
        }),
        expected: Some("texts that read as the types of their columns".to_string()),
        received: Some(received),
        suggestions: report.into_iter().collect(),
        ..Diagnostic::new(
            "cells_unread",
            rtemis_r8::diagnostic::Kind::Value,
            Severity::Error,
            format!("{first}."),
        )
    }
    .checked()
}

/// A column of a Parquet file that R8 does not read.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct UnreadColumn {
    /// The column's name.
    pub name: String,
    /// Its form, as the refusal names it: what its cells hold, such as `lists
    /// or records`, `times of day`, or `binary data`, with Parquet's name of the type
    /// after it in parentheses where the words do not say it.
    pub form: String,
    /// The Arrow type that a reader through Arrow gives it.
    pub arrow: rtemis_r8::problem::ArrowType,
}

/// The columns of a read of a Parquet file, at least one of which r8 does not read.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ColumnsUnread {
    /// The file, as the call gives it.
    pub file: String,
    /// Each column that r8 does not read, in the order of the read.
    pub unread: Vec<UnreadColumn>,
    /// The names of the columns that r8 reads.
    pub read: Vec<String>,
    /// Whether the call names the columns, and does not read the whole file.
    pub is_chosen: bool,
}

/// The columns that a refusal of a Parquet file names before it counts the
/// others.
const UNREAD_COLUMNS_NAMED: usize = 10;

/// The columns that a suggested read names where the file holds more than
/// [`UNREAD_COLUMNS_NAMED`] that r8 reads.
const FIRST_COLUMNS: usize = 3;

/// The record of a read of a Parquet file that takes columns that r8 does not read
/// (`file_unreadable`, `crate::parquet::ParquetError::Columns` of the feature
/// `parquet`): the headline counts them and the columns that read, and the detail names
/// the first ten, each with its form, and counts the others.
///
/// The first suggestion is the call that reads the other columns by their names, or the
/// first `FIRST_COLUMNS` of more than ten. A host that has code for it gets a second
/// one, which reads through Arrow every column whose Arrow type has an r8 kind and sets
/// their types (`HostAction::ParquetReadExcept`), where that reads more columns than the
/// call: those of INT96, and those that the call does not name. A read whose
/// every column is left out has no suggestion.
pub fn columns_unread_record(c: &ColumnsUnread, s: &dyn Syntax) -> Diagnostic {
    let (file, unread, read) = (&c.file, &c.unread, c.read.len());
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
    let of_read = |read: String| match c.is_chosen {
        true => format!("`columns` names {read} of `{file}`"),
        false => format!("`{file}` holds {read}"),
    };
    Diagnostic {
        detail: Some(lines.join("\n")),
        suggestions: others_read(c, s),
        ..Diagnostic::new(
            "file_unreadable",
            rtemis_r8::diagnostic::Kind::File,
            Severity::Error,
            format!(
                "{} that R8 does not read, and {} that it reads.",
                of_read(pluralize(unread.len() as u64, "column", "columns")),
                match read {
                    0 => "none".to_string(),
                    n => n.to_string(),
                }
            ),
        )
    }
    .checked()
}

/// The suggestions of [`columns_unread_record()`].
fn others_read(c: &ColumnsUnread, s: &dyn Syntax) -> Vec<Suggestion> {
    use rtemis_r8::diagnostic::call::call;
    // A choice names a column by a name that no other column has.
    let mut columns: HashMap<&str, usize> = HashMap::new();
    for name in c.read.iter().chain(c.unread.iter().map(|u| &u.name)) {
        *columns.entry(name).or_default() += 1;
    }
    let names = c.read.iter().map(String::as_str);
    let names: Vec<&str> = names.filter(|n| !n.is_empty() && columns[n] == 1).collect();
    let is_whole = names.len() <= UNREAD_COLUMNS_NAMED;
    let mut out = Vec::new();
    if !names.is_empty() {
        let first = if is_whole { names.len() } else { FIRST_COLUMNS };
        let names = CallExpr::from(&names[..first]);
        let read = call(
            "R8::read_table",
            &[
                ("file", CallExpr::from(c.file.as_str())),
                ("columns", names),
            ],
        );
        out.push(Suggestion::call(
            read,
            match (first == c.read.len(), is_whole) {
                (true, _) => "reads the other columns".to_string(),
                (_, true) => format!("reads {first} of those {} columns", c.read.len()),
                (_, false) => format!(
                    "reads {first} of those {} columns; name more of them to read more",
                    c.read.len()
                ),
            },
        ));
    }
    let left_out: Vec<_> = (c.unread.iter())
        .filter(|u| !u.arrow.has_kind())
        .map(|u| (u.name.clone(), u.arrow))
        .collect();
    let reads_more = left_out.len() < c.unread.len() || !is_whole;
    let through_arrow = HostAction::ParquetReadExcept {
        file: c.file.clone(),
        left_out,
    };
    if reads_more && !c.is_chosen && s.action(&through_arrow).is_some() {
        out.push(Suggestion::action(through_arrow));
    }
    out
}

/// The reason of a read or a write of a Parquet file by a build of R8 without
/// Parquet, without a final period.
pub const PARQUET_LEFT_OUT: &str =
    "this installation of R8 was built without support for Parquet files";

/// The record of a write of the Parquet file `file` by a build of R8 without
/// Parquet (`file_not_written`), with what the user can do.
pub fn parquet_not_written(file: &str, s: &dyn Syntax) -> Diagnostic {
    let state = rtemis_r8::file::NotWritten::Failed {
        file: file.to_string(),
        why: PARQUET_LEFT_OUT.to_string(),
    };
    Diagnostic {
        suggestions: vec![Suggestion::words(
            "give a path that ends in .csv, or install a build of R8 with Parquet",
        )],
        ..state.record(None, s)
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
        /// Whether the path names a directory.
        directory: bool,
    },
    /// A secondary file that does not exist.
    SecondaryMissing {
        /// The path of the secondary file.
        file: String,
        /// The name of the file beside which it is looked for.
        of: String,
        /// The ending that the call gives for it.
        ending: String,
    },
    /// A path that is no directory, where one is read.
    NoDirectory {
        /// The path.
        path: String,
        /// Whether the path names a file.
        is_file: bool,
    },
    /// A file or a directory with other contents than its value states.
    Changed {
        /// The path.
        path: String,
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
    /// A Parquet file given to a build of R8 without Parquet.
    ParquetLeftOut {
        /// The file's name.
        file: String,
    },
    /// A CSV or TSV file that is a gzip stream, read by a build without the feature
    /// `gzip`.
    Compressed {
        /// The file's name.
        file: String,
    },
    /// A gzip stream that is damaged or cut.
    NotDecompressed {
        /// The file's name.
        file: String,
        /// Why it does not decompress.
        why: String,
    },
    /// A CSV file whose first line more than one character splits into cells
    /// ([`crate::text_form()`]).
    DelimiterUnclear {
        /// The file's name.
        file: String,
        /// Each character, with the cells that it gives the first line.
        splits: Vec<(char, Vec<String>)>,
    },
    /// A CSV or TSV file whose first line looks like a row of the table, and not like the
    /// names of its columns ([`crate::text_form()`]).
    HeaderUnclear {
        /// The file's name.
        file: String,
        /// The cells of the first line.
        columns: u64,
        /// The first line and the one below it, each with its number, cut to 60 characters.
        lines: Vec<(u64, String)>,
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

/// The endings of the names of the files of `formats`: `.csv, .tsv, or .parquet`.
fn endings(formats: impl Iterator<Item = Format>) -> String {
    let ends: Vec<_> = formats.map(|f| format!(".{}", f.name())).collect();
    series(&ends, "or")
}

/// Whether the name `file` is that of an Excel file.
fn is_excel(file: &str) -> bool {
    let lower = file.to_ascii_lowercase();
    lower.ends_with(".xlsx") || lower.ends_with(".xls")
}

impl FileState {
    /// `(path, syntax) -> suggestion`: the call that gives the value of the path `written`,
    /// where `File()` was given a directory, or `Directory()` a file; `None` for every other
    /// state.
    pub fn other_call(&self, written: &str, s: &dyn Syntax) -> Option<Suggestion> {
        let function = match self {
            FileState::Missing {
                directory: true, ..
            } => "R8::Directory",
            FileState::NoDirectory { is_file: true, .. } => "R8::File",
            _ => return None,
        };
        let call = s.call(&call(function, &[("", CallExpr::from(written))]));
        Some(Suggestion::words(format!("write `{call}`")))
    }

    /// `(function, path, files, syntax) -> suggestion`: what to do where `function`, which
    /// reads one file, was given the value of the file or of the directory `path`. `files`
    /// are the paths of files in the directory that the function reads.
    pub fn read_instead(
        &self,
        function: &str,
        path: &str,
        files: &[String],
        s: &dyn Syntax,
    ) -> Option<Suggestion> {
        let read = |path: &str| {
            let call = s.call(&call(function, &[("", CallExpr::from(path))]));
            format!("`{call}`")
        };
        Some(Suggestion::words(match self {
            FileState::Changed { .. } => {
                format!("write {} to read the contents that it has", read(path))
            }
            FileState::Missing {
                directory: false, ..
            } => "put the file back, or make it again by the call that gave it".to_string(),
            FileState::Missing { .. } if files.is_empty() => {
                "give one file in place of the directory".to_string()
            }
            FileState::Missing { .. } => {
                let calls: Vec<String> = files.iter().map(|f| read(f)).collect();
                format!("give one of its files: write {}", series(&calls, "or"))
            }
            _ => return None,
        }))
    }
}

impl Condition for FileState {
    fn code(&self) -> String {
        match self {
            FileState::Missing { .. } | FileState::SecondaryMissing { .. } => "file_missing",
            FileState::NoDirectory { .. } => "directory_missing",
            FileState::Changed { .. } => "file_changed",
            FileState::Unreadable { .. }
            | FileState::ParquetLeftOut { .. }
            | FileState::Compressed { .. } => "file_unreadable",
            FileState::NotDecompressed { .. } => "file_not_decompressed",
            FileState::DelimiterUnclear { .. } => "delimiter_unclear",
            FileState::HeaderUnclear { .. } => "header_unclear",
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
            FileState::Missing { file, directory } => {
                rtemis_r8::file::no_file_text(&format!("`{file}`"), *directory)
            }
            FileState::SecondaryMissing { file, of, ending } => {
                format!("There is no file `{file}`, the secondary file `{ending}` of `{of}`.")
            }
            FileState::NoDirectory { path, is_file } => match is_file {
                true => format!("`{path}` is a file, not a directory."),
                false => format!("There is no directory `{path}`."),
            },
            FileState::Changed { path } => {
                format!("The contents of `{path}` are not those that were read before.")
            }
            FileState::Unreadable { file, why, .. } => format!("`{file}` does not read: {why}."),
            FileState::ParquetLeftOut { file } => {
                format!("`{file}` was not read: {PARQUET_LEFT_OUT}.")
            }
            FileState::Compressed { file } => {
                format!("`{file}` is compressed, and was not read.")
            }
            FileState::NotDecompressed { file, why } => {
                format!("`{file}` does not decompress: {why}.")
            }
            FileState::DelimiterUnclear { file, .. } => {
                format!("`{file}` was not read: more than one character can separate its cells.")
            }
            FileState::HeaderUnclear { file, .. } => {
                format!(
                    "The first line of `{file}` looks like data, not like the names of the columns."
                )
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
                    .map(|(line, cells)| format!("line {} has {cells}", group_digits(*line)))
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
    fn detail(&self, _: &dyn Syntax) -> Option<String> {
        let lines: Vec<String> = match self {
            FileState::DelimiterUnclear { splits, .. } => (splits.iter())
                .map(|(d, cells)| format!("  {}", split_line(*d, cells)))
                .collect(),
            FileState::HeaderUnclear { lines, .. } => (lines.iter())
                .map(|(n, line)| format!("  line {n}: {line}"))
                .collect(),
            _ => return None,
        };
        Some(lines.join("\n"))
    }
    fn suggestions(&self, s: &dyn Syntax) -> Vec<Suggestion> {
        match self {
            FileState::DelimiterUnclear { file, splits } => (splits.iter())
                .map(|(d, _)| {
                    let read = [
                        ("", CallExpr::from(&**file)),
                        ("delimiter", CallExpr::from(&*d.to_string())),
                    ];
                    let does = format!("reads the cells between {}", delimiters(*d as u8));
                    Suggestion::call(call("R8::read_table", &read), &does)
                })
                .collect(),
            FileState::HeaderUnclear {
                file,
                columns,
                lines,
            } => {
                let first = lines.first().map_or(1, |(n, _)| *n);
                let names = match columns {
                    1 => "column `x_1`",
                    2 => "columns `x_1` and `x_2`",
                    _ => "columns `x_1`, `x_2`, and so on",
                };
                let read = |header: bool, does: String| {
                    let given = [
                        ("", CallExpr::from(&**file)),
                        ("header", CallExpr::Logical(header)),
                    ];
                    Suggestion::call(call("R8::read_table", &given), &does)
                };
                let of_names = match columns {
                    1 => "the name of the column",
                    _ => "the names of the columns",
                };
                vec![
                    read(
                        false,
                        format!("reads line {first} as a row, and names the {names}"),
                    ),
                    read(true, format!("reads line {first} as {of_names}")),
                ]
            }
            FileState::Missing { file, .. } | FileState::NoDirectory { path: file, .. } => {
                Vec::from_iter(rtemis_r8::file::escaped_path_suggestion(file, s))
            }
            FileState::SecondaryMissing { ending, .. } => vec![Suggestion::words(format!(
                "make the file, or leave {} out of `secondary_files`",
                s.string(ending)
            ))],
            FileState::Changed { .. } => vec![Suggestion::words(
                "read it again to use the contents that it has, or put back those that were read",
            )],
            FileState::Compressed { .. } => vec![Suggestion::words(
                "decompress the file, such as with gunzip, and read the file that it gives",
            )],
            FileState::NotDecompressed { .. } => {
                vec![Suggestion::words("copy or download the file again")]
            }
            FileState::Unreadable { encoding: true, .. } => vec![Suggestion::words(
                "give the encoding of the file, such as encoding = \"latin1\"",
            )],
            FileState::ParquetLeftOut { .. } => vec![Suggestion::words(
                "install a build of R8 with Parquet, or save the table as a CSV file and read that file",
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

/// The record of the message `key` of a table file from the facts that `src` gives and
/// `received`, the host's description of the object at fault, in the
/// syntax `s`, as a host raises it: an argument of a read or a write that does
/// not apply ([`IoRefusal`]), or a file that does not read ([`FileState`]).
/// `call` `"write"` marks a write of [`IoRefusal::FormatUnknown`]; an empty or absent
/// `descriptor` of [`IoRefusal::DescriptorOption`] is the key `r8` of the
/// file; and `encoding`, a flag, a file of [`FileState::Unreadable`] whose
/// text is in another encoding. A key that no host raises this way is
/// [`MessageRefusal::Key`]; a fact that differs from its declaration, and an
/// absent `received` that the message names, is [`MessageRefusal::Fact`].
pub fn from_facts(
    key: &str,
    src: &dyn FactSource,
    received: Option<&Received>,
    s: &dyn Syntax,
) -> Result<Diagnostic, MessageRefusal> {
    let text = |name: &str| src.string(name);
    let received = || {
        received
            .cloned()
            .ok_or_else(|| FactError::new(key, "received", FactProblem::Missing))
    };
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
        _ => {
            let state = match key {
                "file_missing" => FileState::Missing {
                    file: text("file")?,
                    directory: src.flag("directory")?,
                },
                _ => return Err(MessageRefusal::Key(key.to_string())),
            };
            return Ok(Diagnostic::condition(&state, s));
        }
    };
    Ok(Diagnostic::refusal(&refusal, s))
}

#[cfg(test)]
mod tests {
    use super::*;
    use rtemis_r8::problem::Neutral;

    /// `format` names no format of an Excel file, so its refusal does not offer it.
    #[test]
    fn a_long_path_is_described_by_the_name_of_its_file() {
        let of = |p: &str| path(p).text.unwrap();
        assert_eq!(of("study/labs.xlsx"), "study/labs.xlsx");
        let long = format!("{}/labs.xlsx", "study".repeat(9));
        assert_eq!(of(&long), "labs.xlsx");
        assert_eq!(of("/"), "/");
    }

    #[test]
    fn an_excel_file_is_answered_by_a_csv_file() {
        for (file, write, words) in [
            ("labs.xlsx", false, "save the sheet in Excel as a CSV file"),
            ("labs.XLS", true, "write a CSV file"),
        ] {
            let refusal = IoRefusal::FormatUnknown {
                file: file.into(),
                write,
                received: text(file),
            };
            let shown = Diagnostic::refusal(&refusal, &Neutral).render(&Neutral);
            assert!(!shown.contains("format`"), "{shown}");
            assert!(shown.contains(words), "{shown}");
        }
    }

    #[test]
    #[cfg(feature = "parquet")]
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
            "The name of `f.txt` must end in .csv, .tsv, or .parquet. [format_unknown]\n    \
             Expected: a name that ends in .csv, .tsv, or .parquet, .gz after .csv or .tsv, or the argument `format`\n    \
             Received: the text \"f.txt\"\n  \
             Suggestion: give the format, such as format = \"csv\""
        );
        let d = Diagnostic::condition(
            &FileState::Missing {
                file: "f.csv".into(),
                directory: false,
            },
            &Neutral,
        );
        assert_eq!(d.kind, rtemis_r8::diagnostic::Kind::File);
        assert!(rtemis_r8::diagnostic::catalog::record_entry(&d.code).is_some());
    }

    #[test]
    fn a_parquet_file_given_to_a_build_without_parquet_says_what_to_do() {
        let d = Diagnostic::condition(
            &FileState::ParquetLeftOut {
                file: "visits.parquet".into(),
            },
            &Neutral,
        );
        assert_eq!(
            d.render(&Neutral),
            "`visits.parquet` was not read: this installation of R8 was built without support for \
             Parquet files. [file_unreadable]\n  \
             Suggestion: install a build of R8 with Parquet, or save the table as a CSV file and \
             read that file"
        );
        assert_eq!(
            parquet_not_written("visits.parquet", &Neutral).render(&Neutral),
            "`visits.parquet` is not written: this installation of R8 was built without support \
             for Parquet files. [file_not_written]\n  \
             Suggestion: give a path that ends in .csv, or install a build of R8 with Parquet"
        );
    }

    /// Each variant once; the match has no wildcard, so that a variant added
    /// to [`IoRefusal`] or [`FileState`] fails to compile until it is here.
    fn every_record() -> Vec<Diagnostic> {
        let r = || text("x");
        let refusals = vec![
            IoRefusal::NoColumns { received: r() },
            IoRefusal::of_sensitive(vec![("a".into(), false)], 2, r).unwrap(),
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
                argument: "missing_strings".into(),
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
            IoRefusal::CategoricalWithoutInference {
                source: Source::Table,
                limit: "categorical_text_max_levels".into(),
                received: r(),
            },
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
            IoRefusal::OrderOfFile {
                column: "stage".into(),
                orders: Some(["\"I\" < \"II\"".into(), "\"II\" < \"I\"".into()]),
                levels: 2,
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
            Refused::Zone,
        ]
        .map(|why| IoRefusal::Read {
            why,
            sentence: "s".into(),
            received: r(),
        });
        let states = vec![
            FileState::Changed { path: "c".into() },
            FileState::NoDirectory {
                path: "d".into(),
                is_file: false,
            },
            FileState::SecondaryMissing {
                file: "f.bai".into(),
                of: "f".into(),
                ending: ".bai".into(),
            },
            FileState::Missing {
                file: "f".into(),
                directory: false,
            },
            FileState::Unreadable {
                file: "f".into(),
                why: "w".into(),
                encoding: false,
            },
            FileState::ParquetLeftOut { file: "f".into() },
            FileState::NotDecompressed {
                file: "f".into(),
                why: "w".into(),
            },
            FileState::Compressed { file: "f".into() },
            FileState::DelimiterUnclear {
                file: "f".into(),
                splits: vec![
                    (',', vec!["1".into(), "5;2".into()]),
                    (';', vec!["1,5".into(), "2".into()]),
                ],
            },
            FileState::HeaderUnclear {
                file: "f".into(),
                columns: 2,
                lines: vec![(1, "a,5".into()), (2, "b,4".into())],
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
                | IoRefusal::ColumnsSensitive(_)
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
                | IoRefusal::OrderOfFile { .. }
                | IoRefusal::LimitsFactor { .. }
                | IoRefusal::Read { .. } => {}
            }
        }
        for x in &states {
            match x {
                FileState::Missing { .. }
                | FileState::SecondaryMissing { .. }
                | FileState::NoDirectory { .. }
                | FileState::Changed { .. }
                | FileState::Unreadable { .. }
                | FileState::ParquetLeftOut { .. }
                | FileState::Compressed { .. }
                | FileState::NotDecompressed { .. }
                | FileState::DelimiterUnclear { .. }
                | FileState::HeaderUnclear { .. }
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
        out.push(unread_record("`f.csv` does not read", r(), None));
        let unread = ColumnsUnread {
            file: "f.parquet".into(),
            unread: vec![UnreadColumn {
                name: "s".into(),
                form: "lists or records".into(),
                arrow: rtemis_r8::problem::ArrowType::Nested,
            }],
            read: vec!["id".into(), "x".into()],
            is_chosen: false,
        };
        out.push(columns_unread_record(&unread, &Neutral));
        let mut memory = crate::memory::ReadMemory::new(
            rtemis_r8::memory::MemoryLimit::Bytes(10),
            "R8::read_table",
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

    /// The code of every record of this crate is an entry of R8's catalog, of the
    /// record's kind and severity, and every entry of
    /// `catalog::IO_ENTRIES` is the code of a record.
    #[test]
    fn every_code_is_in_the_catalog() {
        let records = every_record();
        for d in &records {
            assert_eq!(
                rtemis_r8::diagnostic::catalog::of_code(&d.code),
                Some((d.kind, d.severity)),
                "`{}`",
                d.code
            );
        }
        for e in rtemis_r8::diagnostic::catalog::IO_ENTRIES {
            assert!(
                records.iter().any(|d| d.code == e.code),
                "`{}` names no record of this crate",
                e.code
            );
        }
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
        let received = text("f.txt");
        fn given(
            key: &str,
            facts: &[(&str, &str)],
            flags: &[&str],
            received: Option<&Received>,
        ) -> Result<Diagnostic, MessageRefusal> {
            from_facts(key, &Given { key, facts, flags }, received, &Neutral)
        }
        let d = given(
            "recode_missing",
            &[("column", "lab"), ("text", "<1")],
            &[],
            Some(&received),
        );
        let r = IoRefusal::RecodeMissing {
            column: "lab".into(),
            text: "<1".into(),
            received: text("f.txt"),
        };
        assert_eq!(d, Ok(Diagnostic::refusal(&r, &Neutral)));
        assert_eq!(
            given("no_record", &[], &[], None),
            Err(MessageRefusal::Key("no_record".into()))
        );
        assert_eq!(
            given("file_missing", &[], &[], None),
            Err(MessageRefusal::Fact(FactError::new(
                "file_missing",
                "file",
                FactProblem::Missing
            )))
        );
        assert_eq!(
            given("no_columns", &[], &[], None),
            Err(MessageRefusal::Fact(FactError::new(
                "no_columns",
                "received",
                FactProblem::Missing
            )))
        );
    }
}

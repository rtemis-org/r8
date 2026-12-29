//! The suggestions of the site of a value's problems: an argument of one of
//! R8's functions or an option, whose facts the host reads where the value is
//! refused, and which the record states after the suggestions that the
//! problems decide ([`super::record()`]).

use crate::diagnostic::Suggestion;
use crate::diagnostic::call::{CallExpr, call, member, reference};
use crate::diagnostic::messages::named_argument;
use crate::ir::{CharacterType, FieldType};
use crate::message::group_digits;
use crate::name::QualifiedName;
use crate::problem::action::HostAction;
use crate::problem::{LISTED, Segment, Syntax, and_list};
use crate::validate::ValueError;

/// A suggestion of the site of a value's problems, with the facts that its
/// words read, which the core words through the host's [`Syntax`]. Its calls
/// refer to the arguments of the failed call ([`reference()`]), for which a
/// host writes the caller's expressions.
#[derive(Debug, Clone, PartialEq)]
pub enum SiteSuggestion {
    /// The option `r8.n_threads`, which sets the default threads of R8's
    /// functions, for a refused `n_threads`.
    ThreadsOption,
    /// The option `option` set to `value`, the first value that its type
    /// allows.
    OptionValue {
        /// The option's name, such as `r8.math`.
        option: String,
        /// The value, a string.
        value: String,
    },
    /// The option `option` unset, which takes its default.
    OptionDefault {
        /// The option's name.
        option: String,
    },
    /// The compression of a file written, given as a logical: `gzip` for
    /// `TRUE`, none for `FALSE`.
    Compression {
        /// Whether the logical given is `TRUE`.
        gzip: bool,
    },
    /// The names of the columns of the table `of` at the positions `index`,
    /// for column names given as positions.
    ColumnNamesAt {
        /// The table's name in the call.
        of: String,
        /// The positions given ([`GivenArgument::positions`]), `None` where
        /// the host read none.
        index: Option<Box<CallExpr>>,
    },
    /// The parameter `parameter`, which names columns, given the names
    /// `names` of the columns at the positions it received.
    ColumnsByName {
        /// The parameter's name.
        parameter: String,
        /// The positions given, from 1.
        at: Vec<usize>,
        /// The names of the columns, in the order of the positions.
        names: Vec<String>,
    },
    /// The parameter `parameter` with a name of a column, for a position past
    /// the last column of the table.
    PositionBeyond {
        /// The parameter's name.
        parameter: String,
        /// The name of the table's first column.
        first: String,
        /// The position, from 1.
        at: usize,
        /// The number of the table's columns.
        columns: usize,
    },
    /// The call of R8's function `function` with a `calc()` in its list of
    /// entries and the key columns by name, for a `calc()` given to `by`.
    ByCalc {
        /// The function's qualified name, such as `R8::summarize`.
        function: String,
    },
    /// `to_raven()` with `rownames_to = column`, which keeps the row names
    /// in the column `column`, for row names that the rule `rownames_both`
    /// refuses.
    RownamesTo {
        /// The column of the row names.
        column: String,
    },
    /// `set()` of the table `of` with its own columns `columns`, which stores
    /// each as its type declares.
    StoreAsDeclared {
        /// The parameter of the failed call that takes the table.
        of: String,
        /// The columns stored in another form.
        columns: Vec<String>,
    },
    /// A report to the author of the package whose compiled code made the
    /// value, with the fault that the author repairs: the Rust type of each of
    /// `fields` gives the host another form in `Field::to_r()` than its
    /// `FieldValue::field_type()` declares.
    ReportToAuthor {
        /// The qualified name of the value's type.
        of: String,
        /// The fields, as a message names them.
        fields: Vec<String>,
    },
    /// The argument `argument`, the texts that stand for a missing value,
    /// given numbers, with the numbers written as texts.
    CodesAsText {
        /// The argument's name.
        argument: String,
        /// The column of the refused entry of a list by column.
        column: Option<String>,
        /// The numbers as texts, at most [`LISTED`].
        codes: Vec<String>,
    },
    /// The parameter `time_zone` left out or given the null, for a missing
    /// value.
    NoTimeZone,
}

impl SiteSuggestion {
    /// `SiteSuggestion -> Suggestion`: the suggestion in the syntax `s`: the
    /// call and its gloss, or the host's code and its gloss, or the action in
    /// words where the host has no code.
    pub fn suggestion(&self, s: &dyn Syntax) -> Suggestion {
        let options = |option: &str, value: CallExpr| call("options", &[(option, value)]);
        match self {
            SiteSuggestion::ThreadsOption => Suggestion::call(
                options("r8.n_threads", CallExpr::Integer(2)),
                "sets the default",
            ),
            SiteSuggestion::OptionValue { option, value } => Suggestion::call(
                options(option, CallExpr::Text(value.clone())),
                "sets the option",
            ),
            SiteSuggestion::OptionDefault { option } => {
                Suggestion::call(options(option, CallExpr::Nothing), "uses the default")
            }
            SiteSuggestion::Compression { gzip } => {
                let (value, gloss) = if *gzip {
                    ("gzip", "compresses the file")
                } else {
                    ("none", "writes the file without one")
                };
                let code = named_argument(s, "compression", &CallExpr::from(value));
                Suggestion::words(format!("{code} {gloss}"))
            }
            SiteSuggestion::ColumnNamesAt { of, index } => host_code(
                s,
                &HostAction::ColumnNamesAt {
                    of: of.clone(),
                    index: index.clone(),
                },
                "gives the names of the columns at these positions",
                "give the names of the columns at these positions",
            ),
            SiteSuggestion::ColumnsByName {
                parameter,
                at,
                names,
            } => {
                let given = match names.as_slice() {
                    [one] => CallExpr::from(one.as_str()),
                    many => CallExpr::from(many),
                };
                let code = named_argument(s, parameter, &given);
                let at: Vec<String> = at.iter().map(|&p| group_digits(p as u64)).collect();
                let named: Vec<String> = names.iter().map(|n| s.name(n)).collect();
                let (at, named) = (and_list(&at), and_list(&named));
                Suggestion::words(if names.len() == 1 {
                    format!("position {at} is the column {named}: {code}")
                } else {
                    format!("positions {at} are the columns {named}: {code}")
                })
            }
            SiteSuggestion::PositionBeyond {
                parameter,
                first,
                at,
                columns,
            } => {
                let noun = if *columns == 1 { "column" } else { "columns" };
                let code = named_argument(s, parameter, &CallExpr::from(first.as_str()));
                Suggestion::words(format!(
                    "name each column, such as {code}, in place of its position: the table has {} {noun}, and none at position {}",
                    group_digits(*columns as u64),
                    group_digits(*at as u64)
                ))
            }
            SiteSuggestion::ByCalc { function } => Suggestion::call(
                call(
                    function,
                    &[
                        ("", reference("x")),
                        ("", call("calcs", &[("n", call("n", &[]))])),
                        ("by", CallExpr::from("ward")),
                    ],
                ),
                "gives the calc() in the list of entries and the key columns by name",
            ),
            SiteSuggestion::RownamesTo { column } => Suggestion::call(
                call(
                    "R8::to_raven",
                    &[
                        ("", reference("x")),
                        ("rownames_to", CallExpr::from(column.as_str())),
                    ],
                ),
                format!("keeps the row names in the column {}", s.name(column)),
            ),
            SiteSuggestion::StoreAsDeclared { of, columns } => {
                let table = || reference(of);
                let own: Vec<(&str, CallExpr)> = columns
                    .iter()
                    .map(|c| (c.as_str(), member(table(), c)))
                    .collect();
                Suggestion::call(
                    call("R8::set", &[("x", table()), ("values", call("list", &own))]),
                    if own.len() == 1 {
                        "stores it as its type declares"
                    } else {
                        "stores them as their types declare"
                    },
                )
            }
            SiteSuggestion::ReportToAuthor { of, fields } => {
                let named: Vec<String> = fields.iter().map(|f| format!("`{f}`")).collect();
                Suggestion::words(format!(
                    "report this error to the author of the package: in its Rust code, `to_r()` of {} of `{of}` gives another form than `field_type()` declares",
                    crate::problem::and_list(&named)
                ))
            }
            SiteSuggestion::CodesAsText {
                argument,
                column,
                codes,
            } => {
                let codes = match codes.as_slice() {
                    [one] => CallExpr::from(one.as_str()),
                    many => CallExpr::from(many),
                };
                let given = match column {
                    Some(c) => call("list", &[(c.as_str(), codes)]),
                    None => codes,
                };
                let code = named_argument(s, argument, &given);
                Suggestion::words(format!("write the codes as text: {code}"))
            }
            SiteSuggestion::NoTimeZone => {
                let code = named_argument(s, "time_zone", &CallExpr::Nothing);
                Suggestion::words(format!(
                    "leave `time_zone` out, or give {code}, to read the date-times without an offset as civil date-times"
                ))
            }
        }
    }

    /// `SiteSuggestion -> String`: the suggestion's line in the syntax `s`
    /// ([`Suggestion::text()`]).
    pub fn text(&self, s: &dyn Syntax) -> String {
        self.suggestion(s).text(s)
    }
}

/// The facts of a refused argument that the suggestions of its site read,
/// which a host reads from the value given after the refusal, so that a
/// value that passes costs nothing.
#[derive(Debug, Clone, Default, PartialEq)]
pub struct GivenArgument {
    /// The value as a logical of one element, `None` for another value or a
    /// missing element.
    pub flag: Option<bool>,
    /// Whether the value is a vector of numbers without a class.
    pub numbers: bool,
    /// The elements of a vector of numbers without a class, an integer as
    /// [`CallExpr::Integer`] and a double as [`CallExpr::Double`], one element
    /// alone and two or more in a [`CallExpr::Vector`]; `None` where an
    /// element is missing or there are more than
    /// [`GivenArgument::MOST_POSITIONS`].
    pub positions: Option<CallExpr>,
    /// For a list by column, the column of the first entry that is a vector of
    /// numbers, whose elements `positions` holds.
    pub column: Option<String>,
}

impl GivenArgument {
    /// The most elements of a vector of numbers that a host reads into
    /// [`GivenArgument::positions`].
    pub const MOST_POSITIONS: usize = 10_000;
}

/// The most positions for which [`columns_at()`] suggests the names of the
/// columns.
const MOST_COLUMNS_AT: usize = 8;

/// `(key, argument, type, given, of) -> suggestions`: the suggestions of the
/// site of the argument `argument` of R8's argument key `key`
/// ([`crate::arguments::field_type()`], `""` for a declared type) whose type
/// `ty` refuses the value `given`. For an option, named `r8.*`, the call that
/// sets it to the first value of its type or, for the key `threads`, to its
/// default; for the key `threads`, the option of the default threads; for
/// `compression`, the string of a logical given; for `column_names` given as numbers, the names of the
/// columns of `of` (`x` where it is `None`) at those positions; and for
/// `missing_codes` and `texts_by_column` given as numbers, their texts.
pub fn argument_suggestions(
    key: &str,
    argument: &str,
    ty: &FieldType,
    given: &GivenArgument,
    of: Option<&str>,
) -> Vec<SiteSuggestion> {
    if argument.starts_with("r8.") {
        return match ty {
            FieldType::Character(CharacterType {
                values: Some(v), ..
            }) if !v.is_empty() => vec![SiteSuggestion::OptionValue {
                option: argument.to_string(),
                value: v[0].to_string(),
            }],
            _ if key == "threads" => vec![SiteSuggestion::OptionDefault {
                option: argument.to_string(),
            }],
            _ => Vec::new(),
        };
    }
    match key {
        "threads" => vec![SiteSuggestion::ThreadsOption],
        "compression" => given
            .flag
            .map(|gzip| SiteSuggestion::Compression { gzip })
            .into_iter()
            .collect(),
        "column_names" if given.numbers => vec![SiteSuggestion::ColumnNamesAt {
            of: of.unwrap_or("x").to_string(),
            index: given.positions.clone().map(Box::new),
        }],
        "missing_codes" | "texts_by_column" => codes_of(given)
            .map(|codes| SiteSuggestion::CodesAsText {
                argument: argument.to_string(),
                column: given.column.clone(),
                codes,
            })
            .into_iter()
            .collect(),
        _ => Vec::new(),
    }
}

/// `given -> texts`: the finite numbers of `given` as a file writes them,
/// without an exponent; `None` for none, for more than [`LISTED`], and for
/// another value.
fn codes_of(given: &GivenArgument) -> Option<Vec<String>> {
    let numbers = match given.positions.as_ref()? {
        CallExpr::Vector(v) => v.as_slice(),
        one => std::slice::from_ref(one),
    };
    let text = |x: &CallExpr| match x {
        CallExpr::Integer(i) => Some(i.to_string()),
        CallExpr::Double(v) if v.is_finite() => Some(v.to_string()),
        _ => None,
    };
    (1..=LISTED)
        .contains(&numbers.len())
        .then(|| numbers.iter().map(text).collect())?
}

/// `(function, errors, by_calc, codes) -> suggestions`: the suggestions of a call of
/// the typed function `function` whose arguments `errors` refuse, for a
/// function of R8's own, of the namespace `R8`: the option of the default
/// threads where a problem is of `n_threads`; the call with the
/// `calc()` in its list of entries where a problem is of `by` and `by`
/// received a `calc()` (`by_calc`); the texts of the numbers `codes` given to
/// `missing_strings`; and the null for a missing `time_zone`.
pub fn call_suggestions(
    function: &QualifiedName,
    errors: &[ValueError],
    by_calc: bool,
    codes: &GivenArgument,
) -> Vec<SiteSuggestion> {
    if function.namespace.as_str() != "R8" {
        return Vec::new();
    }
    let of = |name: &str| {
        errors
            .iter()
            .any(|e| matches!(e.segments.first(), Some(Segment::Field(n)) if n == name))
    };
    let mut out = Vec::new();
    if of("n_threads") {
        out.push(SiteSuggestion::ThreadsOption);
    }
    if by_calc && of("by") {
        out.push(SiteSuggestion::ByCalc {
            function: function.to_string(),
        });
    }
    if of("missing_strings")
        && let Some(codes) = codes_of(codes)
    {
        out.push(SiteSuggestion::CodesAsText {
            argument: "missing_strings".into(),
            column: None,
            codes,
        });
    }
    let missing = |e: &ValueError| {
        matches!(e.segments.as_slice(), [Segment::Field(n)] if n == "time_zone")
            && e.code == "na_value"
    };
    if errors.iter().any(missing) {
        out.push(SiteSuggestion::NoTimeZone);
    }
    out
}

/// `(parameter, positions, name_at) -> suggestion`: the names of the columns
/// at the positions `positions` ([`GivenArgument::positions`]) given to the
/// parameter `parameter`, which names the columns of a table, where there
/// are from one to eight positions, each a whole number from 1 whose column
/// `name_at` gives (`name_at(1)` is the first column's name); the number of
/// columns, `columns`, where a position is past the last; `None` otherwise.
pub fn columns_at(
    parameter: &str,
    positions: &CallExpr,
    columns: usize,
    name_at: &dyn Fn(usize) -> Option<String>,
) -> Option<SiteSuggestion> {
    let items = match positions {
        CallExpr::Vector(items) => items.as_slice(),
        one => std::slice::from_ref(one),
    };
    if !(1..=MOST_COLUMNS_AT).contains(&items.len()) {
        return None;
    }
    let at = items
        .iter()
        .map(|p| match p {
            CallExpr::Integer(i) if *i >= 1 => usize::try_from(*i).ok(),
            CallExpr::Double(d) if d.fract() == 0.0 && *d >= 1.0 && *d <= u32::MAX as f64 => {
                Some(*d as usize)
            }
            _ => None,
        })
        .collect::<Option<Vec<usize>>>()?;
    if let Some(&at) = at.iter().find(|&&p| p > columns) {
        return Some(SiteSuggestion::PositionBeyond {
            parameter: parameter.to_string(),
            first: name_at(1)?,
            at,
            columns,
        });
    }
    let names = at.iter().map(|&p| name_at(p)).collect::<Option<_>>()?;
    Some(SiteSuggestion::ColumnsByName {
        parameter: parameter.to_string(),
        at,
        names,
    })
}

/// `(function, errors, rownames_to) -> suggestions`: the suggestions of the
/// rules over the arguments of `function` that `errors` break: for
/// `rownames_both` of `R8::to_raven`, the call that keeps the row names in
/// the column `rownames_to`, the string given to it.
pub fn rule_suggestions(
    function: &str,
    errors: &[ValueError],
    rownames_to: Option<&str>,
) -> Vec<SiteSuggestion> {
    errors
        .iter()
        .filter(|e| {
            function == "R8::to_raven"
                && e.rule
                    .as_ref()
                    .is_some_and(|id| id.as_str() == "rownames_both")
        })
        .filter_map(|_| rownames_to)
        .map(|column| SiteSuggestion::RownamesTo {
            column: column.to_string(),
        })
        .collect()
}

/// The suggestion of the action `a`, whose code the host alone has: the
/// host's code followed by `gloss`, or `words` alone where the host has no
/// code.
fn host_code(s: &dyn Syntax, a: &HostAction, gloss: &str, words: &str) -> Suggestion {
    match s.action(a) {
        Some(code) => Suggestion::words(format!("{code} {gloss}")),
        None => Suggestion::words(words),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::problem::{Neutral, RSyntax};

    /// Each suggestion's line in R, as R8's functions state it.
    #[test]
    fn each_suggestion_of_a_site_is_worded_in_r() {
        let cases = [
            (
                SiteSuggestion::ThreadsOption,
                "options(r8.n_threads = 2L) sets the default",
            ),
            (
                SiteSuggestion::OptionValue {
                    option: "r8.math".into(),
                    value: "platform".into(),
                },
                "options(r8.math = \"platform\") sets the option",
            ),
            (
                SiteSuggestion::OptionDefault {
                    option: "r8.n_threads".into(),
                },
                "options(r8.n_threads = NULL) uses the default",
            ),
            (
                SiteSuggestion::Compression { gzip: true },
                "compression = \"gzip\" compresses the file",
            ),
            (
                SiteSuggestion::Compression { gzip: false },
                "compression = \"none\" writes the file without one",
            ),
            (
                SiteSuggestion::ColumnNamesAt {
                    of: "d".into(),
                    index: Some(Box::new(CallExpr::Vector(vec![
                        CallExpr::Integer(1),
                        CallExpr::Integer(2),
                    ]))),
                },
                "names(d)[1:2] gives the names of the columns at these positions",
            ),
            (
                SiteSuggestion::ColumnNamesAt {
                    of: "x".into(),
                    index: None,
                },
                "names(x)[i] gives the names of the columns at these positions",
            ),
            (
                SiteSuggestion::ReportToAuthor {
                    of: "pkgr::Score".into(),
                    fields: vec!["points".into(), "grade".into()],
                },
                "report this error to the author of the package: in its Rust code, `to_r()` of `points` and `grade` of `pkgr::Score` gives another form than `field_type()` declares",
            ),
            (
                SiteSuggestion::StoreAsDeclared {
                    of: "d".into(),
                    columns: vec!["w".into()],
                },
                "r8set(d, values = list(w = d$w)) stores it as its type declares",
            ),
            (
                SiteSuggestion::StoreAsDeclared {
                    of: "d".into(),
                    columns: vec!["w".into(), "a b".into()],
                },
                "r8set(d, values = list(w = d$w, `a b` = d$`a b`)) stores them as their types declare",
            ),
            (
                SiteSuggestion::ColumnsByName {
                    parameter: "columns".into(),
                    at: vec![2, 3],
                    names: vec!["a".into(), "b c".into()],
                },
                "positions 2 and 3 are the columns `a` and ``b c``: columns = c(\"a\", \"b c\")",
            ),
            (
                SiteSuggestion::ColumnsByName {
                    parameter: "columns".into(),
                    at: vec![3],
                    names: vec!["a".into()],
                },
                "position 3 is the column `a`: columns = \"a\"",
            ),
            (
                SiteSuggestion::PositionBeyond {
                    parameter: "columns".into(),
                    first: "id".into(),
                    at: 1200,
                    columns: 4,
                },
                "name each column, such as columns = \"id\", in place of its position: the table has 4 columns, and none at position 1,200",
            ),
            (
                SiteSuggestion::ByCalc {
                    function: "R8::summarize".into(),
                },
                "r8summarize(x, calcs(n = n()), by = \"ward\") gives the calc() in the list of entries and the key columns by name",
            ),
            (
                SiteSuggestion::RownamesTo {
                    column: "id".into(),
                },
                "r8to_raven(x, rownames_to = \"id\") keeps the row names in the column `id`",
            ),
        ];
        for (suggestion, line) in cases {
            assert_eq!(suggestion.text(&RSyntax), line, "{suggestion:?}");
        }
    }

    /// A host without code of an action states the action in words.
    #[test]
    fn a_host_without_the_code_states_the_action_in_words() {
        assert_eq!(
            SiteSuggestion::ColumnNamesAt {
                of: "x".into(),
                index: None
            }
            .text(&Neutral),
            "give the names of the columns at these positions"
        );
    }

    fn of(field: &str) -> ValueError {
        ValueError {
            segments: vec![Segment::Field(field.into())],
            ..ValueError::default()
        }
    }

    fn numbers(items: &[CallExpr]) -> GivenArgument {
        GivenArgument {
            numbers: true,
            positions: Some(match items {
                [one] => one.clone(),
                _ => CallExpr::Vector(items.to_vec()),
            }),
            ..GivenArgument::default()
        }
    }

    /// An argument's site suggests by its key and its value given: an option
    /// its first value or its default, `compression` the string of a
    /// logical, and `column_names` the names at the numbers given.
    #[test]
    fn an_argument_suggests_by_its_key_and_its_value() {
        let text = FieldType::Character(CharacterType {
            values: Some(vec!["platform".into(), "exact".into()].into()),
            ..CharacterType::default()
        });
        let int = FieldType::Integer(crate::ir::IntegerType::default());
        let none = GivenArgument::default();
        let lines = |key: &str, arg: &str, ty: &FieldType, g: &GivenArgument| -> Vec<String> {
            argument_suggestions(key, arg, ty, g, None)
                .iter()
                .map(|x| x.text(&RSyntax))
                .collect()
        };
        assert_eq!(
            lines("", "r8.math", &text, &none),
            ["options(r8.math = \"platform\") sets the option"]
        );
        assert_eq!(
            lines("threads", "r8.n_threads", &int, &none),
            ["options(r8.n_threads = NULL) uses the default"]
        );
        assert!(lines("flag", "r8.verbose", &int, &none).is_empty());
        assert_eq!(
            lines("threads", "n_threads", &int, &none),
            ["options(r8.n_threads = 2L) sets the default"]
        );
        let flag = |b| GivenArgument {
            flag: Some(b),
            ..GivenArgument::default()
        };
        assert_eq!(
            lines("compression", "compression", &int, &flag(false)),
            ["compression = \"none\" writes the file without one"]
        );
        assert!(lines("compression", "compression", &int, &none).is_empty());
        assert!(lines("column_names", "columns", &int, &none).is_empty());
        let mut codes = numbers(&[CallExpr::Double(-99.0), CallExpr::Double(100_000.0)]);
        assert_eq!(
            lines("missing_codes", "missing_strings", &int, &codes),
            [r#"write the codes as text: missing_strings = c("-99", "100000")"#]
        );
        assert!(lines("texts_by_column", "missing_strings_in", &int, &none).is_empty());
        codes.positions = Some(CallExpr::Integer(-99));
        codes.column = Some("age".into());
        assert_eq!(
            lines("texts_by_column", "missing_strings_in", &int, &codes),
            [r#"write the codes as text: missing_strings_in = list(age = "-99")"#]
        );
        let at = |items: &[CallExpr]| {
            argument_suggestions("column_names", "columns", &int, &numbers(items), Some("v"))
                .iter()
                .map(|x| x.text(&RSyntax))
                .collect::<Vec<_>>()
        };
        let i = CallExpr::Integer;
        let d = CallExpr::Double;
        let gloss = " gives the names of the columns at these positions";
        assert_eq!(at(&[i(5), i(6)]), [format!("names(v)[5:6]{gloss}")]);
        assert_eq!(at(&[d(1.0), d(3.0)]), [format!("names(v)[c(1, 3)]{gloss}")]);
        assert_eq!(at(&[i(4), i(2)]), [format!("names(v)[c(4L, 2L)]{gloss}")]);
        assert_eq!(at(&[d(2.0)]), [format!("names(v)[2]{gloss}")]);
        let many: Vec<CallExpr> = (0..12).map(|k| i(k * 3)).collect();
        assert_eq!(at(&many), [format!("names(v)[i]{gloss}")]);
        let missing = GivenArgument {
            numbers: true,
            ..GivenArgument::default()
        };
        assert_eq!(
            argument_suggestions("column_names", "columns", &int, &missing, None)[0].text(&RSyntax),
            format!("names(x)[i]{gloss}")
        );
    }

    /// A call of R8's own function suggests the option of the threads, the call
    /// of a `calc()` given to `by`, and the texts of numbers given to
    /// `missing_strings`; a function of another namespace gets none.
    #[test]
    fn a_call_of_r8s_own_function_suggests_by_its_parameters() {
        let q = |s: &str| QualifiedName::parse(s).unwrap();
        let errors = [of("n_threads"), of("by")];
        let none = GivenArgument::default();
        assert_eq!(
            call_suggestions(&q("R8::summarize"), &errors, true, &none),
            [
                SiteSuggestion::ThreadsOption,
                SiteSuggestion::ByCalc {
                    function: "R8::summarize".into()
                }
            ]
        );
        assert_eq!(
            call_suggestions(&q("R8::summarize"), &errors[1..], false, &none),
            []
        );
        assert_eq!(
            call_suggestions(&q("pk::summarize"), &errors, true, &none),
            []
        );
        let numbers = GivenArgument {
            positions: Some(CallExpr::Double(-99.0)),
            ..GivenArgument::default()
        };
        let errors = [of("missing_strings")];
        let found = call_suggestions(&q("R8::set_types"), &errors, false, &numbers);
        assert_eq!(
            found[0].text(&RSyntax),
            r#"write the codes as text: missing_strings = "-99""#
        );
        let missing = ValueError {
            code: "na_value",
            ..of("time_zone")
        };
        let found = call_suggestions(&q("R8::set_types"), &[missing], false, &none);
        assert_eq!(
            found[0].text(&RSyntax),
            "leave `time_zone` out, or give time_zone = NULL, to read the date-times without an offset as civil date-times"
        );
        assert_eq!(
            call_suggestions(&q("R8::set_types"), &[of("time_zone")], false, &none),
            []
        );
    }

    /// The names of the columns at from one to eight whole positions within
    /// the table, and none for another value.
    #[test]
    fn the_names_at_whole_positions_within_the_table() {
        let names = ["a", "b", "c"];
        let name_at = |p: usize| names.get(p - 1).map(|n| n.to_string());
        let i = CallExpr::Integer;
        let by_name = |p: &CallExpr| columns_at("columns", p, names.len(), &name_at);
        assert_eq!(
            by_name(&CallExpr::Vector(vec![i(3), CallExpr::Double(1.0)])),
            Some(SiteSuggestion::ColumnsByName {
                parameter: "columns".into(),
                at: vec![3, 1],
                names: vec!["c".into(), "a".into()],
            })
        );
        assert_eq!(by_name(&CallExpr::Double(1.5)), None);
        assert_eq!(by_name(&i(0)), None);
        assert_eq!(
            by_name(&i(4)),
            Some(SiteSuggestion::PositionBeyond {
                parameter: "columns".into(),
                first: "a".into(),
                at: 4,
                columns: 3
            })
        );
        assert_eq!(by_name(&CallExpr::Vector(vec![i(1); 9])), None);
        assert_eq!(by_name(&CallExpr::Vector(vec![])), None);
    }

    /// `rownames_both` of `R8::to_raven` suggests the call that keeps the row
    /// names in the column given to `rownames_to`.
    #[test]
    fn a_rule_over_the_arguments_suggests_its_call() {
        let both = ValueError {
            rule: Some(crate::name::Name::new("rownames_both").unwrap()),
            ..ValueError::default()
        };
        assert_eq!(
            rule_suggestions("R8::to_raven", std::slice::from_ref(&both), Some("id")),
            [SiteSuggestion::RownamesTo {
                column: "id".into()
            }]
        );
        assert_eq!(
            rule_suggestions("R8::to_raven", std::slice::from_ref(&both), None),
            []
        );
        assert_eq!(rule_suggestions("R8::other", &[both], Some("id")), []);
    }
}

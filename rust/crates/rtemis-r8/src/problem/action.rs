//! The actions that a message suggests whose code a host alone has: each
//! action typed with its facts ([`HostAction`]), the host's code of it
//! ([`super::Syntax::action()`]), and its words ([`HostAction::text()`]).
//! spec: R8/cleanup#typed-messages

use super::{ArrowType, Segment, Syntax};
use crate::access::HostAttribute;

/// An action that a message suggests whose code a host alone has, with the
/// facts that its code and its words read. Each host writes its code through
/// [`Syntax::action()`], whose match over the variants is exhaustive, and
/// [`HostAction::text()`] words it, joined to the code where the host has
/// some. spec: R8/cleanup#typed-messages
#[derive(Debug, Clone, PartialEq)]
pub enum HostAction {
    /// Give the atomic vector at `path`, of a length other than one, given
    /// for a semi-structured value, as the host's list of its items, which
    /// R8 reads as an array, or as a map where the items have names:
    /// `as.list()` in R. An empty path is the value itself.
    /// spec: R8/class-system#free-form-values
    VectorAsList {
        /// The path of the vector in the value.
        path: Vec<Segment>,
    },
    /// Give the integer at `path`, beyond R8's integers in a value of
    /// `type_semi_structured()`, as a double of the same value, which R8 reads
    /// as a number: `as.double()` in R. An empty path is the value itself.
    /// spec: R8/class-system#free-form-values
    IntegerAsDouble {
        /// The path of the integer in the value.
        path: Vec<Segment>,
    },
    /// Map a function over the tables of the groups of `x` by the column
    /// named `key`, for a typed function that returns more than one value of
    /// a column: `r8map(split(x, x[[key]]), f)` in R.
    /// spec: R8/raven#summaries
    MapOverGroups,
    /// Remove the attributes and the bits `found` from the value `x`, in
    /// place: in R, `unname(x)` for names, `rownames(x) <- NULL` for row
    /// names, `dimnames(x) <- NULL` for a `dgCMatrix`'s `Dimnames`,
    /// `names(dimnames(x)) <- NULL` for the names of a matrix's `dimnames`,
    /// `attr(x, "label") <- NULL` or `attributes(x)[c("a", "b")] <- NULL` for
    /// the others, and `x <- asS3(x)` for the S4 bit.
    /// spec: R8/class-system#values-in-r
    RemoveAttributes {
        /// The attributes and the bits.
        found: Vec<HostAttribute>,
    },
    /// Read the Parquet file `file` through Arrow without the columns
    /// `left_out`, each named with its Arrow type, then set the types of the
    /// columns read with R8.io's `r8set_types()`: the suggestion of R8.io's
    /// refusal of a file with columns that R8 does not read. `left_out` holds
    /// the columns whose Arrow type has no R8 kind ([`ArrowType::has_kind()`]);
    /// where it is empty, the code reads every column. spec: R8/io#parquet
    ParquetReadExcept {
        /// The file, as the call gives it.
        file: String,
        /// The columns left out, with their Arrow types.
        left_out: Vec<(String, ArrowType)>,
    },
    /// Give a factor's labels in place of the factor: `as.character()` in R.
    /// spec: R8/class-system#validation
    FactorLabels,
    /// Remove the order of an ordered factor, keeping its levels:
    /// `factor(x, ordered = FALSE)` in R. spec: R8/class-system#validation
    Unorder,
    /// Order the levels of an unordered factor as they stand:
    /// `as.ordered()` in R. spec: R8/class-system#validation
    Order,
    /// Keep the columns of a data frame of another class as a plain data
    /// frame: `as.data.frame(x)` in R. spec: R8/class-system#validation
    PlainDataFrame,
    /// Make a factor with the declared levels `levels`, in their order, or,
    /// where `levels` is `None`, of the levels that the caller states:
    /// `factor(x, levels = c("a", "b"))` and `factor(x, levels = )` in R.
    /// spec: R8/class-system#validation
    FactorOfLevels {
        /// The declared levels, in their order.
        levels: Option<Vec<super::Lit>>,
    },
    /// Give the missing value of a date or a date-time for each of its
    /// NaN: `x[is.nan(x)] <- NA` in R. spec: R8/class-system#values-in-r
    NanToNa,
    /// Give date-times in several zones one zone, as one vector:
    /// `.POSIXct(unlist(x), tz = attr(x[[1]], "tzone"))` in R.
    /// spec: R8/class-system#values-in-r
    OneZone,
    /// Round date-times to the nearest microsecond, half to even:
    /// `.POSIXct(round(unclass(x) * 1e6) / 1e6, tz = attr(x, "tzone"))` in
    /// R. spec: R8/class-system#validation
    RoundMicroseconds,
    /// Index the columns of the table `x` by their names `names`, as strings:
    /// `x[c("a", "b")]` in R, or `x[, c("a", "b")]` where `matrix` holds, R's
    /// list-style and matrix-style indexing (`` ?`[.data.frame` ``).
    /// spec: R8/raven#operations
    IndexByNames {
        /// The names of the columns.
        names: Vec<String>,
        /// Whether the index is the second of two, `x[, j]`.
        matrix: bool,
    },
    /// Replace a value's fields by their names: `x[c("a", "b")] <- list(v,
    /// w)` in R. spec: R8/cleanup#typed-messages
    FieldsByName,
    /// Give the names of the columns of the table `of` at the positions
    /// `index`, or at positions to fill where `index` is `None` or its text
    /// takes more than 40 characters: `names(x)[1:2]` in R.
    /// spec: R8/cleanup#typed-messages
    ColumnNamesAt {
        /// The table's name in the call.
        of: String,
        /// The positions, a number or a vector of numbers.
        index: Option<Box<crate::diagnostic::call::CallExpr>>,
    },
}

impl HostAction {
    /// The action in the syntax `s`: its words, which begin in lowercase with
    /// an imperative verb and end without a period, joined to the host's code
    /// where `s` has some ([`Syntax::action()`]).
    pub fn text(&self, s: &dyn Syntax) -> String {
        let code = s.action(self);
        match self {
            HostAction::VectorAsList { path } => {
                let subject = crate::diagnostic::problems::host_path(path, s)
                    .unwrap_or_else(|| "the value".to_string());
                let words = format!("give {subject} as a list of its items");
                match code {
                    Some(c) => format!("{words}, with `{c}`"),
                    None => words,
                }
            }
            HostAction::IntegerAsDouble { path } => {
                let subject = crate::diagnostic::problems::host_path(path, s)
                    .unwrap_or_else(|| "the value".to_string());
                let words = format!("give {subject} as a double");
                match code {
                    Some(c) => format!("{words}, with `{c}`"),
                    None => words,
                }
            }
            HostAction::MapOverGroups => match code {
                Some(c) => format!(
                    "map over the tables of the groups, as {c}, with `key` the name of the column of the groups"
                ),
                None => {
                    "map over the tables of the groups, with a function of one table".to_string()
                }
            },
            HostAction::RemoveAttributes { found } => {
                let words = format!("remove {}", super::attributes_phrase(found, s));
                match code {
                    Some(c) => format!("{words} with {c}"),
                    None => words,
                }
            }
            HostAction::ParquetReadExcept { .. } => {
                let words = "read through Arrow the columns whose Arrow type has an R8 kind, then set their types";
                match code {
                    Some(c) => format!("{words}: {c}"),
                    None => words.to_string(),
                }
            }
            HostAction::OneZone => {
                let words = "give the date-times one zone, as one vector";
                match code {
                    Some(c) => format!("{words}: `{c}`"),
                    None => words.to_string(),
                }
            }
            HostAction::FactorLabels => self.with_code("give the factor's labels", code),
            HostAction::Unorder => self.with_code("remove the order", code),
            HostAction::Order => self.with_code("order the levels as they stand", code),
            HostAction::PlainDataFrame => {
                self.with_code("keep the columns as a plain data frame", code)
            }
            HostAction::FactorOfLevels { levels: Some(_) } => {
                self.with_code(HostAction::DECLARED_LEVELS, code)
            }
            HostAction::FactorOfLevels { levels: None } => {
                self.with_code("make a factor of its levels in their order", code)
            }
            HostAction::NanToNa => self.with_code("give a missing value for NaN", code),
            HostAction::RoundMicroseconds => {
                self.with_code("round to the nearest microsecond", code)
            }
            HostAction::IndexByNames { .. } => {
                self.with_code("index the columns by their names", code)
            }
            HostAction::FieldsByName => self.with_code("replace fields by name", code),
            HostAction::ColumnNamesAt { .. } => {
                self.with_code("give the names of the columns at these positions", code)
            }
        }
    }

    /// The words of the action that gives a factor the declared levels, which
    /// [`HostAction::FactorOfLevels`] joins to its code and a suggestion
    /// states alone where the problem lists a part of the levels.
    pub const DECLARED_LEVELS: &'static str = "give the factor the declared levels";

    /// The words `words` of the action joined to the host's code `code`, after
    /// `with`, in the host's words of the action ([`HostAction::host_words()`]);
    /// `words` alone where the host has no code.
    fn with_code(&self, words: &str, code: Option<String>) -> String {
        match code {
            Some(c) => format!("{} with `{c}`", self.host_words(words)),
            None => words.to_string(),
        }
    }

    /// The words of the action where the host's code follows them, which
    /// name the host's own value where the code reads it: `NA` for the
    /// missing value that `x[is.nan(x)] <- NA` gives.
    fn host_words<'a>(&self, words: &'a str) -> &'a str {
        match self {
            HostAction::NanToNa => "give NA for NaN",
            _ => words,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::problem::{Neutral, r::RSyntax};

    /// The number of the variants of [`HostAction`], which [`variant()`]
    /// numbers.
    const VARIANTS: usize = 16;

    /// The number of the variant of `a`: a new variant fails to compile here,
    /// and its number then needs a sample in [`samples()`].
    fn variant(a: &HostAction) -> usize {
        match a {
            HostAction::VectorAsList { .. } => 0,
            HostAction::MapOverGroups => 1,
            HostAction::RemoveAttributes { .. } => 2,
            HostAction::ParquetReadExcept { .. } => 3,
            HostAction::FactorLabels => 4,
            HostAction::Unorder => 5,
            HostAction::Order => 6,
            HostAction::PlainDataFrame => 7,
            HostAction::FactorOfLevels { .. } => 8,
            HostAction::NanToNa => 9,
            HostAction::OneZone => 10,
            HostAction::RoundMicroseconds => 11,
            HostAction::IntegerAsDouble { .. } => 12,
            HostAction::IndexByNames { .. } => 13,
            HostAction::FieldsByName => 14,
            HostAction::ColumnNamesAt { .. } => 15,
        }
    }

    /// One action of each variant.
    fn samples() -> Vec<HostAction> {
        vec![
            HostAction::VectorAsList {
                path: vec![Segment::Field("j".into())],
            },
            HostAction::MapOverGroups,
            HostAction::RemoveAttributes {
                found: vec![HostAttribute::new("label")],
            },
            HostAction::ParquetReadExcept {
                file: "f.parquet".into(),
                left_out: vec![("s".into(), ArrowType::Nested)],
            },
            HostAction::FactorLabels,
            HostAction::Unorder,
            HostAction::Order,
            HostAction::PlainDataFrame,
            HostAction::FactorOfLevels {
                levels: Some(vec![
                    crate::problem::Lit::Str("lo".into()),
                    crate::problem::Lit::Str("hi".into()),
                ]),
            },
            HostAction::FactorOfLevels { levels: None },
            HostAction::NanToNa,
            HostAction::OneZone,
            HostAction::RoundMicroseconds,
            HostAction::IntegerAsDouble {
                path: vec![Segment::Field("k".into())],
            },
            HostAction::IndexByNames {
                names: vec!["a".into(), "b".into()],
                matrix: true,
            },
            HostAction::FieldsByName,
            HostAction::ColumnNamesAt {
                of: "x".into(),
                index: Some(Box::new(crate::diagnostic::call::CallExpr::Vector(vec![
                    crate::diagnostic::call::CallExpr::Integer(2),
                    crate::diagnostic::call::CallExpr::Integer(3),
                ]))),
            },
        ]
    }

    /// The host-neutral syntax words every action, without code, and R joins
    /// R's code to the words, each beginning in lowercase and ending without
    /// a period, as a suggestion does.
    #[test]
    fn the_neutral_syntax_words_every_action_and_r_adds_its_code() {
        let all = samples();
        let mut numbers: Vec<usize> = all.iter().map(variant).collect();
        numbers.sort_unstable();
        numbers.dedup();
        assert_eq!(numbers, (0..VARIANTS).collect::<Vec<_>>());
        for a in &all {
            assert_eq!(Neutral.action(a), None, "{a:?}");
            let code = RSyntax.action(a).unwrap_or_else(|| panic!("{a:?}"));
            for (t, s) in [(a.text(&Neutral), "neutral"), (a.text(&RSyntax), "R")] {
                assert!(
                    t.starts_with(|c: char| c.is_ascii_lowercase()) && !t.ends_with(['.', ';']),
                    "{s}: {t:?}"
                );
            }
            assert!(a.text(&RSyntax).contains(&code), "{a:?}");
        }
    }

    /// The suggestion of a map over the tables of the groups writes R's call
    /// in R and words alone in the host-neutral syntax.
    #[test]
    fn the_map_over_the_groups_is_the_host_s_call_or_words() {
        assert_eq!(
            HostAction::MapOverGroups.text(&RSyntax),
            "map over the tables of the groups, as r8map(split(x, x[[key]]), f), with `key` the name of the column of the groups"
        );
        assert_eq!(
            HostAction::MapOverGroups.text(&Neutral),
            "map over the tables of the groups, with a function of one table"
        );
    }
}

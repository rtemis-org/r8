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
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::problem::{Neutral, r::RSyntax};

    /// The number of the variants of [`HostAction`], which [`variant()`]
    /// numbers.
    const VARIANTS: usize = 4;

    /// The number of the variant of `a`: a new variant fails to compile here,
    /// and its number then needs a sample in [`samples()`].
    fn variant(a: &HostAction) -> usize {
        match a {
            HostAction::VectorAsList { .. } => 0,
            HostAction::MapOverGroups => 1,
            HostAction::RemoveAttributes { .. } => 2,
            HostAction::ParquetReadExcept { .. } => 3,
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

//! The arguments that state how the cells of a table read, decided once for
//! every host: how a column that no type declares reads, the names of columns
//! that an argument gives, and the values of `recode_in`.
//!
//! spec: R8/io#the-crate

use std::collections::HashSet;

use rtemis_r8::diagnostic::Refusal;
use rtemis_r8::diagnostic::facts::UnknownColumn;
use rtemis_r8::diagnostic::relations::{ColumnOf, Relation};

use crate::read::{Categoricals, Kind, Refused, Scalar, text_column_name};
use crate::records::{IoRefusal, text};

/// How the columns that no type declares read: the argument `infer_types`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum InferTypes {
    /// As text.
    None,
    /// As the kind that every cell has ([`Kind::Infer`]).
    Strict,
    /// As the kind that samples of the cells decide ([`Kind::Smart`]).
    Smart,
}

impl InferTypes {
    /// Every value.
    pub const ALL: [InferTypes; 3] = [InferTypes::None, InferTypes::Strict, InferTypes::Smart];

    /// The value's name, as the argument takes it.
    pub fn name(self) -> &'static str {
        match self {
            InferTypes::None => "none",
            InferTypes::Strict => "strict",
            InferTypes::Smart => "smart",
        }
    }

    /// The value of the name `name`.
    pub fn from_name(name: &str) -> Option<InferTypes> {
        InferTypes::ALL.into_iter().find(|i| i.name() == name)
    }

    /// The kind of a column that no type declares. Categorical columns are
    /// inferred, so that `categoricals` with [`InferTypes::None`] is refused
    /// (`categorical_without_inference`).
    pub fn kind(self, categoricals: Categoricals) -> Result<Kind, Box<IoRefusal>> {
        match self {
            InferTypes::None if categoricals != Categoricals::default() => {
                Err(Box::new(IoRefusal::CategoricalWithoutInference {
                    received: text(self.name()),
                }))
            }
            InferTypes::None => Ok(Kind::Text),
            InferTypes::Strict => Ok(Kind::Infer),
            InferTypes::Smart => Ok(Kind::Smart),
        }
    }
}

/// The names of columns that an argument gives, by the argument's name.
pub type NamedColumns<'a> = (&'a str, Vec<&'a str>);

/// The first name of `named` that `columns` lacks, with its argument. A set of
/// `columns` keeps the check linear, and a call that names no column builds none.
fn first_absent<'a>(named: &[NamedColumns<'a>], columns: &[String]) -> Option<(&'a str, &'a str)> {
    if named.iter().all(|(_, names)| names.is_empty()) {
        return None;
    }
    let columns: HashSet<&str> = columns.iter().map(String::as_str).collect();
    named.iter().find_map(|(argument, names)| {
        let absent = names.iter().find(|n| !columns.contains(*n))?;
        Some((*argument, *absent))
    })
}

/// The refusal of the first name of `named` that is no column of the file or
/// the table, whose columns are `header` (`unknown_column`).
pub fn unknown_column(named: &[NamedColumns<'_>], header: &[String]) -> Option<UnknownColumn> {
    first_absent(named, header).map(|(_, name)| unknown(name, header))
}

/// The refusal of `name`, which is not in `header`.
fn unknown(name: &str, header: &[String]) -> UnknownColumn {
    UnknownColumn {
        name: name.to_string(),
        columns: header.to_vec(),
        received: text(name),
    }
}

/// The refusal of the first name of `named` that is not among `read`, the
/// columns that the call reads of a table that may have others
/// (`column_not_read`).
pub fn column_not_read(named: &[NamedColumns<'_>], read: &[String]) -> Option<IoRefusal> {
    first_absent(named, read).map(|(argument, name)| IoRefusal::ColumnNotRead {
        argument: argument.to_string(),
        name: name.to_string(),
        read: read.to_vec(),
        received: text(name),
    })
}

/// The refusal of `keep_text_in`, or `None`: a name given twice
/// (`name_repeated`), a name that is no column of `header` (`unknown_column`),
/// a column whose column of original texts ([`text_column_name()`]) is in
/// `header` already (`column_exists`), and a type that is not `open`, which
/// holds no column that it does not declare (`keep_text_closed`).
pub fn keep_text_refusal(
    header: &[String],
    keep: &[String],
    open: bool,
) -> Option<Box<dyn Refusal>> {
    if keep.is_empty() {
        return None;
    }
    let argument = "keep_text_in";
    if let Some(k) = rtemis_r8::tree::first_repeated(keep.iter()) {
        return Some(Box::new(Relation::NameRepeated {
            argument: argument.to_string(),
            name: k.clone(),
            received: text(k),
        }));
    }
    let columns: HashSet<&str> = header.iter().map(String::as_str).collect();
    keep.iter().find_map(|k| -> Option<Box<dyn Refusal>> {
        let t = text_column_name(k);
        if !columns.contains(k.as_str()) {
            Some(Box::new(unknown(k, header)))
        } else if columns.contains(t.as_str()) {
            Some(Box::new(Relation::ColumnExists {
                argument: argument.to_string(),
                received: text(&t),
                name: t,
                of: ColumnOf::Table,
            }))
        } else if !open {
            Some(Box::new(IoRefusal::KeepTextClosed {
                received: text(&t),
                column: t,
            }))
        } else {
            None
        }
    })
}

/// The value that `recode_in` gives the text `of` of `column`, where `value` is
/// the host's value as the column's `kind` takes it, `None` where the kind
/// takes none (`recode_of_another_type`). Under [`Kind::Infer`] any value
/// stands, since a read refuses each text of such a column
/// ([`Refused::Inferred`]).
pub fn recode_value(
    column: &str,
    of: &str,
    value: Option<Scalar>,
    kind: &Kind,
) -> Result<Scalar, Box<IoRefusal>> {
    match value {
        Some(v) => Ok(v),
        None if *kind == Kind::Infer => Ok(Scalar::Logical(true)),
        None => Err(Box::new(IoRefusal::Read {
            why: Refused::Kind(0),
            sentence: crate::message::recode_of_another_type(of, column),
            received: text(of),
        })),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use rtemis_r8::problem::Neutral;

    fn names(n: &[&str]) -> Vec<String> {
        n.iter().map(|s| s.to_string()).collect()
    }

    #[test]
    fn an_undeclared_column_reads_by_infer_types() {
        let kinds = InferTypes::ALL.map(|i| i.kind(Categoricals::default()).unwrap());
        assert_eq!(kinds, [Kind::Text, Kind::Infer, Kind::Smart]);
        for (text, integer) in [(4, 0), (0, 4)] {
            let some = Categoricals::new(text, integer);
            let r = InferTypes::None.kind(some).unwrap_err();
            assert_eq!(r.code(), "categorical_without_inference");
            assert_eq!(InferTypes::Strict.kind(some), Ok(Kind::Infer));
        }
        for i in InferTypes::ALL {
            assert_eq!(InferTypes::from_name(i.name()), Some(i));
        }
    }

    #[test]
    fn a_name_that_is_no_column_is_refused_by_its_argument() {
        let columns = names(&["a", "b"]);
        let named = [
            ("na_strings_in", vec!["b"]),
            ("recode_in", vec!["a", "z"]),
            ("limits_in", vec!["y"]),
        ];
        assert_eq!(column_not_read(&named[..1], &columns), None);
        let r = column_not_read(&named, &columns).unwrap();
        assert_eq!(
            r.headline(&Neutral),
            "`recode_in` names `z`, which is not a column that is read."
        );
        assert_eq!(unknown_column(&named, &columns).unwrap().name, "z");
        assert_eq!(unknown_column(&named[..1], &columns), None);
    }

    #[test]
    fn keep_text_in_names_columns_whose_texts_the_type_holds() {
        let keep = |header: &[&str], k: &[&str], open| {
            keep_text_refusal(&names(header), &names(k), open).map(|r| r.code())
        };
        let is = |code: &str| Some(code.to_string());
        assert_eq!(keep(&["crp"], &["crp"], true), None);
        assert_eq!(keep(&["crp"], &["crp", "crp"], true), is("name_repeated"));
        assert_eq!(keep(&["crp"], &["x"], true), is("unknown_column"));
        assert_eq!(keep(&["crp"], &["crp"], false), is("keep_text_closed"));
        assert_eq!(
            keep(&["crp", "crp.text"], &["crp"], true),
            is("column_exists")
        );
    }

    #[test]
    fn a_value_of_recode_in_is_of_the_kind_of_its_column() {
        let value = |v, k: &Kind| recode_value("lab", "<1", v, k).map_err(|r| r.code());
        let one = Scalar::Double(1.0);
        assert_eq!(value(Some(one.clone()), &Kind::Double), Ok(one));
        assert_eq!(
            value(None, &Kind::Double),
            Err("recode_of_another_type".to_string())
        );
        assert!(value(None, &Kind::Infer).is_ok());
    }
}

//! The arguments that state how the cells of a table read, decided once for
//! every host: how a column that no type declares reads, the names of columns
//! that an argument gives, and the values of `recode_in`.

use std::borrow::Cow;
use std::collections::HashSet;

use rtemis_r8::diagnostic::facts::UnknownColumn;
use rtemis_r8::diagnostic::problems::problem_rows;
use rtemis_r8::diagnostic::relations::{ColumnOf, Relation};
use rtemis_r8::diagnostic::{Received, Refusal};
use rtemis_r8::ir::FieldType;
use rtemis_r8::problem::Syntax;
use rtemis_r8::validate::ValueError;

use crate::memory::Source;
use crate::read::{Categoricals, Kind, Refused, Scalar, text_column_name};
use crate::records::{IoRefusal, number, text};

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

    /// The kind of a column of `source` that no type declares. Categorical
    /// columns are inferred, so that `categoricals` with [`InferTypes::None`]
    /// is refused (`categorical_without_inference`), under which a column of a
    /// file reads as text and one of a table stays as it is.
    pub fn kind(self, categoricals: Categoricals, source: Source) -> Result<Kind, Box<IoRefusal>> {
        match self {
            InferTypes::None if categoricals != Categoricals::default() => {
                let (limit, most) = match categoricals.text {
                    0 => ("categorical_integer_max_levels", categoricals.integer),
                    text => ("categorical_text_max_levels", text),
                };
                Err(Box::new(IoRefusal::CategoricalWithoutInference {
                    source,
                    limit: limit.to_string(),
                    received: match source {
                        Source::File => text(self.name()),
                        Source::Table => number(most as f64),
                    },
                }))
            }
            InferTypes::None => Ok(Kind::Text),
            InferTypes::Strict => Ok(Kind::Infer),
            InferTypes::Smart => Ok(Kind::Smart),
        }
    }
}

/// What a column of a table holds, as [`is_read()`] tells columns apart.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Held {
    /// Texts.
    Text,
    /// A factor of these levels.
    Factor(Vec<String>),
    /// Values of another type.
    Other,
}

/// Whether a call that sets the types of a table's columns reads the column
/// that holds `held`, or leaves it to the conversion of its values. A column
/// that no type declares is read where it holds texts and `infer` infers. A
/// declared column is read, except a factor of a factor type, whose
/// conversion compares the levels in order: such a factor is read where the
/// call names a cell of it, by an argument by column (`is_named`) or by a level
/// among the texts of missing cells `missing`, and where it has no levels,
/// which the read refuses (`factor_no_levels`).
pub fn is_read(
    held: &Held,
    declared: Option<&Kind>,
    infer: InferTypes,
    is_named: bool,
    missing: &[String],
) -> bool {
    match (declared, held) {
        (None, held) => infer != InferTypes::None && *held == Held::Text,
        (Some(Kind::Factor { .. } | Kind::FactorOpen { .. }), Held::Factor(levels)) => {
            is_named || levels.is_empty() || levels.iter().any(|l| missing.contains(l))
        }
        (Some(_), _) => true,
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

/// The refusal of the first name of `keep_text_in` whose column of original
/// texts ([`text_column_name()`]) is in `columns` already (`column_exists`).
pub fn text_column_exists(keep: &[String], columns: &[String]) -> Option<Relation> {
    if keep.is_empty() {
        return None;
    }
    let columns: HashSet<&str> = columns.iter().map(String::as_str).collect();
    keep.iter().find_map(|k| exists(k, &columns))
}

/// The refusal of the column of original texts of `kept`, where it is in
/// `columns`.
fn exists(kept: &str, columns: &HashSet<&str>) -> Option<Relation> {
    let name = text_column_name(kept);
    columns
        .contains(name.as_str())
        .then(|| Relation::ColumnExists {
            argument: "keep_text_in".to_string(),
            received: text(&name),
            name,
            of: ColumnOf::Table,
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
    if let Some(k) = rtemis_r8::tree::first_repeated(keep.iter()) {
        return Some(Box::new(Relation::NameRepeated {
            argument: "keep_text_in".to_string(),
            name: k.clone(),
            received: text(k),
        }));
    }
    let columns: HashSet<&str> = header.iter().map(String::as_str).collect();
    keep.iter().find_map(|k| -> Option<Box<dyn Refusal>> {
        if !columns.contains(k.as_str()) {
            Some(Box::new(unknown(k, header)))
        } else if let Some(r) = exists(k, &columns) {
            Some(Box::new(r))
        } else if !open {
            let t = text_column_name(k);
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

/// The type that a value of `recode_in` satisfies, or `None` where the read
/// itself checks it: the type that `declared` states; for a column without
/// one, that of a whole date or date-time, since a [`Scalar`] rounds the
/// host's value; and none for a factor, whose levels the read checks.
pub fn recoded_type<'t>(
    declared: Option<&'t FieldType>,
    value: &Scalar,
) -> Option<Cow<'t, FieldType>> {
    let Some(ty) = declared else {
        return match value {
            Scalar::Date(_) => Some(Cow::Owned(FieldType::Date)),
            Scalar::DateTime(_) => Some(Cow::Owned(FieldType::PosixctOpen {
                round_to_microsecond: false,
            })),
            _ => None,
        };
    };
    let inner = match ty {
        FieldType::Option { inner } => inner,
        ty => ty,
    };
    let is_factor = matches!(
        inner,
        FieldType::Factor { .. } | FieldType::FactorOpen { .. }
    );
    (!is_factor).then_some(Cow::Borrowed(ty))
}

/// The refusal of the value that `recode_in` gives the text `of` of `column`,
/// where `errors` are the problems of the host's value against
/// [`recoded_type()`] (`recode_not_admitted`); `None` without a problem.
/// `received` describes the value, and is called for a refusal alone.
pub fn recode_not_admitted(
    column: &str,
    of: &str,
    errors: &[ValueError],
    received: &dyn Fn() -> Received,
    s: &dyn Syntax,
) -> Option<IoRefusal> {
    let rows = problem_rows(errors.get(..1)?, vec![None], false, s);
    Some(IoRefusal::RecodeNotAdmitted {
        column: column.to_string(),
        text: of.to_string(),
        expected: rows.into_iter().next()?.expected,
        received: received(),
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::decode::Encoding;
    use crate::format::Format;
    use rtemis_r8::problem::Neutral;

    fn names(n: &[&str]) -> Vec<String> {
        n.iter().map(|s| s.to_string()).collect()
    }

    #[test]
    fn an_undeclared_column_reads_by_infer_types() {
        let kinds = InferTypes::ALL.map(|i| i.kind(Categoricals::default(), Source::File).unwrap());
        assert_eq!(kinds, [Kind::Text, Kind::Infer, Kind::Smart]);
        for (text, integer) in [(4, 0), (0, 4)] {
            let some = Categoricals::new(text, integer);
            let r = InferTypes::None.kind(some, Source::File).unwrap_err();
            assert_eq!(r.code(), "categorical_without_inference");
            assert_eq!(InferTypes::Strict.kind(some, Source::File), Ok(Kind::Infer));
        }
        for i in InferTypes::ALL {
            assert_eq!(InferTypes::from_name(i.name()), Some(i));
        }
    }

    /// The core declares the values of each argument, and this crate reads them.
    #[test]
    fn the_core_declares_each_value_of_an_argument() {
        let named = [
            (
                "infer_types",
                InferTypes::ALL.map(InferTypes::name).to_vec(),
            ),
            ("table_format", Format::ALL.map(Format::name).to_vec()),
            ("encoding", Encoding::ALL.map(Encoding::name).to_vec()),
        ];
        for (key, mut names) in named {
            let Some(FieldType::Character(ty)) = rtemis_r8::arguments::field_type(key) else {
                panic!("no texts for `{key}`");
            };
            let mut declared: Vec<_> = ty.values.iter().flatten().map(|v| &**v).collect();
            declared.sort_unstable();
            names.sort_unstable();
            assert_eq!(declared, names, "{key}");
        }
    }

    #[test]
    fn a_name_that_is_no_column_is_refused_by_its_argument() {
        let columns = names(&["a", "b"]);
        let named = [
            ("missing_strings_in", vec!["b"]),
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

    #[test]
    fn a_value_of_recode_in_satisfies_the_type_of_its_column() {
        let date = Scalar::Date(1);
        assert_eq!(recoded_type(None, &date).as_deref(), Some(&FieldType::Date));
        assert_eq!(recoded_type(None, &Scalar::Double(1.0)), None);
        let open = FieldType::FactorOpen {
            ordered: false,
            missing: false,
        };
        let optional = FieldType::Option {
            inner: Box::new(open.clone()),
        };
        assert_eq!(recoded_type(Some(&open), &date), None);
        assert_eq!(recoded_type(Some(&optional), &date), None);
        let logical = FieldType::Option {
            inner: Box::new(FieldType::Logical),
        };
        assert_eq!(
            recoded_type(Some(&logical), &date).as_deref(),
            Some(&logical)
        );
        assert_eq!(
            recode_not_admitted("a", "<1", &[], &|| text("x"), &Neutral),
            None
        );
    }

    #[test]
    fn a_limit_of_levels_that_no_inference_reads_is_refused() {
        for (some, limit, most) in [
            (Categoricals::new(4, 0), "categorical_text_max_levels", "4"),
            (
                Categoricals::new(0, 3),
                "categorical_integer_max_levels",
                "3",
            ),
            (Categoricals::new(4, 3), "categorical_text_max_levels", "4"),
        ] {
            let r = InferTypes::None.kind(some, Source::Table).unwrap_err();
            assert_eq!(r.code(), "categorical_without_inference");
            assert_eq!(
                r.headline(&Neutral),
                format!(
                    "`{limit}` limits the levels of columns whose types are inferred, and the call infers none."
                )
            );
            assert_eq!(r.received(&Neutral).text.as_deref(), Some(most));
            assert!(InferTypes::Smart.kind(some, Source::Table).is_ok());
        }
        let none = Categoricals::default();
        assert_eq!(InferTypes::None.kind(none, Source::Table), Ok(Kind::Text));
    }

    #[test]
    fn a_table_reads_its_declared_columns_and_the_texts_that_it_infers() {
        let missing = names(&["", "NA"]);
        let read = |held: &Held, declared: Option<&Kind>, infer, named| {
            is_read(held, declared, infer, named, &missing)
        };
        let (none, smart) = (InferTypes::None, InferTypes::Smart);
        let of = |levels: &[&str]| Held::Factor(names(levels));
        let factor = Kind::factor(["a", "b"]);
        let open = Kind::FactorOpen { ordered: false };
        assert!(!read(&Held::Text, None, none, true));
        assert!(read(&Held::Text, None, smart, false));
        assert!(!read(&Held::Other, None, smart, false));
        assert!(!read(&of(&["a"]), None, smart, false));
        for held in [Held::Text, Held::Other, of(&["a"])] {
            assert!(read(&held, Some(&Kind::Text), none, false), "{held:?}");
        }
        for kind in [&factor, &open] {
            assert!(read(&Held::Text, Some(kind), none, false));
            assert!(!read(&of(&["a", "b"]), Some(kind), smart, false));
            assert!(read(&of(&["a", "b"]), Some(kind), none, true));
            assert!(read(&of(&["a", "NA"]), Some(kind), none, false));
            assert!(read(&of(&[]), Some(kind), none, false));
        }
    }

    #[test]
    fn a_column_of_original_texts_takes_a_free_name() {
        let columns = names(&["a", "a.text", "b"]);
        assert!(text_column_exists(&[], &columns).is_none());
        assert!(text_column_exists(&names(&["b", "z"]), &columns).is_none());
        let r = text_column_exists(&names(&["b", "a"]), &columns).unwrap();
        assert_eq!(r.code(), "column_exists");
        assert_eq!(r.received(&Neutral).text.as_deref(), Some("a.text"));
    }
}

//! The refusal of a function of the host, not a typed function, in an
//! expression of `calc()`, with the declaration of a typed function that
//! takes its place.
//!
//! `calc()` calls its own functions, which the core evaluates, and
//! typed functions, whose parameters and result have types. A function of the
//! host without types is refused, and the refusal suggests the declaration of
//! a typed function of the same name, ready to paste:
//!
//! ```text
//! `mad(alpha)`: calc() cannot call `mad()`, a function written in R. It calls its own functions, such as `mean()`, and functions made with new_function(). [calc_host_function]
//!   Suggestion: mad <- new_function("mad", function(x = arg(type_vec(type_double(infinite = TRUE, nan = TRUE, na = TRUE)))) stats::mad(x), return_type = type_double(infinite = TRUE, nan = TRUE, na = TRUE)) declares it as a typed function; check its return type
//! ```
//!
//! The host gives the function's parameters, what each takes in the call, and
//! the body in its own code: a call of the function by its qualified name, or
//! the function's own body. Where a table is at hand, a parameter that takes a
//! column, or the columns that an `each()` selects, takes their cells
//! ([`cells_type`]); a parameter that takes a constant is of the constant's
//! type. Any other parameter takes the cells of a computed double column, and
//! the result is of that column's type, `double(infinite = true, nan =
//! true, na = true)`: the suggestion names each of them to check.
//!
//! spec: R8/raven#summaries

use super::call::{field_type, typed_function};
use super::{Condition, Severity, StateKind, Suggestion};
use crate::ir::{DoubleType, FieldType, Logic};
use crate::metadata::ColumnKind;
use crate::problem::{Syntax, and_list};
use crate::rules::each;

/// The kind of a constant that a parameter takes.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Constant {
    /// A logical value.
    Logical,
    /// An integer.
    Integer,
    /// A double.
    Double,
    /// A string.
    Character,
}

/// What a parameter takes in the call: its argument, or its default where the
/// call does not give it.
#[derive(Debug, Clone, PartialEq)]
pub enum Takes {
    /// A name, which may name a column of the table at hand.
    Name(String),
    /// An `each()` call, by its IR.
    Each(Logic),
    /// A constant.
    Constant(Constant),
    /// Another expression, or nothing.
    Other,
}

/// A parameter of the typed function.
#[derive(Debug, Clone, PartialEq)]
pub struct Parameter {
    /// The parameter's name.
    pub name: String,
    /// What it takes in the call.
    pub takes: Takes,
    /// Its default in the host's code, where the declaration keeps one.
    pub default: Option<String>,
}

/// A call of a function of the host without types in an expression of
/// `calc()`.
#[derive(Debug, Clone, PartialEq)]
pub struct CalcHostFunction {
    /// The call, in the host's code.
    pub expr: String,
    /// The function that the call names, in the host's code.
    pub callee: String,
    /// The name of the typed function to declare.
    pub name: String,
    /// Its parameters, in order.
    pub parameters: Vec<Parameter>,
    /// Its body, in the host's code.
    pub body: String,
    /// The columns of the table at hand, each with its type; `None` where no
    /// table is at hand.
    pub columns: Option<Vec<(String, FieldType)>>,
}

/// The type of a parameter of a typed function that takes the cells of a
/// column of type `column` in the rows of a group: a vector of the column's
/// base type, an option of it where the column admits a missing cell, a
/// double with the infinities and `NaN` that the column admits, and a
/// date-time in the column's zone; a factor column gives `type_factor_open()`
/// of its order, which takes the cells as one factor, with `na = TRUE`
/// where the column admits a missing cell. The column's bounds, set
/// of values, and pattern are left out, so that the parameter takes the cells
/// of any column of the base type. `None` for a type that is no column type.
pub fn cells_type(column: &FieldType) -> Option<FieldType> {
    let (inner, optional) = column.split_missing();
    let option = |t: FieldType| {
        if optional {
            FieldType::Option { inner: Box::new(t) }
        } else {
            t
        }
    };
    let vec = |t: FieldType| FieldType::Vec {
        element: Box::new(option(t)),
        min_length: None,
        max_length: None,
        unique: false,
    };
    Some(match &*inner {
        FieldType::Logical => vec(FieldType::Logical),
        FieldType::Integer(_) => vec(FieldType::Integer(Default::default())),
        FieldType::Double(d) => vec(FieldType::Double(DoubleType {
            infinite: d.infinite,
            nan: d.nan,
            ..Default::default()
        })),
        FieldType::Character(_) => vec(FieldType::Character(Default::default())),
        FieldType::Date => vec(FieldType::Date),
        FieldType::Posixct { zone, .. } => vec(FieldType::Posixct {
            zone: zone.clone(),
            round_to_microsecond: false,
        }),
        FieldType::PosixctOpen { .. } => vec(FieldType::PosixctOpen {
            round_to_microsecond: false,
        }),
        FieldType::CivilDatetime => vec(FieldType::CivilDatetime),
        // A factor column's cells are one factor, whose codes are missing
        // where the column's cells are.
        FieldType::Factor { ordered, .. } | FieldType::FactorOpen { ordered, .. } => {
            FieldType::FactorOpen {
                ordered: *ordered,
                missing: optional,
            }
        }
        _ => return None,
    })
}

impl CalcHostFunction {
    /// The type of the parameter `p`, `None` where neither a column nor a
    /// constant gives it.
    fn parameter_type(&self, p: &Parameter) -> Option<FieldType> {
        let of = |name: &str| -> Option<FieldType> {
            let (_, ty) = self.columns.as_ref()?.iter().find(|(n, _)| n == name)?;
            cells_type(ty)
        };
        match &p.takes {
            Takes::Name(name) => of(name),
            Takes::Each(call) => {
                let columns: Vec<each::Column> = self
                    .columns
                    .as_ref()?
                    .iter()
                    .map(|(name, ty)| each::Column {
                        name: name.clone(),
                        base_type: ColumnKind::of(ty).map(ColumnKind::base_type),
                    })
                    .collect();
                let (selected, _) = each::select(call, &columns, &[]).ok()?;
                let mut types = selected.iter().map(|c| of(c));
                let first = types.next()??;
                types.all(|t| t.as_ref() == Some(&first)).then_some(first)
            }
            Takes::Constant(Constant::Logical) => Some(FieldType::Logical),
            Takes::Constant(Constant::Integer) => Some(FieldType::Integer(Default::default())),
            Takes::Constant(Constant::Double) => Some(FieldType::Double(Default::default())),
            Takes::Constant(Constant::Character) => Some(FieldType::Character(Default::default())),
            Takes::Other => None,
        }
    }
}

impl Condition for CalcHostFunction {
    fn code(&self) -> String {
        "calc_host_function".to_string()
    }
    fn kind(&self) -> StateKind {
        StateKind::Declaration
    }
    fn severity(&self) -> Severity {
        Severity::Error
    }
    /// The function named in the words of the host `s` ([`Syntax::host`]):
    /// `is a function written in R` in R.
    /// spec: R8/class-system#validation-messages
    fn headline(&self, s: &dyn Syntax) -> String {
        format!(
            "`{}`: calc() cannot call `{}()`, a function written in {}. It calls its own functions, such as `mean()`, and functions made with new_function().",
            self.expr,
            self.callee,
            s.host()
        )
    }
    fn suggestions(&self, s: &dyn Syntax) -> Vec<Suggestion> {
        // A computed double's column type, and the type of its cells.
        let double = ColumnKind::Double
            .default_type()
            .unwrap_or(FieldType::Double(Default::default()));
        let placeholder = cells_type(&double).unwrap_or_else(|| double.clone());
        let mut unknown: Vec<String> = Vec::new();
        let parameters: Vec<_> = self
            .parameters
            .iter()
            .map(|p| {
                let ty = self.parameter_type(p).unwrap_or_else(|| {
                    unknown.push(s.name(&p.name));
                    placeholder.clone()
                });
                (
                    p.name.clone(),
                    field_type(&ty).unwrap_or_default(),
                    p.default.clone(),
                )
            })
            .collect();
        let declaration = typed_function(
            &self.name,
            &parameters,
            &self.body,
            field_type(&double).unwrap_or_default(),
        );
        let gloss = if unknown.is_empty() {
            "declares it as a typed function; check its return type".to_string()
        } else {
            format!(
                "declares it as a typed function; check its return type and the type of {}",
                and_list(&unknown)
            )
        };
        // The declaration in full where it holds at most `SUGGESTED` values
        // (`call::suggested()`), and in words where it holds more.
        vec![match crate::diagnostic::call::suggested(declaration) {
            Some(d) => Suggestion::call(d, gloss),
            None => Suggestion::words(format!(
                "declare it as a typed function with {}; check its return type{}",
                s.call(&crate::diagnostic::call::call("R8::new_function", &[])),
                if unknown.is_empty() {
                    String::new()
                } else {
                    format!(" and the type of {}", and_list(&unknown))
                }
            )),
        }]
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::diagnostic::Diagnostic;
    use crate::problem::{Neutral, RSyntax};
    use serde_json::json;

    fn raven(ty: FieldType) -> FieldType {
        FieldType::Option {
            inner: Box::new(ty),
        }
    }

    fn columns() -> Vec<(String, FieldType)> {
        vec![
            (
                "alpha".into(),
                raven(FieldType::Double(DoubleType {
                    infinite: true,
                    nan: true,
                    ..Default::default()
                })),
            ),
            (
                "beta".into(),
                raven(FieldType::Double(DoubleType {
                    infinite: true,
                    nan: true,
                    ..Default::default()
                })),
            ),
            ("n".into(), FieldType::Integer(Default::default())),
            (
                "ward".into(),
                FieldType::Factor {
                    levels: vec!["a".into(), "b".into()].into(),
                    ordered: false,
                    missing: true,
                },
            ),
        ]
    }

    #[test]
    fn a_column_gives_the_type_of_its_cells() {
        let f = CalcHostFunction {
            expr: "mad(alpha, constant = 1)".into(),
            callee: "mad".into(),
            name: "mad".into(),
            parameters: vec![
                Parameter {
                    name: "x".into(),
                    takes: Takes::Name("alpha".into()),
                    default: None,
                },
                Parameter {
                    name: "constant".into(),
                    takes: Takes::Constant(Constant::Double),
                    default: None,
                },
            ],
            body: "stats::mad(x, constant = constant)".into(),
            columns: Some(columns()),
        };
        let d = Diagnostic::condition(&f, &RSyntax);
        assert_eq!(
            d.render(&RSyntax),
            "`mad(alpha, constant = 1)`: calc() cannot call `mad()`, a function written in R. It calls its own functions, such as `mean()`, and functions made with new_function(). [calc_host_function]\n  \
             Suggestion: mad <- new_function(\"mad\", function(x = arg(type_vec(type_double(infinite = TRUE, nan = TRUE, na = TRUE))), constant = arg(type_double())) stats::mad(x, constant = constant), return_type = type_double(infinite = TRUE, nan = TRUE, na = TRUE)) declares it as a typed function; check its return type"
        );
        assert_eq!(
            Diagnostic::condition(&f, &Neutral).headline,
            "`mad(alpha, constant = 1)`: calc() cannot call `mad()`, a function written in the host's language. It calls its own functions, such as `mean()`, and functions made with new_function()."
        );
        assert_eq!(
            d.suggestions[0].text(&Neutral),
            "mad = new_function(\"mad\", fn(x: vec(double(infinite = true, nan = true, na = true)), constant: double()) stats::mad(x, constant = constant), return_type = double(infinite = true, nan = true, na = true)) declares it as a typed function; check its return type"
        );
    }

    #[test]
    fn an_each_gives_the_type_its_columns_share() {
        let each = |args: serde_json::Value| -> Logic {
            Logic::from_value(&json!({"each": args})).unwrap()
        };
        let declared = |takes: Takes, columns: Option<Vec<(String, FieldType)>>| {
            let f = CalcHostFunction {
                expr: "cv(x)".into(),
                callee: "cv".into(),
                name: "cv".into(),
                parameters: vec![Parameter {
                    name: "x".into(),
                    takes,
                    default: None,
                }],
                body: "sd(x) / mean(x)".into(),
                columns,
            };
            Diagnostic::condition(&f, &Neutral).suggestions[0].text(&Neutral)
        };
        let doubles = each(json!(["base_type", ["double"]]));
        assert_eq!(
            declared(Takes::Each(doubles.clone()), Some(columns())),
            "cv = new_function(\"cv\", fn(x: vec(double(infinite = true, nan = true, na = true))) sd(x) / mean(x), return_type = double(infinite = true, nan = true, na = true)) declares it as a typed function; check its return type"
        );
        // Columns of two types, no table, and an expression leave the type to
        // check.
        let numbers = each(json!(["base_type", ["double", "integer"]]));
        for (takes, columns) in [
            (Takes::Each(numbers), Some(columns())),
            (Takes::Each(doubles), None),
            (Takes::Name("alpha".into()), None),
            (Takes::Other, Some(columns())),
        ] {
            assert_eq!(
                declared(takes, columns),
                "cv = new_function(\"cv\", fn(x: vec(double(infinite = true, nan = true, na = true))) sd(x) / mean(x), return_type = double(infinite = true, nan = true, na = true)) declares it as a typed function; check its return type and the type of `x`"
            );
        }
    }

    #[test]
    fn a_factor_gives_an_open_factor_and_a_default_stays() {
        let f = CalcHostFunction {
            expr: "top(ward)".into(),
            callee: "top".into(),
            name: "top".into(),
            parameters: vec![
                Parameter {
                    name: "f".into(),
                    takes: Takes::Name("ward".into()),
                    default: None,
                },
                Parameter {
                    name: "k".into(),
                    takes: Takes::Constant(Constant::Integer),
                    default: Some("1L".into()),
                },
            ],
            body: "{\n    names(sort(table(f), decreasing = TRUE))[k]\n}".into(),
            columns: Some(columns()),
        };
        assert_eq!(
            Diagnostic::condition(&f, &RSyntax).suggestions[0].text(&RSyntax),
            "top <- new_function(\"top\", function(f = arg(type_factor_open(na = TRUE)), k = arg(type_integer(), default = 1L)) {\n    names(sort(table(f), decreasing = TRUE))[k]\n}, return_type = type_double(infinite = TRUE, nan = TRUE, na = TRUE)) declares it as a typed function; check its return type"
        );
    }

    /// A declaration of more than `SUGGESTED` values is a suggestion in
    /// words, where it was none: 30 parameters of a column of doubles that
    /// admit the infinities and NaN, each type of two values.
    #[test]
    fn a_declaration_past_the_bound_is_in_words() {
        let f = CalcHostFunction {
            expr: "top(alpha)".into(),
            callee: "top".into(),
            name: "top".into(),
            parameters: (1..=30)
                .map(|i| Parameter {
                    name: format!("a{i}"),
                    takes: Takes::Name("alpha".into()),
                    default: None,
                })
                .collect(),
            body: "max(a1)".into(),
            columns: Some(columns()),
        };
        let texts: Vec<String> = Diagnostic::condition(&f, &RSyntax)
            .suggestions
            .iter()
            .map(|x| x.text(&RSyntax))
            .collect();
        assert_eq!(
            texts,
            ["declare it as a typed function with new_function(); check its return type"]
        );
    }

    #[test]
    fn writes_each_column_type_as_its_constructor() {
        use crate::ir::{Bound, CharacterType, IntegerType};
        let cases: Vec<(FieldType, &str)> = vec![
            (FieldType::Logical, "type_logical()"),
            (
                FieldType::Integer(IntegerType {
                    min: Some(1),
                    max: Some(8),
                    values: None,
                    whole_doubles: true,
                }),
                "type_integer(min = 1L, max = 8L, whole_doubles = TRUE)",
            ),
            (
                FieldType::Double(DoubleType {
                    lower: Some(Bound {
                        value: 0.5,
                        exclusive: true,
                    }),
                    values: Some(vec![0.5, 2.0].into()),
                    integers: true,
                    ..Default::default()
                }),
                "type_double(exclusive_min = 0.5, values = c(0.5, 2), integers = TRUE)",
            ),
            (
                FieldType::Character(CharacterType {
                    pattern: Some("^a".into()),
                    values: Some(vec!["ab".into()].into()),
                }),
                "type_character(pattern = \"^a\", values = c(\"ab\"))",
            ),
            (FieldType::Date, "type_date()"),
            (
                FieldType::Posixct {
                    zone: Some("UTC".into()),
                    round_to_microsecond: false,
                },
                "type_posixct(zone = \"UTC\")",
            ),
            (
                FieldType::PosixctOpen {
                    round_to_microsecond: true,
                },
                "type_posixct_open(round_to_microsecond = TRUE)",
            ),
            (FieldType::CivilDatetime, "type_civil_datetime()"),
            (
                FieldType::Factor {
                    levels: vec!["lo".into(), "hi".into()].into(),
                    ordered: true,
                    missing: false,
                },
                "type_factor(levels = c(\"lo\", \"hi\"), ordered = TRUE)",
            ),
            (
                FieldType::FactorOpen {
                    ordered: false,
                    missing: true,
                },
                "type_factor_open(na = TRUE)",
            ),
            (
                FieldType::Vec {
                    element: Box::new(raven(FieldType::Date)),
                    min_length: Some(1),
                    max_length: None,
                    unique: true,
                },
                "type_vec(type_date(na = TRUE), min_length = 1L, unique = TRUE)",
            ),
        ];
        for (ty, text) in cases {
            assert_eq!(RSyntax.call(&field_type(&ty).unwrap()), text);
        }
        assert_eq!(field_type(&FieldType::SemiStructured), None);
        assert_eq!(
            field_type(&FieldType::Double(DoubleType {
                upper: Some(Bound {
                    value: f64::INFINITY,
                    exclusive: false,
                }),
                ..Default::default()
            })),
            None
        );
    }
}

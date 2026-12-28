//! The suggestions of a value's problems that the object given decides, and
//! those that a problem's code decides alone: the facts of each object given
//! ([`GivenFacts`]), which a host reads for the places that hold a problem
//! once validation fails, the context of the call ([`GivenContext`]), and the
//! one function that words each problem's suggestion through the host's
//! [`Syntax`] ([`suggestions_of_given()`]), with the closing line of the flags
//! of a type that admits NaN ([`flags_closing()`]).

use crate::access::HostAttribute;
use crate::diagnostic::Suggestion;
use crate::diagnostic::call::{CallExpr, call, logical, reference, source};
use crate::diagnostic::messages::named_argument;
use crate::problem::action::HostAction;
use crate::problem::{Problem, Syntax, ValueKind, and_list};
use crate::validate::ValueError;

/// The facts of the object given for a place that holds a problem, which a
/// host reads after validation fails, so that a value that passes costs
/// nothing.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct GivenFacts {
    /// The object's facts as a factor, `None` where it is no factor.
    pub factor: Option<GivenFactor>,
    /// Whether the object is a data frame.
    pub data_frame: bool,
    /// Whether the object is a character vector.
    pub character: bool,
}

/// The facts of a factor given ([`GivenFacts::factor`]).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct GivenFactor {
    /// Whether the factor is ordered.
    pub ordered: bool,
}

/// The context of the call whose problems the suggestions answer.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct GivenContext {
    /// Whether the places are the columns of a table.
    pub table: bool,
    /// Whether `conform()` gave the values, whose permission arguments the
    /// suggestions name.
    pub conform: bool,
    /// The function of the call, by its qualified name, where it takes the
    /// argument `convert_zones`, which a suggestion then names.
    pub converts_zones: Option<&'static str>,
    /// Whether the type is that of an argument of R8's own functions, which
    /// the user does not declare: the suggestions that change the type
    /// (`nan_value`, `na_value`, `missing_value`) are left out.
    pub own_type: bool,
}

impl GivenContext {
    /// The context of the suggestions on `errors`, where each is a missing value or `NaN` that a
    /// type admits with `allow_missing`, or a field left out that can be missing; that of a
    /// `table` where the errors are of its cells. `None` at a field is absent, so that its refusal
    /// states `allow_missing` nowhere.
    pub fn of_missing(errors: &[ValueError], table: bool) -> Option<GivenContext> {
        let is_missing = |e: &ValueError| match e.code {
            "nan_value" | "na_value" => true,
            "missing_value" => {
                table || e.suggestion.is_some() || matches!(e.problem, Some(Problem::PresentCode))
            }
            "missing_field" => matches!(e.problem, Some(Problem::Required { na: true })),
            _ => false,
        };
        errors.iter().all(is_missing).then(|| GivenContext {
            table,
            ..GivenContext::default()
        })
    }
}

/// The kind that a problem expected, where the problem states one.
fn expected_kind(e: &ValueError) -> Option<ValueKind> {
    match &e.problem {
        Some(Problem::Kind { kind, .. }) => Some(*kind),
        _ => None,
    }
}

/// Whether the problem `e` is the NaN of a date, a date-time, or a civil
/// date-time, a kind of [`ValueKind::TIMES`], whose types admit no NaN.
pub fn is_time_nan(e: &ValueError) -> bool {
    e.code == "nan_value"
        && matches!(
            &e.problem,
            Some(Problem::Kind { kind, .. }) if ValueKind::TIMES.contains(kind)
        )
}

/// The functions that take the permission arguments of a conversion.
pub(crate) const CONVERTERS: [&str; 4] = ["R8::convert", "R8::conform", "R8::to_raven", "R8::set"];

/// The functions that take the permission argument `argument`,
/// `reorder_levels` or `round_to_microsecond`, written as the host calls
/// them: the functions of conversion, and `R8::as_civil`, which reads
/// date-times alone.
fn converters(s: &dyn Syntax, argument: &str) -> String {
    let civil = (argument == "round_to_microsecond").then_some("R8::as_civil");
    let names: Vec<String> = CONVERTERS
        .into_iter()
        .chain(civil)
        .map(|f| format!("`{}`", s.function(f)))
        .collect();
    crate::problem::or_list(&names)
}

/// The repairs of date-times in the zone `found` for a type of the zone
/// `zone`, each `None` where it is unset: the zone of the type for the same
/// instants, with `convert_zones = TRUE` where the call takes it and with
/// `R8::with_zone()` elsewhere; and, between two stated zones, the same clock
/// times read in the type's zone.
fn zone_repair(
    zone: Option<&str>,
    found: Option<&str>,
    context: &GivenContext,
    s: &dyn Syntax,
) -> String {
    let x = || ("x", reference("x"));
    let of = |z: Option<&str>| ("zone", z.map_or(CallExpr::Nothing, CallExpr::from));
    let instants = match context.converts_zones {
        Some(f) => format!("`{}` in `{}`", on(s, "convert_zones"), s.function(f)),
        None => format!("`{}`", s.call(&call("R8::with_zone", &[x(), of(zone)]))),
    };
    let words = format!("keep the instants and give them the zone of the type with {instants}");
    if zone.is_none() || found.is_none() {
        return words;
    }
    let civil = call("R8::as_civil", &[x()]);
    let clock = call("R8::as_instant", &[("x", civil), of(zone)]);
    format!(
        "{words}, or keep the clock times and read them in the zone of the type with `{}`",
        s.call(&clock)
    )
}

/// The argument `name = TRUE` in the host's syntax.
fn on(s: &dyn Syntax, name: &str) -> String {
    named_argument(s, name, &logical(true))
}

/// The suggestion for the host's null given for a single value that can be missing.
pub fn give_missing(s: &dyn Syntax) -> Suggestion {
    Suggestion::words(format!("give `{}` for a missing value", missing(s)))
}

/// The missing value of an atomic type in the host's syntax: `NA` in R.
fn missing(s: &dyn Syntax) -> String {
    s.missing_code().to_string()
}

/// The action's code in the host's syntax, after `with`, joined to `words`;
/// `words` alone where the host has no code.
fn with_code(words: &str, a: &HostAction, s: &dyn Syntax) -> String {
    match s.action(a) {
        Some(c) => format!("{words} with `{c}`"),
        None => words.to_string(),
    }
}

/// What a removal of the attributes `found` removes, as a noun of R's
/// objects: names, row names, the names of the dimnames, the S4
/// bit, or one or more attributes.
pub fn removal_noun(found: &[HostAttribute]) -> &'static str {
    let own: Vec<&str> = found
        .iter()
        .filter(|a| a.of.is_none() && !a.bit)
        .map(|a| a.name.as_str())
        .collect();
    let nested = found.iter().any(|a| a.of.is_some());
    let bit = found.iter().any(|a| a.bit);
    match (own.as_slice(), nested, bit) {
        ([], true, false) => "names of the dimnames",
        ([], false, true) => "S4 bit",
        (["names"], false, false) => "names",
        (["row.names"], false, false) => "row names",
        ([_], false, false) => "attribute",
        _ => "attributes",
    }
}

/// The declared levels of a problem of a factor's levels, where it lists
/// them all.
fn declared_levels(e: &ValueError) -> Option<Vec<crate::problem::Lit>> {
    match &e.problem {
        Some(Problem::Levels { levels, total, .. }) if levels.len() == *total => {
            Some(levels.clone())
        }
        _ => None,
    }
}

/// The suggestion of the problem `e` that its code decides alone: `None`
/// where the object given decides it, or where none applies, as
/// `Some(None)`.
fn of_code(e: &ValueError, context: &GivenContext, s: &dyn Syntax) -> Option<Option<String>> {
    Some(match e.code {
        // A `null` argument of a document of a call: the core's suggestion to
        // omit it (`crate::call::read_call()`).
        "missing_value" if e.suggestion.is_some() => e.suggestion.as_ref().map(|a| a.text(s)),
        "nan_value" | "na_value" | "missing_value" | "missing_field" if context.own_type => None,
        // A field left out whose type admits a missing value: the value, and
        // the default that lets a call leave the field out.
        "missing_field" if matches!(e.problem, Some(Problem::Required { na: true })) => {
            let na = missing(s);
            Some(format!(
                "give `{na}`, or declare the field with `{}`",
                named_argument(s, "default", &source(&na))
            ))
        }
        // A factor's missing code, which the factor type admits.
        "missing_value" if matches!(e.problem, Some(Problem::PresentCode)) => {
            Some(crate::problem::missing_code_remedy(s))
        }
        // The NaN of a date or a date-time, whose missing value is the same at
        // one value and in a cell.
        "nan_value" if is_time_nan(e) => {
            let words = HostAction::NanToNa.text(s);
            let na = on(s, "allow_missing");
            Some(match s.action(&HostAction::NanToNa) {
                Some(_) => format!("{words}, a missing value that `{na}` in the type admits"),
                None => format!("{words}, which `{na}` in the type admits"),
            })
        }
        "nan_value" => Some(format!(
            "admit NaN as a missing value with `{}` in the type",
            on(s, "allow_missing")
        )),
        // The host's missing values of no levels are no factor, whatever `allow_missing` of
        // `type_factor_open()` admits among the codes of one.
        "na_value" if matches!(&e.problem, Some(Problem::Present(t)) if matches!(**t, crate::ir::FieldType::FactorOpen { .. })) => {
            None
        }
        // `optional()` of a type whose value is a whole object, whose
        // missing value is the host's null, and `allow_missing = TRUE` of an atomic type
        // and in a factor column.
        "na_value" | "missing_value" => {
            let whole = match &e.problem {
                Some(Problem::Type(t)) => !t.is_scalar(),
                Some(Problem::Implementor(_) | Problem::ValueOf { .. }) => true,
                _ => false,
            };
            Some(format!(
                "admit a missing value with `{}` in the type",
                if whole {
                    s.function("R8::option")
                } else {
                    on(s, "allow_missing")
                }
            ))
        }
        // The levels' code where the problem lists them all, and the
        // permission `reorder_levels` for a factor of any number of levels.
        "levels_order" => {
            let words = "reorder the levels to the declared order";
            let words = match declared_levels(e) {
                Some(levels) => with_code(
                    words,
                    &HostAction::FactorOfLevels {
                        levels: Some(levels),
                    },
                    s,
                ),
                None => words.to_string(),
            };
            Some(format!(
                "{words}, or with `{}` in {}",
                on(s, "reorder_levels"),
                converters(s, "reorder_levels")
            ))
        }
        "not_microsecond" => Some(format!(
            "{}, with `{arg}` in {}, or with `{arg}` in the type",
            HostAction::RoundMicroseconds.text(s),
            converters(s, "round_to_microsecond"),
            arg = on(s, "round_to_microsecond")
        )),
        "zone_mismatch" => {
            let Some(Problem::Zone(zone)) = &e.problem else {
                return Some(None);
            };
            let found = match &e.found {
                Some(crate::rules::Shown::Zone(z)) => z.as_deref(),
                _ => None,
            };
            Some(zone_repair(zone.as_deref(), found, context, s))
        }
        // The levels' code where the problem lists them all, and the words
        // alone where it lists a part.
        "levels_absent" | "levels_undeclared" => Some(match declared_levels(e) {
            Some(levels) => HostAction::FactorOfLevels {
                levels: Some(levels),
            }
            .text(s),
            None => HostAction::DECLARED_LEVELS.to_string(),
        }),
        // The two repairs of date-times in a zone outside the IANA database.
        "zone_unknown" => Some(crate::diagnostic::relations::zone_repairs_text(
            match &e.problem {
                Some(Problem::KnownZone { nearest }) => nearest.as_deref(),
                _ => None,
            },
            s,
        )),
        "zones_differ" => Some(HostAction::OneZone.text(s)),
        _ => return None,
    })
}

/// The suggestion of the problem `e` that the object given, with the facts
/// `given`, decides.
fn of_object(
    e: &ValueError,
    given: &GivenFacts,
    context: &GivenContext,
    s: &dyn Syntax,
) -> Option<String> {
    let of_type = e.code == "type_mismatch";
    let kind = expected_kind(e);
    // What a removal of attributes removes, and the host's statements for it;
    // none where removing them changes the values.
    let removal = match &e.problem {
        Some(Problem::Attributes(found)) if found.removable => Some(&found.attributes),
        _ => None,
    };
    Some(match e.code {
        // A factor whose ordered flag is the other one.
        _ if of_type
            && given.factor.is_some()
            && matches!(kind, Some(ValueKind::Factor { ordered: Some(_) })) =>
        {
            if given.factor.is_some_and(|f| f.ordered) {
                HostAction::Unorder.text(s)
            } else {
                HostAction::Order.text(s)
            }
        }
        _ if (of_type || e.code == "unknown_attributes") && given.factor.is_some() => {
            HostAction::FactorLabels.text(s)
        }
        // A data frame of a class of no table that a table field stores: its
        // columns as a plain data frame.
        "unknown_attributes" if given.data_frame && removal.is_none() => {
            HostAction::PlainDataFrame.text(s)
        }
        // The attributes that the value keeps its values without: the
        // permission in `conform()`, and the host's statements elsewhere. A
        // classed object or a matrix given for plain values has none, since
        // no removal makes it a value of the type.
        "unknown_attributes" => {
            let found = removal?;
            let what = removal_noun(found);
            if context.conform {
                format!(
                    "remove the {what} with `{}` in `{}`",
                    on(s, "remove_attributes"),
                    s.function("R8::conform")
                )
            } else {
                with_code(
                    &format!("remove the {what}"),
                    &HostAction::RemoveAttributes {
                        found: found.clone(),
                    },
                    s,
                )
            }
        }
        "unknown_field" if context.conform => format!(
            "drop the members that are not fields with `{}` in `{}`",
            on(s, "drop_members"),
            s.function("R8::conform")
        ),
        _ if context.table && of_type && given.character && kind != Some(ValueKind::Character) => {
            format!(
                "read the texts as their types with `{}`",
                s.function("R8::set_types")
            )
        }
        // Texts given for a factor: the levels and their order are the
        // caller's to state.
        _ if of_type && given.character && matches!(kind, Some(ValueKind::Factor { .. })) => {
            HostAction::FactorOfLevels { levels: None }.text(s)
        }
        _ => return None,
    })
}

/// The suggestion of each of a value's problems, `errors`, from its code, or
/// from the facts of the object given for its place, `given`, one for each
/// problem and `None` where no object is given, in the context `context`;
/// `None` where no suggestion applies. Each is written in the syntax `s`:
///
/// - `allow_missing = TRUE` in the type for a missing value, or `optional()` where the
///   value is a whole object, such as a vector or a struct, unless the type
///   is R8's own; `x[is.nan(x)] <- NA` for the NaN of
///   a date or a date-time;
/// - `NA`, or `default = NA` in the declaration, for a field left out whose
///   type admits a missing value;
/// - the declared levels, with `factor(x, levels = c(...))` where the problem
///   lists them all, for a factor of other levels, or of the declared levels
///   in another order, with `reorder_levels = TRUE` in the functions of
///   conversion for the latter;
/// - R's rounding, `round_to_microsecond = TRUE`, and the type's flag for a
///   date-time below the microsecond; the sort of a map's names by code
///   point; the repairs of a zone outside the IANA database, and of another
///   zone than the type's; one zone for date-times in several;
/// - for the object given: the other ordered flag of a factor, a factor's
///   labels, a plain data frame, the removal of attributes that leave the
///   values (`remove_attributes = TRUE` within `conform()`), `drop_members
///   = TRUE` within `conform()`, `r8set_types()` for a column of
///   texts, and `factor(x, levels = )` for texts given for a factor.
pub fn suggestions_of_given(
    errors: &[ValueError],
    given: &[Option<GivenFacts>],
    context: &GivenContext,
    s: &dyn Syntax,
) -> Vec<Option<String>> {
    errors
        .iter()
        .enumerate()
        .map(|(i, e)| match of_code(e, context, s) {
            Some(t) => t,
            None => given
                .get(i)
                .and_then(Option::as_ref)
                .and_then(|g| of_object(e, g, context, s)),
        })
        .collect()
}

/// The closing line of the problems of a table whose columns of doubles hold
/// `NaN` (`nan_value`) that their types do not admit: the argument that admits
/// a missing value, in the type of each column within `types`, which
/// `to_raven(x, types = )` gives, or, where `calc` holds, in the type of a
/// computed column, `calc(type = )`; `None` where no problem is of these. The
/// NaN of a date or a date-time, which its type refuses, is left out.
pub fn flags_closing(errors: &[ValueError], calc: bool, s: &dyn Syntax) -> Option<String> {
    let mut columns: Vec<String> = Vec::new();
    for e in errors {
        if e.code != "nan_value" || is_time_nan(e) {
            continue;
        }
        let column = e
            .path
            .trim_start_matches('/')
            .split('/')
            .next()
            .unwrap_or_default()
            .replace("~1", "/")
            .replace("~0", "~");
        if !columns.contains(&column) {
            columns.push(column);
        }
    }
    if columns.is_empty() {
        return None;
    }
    let na = on(s, "allow_missing");
    // A computed column without `type` admits NaN, so a refusal comes from the
    // type given, whose other parts the line keeps.
    if calc {
        return Some(format!(
            "the type of calc(expr, type = ) admits these values with `{na}`"
        ));
    }
    let listed: Vec<String> = columns
        .iter()
        .map(|c| format!("`{na}` in the type of `{c}`"))
        .collect();
    Some(format!(
        "{} in `types` admits these values",
        and_list(&listed)
    ))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::access::HostAttributes;
    use crate::ir::FieldType;
    use crate::problem::{Lit, Neutral, RSyntax, Segment, ValueForm};

    /// A problem of the field `x` with the code `code` and the problem
    /// `problem`.
    fn problem(code: &'static str, problem: Option<Problem>) -> ValueError {
        ValueError {
            code,
            path: "/x".into(),
            segments: vec![Segment::Field("x".into())],
            problem,
            ..Default::default()
        }
    }

    /// A problem of the expected kind `kind`, read from R.
    fn kind(code: &'static str, kind: ValueKind) -> ValueError {
        problem(
            code,
            Some(Problem::Kind {
                kind,
                form: Some(ValueForm::R),
            }),
        )
    }

    /// The suggestion of one problem, with the facts `given` of its object,
    /// in the context `context`, in the syntax `s`.
    fn one(
        e: ValueError,
        given: Option<GivenFacts>,
        context: GivenContext,
        s: &dyn Syntax,
    ) -> Option<String> {
        suggestions_of_given(&[e], &[given], &context, s).remove(0)
    }

    /// The suggestion in R and in the host-neutral syntax.
    fn both(
        e: &ValueError,
        given: Option<GivenFacts>,
        context: GivenContext,
    ) -> [Option<String>; 2] {
        [
            one(e.clone(), given.clone(), context, &RSyntax),
            one(e.clone(), given, context, &Neutral),
        ]
    }

    fn levels() -> Problem {
        Problem::Levels {
            levels: vec![Lit::Str("lo".into()), Lit::Str("hi".into())],
            total: 2,
            ordered: false,
        }
    }

    const NONE: GivenContext = GivenContext {
        table: false,
        conform: false,
        converts_zones: None,
        own_type: false,
    };

    /// The suggestions that a problem's code decides need no object given,
    /// and each is worded in R's code and in the neutral syntax's words.
    #[test]
    fn the_code_decides_the_suggestion_of_a_missing_value_nan_and_levels() {
        let nan = problem("nan_value", Some(Problem::Number));
        assert_eq!(
            both(&nan, None, NONE),
            [
                Some("admit NaN as a missing value with `allow_missing = TRUE` in the type".into()),
                Some("admit NaN as a missing value with `allow_missing = true` in the type".into()),
            ]
        );
        let time = problem(
            "nan_value",
            Some(Problem::Kind {
                kind: ValueKind::Date,
                form: None,
            }),
        );
        assert_eq!(
            both(&time, None, NONE),
            [
                Some("give NA for NaN with `x[is.nan(x)] <- NA`, a missing value that `allow_missing = TRUE` in the type admits".into()),
                Some("give a missing value for NaN, which `allow_missing = true` in the type admits".into()),
            ]
        );
        for code in ["na_value", "missing_value"] {
            assert_eq!(
                one(problem(code, None), None, NONE, &RSyntax).as_deref(),
                Some("admit a missing value with `allow_missing = TRUE` in the type")
            );
        }
        // An absent value of an atomic type, and one of a type whose value is a
        // whole object.
        let vector = FieldType::Vec {
            element: Box::new(FieldType::Logical),
            min_length: None,
            max_length: None,
            unique: false,
        };
        for (ty, r, neutral) in [
            (
                FieldType::Logical,
                "allow_missing = TRUE",
                "allow_missing = true",
            ),
            (vector, "optional()", "R8::option()"),
        ] {
            assert_eq!(
                both(
                    &problem("missing_value", Some(Problem::Type(Box::new(ty)))),
                    None,
                    NONE
                ),
                [r, neutral].map(|w| Some(format!("admit a missing value with `{w}` in the type")))
            );
        }
        let order = problem("levels_order", Some(levels()));
        assert_eq!(
            both(&order, None, NONE),
            [
                Some("reorder the levels to the declared order with `factor(x, levels = c(\"lo\", \"hi\"))`, or with `reorder_levels = TRUE` in `r8convert()`, `r8conform()`, `r8to_raven()`, or `r8set()`".into()),
                Some("reorder the levels to the declared order, or with `reorder_levels = true` in `R8::convert()`, `R8::conform()`, `R8::to_raven()`, or `R8::set()`".into()),
            ]
        );
        for code in ["levels_absent", "levels_undeclared"] {
            assert_eq!(
                one(problem(code, Some(levels())), None, NONE, &RSyntax).as_deref(),
                Some(
                    "give the factor the declared levels with `factor(x, levels = c(\"lo\", \"hi\"))`"
                )
            );
        }
        // A part of the declared levels names no call: the permission of a
        // reorder and the words of the levels stand alone.
        let part = || Problem::Levels {
            levels: vec![Lit::Str("lo".into())],
            total: 30,
            ordered: false,
        };
        assert_eq!(
            one(problem("levels_order", Some(part())), None, NONE, &RSyntax).as_deref(),
            Some(
                "reorder the levels to the declared order, or with `reorder_levels = TRUE` in `r8convert()`, `r8conform()`, `r8to_raven()`, or `r8set()`"
            )
        );
        for code in ["levels_absent", "levels_undeclared"] {
            assert_eq!(
                both(&problem(code, Some(part())), None, NONE),
                [
                    Some("give the factor the declared levels".into()),
                    Some("give the factor the declared levels".into()),
                ]
            );
        }
    }

    /// Another zone takes `convert_zones` where the call's function takes it,
    /// and `with_zone()` elsewhere; the clock times are a choice between two
    /// stated zones alone.
    #[test]
    fn another_zone_names_the_flag_where_the_function_takes_it() {
        let zones = |given: Option<&str>, declared: Option<&str>| ValueError {
            found: Some(crate::rules::Shown::Zone(given.map(Into::into))),
            ..problem(
                "zone_mismatch",
                Some(Problem::Zone(declared.map(Into::into))),
            )
        };
        let set = GivenContext {
            converts_zones: Some("R8::set"),
            ..NONE
        };
        let two = zones(Some("Asia/Tokyo"), Some("UTC"));
        let flag = one(two.clone(), None, set, &RSyntax).unwrap();
        assert!(
            flag.contains("`convert_zones = TRUE` in `r8set()`"),
            "{flag}"
        );
        assert!(flag.contains("r8as_civil(x)"), "{flag}");
        let without = one(two, None, NONE, &RSyntax).unwrap();
        assert!(
            without.contains("`r8with_zone(x, zone = \"UTC\")`"),
            "{without}"
        );
        assert!(!without.contains("convert_zones"), "{without}");
        let unset = one(zones(Some("UTC"), None), None, NONE, &RSyntax).unwrap();
        assert!(unset.contains("`r8with_zone(x, zone = NULL)`"), "{unset}");
        assert!(!unset.contains("r8as_civil"), "{unset}");
    }

    /// A type of R8's own functions, which the user does not declare, takes
    /// no suggestion that changes the type; a `null` argument of a document
    /// takes the core's suggestion to omit it.
    #[test]
    fn r8s_own_types_take_no_change_of_the_type() {
        let own = GivenContext {
            own_type: true,
            ..NONE
        };
        for code in ["nan_value", "na_value", "missing_value"] {
            assert_eq!(
                one(problem(code, Some(Problem::Number)), None, own, &RSyntax),
                None
            );
        }
        let left_out = || problem("missing_field", Some(Problem::Required { na: true }));
        assert_eq!(one(left_out(), None, own, &RSyntax), None);
        assert_eq!(
            one(left_out(), None, NONE, &RSyntax).as_deref(),
            Some("give `NA`, or declare the field with `default = NA`")
        );
        // A factor's missing code takes no `allow_missing = TRUE` in R8's own type.
        assert_eq!(
            one(
                problem("missing_value", Some(Problem::PresentCode)),
                None,
                own,
                &RSyntax
            ),
            None
        );
        // `NA` for `type_factor_open()`, which `allow_missing = TRUE` refuses as well.
        for (levels, suggested) in [(None, false), (Some("a"), true)] {
            let ty = match levels {
                None => FieldType::FactorOpen {
                    ordered: false,
                    missing: false,
                },
                Some(l) => {
                    crate::ir::build::factor(vec![l.to_string()], false, false).expect("a factor")
                }
            };
            let e = problem("na_value", Some(Problem::Present(Box::new(ty))));
            assert_eq!(one(e, None, NONE, &RSyntax).is_some(), suggested);
        }
        let omit = ValueError {
            suggestion: Some(crate::diagnostic::Suggestion::words("omit the argument")),
            ..problem("missing_value", None)
        };
        assert_eq!(
            one(omit, None, own, &RSyntax).as_deref(),
            Some("omit the argument")
        );
    }

    /// The other codes that decide a suggestion: the microsecond and the zones
    /// of date-times.
    #[test]
    fn the_code_decides_the_suggestions_of_date_times() {
        assert_eq!(
            both(&problem("not_microsecond", None), None, NONE),
            [
                Some("round to the nearest microsecond with `.POSIXct(round(unclass(x) * 1e6) / 1e6, tz = attr(x, \"tzone\"))`, with `round_to_microsecond = TRUE` in `r8convert()`, `r8conform()`, `r8to_raven()`, `r8set()`, or `r8as_civil()`, or with `round_to_microsecond = TRUE` in the type".into()),
                Some("round to the nearest microsecond, with `round_to_microsecond = true` in `R8::convert()`, `R8::conform()`, `R8::to_raven()`, `R8::set()`, or `R8::as_civil()`, or with `round_to_microsecond = true` in the type".into()),
            ]
        );
        assert_eq!(
            both(&problem("zones_differ", None), None, NONE),
            [
                Some("give the date-times one zone, as one vector: `.POSIXct(unlist(x), tz = attr(x[[1]], \"tzone\"))`".into()),
                Some("give the date-times one zone, as one vector".into()),
            ]
        );
        // The repairs of a zone outside the database name the nearest zone
        // that the problem holds.
        let zone = |nearest: Option<&str>| {
            problem(
                "zone_unknown",
                Some(Problem::KnownZone {
                    nearest: nearest.map(str::to_string),
                }),
            )
        };
        let paris = one(zone(Some("Europe/Paris")), None, NONE, &RSyntax);
        assert_eq!(
            paris,
            Some(crate::diagnostic::relations::zone_repairs_text(
                Some("Europe/Paris"),
                &RSyntax
            ))
        );
        assert_ne!(paris, one(zone(None), None, NONE, &RSyntax));
        // A factor's missing code: the factor type's argument, in each syntax.
        let code = problem("missing_value", Some(Problem::PresentCode));
        assert_eq!(
            both(&code, None, NONE),
            [
                Some("admit a missing code with `allow_missing = TRUE` in the factor type".into()),
                Some("admit a missing code with `allow_missing = true` in the factor type".into()),
            ]
        );
    }

    /// Each suggestion that the object given decides, from its facts.
    #[test]
    fn the_object_given_decides_the_suggestion_of_a_factor_and_texts() {
        let ordered = GivenFacts {
            factor: Some(GivenFactor { ordered: true }),
            ..Default::default()
        };
        let unordered = GivenFacts {
            factor: Some(GivenFactor { ordered: false }),
            ..Default::default()
        };
        let want_unordered = kind(
            "type_mismatch",
            ValueKind::Factor {
                ordered: Some(false),
            },
        );
        let want_ordered = kind(
            "type_mismatch",
            ValueKind::Factor {
                ordered: Some(true),
            },
        );
        assert_eq!(
            both(&want_unordered, Some(ordered.clone()), NONE),
            [
                Some("remove the order with `factor(x, ordered = FALSE)`".into()),
                Some("remove the order".into()),
            ]
        );
        assert_eq!(
            one(want_ordered, Some(unordered.clone()), NONE, &RSyntax).as_deref(),
            Some("order the levels as they stand with `as.ordered()`")
        );
        assert_eq!(
            both(
                &kind("type_mismatch", ValueKind::Character),
                Some(unordered),
                NONE
            ),
            [
                Some("give the factor's labels with `as.character()`".into()),
                Some("give the factor's labels".into()),
            ]
        );
        let texts = GivenFacts {
            character: true,
            ..Default::default()
        };
        assert_eq!(
            one(
                kind("type_mismatch", ValueKind::Factor { ordered: None }),
                Some(texts.clone()),
                NONE,
                &RSyntax
            )
            .as_deref(),
            Some("make a factor of its levels in their order with `factor(x, levels = )`")
        );
        let table = GivenContext {
            table: true,
            ..NONE
        };
        assert_eq!(
            one(
                kind("type_mismatch", ValueKind::Double),
                Some(texts.clone()),
                table,
                &RSyntax
            )
            .as_deref(),
            Some("read the texts as their types with `r8set_types()`")
        );
        // A column of texts where texts are declared takes none.
        assert_eq!(
            one(
                kind("type_mismatch", ValueKind::Character),
                Some(texts),
                table,
                &RSyntax
            ),
            None
        );
    }

    /// The attributes that leave the values: their removal by the host's
    /// statements, or by `remove_attributes = TRUE` within `conform()`; a
    /// data frame of another class of table as a plain one.
    #[test]
    fn the_object_given_decides_the_removal_of_its_attributes() {
        let attributes = |names: &[&str], removable: bool| {
            problem(
                "unknown_attributes",
                Some(Problem::Attributes(HostAttributes {
                    attributes: names.iter().map(|n| HostAttribute::new(*n)).collect(),
                    removable,
                })),
            )
        };
        let given = Some(GivenFacts::default());
        assert_eq!(
            both(&attributes(&["names"], true), given.clone(), NONE),
            [
                Some("remove the names with `unname(x)`".into()),
                Some("remove the names".into()),
            ]
        );
        assert_eq!(
            one(attributes(&["a", "b"], true), given.clone(), NONE, &RSyntax).as_deref(),
            Some("remove the attributes with `attributes(x)[c(\"a\", \"b\")] <- NULL`")
        );
        let conform = GivenContext {
            conform: true,
            ..NONE
        };
        assert_eq!(
            one(
                attributes(&["row.names"], true),
                given.clone(),
                conform,
                &RSyntax
            )
            .as_deref(),
            Some("remove the row names with `remove_attributes = TRUE` in `r8conform()`")
        );
        let frame = GivenFacts {
            data_frame: true,
            ..Default::default()
        };
        assert_eq!(
            one(attributes(&["class"], false), Some(frame), NONE, &RSyntax).as_deref(),
            Some("keep the columns as a plain data frame with `as.data.frame(x)`")
        );
        // Attributes that make another kind of object take no removal.
        assert_eq!(
            one(attributes(&["dim"], false), given.clone(), NONE, &RSyntax),
            None
        );
        assert_eq!(
            one(
                problem("unknown_field", None),
                given.clone(),
                conform,
                &RSyntax
            )
            .as_deref(),
            Some(
                "drop the members that are not fields with `drop_members = TRUE` in `r8conform()`"
            )
        );
        assert_eq!(
            one(problem("unknown_field", None), given, NONE, &RSyntax),
            None
        );
    }

    /// The nouns of a removal of attributes.
    #[test]
    fn a_removal_names_what_it_removes() {
        let cases: [(Vec<HostAttribute>, &str); 6] = [
            (vec![HostAttribute::new("names")], "names"),
            (vec![HostAttribute::new("row.names")], "row names"),
            (
                vec![HostAttribute::of("names", "dimnames")],
                "names of the dimnames",
            ),
            (vec![HostAttribute::bit("S4")], "S4 bit"),
            (vec![HostAttribute::new("label")], "attribute"),
            (
                vec![HostAttribute::new("a"), HostAttribute::new("b")],
                "attributes",
            ),
        ];
        for (found, noun) in cases {
            assert_eq!(removal_noun(&found), noun, "{found:?}");
        }
    }

    /// Without an object given, a problem whose suggestion the object decides
    /// takes none.
    #[test]
    fn no_object_given_takes_no_suggestion_of_the_object() {
        let e = kind("type_mismatch", ValueKind::Integer);
        assert_eq!(suggestions_of_given(&[e], &[], &NONE, &RSyntax), vec![None]);
    }

    /// The closing line of the flags names each column's flags within
    /// `types`, or the type of `calc()`, and leaves out the NaN of a date.
    #[test]
    fn the_flags_closing_names_each_column_s_flags() {
        let at = |code: &'static str, column: &str| ValueError {
            code,
            path: format!("/{column}/0"),
            problem: Some(Problem::Number),
            ..Default::default()
        };
        let errors = [at("nan_value", "a"), at("nan_value", "b")];
        assert_eq!(
            flags_closing(&errors, false, &RSyntax).as_deref(),
            Some(
                "`allow_missing = TRUE` in the type of `a` and `allow_missing = TRUE` in the type of `b` in `types` admits these values"
            )
        );
        assert_eq!(
            flags_closing(&errors, true, &RSyntax).as_deref(),
            Some("the type of calc(expr, type = ) admits these values with `allow_missing = TRUE`")
        );
        let date = ValueError {
            code: "nan_value",
            path: "/d/0".into(),
            problem: Some(Problem::Kind {
                kind: ValueKind::Date,
                form: None,
            }),
            ..Default::default()
        };
        assert!(is_time_nan(&date));
        assert_eq!(flags_closing(&[date], false, &RSyntax), None);
    }
}

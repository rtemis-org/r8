//! The messages of an argument of a declaration function that does not build
//! ([`BuildError`]), each read from its facts by its code.
//!
//! A host raises each from the [`BuildError`] that the core's builder returns
//! ([`super::Message`]); [`from_facts()`] reads the error from the facts that
//! a host names, as every other message of the catalog.

use super::{Fact, FactError, FactSource};
use crate::diagnostic::facts::{Takes, WrongKind};
use crate::diagnostic::relations::Relation;
use crate::diagnostic::{Cause, Diagnostic, Received};
use crate::ir::Number;
use crate::ir::build::{BuildError, NaRmMistake};
use crate::problem::Syntax;
use crate::rules::read::{Kind, PathFound, ReadFault, TagFound};

/// The codes of [`BuildError`] that the core words from the facts that a host
/// names: every code but the five that a host words as the record of a
/// relation or of an argument of the wrong kind, with the argument it received
/// (`pattern_invalid`, `zone_unknown`, `factor_levels_missing`,
/// `not_character_type`, and `not_field_type`);
/// `elementwise_condition_missing` and `rule_closure`, whose suggestions are trees of
/// the dialect that a host's reader builds; and those of
/// [`crate::ir::FileFault`], which no host names, since none declares a file
/// or a directory.
pub const KEYS: &[&str] = &[
    "number_invalid",
    "integer_invalid",
    "count_invalid",
    "bounds_twice",
    "flag_invalid",
    "numbers_not_finite",
    "string_invalid",
    "string_missing",
    "levels_empty",
    "level_repeated",
    "length_bounds_reversed",
    "compute_with_context",
    "rule_constant_invalid",
    "rule_array_not_literal",
    "rule_array_na",
    "variant_name_not_string",
    "strings_invalid",
    "rule_id_invalid",
    "rule_description_invalid",
    "rule_operand_invalid",
    "rule_callee_invalid",
    "variant_of_with_fields",
    "variant_of_with_rules",
    "variant_rules_without_fields",
    "variant_of_invalid",
    "rule_indexes_field",
    "rule_braces_not_one_expression",
    "unknown_rule_function",
    "rule_compares_na",
    "rule_compares_nan",
    "rule_coalesce_spelling",
    "rule_coalesce_misplaced",
    "rule_na_rm",
    "unknown_rule_argument",
    "default_not_value",
    "column_outside_table",
    "variant_invalid",
    "rule_operation",
    "rule_operator",
    "rule_truncated_remainder",
    "rule_operands_form",
    "rule_path",
    "rule_number",
];

/// The error of the code `key` from the facts that `src` gives: the argument
/// `arg` of an argument's error, the code's other facts by their names in the
/// variant, and the members of the reader's [`ReadFault`] for a code of
/// [`crate::rules::READ_CODES`] ([`read_fault`]). A host's fact `function`
/// names the function that refused, so the function of a rule is the fact
/// and the member `rule_function`.
fn read(key: &str, src: &dyn FactSource) -> Result<BuildError, FactError> {
    let text = |name: &str| String::read(src, name);
    let arg = || text("arg");
    Ok(match key {
        "number_invalid" => BuildError::NotOneNumber { arg: arg()? },
        "integer_invalid" => BuildError::NotInteger { arg: arg()? },
        "count_invalid" => BuildError::NotCount { arg: arg()? },
        "bounds_twice" => BuildError::BothBounds {
            inclusive: text("inclusive")?,
            exclusive: text("exclusive")?,
        },
        "flag_invalid" => BuildError::NotFlag { arg: arg()? },
        "numbers_not_finite" => BuildError::NotFinite { arg: arg()? },
        "string_invalid" => BuildError::NotOneString { arg: arg()? },
        "string_missing" => BuildError::MissingString { arg: arg()? },
        "levels_empty" => BuildError::LevelsEmpty,
        "level_repeated" => BuildError::LevelDuplicate {
            level: text("level")?,
        },
        "length_bounds_reversed" => BuildError::LengthOrder,
        "compute_with_context" => BuildError::ComputeContext,
        "rule_constant_invalid" => BuildError::Constant,
        "rule_array_not_literal" => BuildError::ArrayLiteral,
        "rule_array_na" => BuildError::ArrayMissing,
        "variant_name_not_string" => BuildError::VariantName,
        "strings_invalid" => BuildError::NotStrings { arg: arg()? },
        "rule_id_invalid" => BuildError::RuleId,
        "rule_description_invalid" => BuildError::RuleDescription,
        "rule_operand_invalid" => BuildError::RuleOperand {
            expr: text("expr")?,
        },
        "rule_callee_invalid" => BuildError::RuleCallee {
            expr: text("expr")?,
        },
        "variant_of_with_fields" => BuildError::VariantOfFields,
        "variant_of_with_rules" => BuildError::VariantOfRules,
        "variant_rules_without_fields" => BuildError::VariantRulesWithoutFields,
        "variant_of_invalid" => BuildError::VariantOf,
        "rule_indexes_field" => BuildError::RuleIndex {
            expr: text("expr")?,
        },
        "rule_braces_not_one_expression" => BuildError::Braces {
            count: usize::try_from(i64::read(src, "count")?)
                .map_err(|_| FactError::new(key, "count", super::FactProblem::NotNumber))?,
        },
        "unknown_rule_function" => BuildError::UnknownFunction {
            name: text("name")?,
            nearest: Option::<String>::read(src, "nearest")?,
            written: None,
        },
        "rule_compares_na" => BuildError::MissingComparison {
            expr: text("expr")?,
        },
        "rule_compares_nan" => BuildError::NanComparison {
            expr: text("expr")?,
        },
        "rule_coalesce_spelling" => BuildError::CoalesceSpelling {
            readings: Vec::<String>::read(src, "readings")?,
        },
        "rule_coalesce_misplaced" => BuildError::CoalesceMisplaced {
            value: text("value")?,
            is_constant: src.flag("is_constant")?,
            reading: text("reading")?,
        },
        "rule_na_rm" => BuildError::NaRm {
            rule_function: text("rule_function")?,
            mistake: NaRmMistake::from_name(&text("mistake")?)
                .ok_or_else(|| FactError::new(key, "mistake", super::FactProblem::Unknown))?,
            name: Option::<String>::read(src, "name")?,
        },
        "unknown_rule_argument" => BuildError::RuleArgument {
            rule_function: text("rule_function")?,
            argument: text("argument")?,
        },
        "default_not_value" => BuildError::DefaultNotValue,
        "column_outside_table" => BuildError::ColumnOutsideTable,
        "variant_invalid" => BuildError::NotVariant {
            name: text("name")?,
        },
        code if crate::rules::READ_CODES.contains(&code) => {
            BuildError::Rule(read_fault(code, src)?)
        }
        _ => return Err(FactError::new(key, "key", super::FactProblem::Unknown)),
    })
}

/// The reader's refusal of the code `code` from its facts: `members`, the
/// number of an object's members (`rule_operation`); `operator`, and
/// `operand` where the operator is `var` (`rule_operator`); `operator`,
/// `found`, the kind of the value in place of the array, and `operand`
/// (`rule_operands_form`); `found` and `position`, or, where `found` is
/// empty, `name`, one name or none for a path of no name (`rule_path`); and
/// `tag`, the number of `{"$integer": n}`, or, where `tag` is empty, `found`,
/// the kind of `n`, or `number` where `found` is empty as well
/// (`rule_number`). A fact `found` or `tag` is empty where the host gives no
/// value, a missing value, or an empty string ([`FactSource::optional_string`]);
/// the fact `name` is empty where the host gives no value, since an empty
/// string is a name, `a$""`.
fn read_fault(code: &str, src: &dyn FactSource) -> Result<ReadFault, FactError> {
    let text = |name: &str| String::read(src, name);
    let optional = |name: &str| Option::<String>::read(src, name);
    let kind = |name: &str| -> Result<Kind, FactError> {
        let k = text(name)?;
        Kind::parse(&k).ok_or_else(|| FactError::new(code, name, super::FactProblem::Unknown))
    };
    let count = |name: &str| -> Result<usize, FactError> {
        usize::try_from(i64::read(src, name)?)
            .map_err(|_| FactError::new(code, name, super::FactProblem::NotNumber))
    };
    Ok(match code {
        "rule_operation" => ReadFault::Members(count("members")?),
        "rule_operator" => match text("operator")?.as_str() {
            "var" => ReadFault::Var(src.one_string("operand")?),
            op => ReadFault::operator(op),
        },
        "rule_truncated_remainder" => ReadFault::TruncatedRemainder,
        "rule_operands_form" => ReadFault::OperandsForm {
            operator: text("operator")?,
            found: kind("found")?,
            operand: src.one_string("operand")?,
        },
        "rule_path" => ReadFault::Path(match optional("found")? {
            Some(_) => PathFound::NotName {
                kind: kind("found")?,
                position: count("position")?,
            },
            None => match src.strings("name")?.as_mut_slice() {
                [] => PathFound::Empty,
                [n] => PathFound::Name(std::mem::take(n)),
                names => {
                    let n = names.len() as u64;
                    return Err(FactError::new(code, "name", super::FactProblem::Values(n)));
                }
            },
        }),
        _ => match (optional("tag")?, optional("found")?) {
            (Some(t), _) => ReadFault::IntegerTag(TagFound::Number(
                (t.parse().map(Number::I64))
                    .or_else(|_| t.parse().map(Number::U64))
                    .or_else(|_| t.parse().map(Number::F64))
                    .map_err(|_| FactError::new(code, "tag", super::FactProblem::NotNumber))?,
            )),
            (None, Some(_)) => ReadFault::IntegerTag(TagFound::Kind(kind("found")?)),
            (None, None) => {
                let number = text("number")?;
                let whole = number
                    .parse::<i128>()
                    .map_err(|_| FactError::new(code, "number", super::FactProblem::Unknown))?;
                ReadFault::Whole(whole)
            }
        },
    })
}

/// The record of the message `key`, a code of [`KEYS`], from the facts that
/// `src` gives, in the syntax `s`; `None` for another key.
pub fn from_facts(
    key: &str,
    src: &dyn FactSource,
    s: &dyn Syntax,
) -> Option<Result<Diagnostic, FactError>> {
    KEYS.contains(&key)
        .then(|| read(key, src).map(|e| Diagnostic::message_given(&e, src.received(), s)))
}

/// How a host describes the arguments of a call that a builder refuses, each by
/// its name.
pub trait Described {
    /// The argument `name`: its kind, its class, and its sizes.
    fn received(&self, name: &str) -> Received;
    /// [`Described::received`], with the text of an argument of one element.
    fn given(&self, name: &str) -> Received {
        self.received(name)
    }
}

/// `(error, function, arguments, syntax) -> record`: the refusal of an argument
/// of the type constructor `function`, a qualified name such as
/// `R8::type_posixct`, or of a declaring function, which its builder refused with
/// `e`. The record names the argument and what it received: a field type of the
/// wrong kind (`not_field_type`), keys that are not a character type
/// (`not_character_type`), a zone that the database does not name
/// (`zone_unknown`), `type_factor()` without levels (`factor_levels_missing`), a
/// pattern that does not compile (`pattern_invalid`), and otherwise the message of
/// `e`.
pub fn refusal(
    e: &BuildError,
    function: &str,
    arguments: &dyn Described,
    s: &dyn Syntax,
) -> Diagnostic {
    let wrong = |argument: &str, takes| {
        WrongKind {
            argument: argument.into(),
            takes,
            received: arguments.received(argument),
        }
        .record(s)
    };
    match e {
        BuildError::NotFieldType => wrong("type", Takes::FieldType),
        BuildError::Keys => wrong("keys", Takes::CharacterType),
        BuildError::Zone { zone, nearest } => Diagnostic::refusal(
            &Relation::ZoneUnknown {
                function: function.to_string(),
                argument: "zone".into(),
                of_values: false,
                zone: zone.clone(),
                nearest: nearest.clone(),
                received: arguments.received("zone"),
            },
            s,
        ),
        BuildError::LevelsMissing => Diagnostic::refusal(
            &Relation::FactorLevelsMissing {
                received: arguments.received("levels"),
            },
            s,
        ),
        BuildError::Pattern { pattern, error } => {
            let mut d = Diagnostic::refusal(
                &Relation::PatternInvalid {
                    argument: "pattern".into(),
                    pattern: pattern.clone(),
                    received: arguments.received("pattern"),
                },
                s,
            );
            d.cause = Some(Cause {
                code: None,
                headline: error.clone(),
            });
            d
        }
        e => Diagnostic::message_given(e, e.argument().map(|a| arguments.given(a)), s),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// The refusal of an argument of a constructor names what the host describes, a
    /// relation's record as well as a requirement's.
    #[test]
    fn a_refusal_states_the_argument_that_the_host_describes() {
        use crate::diagnostic::Object;
        use crate::problem::PythonSyntax;
        struct Number;
        impl Described for Number {
            fn received(&self, _name: &str) -> Received {
                Received::of(Object::Number)
            }
        }
        let arg = || "nrow".to_string();
        for (e, code, argument) in [
            (BuildError::NotFieldType, "not_field_type", "`type`"),
            (BuildError::Keys, "not_character_type", "`keys`"),
            (
                BuildError::NotCount { arg: arg() },
                "count_invalid",
                "`nrow`",
            ),
        ] {
            let d = refusal(&e, "R8::type_matrix", &Number, &PythonSyntax);
            assert_eq!(d.code, code);
            let text = d.render(&PythonSyntax);
            assert!(text.starts_with(argument), "{text}");
            assert!(text.contains("a number"), "{text}");
        }
    }

    /// The keys are the codes of [`BuildError`] but the five that a host
    /// words as another record and the two whose facts are trees, and those of [`crate::ir::FileFault`]; the reader's
    /// codes are among them.
    #[test]
    fn the_keys_are_the_codes_worded_by_the_core() {
        let records = [
            "pattern_invalid",
            "zone_unknown",
            "factor_levels_missing",
            "not_character_type",
            "not_field_type",
            "elementwise_condition_missing",
            "rule_closure",
        ];
        let records: Vec<&str> = (records.into_iter())
            .chain(crate::ir::FileFault::CODES)
            .collect();
        let mut want: Vec<&str> = BuildError::CODES
            .into_iter()
            .filter(|c| !records.contains(c))
            .collect();
        let mut got = KEYS.to_vec();
        want.sort_unstable();
        got.sort_unstable();
        assert_eq!(got, want);
        for c in crate::rules::READ_CODES {
            assert!(KEYS.contains(&c) || records.contains(&c), "`{c}`");
        }
    }
}

//! The messages of an argument of a declaration function that does not build
//! ([`BuildError`]), each read from its facts by its code.
//!
//! A host raises each from the [`BuildError`] that the core's builder returns
//! ([`super::Message`]); [`from_facts()`] reads the error from the facts that
//! a host names, as every other message of the catalog.
//!
//! spec: R8/cleanup#typed-messages

use super::{Fact, FactError, FactSource};
use crate::diagnostic::Diagnostic;
use crate::ir::Number;
use crate::ir::build::{BuildError, NaRmMistake};
use crate::problem::Syntax;
use crate::rules::read::{Kind, PathFound, ReadFault, TagFound};

/// The codes of [`BuildError`] that the core words from the facts that a host
/// names: every code but the five that a host words as the record of a
/// relation or of an argument of the wrong kind, with the argument it received
/// (`pattern_invalid`, `zone_unknown`, `factor_levels_missing`,
/// `not_character_type`, and `not_field_type`), and
/// `elementwise_condition_missing`, whose suggestion is a tree of the dialect
/// that R's reader builds ([`crate::ir::build::function_call`]).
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
    "rule_constant_infinite",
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
    "rule_na_rm",
    "unknown_rule_argument",
    "default_not_value",
    "column_outside_table",
    "variant_invalid",
    "int64_text_invalid",
    "json_ir_text_invalid",
    "json_ir_not_json",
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
        "rule_constant_infinite" => BuildError::InfiniteConstant,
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
        },
        "rule_compares_na" => BuildError::MissingComparison {
            expr: text("expr")?,
        },
        "rule_na_rm" => BuildError::NaRm {
            rule_function: text("rule_function")?,
            mistake: NaRmMistake::from_name(&text("mistake")?)
                .ok_or_else(|| FactError::new(key, "mistake", super::FactProblem::Unknown))?,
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
        "int64_text_invalid" => BuildError::Int64,
        "json_ir_text_invalid" => BuildError::JsonIr { detail: None },
        "json_ir_not_json" => BuildError::JsonIr {
            detail: Some(text("detail")?),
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
                match number.parse::<i128>() {
                    Ok(w) => ReadFault::Whole(w),
                    Err(_) => ReadFault::NotFinite(number.parse::<f64>().map_err(|_| {
                        FactError::new(code, "number", super::FactProblem::Unknown)
                    })?),
                }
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
        .then(|| read(key, src).map(|e| Diagnostic::message(&e, s)))
}

#[cfg(test)]
mod tests {
    use super::*;

    /// The keys are the codes of [`BuildError`] but the five that a host
    /// words as another record and the one whose fact is a tree, and the
    /// reader's codes among them.
    #[test]
    fn the_keys_are_the_codes_worded_by_the_core() {
        let records = [
            "pattern_invalid",
            "zone_unknown",
            "factor_levels_missing",
            "not_character_type",
            "not_field_type",
            "elementwise_condition_missing",
        ];
        let mut want: Vec<&str> = BuildError::CODES
            .into_iter()
            .filter(|c| !records.contains(c))
            .collect();
        let mut got = KEYS.to_vec();
        want.sort_unstable();
        got.sort_unstable();
        assert_eq!(got, want);
        for c in crate::rules::READ_CODES {
            assert!(KEYS.contains(&c), "`{c}`");
        }
    }
}

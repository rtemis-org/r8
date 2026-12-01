//! The declared types of the arguments of R8's functions that hold one value.
//!
//! Each such argument has an R8 field type, which a host checks with the core's
//! validator as it checks a typed function's parameter; a host names the type
//! of an argument by its key, such as `"flag"` for `TRUE` or `FALSE`
//! ([`field_type`]). A value that the type does not take is refused with the
//! record of a call's arguments, `value_problems_argument`, and an option's
//! value with that of options, `value_problems_option`. Arguments that pass
//! their types and conflict break a rule over the call's arguments, which
//! [`rules`] declares for each function, as `new_function(rules = )` declares
//! rules over a typed function's parameters.
//!
//! spec: R8/class-system#declaring-types-in-r

use crate::ir::{Bound, CharacterType, FieldDef, FieldType, IntegerType, RuleDef};

/// The keys of the declared types, in the order of [`field_type`].
pub const KEYS: [&str; 17] = [
    "flag",
    "threads",
    "count",
    "string",
    "optional_string",
    "strings",
    "field_names",
    "column_names",
    "distinct_strings",
    "compression",
    "declaration",
    "clean_style",
    "output_type",
    "html_style",
    "role",
    "math",
    "table_style",
];

/// An integer at least `min`.
fn at_least(min: i32) -> FieldType {
    FieldType::Integer(IntegerType {
        lower: Some(Bound::inclusive(min)),
        ..IntegerType::default()
    })
}

/// A string.
fn string() -> FieldType {
    FieldType::Character(CharacterType::default())
}

/// A string of `values`.
fn one_of(values: &[&str]) -> FieldType {
    FieldType::Character(CharacterType {
        values: Some(values.iter().map(|v| Box::from(*v)).collect()),
        ..CharacterType::default()
    })
}

/// A vector of strings, distinct where `unique` holds.
fn strings(unique: bool) -> FieldType {
    FieldType::Vec {
        element: Box::new(string()),
        min_length: None,
        max_length: None,
        unique,
    }
}

/// `type_option(T)`.
fn option(inner: FieldType) -> FieldType {
    FieldType::Option {
        inner: Box::new(inner),
    }
}

/// The declared type of the key `key`:
///
/// - `flag`, `TRUE` or `FALSE`: `type_logical()`;
/// - `threads`, the threads of a call, `NULL` for the default:
///   `type_option(type_integer(min = 1L))`;
/// - `count`, a whole number at least 0: `type_integer(min = 0L)`;
/// - `string`, one string: `type_character()`, and `optional_string`,
///   `type_option()` of it;
/// - `strings`, such as the paths of files, `field_names`, the names of a
///   value's fields, and `column_names`, the names of a table's columns:
///   `type_vec(type_character())`; and `distinct_strings`, such as the names of
///   distinct columns: `type_vec(type_character(), unique = TRUE)`;
/// - `compression`, a compression of a file: `"gzip"`, `"none"`, `"bzip2"`,
///   or `"xz"`;
/// - `declaration`, the declarations that a document reads: `"registered"`
///   or `"any"`;
/// - `clean_style`, a style of clean names ([`crate::name::clean::Style`]);
/// - `output_type`, an output type of text: `"plain"`, `"ansi"`, `"html"`,
///   or `"markdown"`; `html_style`, the style of HTML: `"inline"` or
///   `"classes"`; and `role`, a role of text ([`crate::text::ALL_ROLES`]);
/// - the options `math`, the library of R8's expressions: `"platform"` or
///   `"portable"` ([`crate::math::MathLibrary`]); and `table_style`, the
///   style of a printed table: `"box"` or `"grid"`.
pub fn field_type(key: &str) -> Option<FieldType> {
    Some(match key {
        "flag" => FieldType::Logical,
        "threads" => option(at_least(1)),
        "count" => at_least(0),
        "string" => string(),
        "optional_string" => option(string()),
        "strings" | "field_names" | "column_names" => strings(false),
        "distinct_strings" => strings(true),
        "compression" => one_of(&["gzip", "none", "bzip2", "xz"]),
        "declaration" => one_of(&["registered", "any"]),
        "clean_style" => {
            let names: Vec<&str> = crate::name::clean::Style::ALL
                .iter()
                .map(|(n, _)| *n)
                .collect();
            one_of(&names)
        }
        "output_type" => one_of(&["plain", "ansi", "html", "markdown"]),
        "html_style" => one_of(&["inline", "classes"]),
        "role" => {
            let names: Vec<&str> = crate::text::ALL_ROLES.iter().map(|r| r.name()).collect();
            one_of(&names)
        }
        "math" => one_of(&["platform", "portable"]),
        "table_style" => one_of(&["box", "grid"]),
        _ => return None,
    })
}

/// The rules over a function's arguments, and the arguments that they read,
/// as the fields of their scope.
#[derive(Debug, Clone, PartialEq)]
pub struct ArgumentRules {
    /// The arguments that the rules read, with their declared types.
    pub fields: Vec<FieldDef>,
    /// The rules.
    pub rules: Vec<RuleDef>,
}

/// The rules over the arguments of the function `function`, by its qualified
/// name, where it declares any:
///
/// - `R8::to_raven`, the rule `rownames_both`: `rownames_to` keeps the row
///   names in a column, or `drop_rownames` drops them;
/// - `R8::format`, the methods of `format()` of R8's text, the rule
///   `html_style_of_html`: `html_style` applies to the output type `"html"`
///   only.
pub fn rules(function: &str) -> Option<ArgumentRules> {
    let doc = match function {
        "R8::to_raven" => serde_json::json!({
            "fields": [
                {"name": "rownames_to", "type": {"kind": "option", "inner": {"kind": "character"}}},
                {"name": "drop_rownames", "type": {"kind": "logical"}}
            ],
            "rules": [{
                "id": "rownames_both",
                "invariant": {"or": [
                    {"is_null": [{"var": "rownames_to"}]},
                    {"!": [{"var": "drop_rownames"}]}
                ]},
                "message": "`rownames_to` keeps the row names in a column, or `drop_rownames` drops them."
            }]
        }),
        "R8::format" => serde_json::json!({
            "fields": [
                {"name": "html_style", "type": {"kind": "option", "inner": {"kind": "character"}}},
                {"name": "output_type", "type": {"kind": "character"}}
            ],
            "rules": [{
                "id": "html_style_of_html",
                "invariant": {"or": [
                    {"is_null": [{"var": "html_style"}]},
                    {"===": [{"var": "output_type"}, "html"]}
                ]},
                "message": "`html_style` applies to the output type \"html\" only."
            }]
        }),
        _ => return None,
    };
    let fields = serde_json::from_value(doc["fields"].clone()).ok()?;
    let rules = serde_json::from_value(doc["rules"].clone()).ok()?;
    Some(ArgumentRules { fields, rules })
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Every key names a type, and no other key does.
    #[test]
    fn each_key_names_a_type() {
        for k in KEYS {
            assert!(field_type(k).is_some(), "`{k}`");
        }
        assert!(field_type("nope").is_none());
    }

    /// The rules of a function read back from their declaration.
    #[test]
    fn a_function_declares_its_rules_over_arguments() {
        for f in ["R8::to_raven", "R8::format"] {
            let r = rules(f).expect("the rules of the function");
            assert_eq!(r.fields.len(), 2);
            assert_eq!(r.rules.len(), 1);
        }
        assert!(rules("R8::select").is_none());
    }
}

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

use crate::ir::{
    Bound, CharacterType, DoubleType, FieldDef, FieldType, IntegerType, Mirrored, RuleDef,
};
use crate::rules::{CompiledRule, DocumentSet};
use std::sync::Arc;

/// The keys of the declared types, in the order of [`field_type`].
pub const KEYS: [&str; 26] = [
    "flag",
    "bound",
    "integer_bound",
    "length",
    "lengths",
    "numbers",
    "integer_numbers",
    "threads",
    "count",
    "bytes",
    "string",
    "strings",
    "field_names",
    "column_names",
    "distinct_strings",
    "column_groups",
    "levels",
    "compression",
    "declaration",
    "output_type",
    "html_style",
    "role",
    "math",
    "table_style",
    "string_writes",
    "setting",
];

/// An integer, of at least `min` where given, that admits whole doubles
/// (`whole_doubles`): `5` for `5L` is stored as an integer without a message,
/// as the declaration states.
fn integer(min: Option<i32>) -> FieldType {
    FieldType::Integer(IntegerType {
        min,
        whole_doubles: true,
        ..IntegerType::default()
    })
}

/// A finite double from `lo` to `hi`, both included where given, that admits
/// integers (`integers`): `1L` for `1` is stored as a double without a message.
fn double_from(lo: Option<f64>, hi: Option<f64>) -> FieldType {
    FieldType::Double(DoubleType {
        lower: lo.map(Bound::inclusive),
        upper: hi.map(Bound::inclusive),
        integers: true,
        ..DoubleType::default()
    })
}

/// A vector of `element`.
fn vec_of(element: FieldType) -> FieldType {
    FieldType::Vec {
        element: Box::new(element),
        min_length: None,
        max_length: None,
        unique: false,
    }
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

/// The declared type of the key `key`. Every integer type admits whole
/// doubles (`whole_doubles = TRUE`), and every double type integers
/// (`integers = TRUE`), so that `limit = 5` and `min = 0L` are stored without
/// a message:
///
/// - `flag`, `TRUE` or `FALSE`: `type_logical()`;
/// - the arguments of the type constructors: `bound`, a bound of
///   `type_double()`, a finite number, `type_double()`; `integer_bound`, a bound
///   of `type_integer()`, `type_integer()`; `length`, a length or a dimension,
///   `type_integer(min = 0L)`; `lengths`, the dimensions of an array,
///   `type_vec(type_integer(min = 0L))`; `numbers`, the values of
///   `type_double()`, `type_vec(type_double())`; and `integer_numbers`, the
///   values of `type_integer()`, `type_vec(type_integer())`;
/// - `threads`, the threads of a call: `type_integer(min = 1L)`; `NULL`, a
///   default that the function decides, is read before the check;
/// - `count`, a whole number at least 0: `type_integer(min = 0L)`, the type of
///   a parameter `verbosity` (`ir::check`);
/// - `bytes`, a number of bytes at least 0, `Inf` for no limit:
///   `type_double(min = 0, infinite = TRUE)`, the setting `memory_limit`;
/// - `string`, one string: `type_character()`;
/// - `strings`, such as the paths of files, `field_names`, the names of a
///   value's fields, and `column_names`, the names of a table's columns:
///   `type_vec(type_character())`; `distinct_strings`, such as the names of
///   distinct columns: `type_vec(type_character(), unique = TRUE)`; and
///   `column_groups`, the groups of columns of an unpivot, each by its name:
///   `type_index_map(type_vec(type_character()))`;
/// - `levels`, the levels of `type_factor()`, at least one, each distinct:
///   `type_vec(type_character(), min_length = 1L, unique = TRUE)`;
/// - `compression`, a compression of a file: `"gzip"`, `"none"`, `"bzip2"`,
///   or `"xz"`;
/// - `declaration`, the declarations that a document reads: `"registered"`
///   or `"any"`;
/// - `output_type`, an output type of text: `"plain"`, `"ansi"`, `"html"`,
///   or `"markdown"`; `html_style`, the style of HTML: `"inline"` or
///   `"classes"`; and `role`, a role of text ([`crate::text::ALL_ROLES`]);
/// - the options `math`, the library of R8's expressions: `"platform"` or
///   `"portable"` ([`crate::math::MathLibrary`]); `table_style`, the style of
///   a printed table: `"box"` or `"grid"`; and `string_writes`, the form in
///   which R's binding writes strings: `"api"` or `"direct"`
///   ([`crate::settings::StringWrites`]);
/// - `setting`, the key of one of R8's settings ([`crate::settings::KEYS`]).
pub fn field_type(key: &str) -> Option<FieldType> {
    Some(match key {
        "flag" => FieldType::Logical,
        "bound" => double_from(None, None),
        "integer_bound" => integer(None),
        "length" => integer(Some(0)),
        "lengths" => vec_of(integer(Some(0))),
        "numbers" => vec_of(double_from(None, None)),
        "integer_numbers" => vec_of(integer(None)),
        "threads" => integer(Some(1)),
        "count" => integer(Some(0)),
        "bytes" => FieldType::Double(DoubleType {
            lower: Some(Bound::inclusive(0.0)),
            infinite: true,
            integers: true,
            ..DoubleType::default()
        }),
        "string" => string(),
        "strings" | "field_names" | "column_names" => strings(false),
        "distinct_strings" => strings(true),
        "column_groups" => FieldType::IndexMap {
            value: Box::new(strings(false)),
            keys: CharacterType::default(),
        },
        "levels" => FieldType::Vec {
            element: Box::new(string()),
            min_length: Some(1),
            max_length: None,
            unique: true,
        },
        "compression" => one_of(&["gzip", "none", "bzip2", "xz"]),
        "declaration" => one_of(&["registered", "any"]),
        "output_type" => one_of(&["plain", "ansi", "html", "markdown"]),
        "html_style" => one_of(&["inline", "classes"]),
        "role" => {
            let names: Vec<&str> = crate::text::ALL_ROLES.iter().map(|r| r.name()).collect();
            one_of(&names)
        }
        "math" => one_of(&["platform", "portable"]),
        "table_style" => one_of(&["box", "grid"]),
        "string_writes" => one_of(&["api", "direct"]),
        "setting" => one_of(&crate::settings::KEYS),
        _ => return None,
    })
}

/// `(key, name, value) -> Checked`: the check of `value`, the argument `name`
/// of a call, against the declared type of the key `key` ([`field_type`]),
/// its problems at the paths below `/name`; `None` for a key that declares no
/// type. spec: R8/cleanup#pythons-refusals
pub fn check<'a, A: crate::access::Access<'a>>(
    key: &str,
    name: &str,
    value: A,
    lookup: &dyn crate::rules::TypeLookup,
) -> Option<crate::validate::Checked> {
    let ty = field_type(key)?;
    let mut cache = crate::validate::RuleCache::default();
    let options = crate::validate::Options::default();
    Some(crate::validate::check_argument_access(
        value, name, &ty, lookup, &mut cache, options,
    ))
}

/// The rules over a function's arguments, and the arguments that they read,
/// as the fields of their scope.
#[derive(Debug)]
pub struct ArgumentRules {
    /// The arguments that the rules read, with their declared types.
    pub fields: Vec<FieldDef>,
    /// The rules.
    pub rules: Vec<RuleDef>,
    /// Each rule compiled in the scope of `fields`, in the order of `rules`;
    /// `None` for a rule that does not compile.
    pub compiled: Vec<Option<Arc<CompiledRule>>>,
}

impl ArgumentRules {
    /// The rules `rules` over the arguments `fields`, compiled. The fields
    /// are of base types, so the compile reads no declaration.
    fn new(fields: Vec<FieldDef>, rules: Vec<RuleDef>) -> Self {
        let none = DocumentSet::default();
        let compiled = rules
            .iter()
            .map(|r| CompiledRule::compile(r, &fields, &none).ok().map(Arc::new))
            .collect();
        ArgumentRules {
            fields,
            rules,
            compiled,
        }
    }
}

/// The rules over the arguments of the function `function`, by its qualified
/// name, where it declares any:
///
/// - `R8::to_raven`, the rule `rownames_both`: `rownames_to` keeps the row
///   names in a column, or `drop_rownames` drops them;
/// - `R8::format`, the methods of `format()` of R8's text, the rule
///   `html_style_of_html`: `html_style` applies to the output type `"html"`
///   only;
/// - the type constructors: `R8::type_double`, one bound of each side
///   (`min_side`, `max_side`); `R8::type_vec`, the least
///   length at most the greatest (`lengths_order`); and `R8::field`, a field
///   filled by `compute` or from the context, not both
///   (`compute_or_context`).
///
/// The rules of each function are built and compiled once for the process.
pub fn rules(function: &str) -> Option<&'static ArgumentRules> {
    static ALL: std::sync::OnceLock<std::collections::HashMap<&'static str, ArgumentRules>> =
        std::sync::OnceLock::new();
    ALL.get_or_init(|| {
        FUNCTIONS
            .iter()
            .filter_map(|f| declared_rules(f).map(|r| (*f, r)))
            .collect()
    })
    .get(function)
}

/// The functions that declare rules over their arguments.
const FUNCTIONS: [&str; 5] = [
    "R8::to_raven",
    "R8::format",
    "R8::type_double",
    "R8::type_vec",
    "R8::field",
];

/// The rules over the arguments of `function`, read from their declaration.
fn declared_rules(function: &str) -> Option<ArgumentRules> {
    if let Some(doc) = constructor_rules(function) {
        let fields = fields_of(&doc["fields"])?;
        let rules = serde_json::from_value(doc["rules"].clone()).ok()?;
        return Some(ArgumentRules::new(fields, rules));
    }
    let doc = match function {
        "R8::to_raven" => serde_json::json!({
            "fields": [
                {"name": "rownames_to", "type": {"kind": "option", "inner": {"kind": "character"}}},
                {"name": "drop_rownames", "type": {"kind": "logical"}}
            ],
            "rules": [{
                "id": "rownames_both",
                "invariant": {"or": [
                    {"is_null": [{"val": ["rownames_to"]}]},
                    {"!": [{"val": ["drop_rownames"]}]}
                ]},
                "description": "`rownames_to` keeps the row names in a column, or `drop_rownames` drops them."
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
                    {"is_null": [{"val": ["html_style"]}]},
                    {"===": [{"val": ["output_type"]}, "html"]}
                ]},
                "description": "`html_style` applies to the output type \"html\" only."
            }]
        }),
        _ => return None,
    };
    let fields = fields_of(&doc["fields"])?;
    let rules = serde_json::from_value(doc["rules"].clone()).ok()?;
    Some(ArgumentRules::new(fields, rules))
}

/// The fields of the forms `v`, which hold no default of a named type.
fn fields_of(v: &serde_json::Value) -> Option<Vec<FieldDef>> {
    let forms: Vec<crate::ir::json::forms::FieldForm> = serde_json::from_value(v.clone()).ok()?;
    (forms.into_iter())
        .map(|f| Mirrored::from_form(f, &crate::rules::NoLookup).ok())
        .collect()
}

/// The field of the argument `name` that may be `NULL`, a number.
fn optional_number(name: &str) -> serde_json::Value {
    serde_json::json!({"name": name, "type": {"kind": "option", "inner": {"kind": "double"}}})
}

/// The rule that one of the arguments `a` and `b` bounds a side.
fn one_side(id: &str, a: &str, b: &str) -> serde_json::Value {
    serde_json::json!({
        "id": id,
        "invariant": {"or": [{"is_null": [{"val": [a]}]}, {"is_null": [{"val": [b]}]}]},
        "description": format!("`{a}` and `{b}` bound the same side; give one of them.")
    })
}

/// The rules over the arguments of a type constructor or of `field()`, as a
/// document of `fields` and `rules`.
fn constructor_rules(function: &str) -> Option<serde_json::Value> {
    let bounds = ["min", "max", "exclusive_min", "exclusive_max"];
    let sides = || {
        vec![
            one_side("min_side", "min", "exclusive_min"),
            one_side("max_side", "max", "exclusive_max"),
        ]
    };
    Some(match function {
        "R8::type_double" => serde_json::json!({
            "fields": bounds.iter().map(|b| optional_number(b)).collect::<Vec<_>>(),
            "rules": sides()
        }),
        "R8::type_vec" => serde_json::json!({
            "fields": [optional_number("min_length"), optional_number("max_length")],
            "rules": [
                {
                    "id": "lengths_order",
                    "invariant": {"or": [
                        {"or": [{"is_null": [{"val": ["min_length"]}]}, {"is_null": [{"val": ["max_length"]}]}]},
                        {"<=": [{"val": ["min_length"]}, {"val": ["max_length"]}]}
                    ]},
                    "description": "`min_length` is at most `max_length`."
                }
            ]
        }),
        "R8::field" => serde_json::json!({
            "fields": [
                {"name": "compute", "type": {"kind": "logical"}},
                {"name": "context", "type": {"kind": "logical"}}
            ],
            "rules": [{
                "id": "compute_or_context",
                "invariant": {"!": [{"and": [{"val": ["compute"]}, {"val": ["context"]}]}]},
                "description": "A field is filled by `compute` or from the `context` of r8resolve(), not both."
            }]
        }),
        _ => return None,
    })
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
        for (f, n) in [
            ("R8::type_double", 2),
            ("R8::type_vec", 1),
            ("R8::field", 1),
        ] {
            let r = rules(f).expect("the rules of the constructor");
            assert_eq!(r.rules.len(), n, "{f}");
        }
        assert!(rules("R8::select").is_none());
        assert!(rules("R8::type_integer").is_none());
    }
}

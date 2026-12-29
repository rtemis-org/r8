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

use crate::diagnostic::Received;
use crate::diagnostic::relations::{ColumnArgument, Relation};
use crate::ir::{
    Bound, CharacterType, DoubleType, FieldDef, FieldType, IntegerType, Logic, Operator, RuleDef,
    build,
};
use crate::name::Name;
use crate::rules::{CompiledRule, DocumentSet};
use std::collections::HashMap;
use std::sync::Arc;

/// The keys of the declared types, in the order of [`field_type`].
pub const KEYS: [&str; 29] = [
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
    "column_names",
    "distinct_strings",
    "column_groups",
    "texts_by_column",
    "missing_codes",
    "levels",
    "compression",
    "declaration",
    "json_sensitive",
    "output_type",
    "html_style",
    "role",
    "math",
    "table_style",
    "string_writes",
    "coefficient",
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

/// A double from `lo` to `hi`, both included where given, that admits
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
///   `type_double()`, `type_double()`, whose constructor refuses an infinity
///   that leaves no finite number; `integer_bound`, a bound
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
///   `type_double(min = 0)`, the setting `memory_limit`;
/// - `string`, one string: `type_character()`;
/// - `strings`, such as the paths of files, and `column_names`, the names of
///   a table's columns:
///   `type_vec(type_character())`; `distinct_strings`, such as the names of
///   distinct columns: `type_vec(type_character(), unique = TRUE)`; and
///   `column_groups`, the groups of columns of an unpivot, each by its name:
///   `type_index_map(type_vec(type_character()))`;
/// - `texts_by_column`, the texts of each column by its name:
///   `type_btree_map(type_vec(type_character()))`, whose problems name an
///   entry by its column;
/// - `missing_codes`, the texts that stand for a missing value:
///   `type_vec(type_character())`;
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
/// - the options of the table operations `how`, `relationship`, `must_match`,
///   `search_direction`, and `bounds`, of a join, `row_order`, of an unpivot, and
///   `coefficient`, of the correlations of columns,
///   each with the names of its enum of [`crate::table`];
/// - the options of the read and the write of a table file `infer_types`,
///   `table_format`, and `encoding`, each with the names of its enum of
///   `rtemis-r8-io`;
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
            integers: true,
            ..DoubleType::default()
        }),
        "string" => string(),
        "strings" | "column_names" | "missing_codes" => strings(false),
        "distinct_strings" => strings(true),
        "column_groups" => FieldType::IndexMap {
            value: Box::new(strings(false)),
            keys: CharacterType::default(),
        },
        "texts_by_column" => FieldType::BtreeMap {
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
        "json_sensitive" => one_of(&["refuse", "write"]),
        "output_type" => one_of(&["plain", "ansi", "html", "markdown"]),
        "html_style" => one_of(&["inline", "classes"]),
        "role" => {
            let names: Vec<&str> = crate::text::ALL_ROLES.iter().map(|r| r.name()).collect();
            one_of(&names)
        }
        "math" => one_of(&["platform", "portable"]),
        "table_style" => one_of(&["box", "grid"]),
        "how" => one_of(&["left", "inner", "right", "full", "semi", "anti"]),
        "relationship" => one_of(&["many_to_one", "one_to_one", "one_to_many", "many_to_many"]),
        "must_match" => one_of(&["none", "x", "y", "both"]),
        "search_direction" => one_of(&["backward", "forward"]),
        "bounds" => one_of(&["[]", "[)", "(]", "()"]),
        "row_order" => one_of(&["row_major", "column_major"]),
        "coefficient" => one_of(&["pearson", "spearman"]),
        "infer_types" => one_of(&["strict", "smart", "none"]),
        "table_format" => one_of(&["csv", "tsv", "parquet"]),
        "encoding" => one_of(&["UTF-8", "latin1", "windows-1252"]),
        "string_writes" => one_of(&["api", "direct"]),
        "setting" => one_of(&crate::settings::KEYS),
        _ => return None,
    })
}

/// `(key, name, value) -> Checked`: the check of `value`, the argument `name`
/// of a call, against the declared type of the key `key` ([`field_type`]),
/// its problems at the paths below `/name`; `None` for a key that declares no
/// type.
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

/// The refusal of a list by column whose elements have the names `names`,
/// `None` or an empty name for an element without one: the first element
/// without a name (`argument_unnamed`), or the first that names the column of
/// another (`name_repeated`), so that each element is the one of its column.
/// `texts` gives the texts of the element at a position, `None` for one that
/// holds no texts, and `received` describes it; both are called for a refusal
/// alone.
pub fn by_column_refusal<'n>(
    argument: ColumnArgument,
    names: impl IntoIterator<Item = Option<&'n str>>,
    texts: &dyn Fn(usize) -> Option<Vec<String>>,
    received: &dyn Fn(usize) -> Received,
) -> Option<Relation> {
    let mut at: HashMap<&str, Vec<usize>> = HashMap::new();
    let mut twice = None;
    for (i, name) in names.into_iter().enumerate() {
        let Some(name) = name.filter(|n| !n.is_empty()) else {
            return Some(Relation::ElementUnnamed {
                argument,
                position: i as u64,
                received: received(i),
            });
        };
        let places = at.entry(name).or_default();
        places.push(i);
        if places.len() == 2 {
            twice = twice.or(Some(name));
        }
    }
    let name = twice?;
    let places = &at[name];
    let all: Option<Vec<_>> = places.iter().map(|i| texts(*i)).collect();
    Some(Relation::ColumnNamedTwice {
        argument,
        name: name.to_string(),
        count: places.len() as u64,
        texts: all.map(|t| t.concat()),
    })
}

/// The rules over a function's arguments, and the arguments that they read,
/// as the fields of their scope.
#[derive(Debug)]
pub struct ArgumentRules {
    /// The arguments that the rules read, with their declared types.
    pub fields: Vec<FieldDef>,
    /// The rules.
    pub rules: Vec<RuleDef>,
    /// Each rule compiled in the scope of `fields`, in the order of `rules`.
    pub compiled: Vec<Arc<CompiledRule>>,
}

impl ArgumentRules {
    /// The rules `rules` over the arguments `fields`, compiled; the first
    /// rule that does not compile is the error. The fields are of base types,
    /// so the compile reads no declaration.
    fn new(fields: Vec<FieldDef>, rules: Vec<RuleDef>) -> Result<Self, Fault> {
        let none = DocumentSet::default();
        let compiled = (rules.iter())
            .map(|r| CompiledRule::compile(r, &fields, &none).map(Arc::new))
            .collect::<Result<_, _>>()
            .map_err(|errors: Vec<crate::rules::RuleError>| {
                let at: Vec<String> = (errors.iter())
                    .map(|e| format!("{} at {}", e.code, e.path))
                    .collect();
                at.join(", ")
            })?;
        Ok(ArgumentRules {
            fields,
            rules,
            compiled,
        })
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
/// Any other function is [`NoArgumentRules`]. The rules of each function are
/// built and compiled once for the process.
pub fn rules(function: &str) -> Result<&'static ArgumentRules, NoArgumentRules> {
    static ALL: std::sync::OnceLock<std::collections::HashMap<&'static str, ArgumentRules>> =
        std::sync::OnceLock::new();
    ALL.get_or_init(|| {
        // R8's own rules are constants, which the test
        // `every_rule_over_arguments_builds_and_compiles` builds and compiles.
        let built = |f: &&'static str| {
            declared_rules(f)
                .unwrap_or_else(|e| panic!("R8's rules over the arguments of `{f}`: {e}"))
                .map(|r| (*f, r))
        };
        FUNCTIONS.iter().filter_map(built).collect()
    })
    .get(function)
    .ok_or_else(|| NoArgumentRules {
        function: function.to_string(),
    })
}

/// A function that declares no rules over its arguments ([`rules`]).
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct NoArgumentRules {
    /// The function's qualified name, as the caller gave it.
    pub function: String,
}

impl std::fmt::Display for NoArgumentRules {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "no rules over the arguments of `{}`", self.function)
    }
}

impl std::error::Error for NoArgumentRules {}

/// The functions that declare rules over their arguments.
const FUNCTIONS: [&str; 5] = [
    "R8::to_raven",
    "R8::format",
    "R8::type_double",
    "R8::type_vec",
    "R8::field",
];

/// The fault of a rule over arguments that R8 declares: a name, a path, or a
/// rule that its builder refuses.
type Fault = Box<dyn std::error::Error>;

/// The field `name` of the type `ty`.
fn field(name: &str, ty: FieldType) -> Result<FieldDef, Fault> {
    Ok(FieldDef::new(Name::new(name)?, ty))
}

/// The field `name` that may be `NULL`, of the type `inner` otherwise.
fn optional(name: &str, inner: FieldType) -> Result<FieldDef, Fault> {
    field(name, build::option(inner)?)
}

/// The value of the argument `name`.
fn arg(name: &str) -> Result<Logic, Fault> {
    Ok(build::path(&[name])?)
}

/// `is_na(name)`: the argument of an atomic type is not given.
fn is_na(name: &str) -> Result<Logic, Fault> {
    Ok(build::call(Operator::IsNa, vec![arg(name)?]))
}

/// `a || b`.
fn or(a: Logic, b: Logic) -> Logic {
    build::call(Operator::Or, vec![a, b])
}

/// The rule `id` that one of the arguments `a` and `b` bounds a side.
fn one_side(id: &str, a: &str, b: &str) -> Result<RuleDef, Fault> {
    let description = format!("`{a}` and `{b}` must not both be given: they bound the same side.");
    Ok(build::rule(
        or(is_na(a)?, is_na(b)?),
        None,
        Some(&description),
        Some(id),
    )?)
}

/// The fields and the rules over the arguments of `function`, built by the
/// typed builders of [`crate::ir::build`]; `None` for a function without
/// rules.
fn declared_rules(function: &str) -> Result<Option<ArgumentRules>, Fault> {
    let character = || FieldType::Character(CharacterType::default());
    let number = || FieldType::Double(DoubleType::default());
    let (fields, rules) = match function {
        "R8::to_raven" => (
            vec![
                optional("rownames_to", character())?,
                field("drop_rownames", build::logical())?,
            ],
            vec![build::rule(
                or(
                    is_na("rownames_to")?,
                    build::call(Operator::Not, vec![arg("drop_rownames")?]),
                ),
                None,
                Some(
                    "`rownames_to` keeps the row names in a column, or `drop_rownames` drops them.",
                ),
                Some("rownames_both"),
            )?],
        ),
        "R8::format" => (
            vec![
                optional("html_style", character())?,
                field("output_type", character())?,
            ],
            vec![build::rule(
                or(
                    is_na("html_style")?,
                    build::call(
                        Operator::StrictEq,
                        vec![arg("output_type")?, Logic::String("html".into())],
                    ),
                ),
                None,
                Some("`html_style` applies to the output type \"html\" only."),
                Some("html_style_of_html"),
            )?],
        ),
        "R8::type_double" => (
            ["min", "max", "exclusive_min", "exclusive_max"]
                .iter()
                .map(|b| optional(b, number()))
                .collect::<Result<_, _>>()?,
            vec![
                one_side("min_side", "min", "exclusive_min")?,
                one_side("max_side", "max", "exclusive_max")?,
            ],
        ),
        "R8::type_vec" => (
            vec![
                optional("min_length", number())?,
                optional("max_length", number())?,
            ],
            vec![build::rule(
                or(
                    or(is_na("min_length")?, is_na("max_length")?),
                    build::call(Operator::Le, vec![arg("min_length")?, arg("max_length")?]),
                ),
                None,
                Some("`min_length` must be at most `max_length`."),
                Some("lengths_order"),
            )?],
        ),
        "R8::field" => (
            vec![
                field("compute", build::logical())?,
                field("context", build::logical())?,
            ],
            vec![build::rule(
                build::call(
                    Operator::Not,
                    vec![build::call(
                        Operator::And,
                        vec![arg("compute")?, arg("context")?],
                    )],
                ),
                None,
                Some("`compute` and `context` must not both be given: each fills the field."),
                Some("compute_or_context"),
            )?],
        ),
        _ => return Ok(None),
    };
    Ok(Some(ArgumentRules::new(fields, rules)?))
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

    /// A list by column is refused at its first element without a name, and
    /// otherwise at the first element whose column another names.
    #[test]
    fn a_list_by_column_names_each_column_once() {
        use crate::diagnostic::Object;
        let texts = |i: usize| (i != 3).then(|| vec![format!("t{i}")]);
        let received = |i: usize| Received::element(Object::Text, "", i as u64);
        let argument = ColumnArgument::NaStringsIn;
        let refused = |names: &[Option<&str>]| {
            by_column_refusal(argument, names.iter().copied(), &texts, &received)
        };
        let named = |name: &str, texts: Option<&[&str]>, count: u64| {
            Some(Relation::ColumnNamedTwice {
                argument,
                name: name.into(),
                count,
                texts: texts.map(|t| t.iter().map(|t| t.to_string()).collect()),
            })
        };
        let unnamed = |position: usize| {
            Some(Relation::ElementUnnamed {
                argument,
                position: position as u64,
                received: received(position),
            })
        };
        assert_eq!(refused(&[]), None);
        assert_eq!(refused(&[Some("a"), Some("b")]), None);
        let given = [Some("a"), Some("b"), Some("a"), Some("b")];
        assert_eq!(refused(&given), named("a", Some(&["t0", "t2"]), 2));
        let given = [Some("a"), Some("b"), Some("c"), Some("b")];
        assert_eq!(refused(&given), named("b", None, 2));
        let given = [Some("a"), Some("a"), Some("a")];
        assert_eq!(refused(&given), named("a", Some(&["t0", "t1", "t2"]), 3));
        assert_eq!(refused(&[Some("a"), Some("")]), unnamed(1));
        assert_eq!(refused(&[Some("a"), Some("a"), None]), unnamed(2));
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
        for function in ["R8::select", "R8::type_integer"] {
            let e = rules(function).expect_err("no rules");
            assert_eq!(
                e.to_string(),
                format!("no rules over the arguments of `{function}`")
            );
        }
    }

    /// Every rule of every function builds and compiles, so that each is
    /// checked at every call.
    #[test]
    fn every_rule_over_arguments_builds_and_compiles() {
        for f in FUNCTIONS {
            let r = declared_rules(f)
                .unwrap_or_else(|e| panic!("{f}: {e}"))
                .unwrap_or_else(|| panic!("{f} declares rules"));
            assert_eq!(r.compiled.len(), r.rules.len(), "{f}");
        }
    }

    /// The typed rules are the rules of their JSON form, so that their print
    /// and their messages hold.
    #[test]
    fn the_typed_rules_are_the_rules_of_their_json_form() {
        use serde_json::json;
        let documents = [
            (
                "R8::to_raven",
                json!([{"id": "rownames_both", "invariant": {"or": [{"is_na": [{"val": ["rownames_to"]}]}, {"!": [{"val": ["drop_rownames"]}]}]}, "description": "`rownames_to` keeps the row names in a column, or `drop_rownames` drops them."}]),
            ),
            (
                "R8::format",
                json!([{"id": "html_style_of_html", "invariant": {"or": [{"is_na": [{"val": ["html_style"]}]}, {"===": [{"val": ["output_type"]}, "html"]}]}, "description": "`html_style` applies to the output type \"html\" only."}]),
            ),
            (
                "R8::type_double",
                json!([
                    {"id": "min_side", "invariant": {"or": [{"is_na": [{"val": ["min"]}]}, {"is_na": [{"val": ["exclusive_min"]}]}]}, "description": "`min` and `exclusive_min` must not both be given: they bound the same side."},
                    {"id": "max_side", "invariant": {"or": [{"is_na": [{"val": ["max"]}]}, {"is_na": [{"val": ["exclusive_max"]}]}]}, "description": "`max` and `exclusive_max` must not both be given: they bound the same side."}
                ]),
            ),
            (
                "R8::type_vec",
                json!([{"id": "lengths_order", "invariant": {"or": [{"or": [{"is_na": [{"val": ["min_length"]}]}, {"is_na": [{"val": ["max_length"]}]}]}, {"<=": [{"val": ["min_length"]}, {"val": ["max_length"]}]}]}, "description": "`min_length` must be at most `max_length`."}]),
            ),
            (
                "R8::field",
                json!([{"id": "compute_or_context", "invariant": {"!": [{"and": [{"val": ["compute"]}, {"val": ["context"]}]}]}, "description": "`compute` and `context` must not both be given: each fills the field."}]),
            ),
        ];
        let opt =
            |n: &str, k: &str| json!({"name": n, "type": {"kind": "option", "inner": {"kind": k}}});
        let flag = |n: &str| json!({"name": n, "type": {"kind": "logical"}});
        let fields = [
            json!([opt("rownames_to", "character"), flag("drop_rownames")]),
            json!([opt("html_style", "character"), {"name": "output_type", "type": {"kind": "character"}}]),
            json!([
                opt("min", "double"),
                opt("max", "double"),
                opt("exclusive_min", "double"),
                opt("exclusive_max", "double")
            ]),
            json!([opt("min_length", "double"), opt("max_length", "double")]),
            json!([flag("compute"), flag("context")]),
        ];
        for ((f, doc), fields) in documents.into_iter().zip(fields) {
            let r = rules(f).expect("the rules");
            let read: Vec<RuleDef> = serde_json::from_value(doc).expect("the rules read");
            assert_eq!(r.rules, read, "{f}");
            let forms: Vec<crate::ir::json::forms::FieldForm> =
                serde_json::from_value(fields).expect("the fields read");
            let read: Vec<FieldDef> = (forms.into_iter())
                .map(|f| {
                    crate::ir::Mirrored::from_form(f, &crate::rules::NoLookup).expect("a field")
                })
                .collect();
            assert_eq!(r.fields, read, "{f}");
        }
    }
}

//! Checked builders of field types and rule expressions, which every host's
//! declaration functions call: `type_double(min = 0)` in R and its Python
//! counterpart build the same [`FieldType`] through [`double`], and report the
//! same [`BuildError`].
//!
//! A host reads its arguments into the typed parameters here and reports an
//! argument it cannot read with the matching [`BuildError`], so that the text
//! of every message lives in this module. The checks of a whole declaration,
//! which need the registry, are [`super::check_type`]'s.

use std::fmt;

use super::{
    Bound, CharacterType, DoubleType, FieldDef, FieldType, FileFault, IntegerType, Logic, Resolve,
    files,
};
use crate::diagnostic::call::CallExpr;
use crate::diagnostic::messages::{
    Message, ReceivedClause, Requirement, Wording, r8_name, string_literal,
};
use crate::message::group_digits;
use crate::name::QualifiedName;
use crate::problem::Syntax;
use crate::rules::read::ReadFault;
use crate::validate::compiled_pattern;

mod body;
pub(crate) mod body_fault;
mod function;
mod generic;
mod generic_def;
mod impl_def;
mod implement;
mod member;
mod method;
mod params;
mod position;
mod produced;
mod refusal;
mod source_fit;
mod steps;
mod struct_def;
mod table_def;
mod trait_def;
mod type_parts;
mod workflow;

pub use body::{Body, Form, Found, GivenArgument, Line, OtherForm};
pub(crate) use body::{generic_method, generic_trait};
pub use function::{
    BodyDispatch, BodySpec, BuiltDeclaration, DeclarationDiagnostic, FunctionSpec, Instruction,
    NamespaceSpec, ReturnUse, check_function, function,
};
pub use generic::{
    GenericIdentity, GenericTarget, KnownAs, RFunction, RFunctionKind, generic_target,
};
pub use generic_def::{GenericSpec, check_generic, generic_def};
pub use impl_def::{ClassMethod, ImplMethodSpec, ImplObserved, ImplSpec, ImplTypes, impl_def};
pub use implement::{
    GivenPosition, ImplementGeneric, ImplementSpec, Implemented, check_table_method, implement,
};
pub use member::Members;
pub use method::{
    DispatchSpec, ImplFormal, ImplFunction, MAX_DISPATCH, MethodParams, MethodSpec, ReturnSpec,
    check_method,
};
pub use params::{
    ArgSpec, Boundary, ConstantKind, DefaultSpec, DefaultValue, Observed, ParamSpec, ParamValue,
    ParamsOf, TextSpec, TypeSpec, check_params,
};
pub use position::{
    HostClassSpec, PositionSpec, S7Class, checked_host_class, position, positions, s7_host_class,
};
#[doc(hidden)]
pub use produced::step_facts;
pub(crate) use produced::{Facts, Produced, ResultRule};
pub(crate) use refusal::ArgumentRefusal;
pub(crate) use steps::check_steps;
pub use struct_def::{
    EnumSpec, FieldDefault, FieldSpec, StructSpec, VariantSpec, enum_def, struct_def,
};
pub use table_def::{ColumnSpec, TableSpec, table_def};
pub(crate) use trait_def::held_by_generic;
pub use trait_def::{ExistingFunction, TraitMethodSpec, TraitSpec, check_trait, trait_def};
pub use type_parts::{
    ParentSpec, TypeCall, TypeName, check_parent, check_type_members, check_type_name,
    check_variant_fields,
};
#[doc(hidden)]
pub use workflow::constant_type;
pub(crate) use workflow::untyped_param;
pub use workflow::{
    BuiltWorkflow, ConstantSpec, UnheldConstant, WorkflowSpec, check_workflow_call,
    condition_failed, condition_reads, session_value_read, workflow,
};

/// The mistake of an `na.rm` that R's reader of rules refuses under
/// `rule_na_rm`, the code of r8's parser for the same mistakes.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum NaRmMistake {
    /// `na.rm` other than `TRUE` or `FALSE`.
    NotLogical,
    /// A second `na.rm` of one call.
    Repeated,
    /// `na.rm` of a function that takes none, such as `n()`.
    NotAllowed,
    /// `na_rm()` written as a function.
    AsFunction,
}

impl NaRmMistake {
    /// Every mistake, in the order of [`NaRmMistake::name`].
    pub const ALL: [NaRmMistake; 4] = [
        NaRmMistake::NotLogical,
        NaRmMistake::Repeated,
        NaRmMistake::NotAllowed,
        NaRmMistake::AsFunction,
    ];

    /// The name of the mistake in a message's facts, such as `repeated`.
    pub fn name(self) -> &'static str {
        match self {
            NaRmMistake::NotLogical => "not_logical",
            NaRmMistake::Repeated => "repeated",
            NaRmMistake::NotAllowed => "not_allowed",
            NaRmMistake::AsFunction => "as_function",
        }
    }

    /// The mistake of the name `name`.
    pub fn from_name(name: &str) -> Option<NaRmMistake> {
        NaRmMistake::ALL.into_iter().find(|m| m.name() == name)
    }
}

/// An argument of a declaration function that does not build.
#[derive(Debug, Clone, PartialEq)]
#[non_exhaustive]
pub enum BuildError {
    /// A number argument that is not one finite number.
    NotOneNumber {
        /// The argument.
        arg: String,
    },
    /// An integer bound or value that is not a whole number in R8's integer
    /// domain.
    NotInteger {
        /// The argument.
        arg: String,
    },
    /// A length or an extent that is not a whole number from 0 to
    /// 4294967295.
    NotCount {
        /// The argument.
        arg: String,
    },
    /// Both an inclusive and an exclusive bound on one side.
    BothBounds {
        /// The inclusive bound's argument.
        inclusive: String,
        /// The exclusive bound's argument.
        exclusive: String,
    },
    /// A flag that is not one `TRUE` or `FALSE`.
    NotFlag {
        /// The argument.
        arg: String,
    },
    /// A list of numbers that holds one that is not finite.
    NotFinite {
        /// The argument.
        arg: String,
    },
    /// A string argument that is not one string.
    NotOneString {
        /// The argument.
        arg: String,
    },
    /// A list of strings that holds a missing one.
    MissingString {
        /// The argument.
        arg: String,
    },
    /// A pattern that does not compile.
    Pattern {
        /// The pattern.
        pattern: String,
        /// The error of the regular expression's parser, its last line.
        error: String,
    },
    /// A zone that the bundled IANA database does not name, spelled as it
    /// spells it.
    Zone {
        /// The zone as given.
        zone: String,
        /// The database's nearest name.
        nearest: Option<String>,
    },
    /// `type_factor()` without `levels`.
    LevelsMissing,
    /// `type_factor()` of no levels.
    LevelsEmpty,
    /// `type_factor()` whose levels name one level twice.
    LevelDuplicate {
        /// The level given twice.
        level: String,
    },
    /// An argument of the type of a file or of a directory.
    FileType(FileFault),
    /// The smallest length is above the largest.
    LengthOrder,
    /// Key constraints that are not a character type.
    Keys,
    /// `compute` and `context` given together.
    ComputeContext,
    /// A rule constant that is not one value or is missing.
    Constant,
    /// A rule constant that is not a finite number.
    InfiniteConstant,
    /// An array literal in a rule that holds an operand other than a
    /// constant.
    ArrayLiteral,
    /// `c()` in a rule holds `NA`, which is missing for every value.
    ArrayMissing,
    /// The variant operand of `is_variant()` that is not a string.
    VariantName,
    /// A list of strings that is not a character vector.
    NotStrings {
        /// The argument.
        arg: String,
    },
    /// A field type argument that is not a field type or an R8 type.
    NotFieldType,
    /// `optional()` of an atomic type, or of one that admits its missing
    /// value: the constructor of an atomic type declares that by its argument
    /// `allow_missing` ([`with_missing`]).
    OptionAtomic {
        /// The atomic type, without its missing value.
        inner: Box<FieldType>,
        /// Whether the type given admits its missing value already.
        admits: bool,
    },
    /// A rule ID that is not an R8 name.
    RuleId,
    /// A rule's description that is not one non-empty string.
    RuleDescription,
    /// A rule operand that is not a constant, a field, or a call; `expr` is
    /// the operand as the host writes it.
    RuleOperand {
        /// The operand.
        expr: String,
    },
    /// A rule call whose function is not a name; `expr` is the call as the
    /// host writes it.
    RuleCallee {
        /// The call.
        expr: String,
    },
    /// A newtype variant (`of`) given fields.
    VariantOfFields,
    /// A newtype variant (`of`) given rules.
    VariantOfRules,
    /// A variant given rules without fields to read.
    VariantRulesWithoutFields,
    /// A newtype variant's `of` that is not a struct type.
    VariantOf,
    /// A rule indexes a field, as in `values[[1]]`.
    RuleIndex {
        /// The expression, as the host writes it.
        expr: String,
    },
    /// A rule of R holds a `{` of other than one expression, `{}` or
    /// `{ a; b }`; R's reader reads `{` of one expression as that expression.
    Braces {
        /// The number of expressions inside the braces.
        count: usize,
    },
    /// A rule of R calls a function outside the dialect.
    UnknownFunction {
        /// The function.
        name: String,
        /// The function of the dialect nearest to `name`, as the host
        /// writes it, if one is near.
        nearest: Option<String>,
        /// The call of the dialect that does the task of the call of `name`, a
        /// function of R or of a package of R: `matches(x, "a")` for
        /// `grepl("a", x)`.
        written: Option<Logic>,
    },
    /// `all()` or `any()` of one operand, which takes a vector and a
    /// condition on each of its elements, `.x`.
    ElementwiseConditionMissing {
        /// `all` or `any`.
        op: super::Operator,
        /// The call of two operands that the suggestion writes: `op` of the
        /// field that the operand reads and of the operand with each read of
        /// that field written `.x`; `None` where the operand reads no field or
        /// several.
        form: Option<Logic>,
    },
    /// A comparison with the missing constant.
    MissingComparison {
        /// The comparison, as the host writes it.
        expr: String,
    },
    /// An `na.rm` that R's reader of rules refuses (`rule_na_rm`).
    NaRm {
        /// The function whose call holds `na.rm`, or `na_rm`.
        rule_function: String,
        /// What the `na.rm` gets wrong.
        mistake: NaRmMistake,
        /// The bare name that the call gives as `na.rm`, whose value `val()` gives.
        name: Option<String>,
    },
    /// A named argument that a function of rules does not take.
    RuleArgument {
        /// The function.
        rule_function: String,
        /// The argument's name.
        argument: String,
    },
    /// The default of a field of a named type that is not a value of an R8
    /// enum.
    DefaultNotValue,
    /// A `column()` outside the columns of `type_table()`.
    ColumnOutsideTable,
    /// A variant argument of an enum that is not a variant declaration.
    NotVariant {
        /// The variant's name.
        name: String,
    },
    /// A form that the reader of the dialect refuses
    /// ([`crate::rules::read()`]): a rule's path that holds no name
    /// or a name that is not a column name ([`crate::name::is_column_name`]),
    /// such as `a$""` in R. The code and the fault are the reader's, as a
    /// document's rule of the same form gives them.
    Rule(ReadFault),
}

impl From<ReadFault> for BuildError {
    fn from(f: ReadFault) -> BuildError {
        BuildError::Rule(f)
    }
}

/// The text of each error, with R8's functions, logical values, and strings
/// written by the host's syntax. The messages of R's reader of rules (a
/// constant, `c()`, `NA`, `na.rm`, an index, the callee of a call) are about
/// R's expressions alone, and write R's words in every syntax.
impl Message for BuildError {
    fn key(&self) -> &'static str {
        self.code()
    }

    fn requirement(&self, s: &dyn Syntax) -> Option<Requirement> {
        // `values` alone takes several.
        let numbers = |arg: &str, one: &str, many: &str| match arg {
            "values" => Requirement {
                verb: "hold",
                ..Requirement::must_be(s, arg, many)
            },
            _ => Requirement::must_be(s, arg, one),
        };
        let whole = |arg: &str, min: &str, max: u64| {
            let range = format!("from {min} to {}", group_digits(max));
            numbers(
                arg,
                &format!("a whole number {range}"),
                &format!("whole numbers {range}"),
            )
        };
        Some(match self {
            BuildError::NotOneNumber { arg } => numbers(arg, "one finite number", "finite numbers"),
            BuildError::NotInteger { arg } => whole(arg, "-2,147,483,647", i32::MAX as u64),
            BuildError::NotCount { arg } => whole(arg, "0", u64::from(u32::MAX)),
            BuildError::NotFlag { arg } => {
                let flag = |x| s.call(&CallExpr::Logical(x));
                Requirement::must_be(s, arg, format!("{} or {}", flag(true), flag(false)))
            }
            BuildError::NotFinite { arg } => numbers(arg, "a finite number", "finite numbers"),
            BuildError::NotOneString { arg } => Requirement::must_be(s, arg, "one string"),
            BuildError::MissingString { arg } => Requirement {
                verb: "have",
                ..Requirement::must_be(s, arg, "no missing value").with_clause(
                    ReceivedClause::OfElement(format!("is {}", s.missing_value())),
                )
            },
            BuildError::RuleId => Requirement::must_be(s, "id", r8_name(s, "COST_MAX")),
            BuildError::RuleDescription => {
                Requirement::must_be(s, "description", "one string that is not empty")
            }
            _ => return None,
        })
    }

    fn text(&self, s: &dyn Syntax) -> String {
        if let Some(r) = self.requirement(s) {
            return r.text(s);
        }
        match self {
            BuildError::NotOneNumber { .. }
            | BuildError::NotInteger { .. }
            | BuildError::NotCount { .. }
            | BuildError::NotFlag { .. }
            | BuildError::NotFinite { .. }
            | BuildError::NotOneString { .. }
            | BuildError::MissingString { .. }
            | BuildError::RuleId
            | BuildError::RuleDescription => unreachable!("worded as a requirement"),
            BuildError::BothBounds {
                inclusive,
                exclusive,
            } => format!("`{inclusive}` and `{exclusive}` must not both be given: they bound the same side."
            ),
            BuildError::Pattern { pattern, .. } => format!(
                "`pattern` is a regular expression in Rust `regex` syntax; {} does not compile.",
                string_literal(s, pattern)
            ),
            BuildError::Zone { zone, .. } => format!(
                "`zone` is a name of the IANA time zone database, spelled as it spells it; {} is none.",
                string_literal(s, zone)
            ),
            BuildError::LevelsMissing => format!(
                "`levels` states a factor's levels in order; {} declares a factor whose levels each value carries.",
                s.function("R8::factor_open")
            ),
            BuildError::LevelsEmpty => format!(
                "`levels` must hold at least one level; {} declares a factor whose levels each value carries.",
                s.function("R8::factor_open")
            ),
            BuildError::LevelDuplicate { level } => format!(
                "`levels` must hold each level once; {} is given twice.",
                string_literal(s, level)
            ),
            BuildError::FileType(fault) => format!("{}.", fault.sentence(s)),
            BuildError::LengthOrder => "`min_length` must be at most `max_length`.".to_string(),
            BuildError::Keys => format!("`keys` is a {}.", s.function("R8::character")),
            BuildError::ComputeContext => {
                "`compute` and `context` must not both be given: each fills the field.".to_string()
            }
            BuildError::Constant => {
                "A constant in a rule must be one value that is not NA; write several values as c(...)."
                    .to_string()
            }
            BuildError::InfiniteConstant => {
                "A number in a rule must be finite; is.finite() tests a value.".to_string()
            }
            BuildError::ArrayLiteral => {
                "c() in a rule must hold constants, as in `a %in% c(1, 2)`; write `a %in% val(x)` for a vector `x` of R."
                    .to_string()
            }
            BuildError::ArrayMissing => {
                "c() in a rule must not hold NA; is.na() tests a missing value."
                    .to_string()
            }
            BuildError::NotStrings { arg } => format!("`{arg}` must be a character vector."),
            BuildError::NotFieldType => format!(
                "The type must be a field type, such as {}, or an R8 type.",
                s.function("R8::double")
            ),
            BuildError::OptionAtomic { inner, admits } => {
                use crate::diagnostic::call::{field_type, suggested};
                let option = s.function("R8::option");
                let admitting = with_missing((**inner).clone(), true);
                match field_type(&admitting).and_then(suggested) {
                    Some(c) if *admits => format!(
                        "`{option}` takes a type whose value is a whole object, such as a vector or a struct; `{}` admits its missing value already.",
                        s.call(&c)
                    ),
                    None if *admits => format!(
                        "`{option}` takes a type whose value is a whole object, such as a vector or a struct; the atomic type given admits its missing value already."
                    ),
                    Some(c) => format!(
                        "`{option}` takes a type whose value is a whole object, such as a vector or a struct; an atomic type admits its missing value itself: write `{}`.",
                        s.call(&c)
                    ),
                    None => format!(
                        "`{option}` takes a type whose value is a whole object, such as a vector or a struct; an atomic type admits its missing value itself, with `{}` in its call.",
                        crate::diagnostic::messages::named_argument(
                            s,
                            "allow_missing",
                            &crate::diagnostic::call::logical(true)
                        )
                    ),
                }
            }
            BuildError::RuleOperand { expr } => format!(
                "A rule must hold fields, constants, and functions of rules, not {expr}; write `val(x)` for a value `x` of R."
            ),
            BuildError::RuleCallee { expr } => {
                format!("A rule must call a function by its name, not as in `{expr}`.")
            },
            BuildError::VariantOfFields => {
                "`fields` must be left out where `of` is given: the variant has the fields of the struct."
                    .to_string()
            }
            BuildError::VariantOfRules => {
                "`rules` must be left out where `of` is given: the variant has the rules of the struct."
                    .to_string()
            }
            BuildError::VariantRulesWithoutFields => {
                "`rules` must be left out of a variant without fields; give the fields that the rules read."
                    .to_string()
            }
            BuildError::VariantOf => "`of` must be a struct type.".to_string(),
            BuildError::RuleIndex { expr } => format!(
                "A rule must read a whole field, not `{expr}`; test each element with `all()` or `any()`, and read a field of a field with `$`."
            ),
            BuildError::Braces { count: 0 } => {
                "`{` in a rule must hold one expression, not 0; write the condition between the braces, as in `{ a > 0 }`."
                    .to_string()
            }
            BuildError::Braces { count } => format!(
                "`{{` in a rule must hold one expression, not {}; join conditions with `&&`, or write a rule for each.",
                crate::message::group_digits(*count as u64)
            ),
            BuildError::UnknownFunction {
                name,
                written: Some(call),
                ..
            } => format!(
                "`{name}()` is not a function of R8 rules; write {}.",
                crate::message::in_backticks(&crate::rules::text::text_in(call, s))
            ),
            BuildError::UnknownFunction { name, nearest, .. } => {
                let nearest = nearest
                    .as_ref()
                    .map_or_else(String::new, |n| format!("; the nearest is `{n}()`"));
                let functions: Vec<String> = crate::rules::spelling::SPELLINGS
                    .iter()
                    .filter(|x| x.form == crate::rules::spelling::Form::Function)
                    .map(|x| format!("{}()", x.r))
                    .collect();
                format!(
                    "`{name}()` is not a function of R8 rules{nearest}. Rules use comparisons, \
                     arithmetic, logical operators, %in%, if, {}, NA, val() for a constant from R, \
                     and, in calc(), each().",
                    functions.join(", ")
                )
            }
            BuildError::ElementwiseConditionMissing { op, form } => {
                let word = s
                    .spelling(*op, crate::rules::spelling::Form::Function)
                    .unwrap_or_else(|| op.as_str());
                let form = match form {
                    Some(f) => crate::rules::text::text_in(f, s),
                    None => format!("{word}(x, .x)"),
                };
                // The condition `.x` alone fits a logical vector, and a comparison
                // a vector of numbers; the error does not hold the type.
                let form = match form.strip_suffix(", .x)") {
                    Some(start) => format!(
                        "{}, or {} where {} is logical",
                        crate::message::in_backticks(&format!("{start}, .x > 0)")),
                        crate::message::in_backticks(&form),
                        crate::message::in_backticks(start.split_once('(').map_or(start, |(_, vector)| vector))
                    ),
                    None => crate::message::in_backticks(&form),
                };
                format!(
                    "`{word}()` in a rule must have a vector and a condition on each of its elements, `.x`, as in {form}."
                )
            }
            BuildError::MissingComparison { expr } => format!(
                "A rule must not compare with NA, as `{expr}` does, since the result is always missing; {}.",
                presence_test(expr).map_or_else(
                    || "is.na() tests a missing value".to_string(),
                    |test| format!("write `{test}`")
                )
            ),
            BuildError::NaRm {
                rule_function: f,
                mistake: NaRmMistake::NotLogical,
                name: Some(name),
            } => format!(
                "`na.rm` of `{f}()` must be TRUE or FALSE, not the name `{name}`; write `na.rm = val({name})` to use its value."
            ),
            BuildError::NaRm {
                rule_function: f,
                mistake,
                ..
            } => match mistake {
                NaRmMistake::NotLogical => format!(
                    "`na.rm` of `{f}()` must be TRUE or FALSE: {f}(x, na.rm = TRUE) leaves out the missing cells."
                ),
                NaRmMistake::Repeated => format!("`na.rm` of `{f}()` must be given once."),
                NaRmMistake::NotAllowed => format!("`na.rm` must be left out of `{f}()`."),
                NaRmMistake::AsFunction => "`na_rm()` is not a function of R8 rules: `na.rm = TRUE` is \
                     the last argument of an aggregate, as in sum(x, na.rm = TRUE)."
                    .to_string(),
            },
            BuildError::RuleArgument {
                rule_function: function,
                argument,
            } => {
                // An aggregate that takes `na.rm` names it beside the argument
                // it refuses; any other function takes no `na.rm`.
                let na_rm_allowed = crate::rules::spelling::r_operator(function)
                    .is_some_and(crate::rules::spelling::is_na_rm_allowed);
                let is_named = crate::rules::spelling::r_operator(function)
                    .is_some_and(|op| named_argument_place(op, argument).is_some());
                // The arguments of R's own `cor()` that a rule writes otherwise.
                let of_r = match (function.as_str(), argument.as_str()) {
                    ("cor", "method") => Some(
                        "`method` of `cor()` must be written `coefficient`, as in `cor(x, y, coefficient = \"spearman\")`.",
                    ),
                    ("cor", "use") => Some(
                        "`use` of `cor()` must be written `na.rm`: `cor(x, y, na.rm = TRUE)` leaves out the rows where `x` or `y` is missing.",
                    ),
                    _ => None,
                };
                if let Some(text) = of_r {
                    text.to_string()
                } else if function == "cor" && !is_named {
                    format!(
                        "`{argument}` must be left out of `cor()`, whose arguments by name are `coefficient` and `na.rm`."
                    )
                } else if is_named {
                    let arguments = match argument.as_str() {
                        "date_format" => "date_format = \"%d/%m/%Y\"",
                        "coefficient" => "y, coefficient = \"spearman\"",
                        "time_zone" => "time_zone = \"Europe/Oslo\"",
                        "true_strings" | "false_strings" => {
                            "true_strings = \"yes\", false_strings = \"no\""
                        }
                        _ => "\"([0-9]+) mg\", group = 1",
                    };
                    format!(
                        "`{argument}` of `{function}()` must be given by its name, once, as in `{function}(x, {arguments})`."
                    )
                } else if function == "quantile" {
                    format!(
                        "`{argument}` must be left out of `quantile()`, which takes `probs` and `na.rm` in a rule: one probability, by the linear interpolation of R's type 7."
                    )
                } else if na_rm_allowed {
                    format!(
                        "`{argument}` must be left out of `{function}()`, which takes `na.rm` alone in a rule."
                    )
                } else {
                    format!(
                        "`{argument}` must be left out of `{function}()`, which has no such argument in a rule."
                    )
                }
            }
            BuildError::DefaultNotValue => {
                "the default of a field of an R8 type must be a value of that type".to_string()
            }
            BuildError::ColumnOutsideTable => format!(
                "A field must be declared with {}, not {}, which declares a column of a table.",
                s.function("R8::field"),
                s.function("R8::column")
            ),
            BuildError::NotVariant { name } => {
                let variant = s.function("R8::variant");
                format!("Variant `{name}` must be a call of {variant}, as in `{name} = {variant}`.")
            }
            BuildError::VariantName => format!(
                "The variant of is_variant() must be a string, as in is_variant(kernel, {}).",
                string_literal(s, "Rbf")
            ),
            BuildError::Rule(f) => {
                let fault = f.fault();
                format!("{}.", fault.capitalized(&fault.sentence(s)))
            }
        }
    }
}

/// `R comparison with NA -> R test of the other operand`, such as `is.na(a)`
/// for `a == NA`, and `!is.na(a)` for `NA != a`; `None` for another operator,
/// and where no side of the comparison is `NA` alone.
fn presence_test(expr: &str) -> Option<String> {
    let na = |x: &str| x == "NA" || (x.starts_with("NA_") && x.ends_with('_'));
    let last: Vec<&str> = expr.rsplitn(3, ' ').collect();
    let first: Vec<&str> = expr.splitn(3, ' ').collect();
    let (op, operand) = match (last.as_slice(), first.as_slice()) {
        ([x, op, operand], _) if na(x) => (*op, *operand),
        (_, [x, op, operand]) if na(x) => (*op, *operand),
        _ => return None,
    };
    match op {
        "==" => Some(format!("is.na({operand})")),
        "!=" => Some(format!("!is.na({operand})")),
        _ => None,
    }
}

/// The error's text in the host-neutral syntax.
impl fmt::Display for BuildError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(&self.text(&crate::problem::Neutral))
    }
}

impl BuildError {
    /// The codes that [`BuildError::code`] gives, each an entry of the
    /// catalog (`crate::diagnostic::catalog`).
    pub const CODES: [&'static str; 54] = [
        "number_invalid",
        "integer_invalid",
        "count_invalid",
        "bounds_twice",
        "flag_invalid",
        "numbers_not_finite",
        "string_invalid",
        "string_missing",
        "pattern_invalid",
        "zone_unknown",
        "factor_levels_missing",
        "levels_empty",
        "level_repeated",
        "file_format_invalid",
        "secondary_file_invalid",
        "directory_path_invalid",
        "file_list_repeated",
        "file_list_unordered",
        "length_bounds_reversed",
        "not_character_type",
        "compute_with_context",
        "rule_constant_invalid",
        "rule_constant_infinite",
        "rule_array_not_literal",
        "rule_array_na",
        "variant_name_not_string",
        "strings_invalid",
        "not_field_type",
        "option_atomic",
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
        "elementwise_condition_missing",
        "rule_compares_na",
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
        "rule_closure",
    ];

    /// The code of the condition, an entry of the catalog: a host raises the
    /// error with it. [`BuildError::Pattern`], [`BuildError::Zone`],
    /// [`BuildError::LevelsMissing`], [`BuildError::NotFieldType`], and
    /// [`BuildError::Keys`] are records, which a host words from the
    /// argument it received; every other code is worded by this error's
    /// text.
    pub fn code(&self) -> &'static str {
        match self {
            BuildError::NotOneNumber { .. } => "number_invalid",
            BuildError::NotInteger { .. } => "integer_invalid",
            BuildError::NotCount { .. } => "count_invalid",
            BuildError::BothBounds { .. } => "bounds_twice",
            BuildError::NotFlag { .. } => "flag_invalid",
            BuildError::NotFinite { .. } => "numbers_not_finite",
            BuildError::NotOneString { .. } => "string_invalid",
            BuildError::MissingString { .. } => "string_missing",
            BuildError::Pattern { .. } => "pattern_invalid",
            BuildError::Zone { .. } => "zone_unknown",
            BuildError::LevelsMissing => "factor_levels_missing",
            BuildError::LevelsEmpty => "levels_empty",
            BuildError::LevelDuplicate { .. } => "level_repeated",
            BuildError::FileType(fault) => fault.code(),
            BuildError::LengthOrder => "length_bounds_reversed",
            BuildError::Keys => "not_character_type",
            BuildError::ComputeContext => "compute_with_context",
            BuildError::Constant => "rule_constant_invalid",
            BuildError::InfiniteConstant => "rule_constant_infinite",
            BuildError::ArrayLiteral => "rule_array_not_literal",
            BuildError::ArrayMissing => "rule_array_na",
            BuildError::VariantName => "variant_name_not_string",
            BuildError::NotStrings { .. } => "strings_invalid",
            BuildError::NotFieldType => "not_field_type",
            BuildError::OptionAtomic { .. } => "option_atomic",
            BuildError::RuleId => "rule_id_invalid",
            BuildError::RuleDescription => "rule_description_invalid",
            BuildError::RuleOperand { .. } => "rule_operand_invalid",
            BuildError::RuleCallee { .. } => "rule_callee_invalid",
            BuildError::VariantOfFields => "variant_of_with_fields",
            BuildError::VariantOfRules => "variant_of_with_rules",
            BuildError::VariantRulesWithoutFields => "variant_rules_without_fields",
            BuildError::VariantOf => "variant_of_invalid",
            BuildError::RuleIndex { .. } => "rule_indexes_field",
            BuildError::Braces { .. } => "rule_braces_not_one_expression",
            BuildError::UnknownFunction { .. } => "unknown_rule_function",
            BuildError::ElementwiseConditionMissing { .. } => "elementwise_condition_missing",
            BuildError::MissingComparison { .. } => "rule_compares_na",
            BuildError::NaRm { .. } => "rule_na_rm",
            BuildError::RuleArgument { .. } => "unknown_rule_argument",
            BuildError::DefaultNotValue => "default_not_value",
            BuildError::ColumnOutsideTable => "column_outside_table",
            BuildError::NotVariant { .. } => "variant_invalid",
            BuildError::Rule(f) => f.code(),
        }
    }
}

impl BuildError {
    /// The argument that the error refuses for its value, whose description a
    /// host gives to the record ([`Diagnostic::message_given`]); `None` for
    /// another error.
    ///
    /// [`Diagnostic::message_given`]: crate::diagnostic::Diagnostic::message_given
    pub fn argument(&self) -> Option<&str> {
        match self {
            BuildError::NotOneNumber { arg }
            | BuildError::NotInteger { arg }
            | BuildError::NotCount { arg }
            | BuildError::NotFlag { arg }
            | BuildError::NotFinite { arg }
            | BuildError::NotOneString { arg }
            | BuildError::MissingString { arg } => Some(arg),
            BuildError::RuleId => Some("id"),
            BuildError::RuleDescription => Some("description"),
            _ => None,
        }
    }
}

impl std::error::Error for BuildError {}

type Built<T> = Result<T, BuildError>;

/// The bound of one side from its inclusive and exclusive arguments.
fn side<T: PartialOrd + Copy>(
    inclusive: Option<T>,
    exclusive: Option<T>,
    names: (&'static str, &'static str),
) -> Built<Option<Bound<T>>> {
    match (inclusive, exclusive) {
        (Some(_), Some(_)) => Err(BuildError::BothBounds {
            inclusive: names.0.into(),
            exclusive: names.1.into(),
        }),
        (Some(v), None) => Ok(Some(Bound::inclusive(v))),
        (None, Some(v)) => Ok(Some(Bound::exclusive(v))),
        (None, None) => Ok(None),
    }
}

/// The bound `x` of a double, a finite number or `far`, the infinity of its
/// side; the other infinity would leave no finite number.
fn bound(x: Option<f64>, arg: &'static str, far: f64) -> Built<Option<f64>> {
    match x {
        Some(v) if !v.is_finite() && v != far => Err(BuildError::NotOneNumber { arg: arg.into() }),
        other => Ok(other),
    }
}

/// A whole number in R8's integer domain, −2147483647 to 2147483647; R's
/// `NA_integer_` is −2147483648.
fn whole_i32(x: f64, arg: &'static str) -> Built<i32> {
    if x.is_finite() && x.fract() == 0.0 && (-2147483647.0..=2147483647.0).contains(&x) {
        Ok(x as i32)
    } else {
        Err(BuildError::NotInteger { arg: arg.into() })
    }
}

/// A whole number from 0 to `u32::MAX`.
pub fn count(x: f64, arg: &'static str) -> Built<u32> {
    if x.is_finite() && x.fract() == 0.0 && (0.0..=u32::MAX as f64).contains(&x) {
        Ok(x as u32)
    } else {
        Err(BuildError::NotCount { arg: arg.into() })
    }
}

/// The arguments of `type_double()`, as given; by default, those of a type of every
/// number, the infinities included.
///
/// ```
/// use rtemis_r8::ir::build::{DoubleSpec, double};
///
/// let crp = double(DoubleSpec { min: Some(0.0), ..Default::default() }).unwrap();
/// # let rtemis_r8::ir::FieldType::Double(crp) = crp else { panic!() };
/// assert!(crp.admits(0.4) && !crp.admits(-1.0) && !crp.admits(f64::NAN));
/// ```
#[derive(Debug, Clone, Copy, Default)]
pub struct DoubleSpec<'v> {
    /// `min`.
    pub min: Option<f64>,
    /// `max`.
    pub max: Option<f64>,
    /// `exclusive_min`.
    pub exclusive_min: Option<f64>,
    /// `exclusive_max`.
    pub exclusive_max: Option<f64>,
    /// `values`: the admitted values.
    pub values: Option<&'v [f64]>,
    /// `integers`: integers are stored as doubles without a message.
    pub integers: bool,
}

impl DoubleSpec<'_> {
    fn check(self) -> Built<Self> {
        Ok(DoubleSpec {
            min: bound(self.min, "min", f64::NEG_INFINITY)?,
            max: bound(self.max, "max", f64::INFINITY)?,
            exclusive_min: bound(self.exclusive_min, "exclusive_min", f64::NEG_INFINITY)?,
            exclusive_max: bound(self.exclusive_max, "exclusive_max", f64::INFINITY)?,
            ..self
        })
    }
}

/// `type_logical()`.
pub fn logical() -> FieldType {
    FieldType::Logical
}

/// `type_integer(min, max, values, whole_doubles)`, whose bounds `min` and
/// `max` are inclusive.
pub fn integer(
    min: Option<f64>,
    max: Option<f64>,
    values: Option<&[f64]>,
    whole_doubles: bool,
) -> Built<FieldType> {
    let w = |x: Option<f64>, arg| x.map(|v| whole_i32(v, arg)).transpose();
    let (min, max) = (w(min, "min")?, w(max, "max")?);
    let values = values
        .map(|v| {
            v.iter()
                .map(|&x| whole_i32(x, "values"))
                .collect::<Built<Box<[i32]>>>()
        })
        .transpose()?;
    Ok(FieldType::Integer(IntegerType {
        min,
        max,
        values,
        whole_doubles,
    }))
}

/// `type_double(min, max, exclusive_min, exclusive_max, values, integers)`.
pub fn double(spec: DoubleSpec<'_>) -> Built<FieldType> {
    let b = spec.check()?;
    let lower = side(b.min, b.exclusive_min, ("min", "exclusive_min"))?;
    let upper = side(b.max, b.exclusive_max, ("max", "exclusive_max"))?;
    let (lower, upper) = DoubleType::sides(lower, upper);
    if b.values.is_some_and(|v| v.iter().any(|x| !x.is_finite())) {
        return Err(BuildError::NotFinite {
            arg: "values".into(),
        });
    }
    Ok(FieldType::Double(DoubleType {
        lower,
        upper,
        values: b.values.map(Box::from),
        integers: b.integers,
    }))
}

/// The constraints of `type_character(pattern = , values = )`; a pattern compiles
/// here, through the process-wide cache that validation shares.
pub fn character_type(pattern: Option<&str>, values: Option<Vec<String>>) -> Built<CharacterType> {
    if let Some(p) = pattern
        && compiled_pattern(p).is_none()
    {
        return Err(BuildError::Pattern {
            pattern: p.to_string(),
            error: pattern_error(p),
        });
    }
    Ok(CharacterType {
        pattern: pattern.map(Box::from),
        values: values.map(|v| v.into_iter().map(String::into_boxed_str).collect()),
    })
}

/// The error of the regular expression's parser for `pattern`, its last line
/// without the prefix `error: `, such as `unclosed group`.
pub fn pattern_error(pattern: &str) -> String {
    regex::Regex::new(pattern)
        .err()
        .map(|e| {
            let text = e.to_string();
            let last = text.lines().last().unwrap_or_default().trim().to_string();
            last.strip_prefix("error: ").unwrap_or(&last).to_string()
        })
        .unwrap_or_default()
}

/// `type_character(pattern = , values = )`.
pub fn character(pattern: Option<&str>, values: Option<Vec<String>>) -> Built<FieldType> {
    character_type(pattern, values).map(FieldType::Character)
}

/// `type_factor(levels, ordered = , na = )`: the levels in order, at least
/// one ([`BuildError::LevelsEmpty`]) and each distinct
/// ([`BuildError::LevelDuplicate`]), as the declaration checks require of a
/// document's factor (`factor_no_levels`, `duplicate_level`); with
/// `missing`, the host's argument `allow_missing`, the codes may be missing.
pub fn factor(levels: Vec<String>, ordered: bool, missing: bool) -> Built<FieldType> {
    factor_of(
        levels.into_iter().map(String::into_boxed_str).collect(),
        ordered,
        missing,
    )
}

/// [`factor`] of levels held as boxed strings, as a host reads them from a
/// vector, with the same checks.
pub fn factor_of(levels: Box<[Box<str>]>, ordered: bool, missing: bool) -> Built<FieldType> {
    if levels.is_empty() {
        return Err(BuildError::LevelsEmpty);
    }
    if let Some(level) = crate::tree::first_repeated(levels.iter().map(|l| &**l)) {
        return Err(BuildError::LevelDuplicate {
            level: level.to_string(),
        });
    }
    Ok(FieldType::Factor {
        levels,
        ordered,
        missing,
    })
}

/// `type_factor_open(ordered = , na = )`: a factor whose levels each value
/// carries; with `missing`, the host's argument `allow_missing`, the codes may be missing.
pub fn factor_open(ordered: bool, missing: bool) -> FieldType {
    FieldType::FactorOpen { ordered, missing }
}

/// `type_file(format = , secondary_files = )`: a file, of the format `format`
/// where one is given, beside which stand the files of the endings
/// `secondary_files`: `.bai` for `s1.bam.bai` beside `s1.bam`, and `^.dict`,
/// with one `^` for each ending replaced, for `genome.dict` beside
/// `genome.fa`. The endings are a set, held in the order of their bytes. A
/// format has one name, so `fa` is refused with `fasta`
/// ([`BuildError::FileType`]).
pub fn file(format: Option<&str>, secondary_files: Vec<String>) -> Built<FieldType> {
    format
        .map_or(Ok(()), files::check_format)
        .map_err(BuildError::FileType)?;
    Ok(FieldType::File {
        format: format.map(Box::from),
        secondary_files: file_list(files::SECONDARY_FILES, secondary_files)?,
    })
}

/// `type_directory(must_contain = )`: a directory that holds the files and
/// folders of the paths `must_contain`, relative and with `/` between the
/// names. The paths are a set, held in the order of their bytes. An absolute
/// path, `.`, `..`, and a pattern with `*` are refused
/// ([`BuildError::FileType`]).
pub fn directory(must_contain: Vec<String>) -> Built<FieldType> {
    Ok(FieldType::Directory {
        must_contain: file_list(files::MUST_CONTAIN, must_contain)?,
    })
}

/// The set `items` of the argument `argument`, in the order of its bytes.
fn file_list(argument: &'static str, items: Vec<String>) -> Built<Box<[Box<str>]>> {
    let items = files::sorted(items.into_iter().map(String::into_boxed_str).collect());
    match files::list_faults(argument, &items).into_iter().next() {
        Some((_, fault)) => Err(BuildError::FileType(fault)),
        None => Ok(items),
    }
}

/// `type_posixct(zone = , round_to_microsecond = )`: an instant of the zone `zone`,
/// a name of the bundled IANA database spelled as it spells it
/// (`zone::is_known()`), or unset where `zone` is `None`;
/// [`BuildError::Zone`] for another name.
pub fn posixct(zone: Option<&str>, round_to_microsecond: bool) -> Built<FieldType> {
    match zone {
        None => Ok(FieldType::Posixct {
            zone: None,
            round_to_microsecond,
        }),
        Some(z) if crate::zone::is_known(z) => Ok(FieldType::Posixct {
            zone: Some(z.into()),
            round_to_microsecond,
        }),
        Some(z) => Err(BuildError::Zone {
            zone: z.to_string(),
            nearest: crate::zone::nearest(z),
        }),
    }
}

/// `type_posixct_open(round_to_microsecond = )`: an instant in any zone, which
/// keeps its zone.
pub fn posixct_open(round_to_microsecond: bool) -> FieldType {
    FieldType::PosixctOpen {
        round_to_microsecond,
    }
}

/// `(type, allow_missing) -> type`: the type of the constructor of an atomic type or of a
/// factor with its argument `allow_missing`, by which every host's constructor declares
/// that the type admits a missing value: with `allow_missing`, `option()` of an atomic
/// type, and a factor type whose codes may be missing. An option is given
/// back as it is.
pub fn with_missing(ty: FieldType, allow_missing: bool) -> FieldType {
    if !allow_missing {
        return ty;
    }
    match ty {
        FieldType::Factor {
            levels, ordered, ..
        } => FieldType::Factor {
            levels,
            ordered,
            missing: true,
        },
        FieldType::FactorOpen { ordered, .. } => FieldType::FactorOpen {
            ordered,
            missing: true,
        },
        option @ FieldType::Option { .. } => option,
        inner => FieldType::Option {
            inner: Box::new(inner),
        },
    }
}

/// `host_class(class, package = , system = )` as a field type.
pub fn host_class(class: &str, package: &str, system: super::decl::ClassSystem) -> FieldType {
    FieldType::HostClass {
        host: "r".into(),
        package: package.into(),
        class: class.into(),
        system,
    }
}

/// `vec(element, min_length, max_length, unique)`.
pub fn vec(
    element: FieldType,
    min_length: Option<f64>,
    max_length: Option<f64>,
    unique: bool,
) -> Built<FieldType> {
    let (min_length, max_length) = lengths(min_length, max_length)?;
    Ok(FieldType::Vec {
        element: Box::new(element),
        min_length,
        max_length,
        unique,
    })
}

/// The `min_length` and `max_length` of `vec()`: whole numbers from 0, the
/// first at most the second.
pub fn lengths(
    min_length: Option<f64>,
    max_length: Option<f64>,
) -> Built<(Option<u32>, Option<u32>)> {
    let min_length = min_length.map(|x| count(x, "min_length")).transpose()?;
    let max_length = max_length.map(|x| count(x, "max_length")).transpose()?;
    if let (Some(lo), Some(hi)) = (min_length, max_length)
        && lo > hi
    {
        return Err(BuildError::LengthOrder);
    }
    Ok((min_length, max_length))
}

/// `option(inner)`.
pub fn option(inner: FieldType) -> Built<FieldType> {
    Ok(FieldType::Option {
        inner: Box::new(inner),
    })
}

/// The kinds of the IR whose types are atomic ([`FieldType::is_scalar`]), by
/// which a host tells an atomic type before it reads one.
pub const ATOMIC_KINDS: [&str; 9] = [
    "logical",
    "integer",
    "position",
    "double",
    "character",
    "date",
    "posixct",
    "posixct_open",
    "civil_datetime",
];

/// The refusal of `optional(inner)` of a host's declaration where `inner`
/// is an atomic type, or one that admits its missing value
/// ([`BuildError::OptionAtomic`]): each atomic type has one spelling with its
/// missing value, its constructor's argument `allow_missing`.
pub fn check_option(inner: &FieldType) -> Built<()> {
    let (base, admits) = match inner {
        FieldType::Option { inner } => (&**inner, true),
        t => (t, false),
    };
    if base.is_scalar() {
        return Err(BuildError::OptionAtomic {
            inner: Box::new(base.clone()),
            admits,
        });
    }
    Ok(())
}

/// A field's fill policy from `field(compute = , context = )`: `compute`,
/// the expression of a computed field, or `context`, a field that
/// `r8resolve(x, context = )` fills; at most one.
pub fn resolve(compute: Option<Logic>, context: bool) -> Built<Option<Resolve>> {
    Ok(match (compute, context) {
        (Some(_), true) => return Err(BuildError::ComputeContext),
        (Some(expr), false) => Some(Resolve::Computed { expr }),
        (None, true) => Some(Resolve::Context),
        (None, false) => None,
    })
}

/// The key constraints of `btree_map()` and `index_map()`, from a character
/// type or none.
pub fn keys(keys: Option<FieldType>) -> Built<CharacterType> {
    match keys {
        None => Ok(CharacterType::default()),
        Some(FieldType::Character(k)) => Ok(k),
        Some(_) => Err(BuildError::Keys),
    }
}

/// `btree_map(value, keys)`.
pub fn btree_map(value: FieldType, key_type: Option<FieldType>) -> Built<FieldType> {
    Ok(FieldType::BtreeMap {
        value: Box::new(value),
        keys: keys(key_type)?,
    })
}

/// `index_map(value, keys)`.
pub fn index_map(value: FieldType, key_type: Option<FieldType>) -> Built<FieldType> {
    Ok(FieldType::IndexMap {
        value: Box::new(value),
        keys: keys(key_type)?,
    })
}

/// `type_matrix(type = element, nrow = , ncol = )`.
pub fn matrix(element: FieldType, nrow: Option<f64>, ncol: Option<f64>) -> Built<FieldType> {
    Ok(FieldType::Matrix {
        element: Box::new(element),
        nrow: nrow.map(|x| count(x, "nrow")).transpose()?,
        ncol: ncol.map(|x| count(x, "ncol")).transpose()?,
    })
}

/// `type_array(type = element, dim = )`.
pub fn array(element: FieldType, dim: Option<&[f64]>) -> Built<FieldType> {
    Ok(FieldType::Array {
        element: Box::new(element),
        dim: dim
            .map(|d| {
                d.iter()
                    .map(|&x| count(x, "dim"))
                    .collect::<Built<Box<[u32]>>>()
            })
            .transpose()?,
    })
}

/// `type_sparse_matrix(type = element, nrow = , ncol = )`.
pub fn sparse_matrix(element: FieldType, nrow: Option<f64>, ncol: Option<f64>) -> Built<FieldType> {
    Ok(FieldType::SparseMatrix {
        element: Box::new(element),
        nrow: nrow.map(|x| count(x, "nrow")).transpose()?,
        ncol: ncol.map(|x| count(x, "ncol")).transpose()?,
    })
}

/// `type_matrix(of = S)` and `type_table(of = S)` for a struct `S`, and a
/// named type.
pub fn matrix_of(of: QualifiedName) -> FieldType {
    FieldType::MatrixOf { of }
}

/// `type_table(of = S)` for a struct `S`.
pub fn table_of(of: QualifiedName) -> FieldType {
    FieldType::TableOf { of }
}

/// A named struct or enum as a field type.
pub fn named_type(name: QualifiedName) -> FieldType {
    FieldType::Named { name }
}

impl FieldDef {
    /// Whether a value states the field: a field without a default and
    /// without a fill policy (`compute` or `context`), except an option of a
    /// type other than a scalar, `optional(T)`, whose omitted member is its
    /// null. An option of a scalar type, `allow_missing = TRUE` in R, is required, so that
    /// a missing measurement is stated and an omitted one is refused.
    /// Construction, validation, the JSON Schema, the constructors, and the
    /// comparison of declarations read it.
    pub fn is_required(&self) -> bool {
        self.default.is_none()
            && self.resolve.is_none()
            && !matches!(&self.ty, FieldType::Option { inner } if !inner.is_scalar())
    }
}

/// `rule(invariant, when = , description = , id = )`.
pub fn rule(
    invariant: Logic,
    when: Option<Logic>,
    description: Option<&str>,
    id: Option<&str>,
) -> Built<super::RuleDef> {
    let id = id
        .map(|i| crate::name::Name::new(i).map_err(|_| BuildError::RuleId))
        .transpose()?;
    if description.is_some_and(|d| d.trim().is_empty()) {
        return Err(BuildError::RuleDescription);
    }
    Ok(super::RuleDef {
        invariant,
        when,
        description: description.map(str::to_string),
        id,
        inherited_from: None,
    })
}

/// Checks the parts of a variant: a newtype variant (`of`) takes neither
/// fields nor rules, and rules need fields to read.
pub fn variant_parts(has_of: bool, has_fields: bool, has_rules: bool) -> Built<()> {
    match (has_of, has_fields, has_rules) {
        (true, true, _) => Err(BuildError::VariantOfFields),
        (true, false, true) => Err(BuildError::VariantOfRules),
        (false, false, true) => Err(BuildError::VariantRulesWithoutFields),
        _ => Ok(()),
    }
}

/// The shape of a variant: a newtype for `of`, a unit variant without
/// fields, and a struct variant otherwise; the parts are checked by
/// [`variant_parts`].
pub fn variant_kind(
    fields: Vec<super::FieldDef>,
    rules: Vec<super::RuleDef>,
    of: Option<crate::name::QualifiedName>,
) -> Built<super::VariantKind> {
    variant_parts(of.is_some(), !fields.is_empty(), !rules.is_empty())?;
    Ok(match of {
        Some(of) => super::VariantKind::Newtype { of },
        None if fields.is_empty() => super::VariantKind::Unit,
        None => super::VariantKind::Struct { fields, rules },
    })
}

/// A rule constant: a logical, an integer, a double, or a string.
pub fn is_constant(x: &Logic) -> bool {
    matches!(
        x,
        Logic::Bool(_) | Logic::Integer(_) | Logic::Double(_) | Logic::String(_)
    )
}

/// Whether a rule's operand is the missing constant, or arithmetic of constants
/// of which one is missing, such as `-NA` and `NA + 1`: missing for every value.
pub fn is_missing_constant(x: &Logic) -> bool {
    use super::Operator as O;
    match x {
        Logic::Null => true,
        Logic::Call {
            op: O::Add | O::Sub | O::Mul | O::Div | O::FloorMod | O::FloorDiv,
            args,
            ..
        } => {
            args.iter()
                .all(|a| is_constant(a) || is_missing_constant(a))
                && args.iter().any(is_missing_constant)
        }
        _ => false,
    }
}

/// An array literal of a rule, `c(...)`, whose items are constants.
pub fn array_literal(items: Vec<Logic>) -> Built<Logic> {
    if items.iter().any(is_missing_constant) {
        return Err(BuildError::ArrayMissing);
    }
    if items.iter().all(is_constant) {
        Ok(Logic::array(items.into_boxed_slice()))
    } else {
        Err(BuildError::ArrayLiteral)
    }
}

/// A field or a column, or a path into one, of its names in order,
/// `{"val": ["a", "b"]}`; the first name `.result` is the function's value in
/// `ensures`. The reader's `rule_path` ([`BuildError::Rule`]) where
/// `names` is empty or holds a name that is not a column name.
pub fn path<S: AsRef<str>>(names: &[S]) -> Built<Logic> {
    Ok(Logic::Path(super::FieldPath::new(names)?))
}

/// `is_variant(x, "Name")`, whose variant operand is a string.
pub fn is_variant(x: Logic, variant: Logic) -> Built<Logic> {
    if !matches!(variant, Logic::String(_)) {
        return Err(BuildError::VariantName);
    }
    Ok(call(super::Operator::IsVariant, vec![x, variant]))
}

/// The refusal of `op`, `all` or `any`, of the one operand `operand`: its
/// suggestion writes `op` of the field that `operand` reads and of `operand`
/// with each read of that field written `.x`, where `operand` reads one field.
fn elementwise_condition_missing(op: super::Operator, operand: &Logic) -> BuildError {
    fn paths<'a>(e: &'a Logic, out: &mut Vec<&'a super::FieldPath>) {
        match e {
            Logic::Path(p) => {
                if !out.contains(&p) {
                    out.push(p);
                }
            }
            e => e.body().operands().iter().for_each(|x| paths(x, out)),
        }
    }
    let mut read = Vec::new();
    paths(operand, &mut read);
    let form = match read.as_slice() {
        [field] => {
            let field = Logic::Path((*field).clone());
            let test = operand.replaced(&field, &Logic::element());
            Some(Logic::quantifier(op, field, test))
        }
        _ => None,
    };
    BuildError::ElementwiseConditionMissing { op, form }
}

/// Whether R's call of `rule_function`, the function `op` of the dialect, leaves
/// out the missing cells by its argument `na.rm`, whose constant is `value`; where it is
/// no constant, `value` holds the bare name in its place, or an empty text. `repeated`
/// states that the call gives `na.rm` before. A mistake is refused (`rule_na_rm`).
pub fn na_rm_argument(
    rule_function: &str,
    op: super::Operator,
    repeated: bool,
    value: Result<&Logic, &str>,
) -> Built<bool> {
    let mistake = if !crate::rules::spelling::is_na_rm_allowed(op) {
        NaRmMistake::NotAllowed
    } else if repeated {
        NaRmMistake::Repeated
    } else if let Ok(Logic::Bool(b)) = value {
        return Ok(*b);
    } else {
        NaRmMistake::NotLogical
    };
    Err(BuildError::NaRm {
        rule_function: rule_function.to_string(),
        name: (value.err()).filter(|n| !n.is_empty()).map(str::to_string),
        mistake,
    })
}

/// Whether [`foreign_call()`] translates calls of the function `name` of another
/// language: `gsub`, and not `sub`, which replaces the first match alone.
pub fn has_counterpart(name: &str) -> bool {
    use rtemis_r8_parser::ArgumentOrder;
    rtemis_r8_parser::foreign_function(name).is_some_and(|(_, order)| order != ArgumentOrder::Other)
}

/// `(a function of R, its arguments with their names) -> the call of the dialect
/// that does its task` ([`rtemis_r8_parser::foreign_function()`]): `grepl("a", x)`
/// gives `matches(x, "a")`, and with `fixed = TRUE`, `contains(x, "a")`. An aggregate
/// keeps `na.rm = TRUE`. `None`
/// for another function, another count of arguments, and another argument that has
/// a name.
pub fn foreign_call(of: &str, args: Vec<(&str, Logic)>) -> Option<Logic> {
    use rtemis_r8_parser::ArgumentOrder;

    use super::Operator as O;
    let (mut op, order) = rtemis_r8_parser::foreign_function(of)?;
    let mut operands = Vec::with_capacity(args.len());
    let mut skips = false;
    for (name, x) in args {
        match (name, x) {
            ("", x) => operands.push(x),
            ("na.rm", Logic::Bool(x)) if rtemis_r8_parser::is_na_rm_allowed(op) => skips = x,
            ("fixed", Logic::Bool(true)) if op == O::Matches => op = O::Contains,
            ("fixed", Logic::Bool(true)) if op == O::ReplaceMatches => op = O::Replace,
            ("group", x) if op == O::ExtractMatch && operands.len() == 2 => operands.push(x),
            ("format", x) if op == O::ParseDate && operands.len() == 1 => operands.push(x),
            ("tz", x) if op == O::ParseInstant && operands.len() == 1 => operands.push(x),
            ("tzone" | "time_zone", x) if op == O::WithTimeZone && operands.len() == 1 => {
                operands.push(x);
            }
            ("method" | "coefficient", x) if op == O::Cor && operands.len() == 2 => {
                operands.push(x);
            }
            ("use", Logic::String(rows)) if op == O::Cor => {
                skips |= rtemis_r8_parser::is_of_complete_rows(&rows);
            }
            _ => return None,
        }
    }
    match order {
        ArgumentOrder::Same => {}
        ArgumentOrder::StringLast if !operands.is_empty() => operands.rotate_right(1),
        ArgumentOrder::StringLast | ArgumentOrder::Other => return None,
    }
    if let (O::ReplaceMatches, Some(to)) = (op, operands.get_mut(2)) {
        let Logic::String(text) = &*to else {
            return None;
        };
        *to = Logic::String(rtemis_r8_parser::foreign_replacement(of, text)?.into());
    }
    match (op, operands.as_slice()) {
        // A date as every comparison and calculation takes it.
        (O::ParseDate, [Logic::String(day)]) if crate::cell_text::date(day).is_some() => {
            return operands.pop();
        }
        (O::ParseDate, [_, Logic::String(format)]) if format.contains('%') => {}
        (O::ParseDate, [_, _]) => return None,
        _ => {}
    }
    let counts = crate::rules::operand_counts(op)?;
    let is_whole = counts.contains(&operands.len());
    if skips {
        operands = vec![call(O::NaRm, operands)];
    }
    is_whole.then(|| call(op, operands))
}

/// The refusal of R's call of `name`, no function of the dialect, with the
/// function `nearest` to it and the call `written` that does its task
/// ([`foreign_call()`]): `na_rm()` is the mistake of an `na.rm`
/// (`rule_na_rm`), and another name an unknown function
/// (`unknown_rule_function`).
pub fn unknown_function(
    name: String,
    nearest: Option<String>,
    written: Option<Logic>,
) -> BuildError {
    if name == "na_rm" {
        BuildError::NaRm {
            rule_function: name,
            mistake: NaRmMistake::AsFunction,
            name: None,
        }
    } else {
        // A function of another language is nearest to the one that does its task.
        let counterpart = rtemis_r8_parser::foreign_function(&name).and_then(|(op, _)| {
            use crate::rules::spelling::{Form, r_spelling};
            r_spelling(op, Form::Function).map(str::to_string)
        });
        let nearest = counterpart
            .or(nearest)
            .filter(|_| !rtemis_r8_parser::is_without_counterpart(&name));
        BuildError::UnknownFunction {
            name,
            nearest,
            written,
        }
    }
}

/// The place of the argument `name` among those that every call of `op` writes by their
/// names, after the others: `group` of `extract_match()`, `date_format` of `parse_date()`,
/// `true_strings` and `false_strings` of `parse_logical()`, `time_zone` of
/// `parse_instant()`, and `coefficient` of `cor()`.
/// `None` for another argument.
pub fn named_argument_place(op: super::Operator, name: &str) -> Option<usize> {
    let (names, _) = rtemis_r8_parser::named_arguments(op)?;
    names.iter().position(|own| *own == name)
}

/// The operands of the arguments that a call writes by their names, each at its place
/// ([`named_argument_place()`]): none where the call gives none of them, and otherwise a
/// missing value for each that it leaves out, which the compiler of the expression refuses.
pub fn named_operands(given: Vec<(usize, Logic)>, op: super::Operator) -> Vec<Logic> {
    let count = match given.is_empty() {
        true => 0,
        false => rtemis_r8_parser::named_arguments(op).map_or(0, |(names, _)| names.len()),
    };
    let mut out = vec![Logic::Null; count];
    for (at, x) in given {
        out[at] = x;
    }
    out
}

/// The refusal of an argument of the call `function` of `op`, given without the name
/// that every call writes ([`named_argument_place()`]), or twice; `None` for another
/// operator, and for a call whose first `unnamed` arguments need none.
pub fn argument_without_name(
    function: &str,
    op: super::Operator,
    unnamed: usize,
) -> Option<BuildError> {
    let (names, _) = rtemis_r8_parser::named_arguments(op).filter(|of| unnamed > of.1)?;
    let argument = names.first()?;
    Some(BuildError::RuleArgument {
        rule_function: function.to_string(),
        argument: argument.to_string(),
    })
}

/// The call of the function `op` of the dialect on `operands`, as R's reader
/// of rules builds it: `elementwise_condition_missing` for `all()` or `any()`
/// of one operand, whose suggestion writes `op` of the field that the operand
/// reads and of the operand with each read of that field written `.x`.
pub fn function_call(op: super::Operator, operands: Vec<Logic>) -> Built<Logic> {
    use super::Operator as O;
    match (op, operands.as_slice()) {
        (O::All | O::Any, [one]) => Err(elementwise_condition_missing(op, one)),
        _ => Ok(call(op, operands)),
    }
}

/// Leaves out the third of the operands of `cor()`, or of its `na_rm`, where it is the
/// coefficient of a call that states none.
fn without_default_coefficient(args: &mut Vec<Logic>) {
    let is_default = |x: &Logic| x.as_str() == Some(rtemis_r8_parser::DEFAULT_COEFFICIENT);
    match &mut args[..] {
        [_, _, own] if is_default(own) => args.truncate(2),
        [
            Logic::Call {
                op: super::Operator::NaRm,
                args,
            },
        ] if matches!(&args[..], [_, _, own] if is_default(own)) => {
            let mut kept = std::mem::take(args).into_vec();
            kept.truncate(2);
            *args = kept.into();
        }
        _ => {}
    }
}

/// An operation of the dialect with its operands as an array. A `cor()` that states the
/// coefficient of a call without one, Pearson's, is that call.
pub fn call(op: super::Operator, mut args: Vec<Logic>) -> Logic {
    if op == super::Operator::Cor {
        without_default_coefficient(&mut args);
    }
    Logic::Call {
        op,
        args: args.into_boxed_slice(),
    }
}

/// `(aggregate, operands, skip_missing) -> call`: the call without the missing values where
/// `flag` is `true`, and with them where it is `false`. Any other `flag`, such as a value that
/// a workflow gives at the run, is the first operand of a `na_rm_if`.
pub(crate) fn call_skipping(op: super::Operator, mut operands: Vec<Logic>, flag: Logic) -> Logic {
    use super::Operator::{NaRm, NaRmIf};
    let within = match flag {
        Logic::Bool(false) => return call(op, operands),
        Logic::Bool(true) => NaRm,
        flag => {
            operands.insert(0, flag);
            NaRmIf
        }
    };
    call(op, vec![call(within, operands)])
}

/// `(operands of an aggregate) -> (skip_missing, its operands)`: the parts of a call whose
/// `skip_missing` is neither `true` nor `false` ([`call_skipping()`]); `None` for another call.
pub(crate) fn skip_missing_of(args: &[Logic]) -> Option<(&Logic, &[Logic])> {
    use super::Operator::NaRmIf;
    match args {
        [Logic::Call { op: NaRmIf, args }] => args.split_first(),
        _ => None,
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::rules::ExprPlace;

    /// Each kind of [`ATOMIC_KINDS`] is the kind of an atomic type, and
    /// `optional()` of it is refused with the type's call and `allow_missing = TRUE`,
    /// or in words where the call holds more than `SUGGESTED` values.
    #[test]
    fn an_option_of_an_atomic_type_is_refused_with_its_call() {
        use crate::problem::{Neutral, RSyntax, SUGGESTED};
        for kind in ATOMIC_KINDS {
            let ty: FieldType =
                serde_json::from_value(serde_json::json!({ "kind": kind })).unwrap();
            assert!(ty.is_scalar(), "{kind}");
            for (t, end) in [
                (
                    ty.clone(),
                    format!(": write `type_{kind}(allow_missing = TRUE)`."),
                ),
                (
                    with_missing(ty.clone(), true),
                    format!(
                        "; `type_{kind}(allow_missing = TRUE)` admits its missing value already."
                    ),
                ),
            ] {
                let e = check_option(&t).unwrap_err();
                assert_eq!(e.code(), "option_atomic");
                assert!(e.text(&RSyntax).ends_with(&end), "{}", e.text(&RSyntax));
            }
        }
        let bounded = double(DoubleSpec {
            min: Some(0.0),
            ..Default::default()
        })
        .unwrap();
        assert_eq!(
            check_option(&bounded).unwrap_err().text(&Neutral),
            "`R8::option()` takes a type whose value is a whole object, such as a vector or a struct; an atomic type admits its missing value itself: write `double(min = 0, allow_missing = true)`."
        );
        let values = (0..=SUGGESTED).map(|i| i.to_string()).collect();
        assert!(
            check_option(&character(None, Some(values)).unwrap())
                .unwrap_err()
                .text(&RSyntax)
                .ends_with(
                    "admits its missing value itself, with `allow_missing = TRUE` in its call."
                )
        );
        for t in [
            factor_open(false, true),
            FieldType::Raw,
            vec(logical(), None, None, false).unwrap(),
        ] {
            assert_eq!(check_option(&t), Ok(()));
        }
    }
    use crate::rules::read::{ClosureFault, Kind, PathFound};

    /// A one-operand `all()` or `any()` suggests the call of two operands
    /// over the one field that its operand reads, with each read of it
    /// written `.x`, in the host's syntax; an operand of two fields gives the
    /// general form.
    #[test]
    fn a_one_operand_all_or_any_suggests_the_call_over_its_field() {
        use crate::ir::Operator as O;
        use crate::problem::RSyntax;
        let text = |op: O, operand: Logic| {
            let e = elementwise_condition_missing(op, &operand);
            assert_eq!(e.code(), "elementwise_condition_missing");
            e.text(&RSyntax)
        };
        let field = |names: &[&str]| path(names).unwrap();
        assert_eq!(
            text(
                O::All,
                call(
                    O::Gt,
                    vec![
                        field(&["values"]),
                        Logic::Double(crate::ir::Double::constant(0.0).unwrap())
                    ]
                )
            ),
            "`all()` in a rule must have a vector and a condition on each of its elements, `.x`, as in `all(values, .x > 0)`."
        );
        assert_eq!(
            text(
                O::Any,
                call(
                    O::Ge,
                    vec![
                        field(&["kernel", "gammas"]),
                        Logic::Double(crate::ir::Double::constant(1.0).unwrap())
                    ]
                )
            ),
            "`any()` in a rule must have a vector and a condition on each of its elements, `.x`, as in `any(kernel$gammas, .x >= 1)`."
        );
        assert_eq!(
            text(O::All, call(O::Lt, vec![field(&["a"]), field(&["b"])])),
            "`all()` in a rule must have a vector and a condition on each of its elements, `.x`, as in `all(x, .x > 0)`, or `all(x, .x)` where `x` is logical."
        );
    }

    /// Each error's code is one of [`BuildError::CODES`], each code is the
    /// code of one condition, and each is an entry of the catalog.
    #[test]
    fn each_error_has_a_code_of_the_catalog() {
        let text = || String::from("x");
        let errors = [
            BuildError::NotOneNumber { arg: "min".into() },
            BuildError::NotInteger { arg: "min".into() },
            BuildError::NotCount {
                arg: "min_length".into(),
            },
            BuildError::BothBounds {
                inclusive: "min".into(),
                exclusive: "exclusive_min".into(),
            },
            BuildError::NotFlag {
                arg: "missing".into(),
            },
            BuildError::NotFinite {
                arg: "values".into(),
            },
            BuildError::NotOneString {
                arg: "pattern".into(),
            },
            BuildError::MissingString {
                arg: "levels".into(),
            },
            BuildError::Pattern {
                pattern: text(),
                error: text(),
            },
            BuildError::Zone {
                zone: text(),
                nearest: None,
            },
            BuildError::LevelsMissing,
            BuildError::LevelsEmpty,
            BuildError::LevelDuplicate { level: text() },
            BuildError::FileType(FileFault::Format {
                given: text(),
                write: None,
            }),
            BuildError::FileType(FileFault::Ending { given: text() }),
            BuildError::FileType(FileFault::Path { given: text() }),
            BuildError::FileType(FileFault::Repeated {
                argument: "must_contain",
                item: text(),
            }),
            BuildError::FileType(FileFault::Unordered {
                argument: "must_contain",
            }),
            BuildError::LengthOrder,
            BuildError::Keys,
            BuildError::ComputeContext,
            BuildError::Constant,
            BuildError::InfiniteConstant,
            BuildError::ArrayLiteral,
            BuildError::ArrayMissing,
            BuildError::VariantName,
            BuildError::NotStrings {
                arg: "levels".into(),
            },
            BuildError::NotFieldType,
            BuildError::OptionAtomic {
                inner: Box::new(FieldType::Logical),
                admits: false,
            },
            BuildError::RuleId,
            BuildError::RuleDescription,
            BuildError::RuleOperand { expr: text() },
            BuildError::RuleCallee { expr: text() },
            BuildError::VariantOfFields,
            BuildError::VariantOfRules,
            BuildError::VariantRulesWithoutFields,
            BuildError::VariantOf,
            BuildError::RuleIndex { expr: text() },
            BuildError::Braces { count: 2 },
            BuildError::UnknownFunction {
                name: text(),
                nearest: None,
                written: None,
            },
            BuildError::ElementwiseConditionMissing {
                op: crate::ir::Operator::All,
                form: None,
            },
            BuildError::MissingComparison { expr: text() },
            BuildError::NaRm {
                rule_function: text(),
                mistake: NaRmMistake::NotLogical,
                name: None,
            },
            BuildError::RuleArgument {
                rule_function: text(),
                argument: text(),
            },
            BuildError::DefaultNotValue,
            BuildError::ColumnOutsideTable,
            BuildError::NotVariant { name: text() },
            BuildError::Rule(ReadFault::Members(2)),
            BuildError::Rule(ReadFault::operator("nope")),
            BuildError::Rule(ReadFault::TruncatedRemainder),
            BuildError::Rule(ReadFault::OperandsForm {
                operator: text(),
                found: Kind::String,
                operand: None,
            }),
            BuildError::Rule(ReadFault::Path(PathFound::Empty)),
            BuildError::Rule(ReadFault::Whole(1 << 40)),
            BuildError::Rule(ReadFault::Closure(ClosureFault::Misplaced(ExprPlace::Rule))),
        ];
        let codes: std::collections::HashSet<&str> = errors.iter().map(BuildError::code).collect();
        assert_eq!(codes.len(), errors.len(), "two conditions share a code");
        assert_eq!(codes, BuildError::CODES.into_iter().collect());
        for c in BuildError::CODES {
            assert!(
                crate::diagnostic::catalog::of_code(c).is_some(),
                "`{c}` is not an entry of the catalog"
            );
        }
    }

    /// The lists of the types of a file and of a directory are sets, so that the
    /// order of a declaration is no part of the type, and each refusal states
    /// what to write.
    #[test]
    fn the_types_of_files_and_directories() {
        let owned = |xs: &[&str]| xs.iter().map(|x| x.to_string()).collect::<Vec<_>>();
        assert_eq!(
            file(Some("bam"), owned(&[".csi", ".bai"])),
            file(Some("bam"), owned(&[".bai", ".csi"]))
        );
        assert_eq!(directory(owned(&["b", "a"])), directory(owned(&["a", "b"])));
        let text = |e: Built<FieldType>| e.unwrap_err().text(&crate::problem::RSyntax);
        assert_eq!(
            text(file(Some("BAM"), vec![])),
            "`format` must be \"bam\", the name of this format in r8, not \"BAM\"."
        );
        assert_eq!(
            text(file(None, owned(&["s1.bai"]))),
            "`secondary_files` must hold endings of file names, not \"s1.bai\"; write \".bai\" for `s1.bam.bai` beside `s1.bam`, and \"^.dict\" for `genome.dict` beside `genome.fa`, where `^` drops the ending `.fa`."
        );
        assert_eq!(
            text(file(None, owned(&[".bai", ".bai"]))),
            "`secondary_files` must hold each item once; \".bai\" is given twice."
        );
        assert_eq!(
            text(directory(owned(&["*.sf"]))),
            "`must_contain` must hold the paths of single files and folders, not the pattern \"*.sf\"; name each one, such as \"logs/run.txt\"."
        );
    }

    /// An error of one argument names it, and its sentence states the range of a
    /// number.
    #[test]
    fn an_error_of_an_argument_names_it() {
        let arg = || "values".to_string();
        let finite = BuildError::NotFinite { arg: arg() };
        let integer = BuildError::NotInteger { arg: arg() };
        assert_eq!(finite.argument(), Some("values"));
        assert_eq!(BuildError::RuleId.argument(), Some("id"));
        assert_eq!(BuildError::LevelsEmpty.argument(), None);
        assert_eq!(
            integer.to_string(),
            "`values` must hold whole numbers from -2,147,483,647 to 2,147,483,647."
        );
        assert_eq!(
            BuildError::NotCount {
                arg: "min_length".into()
            }
            .to_string(),
            "`min_length` must be a whole number from 0 to 4,294,967,295."
        );
    }

    /// Each mistake of `na.rm` is `rule_na_rm`, as in r8's parser, and reads
    /// back from its name.
    #[test]
    fn each_mistake_of_na_rm_is_rule_na_rm() {
        let e = |f: &str, mistake| BuildError::NaRm {
            rule_function: f.into(),
            mistake,
            name: None,
        };
        for m in NaRmMistake::ALL {
            assert_eq!(e("sum", m).code(), "rule_na_rm");
            assert_eq!(NaRmMistake::from_name(m.name()), Some(m));
        }
        assert_eq!(
            e("sum", NaRmMistake::NotLogical).to_string(),
            "`na.rm` of `sum()` must be TRUE or FALSE: sum(x, na.rm = TRUE) leaves out the missing cells."
        );
        assert_eq!(
            na_rm_argument("sum", super::super::Operator::Sum, false, Err("flag")),
            Err(BuildError::NaRm {
                rule_function: "sum".into(),
                mistake: NaRmMistake::NotLogical,
                name: Some("flag".into()),
            })
        );
        assert_eq!(
            e("sum", NaRmMistake::Repeated).to_string(),
            "`na.rm` of `sum()` must be given once."
        );
        assert_eq!(
            e("n", NaRmMistake::NotAllowed).to_string(),
            "`na.rm` must be left out of `n()`."
        );
        assert_eq!(
            e("na_rm", NaRmMistake::AsFunction).to_string(),
            "`na_rm()` is not a function of R8 rules: `na.rm = TRUE` is the last argument of an \
             aggregate, as in sum(x, na.rm = TRUE)."
        );
    }

    #[test]
    fn braces_of_other_than_one_expression_state_their_count() {
        assert_eq!(
            BuildError::Braces { count: 0 }.to_string(),
            "`{` in a rule must hold one expression, not 0; write the condition between the braces, as in `{ a > 0 }`."
        );
        assert_eq!(
            BuildError::Braces { count: 1200 }.to_string(),
            "`{` in a rule must hold one expression, not 1,200; join conditions with `&&`, or write a rule for each."
        );
    }

    /// The test that a comparison with `NA` states reads the other operand.
    #[test]
    fn a_comparison_with_na_suggests_the_test_of_its_operand() {
        for (expr, test) in [
            ("a == NA", Some("is.na(a)")),
            ("NA != a", Some("!is.na(a)")),
            ("a + 1 == NA_character_", Some("is.na(a + 1)")),
            ("NA == a + 1", Some("is.na(a + 1)")),
            ("a < NA", None),
            ("v == -NA", None),
            ("v == NA + 1", None),
            ("NA + 1 == v", None),
        ] {
            assert_eq!(presence_test(expr).as_deref(), test, "{expr}");
        }
    }

    fn b(min: Option<f64>, exclusive_min: Option<f64>) -> DoubleSpec<'static> {
        DoubleSpec {
            min,
            exclusive_min,
            ..DoubleSpec::default()
        }
    }

    #[test]
    fn bounds() {
        assert_eq!(
            double(b(Some(0.0), Some(0.0))).unwrap_err().to_string(),
            "`min` and `exclusive_min` must not both be given: they bound the same side."
        );
        assert_eq!(
            double(b(Some(f64::INFINITY), None)).unwrap_err(),
            BuildError::NotOneNumber { arg: "min".into() }
        );
        // An infinity on its own side is no bound, and an exclusive one is.
        let open = double(DoubleSpec::default()).unwrap();
        assert_eq!(double(b(Some(f64::NEG_INFINITY), None)).unwrap(), open);
        assert_ne!(double(b(None, Some(f64::NEG_INFINITY))).unwrap(), open);
        assert!(double(b(None, Some(f64::INFINITY))).is_err());
        assert!(double(b(None, Some(f64::NAN))).is_err());
        let FieldType::Double(d) = double(b(None, Some(0.0))).unwrap() else {
            panic!()
        };
        assert_eq!(d.exclusive_min(), Some(0.0));
    }

    #[test]
    fn integers_are_whole() {
        assert_eq!(
            integer(Some(1.5), None, None, false).unwrap_err(),
            BuildError::NotInteger { arg: "min".into() }
        );
        assert_eq!(
            integer(None, None, Some(&[1.0, -2147483648.0]), false).unwrap_err(),
            BuildError::NotInteger {
                arg: "values".into()
            }
        );
        let FieldType::Integer(i) = integer(Some(2.0), None, Some(&[2.0, 3.0]), false).unwrap()
        else {
            panic!()
        };
        assert_eq!((i.min, i.values.as_deref()), (Some(2), Some(&[2, 3][..])));
    }

    #[test]
    fn patterns_compile_at_the_call() {
        assert!(character(Some("^(a|b)$"), None).is_ok());
        assert_eq!(
            character(Some("(a"), None).unwrap_err(),
            BuildError::Pattern {
                pattern: "(a".into(),
                error: "unclosed group".into()
            }
        );
    }

    #[test]
    fn containers() {
        assert_eq!(
            vec(logical(), Some(3.0), Some(2.0), false).unwrap_err(),
            BuildError::LengthOrder
        );
        assert_eq!(
            vec(logical(), Some(-1.0), None, false).unwrap_err(),
            BuildError::NotCount {
                arg: "min_length".into()
            }
        );
        assert_eq!(
            btree_map(logical(), Some(logical())).unwrap_err(),
            BuildError::Keys
        );
        assert_eq!(
            resolve(Some(path(&["x"]).unwrap()), true).unwrap_err(),
            BuildError::ComputeContext
        );
    }

    #[test]
    fn rule_dialect() {
        let var = |n: &str| path(&[n]).unwrap();
        assert_eq!(
            array_literal(vec![Logic::Bool(true), var("x")]).unwrap_err(),
            BuildError::ArrayLiteral
        );
        assert_eq!(
            is_variant(var("k"), var("Rbf")).unwrap_err(),
            BuildError::VariantName
        );
        assert!(is_variant(var("k"), Logic::String("Rbf".into())).is_ok());
    }

    /// A path holds one name or more, each a column name: R's `a$""` and a
    /// name that begins with `$` are refused with the reader's `rule_path`,
    /// whose sentence names what the path holds.
    #[test]
    fn a_path_holds_column_names() {
        assert!(path(&["Sepal.Length"]).is_ok());
        assert!(path(&[".x", "a b"]).is_ok());
        assert_eq!(
            path::<&str>(&[]).unwrap_err(),
            BuildError::Rule(ReadFault::Path(PathFound::Empty))
        );
        for bad in ["", "$a", "a\nb"] {
            let e = path(&["a", bad]).unwrap_err();
            assert_eq!(e.code(), "rule_path");
            assert_eq!(
                e,
                BuildError::Rule(ReadFault::Path(PathFound::Name(bad.to_string())))
            );
        }
        let text = |e: BuildError| e.text(&crate::problem::Neutral);
        assert_eq!(
            text(path(&["a", ""]).unwrap_err()),
            "A path of a rule must hold one or more column names, not an empty name."
        );
        assert_eq!(
            text(path(&["a", "$a"]).unwrap_err()),
            "A path of a rule must hold one or more column names, not \"$a\", which begins with `$`."
        );
    }
}

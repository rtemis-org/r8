//! The messages of the parameters that `params()` and `arg()` declare: a
//! parameter's name, its type, its default, and the boundary `"*"` or `"..."`
//! before the parameters that take their arguments by name alone.
//!
//! spec: R8/cleanup#typed-messages

use super::{Requirement, Source, messages, named_argument, string_literal};
use crate::diagnostic::call::{CallExpr, call, source, type_object, variable};
use crate::problem::{Syntax, and_list};

/// `parameters -> call`: a call of `params()` with the bare names and the
/// strings `parameters`.
fn params_of(s: &dyn Syntax, parameters: &[CallExpr]) -> String {
    let parameters: Vec<(&str, CallExpr)> = parameters.iter().map(|p| ("", p.clone())).collect();
    s.call(&call("R8::params", &parameters))
}

/// Whether `expr` is a call of `field()`, which is no type that `arg()` takes.
fn is_field_call(expr: &Source, s: &dyn Syntax) -> bool {
    let call = s.function("R8::field");
    let text = expr.0.trim_start_matches("R8::");
    text.starts_with(call.trim_start_matches("R8::").trim_end_matches(')'))
}

/// The types that `arg()` takes, in words.
fn a_type(s: &dyn Syntax) -> String {
    let example = s.call(&call("R8::double", &[]));
    format!("a field type, such as {example}, or an R8 type")
}

messages! {
    /// The first parameter of a generic is `...` or `*`.
    ParamsFirstNotName = "params_first_not_name" {}
    |m, s| format!(
        "{} must have a name as its first parameter, as in {}.",
        s.function("R8::params"),
        params_of(s, &[variable("x"), "...".into()])
    );

    /// A parameter is declared twice.
    ParamDeclaredTwice = "param_declared_twice" {
        /// The parameter's name.
        nms: String,
    }
    |m, s| format!(
        "Each parameter must be declared once; `{}` is declared twice.",
        m.nms
    );

    /// A parameter's name begins with `.r8_`, the prefix of R8's names in a
    /// generic's frame.
    ParamNameReservedPrefix = "param_name_reserved_prefix" {
        /// The parameter's name.
        given: String,
    }
    |m, s| format!(
        "The name of a parameter must not begin with `.r8_`, which R8 keeps for its own names, as `{}` does.",
        m.given
    );

    /// A parameter's name is not a syntactic name of R in ASCII
    /// ([`crate::name::is_syntactic_r_name`]).
    ParamNameInvalid = "param_name_invalid" {
        /// The parameter's name.
        given: String,
    }
    |m, s| format!(
        "The name of a parameter must be a syntactic name of R in ASCII, such as `n_folds`, not `{}`.",
        m.given
    );

    /// A parameter's name is the name of a function that the body of a typed
    /// generic or function calls first.
    ParamNameReserved = "param_name_reserved" {
        /// The parameter's name.
        given: String,
    }
    |m, s| format!(
        "The name of a parameter must not be `{0}`: the body of a typed generic or function calls `{0}()` before its own code, and the parameter would take its place.",
        m.given
    );

    /// `params()` takes the boundary `"*"` more than once.
    ParamsBoundaryTwice = "params_boundary_twice" {}
    |m, s| format!(
        "{} must hold {} at most once; every parameter after it takes its argument by name alone.",
        s.function("R8::params"),
        string_literal(s, "*")
    );

    /// `params()` takes both boundaries, `"*"` and `"..."`.
    ParamsBoundaryBoth = "params_boundary_both" {}
    |m, s| {
        let (star, dots) = (string_literal(s, "*"), string_literal(s, "..."));
        format!(
            "{} must hold {star} or {dots}, not both, before the parameters that take their arguments by name alone: {dots} where each method adds arguments of its own, and {star} otherwise.",
            s.function("R8::params")
        )
    };

    /// `...` is given a type or a default.
    ParamsDotsTyped = "params_dots_typed" {
        /// Whether `...` is one of a function's own formals, and not an
        /// argument of `params()`.
        formal: bool,
    }
    |m, s| if m.formal {
        "`...` must have no type and no default; write it alone, as in `function(x, ...)`.".to_string()
    } else {
        format!(
            "`...` must have no type and no default; write it as the string {}, as in {}.",
            string_literal(s, "..."),
            params_of(s, &[variable("x"), "...".into()])
        )
    };

    /// An argument of `params()` is empty, as a trailing comma leaves it.
    ParamsArgumentEmpty = "params_argument_empty" {
        /// The position of the empty argument, from 1.
        i: i64,
    }
    |m, s| format!(
        "Argument {} of {} must not be empty; remove the extra comma.",
        m.i,
        s.function("R8::params")
    );

    /// `params()` takes `...` as a symbol.
    ParamsDotsBare = "params_dots_bare" {}
    |m, s| format!(
        "{} must hold `...` as the string {}, as in {}.",
        s.function("R8::params"),
        string_literal(s, "..."),
        params_of(s, &[variable("x"), "...".into()])
    );

    /// `arg()` stands inside the expression of a parameter's declaration.
    ParamArgNested = "param_arg_nested" {
        /// The parameter's name.
        name: String,
        /// The expression that holds `arg()`.
        expr: Source,
    }
    |m, s| format!(
        "The declaration of parameter `{}` must be a call of {} alone, not `{}`.",
        m.name,
        s.function("R8::arg"),
        m.expr
    );

    /// A parameter's declaration follows `arg()` with an expression.
    ParamArgExtra = "param_arg_extra" {
        /// The parameter's name.
        name: String,
        /// The expression that follows the parameters of `arg()`.
        expr: Source,
    }
    |m, s| format!(
        "The declaration of parameter `{}` must hold at most a type, a default, `description`, and `columns_of`; `{}` follows them.",
        m.name, m.expr
    );

    /// `arg()` takes an argument by a name that is none of its parameters.
    UnknownArgParameter = "unknown_arg_parameter" {
        /// The parameter's name.
        name: String,
        /// The name of the argument given to `arg()`.
        given: String,
    }
    |m, s| format!(
        "An argument of {} for parameter `{}` must be `type`, `default`, `description`, or `columns_of`, not `{}`.",
        s.function("R8::arg"),
        m.name,
        m.given
    );

    /// The arguments of `arg()` do not match its parameters.
    ParamArgUnmatched = "param_arg_unmatched" {
        /// The parameter's name.
        name: String,
        /// The host's message of the failed match.
        condition: String,
    }
    |m, s| format!(
        "The arguments of {} for parameter `{}` must match its parameters: {}.",
        s.function("R8::arg"),
        m.name,
        m.condition.trim_end_matches('.')
    );

    /// A parameter's default calls `arg()`.
    ParamDefaultCallsArg = "param_default_calls_arg" {
        /// The parameter's name.
        name: String,
    }
    |m, s| format!(
        "The default of parameter `{0}` must hold no call of {1}, which declares a parameter; write the value itself in place of {1}.",
        m.name,
        s.function("R8::arg")
    );

    /// The type of a parameter is a declaration of a parameter.
    ParamTypeIsDeclaration = "param_type_is_declaration" {
        /// The parameter's name.
        name: String,
        /// The expression given as the type.
        expr: Source,
    }
    |m, s| format!(
        "The type of parameter `{}` must be {}, not `{}`, which calls {}.",
        m.name,
        a_type(s),
        m.expr,
        s.function("R8::arg")
    );

    /// The evaluation of a parameter's type or default fails.
    ParamEvaluationFailed = "param_evaluation_failed" {
        /// The parameter's name.
        name: String,
        /// The host's message of the failed evaluation.
        condition: String,
    }
    |m, s| format!(
        "The evaluation of {} for parameter `{}` failed: {}",
        s.function("R8::arg"),
        m.name,
        m.condition
    );

    /// The type of a parameter is no field type and no R8 type.
    ParamTypeInvalid = "param_type_invalid" {
        /// The parameter's name.
        name: String,
    }
    |m, s| Requirement {
        subject: format!("The type of parameter `{}`", m.name),
        ..Requirement::must_be(s, "", a_type(s))
    };

    /// A default vector holds elements of several kinds, which the host
    /// coerces to one.
    DefaultMixesKinds = "default_mixes_kinds" {
        /// The default.
        expr: Source,
        /// The kinds of its elements.
        kinds: Vec<String>,
    }
    |m, s| format!(
        "The default `{}` must hold elements of one kind, not {} elements, which {} coerces.",
        m.expr,
        and_list(&m.kinds),
        s.function("base::c")
    );

    /// `arg()` is called outside `params()`.
    ArgOutsideParams = "arg_outside_params" {}
    |m, s| format!(
        "{} must stand in {} or among the parameters of a typed function, as in {}.",
        s.function("R8::arg"),
        s.function("R8::params"),
        s.call(&call(
            "R8::params",
            &[
                ("", variable("x")),
                (
                    "n",
                    call(
                        "R8::arg",
                        &[("", call("R8::integer", &[("min", 0_i64.into())]))]
                    )
                ),
            ]
        ))
    );

    /// The parameters of a generic are empty.
    ParamsEmpty = "params_empty" {}
    |m, s| format!(
        "{} must have at least one parameter, as in {}.",
        s.function("R8::params"),
        params_of(s, &[variable("x")])
    );

    /// The boundary `"*"` is the last parameter.
    ParamsBoundaryLast = "params_boundary_last" {}
    |m, s| format!(
        "{} must stand before the parameters that take their arguments by name alone, as in {}.",
        string_literal(s, "*"),
        s.call(&call(
            "R8::params",
            &[
                ("", variable("x")),
                ("", "*".into()),
                (
                    "verbosity",
                    call(
                        "R8::arg",
                        &[
                            (
                                "",
                                call(
                                    "R8::integer",
                                    &[("min", 0_i64.into()), ("whole_doubles", true.into())]
                                )
                            ),
                            ("", 1_i64.into()),
                        ]
                    )
                ),
            ]
        ))
    );

    /// A parameter's name is given as a string.
    ParamNameQuoted = "param_name_quoted" {
        /// The name given.
        e: String,
    }
    |m, s| format!(
        "The name of a parameter must stand without quotes, as in {}; only {} and {} are strings.",
        params_of(s, &[variable(&m.e)]),
        string_literal(s, "..."),
        string_literal(s, "*")
    );

    /// A parameter's default is a type.
    ParamDefaultIsType = "param_default_is_type" {
        /// The parameter's name.
        name: String,
        /// The default.
        expr: Source,
    }
    |m, s| if is_field_call(&m.expr, s) {
        format!(
            "The default of parameter `{}` must be a value, not `{}`, which declares a field; give the type in {}, as in `{}`.",
            m.name,
            m.expr,
            s.function("R8::arg"),
            named_argument(s, &m.name, &call("R8::arg", &[("", call("R8::double", &[]))]))
        )
    } else { format!(
        "The default of parameter `{}` must be a value, not the type `{}`; for a parameter of that type write `{}`, and for a default that is a type write `{}`.",
        m.name,
        m.expr,
        named_argument(s, &m.name, &call("R8::arg", &[("", source(&m.expr.0))])),
        named_argument(
            s,
            &m.name,
            &call("R8::arg", &[("default", source(&m.expr.0))])
        )
    ) };

    /// A parameter is given an empty value, as `x = ` leaves it.
    ParamValueEmpty = "param_value_empty" {
        /// The parameter's name.
        name: String,
    }
    |m, s| format!(
        "Parameter `{}` must have a type or a default after its name, or be its bare name, as in {}.",
        m.name,
        params_of(s, &[variable(&m.name)])
    );

    /// An argument of `arg()` after its type and its default is given by
    /// position.
    ParamArgPositional = "param_arg_positional" {
        /// The parameter's name.
        name: String,
        /// The parameter of `arg()` that the argument matches.
        arg: String,
        /// The argument.
        expr: Source,
    }
    |m, s| format!(
        "`{}` of parameter `{}` must be given by name, as in `{}`.",
        m.arg,
        m.name,
        named_argument(s, &m.arg, &source(&m.expr.0))
    );

    /// `arg()` is given no type, default, description, or `columns_of`.
    ParamArgEmpty = "param_arg_empty" {
        /// The parameter's name.
        name: String,
    }
    |m, s| format!(
        "{} for parameter `{}` must have a type, a default, a description, or `columns_of`; a parameter without them is its bare name, as in {}.",
        s.function("R8::arg"),
        m.name,
        params_of(s, &[variable(&m.name)])
    );

    /// A parameter's description is not one string.
    ParamDescriptionInvalid = "param_description_invalid" {
        /// The parameter's name.
        name: String,
    }
    |m, s| Requirement {
        subject: format!("The description of parameter `{}`", m.name),
        ..Requirement::must_be(s, "", "one string")
    };

    /// A parameter's `columns_of` is not one non-empty string.
    ParamColumnsOfInvalid = "param_columns_of_invalid" {
        /// The parameter's name.
        name: String,
    }
    |m, s| Requirement {
        subject: format!("`columns_of` of parameter `{}`", m.name),
        ..Requirement::must_be(
            s,
            "",
            format!("the name of another parameter, such as {}", string_literal(s, "x"))
        )
    };

    /// A parameter's type is a trait object.
    ParamTypeTrait = "param_type_trait" {
        /// The parameter's name.
        name: String,
        /// The trait's qualified name.
        trait_name: String,
    }
    |m, s| {
        let object = type_object(&m.trait_name);
        format!(
            "The type of parameter `{}` must be {} of the trait, as in {}, not the trait `{}`.",
            m.name,
            s.function("R8::dyn"),
            s.call(&call("R8::arg", &[("", call("R8::dyn", &[("", object)]))])),
            m.trait_name
        )
    };

    /// `generic()` or `trait_method()` is given parameters that are not
    /// `params()`.
    ParamsInvalid = "params_invalid" {
        /// The function, `generic` or `trait_method`.
        constructor: String = "fn",
        /// The names that the call gives, from a vector of names or the
        /// formals of a function; empty for any other value.
        names: Vec<String>,
    }
    |m, s| {
        let example = if m.names.is_empty() {
            call(
                "R8::params",
                &[
                    ("", variable("x")),
                    ("n", call("R8::arg", &[("", call("R8::integer", &[]))])),
                ]
            )
        } else {
            let name = |n: &String| match n == "..." {
                true => CallExpr::Text(n.clone()),
                false => variable(n),
            };
            let names: Vec<(&str, CallExpr)> = m.names.iter().map(|n| ("", name(n))).collect();
            call("R8::params", &names)
        };
        Requirement::must_be(
            s,
            "params",
            format!("a call of {}, such as {}", s.function("R8::params"), s.call(&example))
        )
    };

    /// An argument of `params()` has no name.
    ParamsArgumentUnnamed = "params_argument_unnamed" {
        /// The argument's position, from 1.
        i: i64,
        /// The declaration that the argument gives a parameter: its own text, or
        /// that of `arg()` of it for an argument that is a type.
        expr: Source,
        /// Whether the argument is a call of `arg()`.
        typed: bool,
    }
    |m, s| format!(
        "Argument {} of {} must have a name, as in `{}`.",
        m.i,
        s.function("R8::params"),
        named_argument(s, "n", &source(&m.expr.0))
    );

    /// A return type is not a field type or an R8 type.
    ReturnTypeInvalid = "return_type_invalid" {
        /// Whether the return type may be `"Self"`, in a trait method.
        self_type: bool = "self",
    }
    |m, s| {
        let or_self = match m.self_type {
            true => format!(
                ", or {}, the type of the first dispatched argument",
                string_literal(s, "Self")
            ),
            false => String::new(),
        };
        Requirement::must_be(s, "return_type", format!("{}{or_self}", a_type(s)))
    };
}

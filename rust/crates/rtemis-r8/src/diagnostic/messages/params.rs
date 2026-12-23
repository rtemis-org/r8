//! The messages of the parameters that `params()` and `arg()` declare: a
//! parameter's name, its type, its default, and the boundary `"*"` or `"..."`
//! before the parameters that take their arguments by name alone.
//!
//! spec: R8/cleanup#typed-messages

use super::{Source, messages, named_argument, string_literal};
use crate::diagnostic::call::{CallExpr, call, source, type_object, variable};

messages! {
    /// The first parameter of a generic is `...` or `*`.
    ParamsFirstNotName = "params_first_not_name" {}
    |m, s| "The first parameter is the value dispatched on, a name; \"*\" and \"...\" follow it.".to_string();

    /// A parameter is declared twice.
    ParamDeclaredTwice = "param_declared_twice" {
        /// The parameter's name.
        nms: String,
    }
    |m, s| format!("Parameter `{}` is declared twice.", m.nms);

    /// A parameter's name begins with `.r8_`, the prefix of R8's names in a
    /// generic's frame.
    ParamNameReservedPrefix = "param_name_reserved_prefix" {
        /// The parameter's name.
        given: String,
    }
    |m, s| format!(
        "`{}` is reserved: the names that begin with `.r8_` are those of R8 in a generic's frame.",
        m.given
    );

    /// A parameter's name is not a syntactic name of R in ASCII
    /// ([`crate::name::is_syntactic_r_name`]).
    ParamNameInvalid = "param_name_invalid" {
        /// The parameter's name.
        given: String,
    }
    |m, s| format!(
        "`{}` is not a parameter's name, a syntactic R name in ASCII.",
        m.given
    );

    /// A parameter's name is the name of a function that the body of a typed
    /// generic or function calls first.
    ParamNameReserved = "param_name_reserved" {
        /// The parameter's name.
        given: String,
    }
    |m, s| format!(
        "`{}` is reserved: the body of a typed generic or function calls `{}()` before its own code, and a parameter of that name would take its place.",
        m.given, m.given
    );

    /// `params()` takes the boundary `"*"` more than once.
    ParamsBoundaryTwice = "params_boundary_twice" {}
    |m, s| format!(
        "{} takes {} once: the parameters after it take their arguments by name alone.",
        s.function("R8::params"),
        string_literal(s, "*")
    );

    /// `params()` takes both boundaries, `"*"` and `"..."`.
    ParamsBoundaryBoth = "params_boundary_both" {}
    |m, s| {
        let (star, dots) = (string_literal(s, "*"), string_literal(s, "..."));
        format!(
            "{} takes {star} or {dots} before the parameters that take their arguments by name alone: {dots} where each method adds arguments of its own, and {star} otherwise.",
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
        "`...` among a function's parameters takes no type and no default; declare it as `...` alone.".to_string()
    } else {
        format!(
            "`...` takes no type and no default; {} takes it as the string {}.",
            s.function("R8::params"),
            string_literal(s, "...")
        )
    };

    /// An argument of `params()` is empty, as a trailing comma leaves it.
    ParamsArgumentEmpty = "params_argument_empty" {
        /// The position of the empty argument, from 1.
        i: i64,
    }
    |m, s| format!("Argument {} of {} is empty.", m.i, s.function("R8::params"));

    /// `params()` takes `...` as a symbol.
    ParamsDotsBare = "params_dots_bare" {}
    |m, s| format!(
        "{} takes `...` as the string {}.",
        s.function("R8::params"),
        string_literal(s, "...")
    );

    /// `arg()` stands inside the expression of a parameter's declaration.
    ParamArgNested = "param_arg_nested" {
        /// The parameter's name.
        name: String,
        /// The expression that holds `arg()`.
        expr: Source,
    }
    |m, s| format!(
        "Parameter `{}`: {} stands alone as a parameter's declaration, not inside `{}`.",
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
        "Parameter `{}`: `{}` follows the parameters of {}.",
        m.name,
        m.expr,
        s.function("R8::arg")
    );

    /// `arg()` takes an argument by a name that is none of its parameters.
    UnknownArgParameter = "unknown_arg_parameter" {
        /// The parameter's name.
        name: String,
        /// The name of the argument given to `arg()`.
        given: String,
    }
    |m, s| format!(
        "Parameter `{}`: `{}` is not a parameter of {}.",
        m.name,
        m.given,
        s.function("R8::arg")
    );

    /// The arguments of `arg()` do not match its parameters.
    ParamArgUnmatched = "param_arg_unmatched" {
        /// The parameter's name.
        name: String,
        /// The host's message of the failed match.
        condition: String,
    }
    |m, s| format!("Parameter `{}`: {}", m.name, m.condition);

    /// A parameter's default calls `arg()`.
    ParamDefaultCallsArg = "param_default_calls_arg" {
        /// The parameter's name.
        name: String,
    }
    |m, s| format!(
        "Parameter `{}`: its default calls {}, which declares a parameter.",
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
        "Parameter `{}`: `{}` declares a parameter; a type is {}, {}, and so on.",
        m.name,
        m.expr,
        s.function("R8::double"),
        s.function("R8::vec")
    );

    /// The evaluation of a parameter's type or default fails.
    ParamEvaluationFailed = "param_evaluation_failed" {
        /// The parameter's name.
        name: String,
        /// The host's message of the failed evaluation.
        condition: String,
    }
    |m, s| format!("Parameter `{}`: {}", m.name, m.condition);

    /// The type of a parameter is no field type and no R8 type.
    ParamTypeInvalid = "param_type_invalid" {
        /// The parameter's name.
        name: String,
    }
    |m, s| format!(
        "Parameter `{}`: its type is a field type, such as {}, {}, {}, or {}, or an R8 type.",
        m.name,
        s.function("R8::double"),
        s.function("R8::subtype"),
        s.function("R8::dyn"),
        s.function("R8::host_class")
    );

    /// A default vector holds elements of several kinds, which the host
    /// coerces to one.
    DefaultMixesKinds = "default_mixes_kinds" {
        /// The default.
        expr: Source,
        /// The kinds of its elements.
        kinds: Vec<String>,
    }
    |m, s| format!(
        "The default `{}` mixes {} elements, which {} coerces; write every element of one kind.",
        m.expr,
        m.kinds.join(" and "),
        s.function("base::c")
    );

    /// `arg()` is called outside `params()`.
    ArgOutsideParams = "arg_outside_params" {}
    |m, s| format!(
        "{} declares a parameter in {}, such as {}.",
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
        "{} declares at least one parameter, the value dispatched on: {}.",
        s.function("R8::params"),
        s.call(&call("R8::params", &[("", variable("x"))]))
    );

    /// The boundary `"*"` is the last parameter.
    ParamsBoundaryLast = "params_boundary_last" {}
    |m, s| format!(
        "{} precedes the parameters that take their arguments by name alone, and none follows it: {}.",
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
        "{} takes a parameter's name bare, {}, and {} as a string.",
        s.function("R8::params"),
        s.call(&call("R8::params", &[("", variable(&m.e))])),
        string_literal(s, "...")
    );

    /// A parameter's default is a type.
    ParamDefaultIsType = "param_default_is_type" {
        /// The parameter's name.
        name: String,
        /// The default.
        expr: Source,
    }
    |m, s| format!(
        "Parameter `{}`: its default `{}` is a type; a type is given as {}, and a default that is a type as {}.",
        m.name,
        m.expr,
        named_argument(s, &m.name, &call("R8::arg", &[("", source(&m.expr.0))])),
        named_argument(
            s,
            &m.name,
            &call("R8::arg", &[("default", source(&m.expr.0))])
        )
    );

    /// A parameter is given an empty value, as `x = ` leaves it.
    ParamValueEmpty = "param_value_empty" {
        /// The parameter's name.
        name: String,
    }
    |m, s| format!(
        "Parameter `{}`: a parameter without a type or a default is its bare name, {}.",
        m.name,
        s.call(&call("R8::params", &[("", variable(&m.name))]))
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
        "Parameter `{}`: `{}` follows the type and the default, by name: {}.",
        m.name,
        m.arg,
        named_argument(s, &m.arg, &source(&m.expr.0))
    );

    /// `arg()` is given no type, default, description, or `columns_of`.
    ParamArgEmpty = "param_arg_empty" {
        /// The parameter's name.
        name: String,
    }
    |m, s| format!(
        "Parameter `{}`: {} gives a type, a default, a description, or `columns_of`; a parameter without them is its bare name, {}.",
        m.name,
        s.function("R8::arg"),
        s.call(&call("R8::params", &[("", variable(&m.name))]))
    );

    /// A parameter's description is not one string.
    ParamDescriptionInvalid = "param_description_invalid" {
        /// The parameter's name.
        name: String,
    }
    |m, s| format!(
        "Parameter `{}`: its description is one string, such as {}.",
        m.name,
        named_argument(s, "description", &"The number of folds.".into())
    );

    /// A parameter's `columns_of` is not one non-empty string.
    ParamColumnsOfInvalid = "param_columns_of_invalid" {
        /// The parameter's name.
        name: String,
    }
    |m, s| format!(
        "Parameter `{}`: `columns_of` names another parameter by one string, such as {}.",
        m.name,
        named_argument(s, "columns_of", &"x".into())
    );

    /// A parameter's type is a trait object.
    ParamTypeTrait = "param_type_trait" {
        /// The parameter's name.
        name: String,
        /// The trait's qualified name.
        trait_name: String,
    }
    |m, s| format!(
        "Parameter `{}`: a value of any implementor of a trait is {} of the trait: {}.",
        m.name,
        s.function("R8::dyn"),
        s.call(&call(
            "R8::arg",
            &[("", call("R8::dyn", &[("", type_object(&m.trait_name))]))]
        ))
    );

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
        let params = if m.names.is_empty() {
            format!(
                ", such as {}",
                s.call(&call(
                    "R8::params",
                    &[
                        ("", variable("x")),
                        ("n", call("R8::arg", &[("", call("R8::integer", &[]))])),
                    ]
                ))
            )
        } else {
            let names: Vec<(&str, CallExpr)> = m
                .names
                .iter()
                .map(|n| {
                    (
                        "",
                        if n == "..." {
                            CallExpr::Text(n.clone())
                        } else {
                            variable(n)
                        },
                    )
                })
                .collect();
            format!(": {}", s.call(&call("R8::params", &names)))
        };
        format!(
            "{} takes its parameters as {}{params}.",
            s.function(&format!("R8::{}", m.constructor)),
            s.function("R8::params")
        )
    };

    /// An argument of `params()` has no name.
    ParamsArgumentUnnamed = "params_argument_unnamed" {
        /// The argument's position, from 1.
        i: i64,
        /// The argument, as the caller wrote it.
        expr: Source,
        /// Whether the argument is a call of `arg()`.
        typed: bool,
    }
    |m, s| format!(
        "Argument {} of {}, `{}`, has no name; a parameter with a type or a default is named, such as {}.",
        m.i,
        s.function("R8::params"),
        m.expr,
        if m.typed {
            named_argument(s, "n", &source(&m.expr.0))
        } else {
            named_argument(s, "n", &call("base::length", &[("", variable("x"))]))
        }
    );

    /// A return type is not a field type or an R8 type.
    ReturnTypeInvalid = "return_type_invalid" {
        /// Whether the return type may be `"Self"`, in a trait method.
        self_type: bool = "self",
    }
    |m, s| format!(
        "A return type is a field type, such as {}, {}, {}, or {}, an R8 type{}.",
        s.function("R8::double"),
        s.function("R8::subtype"),
        s.function("R8::dyn"),
        s.function("R8::host_class"),
        if m.self_type {
            format!(
                ", or {}, the type of the first dispatched argument",
                string_literal(s, "Self")
            )
        } else {
            String::new()
        }
    );
}

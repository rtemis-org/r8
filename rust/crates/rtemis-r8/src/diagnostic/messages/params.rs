//! The messages of the parameters that `params()` and `arg()` declare: a
//! parameter's name, its type, its default, and the boundary `"*"` or `"..."`
//! before the parameters that take their arguments by name alone.
//!
//! spec: R8/cleanup#typed-messages

use super::{Source, messages, string_literal};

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

    /// A parameter's name is not a syntactic name of R.
    ParamNameInvalid = "param_name_invalid" {
        /// The parameter's name.
        given: String,
    }
    |m, s| format!(
        "`{}` is not a parameter's name, a syntactic R name.",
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
    ParamsDotsTyped = "params_dots_typed" {}
    |m, s| format!(
        "`...` takes no type and no default; {} takes it as the string {}.",
        s.function("R8::params"),
        string_literal(s, "...")
    );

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
}

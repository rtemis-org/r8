//! The messages of the expressions of rules and of `calc()`: a constant that
//! `val()` reads, and a call that an expression does not take.
//!
//! spec: R8/cleanup#typed-messages

use super::{ReceivedClause, Requirement, Source, messages, named_argument};
use crate::diagnostic::call::{CallExpr, call, elided, hole, source, variable};

messages! {
    /// The value that `val()` reads is no constant of a rule.
    ValNotConstant = "val_not_constant" {
        /// The call of `val()`.
        text: Source,
    }
    |m, s| format!(
        "`{}` must be a constant: one logical, number, string, date, or date-time that is not NA, or a vector of them on the right side of %in%.",
        m.text
    );

    /// A rule calls a typed function.
    RuleCallsTypedFunction = "rule_calls_typed_function" {
        /// The call.
        text: Source,
        /// The qualified name of the typed function, which the message writes
        /// as the host calls it (`Syntax::function()`).
        qname: String,
    }
    |m, s| format!(
        "`{}`: `{}` is a typed function, which a rule does not call; an expression of {} in {}, {}, or {} calls it.",
        m.text,
        s.function(&m.qname),
        s.function("R8::calc"),
        s.function("R8::set"),
        s.function("R8::summarize"),
        s.function("R8::map")
    );

    /// An expression of `calc()` calls a typed function that takes `...`.
    CalcCallsDotsFunction = "calc_calls_dots_function" {
        /// The call.
        text: Source,
        /// The qualified name of the typed function, which the message writes
        /// as the host calls it (`Syntax::function()`).
        qname: String,
    }
    |m, s| format!(
        "`{}`: `{}` takes `...`; an expression of {} calls a function of named parameters.",
        m.text,
        s.function(&m.qname),
        s.function("R8::calc")
    );

    /// An argument of `calcs()` is empty, as a trailing comma leaves it.
    CalcsEmpty = "calcs_empty" {
        /// The position of the empty argument, from 1.
        i: i64,
    }
    |m, s| format!(
        "Argument {} of {} is empty; remove the comma that leaves it.",
        m.i,
        s.function("R8::calcs")
    );

    /// `val()` takes other than one unnamed argument.
    ValArguments = "val_arguments" {
        /// The call of `val()`.
        text: Source,
    }
    |m, s| format!("`{}`: {} takes one unnamed argument.", m.text, s.function("R8::val"));

    /// A call of `val()` holds another.
    ValNested = "val_nested" {
        /// The call of `val()`.
        text: Source,
    }
    |m, s| format!("`{}`: {} does not nest.", m.text, s.function("R8::val"));

    /// The host fails to read an expression of a rule.
    RuleExpressionFailed = "rule_expression_failed" {
        /// The expression.
        text: Source,
        /// The host's message of the failure.
        condition: String,
    }
    |m, s| format!("`{}`: {}", m.text, m.condition);

    /// A rule's first argument is a string. R's `rule()` captures its first
    /// argument as an R expression, and the message names it in R's words.
    RuleInvariantString = "rule_invariant_string" {}
    |m, s| format!(
        "The first argument of {} must be an expression, not a string; write it without quotes, and name the others, as in {}.",
        s.function("R8::rule"),
        s.call(&call(
            "R8::rule",
            &[
                ("", source("lo < hi")),
                ("description", "lo is below hi.".into()),
                ("id", "LO_HI".into()),
            ]
        ))
    );

    /// `each()` is given an argument by a name that is none of its
    /// parameters.
    UnknownEachArgument = "unknown_each_argument" {
        /// The argument's name.
        name: String,
    }
    |m, s| format!(
        "`{} = ` names no argument of {}: {} takes the names of columns unnamed, as {}, and the arguments `base_type`, `starts_with`, `ends_with`, `matches`, and `exclude`.",
        m.name,
        s.function("R8::each"),
        s.function("R8::each"),
        s.call(&call(
            "R8::each",
            &[("", "alpha".into()), ("", "beta".into())]
        ))
    );

    /// `calcs()` is given no expression.
    CalcsNone = "calcs_none" {}
    |m, s| format!(
        "{} takes one or more expressions, such as {}.",
        s.function("R8::calcs"),
        s.call(&call(
            "R8::calcs",
            &[("n", source("n()")), ("", source("mean(sbp)"))]
        ))
    );

    /// `calcs()` is given a list to splice.
    CalcsSplice = "calcs_splice" {
        /// The argument.
        text: Source,
    }
    |m, s| format!(
        "`{}`: {} takes expressions and splices no list; join lists of {} values with {}, as {}.",
        m.text,
        s.function("R8::calcs"),
        s.function("R8::calc"),
        s.function("base::c"),
        s.call(&call(
            "base::c",
            &[("", calcs_count()), ("", variable("entries"))]
        ))
    );

    /// `calcs()` is given a `calc()` value in place of an expression.
    CalcsStored = "calcs_stored" {
        /// The argument.
        text: Source,
        /// The `calc()` value.
        name: Source,
    }
    |m, s| format!(
        "`{}`: `{}` is a {} value, and {} takes expressions; join it with {}, as {}.",
        m.text,
        m.name,
        s.function("R8::calc"),
        s.function("R8::calcs"),
        s.function("base::c"),
        s.call(&call(
            "base::c",
            &[
                ("", calcs_count()),
                ("", call("base::list", &[("", source(&m.name.0))])),
            ]
        ))
    );

    /// `calcs()` is given an option of `calc()`, which it reads as an entry.
    CalcsOption = "calcs_option" {
        /// The option's name.
        name: String,
        /// The option's value.
        text: Source,
    }
    |m, s| format!(
        "{} takes no option `{}`: `{}` is an entry named `{}`, and its expression computes no column. An entry with `{}` is a {} joined with {}, as {}.",
        s.function("R8::calcs"),
        m.name,
        named_argument(s, &m.name, &source(&m.text.0)),
        m.name,
        m.name,
        s.function("R8::calc"),
        s.function("base::c"),
        s.call(&call(
            "base::c",
            &[
                ("", calcs_count()),
                (
                    "",
                    call(
                        "base::list",
                        &[(
                            "",
                            call(
                                "R8::calc",
                                &[
                                    ("", source("mean(each(xs))")),
                                    (m.name.as_str(), source(&m.text.0)),
                                ]
                            )
                        )]
                    )
                ),
            ]
        ))
    );

    /// `aggregates` is one `calc()` value in place of a list of them.
    AggregatesNotList = "aggregates_not_list" {
        /// The expression of the `calc()` value.
        text: Source,
    }
    |m, s| format!(
        "`aggregates` is a list of {} values, and it received one {}: write {} or {}.",
        s.function("R8::calc"),
        s.function("R8::calc"),
        s.call(&call(
            "base::list",
            &[("", call("R8::calc", &[("", source(&m.text.0))]))]
        )),
        s.call(&call("R8::calcs", &[("", source(&m.text.0))]))
    );

    /// `types` names neither a vector of `values` nor a column of `x` that
    /// no entry of `values` sets.
    TypesWithoutVector = "types_without_vector" {
        /// The name.
        name: String,
    }
    |m, s| format!(
        "`types` names `{}`, which is neither a vector of `values` nor a column of `x` that no entry of `values` sets: `types` states the type of a vector of `values` or converts a column of `x` to it, and {} states the type of a {} entry.",
        m.name,
        s.call(&call("R8::calc", &[("type", hole("type"))])),
        s.function("R8::calc")
    );

    /// An entry of `values` is a vector without a name.
    ValuesUnnamed = "values_unnamed" {
        /// The entry's position, from the host's first.
        i: i64,
    }
    |m, s| format!(
        "Entry {} of `values` is a vector without a name: a vector is named by its column, as {}, and a {} entry by its expression.",
        m.i,
        s.call(&call("base::list", &[("flag", variable("flags"))])),
        s.function("R8::calc")
    );

    /// An argument that takes a `calc()` is given an expression of another
    /// call.
    ArgumentNotCalc = "argument_not_calc" {
        /// The argument's name.
        arg: String,
        /// The expression given.
        expr: Source,
    }
    |m, s| Requirement::must_be(
        s,
        &m.arg,
        format!(
            "a call of {}, such as {}",
            s.function("R8::calc"),
            s.call(&call("R8::calc", &[("", source(&m.expr.0))]))
        )
    )
    .with_clause(ReceivedClause::Words(format!("the expression {}", m.expr)));

    /// The list `aggregates` holds an entry `by`, which is an argument of the
    /// table function of its own.
    ByInAggregates = "by_in_aggregates" {
        /// The qualified name of the table function, such as `R8::summarize`.
        table_function: String = "fn",
        /// The entry `by`.
        text: Source,
    }
    |m, s| format!(
        "`by` is inside the list `aggregates`: close the list before it, and give `{}` to {} as an argument of its own.",
        named_argument(s, "by", &source(&m.text.0)),
        s.function(&m.table_function)
    );

    /// An argument of `calcs()` is a call of `calc()`.
    CalcsCalc = "calcs_calc" {
        /// The argument's position, from 1.
        i: i64,
        /// The argument, as the caller wrote it.
        text: Source,
        /// The expression that the `calc()` holds, where it holds one.
        inner: Option<String>,
    }
    |m, s| format!(
        "Argument {} of {}, `{}`, is a call of {}; {} makes each entry a {} itself: {}.",
        m.i,
        s.function("R8::calcs"),
        m.text,
        s.function("R8::calc"),
        s.function("R8::calcs"),
        s.function("R8::calc"),
        match &m.inner {
            None => "write the expression alone".to_string(),
            Some(inner) => format!("write `{inner}`"),
        }
    );

    /// A `calc()` follows the list `aggregates` among the arguments of a
    /// call.
    CalcAfterAggregates = "calc_after_aggregates" {
        /// The name of the argument, where it has one.
        name: Option<String>,
    }
    |m, s| match &m.name {
        None => format!(
            "A {} follows the list `aggregates`: move it inside the list, as {} or {}.",
            s.function("R8::calc"),
            s.call(&call(
                "list",
                &[
                    ("", call("R8::calc", &[("", source("n()"))])),
                    ("", call("R8::calc", &[("", source("mean(sbp)"))])),
                ]
            )),
            s.call(&call(
                "R8::calcs",
                &[("", source("n()")), ("", source("mean(sbp)"))]
            ))
        ),
        Some(name) => format!(
            "`{}` follows the list `aggregates`: move `{name}` inside the list, as {}.",
            named_argument(s, name, &call("R8::calc", &[("", elided())])),
            s.call(&call("R8::calcs", &[("", elided()), (name.as_str(), elided())]))
        ),
    };
}

/// `calcs(n = n())`, the first list of the examples that join lists of
/// `calc()` values.
fn calcs_count() -> CallExpr {
    call("R8::calcs", &[("n", source("n()"))])
}

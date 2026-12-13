//! The messages of the expressions of rules and of `calc()`: a constant that
//! `val()` reads, and a call that an expression does not take.
//!
//! spec: R8/cleanup#typed-messages

use super::{Source, messages};

messages! {
    /// The value that `val()` reads is no constant of a rule.
    ValNotConstant = "val_not_constant" {
        /// The call of `val()`.
        text: Source,
    }
    |m, s| format!(
        "`{}` is not a constant of a rule: one non-NA logical, integer, finite double, string, date, or date-time, or a vector of them on the right side of %in%.",
        m.text
    );

    /// A rule calls a typed function.
    RuleCallsTypedFunction = "rule_calls_typed_function" {
        /// The call.
        text: Source,
        /// The qualified name of the typed function, its identity in R8,
        /// written as it is in every syntax, as the qualified name of a type
        /// is.
        qname: String,
    }
    |m, s| format!(
        "`{}`: `{}()` is a typed function, which a rule does not call; an expression of {} in {}, {}, or {} calls it.",
        m.text,
        m.qname,
        s.function("R8::calc"),
        s.function("R8::set"),
        s.function("R8::summarize"),
        s.function("R8::map")
    );

    /// An expression of `calc()` calls a typed function that takes `...`.
    CalcCallsDotsFunction = "calc_calls_dots_function" {
        /// The call.
        text: Source,
        /// The qualified name of the typed function, written as it is.
        qname: String,
    }
    |m, s| format!(
        "`{}`: `{}()` takes `...`; an expression of {} calls a function of named parameters.",
        m.text,
        m.qname,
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
}

//! The messages of the objects by which Python writes an expression, `col.age > 65`: of
//! their operators, and of what an expression of columns is not, such as a condition of
//! Python's `if`.

use super::messages;
use crate::rules::text::string;

/// A call with its comparisons in parentheses.
const PARENTHESES: &str =
    "write each comparison in parentheses: `(col.age > 65) & (col.site == \"north\")`";

messages! {
    /// An expression is taken as one truth value: by `and`, `or`, `not`, `in`, `if`, or a
    /// chain of comparisons.
    ExpressionCondition = "expression_condition" {
        /// The expression.
        given: String,
    }
    |m, _s| format!(
        "An expression of columns must be joined by `&`, `|`, or `~`, not by `and`, `or`, `not`, `in`, or a chain of comparisons: `{}` has a value for each row.",
        m.given
    ),
    suggests [
        PARENTHESES.to_string(),
        "for a range, write `(col.age > 18) & (col.age < 65)`".to_string(),
        "for one of several values, write `t\"site in {sites}\"`".to_string(),
    ];

    /// A comparison is given a condition that `&`, `|`, or `~` joins.
    ComparedCondition = "expression_compared" {
        /// The comparison.
        symbol: String,
        /// The condition.
        given: String,
    }
    |m, _s| format!(
        "The sides of `{}` must be values, not the joined condition `{}`.",
        m.symbol, m.given
    ),
    suggests [format!("{PARENTHESES}, since Python reads `&` and `|` before `{}`", m.symbol)];

    /// `&` or `|` is given a constant.
    JoinedConstant = "expression_joined" {
        /// The side, `The left side of`, with the operator.
        side: String,
        /// The constant.
        given: String,
        /// The operator.
        symbol: String,
    }
    |m, _s| format!("{} must be a condition on columns, not `{}`.", m.side, m.given),
    suggests [format!("{PARENTHESES}, since Python reads `{}` before `>` and `==`", m.symbol)];

    /// An operand is no expression and no constant.
    OperandForm = "expression_operand" {
        /// The side, with the operator.
        side: String,
        /// What was given.
        given: String,
        /// Whether it is an item of a list.
        item: bool,
        /// Whether it is a missing or an absent value.
        missing: bool,
    }
    |m, _s| {
        let given = match m.item {
            true => format!("a list that holds {}", m.given),
            false => m.given.clone(),
        };
        format!("{} must be a column, a constant, or a list of constants, not {given}.", m.side)
    },
    suggests match m.missing {
        true if m.item => vec!["leave the missing items out of the list".to_string()],
        true => vec!["test for a missing value with `t\"is_missing(age)\"`".to_string()],
        false => vec!["write a column as `col.age`, and a constant as Python does: `col.age > 65`".to_string()],
    };

    /// An operand is an integer beyond R8's.
    OperandInteger = "expression_integer" {
        /// The side, with the operator.
        side: String,
    }
    |m, _s| format!(
        "An integer on {} must be from -2,147,483,647 to 2,147,483,647.",
        m.side.replacen("The", "the", 1)
    ),
    suggests ["write a larger number as a `float`, such as `3e9`".to_string()];

    /// A power is written `^`, which Python reads before `+` and after `*`.
    ExpressionPower = "expression_power" {}
    |_m, _s| "A power must be written `**`, not `^`.".to_string(),
    suggests ["write `col.height ** 2`".to_string()];

    /// A column or an expression is called, as in `col.age.mean()`, or `col` is.
    ExpressionCalled = "expression_called" {
        /// The names of the column, none for `col` itself.
        names: Vec<String>,
        /// What was given as the only argument, a name, where the call has one.
        given: Option<String>,
    }
    |m, _s| match &m.names[..] {
        [] => "`col` must be followed by the name of a column, not by a call.".to_string(),
        names => format!("`col.{}` must name a column, not a function.", names.join(".")),
    },
    suggests match &m.names[..] {
        [] => {
            let name = m.given.as_deref().unwrap_or("age");
            vec![format!("write `col[{}]`", string(name))]
        }
        [of @ .., f] => {
            let of = if of.is_empty() { "age".to_string() } else { of.join(".") };
            vec![format!("write a function of r8 in its text: `t\"{f}({of})\"`")]
        }
    };

    /// A name is read of an expression that is no column, as in `(col.a + 1).b`.
    ExpressionMember = "expression_member" {
        /// The name.
        name: String,
        /// The expression.
        given: String,
    }
    |m, _s| format!(
        "`.{}` must follow the name of a column, whose field it reads, not the expression `{}`.",
        m.name, m.given
    ),
    suggests [
        "read a field of a column of structs as in `col.visit.age`".to_string(),
        format!("write a function of r8 in its text: `t\"{}({})\"`", m.name, m.given),
    ];

    /// The items of an expression are asked for: by a loop, `len()`, `in`, or a position.
    ExpressionItems = "expression_items" {
        /// The expression.
        given: String,
    }
    |m, _s| format!(
        "The items of `{}` must be read from a table: an expression names columns and holds no values.",
        m.given
    ),
    suggests ["read a column of a table: `visits[\"age\"]`".to_string()];

    /// `col` is given a name that no column takes.
    ExpressionName = "expression_name" {
        /// What was given.
        given: String,
    }
    |m, _s| format!("The name of a column in `col[...]` must be a string that a column can have, not {}.", m.given),
    suggests ["write a name as in `col[\"body mass\"]`".to_string()];

    /// `True` or `False` stands where an expression does, as `col.site in []` gives.
    ExpressionConstant = "expression_constant" {
        /// The argument, or the column that the expression computes.
        argument: String,
        /// The value.
        given: bool,
    }
    |m, s| format!(
        "{} must be an expression of columns, not `{}`.",
        s.name(&m.argument),
        if m.given { "True" } else { "False" }
    ),
    suggests [
        "Python's `in`, `is`, and `==` between its own values give `True` or `False` at once: for one of several values, write `t\"site in {sites}\"`".to_string(),
        "test for a missing value with `t\"is_missing(age)\"`".to_string(),
        "for the same value in each row, write `t\"true\"` or `t\"false\"`".to_string(),
    ];

    /// `map()` is given an expression of columns.
    ExpressionMapped = "expression_mapped" {
        /// The expression.
        given: String,
    }
    |m, _s| format!("`f` must be a function of each column, not the expression `{}`.", m.given),
    suggests ["write `.x` for the column in r8's text: `t\"(.x - mean(.x)) / 2\"`".to_string()];

    /// An attribute of a table's class, which names a column, is compared.
    ColumnKeyCompared = "column_key_compared" {
        /// The attribute, `Visits.age`.
        given: String,
        /// The column.
        column: String,
    }
    |m, _s| format!("A column must be written by `col` in an expression, not as `{}`.", m.given),
    suggests [format!("write `col[{}]`", string(&m.column))];

    /// A name that begins with `_` is read as an attribute, as a protocol of Python or of a
    /// library asks for one.
    ExpressionAttribute = "expression_attribute" {
        /// The name.
        name: String,
    }
    |m, _s| format!("A name that begins with `_` must stand in brackets, not as the attribute `.{}`.", m.name),
    suggests [format!("write `col[{}]` for a column of that name", string(&m.name))];
}

//! The messages of the objects by which Python writes an expression, `col.age > 65`: of
//! their operators, and of what an expression of columns is not, such as a condition of
//! Python's `if`.

use super::messages;
use crate::ir::{FieldPath, Logic};
use crate::message::in_backticks;
use crate::name::is_identifier;
use crate::problem::PythonSyntax;
use crate::rules::fault::ExprPlace;
use crate::rules::operation::HostFunction;
use crate::rules::template::TextGiven;
use crate::rules::text::{as_code, call_text_in, string};

/// A call with its comparisons in parentheses.
const PARENTHESES: &str =
    "write each comparison in parentheses: `(col.age > 65) & (col.site == \"north\")`";

/// The column of the names `names` as Python writes it: `col.visit["body mass"]`.
fn column<'a>(names: impl IntoIterator<Item = &'a str>) -> String {
    let names = names.into_iter().map(|n| match is_identifier(n) {
        true => format!(".{n}"),
        false => format!("[{}]", string(n)),
    });
    format!("col{}", names.collect::<String>())
}

/// The call of `f` with the first argument `x`, and `...` for the others that it needs.
fn call_of(f: &HostFunction, x: &str) -> String {
    let more = if f.operands.len() > 1 && x != "..." {
        ", ..."
    } else {
        ""
    };
    format!("r8.{}({x}{more})", f.name)
}

/// The call to write for the method `name` of the column `x`, whose path in r8's text is
/// `path`: that of r8's function of the same task, or one of r8's functions as an example.
fn calls(name: &str, x: &str, path: &Option<FieldPath>) -> String {
    if let Some(f) = HostFunction::for_task(name) {
        return format!(
            "write a function of r8 before the column: `{}`",
            call_of(&f, x)
        );
    }
    match path {
        Some(path) if matches!(name, "is_missing" | "is_null" | "isna" | "isnull") => {
            let text = call_text_in(&Logic::Path(path.clone()), &PythonSyntax);
            format!("test for a missing value with `t\"is_missing({text})\"`")
        }
        _ => format!("write a function of r8 before the column, as in `r8.mean({x})`"),
    }
}

/// What `map()` takes: that of a `Vec`, for which `is_vec` is true, a template string, and
/// that of a table a function of Python too.
fn function_form(is_vec: bool) -> &'static str {
    match is_vec {
        true => "a template string of r8's text",
        false => "a function of Python or a template string of r8's text",
    }
}

/// The plain text `text`, given where an expression of r8 stands, as what to write
/// instead: a template string of it, or the column and the constant where it is a name
/// alone. A text that r8 does not read keeps its braces, which Python's `f"..."` fills.
fn instead(text: &str, is_function: bool) -> Vec<String> {
    let place = match is_function {
        true => ExprPlace::Arrays,
        false => ExprPlace::Calculation,
    };
    let given = TextGiven::plain(text);
    let (is_read, name) = match is_function {
        true => (given.parse_function(place, &PythonSyntax).is_ok(), None),
        false => match given.parse(place, &PythonSyntax) {
            Ok(Logic::Path(p)) => (true, Some(p)),
            read => (read.is_ok(), None),
        },
    };
    if let Some(name) = name {
        let constant = as_code(&string(text), &PythonSyntax);
        return vec![
            format!(
                "write a column as `{}`",
                column(name.names().iter().map(|n| &**n))
            ),
            format!("write the same text for each row as `{constant}`"),
        ];
    }
    let code = match is_read {
        true => as_code(text, &PythonSyntax),
        false => format!("t{}", string(text)),
    };
    vec![format!(
        "write r8's text in a template string: {}",
        in_backticks(&code)
    )]
}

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
        "for one of several values, write `r8.is_in(col.site, sites)`".to_string(),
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
        /// Whether it is an argument of a function.
        call: bool,
        /// Whether it is a value of `r8.if_else()`, which can be missing.
        branch: bool,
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
        true if m.call && !m.branch => vec!["give a value that is not missing".to_string()],
        true if m.call => vec!["write a missing value in r8's text: `t\"if age < 0 {{ missing }} else {{ age }}\"`".to_string()],
        true => vec!["test for a missing value with `t\"is_missing(age)\"`".to_string()],
        false if m.call => vec!["write a column as `col.age`, and several values as a list: `[\"north\", \"south\"]`".to_string()],
        false => vec!["write a column as `col.age`, and a constant as Python does: `col.age > 65`".to_string()],
    };

    /// An operand is an integer beyond R8's.
    OperandInteger = "expression_integer" {
        /// The side, with the operator.
        side: String,
    }
    |m, _s| format!(
        "An integer in {} must be from -2,147,483,647 to 2,147,483,647.",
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
names => format!("`{}` must name a column, not a function.", column(names.iter().map(|n| &**n))),
    },
    suggests match &m.names[..] {
        [] => {
            let name = m.given.as_deref().unwrap_or("age");
            vec![format!("write `col[{}]`", string(name))]
        }
        [of @ .., f] => {
            let of = if of.is_empty() { vec!["age"] } else { of.iter().map(|n| &**n).collect() };
            vec![calls(f, &column(of.iter().copied()), &FieldPath::new(&of).ok())]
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
    suggests {
        let field = "read a field of a column of structs as in `col.visit.age`".to_string();
        let call = HostFunction::for_task(&m.name)
            .map(|f| format!("write a function of r8 around the expression: `{}`", call_of(&f, "...")));
        [field].into_iter().chain(call).collect::<Vec<_>>()
    };

    /// The items of an expression are asked for: by a loop, `len()`, `in`, or a position.
    ExpressionItems = "expression_items" {
        /// The expression.
        given: String,
    }
    |m, _s| format!(
        "The items of `{}` must be read from a table: an expression names columns and holds no values.",
        m.given
    ),
    suggests [
        "read a column of a table: `visits[\"age\"]`".to_string(),
        "for one value of all rows, write a function of r8: `r8.sum(col.age)`".to_string(),
    ];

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
        "Python's `in`, `is`, and `==` between its own values give `True` or `False` at once: for one of several values, write `r8.is_in(col.site, sites)`".to_string(),
        "test for a missing value with `t\"is_missing(age)\"`".to_string(),
        "for the same value in each row, write `t\"true\"` or `t\"false\"`".to_string(),
    ];

    /// `map()` is given an expression of columns.
    ExpressionMapped = "expression_mapped" {
        /// The expression.
        given: String,
        /// Whether `map()` is that of a `Vec`.
        is_vec: bool,
    }
    |m, _s| format!("`f` must be {}, not the expression `{}`.", function_form(m.is_vec), m.given),
    suggests ["write `.x` for the column in r8's text: `t\".x * 2\"`".to_string()];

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

    /// A function of r8 is given no expression.
    FunctionOperands = "expression_function" {
        /// The function, `r8.mean`.
        function: String,
        /// The first argument; `None` for a call without one.
        given: Option<String>,
        /// The first argument, where it is a string, as a column's name is given.
        name: Option<String>,
    }
    |m, _s| format!(
        "`{}()` must be given a column, such as `col.age`, or an expression of columns, not {}.",
        m.function,
        m.given.as_deref().unwrap_or("an empty call")
    ),
    suggests match &m.name {
        Some(name) => vec![format!("write the column `{}` as `{}`", name, column([&**name]))],
        None => vec!["compute with the column of a table: `visits.summarize({\"result\": r8.mean(col.age)})`".to_string()],
    };

    /// A condition of `r8.if_else()` is a constant.
    BranchCondition = "expression_branch" {
        /// The constant.
        given: String,
    }
    |m, _s| format!("A condition of `r8.if_else()` must be a condition on columns, not {}.", m.given),
    suggests ["write each condition before its value: `r8.if_else(col.age > 60, \"old\", \"young\")`".to_string()];

    /// `r8.if_else()` ends with a condition and its value.
    BranchCount = "expression_branches" {
        /// The count of the arguments.
        count: u64,
    }
    |m, _s| format!(
        "`r8.if_else()` must end with the value of the rows where no condition is true: an odd number of arguments, not {}.",
        m.count
    ),
    suggests ["write `r8.if_else(col.age > 60, \"old\", col.age > 18, \"adult\", \"young\")`".to_string()];

    /// A function of Python that computes with a number is given an expression.
    ExpressionBuiltin = "expression_builtin" {
        /// The function as Python names it, `math.floor`.
        function: String,
        /// The function of r8.
        name: String,
        /// The expression.
        given: String,
    }
    |m, _s| format!("Python's `{}()` must be given a number, not the expression `{}`.", m.function, m.given),
    suggests [format!("write r8's function: `r8.{}(col.age)`", m.name)];

    /// Another object stands where an expression does, such as a plain string.
    ExpressionForm = "expression_form" {
        /// The argument, or the column that the expression computes.
        argument: String,
        /// What was given.
        given: String,
        /// The text, where a string was given.
        text: Option<String>,
        /// Whether the argument is the function of `map()`.
        function: bool,
        /// Whether that `map()` is one of a `Vec`.
        is_vec: bool,
    }
    |m, s| {
        let must = match m.function {
            true => function_form(m.is_vec),
            false => "an expression of columns or a template string of r8's text",
        };
        format!("{} must be {must}, not {}.", s.name(&m.argument), m.given)
    },
    suggests match (&m.text, m.function) {
        (Some(text), _) => instead(text, m.function),
        (None, true) => vec!["write the name of a function, `t\"sqrt\"`, or `.x` for the column, `t\".x * 2\"`".to_string()],
        (None, false) => vec!["write an expression as `col.age > 65`".to_string()],
    };
}

//! The help of the types, the operators, and the words of r8, in the parts of the help of a
//! function.

use crate::help::{ArgumentHelp, FunctionHelp, sentence};
use crate::highlight::Highlight;

/// The heading of the types in a list.
pub(crate) const TYPES: &str = "Types";

const OPERATORS: &str = "Operators and words";

/// A type, an operator, or a word. A text holds code between backticks.
#[derive(Debug, Clone, Copy)]
struct Topic {
    name: &'static str,
    /// How it is written, before the limits of a type.
    form: &'static str,
    /// What it does, after its name.
    does: &'static str,
    /// What a type holds, or what an operator gives, in sentences.
    gives: &'static str,
    /// The type of the result of an operator, as [`FunctionHelp::result`] states it.
    result: Option<&'static str>,
    /// The limits of a type.
    limits: &'static [Limit],
    examples: &'static [&'static str],
    more: Option<(&'static str, &'static [&'static str])>,
}

/// The name of a limit, what it takes, its default, empty for none, and what it means.
type Limit = (&'static str, &'static str, &'static str, &'static str);

const fn topic(name: &'static str, does: &'static str, gives: &'static str) -> Topic {
    Topic {
        name,
        form: name,
        does,
        gives,
        result: None,
        limits: &[],
        examples: &[],
        more: None,
    }
}

/// An operator between two values, or a word, in its `form`.
const fn operator(
    [name, form]: [&'static str; 2],
    does: &'static str,
    gives: &'static str,
    result: Option<&'static str>,
    examples: &'static [&'static str],
) -> Topic {
    Topic {
        form,
        result,
        examples,
        ..topic(name, does, gives)
    }
}

impl Topic {
    const fn limits(self, limits: &'static [Limit]) -> Topic {
        Topic { limits, ..self }
    }

    const fn examples(self, examples: &'static [&'static str]) -> Topic {
        Topic { examples, ..self }
    }

    const fn more(self, does: &'static str, examples: &'static [&'static str]) -> Topic {
        Topic {
            more: Some((does, examples)),
            ..self
        }
    }

    fn help(&self, group: &'static str) -> FunctionHelp {
        let limit = |&(name, takes, default, means): &Limit| ArgumentHelp {
            name: name.into(),
            meaning: sentence(means),
            takes: takes.into(),
            default: Some(default.to_string()).filter(|d| !d.is_empty()),
            is_required: false,
            is_by_name_alone: true,
            is_repeated: false,
        };
        FunctionHelp {
            function: self.name,
            form: Some(self.form),
            group,
            about: self.does.into(),
            examples: self.examples,
            more: self.more,
            returns: self.gives.into(),
            result: self.result,
            given: "",
            arguments: self.limits.iter().map(limit).collect(),
            see_also: Vec::new(),
        }
    }
}

/// The help of each type, operator, and word, in the order of a list.
pub(crate) fn helps() -> impl Iterator<Item = FunctionHelp> {
    let types = OF_TYPES.iter().map(|t| t.help(TYPES));
    types.chain(OF_OPERATORS.iter().map(|t| t.help(OPERATORS)))
}

/// The help of the type, the operator, or the word `name`.
pub(crate) fn help_of(name: &str) -> Option<FunctionHelp> {
    let name = if name == "else" { "if" } else { name };
    helps().find(|h| h.function == name)
}

/// What the type `name` holds, after its name: "holds a whole number"; empty for another name.
pub(crate) fn purpose(name: &str) -> &'static str {
    OF_TYPES
        .iter()
        .find(|t| t.name == name)
        .map_or("", |t| t.does)
}

/// What the name of a page is, by which a host colors it: a type, or else a function, whose color
/// an operator and a word share in a list.
pub(crate) fn part_of(name: &str) -> Highlight {
    match OF_TYPES.iter().any(|t| t.name == name) {
        true => Highlight::Type,
        false => Highlight::Function,
    }
}

/// The word that names the page of `name` in an address of the documentation: `name` itself, or a
/// word for an operator of signs, `remainder` for `%`.
pub fn page_address(name: &str) -> &str {
    match name {
        "+" => "add",
        "-" => "subtract",
        "*" => "multiply",
        "/" => "divide",
        "^" => "power",
        "%" => "remainder",
        "==" => "equal",
        "!=" => "not-equal",
        "<" => "less",
        "<=" => "less-or-equal",
        ">" => "greater",
        ">=" => "greater-or-equal",
        "&&" => "and",
        "||" => "or",
        "!" => "not",
        "??" => "coalesce",
        "|>" => "pipe",
        "@" => "session-value",
        word => word,
    }
}

/// The names of the types and the words, for the nearest one to an unknown name.
pub(crate) fn names() -> impl Iterator<Item = &'static str> {
    let names = OF_TYPES.iter().chain(&OF_OPERATORS).map(|t| t.name);
    names.filter(|n| n.starts_with(|c: char| c.is_alphabetic()))
}

const MISSING: Limit = (
    "allow_missing",
    "`logical`",
    "false",
    "whether the value may be `missing`",
);

const INTEGER_LIMITS: [Limit; 5] = [
    (
        "min",
        "`integer`",
        "",
        "the least value. Without it, no value is too small",
    ),
    (
        "max",
        "`integer`",
        "",
        "the greatest value. Without it, no value is too large",
    ),
    (
        "values",
        "`Array<integer>`",
        "",
        "the only values allowed. Without it, every one within the other limits is",
    ),
    (
        "whole_doubles",
        "`logical`",
        "false",
        "whether a double that is a whole number, such as `5.0`, is taken too, and stored as an integer",
    ),
    MISSING,
];

const DOUBLE_LIMITS: [Limit; 7] = [
    (
        "min",
        "`double`",
        "",
        "the least value. Without it, no value is too small",
    ),
    (
        "max",
        "`double`",
        "",
        "the greatest value. Without it, no value is too large",
    ),
    (
        "exclusive_min",
        "`double`",
        "",
        "in place of `min`, a number that every value is above. Without it, `min` holds",
    ),
    (
        "exclusive_max",
        "`double`",
        "",
        "in place of `max`, a number that every value is below. Without it, `max` holds",
    ),
    (
        "values",
        "`Array<double>`",
        "",
        "the only values allowed. Without it, every one within the other limits is",
    ),
    (
        "integers",
        "`logical`",
        "false",
        "whether an integer, such as `5`, is taken too, and stored as a double",
    ),
    MISSING,
];

const STRING_LIMITS: [Limit; 3] = [
    (
        "pattern",
        "`string`",
        "",
        "a regular expression that every value matches. Without it, any string does",
    ),
    (
        "values",
        "`Array<string>`",
        "",
        "the only values allowed: `[\"low\", \"high\"]`. Without it, any string is",
    ),
    MISSING,
];

const CATEGORICAL_LIMITS: [Limit; 2] = [
    (
        "levels",
        "`Array<string>`",
        "",
        "the categories, in their order. Without it, any categories are allowed",
    ),
    MISSING,
];

const ARRAY_LIMITS: [Limit; 4] = [
    (
        "length",
        "`integer(min = 0)`",
        "",
        "the exact number of items, in place of `min_length` and `max_length`. Without it, those two decide",
    ),
    (
        "min_length",
        "`integer(min = 0)`",
        "",
        "the fewest items. Without it, the array may be empty",
    ),
    (
        "max_length",
        "`integer(min = 0)`",
        "",
        "the most items. Without it, any number is allowed",
    ),
    (
        "unique",
        "`logical`",
        "false",
        "whether each item must differ from the others",
    ),
];

const OF_TYPES: [Topic; 10] = [
    topic("logical", "holds `true` or `false`", "A condition such as `crp > 10` gives it.")
        .limits(&[MISSING])
        .examples(&["labs |> set({is_high: crp > 10})"]),
    topic(
        "integer",
        "holds a whole number",
        "From -2,147,483,647 to 2,147,483,647. A number written without a decimal point, such as `5`, is one.",
    )
    .limits(&INTEGER_LIMITS)
    .examples(&[
        "labs |> select(each(base_type = \"integer\"))",
        "workflow start(text: File, n: integer(min = 1) = 5) -> File {\n  program(\"head\", [\"-n\", n, text], stdout = output_file(\"start.txt\"))\n}",
    ]),
    topic(
        "double",
        "holds a number with decimal places",
        "A number written with a decimal point, such as `5.0`, is one, and so is the result of `/`. It keeps about 16 digits. A parameter of a workflow states limits: `double(min = 0.0, max = 1.0)`.",
    )
    .limits(&DOUBLE_LIMITS)
    .examples(&[
        "labs |> select(each(base_type = \"double\"))",
        "labs |> filter(crp > 10.5)",
    ]),
    topic(
        "string",
        "holds text, in double quotes",
        "Any characters of Unicode: `\"north\"`. Upper and lower case differ.",
    )
    .limits(&STRING_LIMITS)
    .examples(&[
        "labs |> filter(site == \"north\")",
        "workflow ranked(x: File, by: string(values = [\"-n\", \"-r\"])) -> File {\n  program(\"sort\", [by, x], stdout = output_file(\"ranked.txt\"))\n}",
    ]),
    topic(
        "categorical",
        "holds one of a set of categories, its levels",
        "Each level is a string. The levels have an order in tables and charts, and none is greater than another. `set_levels()` makes such a column.",
    )
    .limits(&CATEGORICAL_LIMITS)
    .examples(&["labs |> set_levels(site, [\"south\", \"north\", \"east\"])"]),
    topic(
        "ordinal",
        "holds one of a set of categories, from the lowest to the highest",
        "Each level is a string, and a later one is greater than an earlier one, as in the stages I, II, and III.",
    )
    .limits(&CATEGORICAL_LIMITS),
    Topic {
        form: "Array<double>",
        ..topic(
            "Array",
            "holds items of one type, in order",
            "`<>` holds the type of the items: `Array<string>` is an array of strings, such as `[\"north\", \"south\"]`.",
        )
    }
    .limits(&ARRAY_LIMITS)
    .examples(&[
        "wanted = [\"north\", \"south\"]",
        "labs |> filter(site in @wanted)",
        "workflow joined(parts: Array<File>(min_length = 1)) -> File {\n  program(\"cat\", [parts], stdout = output_file(\"joined.txt\"))\n}",
    ])
    .more(
        "An array of rows and columns has two dimensions, `Array<double, 2>`. Its one limit, `dim`, holds the size of each, with `_` for any size: `Array<double, 2>(dim = [_, 3])` has three columns.",
        &[],
    ),
    Topic {
        form: "BTreeMap<string, double>",
        ..topic(
            "BTreeMap",
            "holds values of one type by their names, sorted by name",
            "`<>` holds `string`, the type of the names, and the type of the values. `IndexMap` keeps the order in which the names are given.",
        )
    },
    Topic {
        form: "IndexMap<string, double>",
        ..topic(
            "IndexMap",
            "holds values of one type by their names, in the order given",
            "`<>` holds `string`, the type of the names, and the type of the values. `BTreeMap` sorts by name.",
        )
    },
    Topic {
        form: "optional(Array<double>)",
        ..topic(
            "optional",
            "admits that no value is given",
            "A value of the type in parentheses, or none at all. For a single number, string, or date that may be absent, write `integer(allow_missing = true)`.",
        )
    },
];

const NUMBER: Option<&str> = Some("`integer` or `double`");
const LOGICAL: Option<&str> = Some("`logical`");

/// What each operator between two numbers does with a missing value.
const ARITHMETIC: &str = "Two integers give an integer, and any other pair a double. Where either number is missing, it gives `missing`.";

/// What a comparison of order takes.
const ORDER: &str = "Numbers, dates, and date-times, where one before another is less. Where either is missing, it gives `missing`, and `filter()` refuses a condition that is missing.";

const OF_OPERATORS: [Topic; 24] = [
    operator(["|>", "x |> f()"], "gives the value before it to the function after it", "What the function gives: `labs |> sort(crp)` is `sort(labs, crp)`. The value is the first argument, or `data` of a chart.", None, &["labs |> filter(crp > 10) |> sort(crp)", "labs |> filter(crp |> log() > 1)"]),
    operator(["@", "@name"], "reads a value of the session inside a calculation", "The value of that name. A name without `@` is a column.", None, &["limit = 10", "labs |> filter(crp > @limit)"]),
    operator(["const", "const name = value"], "gives a name a value that no other line of a script changes", "The name stands for its value, as after `name = value`. A script holds one definition of it. At the prompt and in a notebook another `const` gives it a new value, and r8 then names the results that were made with the earlier one. The same line again, over the same values, changes nothing.", None, &["const min_age = 18\nadults = labs |>\n  filter(age >= @min_age)"]),
    operator(["args", "args { name: type = default }"], "declares the arguments that a run of a script takes", "Each argument is a constant of the script. `r8 study.r8 --cutoff=50` gives `cutoff` a value, and without one it takes its default. An argument without a default is required, and `r8 study.r8 --help` lists them all. The block stands once, at the top of the script or below `metadata`. `#[description(\"...\")]` above a name says what the argument is, and `#[unit(\"...\")]` gives its unit.", None, &["args {\n  #[description(\"The lowest CRP that counts as high.\")]\n  #[unit(\"mg/L\")]\n  cutoff: double = 10.0,\n}"]),
    operator(["assert", "assert table { condition }"], "ends the run where a condition is not true", "Each condition stands on its own line. After the name of a table, it is tested in every row, and a name in it is a column. Without a table, `assert { sum(weights) == 1 }`, a name is a value of the session. A condition that is `missing` fails as well. The message shows the first rows that fail, and the lines of `///` above the condition, which state why it must be true.", None, &["assert labs {\n  /// Each patient has one row.\n  n_distinct(id) == n()\n  crp >= 0 || is_missing(crp)\n}"]),
    operator(["+", "x + y"], "adds two numbers", ARITHMETIC, NUMBER, &["labs |> set({next_age: age + 1})"]),
    operator(["-", "x - y"], "subtracts the second number from the first, or changes the sign of one", ARITHMETIC, NUMBER, &["labs |> set({above: crp - 10, negative: -crp})"]),
    operator(["*", "x * y"], "multiplies two numbers", ARITHMETIC, NUMBER, &["labs |> set({crp_ug: crp * 1000})"]),
    operator(["/", "x / y"], "divides the first number by the second", "Two integers give a double too: `7 / 2` is 3.5, and `floor_div(7, 2)` is 3. Where either is missing, it gives `missing`.", Some("`double`"), &["labs |> set({ratio: crp / age})"]),
    operator(["%", "x % y"], "gives what is left of the first number after division by the second", "The result has the sign of the second number: `-1 % 7` is 6. Two integers give an integer, and any other pair a double. Where either number is missing, it gives `missing`.", NUMBER, &["labs |> set({last_digit: age % 10})"]),
    operator(["^", "x ^ y"], "raises the first number to the power of the second", "It binds before the sign: `-2 ^ 2` is -4. Where either is missing, it gives `missing`.", Some("`double`"), &["labs |> set({squared: age ^ 2})"]),
    operator(["==", "x == y"], "tells whether two values are equal", "Two values of one type; an integer and a double compare as numbers. Where either is missing, it gives `missing`: `is_missing(crp)` finds a missing value, and `crp == missing` is an error.", LOGICAL, &["labs |> filter(site == \"north\")"]),
    operator(["!=", "x != y"], "tells whether two values differ", "Two values of one type; an integer and a double compare as numbers. Where either is missing, it gives `missing`.", LOGICAL, &["labs |> filter(site != \"north\")"]),
    operator(["<", "x < y"], "tells whether the first value is less than the second", ORDER, LOGICAL, &["labs |> filter(crp < 10)"]),
    operator(["<=", "x <= y"], "tells whether the first value is less than the second, or equal", ORDER, LOGICAL, &["labs |> filter(age <= 60)"]),
    operator([">", "x > y"], "tells whether the first value is greater than the second", ORDER, LOGICAL, &["labs |> filter(crp > 10)"]),
    operator([">=", "x >= y"], "tells whether the first value is greater than the second, or equal", ORDER, LOGICAL, &["labs |> filter(visit >= \"2026-01-15\")"]),
    operator(["in", "x in [y, z]"], "tells whether a value is one of a list", "Where the value is missing, it gives `missing`.", LOGICAL, &["labs |> filter(site in [\"north\", \"south\"])"]),
    operator(["&&", "x && y"], "tells whether both conditions are true", "`false` where one is `false`, also beside a missing one. Otherwise, where either is missing, it gives `missing`.", LOGICAL, &["labs |> filter(crp > 10 && age >= 18)"]),
    operator(["||", "x || y"], "tells whether at least one of two conditions is true", "`true` where one is `true`, also beside a missing one. Otherwise, where either is missing, it gives `missing`. `&&` binds first.", LOGICAL, &["labs |> filter(crp > 10 || is_missing(crp))"]),
    operator(["!", "!x"], "tells whether a condition is false", "Where the condition is missing, it gives `missing`. It binds before a comparison: `!(crp > 10)` takes parentheses.", LOGICAL, &["labs |> filter(!is_missing(crp))"]),
    operator(["??", "x ?? y"], "gives the first value, and the second where the first is missing", "Two values of one type; an integer and a double give a double, and a categorical column gives strings. `x ?? y ?? 0` tries each in turn. It takes all that stands on each side: `crp > 10 ?? false` is `(crp > 10) ?? false`. Arithmetic beside it takes parentheses, `(crp ?? 0) + 1`. `NaN` is a number and stays: `nan_to_missing()` makes it `missing`.", None, &["labs |> set({filled: crp ?? mean(crp, skip_missing = true)})", "labs |> filter(crp > 10 ?? false)"]),
    topic("missing", "stands for a value that is absent", "It takes the type of its column, or of the values that a calculation gives in other rows. An empty cell of a file is missing, and `is_missing()` finds it. A calculation with a missing value gives `missing`, and `filter()` refuses a condition that is missing in a row: `crp > 10 ?? false` leaves the row out.")
        .examples(&[
            "labs |> set({crp: if crp > 100 { missing } else { crp }})",
            "labs |> filter(!is_missing(crp))",
        ]),
    operator(["if", "if x { y } else { z }"], "gives one value where a condition is true, and another where it is false", "The two values have one type, or are an integer and a double, which give a double. `else` is required, and `else if` adds a condition: the first that is true decides. A missing condition gives `missing`, also before a later one.", None, &[
        "labs |> set({level: if crp > 10 { \"high\" } else { \"normal\" }})",
        "labs |> set({risk: if crp > 9 { 2 } else if crp > 5 { 1 } else { 0 }})",
    ]),
];

#[cfg(test)]
mod tests {
    use crate::{Session, Transcript};

    #[test]
    fn the_operators_give_what_their_help_states() {
        for (text, expected) in [
            ("7 / 2", "3.5"),
            ("floor_div(7, 2)", "3"),
            ("-1 % 7", "6"),
            ("-2 ^ 2", "-4.0"),
            ("2 + 3", "5"),
            ("2 * 3.0", "6.0"),
            ("1 == 1.0", "true"),
            ("1 + missing", "missing"),
            ("!missing", "missing"),
            ("true || missing", "true"),
            ("false && missing", "false"),
            ("true && missing", "missing"),
            ("true || false && false", "true"),
            ("missing ?? missing ?? 0", "0"),
            ("true && missing ?? false", "false"),
            ("(missing ?? 1) + 1.5", "2.5"),
            ("is_nan(NaN ?? 1.0)", "true"),
            ("if false { 1 } else if true { 2 } else { 3 }", "2"),
        ] {
            let mut printed = Transcript::default();
            let ran = Session::new().run(text, &mut printed);
            ran.unwrap_or_else(|e| panic!("{text}: {}", e.error.headline));
            assert_eq!(printed.text().trim_end(), expected, "{text}");
        }
    }
}

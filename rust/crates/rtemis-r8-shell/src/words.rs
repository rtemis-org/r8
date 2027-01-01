//! The help of the words of a calculation: the functions that `set()`, `filter()`, and
//! `summarize()` read inside it, and `each()`.

use rtemis_r8::rules::operand_counts;
use rtemis_r8_parser::{
    Form, Operator, is_na_rm_allowed, named_arguments, operand_names, r8_spelling,
};

use crate::help::{ArgumentHelp, BY_POSITION_OR_NAME, FunctionHelp, sentence};

/// What a word gives, and one statement over the table `labs` that uses it. A text holds
/// code between backticks.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct Word {
    pub name: &'static str,
    /// What it gives, after its name: "the mean of the values".
    pub gives: &'static str,
    pub example: &'static str,
    /// What a user who knows its name alone gets wrong.
    pub note: Option<&'static str>,
    /// What it does with a missing value, where that is not what its group does.
    missing: Option<&'static str>,
    /// Each argument: its name, what it takes as [`ArgumentHelp::takes`] states it, and what it
    /// means.
    /// A call gives an operand by its place or by its name ([`operand_names`]), `group` of
    /// `extract_match()` by its name, and the names of `each` by their places.
    pub arguments: &'static [Argument],
    /// The type of what it gives, as [`FunctionHelp::result`] states it.
    result: &'static str,
    /// What the name is beside a function, as [`FunctionHelp::more`] states it.
    more: Option<(&'static str, &'static [&'static str])>,
}

/// The name of an argument, what it takes, and what it means.
type Argument = (&'static str, &'static str, &'static str);

const fn word(name: &'static str, gives: &'static str, example: &'static str) -> Word {
    Word {
        name,
        gives,
        example,
        note: None,
        missing: None,
        arguments: &[],
        result: "",
        more: None,
    }
}

impl Word {
    const fn note(self, note: &'static str) -> Word {
        Word {
            note: Some(note),
            ..self
        }
    }

    const fn missing(self, missing: &'static str) -> Word {
        Word {
            missing: Some(missing),
            ..self
        }
    }

    const fn arguments(self, arguments: &'static [Argument]) -> Word {
        Word { arguments, ..self }
    }

    const fn result(self, result: &'static str) -> Word {
        Word { result, ..self }
    }

    const fn more(self, does: &'static str, examples: &'static [&'static str]) -> Word {
        Word {
            more: Some((does, examples)),
            ..self
        }
    }

    /// The operator that the word calls; `None` for `each`.
    fn operator(&self) -> Option<Operator> {
        let is_named = |op: &Operator| r8_spelling(*op, Form::Function) == Some(self.name);
        Operator::ALL.iter().copied().find(is_named)
    }

    /// The help of each argument, `skip_missing` last, which a call gives by its name alone.
    fn argument_helps(&self) -> Vec<ArgumentHelp> {
        let help = |name: &str, meaning: &str, takes: &str| ArgumentHelp {
            name: name.into(),
            meaning: sentence(meaning),
            takes: takes.into(),
            default: None,
            is_required: true,
            is_by_name_alone: false,
            is_repeated: false,
        };
        let op = self.operator();
        let of = self.arguments.iter();
        let mut out: Vec<_> = of
            .map(|(name, takes, means)| ArgumentHelp {
                default: default_of(self.name, name),
                ..help(name, means, takes)
            })
            .collect();
        if self.name == EACH.name {
            for (i, a) in out.iter_mut().enumerate() {
                (a.is_required, a.is_by_name_alone) = (false, i > 0);
            }
        }
        // The operands that a call can leave out follow the others.
        let least = op
            .and_then(operand_counts)
            .map_or(out.len(), |c| *c.start());
        for a in out.iter_mut().skip(least) {
            a.is_required = false;
        }
        if let [first, ..] = &mut out[..] {
            first.is_repeated = matches!(&*first.name, "values" | "parts" | "names");
        }
        if let Some((names, _)) = op.and_then(named_arguments) {
            for a in out.iter_mut().filter(|a| names.contains(&&*a.name)) {
                (a.is_required, a.is_by_name_alone) = (false, true);
            }
        }
        if op.is_some_and(is_na_rm_allowed) {
            out.push(ArgumentHelp {
                is_required: false,
                is_by_name_alone: true,
                default: Some("false".into()),
                ..help(
                    SKIP_MISSING,
                    "whether to leave out the missing values",
                    "`logical`",
                )
            });
        }
        out
    }
}

/// The value that stands for the argument `name` of the word `word` where a call leaves it out;
/// `None` for one that has none.
fn default_of(word: &str, name: &str) -> Option<String> {
    let default = match (word, name) {
        ("cor", "coefficient") => "\"pearson\"",
        ("round", "digits") => "0",
        _ => return None,
    };
    Some(default.to_string())
}

/// The argument of most functions that read many numbers, and those of the functions that read
/// one value of each row.
const NUMBERS: [Argument; 1] = [("x", "`Array<double>`", "the numbers")];
const NUMBER: [Argument; 1] = [("x", "`double`", "the numbers")];
const STRING: [Argument; 1] = [("x", "`string`", "the strings")];
const VALUES: [Argument; 1] = [("x", OF_ANY_TYPE, "the values")];
const IN_ORDER: [Argument; 1] = [("x", OF_ANY_TYPE, "numbers, dates, or date-times")];

/// What an argument takes that reads values of several types.
const OF_ANY_TYPE: &str = "column or calculation";

/// What an argument takes that is a day or an instant, whose clocks may have any time zone.
const DATE_OR_TIME: &str = "`date` or date-time";

/// What an argument takes that has a clock time, of a stated time zone or of none.
const OF_A_CLOCK: &str = "date-time, or date and clock time";
const CLOCKS: [Argument; 1] = [("x", OF_A_CLOCK, "the date-times")];

/// What an argument takes that has a day.
const OF_A_DAY: &str = "`date`, date-time, or date and clock time";
const DAYS: [Argument; 1] = [("x", OF_A_DAY, "the dates or the date-times")];

/// What an argument takes that reads one string as a list of one.
const ONE_OR_MORE: &str = "`string` or `Array<string>`";

/// What an argument takes that is a string to look for, one of several, or a column of them.
const SOUGHT: &str = "column, `string`, or `Array<string>`";

/// The type of the result of a function that computes integers from integers.
const AS_ITS_NUMBERS: &str = "`integer` or `double`";

/// The type of the result of a function that gives one of the values that it reads.
const AS_X: &str = "type of `x`";

/// The argument of a function of many rows that leaves out the missing values.
const SKIP_MISSING: &str = "skip_missing";

/// The help of the word `name`, in the parts of the help of a function of the shell.
pub(crate) fn help_of(name: &str) -> Option<FunctionHelp> {
    let (group, word) = word_of(name)?;
    let returns = [Some(group.all), group.missing(word), word.note];
    let returns: Vec<_> = returns.into_iter().flatten().collect();
    Some(FunctionHelp {
        function: word.name,
        form: None,
        group: group.heading,
        about: format!("gives {}", word.gives),
        examples: std::slice::from_ref(&word.example),
        more: word.more,
        returns: returns.join(" "),
        result: Some(word.result),
        given: match word.operator().map(operand_names) {
            None | Some([]) => "by position",
            Some(_) => BY_POSITION_OR_NAME,
        },
        arguments: word.argument_helps(),
        see_also: Vec::new(),
    })
}

/// `(help, operands, named) -> place`: the argument of the word of `help` at the cursor of a
/// call, after `operands` arguments, where `named` is the name written there.
pub(crate) fn argument_at(
    help: &FunctionHelp,
    operands: usize,
    named: Option<&str>,
) -> Option<usize> {
    let of = |name: &str| help.arguments.iter().position(|a| a.name == name);
    if let Some(name) = named {
        return of(name);
    }
    let first = help.arguments.first()?;
    let place = if first.is_repeated { 0 } else { operands };
    help.arguments
        .get(place)
        .filter(|a| !a.is_by_name_alone)
        .map(|_| place)
}

/// The words, in the order of the index.
pub(crate) fn words() -> impl Iterator<Item = &'static Word> {
    GROUPS.iter().flat_map(|g| g.words)
}

/// Words that read alike.
#[derive(Debug, Clone, Copy)]
pub(crate) struct Group {
    pub heading: &'static str,
    /// What all of them read or give.
    pub all: &'static str,
    /// What they do with a missing value, unless the word has a text of its own.
    missing: Option<&'static str>,
    pub words: &'static [Word],
}

/// The words, in the order in which the index lists them.
pub(crate) const GROUPS: [Group; 4] = [
    Group {
        heading: "Functions of many rows",
        all: "One value of all rows, or of those of each group of `by`.",
        missing: Some(
            "If one value is missing, the result is `missing`. \
             `skip_missing = true` leaves the missing values out, and \
             `skip_missing = @flag` takes `true` or `false` from the session's value `flag`.",
        ),
        words: &OF_MANY_ROWS,
    },
    Group {
        heading: "Functions inside a function of many rows",
        all: "The values of a column that the function around it reads.",
        missing: None,
        words: &[OMIT_MISSING],
    },
    Group {
        heading: "Functions of each row",
        all: "One value for each row.",
        missing: Some("Where it reads a missing value, it gives `missing`."),
        words: &OF_EACH_ROW,
    },
    Group {
        heading: "Functions of several columns",
        all: "Columns, each for a calculation of its own, or their names in `select()` and `drop()`.",
        missing: None,
        words: &[EACH],
    },
];

impl Group {
    /// What `word`, one of the group, does with a missing value.
    pub fn missing(&self, word: &Word) -> Option<&'static str> {
        word.missing.or(self.missing)
    }
}

/// The help of the word `name`; with its group; `None` for one that no
/// calculation over a table reads.
pub(crate) fn word_of(name: &str) -> Option<(&'static Group, &'static Word)> {
    let mut words = (GROUPS.iter()).flat_map(|g| g.words.iter().map(move |w| (g, w)));
    words.find(|(_, w)| w.name == name)
}

const OMIT_MISSING: Word = word(
    "omit_missing",
    "the values without the missing ones",
    "labs |> summarize({mean_crp: mean(omit_missing(crp))}, by = site)",
)
.note("It also gives an array without its missing items: `omit_missing([4, missing])` is `[4]`.")
.missing("It leaves out every missing value. `NaN` is a number and stays.")
.arguments(&VALUES)
.result("values of `x`");

const OF_MANY_ROWS: [Word; 18] = [
    word(
        "n",
        "the number of rows",
        "labs |> summarize({patients: n()}, by = site)",
    )
    .note("It takes no argument.")
.missing("It counts the rows with missing values too.")
    .result("`integer`"),
    word(
        "count",
        "the number of rows where a condition is true",
        "labs |> summarize({high: count(crp > 10, skip_missing = true)})",
    )
    .arguments(&[("x", "condition", "the condition, a calculation that is `true` or `false`")])
    .result("`integer`"),
    word(
        "n_missing",
        "the number of missing values",
        "labs |> summarize({unknown: n_missing(crp)}, by = site)",
    )
    .missing("It always gives a number, and takes no `skip_missing`.")
    .arguments(&VALUES)
    .result("`integer`"),
    word(
        "n_nonmissing",
        "the number of values that are not missing",
        "labs |> summarize({measured: n_nonmissing(crp)}, by = site)",
    )
    .missing("It always gives a number, and takes no `skip_missing`. `NaN` is counted.")
    .arguments(&VALUES)
    .result("`integer`"),
    word(
        "n_distinct",
        "the number of different values",
        "labs |> summarize({sites: n_distinct(site)})",
    )
    .missing("All missing values together count as one. `skip_missing = true` leaves them out.")
    .arguments(&VALUES)
    .result("`integer`"),
    word(
        "sum",
        "the sum of the numbers",
        "labs |> summarize({total: sum(crp, skip_missing = true)}, by = site)",
    )
    .note("If `skip_missing = true` leaves no value, the sum is 0.")
    .arguments(&NUMBERS)
    .result(AS_ITS_NUMBERS),
    word(
        "mean",
        "the mean of the numbers",
        "labs |> summarize({mean_crp: mean(crp, skip_missing = true)}, by = site)",
    )
    .arguments(&NUMBERS)
    .result("`double`"),
    word(
        "median",
        "the number in the middle, when they are sorted",
        "labs |> summarize({middle: median(crp, skip_missing = true)}, by = site)",
    )
    .note("Of an even count, it is the mean of the two in the middle.")
    .arguments(&NUMBERS)
    .result("`double`"),
    word(
        "quantile",
        "the number below which a given part of the numbers lies",
        "labs |> summarize({q90: quantile(crp, 0.9, skip_missing = true)})",
    )
    .note("Where the quantile falls between two numbers, it is computed from both, as R does by default.")
    .arguments(&[
        ("x", "`Array<double>`", "the numbers"),
        (
            "p",
            "`double(min = 0.0, max = 1.0)`",
            "the part of the numbers that lies below: 0.9 for 90%",
        ),
    ])
    .result("`double`"),
    word(
        "sd",
        "the standard deviation of the numbers",
        "labs |> summarize({spread: sd(crp, skip_missing = true)}, by = site)",
    )
    .note("It divides by the count minus 1, so one number alone gives `missing`.")
    .arguments(&NUMBERS)
    .result("`double`"),
    word(
        "variance",
        "the variance of the numbers",
        "labs |> summarize({spread: variance(crp, skip_missing = true)}, by = site)",
    )
    .note("It divides by the count minus 1, so one number alone gives `missing`.")
    .arguments(&NUMBERS)
    .result("`double`"),
    word(
        "cor",
        "the correlation of two columns of numbers, one value from -1 to 1",
        "labs |> summarize({r: cor(age, crp, skip_missing = true)})",
    )
    .note("If all numbers of a column are equal, it is `missing`. For a table of all pairs, `pairwise_cor()`.")
    .arguments(&[
        ("x", "`Array<double>`", "the numbers of one column"),
        ("y", "`Array<double>`", "the numbers of the other"),
        ("coefficient", "`string(values = [\"pearson\", \"spearman\"])`", "`\"pearson\"` correlates the values, and `\"spearman\"` their ranks"),
    ])
    .result("`double`"),
    word(
        "rank",
        "the place of each value when they are sorted, from 1",
        "labs |> set({place: rank(crp)}, by = site)",
    )
    .note("Equal values share the mean of their places. `rank(-x)` gives 1 to the largest number.")
    .missing("A missing value has no rank and is not counted. It takes no `skip_missing`.")
    .arguments(&[("x", OF_ANY_TYPE, "numbers, dates, date-times, or an ordinal column")])
    .result("`double`"),
    word(
        "row_number",
        "the number of each row in the order of the table, from 1",
        "labs |> set({nth: row_number()}, by = site)",
    )
    .note("It takes no argument. `rank(crp)` numbers the rows by the values of `crp`.")
    .missing("It numbers the rows with missing values too.")
    .result("`integer`"),
    word(
        "min",
        "the smallest number, or the earliest date",
        "labs |> summarize({first_visit: min(visit)}, by = site)",
    )
    .note("Of several columns, it is the smallest of all their values. For each row, write `pmin()`.")
    .arguments(&IN_ORDER)
    .result(AS_X),
    word(
        "max",
        "the largest number, or the latest date",
        "labs |> summarize({last_visit: max(visit)}, by = site)",
    )
    .note("Of several columns, it is the largest of all their values. For each row, write `pmax()`.")
    .arguments(&IN_ORDER)
    .result(AS_X),
    word(
        "first",
        "the value in the first row",
        "labs |> sort(visit) |> summarize({crp: first(crp)}, by = site)",
    )
    .missing("If that value is missing, so is the result. `skip_missing = true` takes the first one that is not.")
    .note("A categorical column gives strings.")
    .arguments(&VALUES)
    .result(AS_X),
    word(
        "last",
        "the value in the last row",
        "labs |> sort(visit) |> summarize({crp: last(crp)}, by = site)",
    )
    .missing("If that value is missing, so is the result. `skip_missing = true` takes the last one that is not.")
    .note("A categorical column gives strings.")
    .arguments(&VALUES)
    .result(AS_X),
];

const OF_EACH_ROW: [Word; 52] = [
    word(
        "is_missing",
        "whether the value is missing",
        "labs |> filter(!is_missing(crp))",
    )
    .note("`NaN` is a number, and `is_nan()` tests for it.")
    .missing("It is always `true` or `false`.")
    .arguments(&VALUES)
    .result("`logical`"),
    word(
        "pmin",
        "the smallest of the numbers in the row",
        "labs |> set({at_most_20: pmin(crp, 20.0)})",
    )
    .arguments(&[("values", "`double`", "two or more columns or numbers")])
    .result(AS_ITS_NUMBERS),
    word(
        "pmax",
        "the largest of the numbers in the row",
        "labs |> set({at_least_5: pmax(crp, 5.0)})",
    )
    .arguments(&[("values", "`double`", "two or more columns or numbers")])
    .result(AS_ITS_NUMBERS),
    word(
        "round",
        "the number rounded to a whole one, or to `digits` decimal places",
        "labs |> set({ratio: round(crp / age, 2)})",
    )
    .note(
        "A half goes to the even digit: 2.5 to 2. The double held decides: `round(2.675, 2)` is 2.67.",
    )
    .arguments(&[
        ("x", "`double`", "the numbers to round"),
        ("digits", "`integer`", "the number of decimal places; -2 rounds to hundreds"),
    ])
    .result("`double`"),
    word(
        "floor",
        "the number rounded down to a whole number",
        "labs |> set({decade: floor(age / 10) * 10})",
    )
    .arguments(&NUMBER)
    .result("`double`"),
    word(
        "ceiling",
        "the number rounded up to a whole number",
        "labs |> set({rounded_up: ceiling(crp)})",
    )
    .arguments(&NUMBER)
    .result("`double`"),
    word(
        "trunc",
        "the number without its decimal places",
        "labs |> set({whole: trunc(crp - 20)})",
    )
    .note("It rounds toward 0: -1.7 gives -1, where `floor()` gives -2.")
    .arguments(&NUMBER)
    .result("`double`"),
    word(
        "floor_div",
        "how many whole times the second number goes into the first",
        "labs |> set({decade: floor_div(age, 10)})",
    )
    .note("It rounds down, so -1 by 7 gives -1. An integer divided by 0 is an error.")
    .arguments(&[
        ("a", "`double`", "the numbers to divide"),
        ("b", "`double`", "the numbers to divide by"),
    ])
    .result(AS_ITS_NUMBERS),
    word(
        "abs",
        "the number without its sign",
        "labs |> set({from_10: abs(crp - 10)})",
    )
    .arguments(&NUMBER)
    .result(AS_ITS_NUMBERS),
    word(
        "sign",
        "1 for a number above 0, -1 for one below it, and 0 for 0",
        "labs |> set({side: sign(crp - 10)})",
    )
    .arguments(&NUMBER)
    .result("`double`"),
    word(
        "sqrt",
        "the square root of the number",
        "labs |> set({root: sqrt(crp)})",
    )
    .note("A negative number gives `NaN`.")
    .arguments(&NUMBER)
    .result("`double`"),
    word(
        "log",
        "the natural logarithm of the number",
        "labs |> set({log_crp: log(crp)})",
    )
    .note("0 gives `-Inf`, and a negative number gives `NaN`.")
    .arguments(&NUMBER)
    .result("`double`"),
    word(
        "log10",
        "the logarithm to base 10 of the number",
        "labs |> set({log_crp: log10(crp)})",
    )
    .note("0 gives `-Inf`, and a negative number gives `NaN`.")
    .arguments(&NUMBER)
    .result("`double`"),
    word(
        "log2",
        "the logarithm to base 2 of the number",
        "labs |> set({log_crp: log2(crp)})",
    )
    .note("0 gives `-Inf`, and a negative number gives `NaN`.")
    .arguments(&NUMBER)
    .result("`double`"),
    word(
        "log1p",
        "the natural logarithm of 1 plus the number",
        "labs |> set({log_crp: log1p(crp)})",
    )
    .note("It takes 0, which `log()` does not.")
    .arguments(&NUMBER)
    .result("`double`"),
    word(
        "exp",
        "e to the power of the number, the inverse of `log()`",
        "labs |> set({growth: exp(crp / 10)})",
    )
    .arguments(&NUMBER)
    .result("`double`"),
    word(
        "contains",
        "whether the string contains a given string",
        "labs |> filter(contains(site, \"or\"))",
    )
    .note("Upper and lower case differ. An empty cell of `part` is in every string.")
    .arguments(&[
        ("x", "`string`", "the strings to search"),
        ("part", SOUGHT, "what to look for; one of a list is enough"),
    ])
    .result("`logical`"),
    word(
        "starts_with",
        "whether the string begins with a given string",
        "labs |> filter(starts_with(site, [\"n\", \"s\"]))",
    )
    .note("Upper and lower case differ. Every string begins with an empty cell of `prefix`.")
    .arguments(&[
        ("x", "`string`", "the strings to search"),
        ("prefix", SOUGHT, "the beginning to look for; one of a list is enough"),
    ])
    .result("`logical`"),
    word(
        "ends_with",
        "whether the string ends with a given string",
        "labs |> filter(ends_with(site, \"th\"))",
    )
    .note("Upper and lower case differ. Every string ends with an empty cell of `suffix`.")
    .arguments(&[
        ("x", "`string`", "the strings to search"),
        ("suffix", SOUGHT, "the end to look for; one of a list is enough"),
    ])
    .result("`logical`"),
    word(
        "matches",
        "whether a regular expression matches anywhere in the string",
        "labs |> filter(matches(id, \"^p0[1-3]$\"))",
    )
    .note("`^` stands for the beginning of the string and `$` for its end.")
    .arguments(&[
        ("x", "`string`", "the strings to search"),
        ("pattern", ONE_OR_MORE, "the regular expression; one of a list is enough"),
    ])
    .result("`logical`"),
    word(
        "n_chars",
        "the number of characters of the string",
        "labs |> set({letters: n_chars(site)})",
    )
    .note("It counts code points of Unicode, so an accent written apart counts too.")
    .arguments(&STRING)
    .result("`integer`"),
    word(
        "trim",
        "the string without the white space at both ends",
        "labs |> set({site: trim(site)})",
    )
    .note("White space inside the string stays. A categorical column gives strings.")
    .arguments(&STRING)
    .result("`string`"),
    word(
        "to_lowercase",
        "the string in lowercase",
        "labs |> filter(contains(to_lowercase(site), \"nor\"))",
    )
    .note("The mapping is Unicode's, the same in every language. A categorical column gives strings.")
    .arguments(&STRING)
    .result("`string`"),
    word(
        "to_uppercase",
        "the string in uppercase",
        "labs |> set({code: to_uppercase(site)})",
    )
    .note("The mapping is Unicode's: `ß` becomes `SS`. A categorical column gives strings.")
    .arguments(&STRING)
    .result("`string`"),
    word(
        "replace",
        "the string with every occurrence of a given string replaced",
        "labs |> set({short: replace(site, \"th\", \"\")})",
    )
    .note("It reads `from` as it is written, and upper and lower case differ.")
    .arguments(&[
        ("x", "`string`", "the strings to change"),
        ("from", "`string`", "the string to replace"),
        ("to", "column or `string`", "what takes its place"),
    ])
    .result("`string`"),
    word(
        "replace_matches",
        "the string with every match of a pattern replaced",
        "labs |> set({code: replace_matches(id, \"^p0*([0-9]+)$\", \"$1\")})",
    )
    .note("In `to`, `$1` is the first group of the match, `${name}` a named one, and `$$` a dollar sign.")
    .arguments(&[
        ("x", "`string`", "the strings to change"),
        ("pattern", "`string`", "a regular expression"),
        ("to", "`string`", "what takes the place of a match"),
    ])
    .result("`string`"),
    word(
        "extract_match",
        "the first match of a regular expression in the string",
        "labs |> set({number: extract_match(id, \"p([0-9]+)\", group = 1)})",
    )
    .note("A pattern with parentheses needs `group`. The numbers it gives are strings.")
    .missing("A string without a match gives `missing`, and so does a missing one.")
    .arguments(&[
        ("x", "`string`", "the strings to search"),
        ("pattern", "`string`", "a regular expression"),
        ("group", "`integer` or `string`", "the group to take, by its number or its name; 0 is the whole match. Without it, the whole match, of a pattern without parentheses"),
    ])
    .result("`string`"),
    word(
        "extract_part",
        "the part of the string at a position, between separators",
        "labs |> set({ending: extract_part(site, \"o\", 2)})",
    )
    .note("It reads `separator` as it is written.")
    .missing("A string with fewer parts gives `missing`, and so does a missing one.")
    .arguments(&[
        ("x", "`string`", "the strings to divide"),
        ("separator", "`string`", "the string between two parts"),
        ("position", "`integer(min = 1)`", "the place of the part, 1 for the first"),
    ])
    .result("`string`"),
    word(
        "parse_double",
        "the number that the string writes, as a double",
        "labs |> set({number: parse_double(extract_match(id, \"[0-9]+\"))})",
    )
    .note("A string that is not a number, such as `<0.3` or an empty one, is an error of its row.")
    .arguments(&STRING)
    .result("`double`"),
    word(
        "parse_date",
        "the date that the string writes",
        "labs |> set({day: parse_date(concat(visit))})",
    )
    .note("`\"%d/%m/%Y\"` reads 31/1/2026, and no format 2026-01-31. Another string is an error of its row.")
    .arguments(&[
        ("x", "`string`", "the strings to read"),
        ("date_format", "`string`", "the form of a date; `%b` is `Jan`, and `%B` is `January`. Without it, the form is that of 2026-01-31"),
    ])
    .result("`date`"),
    word(
        "parse_instant",
        "the date-time that the string writes",
        "labs |> set({seen: parse_instant(concat(visit, \"T08:30Z\"))})",
    )
    .note("It reads `2026-01-31 10:00Z` and `2026-01-31T10:00:00+02:00`. Another string is an error.")
    .arguments(&[
        ("x", "`string`", "the strings to read"),
        ("time_zone", "`string`", "the zone of the times without an offset, `\"Europe/Oslo\"`. Without it, such a time is an error"),
    ])
    .result("date-time"),
    word(
        "parse_civil_datetime",
        "the date and clock time that the string writes",
        "labs |> set({seen: parse_civil_datetime(concat(visit, \" 08:30\"))})",
    )
    .note("It reads `2026-01-31 10:00`, and seconds. Another string is an error, also with an offset.")
    .arguments(&STRING)
    .result("date and clock time"),
    word(
        "with_time_zone",
        "the same instant, by the clocks of another time zone",
        "labs |> set({seen: parse_instant(concat(visit, \"T08:30Z\"))}) |> set({tokyo: with_time_zone(seen, \"Asia/Tokyo\")})",
    )
    .note("`date()` and `hour()` of the result read those clocks.")
    .arguments(&[
        ("x", "date-time", "the date-times"),
        ("time_zone", "`string`", "the name of the zone, `\"Europe/Oslo\"`"),
    ])
    .result("date-time"),
    word(
        "date",
        "the date of a date-time, by the clocks of its time zone",
        "labs |> set({day: date(parse_civil_datetime(concat(visit, \" 08:30\")))})",
    )
    .note("A column that states no time zone takes one: `date(with_time_zone(x, \"Europe/Oslo\"))`.")
    .arguments(&CLOCKS)
    .result("`date`")
    .more(
        "As a type, such as that of a parameter, `date` holds a day without a time, and it can state `allow_missing`, whether the day may be missing. A comparison takes a day as a string of the form year-month-day:",
        &["labs |> filter(visit >= \"2026-01-15\")"],
    ),
    word(
        "year",
        "the year of a date or of a date-time",
        "labs |> set({year: year(visit)})",
    )
    .arguments(&DAYS)
    .result("`integer`"),
    word(
        "month",
        "the month of a date or of a date-time, 1 to 12",
        "labs |> set({month: month(visit)})",
    )
    .arguments(&DAYS)
    .result("`integer`"),
    word(
        "day",
        "the day of the month of a date or of a date-time, 1 to 31",
        "labs |> set({day: day(visit)})",
    )
    .arguments(&DAYS)
    .result("`integer`"),
    word(
        "weekday",
        "the day of the week, from 1, Monday, to 7, Sunday",
        "labs |> set({weekday: weekday(visit)})",
    )
    .arguments(&DAYS)
    .result("`integer`"),
    word(
        "weekday_name",
        "the English name of the day of the week",
        "labs |> set({weekday: weekday_name(visit)})",
    )
    .note("A column of them is an ordinal, so `weekday_name(x) < \"Saturday\"` reads its order.")
    .arguments(&DAYS)
    .result("`ordinal`"),
    word(
        "month_name",
        "the English name of the month",
        "labs |> set({month: month_name(visit)})",
    )
    .note("A column of them is an ordinal from January to December.")
    .arguments(&DAYS)
    .result("`ordinal`"),
    word(
        "hour",
        "the hour of a date-time, 0 to 23, by the clocks of its time zone",
        "labs |> set({hour: hour(parse_civil_datetime(concat(visit, \" 08:30\")))})",
    )
    .note("A column that states no time zone takes one: `hour(with_time_zone(x, \"Europe/Oslo\"))`.")
    .arguments(&CLOCKS)
    .result("`integer`"),
    word(
        "minutes_between",
        "the minutes from one date-time to another",
        "labs |> set({seen: parse_instant(concat(visit, \"T08:30Z\"))}) |> set({minutes: minutes_between(min(seen), seen)})",
    )
    .note("A result is negative where `end` is earlier than `start`.")
    .arguments(&[("start", "date-time", "the date-times to count from"), ("end", "date-time", "the date-times to count to")])
    .result("`double`"),
    word(
        "hours_between",
        "the hours from one date-time to another",
        "labs |> set({seen: parse_instant(concat(visit, \"T08:30Z\"))}) |> set({hours: hours_between(min(seen), seen)})",
    )
    .note("Seven and a half hours are 7.5. The result is negative where `end` is earlier than `start`.")
    .arguments(&[("start", "date-time", "the date-times to count from"), ("end", "date-time", "the date-times to count to")])
    .result("`double`"),
    word(
        "days_between",
        "the days from one date or date-time to another",
        "labs |> set({days: days_between(\"2026-01-01\", visit)})",
    )
    .note("A day between two date-times is 24 hours; `days_between(date(x), date(y))` counts calendar days.")
    .arguments(&[
        ("start", DATE_OR_TIME, "the dates or the date-times to count from"),
        ("end", DATE_OR_TIME, "the dates or the date-times to count to"),
    ])
    .result("`double`"),
    word(
        "years_between",
        "the years from one date to another, such as an age",
        "labs |> set({years: years_between(\"1980-05-05\", visit)})",
    )
    .note("It is 18 on the 18th birthday. A birthday on 29 February is 1 March in other years.")
    .arguments(&[
        ("start", DATE_OR_TIME, "the dates or the date-times to count from"),
        ("end", DATE_OR_TIME, "the dates or the date-times to count to"),
    ])
    .result("`double`"),
    word(
        "parse_logical",
        "true or false, as the string writes it",
        "labs |> set({high: parse_logical(if crp > 10 { \"true\" } else { \"false\" })})",
    )
    .note("It reads `true` and `false`, also as `TRUE`. Another string is an error of its row.")
    .arguments(&[
        ("x", "`string`", "the strings to read"),
        ("true_strings", ONE_OR_MORE, "the strings that mean true, such as `\"yes\"`. Without it, `true` in any case"),
        ("false_strings", ONE_OR_MORE, "the strings that mean false; a call gives both of these or none. Without it, `false` in any case"),
    ])
    .result("`logical`"),
    word(
        "concat",
        "one string, made of strings, numbers, and dates",
        "labs |> set({key: concat(site, \"-\", id)})",
    )
    .note("It puts nothing between the parts. A date reads as 2026-01-15.")
    .arguments(&[("parts", "columns or calculations", "columns, strings, numbers, or dates, in order")])
    .result("`string`"),
    word(
        "as_integer",
        "the whole number as an integer",
        "labs |> set({rounded: as_integer(round(crp))})",
    )
    .note("A number with decimal places is an error, so round it first.")
    .arguments(&NUMBER)
    .result("`integer`"),
    word(
        "as_double",
        "the number as a double",
        "labs |> set({age_double: as_double(age)})",
    )
    .note("Convert before you multiply: two integers whose product is above 2,147,483,647 give an error.")
    .arguments(&NUMBER)
    .result("`double`"),
    word(
        "is_finite",
        "whether the number is not infinite, `NaN`, or missing",
        "labs |> filter(is_finite(crp))",
    )
    .missing("It is always `true` or `false`.")
    .arguments(&NUMBER)
    .result("`logical`"),
    word(
        "require_nonmissing",
        "the value, which must not be missing",
        "labs |> set({north: require_nonmissing(site) == \"north\"})",
    )
    .missing("A missing value is an error that names its row.")
    .arguments(&VALUES)
    .result(AS_X),
    word(
        "is_nan",
        "whether the number is `NaN`, such as infinity minus infinity",
        "labs |> filter(!is_nan(crp))",
    )
    .missing("For a missing value it is `false`.")
    .arguments(&NUMBER)
    .result("`logical`"),
];

const EACH: Word = word(
    "each",
    "the columns that it selects, with one result for each",
    "labs |> summarize({mean(each(crp, age), skip_missing = true)})",
)
.note(
    "Without arguments it selects every column; with a type and a beginning, those that have both.",
)
.arguments(&[
    (
        "names",
        "one or more names",
        "the columns, one after another, without `names =`. Without it, every column that the other arguments admit",
    ),
    (
        "base_type",
        ONE_OR_MORE,
        "the types of the columns, such as `\"double\"`. Without it, the columns of every type",
    ),
    ("starts_with", ONE_OR_MORE, "how their names begin. Without it, they begin with anything"),
    ("ends_with", ONE_OR_MORE, "how their names end. Without it, they end with anything"),
    ("matches", ONE_OR_MORE, "regular expressions, one of which their names match. Without it, their names match anything"),
    ("exclude", "column or list of columns", "the columns to leave out. Without it, none is"),
])
.result("columns");

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{Session, Transcript, message_text};
    use rtemis_r8::rules::each::ARGUMENTS;
    use rtemis_r8::rules::sought_name;

    /// The words that no calculation over a table reads, since they read a list, a table,
    /// or a field of a value, as a rule of a type does; then the operators as functions.
    const OTHER: [&str; 25] = [
        "all",
        "any",
        "colnames",
        "column_types",
        "dim",
        "disjoint",
        "filter",
        "in_bounds",
        "is_nothing",
        "is_subsequence",
        "is_variant",
        "length",
        "levels",
        "map",
        "ncol",
        "non_decreasing",
        "non_increasing",
        "nrow",
        "range",
        "rownames",
        "subset",
        "add",
        "and",
        "mul",
        "or",
    ];

    /// What `statement` prints over the file of `labs`, or its refusal.
    fn printed(statement: &str) -> Result<String, String> {
        let file = concat!(env!("CARGO_MANIFEST_DIR"), "/tests/sessions/files/labs.csv");
        let mut session = Session::new();
        let mut out = Transcript::default();
        let read = format!("labs = read_table({file:?})");
        session.run(&read, &mut out).expect("the table");
        let mut out = Transcript::default();
        let ran = session.run(statement, &mut out);
        ran.map(|()| out.text()).map_err(|e| message_text(&e.error))
    }

    #[test]
    fn each_function_of_a_calculation_has_its_help_and_no_other_name() {
        let functions = Operator::ALL.iter();
        let functions = functions.filter_map(|op| r8_spelling(*op, Form::Function));
        // The help of the function of a table holds that of the calculation.
        let functions = functions.filter(|f| *f != "nan_to_missing");
        let mut functions: Vec<_> = functions.chain(["each"]).collect();
        let mut stated: Vec<_> = words().map(|w| w.name).chain(OTHER).collect();
        functions.sort_unstable();
        functions.dedup();
        stated.sort_unstable();
        assert_eq!(stated, functions);
        // One that a calculation comes to read takes its help.
        for name in OTHER
            .iter()
            .filter(|n| !["add", "and", "mul", "or"].contains(n))
        {
            for operands in ["crp", "site", "crp, 1", "site, [\"north\"]", "crp, .x > 0"] {
                let calculation = format!("labs |> set({{v: {name}({operands})}})");
                assert!(printed(&calculation).is_err(), "{calculation}");
            }
        }
    }

    #[test]
    fn the_arguments_are_those_that_the_word_takes() {
        assert_eq!(
            EACH.arguments.iter().map(|a| a.0).collect::<Vec<_>>(),
            ARGUMENTS
        );
        for op in Operator::ALL {
            let name = r8_spelling(*op, Form::Function);
            let Some(word) = name
                .and_then(word_of)
                .map(|(_, w)| w)
                .filter(|w| **w != EACH)
            else {
                continue;
            };
            let counts = operand_counts(*op).expect("the count of its operands");
            assert_eq!(
                word.arguments.is_empty(),
                *counts.end() == 0,
                "{}",
                word.name
            );
            // The names of the page are those that a call takes.
            let named = named_arguments(*op).map_or(&[][..], |(names, _)| names);
            let taken = operand_names(*op).iter().chain(named);
            if !word.argument_helps().iter().any(|a| a.is_repeated) {
                assert!(word.arguments.iter().map(|a| &a.0).eq(taken), "{name:?}");
            }
            if let Some(sought) = sought_name(*op) {
                assert_eq!(word.arguments[1].0, sought, "{}", word.name);
            }
            let is_aggregate = OF_MANY_ROWS.contains(word);
            let is_told = matches!(
                word.name,
                "n" | "n_missing" | "n_nonmissing" | "rank" | "row_number"
            );
            assert_eq!(
                is_na_rm_allowed(*op),
                is_aggregate && !is_told,
                "{}",
                word.name
            );
        }
    }

    /// The usage of a word names as many operands as its operator takes, the first of them
    /// again where it takes more, and `skip_missing` where the operator does.
    #[test]
    fn the_usage_of_each_word_is_what_its_operator_takes() {
        for word in words() {
            let help = help_of(word.name).expect("a help");
            let (named, operands): (Vec<_>, Vec<_>) =
                help.arguments.iter().partition(|a| a.is_by_name_alone);
            if let Some(op) = word.operator() {
                let counts = operand_counts(op).expect("the count of its operands");
                let is_repeated = operands.first().is_some_and(|a| a.is_repeated);
                let is_whole = matches!(word.name, "min" | "max");
                assert_eq!(is_repeated || is_whole, *counts.end() > 3, "{}", word.name);
                if !is_repeated {
                    let required = operands.iter().filter(|a| a.is_required).count();
                    assert_eq!(required, *counts.start(), "{}", word.name);
                }
                let has_named = is_na_rm_allowed(op) || named_arguments(op).is_some();
                assert_eq!(!named.is_empty(), has_named, "{}", word.name);
            }
        }
        let usage = |name: &str| -> String {
            let help = help_of(name).expect("a help");
            let parts = help.usage(None).into_iter().flatten();
            parts.map(|(_, text)| text).collect()
        };
        for (name, expected) in [
            ("n", "n() -> integer"),
            ("mean", "mean(x, skip_missing = false) -> double"),
            ("quantile", "quantile(x, p, skip_missing = false) -> double"),
            ("round", "round(x, digits = 0) -> double"),
            (
                "extract_match",
                "extract_match(x, pattern, group = optional) -> string",
            ),
        ] {
            assert_eq!(usage(name), expected);
        }
        assert!(usage(EACH.name).starts_with("each(names, ..., base_type = optional, "));
    }

    /// The rows of the result of each example, and its last column as `inspect()` shows it:
    /// `crp` has a missing value in its third row, and `age` in its fifth.
    const RESULTS: &str = r#"
n 3 patients integer 2 3 3
count 1 high integer 4
n_missing 3 unknown integer 0 1 0
n_nonmissing 3 measured integer 2 2 3
n_distinct 1 sites integer 3
sum 3 total double 33.1 37.6 41
mean 3 mean_crp double 16.55 18.8 13.66667
median 3 middle double 16.55 18.8 12.7
quantile 1 q90 double 29.62
sd 3 spread double 14.91995 20.64752 4.429823
variance 3 spread double 222.605 426.32 19.62333
cor 1 r double 0.912918
rank 8 place double 1 3 missing 2 1 2 1 2
row_number 8 nth integer 1 1 2 1 2 3 2 3
min 3 first_visit date 2026-01-15 2026-01-12 2026-01-13
max 3 last_visit date 2026-01-20 2026-01-19 2026-01-21
first 3 crp double 27.1 4.2 18.5
last 3 crp double 6 33.4 12.7
omit_missing 3 mean_crp double 16.55 18.8 13.66667
is_missing 7 age integer 41 63 70 missing 66 35 52
pmin 8 at_most_20 double 4.2 18.5 missing 20 9.8 20 6 12.7
pmax 8 at_least_5 double 5 18.5 missing 27.1 9.8 33.4 6 12.7
round 8 ratio double 0.1 0.29 missing 0.39 missing 0.51 0.17 0.24
floor 8 decade double 40 60 50 70 missing 60 30 50
ceiling 8 rounded_up double 5 19 missing 28 10 34 6 13
trunc 8 whole double -15 -1 missing 7 -10 13 -14 -7
floor_div 8 decade integer 4 6 5 7 missing 6 3 5
abs 8 from_10 double 5.8 8.5 missing 17.1 0.2 23.4 4 2.7
sign 8 side double -1 1 missing 1 -1 1 -1 1
sqrt 8 root double 2.04939 4.301163 missing 5.205766 3.130495 5.779273 ...
log 8 log_crp double 1.435085 2.917771 missing 3.299534 2.282382 3.508556 ...
log10 8 log_crp double 0.6232493 1.267172 missing 1.432969 0.9912261 1.523746 ...
log2 8 log_crp double 2.070389 4.209453 missing 4.760221 3.292782 5.061776 ...
log1p 8 log_crp double 1.648659 2.970414 missing 3.33577 2.379546 3.538057 ...
exp 8 growth double 1.521962 6.35982 missing 15.02928 2.664456 28.21913 ...
contains 3 age integer 41 58 66
starts_with 6 age integer 41 63 58 missing 66 52
ends_with 6 age integer 41 63 58 missing 66 52
matches 3 age integer 41 63 58
n_chars 8 letters integer 5 5 5 4 5 5 4 5
trim 8 age integer 41 63 58 70 missing 66 35 52
to_lowercase 3 age integer 41 58 66
to_uppercase 8 code string "NORTH" "SOUTH" "NORTH" "EAST" "SOUTH" "NORTH" "EAST" "SOUTH"
replace 8 short string "nor" "sou" "nor" "east" "sou" "nor" "east" "sou"
replace_matches 8 code string "1" "2" "3" "4" "5" "6" "7" "8"
extract_match 8 number string "01" "02" "03" "04" "05" "06" "07" "08"
extract_part 8 ending string "rth" "uth" "rth" missing "uth" "rth" missing "uth"
parse_double 8 number double 1 2 3 4 5 6 7 8
parse_date 8 day date 2026-01-12 2026-01-13 2026-01-13 2026-01-15 2026-01-16 ...
parse_instant 8 seen POSIXct (zone unset) 2026-01-12 08:30:00Z 2026-01-13 08:30:00Z ...
parse_civil_datetime 8 seen civil_datetime 2026-01-12 08:30:00 2026-01-13 08:30:00 ...
with_time_zone 8 tokyo POSIXct (Asia/Tokyo) 2026-01-12 17:30:00 +09:00 ...
date 8 day date 2026-01-12 2026-01-13 2026-01-13 2026-01-15 2026-01-16 ...
year 8 year integer 2026 2026 2026 2026 2026 2026 2026 2026
month 8 month integer 1 1 1 1 1 1 1 1
day 8 day integer 12 13 13 15 16 19 20 21
weekday 8 weekday integer 1 2 2 4 5 1 2 3
weekday_name 8 weekday ordinal (7 levels) Monday Tuesday Tuesday Thursday Friday Monday ...
month_name 8 month ordinal (12 levels) January January January January January ...
hour 8 hour integer 8 8 8 8 8 8 8 8
minutes_between 8 minutes double 0 1440 1440 4320 5760 10080 11520 12960
hours_between 8 hours double 0 24 24 72 96 168 192 216
days_between 8 days double 11 12 12 14 15 18 19 20
years_between 8 years double 45.69041 45.69315 45.69315 45.69863 45.70137 45.70959 ...
parse_logical 8 high logical false true missing true false true false true
concat 8 key string "north-p01" "south-p02" "north-p03" "east-p04" "south-p05" ...
as_integer 8 rounded integer 4 18 missing 27 10 33 6 13
as_double 8 age_double double 41 63 58 70 missing 66 35 52
is_finite 7 age integer 41 63 70 missing 66 35 52
require_nonmissing 8 north logical true false true false false true false false
is_nan 8 age integer 41 63 58 70 missing 66 35 52
each 1 age_mean double 55
"#;

    #[test]
    fn each_example_gives_what_its_text_says() {
        let mut given = String::from("\n");
        for w in words() {
            let text = printed(&format!("{} |> inspect(head = 8)", w.example));
            let text = text.unwrap_or_else(|e| panic!("{}: {e}", w.example));
            let rows = text.split_whitespace().nth(2).unwrap_or_default();
            let column = text.lines().last().unwrap_or_default();
            let column = column.split_whitespace().collect::<Vec<_>>().join(" ");
            given.push_str(&format!("{} {rows} {column}\n", w.name));
        }
        assert_eq!(given, RESULTS);
    }

    /// The type of the first argument of each word is that of the columns that the word reads, and
    /// the type after `->` that of the column that it gives.
    #[test]
    fn the_types_of_each_word_are_those_that_it_reads_and_gives() {
        // Each column, with its type as `inspect()` prints it. An integer stands for a double.
        const COLUMNS: [(&str, &str); 7] = [
            ("flag", "logical"),
            ("age", "integer"),
            ("whole", "double"),
            ("site", "string"),
            ("visit", "date"),
            ("seen", "POSIXct"),
            ("clock", "civil_datetime"),
        ];
        for word in words().filter(|w| ![EACH, OMIT_MISSING].contains(w)) {
            let text = match word.name {
                "parse_double" => "1.5",
                "parse_date" => "2026-01-31",
                "parse_instant" => "2026-01-31 10:00Z",
                "parse_civil_datetime" => "2026-01-31 10:00",
                "parse_logical" => "true",
                _ => "o",
            };
            let calls: Vec<_> = COLUMNS
                .iter()
                .map(|(column, of)| {
                    let others =
                        match word.name {
                            "quantile" => ", 0.5",
                            "cor" => ", age",
                            "floor_div" => ", 2",
                            "pmin" | "pmax" => &format!(", {column}"),
                            "contains" | "starts_with" | "ends_with" | "matches"
                            | "extract_match" => ", \"o\"",
                            "replace" | "replace_matches" => ", \"o\", \"a\"",
                            "extract_part" => ", \"-\", 1",
                            "with_time_zone" => ", \"Asia/Tokyo\"",
                            "minutes_between" | "hours_between" | "days_between"
                            | "years_between" => &format!(", {column}"),
                            _ => "",
                        };
                    let argument = if word.arguments.is_empty() {
                        ""
                    } else {
                        column
                    };
                    // A missing value, which it refuses, stands in two rows.
                    let rows = match word.name {
                        "require_nonmissing" => "filter(!is_missing(crp + age)) |> ",
                        _ => "",
                    };
                    let given = printed(&format!(
                        "labs |> {rows}set({{flag: crp > 10, whole: trunc(crp), site: {text:?}, \
                         seen: with_time_zone(parse_instant(\"2026-01-31 10:00Z\"), \"Europe/Oslo\"), \
                         clock: parse_civil_datetime(\"2026-01-31 10:00\")}}) |> \
                         set({{v: {}({argument}{others})}}) |> select(v) |> inspect(head = 1)",
                        word.name
                    ));
                    let given = given.ok().map(|text| {
                        let line = text.lines().last().unwrap_or_default();
                        line.split_whitespace()
                            .nth(1)
                            .unwrap_or_default()
                            .to_string()
                    });
                    (*of, given)
                })
                .collect();
            let read: Vec<_> = calls
                .iter()
                .filter(|(_, g)| g.is_some())
                .map(|(of, _)| *of)
                .collect();
            let expected: &[&str] = match word.arguments.first().map(|a| (a.1, a.2)) {
                Some(("date-time", _)) => &["POSIXct"],
                Some((OF_A_CLOCK, _)) => &["POSIXct", "civil_datetime"],
                Some((OF_A_DAY, _)) => &["date", "POSIXct", "civil_datetime"],
                Some((DATE_OR_TIME, _)) => &["date", "POSIXct"],
                None => &COLUMNS.map(|(_, of)| of),
                Some(("condition", _)) => &["logical"],
                Some(("`Array<double>`" | "`double`", _)) => &["integer", "double"],
                Some(("`string`", _)) => &["string"],
                Some((OF_ANY_TYPE, means)) if means.starts_with("numbers, dates") => {
                    &["integer", "double", "date", "POSIXct", "civil_datetime"]
                }
                Some(("columns or calculations", _)) if word.name == "concat" => &[
                    "integer",
                    "double",
                    "string",
                    "date",
                    "POSIXct",
                    "civil_datetime",
                ],
                Some(_) => &COLUMNS.map(|(_, of)| of),
            };
            assert_eq!(read, expected, "{}", word.name);
            for (of, given) in calls {
                let Some(given) = given else { continue };
                let expected = match word.result {
                    "type of `x`" | "type of `values`" | AS_ITS_NUMBERS => of,
                    "date-time" => "POSIXct",
                    "date and clock time" => "civil_datetime",
                    result => result.trim_matches('`'),
                };
                assert_eq!(given, expected, "{}, {of}", word.name);
            }
        }
    }

    /// The default that the help states gives what a call without the argument gives.
    #[test]
    fn each_default_is_what_a_call_without_it_takes() {
        for (without, with) in [
            ("round(crp)", "round(crp, 0)"),
            (
                "cor(age, crp, skip_missing = true)",
                "cor(age, crp, coefficient = \"pearson\", skip_missing = true)",
            ),
        ] {
            let of = |c: &str| printed(&format!("labs |> set({{v: {c}}}) |> inspect(head = 8)"));
            let value = of(without).expect(without);
            assert_eq!(of(with), Ok(value), "{with}");
        }
        let stated = words().flat_map(|w| w.argument_helps());
        let stated = stated.filter(|a| a.default.is_some() && a.name != SKIP_MISSING);
        assert_eq!(stated.count(), 2);
    }

    /// What the notes state of a value, and the calculations that they call an error.
    #[test]
    fn each_note_holds() {
        for (calculation, value) in [
            ("round(2.5)", "2"),
            ("round(2.36, 1)", "2.4"),
            ("round(2.675, 2)", "2.67"),
            ("round(0.125, 2)", "0.12"),
            ("round(250, -2)", "200"),
            ("round(crp + 0.05, 1) == 4.2", "true"),
            ("trunc(-1.7)", "-1"),
            ("nan_to_missing(exp(1000) - exp(1000))", "missing"),
            ("nan_to_missing(crp)", "4.2"),
            ("sum(nan_to_missing(sqrt(-crp)), skip_missing = true)", "0"),
            ("floor(-1.7)", "-2"),
            ("floor_div(-1, 7)", "-1"),
            ("log1p(0)", "0"),
            ("is_missing(exp(1000) - exp(1000))", "false"),
            ("is_nan(exp(1000) - exp(1000))", "true"),
            ("is_nan(crp + missing)", "false"),
            ("(crp + missing) ?? missing ?? 3.5", "3.5"),
            ("n_missing(crp)", "1"),
            ("n_nonmissing(crp)", "7"),
            ("n_missing(omit_missing(crp))", "0"),
            ("max(omit_missing(crp), 2000)", "2000"),
            ("require_nonmissing(crp ?? 0)", "4.2"),
            ("n()", "8"),
            ("min(crp, age, skip_missing = true)", "4.2"),
            ("max(crp, age, skip_missing = true)", "70"),
            ("as_double(age) * 2147483647 > 0", "true"),
            ("is_finite(exp(1000))", "false"),
            ("sum(crp + missing, skip_missing = true)", "0"),
            ("first(crp)", "4.2"),
            ("last(age)", "52"),
            ("rank(crp)", "1"),
            ("rank(-crp)", "7"),
            ("rank(visit)", "1"),
            ("row_number()", "1"),
            ("n_distinct(crp)", "8"),
            ("contains(site, \"NOR\")", "false"),
            ("contains(site, if crp > 0 { \"\" } else { site })", "true"),
            ("contains(site, site)", "true"),
            ("n_chars(\"e\\u{301}\")", "2"),
            ("trim(\"\\u{a0} 5 mg \") == \"5 mg\"", "true"),
            ("to_uppercase(\"Straße\") == \"STRASSE\"", "true"),
            ("replace(site, \"N\", \"\") == site", "true"),
            ("replace(\"a.b\", \".\", site) == \"anorthb\"", "true"),
            (
                "replace_matches(\"5mg\", \"(?<n>[0-9])mg\", \"$$${n}\") == \"$5\"",
                "true",
            ),
            ("extract_match(site, \"(o)r\", group = 0) == \"or\"", "true"),
            ("is_missing(extract_match(site, \"[0-9]+\"))", "true"),
            ("is_missing(extract_part(site, \"o\", 3))", "true"),
            ("concat(visit) == \"2026-01-12\"", "true"),
            ("parse_double(\" 1e3 \") == 1000", "true"),
            ("parse_date(concat(visit)) == visit", "true"),
            (
                "parse_instant(\" 2026-01-31 12:00+02:00\") == parse_instant(\"2026-01-31T10:00Z\")",
                "true",
            ),
            (
                "parse_instant(\"2026-01-31 11:00\", time_zone = \"Europe/Oslo\") == parse_instant(\"2026-01-31 10:00Z\")",
                "true",
            ),
            (
                "parse_civil_datetime(\"2026-01-31T10:00\") == parse_civil_datetime(\"2026-01-31 10:00:00\")",
                "true",
            ),
            (
                "date(with_time_zone(parse_instant(\"2026-01-31T20:00Z\"), time_zone = \"Asia/Tokyo\")) == \"2026-02-01\"",
                "true",
            ),
            (
                "hour(parse_instant(\"2026-03-29T01:00Z\", time_zone = \"Europe/Oslo\"))",
                "3",
            ),
            ("date(\"2026-01-12\") == visit", "true"),
            ("weekday(\"2026-02-01\")", "7"),
            ("weekday_name(\"2026-02-01\") > \"Monday\"", "true"),
            ("month_name(\"2026-04-01\") > \"August\"", "false"),
            (
                "hours_between(parse_instant(\"2026-01-31T22:00Z\"), parse_instant(\"2026-02-01T05:30Z\"))",
                "7.5",
            ),
            ("days_between(\"2026-02-01\", \"2026-01-31\")", "-1"),
            ("years_between(\"2008-05-05\", \"2026-05-05\")", "18"),
            ("years_between(\"2004-02-29\", \"2022-03-01\")", "18"),
            ("parse_logical(\" True \")", "true"),
            (
                "parse_logical(\"N\", false_strings = \"N\", true_strings = [\"Y\", \"J\"])",
                "false",
            ),
            ("n_distinct(crp, skip_missing = true)", "7"),
            ("round(1234.5, -2)", "1200"),
            (
                "is_nan(sqrt(-1)) && is_nan(log(-1)) && is_nan(log2(-1)) && is_nan(log10(-1))",
                "true",
            ),
            (
                "log(0) < -1e308 && log2(0) < -1e308 && log10(0) < -1e308",
                "true",
            ),
        ] {
            let text = printed(&format!(
                "labs |> set({{v: {calculation}}}) |> inspect(head = 1)"
            ));
            let text = text.unwrap_or_else(|e| panic!("{calculation}: {e}"));
            let given = text.lines().last().unwrap_or_default();
            assert_eq!(
                given.split_whitespace().nth(2),
                Some(value),
                "{calculation}"
            );
        }
        let one = "labs |> filter(id == \"p01\") |> summarize({v: sd(crp)}) |> inspect()";
        assert!(printed(one).is_ok_and(|t| t.trim_end().ends_with("NaN")));
        for refused in [
            "floor_div(1, 0)",
            "as_integer(1.5)",
            "concat(site, crp > 10)",
            "replace(site, \"\", \"-\")",
            "replace_matches(site, \"o\", \"$1\")",
            "extract_match(site, \"(o)\")",
            "extract_match(site, \"(o)\", 1)",
            "extract_part(site, \"o\", 0)",
            "parse_double(site)",
            "parse_double(crp)",
            "parse_date(site)",
            "parse_date(\"1/2/26\", date_format = \"%d/%m/%y\")",
            "parse_date(\"2026-01-31 10:20\", date_format = \"%Y-%m-%d %H:%M\")",
            "parse_date(site, date_format = \"dd/mm/yyyy\")",
            "parse_date(site, \"%d/%m/%Y\")",
            "parse_date(visit)",
            "parse_instant(site)",
            "parse_instant(visit)",
            "parse_instant(concat(visit, \" 10:00\"))",
            "parse_instant(site, \"Europe/Oslo\")",
            "parse_instant(site, time_zone = \"europe/oslo\")",
            "parse_instant(site, time_zone = \"+02:00\")",
            "parse_instant(site, time_zone = site)",
            "parse_civil_datetime(concat(visit, \"T10:00Z\"))",
            "parse_civil_datetime(visit)",
            "date(parse_instant(\"2026-01-31T20:00Z\"))",
            "date(visit)",
            "hour(visit)",
            "with_time_zone(parse_civil_datetime(\"2026-01-31 10:00\"), \"UTC\")",
            "parse_logical(site)",
            "parse_logical(crp)",
            "parse_logical(crp > 10)",
            "parse_logical(site, true_strings = \"north\")",
            "parse_logical(site, [\"north\"], [\"south\"])",
            "parse_logical(site, true_strings = [], false_strings = \"south\")",
            "parse_logical(site, true_strings = \"a\", false_strings = [\"b\", \"a \"])",
            "parse_logical(site, true_strings = 1, false_strings = 0)",
            "age * 2147483647",
            "contains(site, \"\")",
            "contains(crp, \"4\")",
            "matches(site, id)",
            "trim(crp)",
            "to_lowercase(site) == \"North\"",
            "matches(site, \"(\")",
            "n(skip_missing = true)",
            "n_missing(crp, skip_missing = true)",
            "n_nonmissing(crp, skip_missing = true)",
            "omit_missing(crp)",
            "mean(omit_missing(crp) + 1)",
            "max(omit_missing(crp), age)",
            "cor(omit_missing(crp), age)",
            "rank(omit_missing(crp))",
            "require_nonmissing(crp)",
            "rank(crp, skip_missing = true)",
            "rank(site)",
            "rank(mean(crp))",
            "row_number(crp)",
            "row_number(skip_missing = true)",
        ] {
            assert!(
                printed(&format!("labs |> set({{v: {refused}}})")).is_err(),
                "{refused}"
            );
        }
    }

    #[test]
    fn each_text_goes_on_after_the_name_and_holds_code_between_backticks() {
        for w in words() {
            let texts = w.arguments.iter().map(|a| a.2).chain([w.gives]);
            for text in texts.clone() {
                // The sentence on a call without the argument follows.
                let first = text.split(". Without it, ").next().unwrap_or(text);
                assert!(
                    first.len() <= 72 && !text.ends_with('.'),
                    "{}: {text}",
                    w.name
                );
            }
            let sentences = [w.note, w.missing].into_iter().flatten();
            for text in sentences.clone() {
                assert!(
                    text.len() <= 100 && text.ends_with('.'),
                    "{}: {text}",
                    w.name
                );
            }
            for text in texts.chain(sentences) {
                // Every other part stands outside the backticks.
                for plain in text.split('`').step_by(2) {
                    let is_code = ["NaN", "_", "()", "\"", "|>"];
                    assert!(
                        !is_code.iter().any(|c| plain.contains(c)),
                        "{}: {text}",
                        w.name
                    );
                }
            }
        }
    }
}

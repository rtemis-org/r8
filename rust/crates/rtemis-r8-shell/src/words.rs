//! The help of the words of a calculation: the functions that `set()`, `filter()`, and
//! `summarize()` read inside it, and `each()`.

use rtemis_r8::rules::operand_counts;
use rtemis_r8_parser::{Form, Operator, is_na_rm_allowed, named_arguments, r8_spelling};

use crate::help::{ArgumentHelp, FunctionHelp, sentence};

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
    /// Each argument, for a word that takes more than one value: its name, what it takes as
    /// [`ArgumentHelp::takes`] states it, empty where the meaning says it, and what it means.
    /// The arguments of `each` have names, and so has `group` of `extract_match()`; the others
    /// are given by position.
    pub arguments: &'static [Argument],
    /// The type of what it gives, as [`FunctionHelp::result`] states it.
    result: Option<&'static str>,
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
        result: None,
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
        Word {
            result: Some(result),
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
        let most = op.and_then(operand_counts).map_or(0, |c| *c.end());
        let mut out: Vec<_> = match self.arguments {
            [] if most == 0 => Vec::new(),
            [] => vec![help("x", "the values", "column or calculation")],
            of => of
                .iter()
                .map(|(name, takes, means)| help(name, means, takes))
                .collect(),
        };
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

/// The argument of a function of many rows that leaves out the missing values.
const SKIP_MISSING: &str = "skip_missing";

/// The help of the word `name`, in the parts of the help of a function of the shell.
pub(crate) fn help_of(name: &str) -> Option<FunctionHelp> {
    let (group, word) = word_of(name)?;
    let returns = [Some(group.all), group.missing(word), word.note];
    let returns: Vec<_> = returns.into_iter().flatten().collect();
    Some(FunctionHelp {
        function: word.name,
        group: group.heading,
        about: format!("gives {}", word.gives),
        examples: std::slice::from_ref(&word.example),
        more: None,
        returns: returns.join(" "),
        result: word.result,
        given: if word.name == EACH.name {
            "by position"
        } else {
            ""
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
pub(crate) const GROUPS: [Group; 3] = [
    Group {
        heading: "Functions of many rows",
        all: "One value of all rows, or of those of each group of `by`.",
        missing: Some(
            "If one value is missing, the result is `missing`. \
             `skip_missing = true` leaves the missing values out.",
        ),
        words: &OF_MANY_ROWS,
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

const OF_MANY_ROWS: [Word; 17] = [
    word(
        "n",
        "the number of rows",
        "labs |> summarize({patients: n()}, by = site)",
    )
    .note("It takes no argument.")
.missing("It counts the rows with missing values too."),
    word(
        "count",
        "the number of rows where a condition is true",
        "labs |> summarize({high: count(crp > 10, skip_missing = true)})",
    )
    .arguments(&[("x", "", "the condition, a calculation that is `true` or `false`")]),
    word(
        "n_missing",
        "the number of missing values",
        "labs |> summarize({unknown: n_missing(crp)}, by = site)",
    )
    .missing("It always gives a number, and takes no `skip_missing`."),
    word(
        "n_distinct",
        "the number of different values",
        "labs |> summarize({sites: n_distinct(site)})",
    )
    .missing("All missing values together count as one. `skip_missing = true` leaves them out."),
    word(
        "sum",
        "the sum of the numbers",
        "labs |> summarize({total: sum(crp, skip_missing = true)}, by = site)",
    )
    .note("If `skip_missing = true` leaves no value, the sum is 0."),
    word(
        "mean",
        "the mean of the numbers",
        "labs |> summarize({mean_crp: mean(crp, skip_missing = true)}, by = site)",
    ),
    word(
        "median",
        "the number in the middle, when they are sorted",
        "labs |> summarize({middle: median(crp, skip_missing = true)}, by = site)",
    )
    .note("Of an even count, it is the mean of the two in the middle."),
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
    .note("It divides by the count minus 1, so one number alone gives `missing`."),
    word(
        "variance",
        "the variance of the numbers",
        "labs |> summarize({spread: variance(crp, skip_missing = true)}, by = site)",
    )
    .note("It divides by the count minus 1, so one number alone gives `missing`."),
    word(
        "cor",
        "the correlation of two columns of numbers, one value from -1 to 1",
        "labs |> summarize({r: cor(age, crp, skip_missing = true)})",
    )
    .note("If all numbers of a column are equal, it is `missing`. For a table of all pairs, `pairwise_cor()`.")
    .arguments(&[
        ("x", "", "the numbers of one column"),
        ("y", "", "the numbers of the other"),
        ("coefficient", "", "`\"pearson\"`, the default, or `\"spearman\"`, which correlates the ranks"),
    ]),
    word(
        "rank",
        "the place of each value when they are sorted, from 1",
        "labs |> set({place: rank(crp)}, by = site)",
    )
    .note("Equal values share the mean of their places. `rank(-x)` gives 1 to the largest number.")
    .missing("A missing value has no rank and is not counted. It takes no `skip_missing`.")
    .arguments(&[("x", "", "numbers, dates, date-times, or an ordered factor")]),
    word(
        "row_number",
        "the number of each row in the order of the table, from 1",
        "labs |> set({nth: row_number()}, by = site)",
    )
    .note("It takes no argument. `rank(crp)` numbers the rows by the values of `crp`.")
    .missing("It numbers the rows with missing values too."),
    word(
        "min",
        "the smallest number, or the earliest date",
        "labs |> summarize({first_visit: min(visit)}, by = site)",
    )
    .note("Of several columns, it is the smallest of all their values. For each row, write `pmin()`."),
    word(
        "max",
        "the largest number, or the latest date",
        "labs |> summarize({last_visit: max(visit)}, by = site)",
    )
    .note("Of several columns, it is the largest of all their values. For each row, write `pmax()`."),
    word(
        "first",
        "the value in the first row",
        "labs |> sort(visit) |> summarize({crp: first(crp)}, by = site)",
    )
    .missing("If that value is missing, so is the result. `skip_missing = true` takes the first one that is not."),
    word(
        "last",
        "the value in the last row",
        "labs |> sort(visit) |> summarize({crp: last(crp)}, by = site)",
    )
    .missing("If that value is missing, so is the result. `skip_missing = true` takes the last one that is not."),
];

const OF_EACH_ROW: [Word; 52] = [
    word(
        "is_missing",
        "whether the value is missing",
        "labs |> filter(!is_missing(crp))",
    )
    .note("It is `true` for `NaN` too.")
    .missing("It is always `true` or `false`."),
    word(
        "coalesce",
        "the first value that is not missing",
        "labs |> set({filled: coalesce(crp, mean(crp, skip_missing = true))})",
    )
    .missing("It gives `missing` only where all of them are missing.")
    .arguments(&[("values", "", "two or more columns or values of one type, in the order to try")]),
    word(
        "pmin",
        "the smallest of the numbers in the row",
        "labs |> set({at_most_20: pmin(crp, 20.0)})",
    )
    .arguments(&[("values", "", "two or more columns or numbers")]),
    word(
        "pmax",
        "the largest of the numbers in the row",
        "labs |> set({at_least_5: pmax(crp, 5.0)})",
    )
    .arguments(&[("values", "", "two or more columns or numbers")]),
    word(
        "round",
        "the number rounded to a whole one, or to `digits` decimal places",
        "labs |> set({ratio: round(crp / age, 2)})",
    )
    .note(
        "A half goes to the even digit: 2.5 to 2. The double held decides: `round(2.675, 2)` is 2.67.",
    )
    .arguments(&[
        ("x", "", "the numbers to round"),
        ("digits", "", "a whole number, 0 where it is left out; -2 rounds to hundreds"),
    ]),
    word(
        "floor",
        "the number rounded down to a whole number",
        "labs |> set({decade: floor(age / 10) * 10})",
    ),
    word(
        "ceiling",
        "the number rounded up to a whole number",
        "labs |> set({rounded_up: ceiling(crp)})",
    ),
    word(
        "trunc",
        "the number without its decimal places",
        "labs |> set({whole: trunc(crp - 20)})",
    )
    .note("It rounds toward 0: -1.7 gives -1, where `floor()` gives -2."),
    word(
        "floor_div",
        "how many whole times the second number goes into the first",
        "labs |> set({decade: floor_div(age, 10)})",
    )
    .note("It rounds down, so -1 by 7 gives -1. Division by 0 is an error.")
    .arguments(&[
        ("a", "", "the number to divide"),
        ("b", "", "the number to divide by"),
    ]),
    word(
        "abs",
        "the number without its sign",
        "labs |> set({from_10: abs(crp - 10)})",
    ),
    word(
        "sign",
        "1 for a number above 0, -1 for one below it, and 0 for 0",
        "labs |> set({side: sign(crp - 10)})",
    ),
    word(
        "sqrt",
        "the square root of the number",
        "labs |> set({root: sqrt(crp)})",
    )
    .note("A negative number is an error."),
    word(
        "log",
        "the natural logarithm of the number",
        "labs |> set({log_crp: log(crp)})",
    )
    .note("0 and a negative number are errors."),
    word(
        "log10",
        "the logarithm to base 10 of the number",
        "labs |> set({log_crp: log10(crp)})",
    )
    .note("0 and a negative number are errors."),
    word(
        "log2",
        "the logarithm to base 2 of the number",
        "labs |> set({log_crp: log2(crp)})",
    )
    .note("0 and a negative number are errors."),
    word(
        "log1p",
        "the natural logarithm of 1 plus the number",
        "labs |> set({log_crp: log1p(crp)})",
    )
    .note("It takes 0, which `log()` does not."),
    word(
        "exp",
        "e to the power of the number, the inverse of `log()`",
        "labs |> set({growth: exp(crp / 10)})",
    ),
    word(
        "contains",
        "whether the string contains a given string",
        "labs |> filter(contains(site, \"or\"))",
    )
    .note("Upper and lower case differ. An empty cell of `part` is in every string.")
    .arguments(&[
        ("x", "", "the strings to search"),
        ("part", "", "a string, a list of which one is enough, or a column"),
    ]),
    word(
        "starts_with",
        "whether the string begins with a given string",
        "labs |> filter(starts_with(site, [\"n\", \"s\"]))",
    )
    .note("Upper and lower case differ. Every string begins with an empty cell of `prefix`.")
    .arguments(&[
        ("x", "", "the strings to search"),
        ("prefix", "", "a string, a list of which one is enough, or a column"),
    ]),
    word(
        "ends_with",
        "whether the string ends with a given string",
        "labs |> filter(ends_with(site, \"th\"))",
    )
    .note("Upper and lower case differ. Every string ends with an empty cell of `suffix`.")
    .arguments(&[
        ("x", "", "the strings to search"),
        ("suffix", "", "a string, a list of which one is enough, or a column"),
    ]),
    word(
        "matches",
        "whether a regular expression matches anywhere in the string",
        "labs |> filter(matches(id, \"^p0[1-3]$\"))",
    )
    .note("`^` stands for the beginning of the string and `$` for its end.")
    .arguments(&[
        ("x", "", "the strings to search"),
        ("pattern", "", "a string, or a list of which one is enough"),
    ]),
    word(
        "n_chars",
        "the number of characters of the string",
        "labs |> set({letters: n_chars(site)})",
    )
    .note("It counts code points of Unicode, so an accent written apart counts too."),
    word(
        "trim",
        "the string without the white space at both ends",
        "labs |> set({site: trim(site)})",
    )
    .note("White space inside the string stays. A factor gives strings."),
    word(
        "to_lowercase",
        "the string in lowercase",
        "labs |> filter(contains(to_lowercase(site), \"nor\"))",
    )
    .note("The mapping is Unicode's, the same in every language. A factor gives strings."),
    word(
        "to_uppercase",
        "the string in uppercase",
        "labs |> set({code: to_uppercase(site)})",
    )
    .note("The mapping is Unicode's: `ß` becomes `SS`. A factor gives strings."),
    word(
        "replace",
        "the string with every occurrence of a given string replaced",
        "labs |> set({short: replace(site, \"th\", \"\")})",
    )
    .note("It reads `from` as it is written, and upper and lower case differ.")
    .arguments(&[
        ("x", "", "the strings to change"),
        ("from", "", "the string to replace"),
        ("to", "", "what takes its place, a string or a column"),
    ]),
    word(
        "replace_matches",
        "the string with every match of a pattern replaced",
        "labs |> set({code: replace_matches(id, \"^p0*([0-9]+)$\", \"$1\")})",
    )
    .note("In `to`, `$1` is the first group of the match, `${name}` a named one, and `$$` a dollar sign.")
    .arguments(&[
        ("x", "", "the strings to change"),
        ("pattern", "", "a regular expression, a string"),
        ("to", "", "what takes the place of a match, a string"),
    ]),
    word(
        "extract_match",
        "the first match of a regular expression in the string",
        "labs |> set({number: extract_match(id, \"p([0-9]+)\", group = 1)})",
    )
    .note("A pattern with parentheses needs `group`. The numbers it gives are strings.")
    .missing("A string without a match gives `missing`, and so does a missing one.")
    .arguments(&[
        ("x", "", "the strings to search"),
        ("pattern", "", "a regular expression, a string"),
        ("group", "", "the group to take, by number or name; 0 is the whole match"),
    ]),
    word(
        "extract_part",
        "the part of the string at a position, between separators",
        "labs |> set({ending: extract_part(site, \"o\", 2)})",
    )
    .note("It reads `separator` as it is written.")
    .missing("A string with fewer parts gives `missing`, and so does a missing one.")
    .arguments(&[
        ("x", "", "the strings to divide"),
        ("separator", "", "the string between two parts"),
        ("position", "", "a whole number, 1 for the first part"),
    ]),
    word(
        "parse_double",
        "the number that the string writes, as a double",
        "labs |> set({number: parse_double(extract_match(id, \"[0-9]+\"))})",
    )
    .note("A string that is not a number, such as `<0.3` or an empty one, is an error of its row."),
    word(
        "parse_date",
        "the date that the string writes",
        "labs |> set({day: parse_date(concat(visit))})",
    )
    .note("`\"%d/%m/%Y\"` reads 31/1/2026, and no format 2026-01-31. Another string is an error of its row.")
    .arguments(&[
        ("x", "", "the strings to read"),
        ("date_format", "", "the form of a date; `%b` is `Jan`, and `%B` is `January`"),
    ]),
    word(
        "parse_instant",
        "the date-time that the string writes",
        "labs |> set({seen: parse_instant(concat(visit, \"T08:30Z\"))})",
    )
    .note("It reads `2026-01-31 10:00Z` and `2026-01-31T10:00:00+02:00`. Another string is an error.")
    .arguments(&[
        ("x", "", "the strings to read"),
        ("time_zone", "", "the zone of the times without an offset, `\"Europe/Oslo\"`"),
    ]),
    word(
        "parse_civil_datetime",
        "the date and clock time that the string writes",
        "labs |> set({seen: parse_civil_datetime(concat(visit, \" 08:30\"))})",
    )
    .note("It reads `2026-01-31 10:00`, and seconds. Another string is an error, also with an offset."),
    word(
        "with_time_zone",
        "the same instant, by the clocks of another time zone",
        "labs |> set({seen: parse_instant(concat(visit, \"T08:30Z\"))}) |> set({tokyo: with_time_zone(seen, \"Asia/Tokyo\")})",
    )
    .note("`date()` and `hour()` of the result read those clocks.")
    .arguments(&[
        ("x", "", "the date-times"),
        ("time_zone", "", "the name of the zone, `\"Europe/Oslo\"`"),
    ]),
    word(
        "date",
        "the date of a date-time, by the clocks of its time zone",
        "labs |> set({day: date(parse_civil_datetime(concat(visit, \" 08:30\")))})",
    )
    .note("A column that states no time zone takes one: `date(with_time_zone(x, \"Europe/Oslo\"))`."),
    word(
        "year",
        "the year of a date or of a date-time",
        "labs |> set({year: year(visit)})",
    ),
    word(
        "month",
        "the month of a date or of a date-time, 1 to 12",
        "labs |> set({month: month(visit)})",
    ),
    word(
        "day",
        "the day of the month of a date or of a date-time, 1 to 31",
        "labs |> set({day: day(visit)})",
    ),
    word(
        "weekday",
        "the day of the week, from 1, Monday, to 7, Sunday",
        "labs |> set({weekday: weekday(visit)})",
    ),
    word(
        "weekday_name",
        "the English name of the day of the week",
        "labs |> set({weekday: weekday_name(visit)})",
    )
    .note("A column of them is an ordinal, so `weekday_name(x) < \"Saturday\"` reads its order."),
    word(
        "month_name",
        "the English name of the month",
        "labs |> set({month: month_name(visit)})",
    )
    .note("A column of them is an ordinal from January to December."),
    word(
        "hour",
        "the hour of a date-time, 0 to 23, by the clocks of its time zone",
        "labs |> set({hour: hour(parse_civil_datetime(concat(visit, \" 08:30\")))})",
    )
    .note("A column that states no time zone takes one: `hour(with_time_zone(x, \"Europe/Oslo\"))`."),
    word(
        "minutes_between",
        "the minutes from one date-time to another",
        "labs |> set({seen: parse_instant(concat(visit, \"T08:30Z\"))}) |> set({minutes: minutes_between(min(seen), seen)})",
    )
    .note("A result is negative where `end` is earlier than `start`.")
    .arguments(&[("start", "", "the date-times to count from"), ("end", "", "the date-times to count to")]),
    word(
        "hours_between",
        "the hours from one date-time to another",
        "labs |> set({seen: parse_instant(concat(visit, \"T08:30Z\"))}) |> set({hours: hours_between(min(seen), seen)})",
    )
    .note("Seven and a half hours are 7.5. The result is negative where `end` is earlier than `start`.")
    .arguments(&[("start", "", "the date-times to count from"), ("end", "", "the date-times to count to")]),
    word(
        "days_between",
        "the days from one date or date-time to another",
        "labs |> set({days: days_between(\"2026-01-01\", visit)})",
    )
    .note("A day between two date-times is 24 hours; `days_between(date(x), date(y))` counts calendar days.")
    .arguments(&[
        ("start", "", "the dates or the date-times to count from"),
        ("end", "", "the dates or the date-times to count to"),
    ]),
    word(
        "years_between",
        "the years from one date to another, such as an age",
        "labs |> set({years: years_between(\"1980-05-05\", visit)})",
    )
    .note("It is 18 on the 18th birthday. A birthday on 29 February is 1 March in other years.")
    .arguments(&[
        ("start", "", "the dates or the date-times to count from"),
        ("end", "", "the dates or the date-times to count to"),
    ]),
    word(
        "parse_logical",
        "true or false, as the string writes it",
        "labs |> set({high: parse_logical(if crp > 10 { \"true\" } else { \"false\" })})",
    )
    .note("It reads `true` and `false`, also as `TRUE`. Another string is an error of its row.")
    .arguments(&[
        ("x", "", "the strings to read"),
        ("true_strings", "", "the strings that mean true, such as `\"yes\"`"),
        ("false_strings", "", "the strings that mean false; a call gives both of these or none"),
    ]),
    word(
        "concat",
        "one string, made of strings, numbers, and dates",
        "labs |> set({key: concat(site, \"-\", id)})",
    )
    .note("It puts nothing between the parts. A date reads as 2026-01-15.")
    .arguments(&[("parts", "", "columns, strings, numbers, or dates, in order")]),
    word(
        "as_integer",
        "the whole number as an integer",
        "labs |> set({rounded: as_integer(round(crp))})",
    )
    .note("A number with decimal places is an error, so round it first."),
    word(
        "as_double",
        "the number as a double",
        "labs |> set({age_double: as_double(age)})",
    )
    .note("Convert before you multiply: two integers whose product is above 2,147,483,647 give an error."),
    word(
        "is_finite",
        "whether the number is not infinite, `NaN`, or missing",
        "labs |> filter(is_finite(crp))",
    )
    .missing("It is always `true` or `false`."),
    word(
        "is_nan",
        "whether the number is `NaN`, such as infinity minus infinity",
        "labs |> filter(!is_nan(crp))",
    )
    .missing("For a missing value it is `false`."),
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
        "",
        "the names of columns, one after another, without `names =`",
    ),
    (
        "base_type",
        "",
        "the types of the columns, such as `\"double\"`",
    ),
    ("starts_with", "", "how their names begin"),
    ("ends_with", "", "how their names end"),
    ("matches", "", "regular expressions that their names match"),
    ("exclude", "", "the names of columns to leave out"),
]);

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
            // `min()` and `max()` read one column, as a rule, and `pmin()` and `pmax()` several.
            let is_of_one = *counts.end() <= 1 || matches!(word.name, "min" | "max");
            let is_told_apart = matches!(word.name, "count" | "rank");
            assert_eq!(
                word.arguments.is_empty(),
                is_of_one && !is_told_apart,
                "{}",
                word.name
            );
            if let Some(sought) = sought_name(*op) {
                assert_eq!(word.arguments[1].0, sought, "{}", word.name);
            }
            let is_aggregate = OF_MANY_ROWS.contains(word);
            let is_told = matches!(word.name, "n" | "n_missing" | "rank" | "row_number");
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
            ("n", "n()"),
            ("mean", "mean(x, skip_missing = false)"),
            ("quantile", "quantile(x, p, skip_missing = false) -> double"),
            ("round", "round(x, digits = optional)"),
            (
                "extract_match",
                "extract_match(x, pattern, group = optional)",
            ),
            ("coalesce", "coalesce(values, ...)"),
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
is_missing 7 age integer 41 63 70 missing 66 35 52
coalesce 8 filled double 4.2 18.5 15.95714 27.1 9.8 33.4 6 12.7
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
to_uppercase 8 code character "NORTH" "SOUTH" "NORTH" "EAST" "SOUTH" "NORTH" "EAST" ...
replace 8 short character "nor" "sou" "nor" "east" "sou" "nor" "east" "sou"
replace_matches 8 code character "1" "2" "3" "4" "5" "6" "7" "8"
extract_match 8 number character "01" "02" "03" "04" "05" "06" "07" "08"
extract_part 8 ending character "rth" "uth" "rth" missing "uth" "rth" missing "uth"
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
weekday_name 8 weekday factor (7 levels) Monday Tuesday Tuesday Thursday Friday Monday ...
month_name 8 month factor (12 levels) January January January January January January ...
hour 8 hour integer 8 8 8 8 8 8 8 8
minutes_between 8 minutes double 0 1440 1440 4320 5760 10080 11520 12960
hours_between 8 hours double 0 24 24 72 96 168 192 216
days_between 8 days double 11 12 12 14 15 18 19 20
years_between 8 years double 45.69041 45.69315 45.69315 45.69863 45.70137 45.70959 ...
parse_logical 8 high logical false true missing true false true false true
concat 8 key character "north-p01" "south-p02" "north-p03" "east-p04" ...
as_integer 8 rounded integer 4 18 missing 27 10 33 6 13
as_double 8 age_double double 41 63 58 70 missing 66 35 52
is_finite 7 age integer 41 63 70 missing 66 35 52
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
            ("floor(-1.7)", "-2"),
            ("floor_div(-1, 7)", "-1"),
            ("log1p(0)", "0"),
            ("is_missing(exp(1000) - exp(1000))", "true"),
            ("is_nan(exp(1000) - exp(1000))", "true"),
            ("is_nan(crp + missing)", "false"),
            ("coalesce(crp + missing, missing, 3.5)", "3.5"),
            ("n_missing(crp)", "1"),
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
        assert!(printed(one).is_ok_and(|t| t.trim_end().ends_with("missing")));
        for refused in [
            "sqrt(-1)",
            "log(0)",
            "log10(0)",
            "log2(0)",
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
                assert!(
                    text.len() <= 72 && !text.ends_with('.'),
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

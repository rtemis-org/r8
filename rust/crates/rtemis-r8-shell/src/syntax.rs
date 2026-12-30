//! The forms of r8's statements that a new user meets first, and what a user of dplyr or polars
//! writes in another way, for the help.

/// A form, what it means, and one statement over the table `labs` that uses it. A text holds
/// code between backticks.
#[derive(Debug)]
pub(crate) struct Syntax {
    pub form: &'static str,
    pub means: &'static str,
    pub example: &'static str,
}

/// The topic of the help that explains the forms.
pub(crate) const TOPIC: &str = "syntax";

/// What the topic holds, after its name.
pub(crate) const PURPOSE: &str = "how to write a statement of r8";

const fn syntax(form: &'static str, means: &'static str, example: &'static str) -> Syntax {
    Syntax {
        form,
        means,
        example,
    }
}

/// The forms, in the order in which a session meets them.
pub(crate) const FORMS: [Syntax; 10] = [
    syntax(
        "high = ...",
        "gives a value the name `high`, for the statements after it",
        "high = labs |> filter(crp > 10)",
    ),
    syntax(
        "labs |> sort(crp)",
        "gives `labs` to `sort()`, as `sort(labs, crp)` does; steps follow one another",
        "labs |> filter(crp > 10) |> sort(crp)",
    ),
    syntax(
        "crp |> log()",
        "one value and one call, also in a calculation, here `log(crp) > 1`; an operation before `|>` takes parentheses",
        "labs |> filter(crp |> log() > 1)",
    ),
    syntax(
        "[id, crp]",
        "an array: a list of names or of values, in their order",
        "labs |> select([id, crp])",
    ),
    syntax(
        "labs[crp]",
        "a column of a table as an array, outside the call of a table; `weights[2]` is the second item of the array `weights`",
        "mean(labs[crp], skip_missing = true)",
    ),
    syntax(
        "{high: crp > 10}",
        "a record: a list of names, each with its value or calculation after `:`",
        "labs |> set({high: crp > 10})",
    ),
    syntax(
        "by = site",
        "computes for each value of `site` apart",
        "labs |> summarize({mean_crp: mean(crp)}, by = site)",
    ),
    syntax(
        "descending = crp",
        "an argument given by its name, after those given by their place",
        "labs |> sort([site, crp], descending = crp)",
    ),
    syntax(
        ".x > 10",
        "a function of an item, `.x`, in `map()`, `filter()`, `any()`, and `all()`; `|v| v > 10` names the item",
        "filter([4, 12, 30], .x > 10)",
    ),
    syntax(
        "missing",
        "a cell without a value: `is_missing()` finds it, and `skip_missing = true` leaves it out of a mean or a sum",
        "labs |> filter(is_missing(crp))",
    ),
];

/// What the statements of a script have in common, before [`SCRIPT`].
pub(crate) const SCRIPT_MEANS: &str = "A statement begins with its table, and each step gives the next one a new table. A script names a table that a later statement uses:";

/// A script of two statements over the table `labs`.
pub(crate) const SCRIPT: [&str; 2] = [
    "adults = labs |> filter(age >= 18) |> set({log_crp: log(crp)})",
    "adults |> summarize({mean_log: mean(log_crp, skip_missing = true)}, by = site) |> draw_bar(site, mean_log)",
];

/// The topic of the help that explains what a script holds beside its statements.
pub(crate) const PARTS_TOPIC: &str = "script";

/// What that topic holds, after its name.
pub(crate) const PARTS_PURPOSE: &str = "the parts of a script";

/// Whether `topic` asks for the parts of a script, by the name of that topic in any case or by its
/// plural.
pub(crate) fn is_parts(topic: &str) -> bool {
    let topic = topic.strip_suffix(['s', 'S']).unwrap_or(topic);
    topic.eq_ignore_ascii_case(PARTS_TOPIC)
}

/// Where the topic of the forms sends a reader for the parts of a script.
pub(crate) const PARTS_AFTER: &str = "Comments, cells, and prose: `:help script`.";

/// The parts of a script, in the order in which a script has them.
pub(crate) const PARTS: [Syntax; 9] = [
    syntax(
        "metadata { ... }",
        "says what the script is, once and before everything else; each field is optional",
        "metadata {title: \"CRP by site\", goal: \"Compare the sites\"}",
    ),
    syntax(
        "args { ... }",
        "declares the arguments that a run of the script takes, once and after `metadata`; `r8 study.r8 --cutoff=50` gives one a value, and one without a default is required",
        "args {\n  #[description(\"The lowest CRP that counts as high.\")]\n  #[unit(\"mg/L\")]\n  cutoff: double = 10.0,\n}",
    ),
    syntax(
        "\"\"\"",
        "alone on a line, begins prose between two statements, and ends it; r8 never runs prose, which is Markdown",
        "\"\"\"\nThe laboratory changed its assay in March.\n\"\"\"",
    ),
    syntax(
        "///",
        "above a statement, gives the rationale of the name that it defines: why it is in this script, what it is used for, and why it is defined so; an editor shows it at each use of the name",
        "/// Children follow another protocol.\nadults = labs |>\n  filter(age >= 18)",
    ),
    syntax(
        "const",
        "before a name, gives it one value for the whole script; a second definition is an error",
        "const min_age = 18",
    ),
    syntax(
        "assert labs { ... }",
        "tests conditions in every row of `labs`, one on each line, and ends the run where one is not true; `assert { ... }` tests values of the session",
        "assert labs {\n  crp >= 0 || is_missing(crp)\n  n_distinct(id) == n()\n}",
    ),
    syntax(
        "#",
        "starts a comment, to the end of the line",
        "adults |> sort(crp)  # the lowest first",
    ),
    syntax(
        "# Title ----",
        "starts a section, which the outline of an editor lists",
        "# Read the data ----",
    ),
    syntax(
        "# %%",
        "starts a cell, whose statements an editor runs together; a title can follow",
        "# %% Patients with a high CRP",
    ),
];

/// The topic of the help that explains what differs from dplyr and polars.
pub(crate) const DIFFERENCES_TOPIC: &str = "differences";

/// What that topic holds, after its name.
pub(crate) const DIFFERENCES_PURPOSE: &str = "what r8 writes in another way than dplyr and polars";

/// What dplyr or polars writes, what r8 has in its place, and a statement of r8. An example can
/// use a name that an earlier one binds.
pub(crate) const DIFFERENCES: [Syntax; 17] = [
    syntax("x <- 10", "a name takes its value with `=`", "limit = 10"),
    syntax(
        "'a', TRUE, NA",
        "a string stands in double quotes, and the constants are `true`, `false`, and `missing`",
        "labs |> filter(site == \"a\")",
    ),
    syntax(
        "&, |, %in%",
        "are `&&`, `||`, and `in`, which takes an array",
        "labs |> filter(crp > 10 && site in [\"a\", \"b\"])",
    ),
    syntax(
        "select(id, crp)",
        "several columns are one array, in brackets",
        "labs |> select([id, crp])",
    ),
    syntax(
        "mutate()",
        "and `with_columns()` are `set()`, with each new column in braces, as its name, `:`, and its calculation",
        "labs |> set({log_crp: log(crp), is_high: crp > 10})",
    ),
    syntax(
        "group_by()",
        "is the argument `by =` of the function that uses the groups, and no step after it has them",
        "labs |> summarize({n: n(), mean_crp: mean(crp)}, by = [site, age])",
    ),
    syntax(
        "labs$x <- ...",
        "no function changes its table: it gives a new one, which a name keeps",
        "labs = labs |> set({log_crp: log(crp)})",
    ),
    syntax(
        "labs$crp",
        "is `labs[crp]`, an array, in a calculation outside the table",
        "labs[crp]",
    ),
    syntax(
        "if_else()",
        "and `case_when()` are `if` and `else`, with each value in braces",
        "labs |> set({level: if crp > 10 { \"high\" } else { \"normal\" }})",
    ),
    syntax(
        "arrange()",
        "is `sort()`, whose argument `descending =` names those of the columns that go from high to low",
        "labs |> sort([site, crp], descending = crp)",
    ),
    syntax(
        "slice_head()",
        "and `head()`: the first rows are a condition on `row_number()`",
        "labs |> sort(crp, descending = crp) |> filter(row_number() <= 5)",
    ),
    syntax(
        ".env$limit",
        "a name in a calculation is a column, and `@` before it means a value that the script named",
        "labs |> filter(crp > @limit)",
    ),
    syntax(
        "na.rm = TRUE",
        "is `skip_missing = true`",
        "labs |> summarize({mean_crp: mean(crp, skip_missing = true)})",
    ),
    syntax(
        "rename()",
        "takes the old names, then the new ones, all as strings",
        "labs |> rename([\"id\", \"crp\"], [\"patient\", \"crp_mg_l\"])",
    ),
    syntax(
        "left_join()",
        "is `join()`, which refuses a second table with several rows for a key, unless `relationship =` allows them",
        "labs |> join(sites, by = site)",
    ),
    syntax(
        "as.Date()",
        "a date is compared with a string of the form year-month-day",
        "labs |> filter(visit >= \"2024-01-31\")",
    ),
    syntax(
        "ggplot()",
        "a chart is a function at the end of the steps",
        "labs |> filter(crp > 3) |> draw_scatter(age, crp, group = site)",
    ),
];

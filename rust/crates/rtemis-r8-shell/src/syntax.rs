//! The forms of r8's statements that a new user meets first, for the help.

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
pub(crate) const FORMS: [Syntax; 8] = [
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
        "[id, crp]",
        "an array: a list of names or of values, in their order",
        "labs |> select([id, crp])",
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
        "missing",
        "a cell without a value: `is_missing()` finds it, and `skip_missing = true` leaves it out of a mean or a sum",
        "labs |> filter(is_missing(crp))",
    ),
    syntax(
        "# %%",
        "starts a cell of a script, whose statements run together; a line after `#` is a comment",
        "# %% Patients with a high CRP",
    ),
];

//! What r8 writes for a call as R, dplyr, pandas, or polars writes it: the
//! suggestion of a refusal alone. Each of these names stays refused, since r8
//! has one name for each function.

use rtemis_r8::chart::ChartKind;
use rtemis_r8::diagnostic::relations::{argument_elsewhere, skips_missing_elsewhere};
use rtemis_r8::ir::{Operator, ParamDef};
use rtemis_r8::rules::fault::{code, phrase_of};
use rtemis_r8::rules::{Part, Phrase};
use rtemis_r8_lang::{Argument, Call, SourceSpan, StatementKind, Value as Written, ValueKind};
use rtemis_r8_parser::ParsedExprKind;

use crate::call::Takes;
use crate::refusal as refuse;
use crate::session::{SYNTAX, Session};

/// What r8 has in place of a function of another language.
#[derive(Debug, Clone, Copy, PartialEq)]
pub(crate) enum Habit {
    /// The function `name`, given `argument` as well where the other function's
    /// name states it, with an example of its call, which lacks `argument`.
    Function {
        name: &'static str,
        argument: Option<&'static str>,
        example: &'static str,
    },
    /// The argument `by` of `summarize()` and `set()`.
    Groups,
    /// A list in brackets.
    List,
    /// The command `:values` of the prompt.
    Values,
    /// The command `:view` of the prompt.
    View,
    /// The function `remove()`, whose arguments are names.
    Remove,
    /// The function `read_table()`, since r8 makes no table from values.
    Table,
    /// Nothing: r8's functions need no loading.
    Loading,
    /// The command `:quit` of the prompt.
    Quit,
    /// A line of the system's shell: `;` at the prompt, or a program as a step of a workflow.
    System,
}

const fn function(name: &'static str, example: &'static str) -> Habit {
    Habit::Function {
        name,
        argument: None,
        example,
    }
}

const fn join(argument: &'static str) -> Habit {
    Habit::Function {
        name: "join",
        argument: Some(argument),
        example: "labs |> join(sites, by = site)",
    }
}

const LEFT_JOIN: Habit = function("join", "labs |> join(sites, by = site)");
const DEDUPLICATE: Habit = function("deduplicate", "labs |> deduplicate(by = id)");
const PAIRWISE_COR: Habit = function("pairwise_cor", "labs |> pairwise_cor([age, crp])");
const SET: Habit = function("set", "labs |> set({double: crp * 2})");
// The example sorts both ways, for a call whose order r8 does not read.
const SORT: Habit = function("sort", "labs |> sort([site, crp], descending = crp)");
const FILTER: Habit = function("filter", "labs |> filter(crp > 10)");
const SUMMARIZE: Habit = function("summarize", "labs |> summarize({mean_crp: mean(crp)})");
const READ: Habit = function("read_table", "labs = read_table(\"labs.csv\")");
const WRITE: Habit = function("write_table", "labs |> write_table(\"labs.csv\")");
const TYPES: Habit = Habit::Function {
    name: "inspect",
    argument: Some("head = 0"),
    example: "inspect(labs)",
};
const DISTRIBUTION: Habit = function("distribution", "distribution(labs, crp)");
const SCATTER: Habit = function(
    ChartKind::Scatter.function(),
    "labs |> draw_scatter(age, crp)",
);
const HISTOGRAM: Habit = function(
    ChartKind::Histogram.function(),
    "labs |> draw_histogram(crp)",
);
const DENSITY: Habit = function(ChartKind::Density.function(), "labs |> draw_density(crp)");
const HEATMAP: Habit = function(
    ChartKind::Heatmap.function(),
    "labs |> draw_heatmap(site, visit, crp)",
);
const LINES: Habit = function(
    ChartKind::Lines.function(),
    "labs |> draw_line(visit, crp, group = site)",
);
const BARS: Habit = function(ChartKind::Bars.function(), "labs |> draw_bar(site)");
const BOXES: Habit = function(
    ChartKind::Boxes.function(),
    "labs |> draw_boxplot(crp, category = site)",
);
const VIOLINS: Habit = function(
    ChartKind::Violins.function(),
    "labs |> draw_violin(crp, category = site)",
);
const SURVIVAL: Habit = function(
    ChartKind::Survival.function(),
    "trial |> draw_survival(months, died)",
);
const TYPE_OF: Habit = function("type_of", "type_of(labs)");
/// The functions of R, dplyr, data.table, pandas, and polars that `function` stands for, for a
/// reader who looks for it by one of those names. A name that r8 has too is left out.
pub fn names_elsewhere(function: &str) -> impl Iterator<Item = &'static str> {
    let stands_for = move |habit: &Habit| match habit {
        Habit::Function { name, .. } => *name == function,
        Habit::Remove => function == "remove",
        Habit::Table => function == "read_table",
        _ => false,
    };
    let of = HABITS.iter().filter(move |(_, habit)| stands_for(habit));
    of.map(|(name, _)| *name)
        .filter(|name| crate::words::help_of(name).is_none())
}

/// Names of functions of R, dplyr, data.table, pandas, and polars that have a
/// counterpart in r8, in code-point order. A name near a function of r8, such as
/// `summarise`, or with a word of one, such as `read_csv`, needs no row.
const HABITS: [(&str, Habit); 82] = [
    ("DataFrame", Habit::Table),
    ("View", Habit::View),
    ("agg", SUMMARIZE),
    ("aggregate", SUMMARIZE),
    ("anti_join", join("how = \"anti\"")),
    ("arrange", SORT),
    ("assign", SET),
    ("barplot", BARS),
    ("boxplot", BOXES),
    ("c", Habit::List),
    ("class", TYPE_OF),
    ("cor", PAIRWISE_COR),
    ("corr", PAIRWISE_COR),
    ("correlate", PAIRWISE_COR),
    ("correlation", PAIRWISE_COR),
    ("countplot", BARS),
    ("data_frame", Habit::Table),
    ("del", Habit::Remove),
    ("delete", Habit::Remove),
    ("density", DENSITY),
    ("desc", SORT),
    ("describe", DISTRIBUTION),
    ("distinct", DEDUPLICATE),
    ("drop_duplicates", DEDUPLICATE),
    ("dtypes", TYPES),
    ("exit", Habit::Quit),
    ("fread", READ),
    ("full_join", join("how = \"full\"")),
    ("fwrite", WRITE),
    ("geom_bar", BARS),
    ("geom_boxplot", BOXES),
    ("geom_col", BARS),
    ("geom_density", DENSITY),
    ("geom_histogram", HISTOGRAM),
    ("geom_line", LINES),
    ("geom_point", SCATTER),
    ("geom_tile", HEATMAP),
    ("geom_violin", VIOLINS),
    ("ggsurvplot", SURVIVAL),
    ("group_by", Habit::Groups),
    ("groupby", Habit::Groups),
    ("hist", HISTOGRAM),
    ("histogram", HISTOGRAM),
    ("histplot", HISTOGRAM),
    ("import", Habit::Loading),
    ("inner_join", join("how = \"inner\"")),
    ("left_join", LEFT_JOIN),
    ("library", Habit::Loading),
    ("list", Habit::List),
    ("ls", Habit::Values),
    ("merge", join("how = \"inner\"")),
    ("mutate", SET),
    ("order", SORT),
    ("order_by", SORT),
    ("plot", SCATTER),
    ("q", Habit::Quit),
    ("query", FILTER),
    ("quit", Habit::Quit),
    ("require", Habit::Loading),
    ("right_join", join("how = \"right\"")),
    ("rm", Habit::Remove),
    ("scatterplot", SCATTER),
    ("semi_join", join("how = \"semi\"")),
    ("sort_values", SORT),
    ("stem", DISTRIBUTION),
    ("subset", FILTER),
    ("survfit", SURVIVAL),
    ("survplot", SURVIVAL),
    ("system", Habit::System),
    ("system2", Habit::System),
    ("table", DISTRIBUTION),
    ("tabulate", DISTRIBUTION),
    ("tibble", Habit::Table),
    ("to_csv", WRITE),
    ("transform", SET),
    ("typeof", TYPE_OF),
    ("unique", DEDUPLICATE),
    ("value_counts", DISTRIBUTION),
    ("view", Habit::View),
    ("violinplot", VIOLINS),
    ("where", FILTER),
    ("with_columns", SET),
];

/// Commands of other programs, each with the one of r8's prompt that does the same.
const COMMANDS: [(&str, &str); 12] = [
    (":?", ":help"),
    (":bye", ":quit"),
    (":exit", ":quit"),
    (":h", ":help"),
    (":history", ":log"),
    (":load", ":run"),
    (":ls", ":values"),
    (":q", ":quit"),
    (":restart", ":reset"),
    (":source", ":run"),
    (":vars", ":values"),
    (":who", ":values"),
];

/// The command of r8's prompt that does what `name`, one of another program, does.
pub(crate) fn command(name: &str) -> Option<&'static str> {
    let at = COMMANDS.binary_search_by_key(&name, |(n, _)| n).ok()?;
    Some(COMMANDS[at].1)
}

/// How a session ends: at the prompt, or in a file, whose last statement ends it.
pub(crate) fn leaving(is_of_file: bool) -> Phrase {
    match is_of_file {
        true => "leave this line out, since r8 ends after the last line of the file".into(),
        false => phrase_of([
            Part::Words("leave r8 with "),
            code(":quit"),
            Part::Words(", or Ctrl-D"),
        ]),
    }
}

/// What r8 has in place of `system()`, given the call's line where it is one string: the start
/// of a program as a step of a workflow, and before it, at the prompt, `;`, which gives a line
/// to the system's shell.
pub(crate) fn starting(line: Option<&str>, is_of_file: bool) -> Phrase {
    let step = "workflow sorted(text: File) -> File { program(\"sort\", [text], stdout = output_file(\"sorted.txt\")) }";
    if is_of_file {
        return refuse::write_as_in("start a program as a step of a workflow, as in ", step);
    }
    let line = line.filter(|l| !l.trim().is_empty() && !l.contains('\n'));
    phrase_of([
        Part::Words("at the prompt in a terminal, write "),
        code(&format!(";{}", line.unwrap_or("ls"))),
        Part::Words(
            " to run one command; to keep the files that a program writes, start it as a step of a workflow, as in ",
        ),
        code(step),
    ])
}

/// What r8 has in place of the function `name`.
pub(crate) fn habit(name: &str) -> Option<Habit> {
    let at = HABITS.binary_search_by_key(&name, |(n, _)| n).ok()?;
    Some(HABITS[at].1)
}

/// `(call, whether a pipeline gives its input) -> bool`: whether `c`, a call of `table()`,
/// gives the values of a table's columns, as `table({site: ["a", "b"]})` does. R's
/// `table(site)` counts the values of a column.
pub(crate) fn makes_table(c: &Call, piped: bool) -> bool {
    let gives_values = |a: &Argument| {
        a.name().is_some() || matches!(a.value().kind(), ValueKind::Record(_) | ValueKind::List(_))
    };
    c.name().name() == "table" && !piped && c.arguments().first().is_some_and(gives_values)
}

impl Session {
    /// `(call, r8's function) -> text`: the call `c` of `text` as a call of
    /// `function`, with `argument` after its own, where the arguments that `c`
    /// gives read as those of `function`: `mutate(double = crp * 2)` gives
    /// `set({double: crp * 2})`. A key in `desc()` or after `-` is a descending
    /// one of `sort()`. `piped` states that a pipeline gives the table.
    pub(crate) fn rewritten(
        &self,
        c: &Call,
        (function, argument): (&str, Option<&str>),
        piped: bool,
        text: &str,
    ) -> Option<String> {
        let (params, positional, _) = self.declaration(function)?;
        let mut arguments = c.arguments().iter().peekable();
        let mut out = Vec::new();
        if !piped && let Some(table) = arguments.next_if(|a| a.name().is_none()) {
            out.push(of(table.value(), text).to_string());
        }
        // The second parameter takes what the call gives by position, and what
        // it gives under a name that `function` lacks; where the shell does not read it, the
        // condition of a read.
        let is_read = |p: &&ParamDef| !matches!(Takes::of(p), Takes::Unread);
        let is_condition = |p: &&ParamDef| matches!(Takes::of(p), Takes::Condition);
        let second = params.get(1).filter(is_read);
        let second = second.or_else(|| {
            let mut given = c.arguments().iter().skip(1);
            let is_unnamed = given.all(|a| {
                a.name()
                    .is_none_or(|n| params.iter().any(|p| p.name() == n.name()))
            });
            params.iter().find(is_condition).filter(|_| is_unnamed)
        });
        let (mut taken, mut named, mut down) = (Vec::new(), Vec::new(), Vec::new());
        for a in arguments {
            // A name in backticks keeps them.
            let name = a.name().map(|n| part(n.span(), text));
            let qualified = ["R8::", function].concat();
            let value = part(a.value().span(), text);
            if let Some(skips) = name.and_then(|n| skips_missing_elsewhere(&qualified, n, value)) {
                named.extend(skips.then(|| "skip_missing = true".to_string()));
                continue;
            }
            let own = name.map(|n| argument_elsewhere(&qualified, n).unwrap_or(n));
            match own.and_then(|n| params.iter().find(|p| p.name() == n)) {
                Some(p) => named.push(format!(
                    "{} = {}",
                    p.name(),
                    argument_of(p, a.value(), text, &mut down)?
                )),
                None => taken.push((name, a.value())),
            }
        }
        if !taken.is_empty() {
            let second = second?;
            let given = gathered(second, &taken, text, &mut down)?;
            out.push(match positional.is_some_and(|n| n < 2) {
                true => format!("{} = {given}", second.name()),
                false => given,
            });
        }
        out.append(&mut named);
        if !down.is_empty() {
            // Another function than `sort()` reads `-crp` otherwise.
            params.iter().find(|p| p.name() == "descending")?;
            out.push(format!("descending = {}", list(&down, false)));
        }
        // `merge(how = "left")` states its kind itself.
        let states = |a: &&str| {
            !out.iter()
                .any(|o| o.starts_with("how = ") && a.starts_with("how"))
        };
        let argument = argument.filter(states);
        out.extend(argument.map(str::to_string));
        let call = format!("{function}({})", out.join(", "));
        let runs = match piped {
            true => self.runs_after(&call),
            false => self.runs(&call),
        };
        runs.then_some(call)
    }

    /// The list `[1, 2]` for the call `c(1, 2)` of `text`.
    pub(crate) fn as_list(&self, c: &Call, text: &str) -> Option<String> {
        let items = c.arguments().iter();
        let items = items.map(|a| a.name().is_none().then(|| of(a.value(), text)));
        let list = format!("[{}]", items.collect::<Option<Vec<_>>>()?.join(", "));
        self.runs(&list).then_some(list)
    }
}

/// Whether `v` names columns of which one is in `desc()` or after `-`.
pub(crate) fn is_descending(v: &Written, text: &str) -> bool {
    let mut down = Vec::new();
    strings(&[v], text, &mut down, false).is_some() && !down.is_empty()
}

/// The list of the columns that `v` leaves out, each after `-`.
pub(crate) fn all_left_out(v: &Written, text: &str) -> Option<String> {
    let mut down = Vec::new();
    let all = strings(&[v], text, &mut down, false)?;
    (!down.is_empty() && all == list(&down, false)).then_some(all)
}

/// The names of columns in `text`, a string or a list in brackets, as r8 writes them.
pub(crate) fn columns_in(text: &str) -> Option<String> {
    let script = rtemis_r8_lang::parse(text).ok()?;
    let [s] = script.statements() else {
        return None;
    };
    match s.kind() {
        StatementKind::Value(v) => strings(&[v], text, &mut Vec::new(), false),
        _ => None,
    }
}

fn of<'a>(v: &Written, text: &'a str) -> &'a str {
    part(v.span(), text)
}

fn part(at: SourceSpan, text: &str) -> &str {
    &text[at.start as usize..at.end as usize]
}

/// The value `v` as the parameter `p` takes it: a name, a string, and `c()` of
/// them are a list of strings for a parameter that takes one.
fn argument_of(p: &ParamDef, v: &Written, text: &str, down: &mut Vec<String>) -> Option<String> {
    match Takes::of(p) {
        Takes::Strings => strings(&[v], text, down, true),
        Takes::Column { .. } => strings(&[v], text, down, false),
        _ => Some(of(v, text).to_string()),
    }
}

/// The arguments `given`, each its name and its value, as the one argument that
/// the parameter `p` takes.
pub(crate) fn gathered(
    p: &ParamDef,
    given: &[(Option<&str>, &Written)],
    text: &str,
    down: &mut Vec<String>,
) -> Option<String> {
    let unnamed = || given.iter().map(|(n, v)| n.is_none().then_some(*v));
    match (Takes::of(p), given) {
        (Takes::Entries, [(None, v)]) if matches!(v.kind(), ValueKind::Record(_)) => {
            Some(of(v, text).to_string())
        }
        (Takes::Entries, _) => {
            let entries = given
                .iter()
                .map(|(n, v)| Some(format!("{}: {}", (*n)?, of(v, text))));
            let entries: Option<Vec<_>> = entries.collect();
            Some(format!("{{{}}}", entries?.join(", ")))
        }
        // `filter(crp = 10)` compares, and the conditions of several arguments
        // hold together.
        (Takes::Condition, _) => {
            let conditions = given.iter().map(|(n, v)| {
                let condition = match n {
                    Some(n) => format!("{n} == {}", of(v, text)),
                    // Not the text that pandas' `query()` takes.
                    None if !crate::call::is_calculation(v) => return None,
                    None => of(v, text).to_string(),
                };
                let holds_or = given.len() > 1 && condition.contains("||");
                Some(match holds_or {
                    true => format!("({condition})"),
                    false => condition,
                })
            });
            Some(conditions.collect::<Option<Vec<_>>>()?.join(" && "))
        }
        (takes @ (Takes::Strings | Takes::Column { many: true }), _) => {
            let quoted = matches!(takes, Takes::Strings);
            strings(&unnamed().collect::<Option<Vec<_>>>()?, text, down, quoted)
        }
        (_, [(None, v)]) => Some(of(v, text).to_string()),
        _ => None,
    }
}

/// The list of the strings that `values` write: names, strings, and `c()` of
/// them, or the one list that they are. `down` takes those that `desc()` or `-`
/// marks as descending. Each stands in quotes where `quoted`, and bare otherwise, as the
/// name of a column.
fn strings(
    values: &[&Written],
    text: &str,
    down: &mut Vec<String>,
    quoted: bool,
) -> Option<String> {
    fn add(v: &Written, out: &mut Vec<String>, down: &mut Vec<String>) -> Option<()> {
        match v.kind() {
            ValueKind::Call(c) if c.name().name() == "desc" => {
                let [a] = c.arguments() else { return None };
                let from = out.len();
                add(a.value(), out, down)?;
                down.extend_from_slice(&out[from..]);
            }
            ValueKind::Expression(e) => match e.kind() {
                ParsedExprKind::String(s) => out.push(s.to_string()),
                ParsedExprKind::Path(names) if names.len() == 1 => out.push(names[0].0.to_string()),
                ParsedExprKind::Call {
                    op: Operator::Sub,
                    args,
                } => match &**args {
                    [x] => match x.kind() {
                        ParsedExprKind::Path(names) if names.len() == 1 => {
                            out.push(names[0].0.to_string());
                            down.push(names[0].0.to_string());
                        }
                        _ => return None,
                    },
                    _ => return None,
                },
                _ => return None,
            },
            ValueKind::List(items) => items.iter().try_for_each(|v| add(v, out, down))?,
            ValueKind::Call(c) if habit(c.name().name()) == Some(Habit::List) => {
                let unnamed = c.arguments().iter().all(|a| a.name().is_none());
                let mut items = c.arguments().iter().take_while(|_| unnamed);
                items.try_for_each(|a| add(a.value(), out, down))?;
            }
            _ => return None,
        }
        Some(())
    }
    if let [v] = values
        && let ValueKind::Expression(e) = v.kind()
        && let ParsedExprKind::SessionValue(_) = e.kind()
    {
        return Some(of(v, text).to_string());
    }
    let mut out = Vec::new();
    values.iter().try_for_each(|v| add(v, &mut out, down))?;
    Some(list(&out, quoted))
}

/// The list of the strings `items`, or of the names of columns that they are, as r8
/// writes it.
fn list(items: &[String], quoted: bool) -> String {
    let items: Vec<&str> = items.iter().map(|s| &**s).collect();
    match quoted {
        true => SYNTAX.call(&crate::refusal::list(&items)),
        false => crate::view::names_text(&items),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::call::FUNCTIONS;
    use crate::tables::tests::session;
    use crate::{Transcript, message_text};

    /// A script has no line for the system's shell, and a call whose line is no string of one
    /// line gets an example.
    #[test]
    fn a_function_has_the_names_of_other_languages() {
        let of = |function| names_elsewhere(function).collect::<Vec<_>>();
        let set = ["assign", "mutate", "transform", "with_columns"];
        assert_eq!(of("set"), set);
        assert_eq!(of("remove"), ["del", "delete", "rm"]);
        // r8 has a function `cor()` of its own.
        assert_eq!(of("pairwise_cor"), ["corr", "correlate", "correlation"]);
        assert!(of("mean").is_empty());
    }

    #[test]
    fn a_line_of_the_system_shell_is_answered_by_where_it_stands() {
        let answer = |mut session: Session, text: &str| {
            let failure = session.run(text, &mut Transcript::default()).unwrap_err();
            message_text(&failure.error)
        };
        let script = answer(Session::of_file(), "system(\"ls\")");
        assert!(
            script.contains("Suggestion: start a program as a step"),
            "{script}"
        );
        assert!(!script.contains(";ls"), "{script}");
        for text in [
            "system(\"ls\\npwd\")",
            "system(1)",
            "system()",
            "system(\" \")",
        ] {
            let shown = answer(Session::new(), text);
            assert!(shown.contains("write `;ls` to run"), "{text}: {shown}");
        }
    }

    /// The names are sorted, none is a function of r8, and each example runs.
    #[test]
    fn each_habit_names_what_r8_has() {
        assert!(HABITS.is_sorted_by_key(|(n, _)| n));
        assert!(COMMANDS.is_sorted_by_key(|(n, _)| n));
        let session = session();
        for (n, habit) in HABITS {
            assert!(!FUNCTIONS.contains(&n), "{n}");
            if let Habit::Function { name, example, .. } = habit {
                assert!(FUNCTIONS.contains(&name), "{n}");
                assert!(example.contains(&format!("{name}(")), "{n}");
                assert!(session.runs(example), "{n}: {example}");
            }
        }
    }

    /// Each name is called in a statement of `tests/sessions`, whose test runs
    /// what its refusal suggests.
    #[test]
    fn each_habit_is_typed_in_a_session() {
        let typed = crate::tests::typed();
        for (n, _) in HABITS {
            let calls = |(i, _)| {
                let before: Option<char> = typed[..i].chars().next_back();
                !before.is_some_and(|c| c.is_alphanumeric() || "_.".contains(c))
            };
            let call = format!("{n}(");
            assert!(typed.match_indices(&*call).any(calls), "{n}");
        }
    }

    #[test]
    fn a_call_of_another_language_is_written_as_r8_writes_it() {
        for (text, written) in [
            ("labs |> mutate(double = crp * 2)", "set({double: crp * 2})"),
            ("mutate(labs, a = crp, b = 1)", "set(labs, {a: crp, b: 1})"),
            ("labs |> set(double = crp * 2)", "set({double: crp * 2})"),
            (
                "labs |> summarise(m = mean(crp), by = site)",
                "summarize({m: mean(crp)}, by = site)",
            ),
            ("labs |> arrange(site, crp)", "sort([site, crp])"),
            ("labs |> select(site, crp)", "select([site, crp])"),
            (
                "labs |> sort_values(by = c(\"site\", \"crp\"))",
                "sort(by = [site, crp])",
            ),
            ("labs |> subset(crp > 10)", "filter(crp > 10)"),
            ("labs |> filter(crp = 10)", "filter(crp == 10)"),
            (
                "labs |> filter(crp > 1, age < 50 || age > 60)",
                "filter(crp > 1 && (age < 50 || age > 60))",
            ),
            (
                "labs |> filter(crp > 10, site = \"north\" || age > 60)",
                "filter(crp > 10 && (site == \"north\" || age > 60))",
            ),
            (
                "left_join(labs, sites, by = site)",
                "join(labs, sites, by = site)",
            ),
            ("labs |> full_join(sites)", "join(sites, how = \"full\")"),
            (
                "labs |> full_join(sites, by = join_by(site))",
                "labs |> join(sites, by = site, how = \"full\")",
            ),
            ("x = c(1, 2)", "[1, 2]"),
            // An argument that r8 reads otherwise leaves the example.
            ("labs |> arrange(desc(crp))", "sort(crp, descending = crp)"),
            (
                "labs |> arrange(site, -crp)",
                "sort([site, crp], descending = crp)",
            ),
            (
                "arrange(labs, desc(site), crp)",
                "sort(labs, [site, crp], descending = site)",
            ),
            (
                "labs |> arrange(crp / 2)",
                "labs |> sort([site, crp], descending = crp)",
            ),
            // An argument that r8's function takes by name alone.
            ("distinct(labs, site)", "deduplicate(labs, by = site)"),
            (
                "labs |> pairwise_cor([age, crp], method = \"spearman\")",
                "pairwise_cor([age, crp], coefficient = \"spearman\")",
            ),
            ("labs |> correlate([age, crp])", "pairwise_cor([age, crp])"),
            (
                "labs |> corr([age, crp], use = \"pairwise.complete.obs\")",
                "pairwise_cor([age, crp], skip_missing = true)",
            ),
            (
                "labs |> correlation([age, crp], method = \"spearman\")",
                "pairwise_cor([age, crp], coefficient = \"spearman\")",
            ),
            ("labs |> sort(desc(crp))", "sort(crp, descending = crp)"),
            (
                "labs |> group_by(site)",
                "labs |> summarize({mean_crp: mean(crp)}, by = site)",
            ),
        ] {
            let ran = session().run(text, &mut Transcript::default());
            let message = message_text(&ran.expect_err(text).error);
            // The line in the end, or the call in a sentence.
            assert!(
                message.ends_with(written) || message.contains(&format!("`{written}`")),
                "{text}: {message}"
            );
        }
    }
}

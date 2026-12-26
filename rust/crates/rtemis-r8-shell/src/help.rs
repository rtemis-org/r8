//! The help of the prompt: the functions, the commands, and how a name reads, and
//! for one function its arguments, as the core declares them.

use rtemis_r8::ir::{FieldType, Literal, Logic, ParamDef};
use rtemis_r8::name::{QualifiedName, nearest, sharing_word};
use rtemis_r8::problem::series;
use rtemis_r8::text::{Role, Span, Text};

use crate::call::{FUNCTIONS, Takes, is_required};
use crate::files;
use crate::habits::{Habit, habit};
use crate::session::{SYNTAX, Session};

/// The characters in a line of the help.
const WIDTH: usize = 80;

/// The longest name that shares its line with its explanation.
const NAME_WIDTH: usize = 16;

/// What a function does, and two calls of it over the tables `labs` and `sites`: for
/// a function that takes a table, the regular call, then the call in a pipeline.
struct About {
    name: &'static str,
    does: &'static str,
    examples: [&'static str; 2],
    /// Another form of the call: a sentence on it, and its calls.
    more: Option<(&'static str, &'static [&'static str])>,
}

const fn about(name: &'static str, does: &'static str, examples: [&'static str; 2]) -> About {
    About {
        name,
        does,
        examples,
        more: None,
    }
}

impl About {
    const fn more(self, does: &'static str, calls: &'static [&'static str]) -> About {
        About {
            more: Some((does, calls)),
            ..self
        }
    }
}

/// The functions, in the order in which a session uses them.
const HELP: [About; 14] = [
    about(
        "read_table",
        "reads a CSV, TSV, or Parquet file",
        [
            "labs = read_table(\"labs.csv\")",
            "read_table(\"labs.csv\", na_strings = [\"\", \"NA\", \"unknown\"])",
        ],
    ),
    about(
        "write_table",
        "writes a table to a CSV, TSV, or Parquet file",
        [
            "write_table(labs, \"copy.csv\")",
            "labs |> write_table(\"copy.csv\", overwrite = true)",
        ],
    ),
    about(
        "write",
        "writes a table with its types to an R8 data file (.r8d)",
        [
            "write(labs, \"labs.r8d\")",
            "labs |> write(\"labs.r8d\", overwrite = true)",
        ],
    ),
    about(
        "read",
        "reads a table from an R8 data file (.r8d)",
        [
            "labs = read(\"labs.r8d\")",
            "read(\"labs.r8d\", columns = [\"id\", \"crp\"])",
        ],
    ),
    about(
        "filter",
        "keeps the rows where a condition is true",
        ["filter(labs, crp > 10)", "labs |> filter(crp > 10)"],
    ),
    about(
        "select",
        "keeps the columns that a list names",
        [
            "select(labs, [\"id\", \"crp\"])",
            "labs |> select([\"id\", \"crp\"])",
        ],
    )
    .more(
        "`each()` selects columns by their type or their name:",
        &["labs |> select([\"id\", each(base_type = \"double\")])"],
    ),
    about(
        "drop",
        "leaves out the columns that a list names",
        [
            "drop(labs, [\"age\", \"visit\"])",
            "labs |> drop([\"age\", \"visit\"])",
        ],
    )
    .more(
        "`each()` selects columns by their type or their name:",
        &["labs |> drop(each(starts_with = \"v\"))"],
    ),
    about(
        "rename",
        "gives columns new names",
        [
            "rename(labs, [\"id\", \"crp\"], [\"patient\", \"crp_mg_l\"])",
            "labs |> rename([\"id\", \"crp\"], [\"patient\", \"crp_mg_l\"])",
        ],
    ),
    about(
        "set",
        "adds columns, or replaces them, by calculations",
        [
            "set(labs, {log_crp: log(crp), is_high: crp > 10})",
            "labs |> set({log_crp: log(crp), is_high: crp > 10})",
        ],
    )
    .more(
        "A calculation without a name gives `crp_log`, and `missing` removes a unit:",
        &[
            "labs |> set({log(crp)})",
            "labs |> set(unit = {crp: \"mg/L\", age: missing})",
        ],
    ),
    about(
        "sort",
        "orders the rows",
        [
            "sort(labs, [\"site\", \"crp\"], descending = \"crp\")",
            "labs |> sort([\"site\", \"crp\"], descending = \"crp\")",
        ],
    ),
    about(
        "summarize",
        "computes one row for each group of rows",
        [
            "summarize(labs, {n: n(), mean_age: mean(age)}, by = \"site\")",
            "labs |> summarize({n: n(), mean_age: mean(age)}, by = \"site\")",
        ],
    )
    .more(
        "Without names, `mean(age)` gives the column `age_mean`, and `n()` gives `n`:",
        &[
            "labs |> summarize({n(), mean(age)}, by = \"site\")",
            "labs |> summarize({mean(each(base_type = \"double\"))})",
        ],
    ),
    about(
        "join",
        "adds the columns of another table to the rows with the same key",
        [
            "join(labs, sites, by = \"site\")",
            "labs |> join(sites, by = \"site\")",
        ],
    ),
    about(
        "inspect",
        "shows the type and the first values of each part of a value",
        ["inspect(labs, head = 3)", "labs |> inspect(head = 3)"],
    ),
    about(
        "type_of",
        "gives the type of a value in one line",
        ["type_of(labs)", "labs |> type_of()"],
    ),
];

/// The purpose of `function`, after its name: "keeps the rows where a condition is
/// true".
pub(crate) fn purpose(function: &str) -> &'static str {
    let about = HELP.iter().find(|a| a.name == function);
    about.map_or("", |a| a.does)
}

/// The first example of the help of `function`, without the name that it binds.
pub(crate) fn first_example(function: &str) -> Option<&'static str> {
    let about = HELP.iter().find(|a| a.name == function)?;
    let example = about.examples[0];
    Some(example.strip_prefix("labs = ").unwrap_or(example))
}

/// The first example of `function`, which takes a table, as a pipeline writes it;
/// `None` for a function that takes no table.
pub(crate) fn example(function: &str) -> Option<String> {
    let about = HELP.iter().find(|a| a.name == function)?;
    let arguments = about.examples[0].strip_prefix(&format!("{function}(labs"))?;
    let arguments = arguments.strip_prefix(", ").unwrap_or(arguments);
    Some(format!("labs |> {function}({arguments}"))
}

impl Session {
    /// The help of the function `topic`, or that of the prompt where `topic` is
    /// empty, its headings and the names that it explains in the role
    /// [`Role::Strong`]; the error is the sentence of a topic without help and its
    /// suggestion.
    pub fn help(&self, topic: &str) -> Result<Text, String> {
        // `:help filter()` and `:help "filter"` ask for `filter`.
        let topic = topic.trim().trim_end_matches("()");
        let topic = topic.trim_matches(['"', '`']);
        if topic.is_empty() {
            return Ok(overview());
        }
        if let Some(help) = self.function_help(topic) {
            return Ok(help.text());
        }
        let near = match habit(topic) {
            Some(Habit::Function { name, .. }) => vec![name],
            Some(Habit::Groups) => vec!["summarize", "set"],
            _ => nearest(topic, FUNCTIONS)
                .map_or_else(|| sharing_word(topic, FUNCTIONS), |f| vec![f]),
        };
        let near: Vec<_> = near.iter().map(|f| format!("`:help {f}`")).collect();
        let suggestion = match &near[..] {
            [] => "write `:help` for the functions that have one".to_string(),
            near => format!("write {}", series(near, "or")),
        };
        let topic = SYNTAX.name(topic);
        Err(format!(
            "r8 has no help for {topic}.\n  Suggestion: {suggestion}"
        ))
    }

    /// The parameters of `function` that the shell reads; `None` for no function of it.
    pub(crate) fn arguments_read<'a>(
        &'a self,
        function: &'a str,
    ) -> Option<impl Iterator<Item = &'a ParamDef>> {
        let q = QualifiedName::parse(&format!("R8::{function}")).ok()?;
        let (params, ..) = self.declared(&q)?;
        Some(params.iter().filter(move |p| is_read(function, p)))
    }

    /// `function -> help`: what the function of the shell does, its examples, and its
    /// arguments, for a program that lays them out; `None` for no function of it.
    pub fn function_help(&self, function: &str) -> Option<FunctionHelp> {
        let about = HELP.iter().find(|a| a.name == function)?;
        let q = QualifiedName::parse(&format!("R8::{function}")).ok()?;
        let (params, positional, _) = self.declared(&q)?;
        let (first, rest) = params.split_at(positional.unwrap_or(params.len()));
        let read = |params: &[ParamDef]| {
            let read = params.iter().filter(|p| is_read(function, p));
            read.map(|p| (p.name().to_string(), takes(function, p)))
                .collect()
        };
        Some(FunctionHelp {
            function: about.name,
            about: about.does,
            examples: &about.examples,
            more: about.more,
            by_position: read(first),
            by_name: read(rest),
        })
    }
}

/// The help of a function of the shell, in its parts. A text holds code between
/// backticks.
#[derive(Debug, Clone, PartialEq, Eq)]
#[non_exhaustive]
pub struct FunctionHelp {
    /// The name of the function.
    pub function: &'static str,
    /// What the function does, after its name: "keeps the rows where a condition is
    /// true".
    pub about: &'static str,
    /// Calls of the function, each a statement.
    pub examples: &'static [&'static str],
    /// Another form of the call: a sentence on it, and its calls.
    pub more: Option<(&'static str, &'static [&'static str])>,
    /// The arguments that a call gives by position or by name: the name of each, and
    /// what it takes.
    pub by_position: Vec<(String, String)>,
    /// The arguments that a call gives by name alone.
    pub by_name: Vec<(String, String)>,
}

impl FunctionHelp {
    /// The heading of each group of arguments that has one, and the group.
    pub fn arguments(&self) -> impl Iterator<Item = (&'static str, &[(String, String)])> {
        let groups = [
            ("Arguments, by position or by name:", &self.by_position[..]),
            ("Arguments, by name alone:", &self.by_name),
        ];
        groups.into_iter().filter(|(_, of)| !of.is_empty())
    }

    /// The help as the prompt prints it.
    fn text(&self) -> Text {
        let arguments = self.by_position.iter().chain(&self.by_name);
        let widths = arguments.map(|(name, _)| name.len());
        let widest = widths.filter(|w| *w <= NAME_WIDTH).max().unwrap_or(0);
        let mut out = Page::default();
        out.line(vec![
            Span::new(self.function, Role::Strong),
            Span::new(format!(" {}.", self.about), Role::Plain),
        ]);
        out.plain("");
        for e in self.examples {
            out.plain(&format!("  {e}"));
        }
        if let Some((does, calls)) = self.more {
            out.plain("");
            out.plain(does);
            for e in calls {
                out.plain(&format!("  {e}"));
            }
        }
        for (heading, of) in self.arguments() {
            out.plain("");
            out.heading(heading);
            for (name, takes) in of {
                out.entry(name, widest, takes);
            }
        }
        out.0
    }
}

/// Whether the shell reads the parameter `p` of `function`.
fn is_read(function: &str, p: &ParamDef) -> bool {
    files::is_carried(function, p) && !matches!(Takes::of(p), Takes::Unread)
}

/// What the parameter `p` takes, and what stands for it where a call leaves it
/// out.
pub(crate) fn takes(function: &str, p: &ParamDef) -> String {
    let takes = Takes::of(p);
    let (ty, default, is_optional) = match p {
        ParamDef::Full(p) => (p.ty.as_ref(), p.default.as_deref(), p.decided_default),
        ParamDef::Name(_) => (None, None, false),
    };
    let own = match (&takes, ty) {
        (Takes::Table, _) if p.name() == "x" => "a table, which `|>` can give".to_string(),
        (Takes::Table, _) => "a table".to_string(),
        (Takes::Strings { columns: true }, None) => {
            "a name of a column, an `each()`, or a list of them".to_string()
        }
        (Takes::Strings { columns: true }, _) => {
            "a name of a column or a list of names".to_string()
        }
        (Takes::Strings { .. }, _) => "a string or a list of strings".to_string(),
        (_, Some(FieldType::Character(t))) if t.values.is_some() => {
            let values = t.values.iter().flatten().map(|v| SYNTAX.string(v));
            series(&values.collect::<Vec<_>>(), "or")
        }
        (_, Some(FieldType::Integer(t))) => match t.min {
            Some(min) => format!("a whole number, {min} or more"),
            None => "a whole number".to_string(),
        },
        _ => match takes.form(p.name()) {
            Some((form, _)) => form.to_string(),
            None if matches!(ty, Some(FieldType::Character(_))) => "a string".to_string(),
            None => "`true` or `false`".to_string(),
        },
    };
    let is_optional = is_optional || !is_required(p);
    let own = match meaning(function, p.name()) {
        Some(meaning) => format!("{own}: {meaning}"),
        // A number does not say what it counts, which the core's declaration does.
        None => match (ty, p) {
            (Some(FieldType::Integer(_)), ParamDef::Full(p)) => [
                &own,
                ": ",
                &first_lower(p.description.trim_end_matches('.')),
            ]
            .concat(),
            _ => own,
        },
    };
    match default.filter(|l| **l != Literal::Null) {
        Some(l) => format!("{own}; {} if left out", written(l)),
        None if is_optional && !own.ends_with("if left out") => format!("{own}; optional"),
        _ => own,
    }
}

/// `text` with its first letter in lower case, as it goes on after a colon.
fn first_lower(text: &str) -> String {
    let mut rest = text.chars();
    let first = rest.next().map(|c| c.to_ascii_lowercase());
    first.into_iter().chain(rest).collect()
}

/// What the argument `name` of `function` does, where its name and its form do
/// not say so.
fn meaning(function: &str, name: &str) -> Option<&'static str> {
    Some(match (function, name) {
        ("join", "by") => "the keys; the names that both tables have if left out",
        ("join", "by_y") => "the keys of `y`, where they have other names than in `by`",
        ("join", "relationship") => "how many rows of the other table a row may match",
        ("join", "must_match") => "the tables whose rows must all match, or the join is refused",
        ("join", "suffix_y") => "the end of the new name of a column of `y` whose name `x` has too",
        ("sort", "descending") => "those of `by` that go from high to low",
        ("set" | "summarize", "by") => "the groups; all rows are one group if left out",
        ("set", "unit") => "the units of columns; `unit = {crp: missing}` removes one",
        ("set", "description") => "what columns hold; `description = {crp: missing}` removes it",
        ("set", "of") => {
            "for a column of texts as they were in the file, the column that holds their values"
        }
        ("write_table", "descriptor") => {
            "whether the column types are written too, which `read_table()` then uses"
        }
        ("read", "columns") => "the columns to read; every column if left out",
        ("write" | "write_table", "overwrite") => "whether a file of that name is replaced",
        ("inspect", "head") => "how many values a line shows; 0 shows the types alone",
        ("read_table", "infer_types") => {
            "a column has the type that all its cells fit, that most fit, or is text"
        }
        ("read_table", "na_strings") => "the texts of missing cells",
        ("read_table", "na_strings_in") => "more texts of missing cells, as in {age: \"-99\"}",
        ("read_table", "na_quoted") => {
            "whether a cell in double quotes, such as \"NA\", is read as missing too"
        }
        ("read_table", "keep_text_in") => {
            "the columns whose original texts are kept, those of `crp` in a second column `crp.text`"
        }
        ("read_table", "time_zone") => {
            "the zone of the times that state none, such as \"Europe/Oslo\""
        }
        ("read_table", "descriptor") => {
            "whether the column types of the `.r8h` file beside the file are used, or the path of another `.r8h` file"
        }
        ("read_table", "encoding") => "that of the file; UTF-8 if left out",
        (_, "delimiter") => "the character between two cells; that of the format if left out",
        (_, "format") => "that of the file's name if left out",
        (_, "n_threads") => "the most threads that the work takes",
        (_, "verbosity") => "0 silences the messages",
        _ => return None,
    })
}

/// The constant `l` as r8 writes it.
fn written(l: &Literal) -> String {
    fn logic(l: &Literal) -> Logic {
        match l {
            Literal::Logical(b) => Logic::Bool(*b),
            Literal::Integer(i) => Logic::Integer(*i),
            Literal::Double(x) => Logic::Double(*x),
            Literal::Character(s) => Logic::String((**s).into()),
            Literal::List(items) => Logic::Array(items.iter().map(logic).collect()),
            _ => Logic::Null,
        }
    }
    rtemis_r8::rules::text::text(&logic(l))
}

/// `lead` and the words `text`, in lines of at most [`WIDTH`] characters, of
/// which each but the first begins under the first word.
fn wrapped(lead: &str, text: &str) -> String {
    let mut out = lead.to_string();
    let mut width = lead.len();
    for word in text.split(' ') {
        if width + word.chars().count() > WIDTH && width > lead.len() {
            out.truncate(out.trim_end().len());
            out += &format!("\n{}", " ".repeat(lead.len()));
            width = lead.len();
        }
        out += word;
        out.push(' ');
        width += word.chars().count() + 1;
    }
    out.trim_end().to_string()
}

/// The commands and the keys of the prompt, each with what it does.
const COMMANDS: [(&str, &str); 11] = [
    (":values", "lists the names that hold a value"),
    (":log", "lists the statements that ran"),
    (":save", "writes them to a file, as in `:save clean.r8`"),
    (
        ":run",
        "runs the statements of a file, as in `:run clean.r8`",
    ),
    (":quit", "ends r8, as Ctrl-D does"),
    (
        "Enter",
        "runs the statement, or starts a line where it goes on",
    ),
    ("Option+Enter", "or Alt+Enter, starts a new line"),
    ("Tab", "completes a word, or lists what can stand there"),
    ("?", "asks for help; Backspace at an empty line goes back"),
    (
        ";",
        "goes to the system's shell; Backspace at an empty line goes back",
    ),
    (
        "Ctrl-C",
        "clears the line, or stops the statement that runs",
    ),
];

fn overview() -> Text {
    let mut out = Page::default();
    out.heading("Read a table, then give it to a function with `|>`:");
    out.plain("  labs = read_table(\"labs.csv\")");
    out.plain("  labs |> filter(crp > 10) |> sort(\"crp\")");
    out.plain("");
    out.heading("Functions, of which `:help filter`, or `?filter` for short, explains one:");
    for a in &HELP {
        out.entry(a.name, 11, a.does);
    }
    out.plain("");
    out.plain("In a calculation, `crp` is a column, and `@limit` is your value named `limit`.");
    out.plain("A cell without a value is `missing`, and `is_missing(crp)` tests for it.");
    out.plain("");
    out.heading("Commands:");
    for (name, does) in COMMANDS {
        out.entry(name, 12, does);
    }
    out.0
}

/// The lines of a help, whose headings and names a terminal shows in bold
/// ([`Role::Strong`]).
#[derive(Default)]
struct Page(Text);

impl Page {
    fn line(&mut self, spans: Vec<Span>) {
        self.0.lines.push(spans.into());
    }

    fn plain(&mut self, text: &str) {
        self.line(vec![Span::new(text, Role::Plain)]);
    }

    fn heading(&mut self, text: &str) {
        self.line(vec![Span::new(text, Role::Strong)]);
    }

    /// `name` in a column of `widest` characters, and the words `text` after it, below
    /// a longer name.
    fn entry(&mut self, name: &str, widest: usize, text: &str) {
        let is_apart = name.len() > widest;
        if is_apart {
            let name = Span::new(name, Role::Strong);
            self.line(vec![Span::new("  ", Role::Plain), name]);
        }
        let shown = if is_apart { "" } else { name };
        let lead = format!("  {shown:widest$}  ");
        let text = wrapped(&lead, text);
        for (i, line) in text.lines().enumerate() {
            match line.strip_prefix("  ").and_then(|l| l.strip_prefix(name)) {
                Some(rest) if i == 0 && !is_apart => self.line(vec![
                    Span::new("  ", Role::Plain),
                    Span::new(name, Role::Strong),
                    Span::new(rest, Role::Plain),
                ]),
                _ => self.plain(line),
            }
        }
    }
}

/// Each example over the example files of `tests/sessions/files`, in the order of
/// a session.
#[cfg(test)]
pub(crate) fn examples() -> Vec<&'static str> {
    (HELP.iter())
        .flat_map(|a| {
            a.examples
                .iter()
                .chain(a.more.map_or(&[][..], |(_, c)| c))
                .copied()
        })
        .collect()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn each_function_has_help_within_a_screen() {
        let mut names = HELP.map(|a| a.name);
        names.sort_unstable();
        assert_eq!(names, FUNCTIONS);
        let session = Session::new();
        for topic in FUNCTIONS.iter().chain(&[""]) {
            let text = session.help(topic).expect("a help").to_string();
            // `join()` takes ten arguments, and `read_table()` thirteen; the overview
            // lists every function and command.
            let most = match *topic {
                "read_table" => 39,
                "join" => 36,
                "" => 35,
                _ => 30,
            };
            assert!(
                text.lines().count() <= most,
                "{topic}: {}",
                text.lines().count()
            );
            for line in text.lines() {
                assert!(line.chars().count() <= WIDTH, "{topic}: {line}");
            }
        }
    }

    #[test]
    fn the_help_of_a_function_states_its_declaration() {
        let session = Session::new();
        let help = session.help("filter").expect("a help");
        let text = help.to_string();
        for line in [
            "filter keeps the rows where a condition is true.",
            "  filter(labs, crp > 10)",
            "  labs |> filter(crp > 10)",
            "  x          a table, which `|>` can give",
            "  rule       a condition on the columns",
            "  n_threads  a whole number, 1 or more: the most threads that the work takes;",
            "  verbosity  a whole number, 0 or more: 0 silences the messages; 1 if left out",
        ] {
            assert!(text.lines().any(|l| l == line), "{line}\n{text}");
        }
        let strong = help.lines.iter().flat_map(|l| &l.spans);
        let strong = strong.filter(|s| s.role == Role::Strong).map(|s| &*s.text);
        assert_eq!(
            strong.collect::<Vec<_>>(),
            [
                "filter",
                "Arguments, by position or by name:",
                "x",
                "rule",
                "Arguments, by name alone:",
                "n_threads",
                "verbosity"
            ]
        );
        assert_eq!(session.help("\"filter\""), session.help("filter()"));
    }

    #[test]
    fn a_function_of_a_table_shows_its_call_then_the_pipeline() {
        for a in HELP.iter().filter(|a| !a.name.starts_with("read")) {
            let [call, pipeline] = a.examples;
            assert!(call.starts_with(&format!("{}(labs", a.name)), "{call}");
            let piped = example(a.name).expect("an example");
            // The second call of a writer writes the file of the first again.
            let piped = match a.name {
                "write" | "write_table" => piped.replace(')', ", overwrite = true)"),
                _ => piped,
            };
            assert_eq!(pipeline, piped);
        }
        assert_eq!(example("read_table"), None);
    }

    #[test]
    fn a_topic_without_help_names_the_nearest() {
        let session = Session::new();
        for (topic, expected) in [
            ("fitler", "write `:help filter`"),
            ("arrange", "write `:help sort`"),
            ("group_by", "write `:help summarize` or `:help set`"),
            ("plot", "write `:help` for the functions that have one"),
        ] {
            let text = session.help(topic).expect_err(topic);
            assert!(text.ends_with(expected), "{text}");
        }
    }
}

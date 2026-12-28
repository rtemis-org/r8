//! The commands beside the statements, such as `:help` and `:values`, which each host
//! reads before it runs a text.

use rtemis_r8::name::nearest;
use rtemis_r8::problem::series;

use crate::habits::{command, leaving};
use crate::help::name_of;
use crate::session::SYNTAX;
use crate::{FunctionHelp, HelpText, Session};

/// The commands that begin with `:`.
const COMMANDS: [&str; 12] = [
    ":help",
    ":values",
    ":view",
    ":log",
    ":save",
    ":run",
    RERUN_ALL,
    ":hash",
    ":title",
    ":reset",
    ":distributions",
    ":quit",
];

/// The command before a statement whose workflows run each step again.
pub(crate) const RERUN_ALL: &str = ":rerun-all";

/// A command, which is no statement.
///
/// The arguments of [`Command::View`], [`Command::Save`], [`Command::Run`], and
/// [`Command::Hash`] are as the user wrote them, empty where there are none:
/// [`Session::view()`], [`Session::save()`], [`Session::run_file()`], and
/// [`Session::hash_file()`] read them.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[non_exhaustive]
pub enum Command<'a> {
    /// `:help filter`, or `?filter` for short.
    Help {
        /// The topic, empty for `:help` and `?`.
        topic: &'a str,
        /// Whether the question is `?`.
        by_mark: bool,
    },
    /// `help(filter)` or `help("filter")`, as R writes the question.
    HelpOfR(&'a str),
    /// `:values`: the names and their values.
    Values,
    /// `:view labs`: shows a table in a view of its own, such as a tab of an editor.
    View(&'a str),
    /// `:log`: the statements that ran.
    Log,
    /// `:save clean.r8`: writes the statements to a file.
    Save(&'a str),
    /// `:run clean.r8`: runs the statements of a file.
    Run(&'a str),
    /// `:rerun-all bam = align(reads)`: runs the statement, and each step of its workflows
    /// again, by [`Session::rerun_all()`].
    RerunAll(&'a str),
    /// `:hash clean.r8`: records a file as it is.
    Hash(&'a str),
    /// `:title Cleaning of the labs`: the title of the session, which [`Session::set_title()`]
    /// reads.
    Title(&'a str),
    /// `:reset`: starts the session over, by [`Session::reset()`].
    Reset,
    /// `:distributions on`: whether the header of a printed table holds a plot of each
    /// column. The argument is as the user wrote it, and [`Session::set_plots()`] reads it.
    Distributions(&'a str),
    /// `:quit`: ends r8.
    Quit,
    /// A text that starts with `:` and names no command.
    Unknown(&'a str),
}

impl<'a> Command<'a> {
    /// `text -> command`: the command that `text` is; `None` for statements.
    pub fn of(text: &'a str) -> Option<Command<'a>> {
        let text = text.trim();
        if let Some(topic) = text.strip_prefix('?') {
            let topic = topic.trim_start_matches('?').trim();
            return Some(Command::Help {
                topic,
                by_mark: true,
            });
        }
        if !text.starts_with(':') {
            return topic_of_r(text).map(Command::HelpOfR);
        }
        let (name, arguments) = text.split_once(char::is_whitespace).unwrap_or((text, ""));
        let arguments = arguments.trim();
        Some(match name {
            ":help" => Command::Help {
                topic: arguments,
                by_mark: false,
            },
            ":view" => Command::View(arguments),
            ":save" => Command::Save(arguments),
            ":run" => Command::Run(arguments),
            RERUN_ALL => Command::RerunAll(arguments),
            ":hash" => Command::Hash(arguments),
            ":distributions" => Command::Distributions(arguments),
            ":title" => Command::Title(arguments),
            ":values" if arguments.is_empty() => Command::Values,
            ":log" if arguments.is_empty() => Command::Log,
            ":reset" if arguments.is_empty() => Command::Reset,
            ":quit" if arguments.is_empty() => Command::Quit,
            _ => Command::Unknown(text),
        })
    }

    /// `(command, session) -> help`: the help of the one function that the command asks for, in
    /// its parts, for a host that shows it as a page; `None` where the answer is a text.
    pub fn function_help(&self, session: &Session) -> Option<FunctionHelp> {
        match self {
            Command::Help { topic, .. } => session.function_help(name_of(topic)),
            _ => None,
        }
    }

    /// `(command, session) -> help`: the help that the command asks for, or the message
    /// that corrects the command; `None` for a command that the host carries out.
    pub fn help(&self, session: &Session) -> Option<Result<HelpText, String>> {
        Some(match *self {
            Command::Help { topic, by_mark } => session.help(topic).map_err(|text| match by_mark {
                // The suggestion asks as the user did.
                true => text.replace(":help ", "?").replace(":help", "?"),
                false => text,
            }),
            Command::HelpOfR(topic) => {
                let topic = session.help(topic).map_or("", |_| topic);
                Err(format!(
                    "The help must be asked for with `?`.\n  Suggestion: ?{topic}"
                ))
            }
            Command::Unknown(text) => Err(unknown(text)),
            Command::RerunAll(text) if text.is_empty() || Command::of(text).is_some() => {
                Err(format!(
                    "`{RERUN_ALL}` must stand before a statement.\n  \
                     Suggestion: write `{RERUN_ALL} x = f(a)`, where `f` is a workflow"
                ))
            }
            _ => return None,
        })
    }
}

impl Command<'_> {
    /// `(command, place) -> message`: the refusal of a command that r8 at a terminal alone
    /// carries out, by a host at `place`, such as `on a web page`.
    pub fn at_terminal_text(&self, place: &str) -> String {
        let name = match *self {
            Command::View(table) => {
                let table = if table.is_empty() { "labs" } else { table };
                return format!(
                    "`:view` must be run in a terminal of VS Code, not {place}.\n  \
                     Suggestion: write `{table}` to show the table here"
                );
            }
            // The program that shows a notebook starts its session over.
            Command::Reset => {
                return format!(
                    "`:reset` must be run in r8 at a terminal, not {place}.\n  \
                     Suggestion: choose Restart Kernel in the notebook, which starts r8 again"
                );
            }
            Command::Help { .. } | Command::HelpOfR(_) => ":help",
            Command::Values => ":values",
            Command::Log => ":log",
            Command::Save(_) => ":save",
            Command::Run(_) => ":run",
            Command::RerunAll(_) => RERUN_ALL,
            Command::Hash(_) => ":hash",
            Command::Title(_) => ":title",
            Command::Distributions(_) => ":distributions",
            Command::Quit => ":quit",
            Command::Unknown(text) => text,
        };
        format!("`{name}` must be run in r8 at a terminal, not {place}.")
    }
}

/// The message that corrects `text`, which starts with `:` and is no command.
fn unknown(text: &str) -> String {
    let (name, arguments) = text.split_once(char::is_whitespace).unwrap_or((text, ""));
    if COMMANDS.contains(&name) {
        let given = arguments.trim();
        return format!(
            "`{name}` must stand alone, not before `{given}`.\n  Suggestion: write `{name}`"
        );
    }
    let near = command(name).or_else(|| nearest(name, COMMANDS));
    let suggestion = match near {
        Some(":quit") => leaving(false).text(SYNTAX),
        // The topic, the table, the name of the file, the title, or the state stands after
        // these.
        Some(
            near @ (":help" | ":run" | RERUN_ALL | ":hash" | ":save" | ":title" | ":view"
            | ":distributions"),
        ) => {
            format!("write `{}`", text.replacen(name, near, 1))
        }
        Some(near) => format!("write `{near}`"),
        None => format!(
            "write {}",
            series(&COMMANDS.map(|c| format!("`{c}`")), "or")
        ),
    };
    format!("r8 has no command `{name}`.\n  Suggestion: {suggestion}")
}

/// The topic of `help(filter)` or `help("filter")`.
fn topic_of_r(text: &str) -> Option<&str> {
    let topic = text.strip_prefix("help(")?.strip_suffix(')')?;
    let topic = topic.trim().trim_matches(['"', '`']);
    let is_name = |c: char| c.is_alphanumeric() || matches!(c, '_' | '.' | ':');
    topic.chars().all(is_name).then_some(topic)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_text_is_a_command_or_statements() {
        let mark = |topic| Command::Help {
            topic,
            by_mark: true,
        };
        let help = |topic| Command::Help {
            topic,
            by_mark: false,
        };
        for (text, command) in [
            (":help", Some(help(""))),
            (" :help  filter \n", Some(help("filter"))),
            (":helpful", Some(Command::Unknown(":helpful"))),
            ("?", Some(mark(""))),
            ("? filter", Some(mark("filter"))),
            ("??filter", Some(mark("filter"))),
            ("filter?", None),
            ("help(filter)", Some(Command::HelpOfR("filter"))),
            ("help(\"filter\")", Some(Command::HelpOfR("filter"))),
            ("help()", Some(Command::HelpOfR(""))),
            ("help(a, b)", None),
            ("help = 1", None),
            (":values", Some(Command::Values)),
            (":values a", Some(Command::Unknown(":values a"))),
            (":view", Some(Command::View(""))),
            (":view labs |> f()", Some(Command::View("labs |> f()"))),
            (":log", Some(Command::Log)),
            (":log 2", Some(Command::Unknown(":log 2"))),
            (":save", Some(Command::Save(""))),
            (":save a.r8 high", Some(Command::Save("a.r8 high"))),
            (":title", Some(Command::Title(""))),
            (":title The labs", Some(Command::Title("The labs"))),
            (":reset", Some(Command::Reset)),
            (":reset a", Some(Command::Unknown(":reset a"))),
            (":run", Some(Command::Run(""))),
            (":run\ta.r8", Some(Command::Run("a.r8"))),
            (":hash a.r8", Some(Command::Hash("a.r8"))),
            (":rerun-all x = f(a)", Some(Command::RerunAll("x = f(a)"))),
            (":distributions", Some(Command::Distributions(""))),
            (":distributions on", Some(Command::Distributions("on"))),
            (":quit", Some(Command::Quit)),
            (":", Some(Command::Unknown(":"))),
            (";ls", None),
            ("a = 1", None),
            ("", None),
        ] {
            assert_eq!(Command::of(text), command, "{text}");
        }
    }

    #[test]
    fn a_question_without_help_is_corrected_in_its_own_form() {
        for (text, expected) in [
            ("?fitler", "write `?filter`"),
            ("?plot", "write `?draw_scatter`"),
            ("?regress", "write `?` for the functions that have one"),
            (":help fitler", "write `:help filter`"),
            ("help(filter)", "Suggestion: ?filter"),
            ("help(regress)", "Suggestion: ?"),
            (
                ":qit",
                "no command `:qit`.\n  Suggestion: leave r8 with `:quit`, or Ctrl-D",
            ),
            (":exit", "leave r8 with `:quit`, or Ctrl-D"),
            (":ls", "write `:values`"),
            (":?", "write `:help`"),
            (":hlep filter", "write `:help filter`"),
            (":distribution on", "write `:distributions on`"),
            (":source clean.r8", "write `:run clean.r8`"),
            (":hahs clean.r8", "write `:hash clean.r8`"),
            (":restart", "write `:reset`"),
            (":tilte The labs", "write `:title The labs`"),
            (":veiw labs", "write `:view labs`"),
            (
                ":values a",
                "`:values` must stand alone, not before `a`.\n  Suggestion: write `:values`",
            ),
            (
                ":plot",
                "write `:help`, `:values`, `:view`, `:log`, `:save`, `:run`, `:rerun-all`, `:hash`, `:title`, `:reset`, `:distributions`, or `:quit`",
            ),
        ] {
            let command = Command::of(text).expect(text);
            let answer = command.help(&Session::new()).expect(text);
            let message = answer.expect_err(text);
            assert!(message.ends_with(expected), "{message}");
        }
        assert!(Command::Values.help(&Session::new()).is_none());
        // A page shows the help of a function alone, and no correction.
        for (text, function) in [
            ("?filter", Some("filter")),
            ("??mean()", Some("mean")),
            (":help \"sort\"", Some("sort")),
            ("?", None),
            ("?fitler", None),
            ("help(filter)", None),
        ] {
            let help = Command::of(text).and_then(|c| c.function_help(&Session::new()));
            assert_eq!(help.map(|h| h.function), function, "{text}");
        }
    }
}

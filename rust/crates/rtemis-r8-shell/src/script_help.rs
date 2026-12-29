//! The help of a script, which `r8 study.r8 --help` prints: what its block `metadata` says of
//! it, and the arguments that it takes. The text is read, and none of it runs.

use rtemis_r8::ir::FieldType;
use rtemis_r8::ir::notation::notation;
use rtemis_r8::layout::display_width;
use rtemis_r8::message::cut_text;
use rtemis_r8_lang::{Rationale, ScriptArgument, StatementKind, parse, shown};
use rtemis_r8_parser::{Mode, Token, Tokens};

use crate::arguments::required;
use crate::block::{Block, EITHER, TITLE};
use crate::script::quoted;
use crate::session::{Failure, SYNTAX, Session};

/// The word after a script that asks for its help.
const HELP: &str = "--help";

/// The spaces before the description of an argument.
const INDENT: usize = 6;

/// `words -> whether`: whether `words`, those after the file of a script in a command, ask for
/// its help. The word counts wherever it stands, also beside a wrong argument. The grammar
/// refuses an argument of the name `help`.
pub fn asks_help(words: &[String]) -> bool {
    words.iter().any(|w| w == HELP)
}

/// `(text, command, file, width) -> help`: the help of the script `text`, which `command`, `r8`
/// or `:run`, runs by the name `file`, in lines of at most `width` columns: the title and the
/// question or the goal of its block `metadata`, the form of the command, and each argument of
/// its block `args` with its type, its unit, its default, and its description. The lines of
/// `///` stay out, since they are for a reader of the script. A default that goes past the line
/// is cut.
///
/// No statement runs, and no file of a default is read. The error is that of a text that cannot
/// be read, or of an argument whose type no argument takes.
pub fn script_help(
    text: &str,
    command: &str,
    file: &str,
    width: usize,
) -> Result<String, Box<Failure>> {
    let session = Session::of_file();
    let script = parse(text).map_err(|e| Box::new(session.syntax_failure(&e, text)))?;
    let (mut block, mut arguments) = (None, &[][..]);
    for s in script.statements() {
        match s.kind() {
            StatementKind::Metadata(record) => block = Some(Block::new(record, false)),
            StatementKind::Arguments(of) => arguments = of,
            _ => {}
        }
    }
    let of_script = |name: &str| block.as_ref().and_then(|b| b.string_of(name));
    let mut parts = Vec::new();
    let about = [TITLE].iter().chain(&EITHER);
    let about: Vec<_> = about
        .filter_map(|name| of_script(name))
        .flat_map(|text| lines(text, width, 0))
        .collect();
    if !about.is_empty() {
        parts.push(about.join("\n"));
    }
    let mut usage = format!("Usage: {command} {}", shown(&quoted(file)));
    if arguments.is_empty() {
        parts.push(usage);
        parts.push(format!("{} takes no arguments.", shown(file)));
    } else {
        let mut listed = vec!["Arguments:".to_string()];
        let mut has_default = false;
        for a in arguments {
            let p = a.parameter();
            let ty = session.argument_type(a);
            let ty = ty.map_err(|refused| Box::new(refused.failure(text)))?;
            match p.default() {
                Some(_) => has_default = true,
                None => {
                    let value = match required(&ty) {
                        FieldType::File { .. } | FieldType::Directory { .. } => "PATH",
                        _ => "VALUE",
                    };
                    usage += &format!(" --{}={value}", p.name().name());
                }
            }
            listed.push(cut_text(&shown(&declared(a, &ty, text)), width));
            listed.extend(lines(a.description().unwrap_or_default(), width, INDENT));
        }
        if has_default {
            usage += " [--NAME=VALUE]...";
        }
        parts.extend([usage, listed.join("\n")]);
    }
    if command == "r8" {
        let more = "`r8 --help` lists the options that stand before the file.";
        parts.extend(lines(more, width, 0));
    }
    Ok(parts.join("\n\n"))
}

/// `  --cutoff: double (mg/L) = 0.5`, the argument `a` of `text`, whose type is `ty`.
fn declared(a: &ScriptArgument, ty: &FieldType, text: &str) -> String {
    let p = a.parameter();
    let mut out = format!("  --{}: {}", p.name().name(), notation(ty, SYNTAX));
    if let Some(unit) = a.unit() {
        out += &format!(" ({unit})");
    }
    if let Some(v) = p.default() {
        let written = &text[v.span().start as usize..v.span().end as usize];
        out += &format!(" = {}", on_one_line(written));
    }
    out
}

/// The paragraphs of `text` in lines of at most `width` columns, each after `indent` spaces. A
/// longer word has a line of its own.
fn lines(text: &str, width: usize, indent: usize) -> Vec<String> {
    let mut lines = Vec::new();
    for paragraph in Rationale::paragraphs(text) {
        let mut line = String::new();
        for word in shown(&paragraph).split_whitespace() {
            if !line.is_empty() && indent + display_width(&line) + 1 + display_width(word) > width {
                lines.push(std::mem::take(&mut line));
            }
            if !line.is_empty() {
                line.push(' ');
            }
            line += word;
        }
        lines.push(line);
    }
    lines.iter().map(|l| format!("{:indent$}{l}", "")).collect()
}

/// `text`, a value of r8, on one line: without its comments, and without a comma before a
/// closing bracket.
fn on_one_line(text: &str) -> String {
    let Ok(mut tokens) = Tokens::new(text, Mode::Statements) else {
        return text.to_string();
    };
    let mut out = String::new();
    let mut end = None;
    loop {
        let (token, at) = tokens.next();
        if token == Token::End {
            return out;
        }
        let is_closing = [")", "]", "}"].iter().any(|p| token.is(p));
        if is_closing && out.ends_with(',') {
            out.pop();
        }
        let is_apart = end.is_some_and(|end| end < at.start);
        if is_apart && !is_closing && !out.ends_with(['(', '[', '{']) {
            out.push(' ');
        }
        out += &text[at.start as usize..at.end as usize];
        end = Some(at.end);
    }
}

#[cfg(test)]
mod tests {
    use super::{asks_help, on_one_line, script_help};
    use crate::message_text;

    fn help(text: &str) -> String {
        script_help(text, "r8", "study.r8", 60).unwrap_or_else(|f| panic!("{}", f.error.headline))
    }

    #[test]
    fn a_script_states_what_it_is_and_what_it_takes() {
        let text = "metadata {\n  title: \"CRP by site\",\n  question: \"Does CRP differ between the \
                    sites of the trial, in adults and in children?\",\n}\nargs {\n  /// One row for each \
                    patient.\n  #[description(\"The laboratory values, one row for each patient at the \
                    first visit.\")]\n  labs: File,\n  #[description(\"The lowest CRP that counts as \
                    high.\")]\n  #[unit(\"mg/L\")]\n  cutoff: double = 0.5,\n  sites: Array<string> = \
                    [\n    \"north\", # The first.\n    \"east\",\n  ],\n  n: integer(min = 1),\n  \
                    plot: File = File(\"/nowhere/plot.R\"),\n}\nmissing_name\n";
        assert_eq!(
            help(text),
            "CRP by site\n\
             Does CRP differ between the sites of the trial, in adults\n\
             and in children?\n\
             \n\
             Usage: r8 study.r8 --labs=PATH --n=VALUE [--NAME=VALUE]...\n\
             \n\
             Arguments:\n\
             \x20 --labs: File\n\
             \x20     The laboratory values, one row for each patient at the\n\
             \x20     first visit.\n\
             \x20 --cutoff: double (mg/L) = 0.5\n\
             \x20     The lowest CRP that counts as high.\n\
             \x20 --sites: Array<string> = [\"north\", \"east\"]\n\
             \x20 --n: integer(min = 1)\n\
             \x20 --plot: File = File(\"/nowhere/plot.R\")\n\
             \n\
             `r8 --help` lists the options that stand before the file."
        );
    }

    #[test]
    fn a_script_without_arguments_says_so() {
        let end = "study.r8 takes no arguments.\n\n\
                   `r8 --help` lists the options that stand before the file.";
        assert_eq!(help("x = 1"), format!("Usage: r8 study.r8\n\n{end}"));
        assert_eq!(
            help("metadata { goal: \"A model.\" }\nargs {}"),
            format!("A model.\n\nUsage: r8 study.r8\n\n{end}")
        );
        let of_prompt = script_help("x = 1", ":run", "my study.r8", 60);
        assert_eq!(
            of_prompt.unwrap_or_else(|_| panic!("a help")),
            "Usage: :run \"my study.r8\"\n\nmy study.r8 takes no arguments."
        );
    }

    /// Every line stays within the width, which a word alone can pass.
    #[test]
    fn a_long_default_is_cut_at_the_end_of_the_line() {
        let sites: Vec<_> = (1..=40).map(|i| format!("\"site {i}\"")).collect();
        let text = format!("args {{ sites: Array<string> = [{}] }}", sites.join(", "));
        let help = help(&text);
        let line = help
            .lines()
            .find(|l| l.contains("--sites:"))
            .expect("a line");
        assert_eq!(line.chars().count(), 60, "{line}");
        assert!(
            line.starts_with("  --sites: Array<string> = [\"site 1\", ") && line.ends_with("...")
        );
    }

    #[test]
    fn a_text_that_cannot_be_read_gives_the_error_of_its_run() {
        for (text, stated) in [
            ("args { a: integer = }", "must go on with a value"),
            (
                "args { since: date }",
                "The type of the argument `since` must be",
            ),
            // No argument is sensitive: a command line shows its value to other users.
            (
                "args {\n  #[sensitive]\n  key: string = \"abc\"\n}",
                "`sensitive`",
            ),
        ] {
            let Err(failure) = script_help(text, "r8", "study.r8", 60) else {
                panic!("{text}")
            };
            let message = message_text(&failure.error);
            assert!(message.contains(stated), "{message}");
        }
    }

    #[test]
    fn the_word_alone_asks_for_the_help() {
        let words = |of: &[&str]| of.iter().map(|w| w.to_string()).collect::<Vec<_>>();
        assert!(asks_help(&words(&["--a=1", "--help"])));
        assert!(!asks_help(&words(&["--help=true", "--a=--help", "help"])));
    }

    #[test]
    fn a_value_stands_on_one_line() {
        for (text, line) in [
            ("[\n  1, # One.\n  2,\n]", "[1, 2]"),
            ("File(\n  \"a  b.R\",\n)", "File(\"a  b.R\")"),
            ("-1.5", "-1.5"),
            ("[]", "[]"),
        ] {
            assert_eq!(on_one_line(text), line);
        }
    }
}

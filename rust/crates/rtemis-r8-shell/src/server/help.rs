//! The help of a function or of an argument as an editor shows it at the pointer: in the
//! editor's own colors where it takes HTML inside Markdown, and in Markdown alone
//! elsewhere.

use rtemis_r8_shell::{
    ArgumentHelp, FunctionHelp, HelpPart, Highlight, code_parts, highlight_tokens,
};

/// The variables of VS Code's themes that color the parts of a help: the colors of the
/// terminal, where the help of r8's prompt has the same ones. The colors of the script
/// itself have no variable.
const FUNCTION: &str = "terminal-ansiBlue";
const ARGUMENT: &str = "terminal-ansiYellow";
const STRING: &str = "terminal-ansiGreen";
const NUMBER: &str = "terminal-ansiCyan";
const MUTED: &str = "descriptionForeground";

/// The arguments that the help at the pointer shows of a function with more than six
/// beside `verbosity`: the required ones and those that a script gives most. The whole
/// list is behind the link.
const MOST_USED: [(&str, &[&str]); 3] = [
    (
        "read_table",
        &[
            "file",
            "infer_types",
            "na_strings",
            "na_strings_in",
            "format",
            "delimiter",
        ],
    ),
    ("join", &["x", "y", "by", "by_y", "how", "relationship"]),
    ("set", &["x", "values", "by", "unit", "description"]),
];

/// `help` in HTML inside Markdown, short, since an editor gives the text at the pointer a
/// fraction of its height: the function, what it does, and a link that opens what is left
/// out here; its usage; its examples; and its arguments in three columns.
pub fn function_in_html(help: &FunctionHelp) -> String {
    let name = help.function;
    let shown = MOST_USED.iter().find(|(f, _)| *f == name).map(|(_, a)| *a);
    let link = match shown {
        Some(_) => format!("All {} arguments", help.arguments.len()),
        None => "Open the help".to_string(),
    };
    let is_shown = |a: &&ArgumentHelp| shown.is_none_or(|s| s.contains(&&*a.name));
    // The argument of the command is the JSON list `["sort"]`, encoded for a link.
    let mut out = format!(
        "{}&nbsp;&nbsp; [{link}](command:r8.openHelp?%5B%22{name}%22%5D)\n\n",
        head(help)
    );
    out += &format!("{}\n\n{}", usage(help, shown), examples(help));
    out + "\n\n" + &table(help.arguments.iter().filter(is_shown), "&nbsp;")
}

/// The whole `help` in HTML, for a page of its own.
pub fn page(help: &FunctionHelp) -> String {
    format!(
        "<p>{}</p>\n{}\n{}\n<p><strong>Returns</strong>&nbsp; {}</p>\n{}",
        head(help),
        usage(help, None),
        examples(help),
        text(&help.returns),
        table(help.arguments.iter(), ""),
    )
}

/// The function and what it does.
fn head(help: &FunctionHelp) -> String {
    let name = colored(FUNCTION, help.function);
    format!("<strong>{name}</strong>&nbsp; {}", text(&help.about))
}

/// The call with its arguments and their defaults, those of `shown` alone where it is
/// given ([`FunctionHelp::usage()`]).
fn usage(help: &FunctionHelp, shown: Option<&[&str]>) -> String {
    let parts = help.usage(shown).into_iter().flatten();
    let parts = parts.map(|(part, text)| match part {
        HelpPart::Function => colored(FUNCTION, &html(&text)),
        HelpPart::Argument => colored(ARGUMENT, &html(&text)),
        HelpPart::Muted => colored(MUTED, &html(&text)),
        HelpPart::Code(h) => highlighted(h, &text),
        _ => html(&text),
    });
    let call = code(&parts.collect::<String>());
    format!("<p><strong>Usage</strong>&nbsp; {call}</p>")
}

/// The examples, and those of another form of the call after a sentence on it.
fn examples(help: &FunctionHelp) -> String {
    let mut out = format!(
        "<p><strong>Examples</strong></p>\n\n{}",
        block(help.examples)
    );
    if let Some((does, calls)) = help.more {
        out += &format!("\n\n<p>{}</p>\n\n{}", text(does), block(calls));
    }
    out
}

/// The help of one argument in HTML.
pub fn argument_in_html(help: &ArgumentHelp) -> String {
    table(std::iter::once(help), "")
}

/// `arguments` in three columns: the name; what it means and, under that, what it takes;
/// and `required`, the default, or `optional`. Those by name alone follow a heading after `indent`,
/// the space that the editor puts before a name in the font of code.
fn table<'a>(arguments: impl Iterator<Item = &'a ArgumentHelp>, indent: &str) -> String {
    let mut out = String::from("<table><tbody>");
    let arguments: Vec<_> = arguments.collect();
    let mut has_heading = arguments.len() == 1;
    // A cell stands in the middle of its row, so a second line holds the name and the
    // right column beside the first one.
    for a in arguments {
        if a.is_by_name_alone && !has_heading {
            has_heading = true;
            let heading = colored(MUTED, "Only by name");
            out += &format!("<tr><td colspan=\"3\">{indent}{heading}</td></tr>");
        }
        let right = match &a.default {
            Some(value) => format!("{} {}", colored(MUTED, "default"), code(&r8(value))),
            None if a.is_required => colored(MUTED, "required"),
            None => colored(MUTED, "optional"),
        };
        out += &format!(
            "<tr><td><strong>{}</strong>&nbsp;&nbsp;<br>&nbsp;</td><td>{}<br>{}</td><td align=\"right\">&nbsp;&nbsp;{right}<br>&nbsp;</td></tr>",
            code(&colored(ARGUMENT, &a.name)),
            text(&a.meaning),
            match a.takes.is_empty() {
                true => "&nbsp;".to_string(),
                false => colored(MUTED, &text(&a.takes)),
            },
        );
    }
    out + "</tbody></table>"
}

fn colored(variable: &str, html: &str) -> String {
    format!("<span style=\"color:var(--vscode-{variable});\">{html}</span>")
}

fn code(html: &str) -> String {
    format!("<code>{html}</code>")
}

/// Statements of r8 in their colors, each on a line.
fn block(statements: &[&str]) -> String {
    let lines: Vec<_> = statements.iter().map(|s| r8(s)).collect();
    format!("<pre>{}</pre>", lines.join("\n"))
}

/// `text`, a piece of r8, in its colors.
fn r8(text: &str) -> String {
    let parts = highlight_tokens(text).into_iter();
    parts.map(|(part, text)| highlighted(part, text)).collect()
}

fn highlighted(part: Highlight, text: &str) -> String {
    let html = html(text);
    match part {
        Highlight::Function => colored(FUNCTION, &html),
        Highlight::String => colored(STRING, &html),
        Highlight::Number | Highlight::Constant => colored(NUMBER, &html),
        Highlight::SessionValue => colored(ARGUMENT, &html),
        _ => html,
    }
}

/// A text of the help, its code between backticks in the font of code.
fn text(text: &str) -> String {
    let parts = code_parts(text);
    let parts = parts.map(|(is_code, part)| match is_code {
        true => code(&r8(part)),
        false => html(part),
    });
    parts.collect()
}

fn html(text: &str) -> String {
    text.replace('&', "&amp;")
        .replace('<', "&lt;")
        .replace('>', "&gt;")
        .replace('"', "&quot;")
}

/// `help` in Markdown: its usage and its examples in blocks of code, and its arguments in lists.
pub fn function_in_markdown(help: &FunctionHelp) -> String {
    let block = |calls: &[&str]| format!("```r8\n{}\n```\n", calls.join("\n"));
    let mut out = format!(
        "**{}** {}\n\n",
        escaped(help.function),
        escaped(&help.about)
    );
    let usage = help.usage(None).into_iter().flatten();
    let usage: String = usage.map(|(_, text)| text).collect();
    out += &format!("**Usage**\n\n{}\n", block(&[&usage]));
    out += &format!("**Examples**\n\n{}", block(help.examples));
    if let Some((does, calls)) = help.more {
        out += &format!("\n{}\n\n{}", escaped(does), block(calls));
    }
    out += &format!("\n**Returns** {}\n\n", escaped(&help.returns));
    let (by_name, first): (Vec<_>, Vec<_>) =
        help.arguments.iter().partition(|a| a.is_by_name_alone);
    for (heading, arguments) in [("", first), ("\nOnly by name:\n\n", by_name)] {
        if !arguments.is_empty() {
            out += heading;
        }
        for a in arguments {
            out += &argument_in_markdown(a);
        }
    }
    out
}

/// The help of one argument in Markdown, an item of a list.
pub fn argument_in_markdown(a: &ArgumentHelp) -> String {
    let required = if a.is_required { ", required" } else { "" };
    format!("- `{}`{required}: {}\n", a.name, escaped(&a.line()))
}

/// `text` with the marks of Markdown escaped outside the code between its backticks.
fn escaped(text: &str) -> String {
    let mut is_code = false;
    let mut out = String::with_capacity(text.len());
    for c in text.chars() {
        is_code ^= c == '`';
        if !is_code && r"\*_[]<>".contains(c) {
            out.push('\\');
        }
        out.push(c);
    }
    out
}

#[cfg(test)]
mod tests {
    use super::*;
    use rtemis_r8_shell::Session;

    /// The most arguments that the help at the pointer shows.
    const MOST: usize = 6;

    #[test]
    fn a_function_with_many_arguments_shows_the_most_used_of_them() {
        let session = Session::new();
        let topics = [
            "filter",
            "read",
            "write_table",
            "inspect",
            "summarize",
            "sort",
        ];
        for function in topics {
            let help = session.function_help(function).expect("a help");
            let count = help.arguments.iter().filter(|a| a.name != "verbosity");
            assert!(count.count() <= MOST, "{function}");
        }
        for (function, shown) in MOST_USED {
            let help = session.function_help(function).expect("a help");
            assert!(shown.len() <= MOST, "{function}");
            let of = |a: &ArgumentHelp| shown.contains(&&*a.name);
            assert_eq!(help.arguments.iter().filter(|a| of(a)).count(), shown.len());
            assert!(help.arguments.iter().all(|a| of(a) || !a.is_required));
            let link = format!(
                "[All {} arguments](command:r8.openHelp?%5B%22{function}%22%5D)",
                help.arguments.len()
            );
            let html = function_in_html(&help);
            assert!(html.contains(&link), "{html}");
        }
    }

    #[test]
    fn a_line_of_markdown_takes_the_first_line_of_each_help() {
        for help in Session::new().function_helps() {
            let html = function_in_html(&help);
            let first = html.lines().next().expect("a line");
            assert!(
                first.contains(&text(&help.about)) && first.ends_with(')'),
                "{first}"
            );
            let plain = code_parts(&help.about).filter(|(is_code, _)| !is_code);
            for (_, part) in plain {
                assert!(!part.contains(['*', '_', '[', '<']), "{first}");
            }
            assert!(page(&help).contains("<strong>Returns</strong>"));
        }
    }
}

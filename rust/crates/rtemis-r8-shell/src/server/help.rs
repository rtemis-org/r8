//! The help of a function or of an argument as an editor shows it at the pointer: in the
//! editor's own colors where it takes HTML inside Markdown, and in Markdown alone
//! elsewhere.

use crate::arguments::FollowedArgument;
use crate::help::ArgumentBlock;
use crate::help::usage_of;
use crate::syntax::{self, DIFFERENCES, FORMS, PARTS, SCRIPT, SCRIPT_MEANS, Syntax};
use crate::topics;
use crate::{
    ArgumentHelp, FunctionHelp, HelpPart, Highlight, code_parts, highlight_code, theme_color,
};
use rtemis_r8::ir::FieldDef;
use rtemis_r8::script;
use rtemis_r8_lang::{RATIONALE, Rationale};

/// The variables that color the names of a help ([`theme_color()`]), and its secondary text.
const FUNCTION: &str = "r8-function";
const ARGUMENT: &str = "r8-argument";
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
            "missing_strings",
            "missing_strings_in",
            "format",
            "delimiter",
        ],
    ),
    ("join", &["x", "y", "by", "by_y", "how", "relationship"]),
    ("set", &["x", "values", "by", "unit", "description"]),
];

/// `help` in HTML inside Markdown, short, since an editor gives the text at the pointer a
/// fraction of its height: the function, whose name opens its help, and what it does; a link
/// to all of its arguments where some are left out here; its usage; its examples; and its
/// arguments in three columns.
pub fn function_in_html(help: &FunctionHelp) -> String {
    let name = help.function;
    let shown = MOST_USED.iter().find(|(f, _)| *f == name).map(|(_, a)| *a);
    let mut blocks = help.blocks();
    for b in &mut blocks {
        let is_shown = |a: &&ArgumentHelp| shown.is_none_or(|s| s.contains(&&*a.name));
        b.arguments.retain(is_shown);
    }
    blocks.retain(|b| !b.arguments.is_empty());
    let mut out = named(&link(name, &name_of(help)), &help.about);
    if shown.is_some() {
        let count = help.arguments.len();
        out += &format!("&nbsp;&nbsp; [All {count} arguments]({})", command(name));
    }
    out += &format!("\n\n{}", usage(help, shown));
    if !calls(help).is_empty() {
        out += &format!("\n\n{}", examples(help));
    }
    match blocks.is_empty() {
        true => out,
        false => out + "\n\n" + &table(&blocks, "&nbsp;"),
    }
}

/// The whole `help` in HTML, for a page of its own.
pub fn page(help: &FunctionHelp) -> String {
    let mut body = title(&head(help));
    // The headings of the arguments stand in their table, whose columns they share.
    let arguments = match help.arguments.is_empty() {
        true => String::new(),
        false => table(&help.blocks(), "") + "\n",
    };
    for (heading, html) in [
        ("Usage", laid_out_usage(help)),
        ("Examples", calls(help)),
        (
            help.returns_heading(),
            format!("<p>{}</p>", text(&help.returns)),
        ),
    ]
    .into_iter()
    .filter(|(_, html)| !html.is_empty())
    {
        body += &format!("<h2>{heading}</h2>\n{html}\n");
    }
    body += &arguments;
    let others = listed(&help.see_also);
    if !others.is_empty() {
        body += &format!("<h2>See also</h2>\n{others}\n");
    }
    framed(
        help.group,
        &body,
        &format!("reference/{}/", topics::page_address(help.function)),
    )
}

/// Each of `functions` on a line, as a link to its help, with what it does.
fn listed(functions: &[(&str, String)]) -> String {
    let line = |(name, about): &(&str, String)| {
        let link = link(name, &highlighted(topics::part_of(name), name));
        format!("\n<p>{}&nbsp; {}</p>", code(&link), text(about))
    };
    functions.iter().map(line).collect()
}

/// The page that lists every function of `helps` under its group, each with a link to its help,
/// after the forms of a statement, a script and its parts, and what differs from dplyr and polars. These stand in sections
/// without a heading or a paragraph, the elements that a page narrows by the words of a search.
pub fn list(helps: impl Iterator<Item = FunctionHelp>) -> String {
    let mut body =
        title("All functions") + &syntax_sections() + &parts_section() + &differences_section();
    let mut group = "";
    for help in helps {
        if group != help.group {
            group = help.group;
            body += &format!("\n<h2>{group}</h2>");
        }
        body += &listed(&[(help.function, help.about)]);
    }
    framed("", &body, "reference/")
}

/// The page of a topic that is no function, by its name in any case: how a statement is written
/// for `syntax`, what a script holds beside its statements for `script`, and what differs from dplyr and polars for `differences`; `None` for another name.
pub fn topic(name: &str) -> Option<(&'static str, String)> {
    let topics = [
        (
            syntax::TOPIC,
            syntax::PURPOSE,
            syntax_sections as fn() -> String,
        ),
        (syntax::PARTS_TOPIC, syntax::PARTS_PURPOSE, parts_section),
        (
            syntax::DIFFERENCES_TOPIC,
            syntax::DIFFERENCES_PURPOSE,
            differences_section,
        ),
    ];
    let is_asked = |(topic, ..): &(&str, _, _)| {
        name.eq_ignore_ascii_case(topic) || *topic == syntax::PARTS_TOPIC && syntax::is_parts(name)
    };
    let (name, purpose, sections) = topics.into_iter().find(is_asked)?;
    Some((
        name,
        framed("", &(title(&named(name, purpose)) + &sections()), "syntax/"),
    ))
}

/// The forms of a statement, and a script.
fn syntax_sections() -> String {
    let script = format!(
        "\n<section><strong>A script</strong><div>{}</div>{}</section>",
        text(SCRIPT_MEANS),
        block(&SCRIPT)
    );
    section("Syntax", &FORMS) + &script
}

fn parts_section() -> String {
    section("The parts of a script", &PARTS)
}

fn differences_section() -> String {
    section("For users of dplyr and polars", &DIFFERENCES)
}

/// Each of `forms` in a row under `heading`: its code, what it means, and its example.
fn section(heading: &str, forms: &[Syntax]) -> String {
    let row = |f: &Syntax| {
        let form = code(&r8(f.form));
        let example = match f.example.contains('\n') {
            true => block(&[f.example]),
            false => format!("<br>{}", code(&r8(f.example))),
        };
        format!(
            "<tr><td>{form}</td><td>{}{example}</td></tr>",
            text(f.means)
        )
    };
    let rows: String = forms.iter().map(row).collect();
    format!("\n<section><strong>{heading}</strong><table><tbody>{rows}</tbody></table></section>")
}

/// `body` between the head of a page, with the `group` of its function, and the foot: the version
/// of the r8 that writes the page, and links to the list of functions and to the page `address` of
/// the documentation's website.
fn framed(group: &str, body: &str, address: &str) -> String {
    format!(
        "<header><span>{group}</span><span>r8 Documentation</span></header>\n{body}\n\
         <footer><span>r8 {}</span>{}<a href=\"https://docs.rtemis.org/r8/{address}\">docs.rtemis.org</a></footer>",
        env!("CARGO_PKG_VERSION"),
        link("", "All functions"),
    )
}

/// The command that opens the help of `function`: its argument is the JSON list `["sort"]`, encoded
/// for a link, in which each character of an operator is its bytes.
fn command(function: &str) -> String {
    let byte = |b: u8| match b.is_ascii_alphanumeric() || b == b'_' {
        true => char::from(b).to_string(),
        false => format!("%{b:02X}"),
    };
    let name: String = function.bytes().map(byte).collect();
    format!("command:r8.openHelp?%5B%22{name}%22%5D")
}

/// A link that opens the help of `function`, or the list of the functions where it is empty.
fn link(function: &str, html: &str) -> String {
    // Without a title, VS Code shows the command at the pointer.
    let command = command(function);
    format!("<a href=\"{command}\" title=\"Open Help\">{html}</a>")
}

/// The function and what it does.
fn head(help: &FunctionHelp) -> String {
    named(&name_of(help), &help.about)
}

/// The name that `help` is of, in its color.
fn name_of(help: &FunctionHelp) -> String {
    match help.form {
        Some(_) => r8(help.function),
        None => colored(FUNCTION, help.function),
    }
}

/// The HTML `name` before what it does.
fn named(name: &str, about: &str) -> String {
    format!("<strong>{name}</strong>&nbsp; {}", text(about))
}

/// The heading of a page.
fn title(html: &str) -> String {
    format!("<h1>{html}</h1>\n")
}

/// The call with its arguments and their defaults, those of `shown` alone where it is
/// given ([`FunctionHelp::usage()`]).
fn usage(help: &FunctionHelp, shown: Option<&[&str]>) -> String {
    let parts = help.usage(shown).into_iter().flatten();
    let call = code(&parts.map(usage_part).collect::<String>());
    format!("<p><strong>Usage</strong>&nbsp; {call}</p>")
}

/// The most characters of a usage on one line of the page, which stands in a narrow pane.
const USAGE_WIDTH: usize = 40;

/// The whole call as the formatter lays it out, in the width of the page: on one line, or with
/// each argument on a line of its own.
fn laid_out_usage(help: &FunctionHelp) -> String {
    let shown = |parts: Vec<_>| -> String { parts.into_iter().map(usage_part).collect() };
    let parts = help.usage(None);
    let texts = parts.iter().flatten().map(|(_, text)| text.chars().count());
    if texts.sum::<usize>() <= USAGE_WIDTH {
        return lines_of(std::iter::once(&*shown(parts.concat())));
    }
    let mut lines = vec![shown(parts[0].clone())];
    let arguments = help.arguments.iter().map(|a| shown(usage_of(a)));
    let arguments = arguments.collect::<Vec<_>>().join(",\n");
    lines.extend(arguments.split('\n').map(|a| format!("  {a}")));
    lines.push(shown(help.usage_end()));
    lines_of(lines.iter().map(String::as_str))
}

fn usage_part((part, text): (HelpPart, String)) -> String {
    match part {
        HelpPart::Function => colored(FUNCTION, &html(&text)),
        HelpPart::Argument => bold(&colored(ARGUMENT, &html(&text))),
        HelpPart::Muted => colored(MUTED, &html(&text)),
        HelpPart::Code(h) => highlighted(h, &text),
        _ => html(&text),
    }
}

/// The examples, and those of another form of the call after a sentence on it.
fn examples(help: &FunctionHelp) -> String {
    format!("<p><strong>Examples</strong></p>\n\n{}", calls(help))
}

fn calls(help: &FunctionHelp) -> String {
    let mut out = match help.examples {
        [] => String::new(),
        examples => block(examples),
    };
    if let Some((does, calls)) = help.more {
        out += &format!("\n\n<p>{}</p>", text(does));
        if !calls.is_empty() {
            out += &format!("\n\n{}", block(calls));
        }
    }
    out
}

/// The help of one argument in HTML.
pub fn argument_in_html(help: &ArgumentHelp) -> String {
    format!("<table><tbody>{}</tbody></table>", rows(help))
}

/// The arguments of `blocks`, each block after its heading, which follows `indent`, the space that
/// the editor puts before a name in the font of code.
fn table(blocks: &[ArgumentBlock], indent: &str) -> String {
    let block = |b: &ArgumentBlock| {
        let rest = match &*b.rest() {
            "" => String::new(),
            rest => colored(MUTED, rest),
        };
        let heading = format!("{indent}<strong>{}</strong>{rest}", b.heading);
        let rows: String = b.arguments.iter().map(|a| rows(a)).collect();
        format!("<tr><td colspan=\"3\">{heading}</td></tr>{rows}")
    };
    let blocks: String = blocks.iter().map(block).collect();
    format!("<table><tbody>{blocks}</tbody></table>")
}

/// An argument in two rows: its name, what it takes, and the default, `optional`, or
/// `required`, which the heading "Required arguments" says for those under it; and what it means,
/// under what it takes.
fn rows(a: &ArgumentHelp) -> String {
    let right = match &a.default {
        Some(value) => format!("{} {}", colored(MUTED, "default"), code(&r8(value))),
        None if a.is_under_required() => String::new(),
        None if a.is_required => colored(MUTED, "required"),
        None => colored(MUTED, "optional"),
    };
    format!(
        "<tr><td><strong>{}</strong>&nbsp;&nbsp;</td><td>{}</td><td align=\"right\">&nbsp;&nbsp;{right}</td></tr>\
         <tr><td></td><td colspan=\"2\">{}</td></tr>",
        code(&colored(ARGUMENT, &a.name)),
        takes(&a.takes),
        text(&a.meaning),
    )
}

/// What an argument takes: a type in the colors of code, and the words of a phrase muted.
fn takes(text: &str) -> String {
    let parts = code_parts(text).map(|(is_code, part)| match is_code {
        true => code(&r8(part)),
        false => colored(MUTED, &html(part)),
    });
    parts.collect()
}

fn colored(variable: &str, html: &str) -> String {
    format!("<span style=\"color:var(--vscode-{variable});\">{html}</span>")
}

fn bold(html: &str) -> String {
    format!("<strong>{html}</strong>")
}

fn code(html: &str) -> String {
    format!("<code>{html}</code>")
}

/// Statements of r8 in their colors, each on a line, or on several where it is written so.
fn block(statements: &[&str]) -> String {
    let lines: Vec<_> = statements.iter().map(|s| r8(s)).collect();
    // A line ends in the space between two tokens, which has no tag.
    lines_of(lines.iter().flat_map(|s| s.split('\n')))
}

/// Lines of code, each an element of its own, which a page can wrap with an indent. A text copied
/// from them has the lines without the wraps.
fn lines_of<'a>(lines: impl Iterator<Item = &'a str>) -> String {
    let lines: String = lines.map(|l| format!("<div>{l}</div>")).collect();
    format!("<pre>{lines}</pre>")
}

/// `text`, a piece of r8, in its colors.
fn r8(text: &str) -> String {
    let parts = highlight_code(text).into_iter();
    parts.map(|(part, text)| highlighted(part, text)).collect()
}

fn highlighted(part: Highlight, text: &str) -> String {
    let html = html(text);
    let html = theme_color(part).map_or(html.clone(), |c| colored(c, &html));
    match part {
        Highlight::Word => bold(&html),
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
    if !help.examples.is_empty() {
        out += &format!("**Examples**\n\n{}", block(help.examples));
    }
    if let Some((does, calls)) = help.more {
        out += &format!("\n{}\n", escaped(does));
        if !calls.is_empty() {
            out += &format!("\n{}", block(calls));
        }
    }
    let returns = escaped(&help.returns);
    out += &format!("\n**{}** {returns}\n\n", help.returns_heading());
    for b in help.blocks() {
        let items: String = b
            .arguments
            .iter()
            .map(|a| argument_in_markdown(a))
            .collect();
        out += &format!("**{}**{}\n\n{items}\n", b.heading, b.rest());
    }
    out.truncate(out.trim_end().len());
    out + "\n"
}

/// The help of one argument in Markdown, an item of a list.
pub fn argument_in_markdown(a: &ArgumentHelp) -> String {
    let line = escaped(&a.line());
    // The sentences stand on a line of their own, by the two spaces before it.
    let line = match a.meaning.is_empty() {
        true => line,
        false => line.replacen(". ", "  \n  ", 1),
    };
    format!("- **{}** {line}\n", escaped(&a.name))
}

/// The help of the block `metadata` in Markdown: what it holds, and each of its fields.
pub fn metadata() -> String {
    let fields = script::fields(&script::metadata_type());
    let line = |f: &FieldDef| format!("- `{}`: {}\n", f.name, escaped(&f.description));
    let lines: String = fields.iter().map(line).collect();
    format!("What a script says of itself, at its top. Each field is optional.\n\n{lines}")
}

/// The help of a field of the block in Markdown.
pub fn field(name: &str, about: &str) -> String {
    format!("`{name}`: {}\n", escaped(about))
}

/// What a script and a value say of the name `name`, whose value has the type `ty`: the
/// paragraphs of its lines of `///`, and then the description that the value itself has, under
/// headings where both are there.
pub fn value(name: &str, ty: &str, rationale: &[String], description: Option<&str>) -> String {
    let description: Vec<_> = description.map(str::to_string).into_iter().collect();
    told(
        name,
        ty,
        [(RATIONALE, rationale), (DESCRIPTION, &description)],
    )
}

/// What a script says of an argument that it takes: its type with its unit, its description,
/// and then its rationale, under headings where both are there.
pub(crate) fn script_argument(a: &FollowedArgument) -> String {
    let ty = match &a.unit {
        Some(unit) => format!("{} ({unit})", a.ty),
        None => a.ty.to_string(),
    };
    let description: Vec<_> = a.description.iter().map(|d| d.to_string()).collect();
    let rationale = Rationale::paragraphs(&a.rationale);
    told(
        &a.name,
        &ty,
        [(DESCRIPTION, &description), (RATIONALE, &rationale)],
    )
}

const DESCRIPTION: &str = "description";

/// The name `name` and its type `ty`, and below them the paragraphs of each part, under its
/// heading where both parts have some.
fn told(name: &str, ty: &str, of: [(&str, &[String]); 2]) -> String {
    let head = match ty {
        "" => format!("`{name}`"),
        ty => format!("`{name}` {}", escaped(ty)),
    };
    let mut parts = vec![head];
    let has_both = of.iter().all(|(_, paragraphs)| !paragraphs.is_empty());
    for (word, paragraphs) in of {
        let (first, rest) = word.split_at(1);
        parts.extend(has_both.then(|| format!("**{}{rest}**", first.to_uppercase())));
        parts.extend(paragraphs.iter().map(|p| plain(p)));
    }
    parts.join("\n\n") + "\n"
}

/// `text`, which a user wrote, as Markdown that shows its words and its code alone: a backtick
/// without its pair begins no code, and no mark begins a heading.
fn plain(text: &str) -> String {
    let text = match text.matches('`').count() % 2 {
        0 => escaped(text),
        _ => escaped(&text.replace('`', "\u{2019}")),
    };
    match text.starts_with('#') {
        true => format!("\\{text}"),
        false => text,
    }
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
    use crate::Session;

    /// Each variable of a color, with a part of r8's text that has it, and the color of the
    /// terminal that the prompt gives the part.
    const COLORS: [(&str, Highlight, &str); 6] = [
        (FUNCTION, Highlight::Function, "Blue"),
        (ARGUMENT, Highlight::Argument, "Yellow"),
        ("r8-type", Highlight::Type, "Magenta"),
        ("r8-keyword", Highlight::Word, "Magenta"),
        ("r8-string", Highlight::String, "Green"),
        ("r8-number", Highlight::Number, "Cyan"),
    ];

    #[test]
    fn the_extension_contributes_each_color_as_one_of_the_themes_terminal() {
        let manifest = include_str!("../../../../../editors/vscode/package.json");
        let manifest: serde_json::Value = serde_json::from_str(manifest).expect("a manifest");
        let given = manifest["contributes"]["colors"]
            .as_array()
            .expect("the colors");
        for (variable, _, of_terminal) in COLORS {
            let id = variable.replace('-', ".");
            let color = given.iter().find(|c| c["id"] == *id).expect(&id);
            for theme in ["dark", "light"] {
                let of = format!("terminal.ansi{of_terminal}");
                assert_eq!(color["defaults"][theme], of, "{id}");
            }
        }
    }

    #[test]
    fn the_browsers_page_has_the_colors_of_the_core() {
        let help = include_str!("../../../../../web/src/panes.css");
        let editor = include_str!("../../../../../web/src/look.ts");
        for (variable, part, _) in COLORS {
            assert_eq!(theme_color(part), Some(variable));
            let [light, dark] = crate::page_colors(part).expect("its colors");
            let (l, d) = (light.to_lowercase(), dark.to_lowercase());
            let line = format!("--vscode-{variable}: light-dark({l}, {d});");
            assert!(help.contains(&line), "{line}");
            // The editor names a value of the session, whose color an argument has, `name`.
            let name = variable
                .trim_start_matches("r8-")
                .replace("argument", "name");
            let line = format!("color(\"{name}\", \"{light}\", \"{dark}\")");
            assert!(editor.contains(&line), "{line}");
        }
    }

    #[test]
    fn the_help_of_an_operator_and_of_a_type_is_a_page() {
        let session = Session::new();
        let of = |name| session.function_help(name).expect("a help");
        assert_eq!(command("%"), "command:r8.openHelp?%5B%22%25%22%5D");
        let html = function_in_html(&of("&&"));
        assert!(html.contains("<code>x &amp;&amp; y -&gt; "), "{html}");
        assert!(html.contains(&command("&&")) && !html.contains("<table>"));
        // A type without examples or limits has no heading over nothing.
        let maps = page(&of("BTreeMap"));
        assert!(!maps.contains("Examples") && maps.contains("<h2>Values</h2>"));
        let text = function_in_markdown(&of("BTreeMap"));
        assert!(!text.contains("Examples"), "{text}");
        let list = list(session.topic_helps());
        assert!(list.contains(&command("|>")), "{list}");
        // Each page leads to its own page of the website, whose address holds no sign.
        let to = |address: &str| format!("https://docs.rtemis.org/r8/reference/{address}\"");
        assert!(page(&of("%")).contains(&to("remainder/")) && list.contains(&to("")));
        let is_sign = |c: char| !c.is_alphanumeric() && !"_-".contains(c);
        for help in session.function_helps().chain(session.topic_helps()) {
            let address = topics::page_address(help.function);
            assert!(!address.contains(is_sign), "{address}");
        }
        // A type has its color where its name leads to its help too.
        let to_double = link("double", &colored("r8-type", "double"));
        assert!(page(&of("integer")).contains(&to_double));
    }

    #[test]
    fn each_line_of_an_example_is_an_element() {
        let help = Session::new().function_help("program").expect("a help");
        let html = calls(&help);
        let more = help.more.map_or(&[][..], |(_, examples)| examples);
        let lines = help
            .examples
            .iter()
            .chain(more)
            .flat_map(|e| e.lines())
            .count();
        assert_eq!(html.matches("<div>").count(), lines, "{html}");
        assert!(html.contains("<div>}</div>"), "{html}");
    }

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
                first.contains(&text(&help.about)) && first.contains(&command(help.function)),
                "{first}"
            );
            let plain = code_parts(&help.about).filter(|(is_code, _)| !is_code);
            for (_, part) in plain {
                assert!(!part.contains(['*', '_', '[', '<']), "{first}");
            }
        }
    }

    #[test]
    fn a_page_has_a_head_a_foot_and_the_usage_as_the_formatter_lays_it_out() {
        let session = Session::new();
        // The text between the tags, without the marks of HTML.
        let plain = |html: &str| -> String {
            let parts = html
                .split('<')
                .map(|p| p.split_once('>').map_or(p, |(_, t)| t));
            let text = parts.collect::<String>().replace("&quot;", "\"");
            text.replace("&nbsp;", " ").replace("&gt;", ">")
        };
        for help in session.function_helps().chain(session.topic_helps()) {
            let page = page(&help);
            let returns = format!("<h2>{}</h2>", help.returns_heading());
            for part in ["<h1>", "r8 Documentation", "<h2>Usage</h2>", &returns] {
                assert_eq!(page.matches(part).count(), 1, "{part}: {page}");
            }
            assert!(
                page.contains(help.group) && !help.group.is_empty(),
                "{page}"
            );
            assert!(page.contains(env!("CARGO_PKG_VERSION")), "{page}");
            for (other, _) in &help.see_also {
                assert!(page.contains(&command(other)), "{page}");
            }
            let has_section = page.contains("<h2>See also</h2>");
            assert_eq!(has_section, !help.see_also.is_empty(), "{page}");
            assert!(page.contains("command:r8.openHelp?%5B%22%22%5D"), "{page}");
            // `each()` takes strings alone, for which the names of its usage stand.
            if help.function == "each" || help.form.is_some() {
                continue;
            }
            let usage = plain(&laid_out_usage(&help));
            // `optional` and `...` stand for what a call gives.
            let call = usage.replace("...", "rest");
            let call = call.split(" -> ").next().unwrap_or_default();
            // An argument after one by its name takes its own.
            let mut is_named = false;
            let arguments = call.split(',').map(|a| {
                is_named |= a.contains(" = ");
                let name = a.trim_end().trim_end_matches(')').trim();
                // A part of a list that is a choice left out is no name.
                let is_name = name.chars().all(|c| c.is_ascii_lowercase() || c == '_');
                match is_named && is_name {
                    true => a.replacen(name, &format!("{name} = {name}"), 1),
                    false => a.to_string(),
                }
            });
            let call = arguments.collect::<Vec<_>>().join(",");
            let call = call.replace("skip_missing = false", "skip_missing = true");
            let formatted =
                rtemis_r8_lang::format(&call).unwrap_or_else(|e| panic!("{call}: {e:?}"));
            // The formatter's lines are longer than those of the page, and a call of the shell
            // takes a comma after its last argument too.
            let joined = |text: &str| text.split_whitespace().collect::<String>();
            let formatted = joined(&formatted).replace(",)", ")");
            assert_eq!(formatted, joined(&call), "{}", help.function);
            let html = laid_out_usage(&help);
            let is_one = html.matches("<div>").count() == 1;
            assert_eq!(
                is_one,
                plain(&html).chars().count() <= USAGE_WIDTH,
                "{html}"
            );
        }
        let list = list(session.function_helps());
        assert_eq!(list.matches("<h2>").count(), 5, "{list}");
        for help in session.function_helps() {
            let name = colored(FUNCTION, help.function);
            assert!(list.contains(&link(help.function, &name)), "{list}");
        }
    }
}

//! A workflow as a Mermaid flowchart: a node for each parameter and each step,
//! an arrow from each value to the step that reads it, and the text of a step's
//! print as the tooltip of its node. Shapes and labels carry each meaning, so
//! that the graph reads without color: the classes `parameter`, `step`,
//! `question`, and `map` are for the host that draws it.

use std::fmt::Write;

use super::{Source, StepText};
use crate::problem::Syntax;

/// The characters of a flowchart that Mermaid draws at its default settings
/// (`maxTextSize`).
pub(super) const MAX_CHARACTERS: usize = 50_000;

/// The columns of a step's one-line tooltip.
const TOOLTIP_WIDTH: usize = 200;

/// The text of each tooltip.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Tooltips {
    /// The lines of the step's print.
    Lines,
    /// The step's one line.
    Line,
    Without,
}

/// `(parameters, steps, last, syntax) -> flowchart`. A parameter is a rounded
/// node, a question a hexagon with its type, a map a stack of rectangles with
/// the function that it calls, and the step `last`, the workflow's result, has a
/// thick border. An arrow names the field that a step reads. A dashed arrow from
/// a value that a condition reads states the condition, and a second one
/// `otherwise`. The nodes are `p1`, `p2`, and so on for the parameters and `s1`,
/// `s2`, and so on for the steps, since a step may have the name of a word of
/// Mermaid, such as `end`.
///
/// Where the tooltips pass [`MAX_CHARACTERS`], each holds one line, and where
/// these pass it too, the flowchart has none; a comment states either.
pub(super) fn flowchart(
    params: &[&str],
    steps: &[StepText],
    last: Option<&str>,
    s: &dyn Syntax,
) -> String {
    let write = |tooltips| write(params, steps, last, tooltips, s);
    let fits = |text: &String| text.chars().count() <= MAX_CHARACTERS;
    let whole = write(Tooltips::Lines);
    if fits(&whole) {
        return whole;
    }
    let short = write(Tooltips::Line);
    if fits(&short) {
        return short;
    }
    write(Tooltips::Without)
}

/// A flowchart of one node, which holds `text`.
pub(super) fn note(text: &str) -> String {
    format!("flowchart TD\n  n1[{}]\n", quoted(text))
}

fn write(
    params: &[&str],
    steps: &[StepText],
    last: Option<&str>,
    tooltips: Tooltips,
    s: &dyn Syntax,
) -> String {
    let mut out = String::from("flowchart TD\n");
    let mut line = |text: std::fmt::Arguments<'_>| {
        writeln!(out, "  {text}").expect("a string takes every write");
    };
    let limit = crate::message::group_digits(MAX_CHARACTERS as u64);
    match tooltips {
        Tooltips::Lines => {}
        Tooltips::Line => line(format_args!(
            "%% Each tooltip holds one line, since the whole ones pass {limit} characters."
        )),
        Tooltips::Without => line(format_args!(
            "%% The steps have no tooltips, since these pass {limit} characters."
        )),
    }
    for (i, p) in params.iter().enumerate() {
        line(format_args!("p{}({}):::parameter", i + 1, quoted(p)));
    }
    let node = |name: &str| {
        let step = steps.iter().position(|t| t.name == name);
        let param = || params.iter().position(|p| *p == name);
        (step.map(|i| format!("s{}", i + 1))).or_else(|| param().map(|i| format!("p{}", i + 1)))
    };
    for (i, step) in steps.iter().enumerate() {
        let id = i + 1;
        let sources = || std::iter::once(&step.source).chain(&step.otherwise);
        if step.questions() > 0 {
            let label = quoted(&format!("{}\n{}", step.name, step.returns));
            line(format_args!("s{id}{{{{{label}}}}}:::question"));
        } else if let Some(map) = sources().find_map(|x| x.map.as_ref()) {
            let label = quoted(&format!("{}\n{map}", step.name));
            line(format_args!("s{id}@{{ shape: procs, label: {label} }}"));
            line(format_args!("class s{id} map"));
        } else {
            line(format_args!("s{id}[{}]:::step", quoted(&step.name)));
        }
        if last == Some(step.name.as_str()) {
            line(format_args!("style s{id} stroke-width:4px"));
        }
        let mut reads = Vec::new();
        let all = sources().flat_map(|x: &Source| x.reads.iter());
        all.for_each(|r| super::add(&mut reads, r.clone()));
        for r in &reads {
            match node(&r.from) {
                Some(from) if r.field.is_empty() => line(format_args!("{from} --> s{id}")),
                Some(from) => line(format_args!("{from} -->|{}| s{id}", quoted(&r.field))),
                None => {}
            }
        }
        let condition = step.condition.as_deref().map(quoted);
        for from in step.condition_reads.iter().filter_map(|r| node(r)) {
            if let Some(c) = &condition {
                line(format_args!("{from} -.->|{c}| s{id}"));
            }
            if step.otherwise.is_some() {
                line(format_args!("{from} -.->|\"otherwise\"| s{id}"));
            }
        }
        let tooltip = match tooltips {
            Tooltips::Lines => {
                let lines: Vec<String> = (step.lines(s).iter())
                    .map(|l| l.plain().split_at(2).1.to_string())
                    .collect();
                lines.join("\n")
            }
            Tooltips::Line => step.line(s, TOOLTIP_WIDTH).plain().trim_start().to_string(),
            Tooltips::Without => continue,
        };
        line(format_args!(
            "click s{id} callback {}",
            tooltip_text(&tooltip)
        ));
    }
    out
}

/// A label in double quotes, whose line breaks are `<br/>`. The characters that
/// Mermaid or HTML reads are written as Mermaid's entities.
fn quoted(text: &str) -> String {
    let mut out = String::from("\"");
    for c in text.chars() {
        match c {
            '\n' => out.push_str("<br/>"),
            '#' => out.push_str("#35;"),
            '"' => out.push_str("#quot;"),
            '<' => out.push_str("#lt;"),
            '>' => out.push_str("#gt;"),
            '&' => out.push_str("#amp;"),
            '`' => out.push_str("#96;"),
            c => out.push(c),
        }
    }
    out.push('"');
    out
}

fn tooltip_text(text: &str) -> String {
    quoted(text).replace("<br/>", "\n")
}

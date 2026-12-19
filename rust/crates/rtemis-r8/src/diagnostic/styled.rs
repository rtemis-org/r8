//! A message as text of roles ([`message_text`]), and the line of a message of
//! progress ([`crate::message::line_text`]) by the same rules, which a host
//! encodes with its theme where its console shows styles: the headline
//! [`Role::Strong`],
//! its code in the role of the message's severity ([`Role::ErrorCode`],
//! [`Role::WarningCode`], [`Role::InfoCode`]), the labels `Expected:`,
//! `Received:`, and `Cause:` [`Role::Strong`], the label `Suggestion:`
//! [`Role::Suggestion`], and each name in backticks [`Role::Name`]. The spans,
//! with their backticks and brackets, join to the message unchanged, so that
//! plain text and every encoding read the same.
//!
//! spec: R8/class-system#the-messages-of-r8s-errors-in-r

use super::Severity;
use crate::text::{Line, Role, Span, Text};

/// The labels of a message's lines.
const LABELS: [&str; 4] = ["Expected:", "Received:", "Cause:", "Suggestion:"];

/// The columns at which a label ends: 13 for a message's own lines, 15 for
/// the lines of a group of problems ([`super::problems::detail`]).
const LABEL_ENDS: [usize; 2] = [13, 15];

/// The role of a message's code for its severity.
fn code_role(severity: Severity) -> Role {
    match severity {
        Severity::Error => Role::ErrorCode,
        Severity::Warning => Role::WarningCode,
        Severity::Info => Role::InfoCode,
    }
}

/// The text of `message`, as [`super::Diagnostic::render`] writes it or as a
/// host's text of a message reads, in roles: the first line is the headline,
/// a line whose label ends at the 13th or the 15th column is a labeled line,
/// and a line that ends in a code in brackets, such as a group of problems,
/// has its code in the role of `severity`.
pub fn message_text(message: &str, severity: Severity) -> Text {
    let code = code_role(severity);
    let lines = message
        .split('\n')
        .enumerate()
        .map(|(i, line)| {
            let mut spans = Vec::new();
            if i == 0 {
                coded(line, Role::Strong, code, &mut spans);
            } else if let Some((label, at)) = label_of(line) {
                spans.push(Span::new(&line[..at], Role::Plain));
                spans.push(Span::new(
                    label,
                    if label == "Suggestion:" {
                        Role::Suggestion
                    } else {
                        Role::Strong
                    },
                ));
                named(&line[at + label.len()..], Role::Plain, &mut spans);
            } else {
                coded(line, Role::Plain, code, &mut spans);
            }
            Line::new(0, spans)
        })
        .collect();
    Text { lines }
}

/// The label of `line` and the byte where it begins, where the line is
/// spaces, a label of [`LABELS`] that ends at a column of [`LABEL_ENDS`],
/// and a space.
fn label_of(line: &str) -> Option<(&'static str, usize)> {
    let at = line.len() - line.trim_start_matches(' ').len();
    let rest = &line[at..];
    LABELS.into_iter().find_map(|label| {
        (rest.starts_with(label)
            && rest[label.len()..].starts_with(' ')
            && LABEL_ENDS.contains(&(at + label.len())))
        .then_some((label, at))
    })
}

/// The spans of `line` in the role `base`, its names in [`Role::Name`], and a
/// code in brackets at its end, ` [unknown_column]`, in the role `code`.
fn coded(line: &str, base: Role, code: Role, spans: &mut Vec<Span>) {
    match code_at_end(line) {
        Some(at) => {
            named(&line[..at], base, spans);
            spans.push(Span::new(" ", Role::Plain));
            spans.push(Span::new(&line[at + 1..], code));
        }
        None => named(line, base, spans),
    }
}

/// The byte of the space before a code in brackets that ends `line`: a
/// lowercase letter, then lowercase letters, digits, and underscores.
fn code_at_end(line: &str) -> Option<usize> {
    let inner = line.strip_suffix(']')?;
    let open = inner.rfind(" [")?;
    let code = &inner[open + 2..];
    let first = code.chars().next()?;
    (first.is_ascii_lowercase()
        && code
            .chars()
            .all(|c| c.is_ascii_lowercase() || c.is_ascii_digit() || c == '_'))
    .then_some(open)
}

/// The spans of `text` in the role `base`, and each name in backticks, the
/// backticks included, in [`Role::Name`]; a backtick without its pair stays
/// in `base`.
pub(crate) fn named(text: &str, base: Role, spans: &mut Vec<Span>) {
    let mut rest = text;
    while let Some(open) = rest.find('`') {
        let Some(len) = rest[open + 1..].find('`') else {
            break;
        };
        let close = open + 1 + len;
        if open > 0 {
            spans.push(Span::new(&rest[..open], base));
        }
        spans.push(Span::new(&rest[open..=close], Role::Name));
        rest = &rest[close + 1..];
    }
    if !rest.is_empty() {
        spans.push(Span::new(rest, base));
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::text::encode_plain;

    const MESSAGE: &str = "`Species` is not a column of the table. [unknown_column]\n    \
        Expected: one of the columns `species`, `island`, or 3 others\n    \
        Received: the text \"Species\"\n  \
        `id`: 1 value at row 4 [not_unique]\n      \
        Expected: a value that no other row holds\n  \
        Suggestion: use the column `species`, whose name is nearest;\n              \
        list the column names with names(dat)";

    /// Every span joins to the message unchanged.
    #[test]
    fn the_spans_join_to_the_message() {
        for severity in [Severity::Error, Severity::Warning, Severity::Info] {
            assert_eq!(encode_plain(&message_text(MESSAGE, severity)), MESSAGE);
        }
        for m in ["", "`", "a `b", "x []", "[a]", "  Suggestion:"] {
            assert_eq!(encode_plain(&message_text(m, Severity::Error)), m);
        }
    }

    /// The headline is strong, its code takes the severity's role, the labels
    /// at their columns take theirs, and each name in backticks is a name.
    #[test]
    fn each_part_takes_its_role() {
        let t = message_text(MESSAGE, Severity::Error);
        let roles = |i: usize| -> Vec<(String, Role)> {
            t.lines[i]
                .spans
                .iter()
                .map(|s| (s.text.clone(), s.role))
                .collect()
        };
        let s = |x: &str, r: Role| (x.to_string(), r);
        assert_eq!(
            roles(0),
            [
                s("`Species`", Role::Name),
                s(" is not a column of the table.", Role::Strong),
                s(" ", Role::Plain),
                s("[unknown_column]", Role::ErrorCode),
            ]
        );
        assert_eq!(
            roles(1)[..2],
            [s("    ", Role::Plain), s("Expected:", Role::Strong)]
        );
        assert_eq!(
            roles(3),
            [
                s("  ", Role::Plain),
                s("`id`", Role::Name),
                s(": 1 value at row 4", Role::Plain),
                s(" ", Role::Plain),
                s("[not_unique]", Role::ErrorCode),
            ]
        );
        assert_eq!(roles(4)[1], s("Expected:", Role::Strong));
        assert_eq!(roles(5)[1], s("Suggestion:", Role::Suggestion));
        assert_eq!(
            roles(6),
            [s(
                "              list the column names with names(dat)",
                Role::Plain
            )]
        );
        let w = message_text("A warning. [stale_type]", Severity::Warning);
        assert_eq!(w.lines[0].spans[2].role, Role::WarningCode);
        let i = message_text("A note. [join_types]", Severity::Info);
        assert_eq!(i.lines[0].spans[2].role, Role::InfoCode);
    }

    /// A label away from its column, and a word that is not a code, keep the
    /// role of their line.
    #[test]
    fn a_label_or_a_code_out_of_place_is_text() {
        let t = message_text("head\nExpected: x\n  a [Not_code]", Severity::Error);
        assert_eq!(t.lines[1].spans, [Span::new("Expected: x", Role::Plain)]);
        assert_eq!(t.lines[2].spans, [Span::new("  a [Not_code]", Role::Plain)]);
    }
}

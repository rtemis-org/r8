//! The block `metadata` of a session, which `:save` writes at the top of a script.

use rtemis_r8_lang::{Entry, Value, ValueKind, format};
use rtemis_r8_parser::ParsedExprKind;

use crate::complete::bare;
use crate::session::SYNTAX;

/// The name of the entry that holds the title of the script.
const TITLE: &str = "title";

/// The last block that ran in a session.
#[derive(Debug, Clone)]
pub(crate) struct Block {
    /// The record that r8 read, whose values are constants.
    record: Value,
    /// Whether the text of the block held a comment, which the record does not.
    pub has_comments: bool,
}

impl Block {
    pub fn new(record: &Value, has_comments: bool) -> Block {
        Block {
            record: record.clone(),
            has_comments,
        }
    }

    /// The title that the block states.
    pub fn title(&self) -> Option<&str> {
        let title = entries(&self.record).iter().find(|e| name(e) == TITLE)?;
        match title.value().kind() {
            ValueKind::Expression(e) => match e.kind() {
                ParsedExprKind::String(title) => Some(title),
                _ => None,
            },
            _ => None,
        }
    }
}

/// `(block, title) -> text`: the block in the layout of the formatter and an empty line, with
/// every entry of `block` as its author wrote it, but for `title`, which stands in the place
/// of the block's own, or first. Empty without a block and a title.
pub(crate) fn text(block: Option<&Block>, title: Option<&str>) -> String {
    if block.is_none() && title.is_none() {
        return String::new();
    }
    let own = block.map_or(&[][..], |b| entries(&b.record));
    let mut out = String::from("metadata {");
    let mut title = title.map(|t| SYNTAX.string(t));
    if !own.iter().any(|e| name(e) == TITLE)
        && let Some(title) = title.take()
    {
        write_entry(&mut out, TITLE, |out| *out += &title);
    }
    for e in own {
        write_entry(&mut out, name(e), |out| match &title {
            Some(title) if name(e) == TITLE => *out += title,
            _ => write(out, e.value()),
        });
    }
    out.push('}');
    format(&out).unwrap_or(out) + "\n"
}

fn entries(record: &Value) -> &[Entry] {
    match record.kind() {
        ValueKind::Record(entries) => entries,
        _ => &[],
    }
}

fn name(e: &Entry) -> &str {
    e.name().map_or("", |n| n.name())
}

/// Writes the entry `name`, in backticks where it is no identifier, its value by `value`, and
/// the comma after it.
fn write_entry(out: &mut String, name: &str, value: impl FnOnce(&mut String)) {
    *out += &bare(name);
    *out += ": ";
    value(out);
    out.push(',');
}

/// Writes a value of a block: a constant, a list, or a record.
fn write(out: &mut String, v: &Value) {
    match v.kind() {
        ValueKind::List(items) => {
            out.push('[');
            for item in items {
                write(out, item);
                out.push(',');
            }
            out.push(']');
        }
        ValueKind::Record(entries) => {
            out.push('{');
            for e in entries {
                write_entry(out, name(e), |out| write(out, e.value()));
            }
            out.push('}');
        }
        ValueKind::Expression(e) => match e.kind() {
            ParsedExprKind::Bool(x) => *out += &x.to_string(),
            ParsedExprKind::Integer(x) => *out += &x.to_string(),
            ParsedExprKind::Double(x) => *out += &SYNTAX.double(*x),
            ParsedExprKind::String(x) => *out += &SYNTAX.string(x),
            // The grammar refuses a block with any other value.
            _ => unreachable!(),
        },
        _ => unreachable!(),
    }
}

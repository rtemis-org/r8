//! The block `metadata`: that of a session, which `:save` writes at the top of a script, and
//! what a block can go on with at the cursor, the fields of `R8::ScriptMetadata` and
//! `R8::DataSource`.

use rtemis_r8::ir::{FieldDef, FieldType};
use rtemis_r8::script::{fields, metadata_type};
use rtemis_r8_lang::{Entry, Value, ValueKind, format};
use rtemis_r8_parser::{Mode, ParsedExprKind, Token, Tokens};

use crate::arguments::{ARGS, SINGLE_TYPES};
use crate::complete::bare;
use crate::file_values::{DIRECTORY, FILE};
use crate::session::SYNTAX;
use crate::topics;

/// The name of the entry that holds the title of the script.
pub(crate) const TITLE: &str = "title";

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
        self.string_of(TITLE)
    }

    /// The string of the entry `of`; `None` where the block has no such entry, or one of
    /// another kind.
    pub fn string_of(&self, of: &str) -> Option<&str> {
        let entry = entries(&self.record).iter().find(|e| name(e) == of)?;
        match entry.value().kind() {
            ValueKind::Expression(e) => match e.kind() {
                ParsedExprKind::String(x) => Some(x),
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

/// Two fields of which a block states one.
pub(crate) const EITHER: [&str; 2] = ["question", "goal"];

/// The braces or the brackets of a block that are open.
struct Open {
    /// The fields that the braces take; none in a list and in `custom`.
    fields: &'static [FieldDef],
    /// The names that the braces state.
    names: Vec<String>,
    /// The type of the entry's value, or of the items of a list.
    value: Option<&'static FieldType>,
    is_list: bool,
}

impl Open {
    /// The braces or the brackets of a value of the type `ty`.
    fn of(ty: Option<&'static FieldType>, is_list: bool) -> Open {
        let (fields, value) = match ty {
            Some(FieldType::Named { name }) if !is_list => (fields(name), None),
            Some(FieldType::Vec { element, .. }) if is_list => (&[][..], Some(&**element)),
            _ => (&[][..], None),
        };
        Open {
            fields,
            names: Vec::new(),
            value,
            is_list,
        }
    }

    /// The fields that the braces lack, each with what it means. `before_colon` is whether
    /// the name's `:` is there.
    fn lacks(&self, before_colon: bool) -> Vec<(String, String)> {
        let states = |name: &str| self.names.iter().any(|n| n == name);
        let is_open = |f: &&FieldDef| {
            let name = f.name.as_str();
            !states(name) && !(EITHER.contains(&name) && EITHER.iter().any(|n| states(n)))
        };
        let end = if before_colon { "" } else { ": " };
        let open = self.fields.iter().filter(is_open);
        let text = |f: &FieldDef| ([f.name.as_str(), end].concat(), f.description.to_string());
        open.map(text).collect()
    }
}

/// `(text, start, cursor) -> fields`: the fields that can stand in the block that begins
/// `text` at the word from `start` to `cursor`, without those that the block states before or
/// after it; none where a value stands, and `None` outside the braces of a block.
pub(crate) fn fields_at(text: &str, start: usize, cursor: usize) -> Option<Vec<(String, String)>> {
    let whole = Tokens::new(text, Mode::Statements);
    let mut tokens = whole
        .or_else(|_| Tokens::new(&text[..cursor], Mode::Statements))
        .ok()?;
    while matches!(tokens.peek().0, Token::LineEnd) {
        tokens.next();
    }
    if !tokens.next().0.is("metadata") || !tokens.peek().0.is("{") {
        return None;
    }
    let (mut last, at) = tokens.next();
    if at.end as usize > start {
        return None;
    }
    let mut open = vec![Open {
        fields: fields(&metadata_type()),
        ..Open::of(None, false)
    }];
    let before_colon = text[cursor..].trim_start().starts_with(':');
    // The number of open brackets at the cursor, once the tokens have reached it.
    let mut there = None;
    loop {
        let (token, at) = tokens.next();
        if there.is_none() && at.start as usize >= start {
            let is_name = !open.last()?.is_list && (last.is("{") || last.is(","));
            if !is_name {
                return Some(Vec::new());
            }
            there = Some(open.len());
        }
        let is_end = matches!(token, Token::End);
        let closes = is_end || token.is("}") || token.is("]");
        if closes && (is_end || there == Some(open.len())) {
            return Some(open.get(there? - 1)?.lacks(before_colon));
        }
        let top = open.last_mut()?;
        if closes {
            open.pop();
            if open.is_empty() {
                return None;
            }
        } else if token.is("{") || token.is("[") {
            let inner = Open::of(top.value, token.is("["));
            open.push(inner);
        } else if token.is(",") && !top.is_list {
            top.value = None;
        } else if token.is(":")
            && let Token::Name(name) = &last
        {
            let field = top.fields.iter().find(|f| f.name.as_str() == name);
            top.value = field.map(|f| match &f.ty {
                FieldType::Option { inner } => &**inner,
                ty => ty,
            });
            // The name at the cursor is the one that is written.
            if last_start(text, at.start) != start {
                top.names.push(name.clone());
            }
        }
        if !matches!(token, Token::LineEnd) {
            last = token;
        }
    }
}

/// The attributes of an argument, each with what it states.
const ATTRIBUTES: [(&str, &str); 2] = [
    ("description(", "states what the argument is"),
    ("unit(", "states the unit of the value"),
];

/// `(text, start) -> words`: what can stand in the block `args` that begins `text` at the word
/// from `start` to its end: an attribute after `#[`, and a type after `:` and in `<>`. None where
/// a name or a value stands, and `None` outside the braces of a block.
pub(crate) fn of_arguments(text: &str, start: usize) -> Option<Vec<(String, String)>> {
    let mut tokens = Tokens::new(&text[..start], Mode::Statements).ok()?;
    while matches!(tokens.peek().0, Token::LineEnd | Token::Rationale(_)) {
        tokens.next();
    }
    if !tokens.next().0.is(ARGS) || !tokens.peek().0.is("{") {
        return None;
    }
    let mut open = 0_usize;
    let mut last = Token::LineEnd;
    loop {
        let token = tokens.next().0;
        let is_any = |of: &[&str]| of.iter().any(|p| token.is(p));
        match &token {
            Token::End => break,
            Token::LineEnd | Token::Rationale(_) => continue,
            _ if is_any(&["{", "#[", "(", "[", "<"]) => open += 1,
            _ if is_any(&["}", "]", ")", ">"]) => open -= 1,
            _ => {}
        }
        if open == 0 {
            return None;
        }
        last = token;
    }
    let of_type = |word: &str| {
        let form = match word {
            "Array" => "Array<",
            word => word,
        };
        let about = match word {
            FILE => "a file, by its path",
            DIRECTORY => "a folder, by its path",
            word => topics::purpose(word),
        };
        (form.to_string(), about.to_string())
    };
    let single = SINGLE_TYPES.iter().copied();
    Some(match last {
        _ if last.is("#[") => {
            let of = ATTRIBUTES.iter();
            of.map(|(word, about)| (word.to_string(), about.to_string()))
                .collect()
        }
        _ if last.is(":") && open == 1 => {
            let all = single.chain(["Array", FILE, DIRECTORY]);
            all.map(of_type).collect()
        }
        _ if last.is("<") => single.map(of_type).collect(),
        _ => Vec::new(),
    })
}

/// Where the name before the `:` at `colon` begins.
fn last_start(text: &str, colon: u32) -> usize {
    let is_part = |c: char| c.is_alphanumeric() || c == '_';
    let name = text[..colon as usize].trim_end();
    name.trim_end_matches(is_part).len()
}

#[cfg(test)]
mod tests {
    use crate::Session;

    /// The texts that complete `text` at its `‸`.
    fn at(text: &str) -> Vec<String> {
        let cursor = text.find('‸').expect("a cursor");
        let text = text.replace('‸', "");
        let found = Session::new().completions(&text, cursor);
        found.into_iter().map(|c| c.text).collect()
    }

    #[test]
    fn a_block_of_arguments_takes_types_and_attributes() {
        let single = ["logical", "integer", "double", "string"];
        let all = [&single[..], &["Array<", "File", "Directory"]].concat();
        for (text, expected) in [
            ("args { a: ‸ }", &all[..]),
            ("args {\n  a: double = 1,\n  b: ‸", &all),
            ("args { a: do‸ }", &["double"]),
            ("args { a: Array<‸> }", &single),
            ("args {\n  #[‸\n  a: double\n}", &["description(", "unit("]),
            ("args { #[u‸] a: double }", &["unit("]),
            ("args { lo‸ }", &[]),
            ("args { a: logical = tr‸ }", &[]),
            ("args { a: integer(m‸) }", &[]),
        ] {
            assert_eq!(at(text), expected, "{text}");
        }
        assert!(at("args { a: double }\nfil‸").contains(&"filter(".to_string()));
    }

    #[test]
    fn a_block_takes_the_fields_that_it_lacks() {
        let all = [
            "title: ",
            "question: ",
            "goal: ",
            "date_started: ",
            "date_updated: ",
            "data_sources: ",
            "custom: ",
        ];
        for text in ["metadata {‸", "metadata {\n  ‸\n}", "# a\n\nmetadata {‸}"] {
            assert_eq!(at(text), all, "{text}");
        }
        for (text, want) in [
            ("metadata {ti‸", &["title: "][..]),
            // The names before and after the cursor, and one that has its `:`.
            (
                "metadata {date_started: \"2026-12-12\", da‸, title: \"a\"}",
                &["date_updated: ", "data_sources: "],
            ),
            (
                "metadata {da‸: \"a\", data_sources: []}",
                &["date_started", "date_updated"],
            ),
            // A block states a question or a goal.
            ("metadata {question: \"a\", go‸}", &[]),
            ("metadata {go‸}", &["goal: "]),
            (
                "metadata {data_sources: [{name: \"a\"}, {‸}], title: \"a\"}",
                &["name: ", "version: ", "identifier: ", "citation: "],
            ),
            (
                "metadata {data_sources: [{name: \"a\", ‸",
                &["version: ", "identifier: ", "citation: "],
            ),
            (
                "metadata {data_sources: [{name: \"a\"}], ti‸}",
                &["title: "],
            ),
            // A value, an item, an entry of the script's own, and a text.
            ("metadata {title: ‸}", &[]),
            ("metadata {data_sources: [‸]}", &[]),
            ("metadata {custom: {ti‸}}", &[]),
            ("metadata {title: \"da‸\"}", &[]),
            ("metadata {title: \"da‸", &[]),
            ("x = {ti‸}", &[]),
        ] {
            assert_eq!(at(text), want, "{text}");
        }
    }
}

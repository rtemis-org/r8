//! The requests of r8's own about the parts of a script: what an editor shows of the blocks
//! `metadata` and `args` beside the text, and the edits of `metadata` that it asks for.

use gen_lsp_types::TextEdit;
use rtemis_r8::script::{fields, metadata_type};
use rtemis_r8_lang::{Entry, StatementText, Value, ValueKind, parse};
use rtemis_r8_parser::ParsedExprKind;
use serde_json::{Value as Json, json};

use super::analysis::argument;
use super::document::Document;
use super::told;
use crate::complete::bare;
use crate::script_parts::{Edit, Refused, blocks, date_updated, edit_metadata, entries};
use crate::session::SYNTAX;

/// `document -> {metadata, arguments, metadata_fields}`: the two blocks of a script, each with
/// its `range` and `null` where the script has none, and every field that `metadata` takes. The
/// `fields` of `metadata` are its names with their values, and `arguments` are those of the
/// request `r8/analyze`, each with the text of its default. Both are `null` in a block with an
/// error.
pub fn parts(document: &Document) -> Json {
    let text = document.part(document.whole());
    let [metadata, args] = blocks(text, document.statements());
    let range = |s: &StatementText| document.range(s.span());
    let metadata = metadata.map(|s| {
        let entries = entries(document.part(s.span()));
        json!({"range": range(s), "fields": entries.as_deref().map(record)})
    });
    let args = args.map(|s| {
        let at = document
            .statements()
            .iter()
            .position(|x| x.span() == s.span());
        let followed = at.and_then(|i| document.followed().get(i));
        let is_read = s.error().is_none() && followed.is_some_and(|f| f.failure.is_none());
        let defaults = defaults(document.part(s.span()));
        let all = followed
            .into_iter()
            .flat_map(|f| &f.arguments)
            .zip(defaults);
        let all: Vec<_> = all
            .map(|(a, default)| {
                let mut given = argument(a);
                given["default"] = default.into();
                given
            })
            .collect();
        json!({"range": range(s), "arguments": is_read.then_some(all)})
    });
    let known = fields(&metadata_type()).iter();
    let known = known.map(|f| json!({"name": f.name.as_str(), "description": f.description}));
    json!({"metadata": metadata, "arguments": args, "metadata_fields": known.collect::<Vec<_>>()})
}

/// The text of the default of each argument of the block `args`.
fn defaults(block: &str) -> Vec<Option<String>> {
    let Ok(script) = parse(block) else {
        return Vec::new();
    };
    let of = script.statements().first().map(|s| s.kind());
    let Some(rtemis_r8_lang::StatementKind::Arguments(all)) = of else {
        return Vec::new();
    };
    let text = |v: &Value| block[v.span().start as usize..v.span().end as usize].to_string();
    all.iter()
        .map(|a| a.parameter().default().map(text))
        .collect()
}

fn record(entries: &[Entry]) -> Json {
    let name = |e: &Entry| e.name().map_or("", |n| n.name()).to_string();
    entries
        .iter()
        .map(|e| (name(e), value(e.value())))
        .collect()
}

/// A value of `metadata`: a constant, a list, or a record.
fn value(v: &Value) -> Json {
    match v.kind() {
        ValueKind::Record(entries) => record(entries),
        ValueKind::List(items) => items.iter().map(value).collect(),
        ValueKind::Expression(e) => match e.kind() {
            ParsedExprKind::Bool(x) => (*x).into(),
            ParsedExprKind::Integer(x) => (*x).into(),
            ParsedExprKind::Double(x) => (*x).into(),
            ParsedExprKind::String(x) => x.as_ref().into(),
            _ => Json::Null,
        },
        _ => Json::Null,
    }
}

/// A value of an editor as r8 writes it.
fn written(v: &Json) -> String {
    // The formatter takes the comma after the last item out where it needs none.
    let all = |items: Vec<String>, open: &str, close: &str| -> String {
        let items = items.iter().flat_map(|v| [v.as_str(), ","]);
        [open].into_iter().chain(items).chain([close]).collect()
    };
    match v {
        Json::String(x) => SYNTAX.string(x),
        Json::Array(items) => all(items.iter().map(written).collect(), "[", "]"),
        Json::Object(members) => {
            let member = |(name, v): (&String, &Json)| [&bare(name), ": ", &written(v)].concat();
            all(members.iter().map(member).collect(), "{", "}")
        }
        Json::Number(x) => match (x.as_i64(), x.as_f64()) {
            (None, Some(x)) => SYNTAX.double(x),
            _ => x.to_string(),
        },
        other => other.to_string(),
    }
}

/// `(document, fields) -> {edits}`: the edits that give `metadata` the `fields`, an object of
/// names with their values, and remove a field of `null`; `{refused, is_of_block}`, the reason, and
/// whether the block has the error before the edit, where r8 refuses the new text.
pub fn edited_metadata(document: &Document, fields: &Json) -> Json {
    let of = |(name, v): (&String, &Json)| (name.clone(), (!v.is_null()).then(|| written(v)));
    let fields: Vec<_> = fields.as_object().into_iter().flatten().map(of).collect();
    match edit_metadata(document.part(document.whole()), &fields) {
        Ok(edit) => json!({"edits": edits(document, edit)}),
        Err(Refused::Block(f)) => json!({"refused": told(*f), "is_of_block": true}),
        Err(Refused::Field(f)) => json!({"refused": told(*f), "is_of_block": false}),
    }
}

/// `(document, saved, today) -> {edits}`: the edits of a save of `document` in place of the text
/// `saved`, which write the date `today` as its `date_updated`; `null` where r8 cannot read the
/// document's text.
pub fn updated_date(document: &Document, saved: &str, today: &str) -> Json {
    match date_updated(saved, document.part(document.whole()), today) {
        Ok(edit) => json!({"edits": edits(document, edit)}),
        Err(_) => Json::Null,
    }
}

fn edits(document: &Document, edit: Option<Edit>) -> Vec<TextEdit> {
    let edit = edit.map(|e| TextEdit::new(document.range(e.at), e.text));
    edit.into_iter().collect()
}

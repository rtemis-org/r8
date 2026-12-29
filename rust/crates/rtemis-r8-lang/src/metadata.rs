//! The check of the block `metadata`: each value is a constant, `custom` is flat, and
//! `R8::ScriptMetadata` admits the block (`rtemis_r8::script`).
//!
//! The parser reads the block as a record. This module makes a typed literal of it, which
//! the core's validator checks, and gives the first problem in the order of the text at the
//! entry that causes it.

use std::mem::discriminant;

use rtemis_r8::access::valid_date;
use rtemis_r8::canonical::date_days;
use rtemis_r8::ir::{Double, FieldDef, FieldType, Literal, LiteralRef};
use rtemis_r8::name::QualifiedName;
use rtemis_r8::problem::{Problem, Segment};
use rtemis_r8::rules::Fault;
use rtemis_r8::rules::Part::{self, Name, Token, Words};
use rtemis_r8::rules::fault::{must, names, phrase_of as phrase};
use rtemis_r8::script::{DATES_IN_ORDER, declarations, fields, metadata_type};
use rtemis_r8::validate::{RuleCache, ValueError, validate_access};
use rtemis_r8_parser::{ParsedExprKind, SourceSpan};

use crate::error::{SyntaxError, SyntaxErrorKind as K, WrittenForm};
use crate::tree::{Entry, Value, ValueKind};

/// Refuses `record`, the braces of a block `metadata`, where a value is no constant or the
/// block is no value of `R8::ScriptMetadata`.
pub(crate) fn check_metadata(record: &Value) -> Result<(), SyntaxError> {
    let block = record_literal(entries(record), &metadata_type())?;
    let errors = validate_access(
        LiteralRef::new(&block),
        &metadata_type(),
        declarations(),
        &mut RuleCache::new(),
    );
    let placed = errors.into_iter().map(|e| {
        let (at, value) = place(record, &e);
        (at, e, form(value))
    });
    match placed.min_by_key(|(at, ..)| at.start) {
        None => Ok(()),
        Some((at, error, found)) => {
            let error = Box::new(error);
            Err(SyntaxError::new(K::MetadataInvalid { error, found }, at))
        }
    }
}

/// The entries of a record; none of another value.
fn entries(v: &Value) -> &[Entry] {
    match v.kind() {
        ValueKind::Record(entries) => entries,
        _ => &[],
    }
}

fn name_of(e: &Entry) -> &str {
    e.name().map_or("", |n| n.name())
}

/// The literal of a record of the type `ty`. Its members stand in the order in which the
/// type declares them, as a typed literal holds them, and unknown ones after them.
fn record_literal(entries: &[Entry], ty: &QualifiedName) -> Result<Literal, SyntaxError> {
    let fields = fields(ty);
    let mut members = Vec::new();
    for e in entries {
        let name = name_of(e);
        let place = fields.iter().position(|f| f.name.as_str() == name);
        let ty = place.map(|i| type_of(&fields[i]));
        let value = literal(name, e.value(), ty)?;
        members.push((place.unwrap_or(fields.len()), (Box::from(name), value)));
    }
    members.sort_by_key(|(place, _)| *place);
    Ok(Literal::Record(
        members.into_iter().map(|(_, m)| m).collect(),
    ))
}

/// The type of a field's value that is present.
fn type_of(f: &FieldDef) -> &FieldType {
    match &f.ty {
        FieldType::Option { inner } => inner,
        ty => ty,
    }
}

/// The literal of `v`, the value of the entry `name` or an item of its list, by the type
/// `ty` that the entry declares. A value of another form keeps its own kind, which the
/// validator refuses.
fn literal(name: &str, v: &Value, ty: Option<&FieldType>) -> Result<Literal, SyntaxError> {
    match (v.kind(), ty) {
        (ValueKind::Record(entries), Some(FieldType::SemiStructured)) => custom(entries),
        (_, Some(FieldType::SemiStructured)) => Err(refuse(name, false, form(v), v)),
        (ValueKind::Record(entries), Some(FieldType::Named { name })) => {
            record_literal(entries, name)
        }
        (ValueKind::Record(entries), _) => {
            let member = |e: &Entry| Ok((name_of(e).into(), literal(name, e.value(), None)?));
            let members: Result<_, SyntaxError> = entries.iter().map(member).collect();
            Ok(Literal::Record(members?))
        }
        (ValueKind::List(items), _) => {
            let element = match ty {
                Some(FieldType::Vec { element, .. }) => Some(&**element),
                _ => None,
            };
            let items: Result<_, _> = items.iter().map(|i| literal(name, i, element)).collect();
            Ok(Literal::List(items?))
        }
        _ => match (constant(v), ty) {
            (Some(Literal::Character(s)), Some(FieldType::Date)) if valid_date(&s) => {
                Ok(Literal::Date(date_days(&s) as i32))
            }
            (Some(constant), _) => Ok(constant),
            (None, _) => Err(refuse(name, false, form(v), v)),
        },
    }
}

/// The literal of a text, a number, `true`, or `false`.
fn constant(v: &Value) -> Option<Literal> {
    let ValueKind::Expression(e) = v.kind() else {
        return None;
    };
    match e.kind() {
        ParsedExprKind::Bool(x) => Some(Literal::Logical(*x)),
        ParsedExprKind::Integer(x) => Some(Literal::Integer(*x)),
        ParsedExprKind::Double(x) => Some(Literal::Double(Double::value(*x))),
        ParsedExprKind::String(x) => Some(Literal::Character(x.clone())),
        _ => None,
    }
}

/// The literal of `custom`, whose entries are texts, numbers, `true`, `false`, and lists
/// of one kind of them.
fn custom(entries: &[Entry]) -> Result<Literal, SyntaxError> {
    let mut members = Vec::new();
    for e in entries {
        let name = name_of(e);
        let scalar = |v: &Value| match (constant(v), form(v)) {
            (Some(x), found) if found != WrittenForm::TextWithControl => Ok(x),
            (_, found) => Err(refuse(name, true, found, v)),
        };
        let value = match e.value().kind() {
            ValueKind::List(items) => {
                let mut read = Vec::new();
                for v in items {
                    if matches!(v.kind(), ValueKind::List(_)) {
                        return Err(refuse(name, true, WrittenForm::ListInList, v));
                    }
                    read.push(scalar(v)?);
                    if discriminant(&form(v)) != discriminant(&form(&items[0])) {
                        return Err(refuse(name, true, WrittenForm::ListOfKinds, v));
                    }
                }
                Literal::List(read.into())
            }
            _ => scalar(e.value())?,
        };
        members.push((Box::from(name), value));
    }
    members.sort_by(|a: &(Box<str>, _), b| a.0.cmp(&b.0));
    Ok(Literal::Map(members.into()))
}

fn refuse(name: &str, is_custom: bool, found: WrittenForm, v: &Value) -> SyntaxError {
    let name = name.into();
    let kind = K::MetadataValue {
        name,
        is_custom,
        found,
    };
    SyntaxError::new(kind, v.span())
}

/// The form in which the text writes `v`.
fn form(v: &Value) -> WrittenForm {
    let path = |mark: &str, names: &[(Box<str>, SourceSpan)]| {
        let names: Vec<&str> = names.iter().map(|(n, _)| &**n).collect();
        WrittenForm::Name(format!("{mark}{}", names.join(".")).into())
    };
    match v.kind() {
        ValueKind::Expression(e) => match e.kind() {
            ParsedExprKind::Missing => WrittenForm::Missing,
            ParsedExprKind::Bool(x) => WrittenForm::Logical(*x),
            ParsedExprKind::Integer(_) | ParsedExprKind::Double(_) => WrittenForm::Number,
            ParsedExprKind::String(s) if s.contains(char::is_control) => {
                WrittenForm::TextWithControl
            }
            ParsedExprKind::String(_) => WrittenForm::Text,
            ParsedExprKind::Path(names) => path("", names),
            ParsedExprKind::SessionValue(names) => path("@", names),
            _ => WrittenForm::Calculation,
        },
        ValueKind::List(_) => WrittenForm::List,
        ValueKind::Record(_) => WrittenForm::Record,
        ValueKind::Nothing => WrittenForm::Nothing,
        ValueKind::Variant { of, name } => {
            WrittenForm::Name(format!("{of}::{}", name.name()).into())
        }
        ValueKind::Call(_) | ValueKind::Pipeline { .. } => WrittenForm::Calculation,
    }
}

/// The place that a message marks for `error`, a problem of the block `record`, and the
/// value there: the name of an entry that the type does not declare, the later of two
/// entries that a rule compares, and else the value.
fn place<'a>(record: &'a Value, error: &ValueError) -> (SourceSpan, &'a Value) {
    if let Some(rule) = &error.rule {
        let pair = match rule.as_str() {
            DATES_IN_ORDER => ["date_started", "date_updated"],
            _ => ["question", "goal"],
        };
        let of_pair = |e: &&Entry| pair.contains(&name_of(e));
        let last = entries(record).iter().rfind(of_pair);
        return last.map_or((record.span(), record), |e| (span(e), e.value()));
    }
    let mut value = record;
    let mut at = record.span();
    for s in &error.segments {
        match (s, value.kind()) {
            (Segment::Element(i, _), ValueKind::List(items)) => {
                let Some(item) = items.get(*i as usize) else {
                    break;
                };
                (value, at) = (item, item.span());
            }
            (Segment::Field(name) | Segment::Key(name, _), ValueKind::Record(entries)) => {
                // A field that is absent is marked at the record that lacks it.
                let Some(e) = entries.iter().find(|e| name_of(e) == name) else {
                    break;
                };
                (value, at) = (e.value(), e.value().span());
                if matches!(error.problem, Some(Problem::UnknownField { .. })) {
                    at = e.name().map_or(at, |n| n.span());
                }
            }
            _ => break,
        }
    }
    (at, value)
}

/// The place of an entry, its name included.
fn span(e: &Entry) -> SourceSpan {
    let value = e.value().span();
    SourceSpan {
        start: e.name().map_or(value.start, |n| n.span().start),
        end: value.end,
    }
}

/// What the text writes, after "not".
fn written(found: &WrittenForm) -> rtemis_r8::rules::Phrase {
    match found {
        WrittenForm::Text | WrittenForm::TextWithControl => "a string".into(),
        WrittenForm::Number => "a number".into(),
        WrittenForm::Logical(true) => Token("true").into(),
        WrittenForm::Logical(false) => Token("false").into(),
        WrittenForm::Missing => Token("missing").into(),
        WrittenForm::Nothing => Token("nothing").into(),
        WrittenForm::Name(n) => phrase([Words("the name "), Name(n.to_string())]),
        WrittenForm::Calculation => "a calculation".into(),
        WrittenForm::List => "a list".into(),
        WrittenForm::ListInList => "a list in a list".into(),
        WrittenForm::ListOfKinds => "a list of several kinds".into(),
        WrittenForm::Record => "a record".into(),
    }
}

/// The words of [`K::MetadataValue`].
pub(crate) fn value_fault(name: &str, is_custom: bool, found: &WrittenForm) -> Fault {
    let subject = || Name(name.to_string());
    if *found == WrittenForm::TextWithControl {
        return control_fault(subject());
    }
    let fault = match is_custom {
        false if name == "custom" => must(
            subject(),
            "must be",
            phrase([Words("a record, such as "), Token("{protocol: \"B-114\"}")]),
        ),
        true => must(
            subject(),
            "must be",
            phrase([
                Words("a string in quotes, a number, "),
                Token("true"),
                Words(", "),
                Token("false"),
                Words(", or a list of one kind of these"),
            ]),
        ),
        false => must(subject(), "must be", "a value written out"),
    };
    let fault = fault.found(written(found));
    match found {
        _ if !is_custom && name == "custom" => fault,
        WrittenForm::Name(n) if !n.starts_with('@') => fault.hint(phrase([
            Words("write a string in quotes, such as "),
            Part::Str(n.to_string()),
        ])),
        WrittenForm::Name(_) | WrittenForm::Calculation => {
            fault.hint("write the value itself in place of what gives it")
        }
        WrittenForm::Missing | WrittenForm::Nothing => fault.hint("leave it out"),
        _ => fault,
    }
}

fn control_fault(subject: Part) -> Fault {
    must(
        subject,
        "must be",
        "a string on one line, without tabs or characters that do not print",
    )
}

fn left_out(name: &str) -> rtemis_r8::rules::Phrase {
    phrase([Words("leave "), Name(name.to_string()), Words(" out")])
}

/// The words of [`K::MetadataInvalid`], in the terms of the block: the validator decides,
/// and its problem names the type and the pattern.
pub(crate) fn invalid_fault(error: &ValueError, found: &WrittenForm) -> Fault {
    let field = |s: &Segment| match s {
        Segment::Field(name) | Segment::Key(name, _) => Some(name.clone()),
        _ => None,
    };
    let is_source = error.segments.len() > 1;
    let name = error.segments.iter().rev().find_map(field);
    let name = name.unwrap_or_default();
    let is_item = matches!(error.segments.last(), Some(Segment::Element(..)));
    let subject = || match is_item {
        true => phrase([Words("each item of "), Name(name.clone())]),
        false => Name(name.clone()).into(),
    };
    if let Some(rule) = &error.rule {
        return match rule.as_str() {
            DATES_IN_ORDER => must(
                Token("date_updated"),
                "must be",
                phrase([Words("on or after "), Token("date_started")]),
            ),
            _ => must(
                Token("metadata"),
                "must have",
                phrase([
                    Words("at most one of "),
                    Token("question"),
                    Words(" and "),
                    Token("goal"),
                ]),
            )
            .hint("remove one of the two"),
        };
    }
    match &error.problem {
        Some(Problem::UnknownField { of, .. }) => {
            let known = QualifiedName::parse(of).map_or(&[][..], |ty| fields(&ty));
            let known = names(known.iter().map(|f| f.name.as_str()), "or");
            let near = error.nearest.clone().map(Name);
            let fault = must(
                subject(),
                "must be",
                phrase([Words("one of the names "), known]),
            );
            match (near, is_source) {
                (Some(near), true) => fault.hint(phrase([Words("write "), near])),
                (None, true) => fault,
                (Some(near), false) => fault.hint(phrase([
                    Words("write "),
                    near,
                    Words(", or put the entry between the braces of "),
                    Token("custom"),
                ])),
                (None, false) => fault.hint(phrase([
                    Words("put the entry between the braces of "),
                    Token("custom"),
                ])),
            }
        }
        Some(Problem::Required { .. }) => must(
            phrase([Words("each source in "), Token("data_sources")]),
            "must have",
            phrase([Words("a "), Name(name)]),
        ),
        Some(Problem::Pattern(_)) if *found == WrittenForm::TextWithControl => {
            control_fault(Name(name))
        }
        Some(Problem::Pattern(_)) => {
            let fault = must(subject(), "must have", "text between its quotes");
            match is_source && name == "name" {
                true => fault,
                false => fault.hint(left_out(&name)),
            }
        }
        _ => {
            let expected = match (&*name, is_item) {
                ("date_started" | "date_updated", _) => phrase([
                    Words("a date, written as "),
                    Token("\"2026-12-26\""),
                    Words(", with the year, the month, and the day"),
                ]),
                ("data_sources", false) => phrase([
                    Words("a list of records, such as "),
                    Token("[{name: \"Trial laboratory export\"}]"),
                ]),
                ("data_sources", true) => phrase([
                    Words("a record, such as "),
                    Token("{name: \"Trial laboratory export\"}"),
                ]),
                _ => "a string in quotes".into(),
            };
            let fault = must(subject(), "must be", expected);
            match (&*name, found) {
                // `"March 2026"`: a text, which is no date.
                ("date_started" | "date_updated", WrittenForm::Text) => fault,
                _ => fault.found(written(found)),
            }
        }
    }
}

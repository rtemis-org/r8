//! The arguments of a script: the block `args`, and the values that a run gives for them.
//!
//! An argument is a constant of the script. A run gives it a value after the file,
//! `r8 study.r8 --cutoff=50`, and without one it takes its default. The prompt and a notebook,
//! which run the block as a statement, take the defaults.

use rtemis_r8::diagnostic::Diagnostic;
use rtemis_r8::diagnostic::conversions::Conversions;
use rtemis_r8::ir::notation::notation;
use rtemis_r8::ir::{Double, FieldType, Logic};
use rtemis_r8::name::nearest;
use rtemis_r8::table::owned::ArrayValue;
use rtemis_r8::value::Cell;
use rtemis_r8_lang::{
    ScriptArgument, SourceSpan, StatementKind, Value as Written, ValueKind, parse,
};
use rtemis_r8_parser::{Aside, Mode, ParsedExprKind, Token, Tokens, asides};

use crate::file_values::{DIRECTORY, FILE};
use crate::log::{ArgumentEntry, FileUse};
use crate::output::Sink;
use crate::refusal::{self as refuse, Refusal};
use crate::session::{Run, SYNTAX, Session};
use crate::value::Value;
use crate::workflow::declared_type;

/// The word before the braces of the block.
pub(crate) const ARGS: &str = "args";

/// The types of a single value that an argument takes, which an array holds too.
pub(crate) const SINGLE_TYPES: [&str; 4] = ["logical", "integer", "double", "string"];

/// The options of the program `r8`, which stand before the file.
const OPTIONS: [&str; 7] = [
    "quiet",
    "allow-changed",
    "allow-programs",
    "rerun-all",
    "on-code-change",
    "runs-dir",
    "version",
];

/// An argument with its value.
#[derive(Debug, Clone)]
pub(crate) struct Valued {
    pub name: Box<str>,
    pub value: Value,
    /// The block of this argument alone, whose default is the value, so that the statement gives
    /// the same value again.
    text: String,
    argument: ArgumentEntry,
    rationale: Box<str>,
    files: Vec<FileUse>,
}

/// An argument of a block that a session follows, with its default, or with [`Value::Unknown`]
/// where a run alone gives the value.
#[derive(Debug, Clone)]
pub(crate) struct FollowedArgument {
    pub name: Box<str>,
    pub value: Value,
    /// The type in r8's text; empty for one that no argument takes.
    pub ty: Box<str>,
    pub is_required: bool,
    pub description: Option<Box<str>>,
    pub unit: Option<Box<str>>,
    pub rationale: Box<str>,
}

/// `argument, value -> (block, start of the value)`: the block of the argument `a` of `text`
/// alone, with `value` as its default.
fn block_of(a: &ScriptArgument, value: &str, text: &str) -> (String, usize) {
    let p = a.parameter();
    let start = match a.attributes().first() {
        Some(first) => first.span().start,
        None => p.name().span().start,
    };
    let declared = &text[start as usize..p.ty().span.end as usize];
    let before = format!("{ARGS} {{{declared} = ");
    (format!("{before}{value}}}"), before.len())
}

/// What a type takes at one value.
pub(crate) fn required(ty: &FieldType) -> &FieldType {
    ty.present()
}

/// Whether the session holds a value of the type `ty` apart from a table.
fn is_held(ty: &FieldType) -> bool {
    match required(ty) {
        FieldType::Vec { element, .. } => sample(required(element)).is_some(),
        FieldType::File { .. } | FieldType::Directory { .. } => true,
        ty => sample(ty).is_some(),
    }
}

/// A constant of the type `ty`, one of a single value.
fn sample(ty: &FieldType) -> Option<Logic> {
    Some(match ty {
        FieldType::Logical => Logic::Bool(false),
        FieldType::Integer(_) => Logic::Integer(0),
        FieldType::Double(_) => Logic::Double(Double::value(0.0)),
        FieldType::Character(_) => Logic::String("".into()),
        _ => return None,
    })
}

/// The constant or the array of constants that `v` writes; `None` for another value.
fn constant(v: &Written) -> Option<Logic> {
    Some(match v.kind() {
        ValueKind::List(items) => Logic::Array(items.iter().map(constant).collect::<Option<_>>()?),
        ValueKind::Expression(e) => match e.kind() {
            ParsedExprKind::Missing => Logic::Null,
            ParsedExprKind::Bool(x) => Logic::Bool(*x),
            ParsedExprKind::Integer(x) => Logic::Integer(*x),
            ParsedExprKind::Double(x) => Logic::Double(Double::value(*x)),
            ParsedExprKind::String(x) => Logic::String(x.as_ref().into()),
            _ => return None,
        },
        _ => return None,
    })
}

/// Whether `v` is the call of a file or a folder, for an argument of such a type `ty`.
fn is_file(v: &Written, ty: &FieldType) -> bool {
    matches!(
        required(ty),
        FieldType::File { .. } | FieldType::Directory { .. }
    ) && matches!(v.kind(), ValueKind::Call(c) if [FILE, DIRECTORY].contains(&c.name().name()))
}

/// The value that the session holds for `x`, a value of the type `ty`.
fn value_of(x: Cell, ty: &FieldType) -> Value {
    Value::Constant(match x {
        Cell::Logical(x) => Logic::Bool(x),
        Cell::Integer(x) => Logic::Integer(x),
        Cell::Double(x) => Logic::Double(Double::value(x)),
        Cell::Text(x) => Logic::String(x.as_ref().into()),
        Cell::Column(x) => return Value::Typed(ArrayValue::array((*x).clone())),
        Cell::File(x) => return Value::File(x),
        Cell::Directory(x) => return Value::Directory(x),
        // A missing value keeps its type.
        _ => {
            let items = sample(required(ty)).map(|x| Logic::Array([Logic::Null, x].into()));
            return match items.as_ref().and_then(ArrayValue::of_literal) {
                Some(x) => Value::Typed(ArrayValue::single(x.cells().slice(0..1))),
                None => Value::Constant(Logic::Null),
            };
        }
    })
}

/// `(word, type) -> value`: the word of a command line as r8 writes the value. A string is the
/// word as it stands, `missing` too, and so is the path of a file or a folder. Every other type
/// reads a constant of r8, and a word that is none is a string, which the check then refuses.
fn written(word: &str, ty: &FieldType) -> String {
    let string = SYNTAX.string(word);
    match required(ty) {
        FieldType::Character(_) => string,
        FieldType::File { .. } => format!("{FILE}({string})"),
        FieldType::Directory { .. } => format!("{DIRECTORY}({string})"),
        _ => {
            let script = parse(word).ok();
            let is_constant = script.is_some_and(|s| match s.statements() {
                // A comment after the value would end the line of the block.
                [s] => {
                    let is_whole = s.span().end as usize == word.trim_end().len();
                    is_whole && matches!(s.kind(), StatementKind::Value(v) if constant(v).is_some())
                }
                _ => false,
            });
            if is_constant {
                word.trim().into()
            } else {
                string
            }
        }
    }
}

/// `--name=value` as a command line takes it.
fn option(name: &str, value: &str) -> String {
    let is_plain = |c: char| c.is_alphanumeric() || "._-/:,+~".contains(c);
    match value.chars().all(is_plain) {
        true => format!("--{name}={value}"),
        false => format!("--{name}={}", SYNTAX.string(value)),
    }
}

/// The record of a refusal of a word outside the text, which marks no place.
fn without_place(refusal: Refusal, word: &str) -> Diagnostic {
    match refusal {
        Refusal::Record { mut error, .. } => {
            // The detail repeats what a sentence with the requirement states.
            if error.headline.contains(" must be ") {
                error.detail = None;
            }
            *error
        }
        refusal => {
            let mut error = refusal.failure(word).error;
            error.detail = None;
            error
        }
    }
}

/// The refusal of `word`, a text outside the script, at the place `at` of the script.
fn placed(refusal: Refusal, word: &str, at: SourceSpan) -> Refusal {
    Refusal::Record {
        error: Box::new(without_place(refusal, word)),
        at,
    }
}

impl Session {
    /// `(text, words, file) -> nothing`: checks `words`, what stands after the name of the
    /// script `file` in a command, such as `--cutoff=50`, against the block `args` of its text,
    /// and keeps the values for the run of `text` that follows. The error holds the refusal of
    /// each wrong word and of each argument that lacks a value.
    ///
    /// The run itself reports a text that cannot be read, and a block that is wrong.
    pub fn take_arguments(
        &mut self,
        text: &str,
        words: &[String],
        file: &str,
        sink: &mut dyn Sink,
    ) -> Result<(), Vec<Diagnostic>> {
        self.given = None;
        let Ok(script) = parse(text) else {
            return Ok(());
        };
        let block = script.statements().iter().find_map(|s| match s.kind() {
            StatementKind::Arguments(arguments) => Some((&**arguments, s.span())),
            _ => None,
        });
        let (arguments, at) = block.unwrap_or((&[], SourceSpan { start: 0, end: 0 }));
        let mut errors = Vec::new();
        let mut given: Vec<Option<&str>> = vec![None; arguments.len()];
        let mut words = words.iter().map(String::as_str).peekable();
        while let Some(word) = words.next() {
            match self.word_of(word, words.peek().copied(), arguments, file) {
                Ok((i, value)) if given[i].is_none() => given[i] = Some(value),
                Ok((i, _)) => {
                    let name = arguments[i].parameter().name().name();
                    let refused = refuse::script_argument_twice(&["--", name].concat());
                    errors.push(without_place(refused, word));
                }
                Err((refused, takes_next)) => {
                    errors.push(without_place(refused, word));
                    if takes_next {
                        words.next();
                    }
                }
            }
        }
        let mut values = Vec::new();
        for (a, word) in arguments.iter().zip(given) {
            let Ok(ty) = self.argument_type(a) else {
                return Ok(());
            };
            let name = a.parameter().name().name();
            let option = ["--", name].concat();
            match word {
                Some(word) => match self.given_argument(a, &option, word, &ty, text, at, sink) {
                    Ok(value) => values.push(Some(value)),
                    Err(refused) => errors.push(without_place(refused, word)),
                },
                None if a.parameter().default().is_none() => {
                    let refused = refuse::script_argument_missing(&option, &notation(&ty, SYNTAX));
                    errors.push(without_place(refused, &option));
                }
                None => values.push(None),
            }
        }
        if !errors.is_empty() {
            return Err(errors);
        }
        self.given = Some(values.into_iter().flatten().collect());
        Ok(())
    }

    /// `values -> nothing`: keeps `values`, each the name of an argument with what the user wrote
    /// for it, for the block `args` of the texts that run until the next call. It is for a host
    /// without a command line, such as a page with a field for each argument. A value is read as
    /// that of an option is, and the block refuses a wrong one at the name of its argument. An
    /// empty list gives no value, and `None` ends the giving.
    pub fn give_arguments(&mut self, values: Option<Vec<(String, String)>>) {
        self.given_texts = values;
    }

    /// The values of [`Session::give_arguments()`] for the arguments of the block at `at`.
    fn given_in_fields(
        &self,
        arguments: &[ScriptArgument],
        text: &str,
        at: SourceSpan,
        sink: &mut dyn Sink,
    ) -> Result<Vec<Valued>, Refusal> {
        let mut out = Vec::new();
        for (name, word) in self.given_texts.iter().flatten() {
            let names = || arguments.iter().map(|a| a.parameter().name().name());
            let Some(i) = names().position(|n| n == name) else {
                let all: Vec<_> = names().map(Into::into).collect();
                let near = nearest(name, names()).map(Into::into);
                let refused = refuse::script_argument_unknown(name, &all, near);
                return Err(placed(refused, name, at));
            };
            let a = &arguments[i];
            let ty = self.argument_type(a)?;
            let given = self.given_argument(a, name, word, &ty, text, at, sink);
            out.push(given.map_err(|r| placed(r, word, a.parameter().name().span()))?);
        }
        Ok(out)
    }

    /// `(word, next, arguments, file) -> (position, value)`: the argument that `word` gives, and
    /// the text after its `=`. The error states whether it is about the word `next` as well,
    /// where that one is the value.
    fn word_of<'w>(
        &self,
        word: &'w str,
        next: Option<&str>,
        arguments: &[ScriptArgument],
        file: &str,
    ) -> Result<(usize, &'w str), (Refusal, bool)> {
        let names = || arguments.iter().map(|a| a.parameter().name().name());
        let Some(rest) = word.strip_prefix("--") else {
            let first = names().next().map(|n| option(n, word));
            return Err((refuse::word_unnamed(word, first.as_deref()), false));
        };
        let (name, value) = match rest.split_once('=') {
            Some((name, value)) => (name, Some(value)),
            None => (rest, None),
        };
        let Some(i) = names().position(|n| n == name) else {
            let is_value = value.is_none() && next.is_some_and(|n| !n.starts_with('-'));
            let written = ["--", name].concat();
            if OPTIONS.contains(&name) {
                let takes_next = is_value && name == "runs-dir";
                return Err((refuse::option_after_file(&written, word, file), takes_next));
            }
            if arguments.is_empty() {
                return Err((refuse::script_without_arguments(&written, file), is_value));
            }
            let near = nearest(name, names()).map(|n| match value {
                Some(value) => option(n, value),
                None => ["--", n].concat(),
            });
            let all: Vec<_> = names().map(|n| ["--", n].concat()).collect();
            let refused = refuse::script_argument_unknown(&written, &all, near);
            return Err((refused, is_value));
        };
        match value {
            Some(value) => Ok((i, value)),
            None => {
                let next = next.filter(|n| !n.starts_with("--"));
                let is_logical = matches!(
                    self.argument_type(&arguments[i]).as_ref().map(required),
                    Ok(FieldType::Logical)
                );
                let example = match next {
                    None if is_logical => Some(option(name, "true")),
                    next => next.map(|n| option(name, n)),
                };
                let refused = refuse::value_of_argument(word, example.as_deref());
                Err((refused, next.is_some()))
            }
        }
    }

    /// The type of the argument `a`, one whose values a name of the session holds.
    pub(crate) fn argument_type(&self, a: &ScriptArgument) -> Result<FieldType, Refusal> {
        let ty = declared_type(a.parameter().ty(), self)?;
        match is_held(&ty) {
            true => Ok(ty),
            false => Err(refuse::type_of_argument(
                a.parameter().name().name(),
                &notation(&ty, SYNTAX),
                a.parameter().ty().span,
            )),
        }
    }

    /// The value `word` that a run gives the argument `a` of `text`, whose messages call it
    /// `option`.
    #[allow(clippy::too_many_arguments)]
    fn given_argument(
        &self,
        a: &ScriptArgument,
        option: &str,
        word: &str,
        ty: &FieldType,
        text: &str,
        at: SourceSpan,
        sink: &mut dyn Sink,
    ) -> Result<Valued, Refusal> {
        let (own, value_at) = block_of(a, &written(word, ty), text);
        let mut run = Run::new(&own, at, sink);
        let script = parse(&own).expect("a block");
        let StatementKind::Arguments(arguments) = script.statements()[0].kind() else {
            unreachable!("a block")
        };
        let v = arguments[0].parameter().default().expect("a value");
        let value = self.argument_value(v, option, ty, &mut run)?;
        Ok(Valued {
            name: a.parameter().name().name().into(),
            value,
            files: run.files,
            text: own,
            argument: ArgumentEntry {
                value_at,
                is_changed: true,
            },
            rationale: rationale_of(a),
        })
    }

    /// The value of `v`, a constant or the call of a file, for the argument that messages call
    /// `name`, checked against its type.
    fn argument_value(
        &self,
        v: &Written,
        name: &str,
        ty: &FieldType,
        run: &mut Run<'_>,
    ) -> Result<Value, Refusal> {
        let value = match constant(v) {
            Some(l) => Value::Constant(l),
            None if is_file(v, ty) => match self.follows {
                true => return Err(Refusal::NotKnown),
                false => self.any_value(v, run)?,
            },
            None => return Err(refuse::default_calculated(name, v.span())),
        };
        let mut told = Conversions::default();
        let cell = self.argument_cell(&value, name, ty, v.span(), &mut told)?;
        if let Some(message) = told.record(SYNTAX, false) {
            run.sink.message(&message, run.at);
        }
        Ok(value_of(cell, ty))
    }

    /// The arguments of the block at `at` of `text`: each with the value that the run gave
    /// ([`Session::take_arguments()`]), or with its default. A default is checked in both cases,
    /// except that no file is read for one that is not taken.
    fn valued(
        &self,
        arguments: &[ScriptArgument],
        text: &str,
        at: SourceSpan,
        sink: &mut dyn Sink,
    ) -> Result<Vec<Valued>, Refusal> {
        let in_fields = self.given_in_fields(arguments, text, at, sink)?;
        let given = self.given.as_deref().unwrap_or(&in_fields);
        let mut out = Vec::with_capacity(arguments.len());
        for a in arguments {
            let p = a.parameter();
            let name = p.name().name();
            let ty = self.argument_type(a)?;
            let given = given.iter().find(|g| *g.name == *name);
            let mut run = Run::new(text, at, &mut *sink);
            let value = match (p.default(), given) {
                // The file of a default that the run does not take is not read.
                (Some(v), Some(_)) if is_file(v, &ty) => None,
                (Some(v), _) => Some((self.argument_value(v, name, &ty, &mut run)?, v.span())),
                (None, Some(_)) => None,
                (None, None) => {
                    let ty = notation(&ty, SYNTAX);
                    let at = p.name().span();
                    let is_on_page = self.given_texts.is_some();
                    return Err(refuse::argument_without_value(name, at, &ty, is_on_page));
                }
            };
            out.push(match (given, value) {
                (Some(given), default) => {
                    let mut given = given.clone();
                    let is_default = default.is_some_and(|(x, _)| x.text() == given.value.text());
                    given.argument.is_changed = !is_default;
                    given
                }
                (None, Some((value, v))) => {
                    let (own, value_at) =
                        block_of(a, &text[v.start as usize..v.end as usize], text);
                    let mut files = run.files;
                    for f in &mut files {
                        f.at.start = f.at.start - v.start + value_at as u32;
                        f.at.end = f.at.end - v.start + value_at as u32;
                    }
                    Valued {
                        name: name.into(),
                        value,
                        text: own,
                        argument: ArgumentEntry {
                            value_at,
                            is_changed: false,
                        },
                        rationale: rationale_of(a),
                        files,
                    }
                }
                (None, None) => unreachable!("a default"),
            });
        }
        Ok(out)
    }

    /// Runs the block at `at` of `text`: each argument is a constant of the session, with an
    /// entry of its own in the log, which holds the value that the run took. `gap` is the text
    /// between the block and the statement before it.
    pub(crate) fn run_arguments(
        &mut self,
        arguments: &[ScriptArgument],
        text: &str,
        at: SourceSpan,
        gap: &str,
        sink: &mut dyn Sink,
    ) -> Result<(), Refusal> {
        let valued = self.valued(arguments, text, at, sink)?;
        self.log.add_prose(gap);
        self.given = None;
        self.has_argument_comments = has_comments(arguments, text, at);
        for v in valued {
            let told = self.bound_line(&v.name, v.value);
            sink.binding(&told, at);
            let rationale = Some(&*v.rationale).filter(|r| !r.is_empty());
            self.set_rationale(&v.name, rationale);
            self.log
                .add_argument(&v.text, v.argument, &v.rationale, &v.name, v.files);
            self.set_constant(&v.name, true);
            self.tell_outdated(&v.name, at, sink);
        }
        Ok(())
    }

    /// The arguments of a block that the session follows, and the first refusal of one.
    pub(crate) fn followed_arguments(
        &self,
        arguments: &[ScriptArgument],
        run: &mut Run<'_>,
    ) -> (Vec<FollowedArgument>, Option<Refusal>) {
        let mut refused = None;
        let mut value = |a: &ScriptArgument| {
            let p = a.parameter();
            let ty = self.argument_type(a);
            let text = ty.as_ref().map(|ty| notation(ty, SYNTAX));
            let text = text.unwrap_or_default().into();
            let value = ty.and_then(|ty| match p.default() {
                Some(v) => self.argument_value(v, p.name().name(), &ty, run),
                None => Err(Refusal::NotKnown),
            });
            let value = value.unwrap_or_else(|r| {
                if !matches!(r, Refusal::NotKnown) {
                    refused.get_or_insert(r);
                }
                Value::Unknown
            });
            FollowedArgument {
                name: p.name().name().into(),
                value,
                ty: text,
                is_required: p.default().is_none(),
                description: a.description().map(Into::into),
                unit: a.unit().map(Into::into),
                rationale: rationale_of(a),
            }
        };
        (arguments.iter().map(&mut value).collect(), refused)
    }
}

/// The text of the lines of `///` above `a`; empty where there are none.
fn rationale_of(a: &ScriptArgument) -> Box<str> {
    a.rationale().map_or("", |r| r.text()).into()
}

/// Whether the block at `at` holds a comment between its arguments, which the entries of the
/// log do not.
fn has_comments(arguments: &[ScriptArgument], text: &str, at: SourceSpan) -> bool {
    // The word and the brace before the first argument.
    let brace = text[at.start as usize..].find('{').unwrap_or_default();
    let mut from = at.start as usize + brace + 1;
    let mut gaps = Vec::new();
    for a in arguments {
        let p = a.parameter();
        let first = a.attributes().first().map(|a| a.span().start);
        gaps.push(from..first.unwrap_or(p.name().span().start) as usize);
        let end = p.default().map_or(p.ty().span.end, |v| v.span().end);
        from = end as usize;
    }
    gaps.push(from..at.end as usize - 1);
    let mut asides = gaps.into_iter().flat_map(|gap| asides(&text[gap]));
    asides.any(|(aside, _)| aside == Aside::Comment)
}

/// `"--site=\"New York\" --n=3" -> words`: the words after the file of `:run`, split at the
/// spaces outside quotes and brackets, as the system's shell gives them to the program. A value
/// in quotes stands without them.
pub(crate) fn words_of(text: &str) -> Vec<String> {
    let mut words = vec![String::new()];
    let (mut quote, mut depth, mut is_escaped) = (None, 0_usize, false);
    for c in text.chars() {
        match (quote, c) {
            _ if is_escaped => is_escaped = false,
            (Some('"'), '\\') => is_escaped = true,
            (Some(q), c) if q == c => quote = None,
            (None, '"' | '\'') => quote = Some(c),
            (None, '[') => depth += 1,
            (None, ']') => depth = depth.saturating_sub(1),
            _ => {}
        }
        match quote.is_none() && depth == 0 && c.is_whitespace() {
            true => words.push(String::new()),
            false => words.last_mut().expect("a word").push(c),
        }
    }
    words.retain(|w| !w.is_empty());
    words.iter().map(|w| unquoted(w)).collect()
}

/// `word` without the quotes around it, or around the value after its `=`.
fn unquoted(word: &str) -> String {
    let inner = |text: &str| -> Option<String> {
        if let Some(inner) = text.strip_prefix('\'').and_then(|t| t.strip_suffix('\'')) {
            return (!inner.contains('\'')).then(|| inner.to_string());
        }
        let mut tokens = Tokens::new(text, Mode::Statements).ok()?;
        match (tokens.next().0, tokens.next().0) {
            (Token::String(s), Token::End) => Some(s),
            _ => None,
        }
    };
    if let Some(inner) = inner(word) {
        return inner;
    }
    match word.split_once('=') {
        Some((name, value)) => match inner(value) {
            Some(value) => format!("{name}={value}"),
            None => word.to_string(),
        },
        None => word.to_string(),
    }
}

#[cfg(test)]
mod tests {
    use std::path::Path;

    use super::words_of;
    use crate::script::tests::Directory;
    use crate::value::type_of;
    use crate::{Session, Transcript, Value, message_text};

    const BLOCK: &str = "args {\n  cutoff: double = 0.5,\n  n: integer(min = 1, allow_missing = true) = 2,\n  \
                         site: string(allow_missing = true) = \"north\",\n  strict: logical = false,\n  \
                         sites: Array<string(allow_missing = true)> = [\"a\", missing],\n}\n";

    /// The session after a run of `text` with the arguments `words`, and what it printed, or the
    /// messages of the refusals.
    fn ran(text: &str, words: &[&str]) -> Result<(Session, String), String> {
        let mut session = Session::of_file();
        let mut out = Transcript::default();
        let words: Vec<_> = words.iter().map(|w| w.to_string()).collect();
        let taken = session.take_arguments(text, &words, "study.r8", &mut out);
        taken.map_err(|errors| {
            let texts: Vec<_> = errors.iter().map(message_text).collect();
            texts.join("\n")
        })?;
        let ran = session.run(text, &mut out);
        ran.map_err(|f| message_text(&f.error))?;
        Ok((session, out.text()))
    }

    fn held(text: &str, words: &[&str], name: &str) -> (String, String) {
        let (session, _) = ran(text, words).unwrap_or_else(|e| panic!("{words:?}: {e}"));
        assert!(session.is_constant(name));
        let value = session.get(name).expect("a value");
        (value.text(), type_of(value))
    }

    #[test]
    fn a_run_gives_a_value_of_the_type_of_the_argument() {
        for (words, name, value, ty) in [
            (&[][..], "cutoff", "0.5", "double"),
            (&["--cutoff=50"], "cutoff", "50.0", "double"),
            (&["--cutoff=-1e3"], "cutoff", "-1000.0", "double"),
            (&["--n=3", "--cutoff=1"], "n", "3", "integer"),
            (&["--strict=true"], "strict", "true", "logical"),
            (&["--site=New York"], "site", "\"New York\"", "string"),
            (&["--site=a=b"], "site", "\"a=b\"", "string"),
            (&["--site="], "site", "\"\"", "string"),
            (&["--site=3"], "site", "\"3\"", "string"),
            (&["--sites=[\"b\"]"], "sites", "[\"b\"]", "Array<string>"),
            (&[], "sites", "[\"a\", missing]", "Array<string>"),
            // The word is a string where the argument takes one, and the missing value elsewhere.
            (&["--site=missing"], "site", "\"missing\"", "string"),
            (&["--n=missing"], "n", "missing", "integer"),
        ] {
            let (found, of) = held(BLOCK, words, name);
            assert_eq!((&*found, &*of), (value, ty), "{words:?}");
        }
        // A missing default keeps its type.
        let text = "args { by: double(allow_missing = true) = missing }";
        assert_eq!(held(text, &[], "by"), ("missing".into(), "double".into()));
    }

    /// A whole double given for an integer is stored as one, with a message.
    #[test]
    fn a_change_of_storage_is_told() {
        let (session, said) = ran(BLOCK, &["--n=4.0"]).expect("a run");
        assert_eq!(session.get("n").map(Value::text).as_deref(), Some("4"));
        assert!(said.contains("whole double"), "{said}");
    }

    /// The session after a run of `text` with values from the fields of a page.
    fn filled(text: &str, values: &[(&str, &str)]) -> Result<Session, String> {
        let mut session = Session::of_file();
        let owned = values.iter().map(|(n, v)| (n.to_string(), v.to_string()));
        session.give_arguments(Some(owned.collect()));
        let ran = session.run(text, &mut Transcript::default());
        ran.map_err(|f| format!("{}..{} {}", f.at.start, f.at.end, message_text(&f.error)))?;
        Ok(session)
    }

    #[test]
    fn a_page_gives_values_by_the_names_of_the_arguments() {
        let session = filled(BLOCK, &[("cutoff", "50"), ("site", "New York")]).expect("a run");
        let texts = ["cutoff", "site", "n"].map(|n| session.get(n).map(Value::text));
        let texts = texts.map(Option::unwrap_or_default);
        assert_eq!(texts, ["50.0", "\"New York\"", "2"]);
        // The log holds the values that ran.
        assert!(session.log().text().contains("cutoff: double = 50"));
        // A text without the block takes none of them.
        assert!(filled("x = 1", &[("cutoff", "50")]).is_ok());
        for (text, values, told) in [
            (BLOCK, ("cutoff", "high"), "9..15 `cutoff` must be a number"),
            (BLOCK, ("n", "0"), "33..34 `n` must be"),
            (BLOCK, ("cutof", "1"), "`cutof` must be an argument"),
            ("args {site: string}", ("site", ""), ""),
        ] {
            let ran = filled(text, &[values]).map(|_| ()).err();
            assert!(ran.clone().unwrap_or_default().contains(told), "{ran:?}");
            assert_eq!(ran.is_none(), told.is_empty(), "{values:?}");
        }
        let told = filled("args {site: string}", &[])
            .map(|_| ())
            .expect_err("no value");
        assert!(told.starts_with("6..10 `site` must have a value"), "{told}");
        assert!(!told.contains(":run"), "{told}");
    }

    #[test]
    fn every_wrong_argument_is_refused_together() {
        let words = [
            "--cutoff=high",
            "--n=0",
            "--strict=yes",
            "--sit=west",
            "--allow-changed",
            "labs.csv",
        ];
        let refused = ran(BLOCK, &words)
            .map(|(_, said)| said)
            .expect_err("six refusals");
        for stated in [
            "`--cutoff` must be a number, not a string",
            "`--n` must be",
            "`--strict` must be true or false, not a string",
            "`--sit` must be an argument of the script: `--cutoff`, `--n`, `--site`, `--strict`, \
             or `--sites`.",
            "Suggestion: write `--site=west`",
            "`--allow-changed` must stand before the file",
            "write `r8 --allow-changed study.r8`",
            "`labs.csv` must be given with the name of its argument",
        ] {
            assert!(refused.contains(stated), "{stated}\n{refused}");
        }
        for (text, words, stated) in [
            (BLOCK, &["--n=1", "--n=2"][..], "`--n` must be given once"),
            (BLOCK, &["--n", "3"], "write `--n=3`"),
            (BLOCK, &["--strict"], "write `--strict=true`"),
            (BLOCK, &["--cutoff=missing"], "`--cutoff` must"),
            (BLOCK, &["--cutoff="], "`--cutoff` must be a number"),
            (BLOCK, &["--cutoff=1 + 1"], "`--cutoff` must be a number"),
            (BLOCK, &["--cutoff=1 # a"], "`--cutoff` must be a number"),
            (BLOCK, &["--sites=b"], "square brackets"),
            ("a = 1", &["--n=1"], "takes no arguments"),
            ("args { file: string }", &[], "`--file` must be given"),
            ("args { file: string }", &[], "add `--file=...`"),
            (
                "args { x: File }",
                &["--x=/nowhere/labs.csv"],
                "There is no file `",
            ),
        ] {
            let refused = ran(text, words).map(|(_, said)| said).expect_err(text);
            assert!(refused.contains(stated), "{words:?}: {refused}");
            assert!(!refused.contains("\n    "), "a place is marked: {refused}");
        }
    }

    #[test]
    fn a_wrong_block_is_refused_at_its_place() {
        for (text, stated) in [
            (
                "args { a: double = \"b\" }",
                "`a` must be a number, not a string",
            ),
            (
                "args { a: double = 1 + 1 }",
                "The default of `a` must be a value, such as `0.5` or `[\"a\", \"b\"]`, not a calculation.",
            ),
            ("b = 1", ""),
            (
                "args { a: date = \"2024-01-01\" }",
                "The type of the argument `a` must be `logical`, `integer`, `double`, `string`, an array of one of these, `File`, or `Directory`, not `date`.",
            ),
            (
                "args { a: string(allow_missing = true) }",
                "`--a` must be given",
            ),
        ] {
            let found = ran(text, &[]);
            if stated.is_empty() {
                assert!(found.is_ok());
                continue;
            }
            let refused = found.map(|(_, said)| said).expect_err(text);
            assert!(refused.contains(stated), "{refused}");
        }
        // A wrong default is refused also where the run gives a value.
        for text in ["args { a: double = \"b\" }", "args { a: double = f(1) }"] {
            assert!(ran(text, &["--a=1"]).is_err(), "{text}");
        }
        // Without a command, the block alone states what to do.
        let mut session = Session::new();
        let failure = session.run("args { file: string }", &mut Transcript::default());
        let refused = message_text(&failure.expect_err("a refusal").error);
        for stated in [
            "`file` must have a value here, since it has no default.",
            ":run study.r8 --file=...",
        ] {
            assert!(refused.contains(stated), "{refused}");
        }
    }

    /// The path of a file is a word, and the default of a file that a run does not take is not
    /// read.
    #[test]
    fn a_file_is_given_by_its_path() {
        let place = Directory::new("file-argument");
        let csv = place.file("labs.csv");
        std::fs::write(&csv, "id\n1\n").expect("a file");
        let text = "args { x: File = File(\"/nowhere/a.csv\") }\nn = x";
        let given = format!("--x={csv}");
        let (session, _) = ran(text, &[&given]).unwrap_or_else(|e| panic!("{e}"));
        assert!(matches!(session.get("n"), Some(Value::File(_))));
        let refused = ran(text, &[]).map(|(_, said)| said).expect_err("no file");
        assert!(refused.contains("/nowhere/a.csv"), "{refused}");
        assert!(Path::new(&csv).exists());
    }

    #[test]
    fn the_words_after_a_file_are_those_of_a_shell() {
        for (text, words) in [
            ("--a=1  --b=2", &["--a=1", "--b=2"][..]),
            ("--a=\"New York\" --b=2", &["--a=New York", "--b=2"]),
            ("\"--a=New York\"", &["--a=New York"]),
            ("--a='x \"y\"'", &["--a=x \"y\""]),
            ("--a=[\"b c\", \"d\"]", &["--a=[\"b c\", \"d\"]"]),
            ("--a='[\"b c\", \"d\"]'", &["--a=[\"b c\", \"d\"]"]),
            ("--a=\"b\\\" c\"", &["--a=b\" c"]),
            ("--a=", &["--a="]),
            ("", &[]),
        ] {
            assert_eq!(words_of(text), words, "{text}");
        }
    }

    /// The log holds the value that a run took, from which its text gives the value again.
    #[test]
    fn the_log_holds_the_values_of_a_run() {
        let text = "args {\n  /// Why.\n  #[unit(\"mg/L\")]\n  cutoff: double = 0.5,\n  \
                    site: string = \"a\",\n}\nb = cutoff * 2";
        let (session, _) = ran(text, &["--cutoff=50"]).expect("a run");
        let texts: Vec<_> = session.log().entries().iter().map(|e| e.text()).collect();
        assert_eq!(
            texts,
            [
                "args {#[unit(\"mg/L\")]\n  cutoff: double = 50}",
                "args {site: string = \"a\"}",
                "b = cutoff * 2"
            ]
        );
        assert_eq!(session.rationale("cutoff"), Some("Why."));
        assert_eq!(session.log().entries()[2].reads(), [0]);
        // The code of a value holds the block with the arguments that it reads.
        assert_eq!(
            session.log().code_of(2),
            "args {\n  /// Why.\n  #[unit(\"mg/L\")]\n  cutoff: double = 50,\n}\n\nb = cutoff * 2\n"
        );
        // The next run takes the defaults.
        let (mut session, _) = ran(text, &["--cutoff=50"]).expect("a run");
        session
            .run(text, &mut Transcript::default())
            .expect("a run");
        assert_eq!(
            session.get("cutoff").map(Value::text).as_deref(),
            Some("0.5")
        );
    }
}

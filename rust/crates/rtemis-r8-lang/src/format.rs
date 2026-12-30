//! The layout of a text of statements in r8's one style.
//!
//! The formatter reads the tokens of a text and the comments between them, and lays
//! them out again: what fits in [`WIDTH`] characters stands on one line, and what does
//! not takes one line for each of its parts. The tree decides only the
//! brackets that take a comma after their last part: an expression takes none.

use std::collections::HashSet;

use rtemis_r8_parser::{Mode, SourceSpan, Token, Tokens, asides, infix_precedence};

use crate::error::SyntaxError;
use crate::parse::parse;
use crate::tree::{
    Attribute, AttributeValue, Call, Columns, Members, Parameter, Statement, StatementKind, Value,
    ValueKind, VariantKind,
};

/// The characters of a line at most, without the comment at its end.
const WIDTH: usize = 80;

/// The spaces of one step of the indentation.
pub(crate) const STEP: usize = 2;

/// `text -> text`: the statements of `text` in r8's one style, or the first refusal of
/// a text that [`parse()`] does not read.
///
/// - A call or a list that fits in 80 characters stands on one line. Otherwise each part
///   has its own line, with a comma after the last one where the grammar takes it.
/// - `|>` ends its line, and each step of a pipeline has its own. A pipeline within a
///   calculation, or within brackets, stays on one line where it fits.
/// - Each entry of braces, `{n: n()}`, has its own line. The braces of an `if` and of a
///   rule hold one value, which stays on their line where it fits.
/// - The braces of a `workflow` end its first line, or the last line of its parameters,
///   and each step begins a line of its own.
/// - Each argument of the block `args`, each field of a `struct`, each column of a `table`,
///   each variant of an `enum`, and each rule of its block `rules` begins a line, below a line for each of its
///   attributes. An attribute stays on one line where it fits.
/// - A long calculation goes on after its operators of the lowest precedence.
/// - Numbers, strings, names, parentheses, comments, and passages of prose stay as written. A comment on a
///   line of its own keeps its line, and one after code stays after the same token. One
///   empty line between statements, or between the parts in a bracket, stays, and several
///   become one.
/// - The lines end as those of `text` do, and the last line has an end.
///
/// # Panics
///
/// Where the new text has other tokens or comments than `text`, or would be laid out in
/// another way again: a fault of the formatter, whose text no caller may write.
pub fn format(text: &str) -> Result<String, SyntaxError> {
    let new = lay_out(text)?;
    let is_faithful = contents(&new).ok() == contents(text).ok();
    assert!(is_faithful, "the formatter changed the content of a text");
    let again = lay_out(&new).ok();
    assert!(again.as_ref() == Some(&new), "the formatter is not stable");
    Ok(new)
}

/// A comment on a line of its own, or a passage of prose with its marks.
struct Comment<'a> {
    text: &'a str,
    /// Whether an empty line stands before it.
    is_apart: bool,
}

/// A token but for a comma and the end of a line, with the comments beside it.
struct Part<'a> {
    token: Token,
    text: &'a str,
    /// Whether it begins a statement, a step of a `workflow` among them.
    is_first: bool,
    /// Whether it begins a rule of a block `rules`, which no comma divides from the next.
    is_rule: bool,
    /// Whether it is within an attribute, whose braces stay on its line.
    is_of_attribute: bool,
    /// Whether it is a brace around the steps of a `workflow`.
    is_of_steps: bool,
    /// Whether it is a `<` or a `>` around the members of a type.
    is_angle: bool,
    /// Whether an empty line stands directly before it.
    is_apart: bool,
    /// The comments on the lines before it.
    before: Vec<Comment<'a>>,
    /// The comment after it on its line.
    after: Option<&'a str>,
    /// Whether a comma follows.
    comma: bool,
    /// The place of the closing half of an opening bracket, by the count of parts.
    close: usize,
    /// Whether it closes a bracket that takes a comma after its last part.
    takes_comma: bool,
    /// Whether it is a brace around one value, `if a { 1 }`, and not around names
    /// with values, `{a: 1}`.
    is_block: bool,
    /// Whether it is a `|>` that ends its line, whatever the width: one of a statement
    /// that is a pipeline and no calculation with one.
    ends_line: bool,
}

impl Part<'_> {
    fn is_open(&self) -> bool {
        ["(", "[", "{", "#["].iter().any(|p| self.token.is(p))
    }

    fn is_close(&self) -> bool {
        [")", "]", "}"].iter().any(|p| self.token.is(p))
    }

    /// Whether the token ends an operand, so that a `-` after it stands between two.
    fn ends_operand(&self) -> bool {
        match &self.token {
            Token::Name(n) => !["if", "else", "in"].contains(&n.as_str()),
            Token::Punctuation(_) => self.is_close(),
            _ => true,
        }
    }
}

/// The parts of `text`, of which the last is its end.
fn parts(text: &str) -> Result<Vec<Part<'_>>, SyntaxError> {
    let script = parse(text)?;
    let mut places = Places::default();
    script.statements().iter().for_each(|s| places.add(s));
    // The changes to fields of a parent are added after the fields.
    places.attributes.sort_by_key(|a| a.start);
    let Places {
        takes_comma,
        firsts,
        types,
        workflows,
        rules,
        members,
        alone,
        attributes,
    } = places;
    let mut tokens = tokens(text, &types)?.into_iter();
    let mut parts: Vec<Part> = Vec::new();
    let (mut open, mut angles) = (Vec::new(), Vec::new());
    let mut before = Vec::new();
    let mut is_apart = false;
    let mut end = 0;
    loop {
        let (token, at) = tokens.next().expect("the tokens go on to their end");
        if token == Token::LineEnd {
            continue;
        }
        // Between two tokens stand spaces, ends of lines, comments, and passages alone.
        // A line of `///` has the layout of a comment.
        let is_rationale = matches!(token, Token::Rationale(_));
        let gap = &text[end..if is_rationale { at.end } else { at.start } as usize];
        let mut from = 0;
        for (_, place) in asides(gap) {
            let lines = gap[from..place.start].matches('\n').count();
            let aside = &gap[place.clone()];
            match parts.last_mut() {
                Some(last) if from == 0 && lines == 0 && last.after.is_none() => {
                    last.after = Some(aside);
                }
                _ => before.push(Comment {
                    text: aside,
                    is_apart: std::mem::take(&mut is_apart) || lines > usize::from(end + from > 0),
                }),
            }
            from = place.end;
        }
        is_apart |= gap[from..].matches('\n').count() > usize::from(end + from > 0);
        end = at.end as usize;
        if is_rationale {
            continue;
        }
        if token.is(",") {
            parts.last_mut().expect("a comma follows a part").comma = true;
            continue;
        }
        let count = parts.len();
        let is_end = token == Token::End;
        let is_angle = ["<", ">"].iter().any(|p| token.is(p)) && is_within(at, &types);
        let mut part = Part {
            is_of_steps: false,
            is_rule: rules.contains(&at.start),
            is_of_attribute: is_within(at, &attributes),
            is_angle,
            token,
            text: &text[at.start as usize..end],
            is_first: firsts.contains(&at.start),
            is_apart: std::mem::take(&mut is_apart),
            before: std::mem::take(&mut before),
            after: None,
            comma: false,
            close: count,
            takes_comma: takes_comma.contains(&at.end),
            is_block: false,
            ends_line: false,
        };
        if part.is_open() {
            // The braces of the blocks `metadata` and `args` hold entries.
            let is_word = |p: &Part| p.is_first && matches!(p.token, Token::Name(_));
            let follows =
                |p: &Part| !is_word(p) && !p.comma && (p.ends_operand() || p.token.is("else"));
            part.is_block =
                part.token.is("{") && !part.is_first && parts.last().is_some_and(follows);
            part.is_block &= !members.contains(&at.start);
            part.is_block |= alone.contains(&at.start);
            if part.token.is("{") && open.is_empty() && is_within(at, &workflows) {
                (part.is_block, part.is_of_steps) = (true, true);
            }
            open.push(count);
        } else if part.is_close() {
            let opening: usize = open.pop().expect("the brackets of a script match");
            parts[opening].close = count;
            part.is_block = parts[opening].is_block;
            part.is_of_steps = parts[opening].is_of_steps;
            // The parameters stand after `workflow` and the name.
            let word = opening.checked_sub(2).map(|i| &parts[i]);
            part.takes_comma |= open.is_empty()
                && is_within(at, &workflows)
                && word.is_some_and(|p| p.is_first && p.token.is("workflow"));
        }
        // A line ends within the members of a type only where a bracket is open around them.
        if part.is_angle && !open.is_empty() {
            match part.token.is("<") {
                true => angles.push(count),
                false => parts[angles.pop().expect("the angles of a type match")].close = count,
            }
        }
        parts.push(part);
        if is_end {
            return Ok(parts);
        }
    }
}

/// The places in a text that decide its layout and that its tokens do not show.
#[derive(Default)]
struct Places {
    /// The end of each bracket that takes a comma after its last part.
    takes_comma: HashSet<u32>,
    /// The start of each statement, a step of a `workflow` among them.
    firsts: HashSet<u32>,
    /// The types, in the text's order.
    types: Vec<SourceSpan>,
    /// The workflows, in the text's order.
    workflows: Vec<SourceSpan>,
    /// The start of each rule of a block `rules`, and of each condition of an `assert`.
    rules: HashSet<u32>,
    /// The start of each brace before the fields, columns, or variants of a declaration, or before its
    /// rules.
    members: HashSet<u32>,
    /// The start of the braces of each `assert` that stands on one line where it fits: it holds
    /// one condition without a rationale.
    alone: HashSet<u32>,
    /// The attributes, in the text's order.
    attributes: Vec<SourceSpan>,
}

impl Places {
    fn add(&mut self, s: &Statement) {
        self.firsts.insert(s.span().start);
        match s.kind() {
            StatementKind::Binding { value, .. } | StatementKind::Value(value) => {
                brackets_of(value, &mut self.takes_comma);
            }
            StatementKind::Metadata(record) => {
                brackets_of(record, &mut self.takes_comma);
            }
            StatementKind::Workflow(w) => {
                self.workflows.push(s.span());
                w.parameters().iter().for_each(|p| self.add_parameter(p));
                self.add_type(w.result().span, &w.tables);
                w.steps().iter().for_each(|s| self.add(s));
            }
            StatementKind::Arguments(arguments) => {
                self.takes_comma.insert(s.span().end);
                for a in arguments {
                    self.add_attributes(a.attributes());
                    self.add_parameter(a.parameter());
                }
            }
            StatementKind::Struct(of) => {
                self.add_attributes(of.attributes());
                self.add_members(&of.members);
            }
            StatementKind::Table(of) => {
                self.add_attributes(of.attributes());
                self.add_members(&of.columns.members);
            }
            StatementKind::Enum(of) => {
                self.add_attributes(of.attributes());
                self.members.insert(of.braces.start);
                self.takes_comma.insert(of.braces.end);
                for v in of.variants() {
                    self.add_attributes(v.attributes());
                    if let VariantKind::Fields(f) = v.kind() {
                        self.add_members(&f.members);
                    }
                }
            }
            StatementKind::Assertion(of) => {
                // The braces close the statement, after the last condition.
                let is_alone = matches!(of.conditions(), [c] if c.rationale().is_none());
                let braces = match is_alone {
                    true => &mut self.alone,
                    false => &mut self.members,
                };
                braces.insert(of.opening);
                for c in of.conditions() {
                    if !is_alone {
                        self.rules.insert(c.value().span().start);
                    }
                    brackets_of(c.value(), &mut self.takes_comma);
                }
            }
            StatementKind::Type(of) => self.add_type(of.ty().span, of.tables()),
            StatementKind::Namespace(_) => {}
        }
    }

    /// Adds the type `ty` but for the braces of its `tables`, whose own types are added in
    /// their place: a `<` of a rule there is an operator.
    fn add_type(&mut self, ty: SourceSpan, tables: &[Columns]) {
        let mut start = ty.start;
        for t in tables {
            let braces = t.span();
            self.types.push(SourceSpan {
                start,
                end: braces.start,
            });
            self.add_members(&t.members);
            start = braces.end;
        }
        self.types.push(SourceSpan { start, end: ty.end });
    }

    fn add_members(&mut self, of: &Members) {
        self.members.insert(of.braces.start);
        for f in &of.fields {
            self.add_attributes(f.attributes());
            self.add_parameter(&f.parameter);
        }
        for o in &of.overrides {
            self.add_attributes(o.attributes());
            if let Some(value) = o.default() {
                brackets_of(value, &mut self.takes_comma);
            }
        }
        // The fields end in a comma, and the block `rules` in none.
        let Some(rules) = &of.rules else {
            self.takes_comma.insert(of.braces.end);
            return;
        };
        self.members.insert(rules.braces.start);
        for r in &rules.rules {
            self.rules.insert(r.start());
            brackets_of(r.value(), &mut self.takes_comma);
        }
    }

    fn add_attributes(&mut self, attributes: &[Attribute]) {
        for a in attributes {
            self.attributes.push(a.span());
            if let AttributeValue::Extension { value, .. } = a.value() {
                brackets_of(value, &mut self.takes_comma);
            }
        }
    }

    fn add_parameter(&mut self, p: &Parameter) {
        self.add_type(p.ty().span, &p.tables);
        if let Some(value) = p.default() {
            brackets_of(value, &mut self.takes_comma);
        }
    }
}

/// Whether `at` is in one of `spans`, which stand in the text's order.
fn is_within(at: SourceSpan, spans: &[SourceSpan]) -> bool {
    let after = spans.partition_point(|s| s.start <= at.start);
    after > 0 && at.end <= spans[after - 1].end
}

/// The tokens of `text`. A `>=` that ends one of `types` is `>` and the `=` of a default.
fn tokens(text: &str, types: &[SourceSpan]) -> Result<Vec<(Token, SourceSpan)>, SyntaxError> {
    let mut read = Tokens::new(text, Mode::Statements)?;
    let mut tokens = Vec::new();
    loop {
        let (token, at) = read.next();
        let middle = at.start + 1;
        let first = SourceSpan { end: middle, ..at };
        if token.is(">=") && is_within(first, types) {
            let last = SourceSpan {
                start: middle,
                ..at
            };
            tokens.push((Token::Punctuation(">"), first));
            tokens.push((Token::Punctuation("="), last));
            continue;
        }
        let is_end = token == Token::End;
        tokens.push((token, at));
        if is_end {
            return Ok(tokens);
        }
    }
}

/// Adds to `ends` the end of each bracket of `value` that takes a comma after its last
/// part. The brackets of a call with a namespace stay as written: a comma decides there
/// whether the call is also an expression.
fn brackets_of(value: &Value, ends: &mut HashSet<u32>) {
    match value.kind() {
        ValueKind::Call(call) => brackets_of_call(call, ends),
        ValueKind::Pipeline { input, calls, .. } => {
            brackets_of(input, ends);
            calls.iter().for_each(|c| brackets_of_call(c, ends));
        }
        ValueKind::List(items) => {
            ends.insert(value.span().end);
            items.iter().for_each(|v| brackets_of(v, ends));
        }
        ValueKind::Record(entries) => {
            ends.insert(value.span().end);
            entries.iter().for_each(|e| brackets_of(e.value(), ends));
        }
        ValueKind::Expression(_) | ValueKind::Nothing | ValueKind::Variant { .. } => {}
    }
}

fn brackets_of_call(call: &Call, ends: &mut HashSet<u32>) {
    if call.namespace().is_none() {
        ends.insert(call.span().end);
        let values = call.arguments().iter().map(|a| a.value());
        values.for_each(|v| brackets_of(v, ends));
    }
}

/// The tokens and the comments of a text.
#[derive(PartialEq)]
struct Contents {
    /// The tokens but for the comma after a last part, and `\n` before each statement.
    tokens: Vec<String>,
    /// The comments, each with the count of tokens before it, commas not counted.
    comments: Vec<(usize, String)>,
}

fn contents(text: &str) -> Result<Contents, SyntaxError> {
    let parts = parts(text)?;
    let (mut tokens, mut comments) = (Vec::new(), Vec::new());
    // The lines of a passage of prose may end in both ways, and those of the new text in one.
    let of_lines = |c: &Comment| c.text.replace("\r\n", "\n");
    for (i, p) in parts.iter().enumerate() {
        comments.extend(p.before.iter().map(|c| (i, of_lines(c))));
        comments.extend(p.after.map(|c| (i + 1, c.to_string())));
        tokens.extend((p.is_first || p.is_rule).then(|| "\n".to_string()));
        tokens.push(p.text.to_string());
        tokens.extend((p.comma && !parts[i + 1].is_close()).then(|| ",".to_string()));
    }
    Ok(Contents { tokens, comments })
}

/// The new text of `text`, before it is checked.
fn lay_out(text: &str) -> Result<String, SyntaxError> {
    let mut l = Layout {
        parts: parts(text)?,
        out: String::new(),
        indent: 0,
        is_new_line: true,
        comment: None,
    };
    let last = l.parts.len() - 1;
    let mut start = 0;
    // The indentation of the statements, that of the steps within a `workflow`.
    let mut indent = 0;
    while start <= last {
        let ends_steps = |p: &Part| p.is_of_steps && p.is_close();
        let is_next = |i: &usize| {
            let part = &l.parts[*i];
            *i == last || part.is_first || ends_steps(part)
        };
        let end = (start + 1..=last).find(is_next).unwrap_or(last + 1);
        if ends_steps(&l.parts[start]) {
            indent = 0;
            l.close(start, STEP, 0);
            start = end;
            continue;
        }
        let opens_steps = l.parts[end - 1].is_of_steps;
        let follows_brace = start > 0 && l.parts[start - 1].is_of_steps && indent > 0;
        if start > 0 {
            l.new_line(indent);
        }
        l.begin(start, start > 0 && !follows_brace);
        if opens_steps {
            l.lay_declaration(start, end);
            indent = STEP;
        } else if start < last {
            l.mark_steps(start, end);
            let below = l.lay_attributes(start, indent);
            l.lay(below, end, indent, 0);
        }
        start = end;
    }
    let mut new = l.out.trim_end().to_string();
    if !new.is_empty() {
        new.push('\n');
    }
    if text.contains("\r\n") {
        // The lines of a passage of prose have their ends as written.
        new = new.replace("\r\n", "\n").replace('\n', "\r\n");
    }
    Ok(new)
}

/// The new text as far as it is written.
struct Layout<'a> {
    parts: Vec<Part<'a>>,
    out: String,
    /// The indentation of the line, written with its first text.
    indent: usize,
    /// Whether the line holds no text.
    is_new_line: bool,
    /// The comment that ends the line, written before its end.
    comment: Option<&'a str>,
}

impl Layout<'_> {
    fn new_line(&mut self, indent: usize) {
        if let Some(comment) = self.comment.take() {
            self.out += "  ";
            self.out += comment;
        }
        self.out.push('\n');
        self.indent = indent;
        self.is_new_line = true;
    }

    fn write(&mut self, text: &str) {
        if self.is_new_line {
            self.out += &" ".repeat(self.indent);
        }
        self.is_new_line = false;
        self.out += text;
    }

    /// The characters of the line.
    fn column(&self) -> usize {
        match self.is_new_line {
            true => self.indent,
            false => self.out.chars().rev().take_while(|c| *c != '\n').count(),
        }
    }

    /// Writes the comments before the part `i`, at the start of a line, and the empty
    /// lines between them; the first empty line where `is_apart`.
    fn begin(&mut self, i: usize, mut is_apart: bool) {
        for c in std::mem::take(&mut self.parts[i].before) {
            if c.is_apart && is_apart {
                self.out.push('\n');
            }
            self.write(c.text);
            self.new_line(self.indent);
            is_apart = true;
        }
        if self.parts[i].is_apart && is_apart {
            self.out.push('\n');
        }
    }

    /// Goes to a new line, at `indent`, where a comment stands before the part `i`.
    fn pass_comments(&mut self, i: usize, indent: usize) {
        let is_commented = self.comment.is_some() || !self.parts[i].before.is_empty();
        if is_commented && !self.is_new_line {
            self.new_line(indent);
        }
        for c in std::mem::take(&mut self.parts[i].before) {
            self.write(c.text);
            self.new_line(self.indent);
        }
    }

    /// Writes the part `i`, on a line at `indent` where a comment stands before it.
    fn part(&mut self, i: usize, indent: usize) {
        self.pass_comments(i, indent);
        if !self.is_new_line && self.is_spaced(i) {
            self.write(" ");
        }
        self.write(self.parts[i].text);
        self.comment = self.parts[i].after;
    }

    /// Whether the part `i` is a `-` or a `!` before its one operand.
    fn is_prefix(&self, i: usize) -> bool {
        let is_after = |p: &Part| !p.comma && p.ends_operand();
        let token = &self.parts[i].token;
        token.is("!") || token.is("-") && (self.parts[i].is_first || !is_after(&self.parts[i - 1]))
    }

    /// Whether the part `i` is the first `|` of a function, `|v| v > 1`.
    fn opens_function(&self, i: usize) -> bool {
        let follows = |p: &Part| !p.comma && p.ends_operand();
        self.parts[i].token.is("|") && (i == 0 || !follows(&self.parts[i - 1]))
    }

    /// Whether a space stands between the part `i` and the one before it on its line.
    fn is_spaced(&self, i: usize) -> bool {
        let (before, part) = (&self.parts[i - 1], &self.parts[i]);
        let is_any = |t: &Token, of: &[&str]| of.iter().any(|p| t.is(p));
        if part.is_close() {
            return part.is_block;
        }
        if before.comma {
            return true;
        }
        if before.is_open() {
            return before.is_block;
        }
        // The element of a function has its bars at its name: `|v| v > 1`.
        if self.opens_function(i - 1) || i > 1 && self.opens_function(i - 2) {
            return false;
        }
        let is_name = matches!(before.token, Token::Name(_)) && before.ends_operand();
        let is_joined = is_any(&part.token, &[":", "::"])
            || part.token.is(".") && before.ends_operand()
            || part.token.is("(") && (is_name || before.is_angle)
            || part.token.is("[") && before.ends_operand()
            || part.is_angle
            || before.is_angle && before.token.is("<");
        !is_joined && !is_any(&before.token, &["@", ".", "::"]) && !self.is_prefix(i - 1)
    }

    /// The places from `start` to `end` outside the brackets among them.
    fn outer(&self, start: usize, end: usize) -> impl Iterator<Item = usize> {
        let next = |i: &usize| Some(self.parts[*i].close.max(*i) + 1);
        std::iter::successors(Some(start), next).take_while(move |i| *i < end)
    }

    /// Marks each `|>` between the steps of the statement from `start` to `end`.
    fn mark_steps(&mut self, start: usize, end: usize) {
        let outer: Vec<usize> = self.outer(start, end).collect();
        let is_calculated = |i: &usize| self.precedence(*i).is_some();
        if !self.parts[start].token.is("if") && !outer.iter().any(is_calculated) {
            for i in outer {
                self.parts[i].ends_line = self.parts[i].token.is("|>");
            }
        }
    }

    /// The precedence of the part `i` where it is an operator between two operands.
    fn precedence(&self, i: usize) -> Option<u8> {
        match self.is_prefix(i) || self.parts[i].is_angle {
            true => None,
            false => infix_precedence(&self.parts[i].token),
        }
    }

    /// The parts from `start` to `end` on one line, where no comment stands between them
    /// and no `|>` that ends its line and no braces with entries are among them.
    fn flat(&self, start: usize, end: usize) -> Option<String> {
        let mut line = String::new();
        for i in start..end {
            let part = &self.parts[i];
            if i > start && !part.before.is_empty() || i + 1 < end && part.after.is_some() {
                return None;
            }
            let has_entries =
                part.token.is("{") && !part.is_block && !part.is_of_attribute && part.close > i + 1;
            if has_entries || part.ends_line {
                return None;
            }
            if i > start && self.is_spaced(i) {
                line.push(' ');
            }
            line += part.text;
            if part.comma && i + 1 < end && !self.parts[i + 1].takes_comma {
                line.push(',');
            }
        }
        Some(line)
    }

    /// Writes the parts from `start` to `end`, a whole value, from a line at `indent`,
    /// where `tail` characters follow on the last line.
    fn lay(&mut self, start: usize, end: usize, indent: usize, tail: usize) {
        let next = indent + STEP;
        self.pass_comments(start, next);
        let space = usize::from(!self.is_new_line && self.is_spaced(start));
        if let Some(line) = self.flat(start, end)
            && self.column() + space + line.chars().count() + tail <= WIDTH
        {
            self.write(&" ".repeat(space));
            self.write(&line);
            self.comment = self.parts[end - 1].after;
            return;
        }
        // A name before its value.
        if start + 2 < end && ["=", ":"].iter().any(|p| self.parts[start + 1].token.is(p)) {
            self.part(start, next);
            self.part(start + 1, next);
            return self.lay(start + 2, end, indent, tail);
        }
        let of = |test: &dyn Fn(usize) -> bool| -> Vec<usize> {
            self.outer(start, end).filter(|i| test(*i)).collect()
        };
        if self.parts[start].token.is("if") {
            let braces = of(&|i| self.parts[i].is_block);
            return self.lay_branches(&braces, start, indent);
        }
        // An operator after a pipeline works on its result, so it divides first.
        let precedences = self.outer(start, end).filter_map(|i| self.precedence(i));
        if let Some(lowest) = precedences.min() {
            let operators = of(&|i| self.precedence(i) == Some(lowest));
            return self.lay_between(&operators, start, end, indent, tail);
        }
        let pipes = of(&|i| self.parts[i].token.is("|>"));
        if !pipes.is_empty() {
            return self.lay_between(&pipes, start, end, indent, tail);
        }
        let mut i = start;
        while i < end {
            let close = self.parts[i].close;
            if self.parts[i].is_open() || self.parts[i].is_angle && close > i {
                self.lay_bracket(i, close, indent);
            } else {
                self.part(i, next);
            }
            i = close + 1;
            // Between the members of a type that no bracket is open around.
            if i < end && self.parts[close].comma {
                self.write(",");
            }
        }
    }

    /// Writes the parts from `start` to `end`, a declaration up to the brace that opens its
    /// steps. The parameters take a line each where the declaration does not fit on one.
    fn lay_declaration(&mut self, start: usize, end: usize) {
        let is_flat = self
            .flat(start, end)
            .is_some_and(|l| l.chars().count() <= WIDTH);
        if is_flat {
            return self.lay(start, end, 0, 0);
        }
        // The word, the name, and the parameters.
        let (open, close) = (start + 2, self.parts[start + 2].close);
        self.part(start, STEP);
        self.part(start + 1, STEP);
        match open + 1 < close {
            true => self.lay_bracket(open, close, 0),
            false => self.lay(open, close + 1, 0, 0),
        }
        // The arrow, the type, and the brace.
        self.part(close + 1, STEP);
        self.lay(close + 2, end - 1, 0, 2);
        self.part(end - 1, 0);
    }

    /// Writes the values from `start` to `end` that the parts at `between` divide, each
    /// of these at the end of a line.
    fn lay_between(
        &mut self,
        between: &[usize],
        start: usize,
        end: usize,
        indent: usize,
        tail: usize,
    ) {
        let next = indent + STEP;
        let (mut from, mut at) = (start, indent);
        for &i in between {
            self.lay(from, i, at, 1 + self.parts[i].text.len());
            self.part(i, next);
            from = i + 1;
            // `site in [` opens a list on the line of its operator.
            if !self.parts[from].token.is("[") || self.parts[i].token.is("|>") {
                self.new_line(next);
                at = next;
            }
        }
        self.lay(from, end, at, tail);
    }

    /// Writes the branches of an `if` from `start`, the value of each on its own line
    /// between its braces, which are at `braces`.
    fn lay_branches(&mut self, braces: &[usize], start: usize, indent: usize) {
        let next = indent + STEP;
        let mut from = start;
        for &open in braces {
            // `if`, `else`, or `else if`, and a condition.
            while from < open && ["if", "else"].iter().any(|p| self.parts[from].token.is(p)) {
                self.part(from, next);
                from += 1;
            }
            if from < open {
                self.lay(from, open, indent, 2);
            }
            let close = self.parts[open].close;
            self.lay_bracket(open, close, indent);
            from = close + 1;
        }
    }

    /// Writes the attributes from `start`, each on a line of its own at `indent`, and gives the
    /// place of the part below them.
    fn lay_attributes(&mut self, mut start: usize, indent: usize) -> usize {
        while self.parts[start].token.is("#[") {
            let after = self.parts[start].close + 1;
            self.lay(start, after, indent, 0);
            self.new_line(indent);
            self.begin(after, true);
            start = after;
        }
        start
    }

    /// Writes the bracket from `open` to `close`, each of its parts on its own line.
    fn lay_bracket(&mut self, open: usize, close: usize, indent: usize) {
        let next = indent + STEP;
        self.part(open, next);
        let takes_comma = self.parts[close].takes_comma;
        let mut start = open + 1;
        while start < close {
            let last = {
                let mut places = self.outer(start, close).map(|i| self.parts[i].close);
                places.find(|i| self.parts[*i].comma || self.parts[*i + 1].is_rule)
            };
            let end = last.unwrap_or(close - 1) + 1;
            self.new_line(next);
            self.begin(start, start > open + 1);
            start = self.lay_attributes(start, next);
            let has_comma = takes_comma || self.parts[end - 1].comma;
            self.lay(start, end, next, usize::from(has_comma));
            if has_comma {
                self.write(",");
            }
            start = end;
        }
        self.close(close, next, indent);
    }

    /// Writes the closing half of a bracket on a line of its own at `indent`, after the
    /// comments before it, which stand at `next`.
    fn close(&mut self, close: usize, next: usize, indent: usize) {
        if !self.parts[close].before.is_empty() {
            self.new_line(next);
            self.parts[close].is_apart = false;
            let is_empty = self.parts[close - 1].close == close;
            self.begin(close, !is_empty);
        }
        // The comments before it have ended their line.
        match self.is_new_line {
            true => self.indent = indent,
            false => self.new_line(indent),
        }
        self.write(self.parts[close].text);
        self.comment = self.parts[close].after;
    }
}

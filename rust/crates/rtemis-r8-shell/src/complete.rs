//! What a text can go on with at the cursor: functions, columns, names of the
//! session, arguments, their values, and files.

use std::path::Path;

use rtemis_r8::ir::type_text::{self, base_type_word};
use rtemis_r8::ir::{FieldType, ParamDef};
use rtemis_r8::layout::short_type;
use rtemis_r8::metadata::ColumnKind;
use rtemis_r8::name::is_identifier;
use rtemis_r8::rules::each::{ARGUMENTS, ArgumentTakes};
use rtemis_r8::rules::operand_counts;
use rtemis_r8::table::owned::OwnedColumn;
use rtemis_r8_lang::{SourceSpan, StatementKind, parse};
use rtemis_r8_parser::{
    Form, Mode, Operator, Token, Tokens, is_expression_function, is_na_rm_allowed, r8_function,
    r8_spelling,
};

use crate::Transcript;
use crate::call::{CALCS, FUNCTIONS, MAP, RULE, Takes, first_position};
use crate::file_values::{DIRECTORY, FILE, makes_file};
use crate::files::is_path;
use crate::help::FunctionHelp;
use crate::parameters::{Parameters, ends_value};
use crate::remove::REMOVE;
use crate::session::{Run, SYNTAX, Session};
use crate::value::{Table, Value};
use crate::workflow::FORMAT_SHELL;
use crate::{block, editing, files, help, words};

/// A text that the statement at the cursor can go on with.
#[derive(Debug, Clone, PartialEq, Eq)]
#[non_exhaustive]
pub struct Completion {
    /// The text, such as `filter(`, `crp`, or `"left"`.
    pub text: String,
    /// The part of the statement that `text` replaces. It ends at the cursor, or after
    /// the closing quote that stands there, which a directory, whose path goes on,
    /// leaves where it is.
    pub at: SourceSpan,
    /// What the text names: the type of a column, the purpose of a function or of a
    /// field, or the values that an argument takes; empty where the text says so itself.
    pub about: String,
}

/// A bracket that is open at the cursor, or the statement itself.
struct Open {
    of: Within,
    /// Where the value or the argument at the cursor begins.
    start: usize,
    /// Where the last `|>` of that value begins.
    pipe: Option<usize>,
}

/// What a menu says of the item that a function reads.
const ITEM: &str = "the item that the function reads";

/// The functions around the end of `text`; `None` where it has a token that r8 lacks.
fn parameters(text: &str) -> Option<Parameters> {
    let mut tokens = Tokens::new(text, Mode::Statements).ok()?;
    let mut found = Parameters::default();
    let mut before = Token::LineEnd;
    loop {
        let (token, _) = tokens.next();
        if matches!(token, Token::End) {
            return Some(found);
        }
        found.read(&before, &token);
        before = token;
    }
}

enum Within {
    /// The statement, a list, or parentheses in a calculation.
    Value,
    /// The arguments of the function of a calculation, such as `mean`.
    Function(OpenFunction),
    List,
    /// Braces, and whether the cursor is after the `:` of an entry.
    Record {
        in_entry: bool,
    },
    Call(OpenCall),
}

/// The call of a function of a calculation, up to the cursor.
#[derive(Default)]
struct OpenFunction {
    name: String,
    /// The operands before the one at the cursor.
    operands: usize,
    /// Whether the call has an argument with a name, after which no other comes.
    is_named: bool,
}

impl Within {
    /// Whether the argument at the cursor is a function of an item: the second one of
    /// `any()`, `all()`, `map()`, and `filter()`. A condition of `filter()` over a table
    /// reads columns.
    fn takes_function(&self) -> bool {
        match self {
            Within::Function(f) => ["any", "all"].contains(&&*f.name) && f.operands == 1,
            _ => false,
        }
    }
}

impl OpenFunction {
    /// What stands where an argument begins: `operands`, where the function takes one
    /// more, and first `skip_missing = true`, after the operands that it needs.
    fn go_on(&self, mut operands: Found) -> Found {
        // `filter(` and `map(` open a call over a table.
        let is_named = |op: &&Operator| {
            is_expression_function(&self.name)
                && r8_spelling(**op, Form::Function) == Some(&self.name)
        };
        let Some(op) = Operator::ALL.iter().find(is_named) else {
            return operands;
        };
        let counts = operand_counts(*op).unwrap_or(0..=usize::MAX);
        // The second operand of `quantile()` is a probability, and no column.
        let is_probability = *op == Operator::Quantile && self.operands == 1;
        if self.is_named || self.operands >= *counts.end() || is_probability {
            operands.clear();
        }
        if is_na_rm_allowed(*op) && !self.is_named && self.operands >= *counts.start() {
            let about = "leaves out the missing values";
            operands.insert(0, ("skip_missing = true".to_string(), about.to_string()));
        }
        operands
    }
}

/// A call of one of the shell's functions, or of `each()`, up to the cursor.
#[derive(Default)]
struct OpenCall {
    function: String,
    /// The text before the `|>` of the call.
    piped: Option<String>,
    /// The names and the texts of the arguments before the one at the cursor.
    before: Vec<(Option<String>, String)>,
    /// The name of the argument at the cursor.
    name: Option<String>,
}

impl OpenCall {
    /// The parameter of `params` that takes the argument at the cursor. One without a name
    /// goes to one of the first `positional`, by the arguments without a name before it.
    fn parameter<'a>(
        &self,
        params: &'a [ParamDef],
        positional: Option<usize>,
    ) -> Option<&'a ParamDef> {
        if let Some(n) = &self.name {
            return params.iter().find(|p| p.name() == n);
        }
        let unnamed = self.before.iter().filter(|(n, _)| n.is_none()).count();
        let place = first_position(params, self.piped.is_some()) + unnamed;
        let p = params
            .get(place)
            .filter(|_| positional.is_none_or(|n| place < n))?;
        let is_given = |(n, _): &(Option<String>, String)| n.as_deref() == Some(p.name());
        (!self.before.iter().any(is_given)).then_some(p)
    }

    /// The text that the call gives for the parameter `name` of `params`.
    fn given(&self, params: &[ParamDef], name: &str) -> Option<&str> {
        let of_name = |(n, _): &&(Option<String>, String)| n.as_deref() == Some(name);
        if let Some((_, text)) = self.before.iter().find(of_name) {
            return Some(text);
        }
        let place = params.iter().position(|p| p.name() == name)?;
        let mut unnamed = self.before.iter().filter(|(n, _)| n.is_none());
        match (&self.piped, place) {
            (Some(piped), 0) => Some(piped),
            (Some(_), place) => unnamed.nth(place - 1).map(|(_, t)| &**t),
            (None, place) => {
                let place = place.checked_sub(first_position(params, false))?;
                unnamed.nth(place).map(|(_, t)| &**t)
            }
        }
    }
}

/// The texts of one place and what each names.
type Found = Vec<(String, String)>;

impl Session {
    /// `(text, cursor) -> completions`: what `text` can go on with at the byte
    /// `cursor`, in the order in which a menu shows it: functions, the columns of
    /// the table that the call at the cursor takes, the names of the session, the
    /// arguments of the call, the values of an argument that takes a few, the files of a
    /// directory, and the fields of the block `metadata`. After the names that begin with the
    /// word come those that do so without their underscores, `type_of(` for `typeo`, and
    /// those of which a later word does, `read_table(` for `tab`. The steps of a pipeline
    /// before the cursor run over tables without rows, and read and write no file.
    ///
    /// The commands `:run` and `:save` of the prompt complete too, the first with the
    /// scripts of a directory and the second with the names after its file.
    pub fn completions(&self, text: &str, cursor: usize) -> Vec<Completion> {
        let Some(before) = text.get(..cursor) else {
            return Vec::new();
        };
        // The commands belong to the prompt.
        if !self.follows
            && let Some(found) = self.after_command(before)
        {
            return found;
        }
        let Some((mut start, in_string)) = word(before) else {
            return Vec::new();
        };
        // `Sepal.Le` begins the column `Sepal.Length`, which is completed with its
        // backticks or its quotes.
        let with_dot = dotted_word(before, start).filter(|_| !in_string);
        start = with_dot.unwrap_or(start);
        let is_closed = editing::is_closed(text, cursor);
        let typed = before[start..].trim_start_matches(['"', '`']);
        let mut found = match block::fields_at(text, start, cursor) {
            Some(fields) => fields,
            None => match block::of_arguments(before, start) {
                Some(found) => found,
                None => self.found(before, start, in_string).unwrap_or_default(),
            },
        };
        found.retain(|(t, _)| *t != before[start..]);
        if with_dot.is_some() {
            found.retain(|(t, _)| t.contains('.'));
        }
        // A name in backticks is no function's and no argument's.
        if before[start..].starts_with('`') {
            found.retain(|(t, _)| t.starts_with('`') || !(t.ends_with('(') || t.contains(" = ")));
        }
        let mut matching: Vec<_> = found
            .into_iter()
            .filter_map(|f| Some((fit(&f.0, typed)?, f)))
            .collect();
        // The sort keeps the order of the texts of each kind.
        matching.sort_by_key(|(fit, _)| *fit);
        let completion = |(_, (text, about)): (Fit, (String, String))| {
            let goes_on = text.starts_with('"') && !text.ends_with('"');
            let end = cursor + usize::from(is_closed && !goes_on);
            let at = SourceSpan {
                start: start as u32,
                end: end as u32,
            };
            Completion { text, at, about }
        };
        matching.into_iter().map(completion).collect()
    }

    /// The texts in quotes that r8 knows at the byte `start` of `text`: words that it takes there,
    /// such as `"left"`, and the names of the columns of the table there. The words that the type
    /// of a workflow's parameter lists are the user's own, and none of r8's.
    pub(crate) fn words_at(&self, text: &str, start: usize) -> Vec<String> {
        let of_workflow = |f: &str| self.workflow(f).is_some() || self.get(f).is_some();
        let call = self.open_call(&text[..start]);
        if call.is_none_or(|c| of_workflow(&c.0)) {
            return Vec::new();
        }
        let found = self.found(&text[..start + 1], start, true);
        let words = found.into_iter().flatten().map(|(word, _)| word);
        words.filter(|w| w.starts_with('"')).collect()
    }

    /// What can stand in `text` at the byte `start`, where a word begins, or a
    /// string where `in_string`.
    fn found(&self, text: &str, start: usize, in_string: bool) -> Option<Found> {
        let (open, last) = opened(&text[..start], &|f| self.is_called(f))?;
        let typed = &text[start..];
        // The mark has a meaning in a call that reads columns.
        if last.is("@") && !open.iter().any(|o| matches!(o.of, Within::Call(_))) {
            return None;
        }
        if last.is("@") {
            return Some(self.held(|_| true));
        }
        if last.is("|>") && !in_string {
            return Some(self.after_pipe(&open, text));
        }
        // An operator, and no value, follows a value.
        if ends_value(&last) {
            return None;
        }
        // The name of a parameter is the user's own.
        let parameters = parameters(&text[..start])?;
        if parameters.is_naming() {
            return None;
        }
        let named: Vec<&str> = parameters.names().rev().collect();
        // The items that the functions at the cursor read, the innermost first; `depth` is
        // the number of the functions, of which one at most has no name.
        let items = |depth: usize| -> Found {
            let unnamed = (depth > named.len()).then(|| ".x".to_string());
            let names = unnamed.into_iter().chain(named.iter().map(|n| bare(n)));
            names.map(|n| (n, ITEM.to_string())).collect()
        };
        let depth = open.iter().filter(|o| o.of.takes_function()).count();
        let begins_function = open
            .last()
            .is_some_and(|o| o.of.takes_function() && text[o.start..start].trim().is_empty());
        let place = open.iter().rposition(|o| matches!(o.of, Within::Call(_)));
        let Some(place) = place else {
            // `mean([1, missing], skip_missing = true)`, a calculation without a table.
            if let Some(Open {
                of: Within::Function(f),
                start: from,
                ..
            }) = open.last()
            {
                let begins = text[*from..start].trim().is_empty();
                let mut found = self.over_values(items(depth), typed);
                if begins_function {
                    found = as_functions(found);
                }
                return (!in_string).then(|| if begins { f.go_on(found) } else { found });
            }
            if open.len() > 1 {
                let is_value = open.last().is_some_and(|o| matches!(o.of, Within::Value));
                return (!in_string && is_value).then(|| self.over_values(items(depth), typed));
            }
            let mut found = self.held(|_| true);
            for (name, _) in &mut found {
                if self.workflow(name).is_some() {
                    name.push('(');
                }
            }
            found.extend(FUNCTIONS.iter().map(|f| function(f)));
            if !typed.is_empty() {
                let of_values = functions(true).into_iter();
                let is_found = |name: &str| FUNCTIONS.contains(&name.trim_end_matches('('));
                found.extend(of_values.filter(|(name, _)| !is_found(name)));
            }
            return (!in_string).then_some(found);
        };
        let Within::Call(call) = &open[place].of else {
            return None;
        };
        if call.function == EACH {
            return self.of_each(&open, place, &text[..start], in_string);
        }
        let inside = open.get(place + 1).map(|o| &o.of);
        // Whether the cursor is where an argument begins.
        let begins = inside.is_none() && text[open[place].start..start].trim().is_empty();
        let (params, positional) = self.parameters_of(&call.function)?;
        let removes = call.function == REMOVE;
        let mut found = match call.parameter(params, positional) {
            // Each argument without a name is one of the names.
            _ if removes && begins && !in_string && call.name.is_none() => {
                let mut held = self.held(|_| true);
                held.retain(|(n, _)| !call.before.iter().any(|(_, given)| given.trim() == n));
                held
            }
            Some(p) if !in_string && self.is_function(call, params, p) => {
                let found = self.over_values(items(depth + 1), typed);
                match begins || begins_function {
                    true => as_functions(found),
                    false => found,
                }
            }
            // The columns of the table, after the items of a function in the condition.
            Some(p) => {
                let mut found = if in_string { Vec::new() } else { items(depth) };
                found.extend(self.of_parameter(call, params, p, inside, begins, typed));
                match begins_function {
                    true => as_functions(found),
                    false => found,
                }
            }
            None => Vec::new(),
        };
        if let Some(Open {
            of: Within::Function(f),
            start: from,
            ..
        }) = open.last()
            && !in_string
            && text[*from..start].trim().is_empty()
        {
            found = f.go_on(found);
        }
        if begins && !in_string && call.name.is_none() {
            let is_open = |(i, p): &(usize, &ParamDef)| {
                files::is_carried(&call.function, p)
                    && !matches!(Takes::of(p), Takes::Unread)
                    && call.given(params, p.name()).is_none()
                    && !(removes && *i == 0)
                    && (*i > 0 || call.piped.is_none())
            };
            let names = params.iter().enumerate().filter(is_open);
            let named = |(_, p): (usize, &ParamDef)| {
                (
                    argument(p.name()),
                    self.argument_help(&call.function, p)
                        .line()
                        .replace('`', ""),
                )
            };
            found.extend(names.map(named));
        }
        Some(found)
    }

    /// The functions that take the value before the last `|>` of `text`, where `open` are the
    /// brackets around it: the steps of a table, and the functions of a calculation for an
    /// array, a single value, and a column.
    fn after_pipe(&self, open: &[Open], text: &str) -> Found {
        let calls = open.iter().rev().find_map(|o| match &o.of {
            Within::Call(c) => Some(c),
            _ => None,
        });
        let reads_columns = calls.is_some_and(|c| {
            let declared = self.parameters_of(&c.function);
            let p = declared.and_then(|(params, n)| Some((params, c.parameter(params, n)?)));
            p.is_some_and(|(params, p)| {
                matches!(Takes::of(p), Takes::Condition | Takes::Entries)
                    && !self.is_function(c, params, p)
            })
        });
        if reads_columns {
            let mut found = functions(false);
            found.retain(|(f, _)| f.strip_suffix('(') != Some(EACH));
            return found;
        }
        let piped = open
            .last()
            .and_then(|o| self.value_of(text[o.start..o.pipe?].trim()));
        let is_within = matches!(open.last(), Some(o) if matches!(o.of, Within::Function(_)));
        let of_values = || {
            let mut found = functions(true);
            found.extend(["filter", MAP].map(function));
            found
        };
        match piped {
            Some(v) if v.is_constant() => of_values(),
            None if is_within => of_values(),
            _ => {
                let is_step = |f: &&&str| {
                    !f.starts_with("read")
                        && !makes_file(f)
                        && ![REMOVE, FORMAT_SHELL, RULE, CALCS].contains(*f)
                };
                let steps = FUNCTIONS.iter().filter(is_step);
                // Files are the arguments of workflows, and no step of a table takes one.
                let mut found = self.held(|v| matches!(v, Value::Workflow(_)));
                for (name, _) in &mut found {
                    name.push('(');
                }
                if !matches!(piped, Some(Value::File(_) | Value::Directory(_))) {
                    found.extend(steps.map(|f| function(f)));
                }
                found
            }
        }
    }

    /// The parameters of the function `name` of the shell, and how many of them take an
    /// argument by position; `None` for all.
    fn parameters_of(&self, name: &str) -> Option<(&[ParamDef], Option<usize>)> {
        let (params, positional, _) = self.declaration(name)?;
        Some((params, positional))
    }

    /// Whether `name` is a function of the shell or a workflow of the session.
    fn is_called(&self, name: &str) -> bool {
        is_function(name) || self.workflow(name).is_some()
    }

    /// The function of the shell in whose parentheses `text` ends, whether a pipeline
    /// gives its first argument, and the name of the argument there.
    pub(crate) fn open_call(&self, text: &str) -> Option<(String, bool, Option<String>)> {
        let (mut open, _) = opened(text, &|f| self.is_called(f))?;
        let is_call = |o: &Open| matches!(&o.of, Within::Call(c) if c.function != EACH);
        let place = open.iter().rposition(is_call)?;
        let Within::Call(call) = open.swap_remove(place).of else {
            return None;
        };
        let (params, positional) = self.parameters_of(&call.function)?;
        let active = call.parameter(params, positional);
        let active = active.map(|p| p.name().to_string());
        Some((call.function, call.piped.is_some(), active))
    }

    /// What a calculation over values of the session takes at the cursor: `items`, the
    /// arrays and single values of the session, and the functions, which wait for the first
    /// letter.
    fn over_values(&self, items: Found, typed: &str) -> Found {
        let mut found = items;
        found.extend(self.held(Value::is_constant));
        if !typed.is_empty() {
            found.extend(functions(true));
        }
        found
    }

    /// Whether the argument `p` of `call` is a function whose bare names are values of the
    /// session: that of `map()`, and that of `filter()` over an array.
    fn is_function(&self, call: &OpenCall, params: &[ParamDef], p: &ParamDef) -> bool {
        match Takes::of(p) {
            Takes::Function => true,
            Takes::Condition => call
                .given(params, "x")
                .and_then(|t| self.value_of(t))
                .is_some_and(|v| v.is_constant()),
            _ => false,
        }
    }

    /// What a parameter of a workflow of the type `ty` takes at the cursor, or an item of a
    /// list for it where `is_item`: the words that the type lists, or the values of the session
    /// that it can take and the function that gives one.
    fn of_type(&self, ty: &FieldType, is_item: bool, in_string: bool) -> Found {
        let words = |words: &mut dyn Iterator<Item = &str>| -> Found {
            words.map(|w| (SYNTAX.string(w), String::new())).collect()
        };
        match ty {
            FieldType::Option { inner } | FieldType::AllowMissing { inner } => {
                self.of_type(inner, is_item, in_string)
            }
            FieldType::Vec { element, .. } if is_item => self.of_type(element, false, in_string),
            FieldType::Character(t) if t.values.is_some() => {
                words(&mut t.values.iter().flatten().map(|w| &**w))
            }
            FieldType::Factor { .. } => {
                let levels = ty.factor_parts().and_then(|(levels, _)| levels);
                words(&mut levels.unwrap_or_default().iter().map(|w| &**w))
            }
            _ if in_string => Vec::new(),
            FieldType::Logical => ["true", "false"]
                .map(|w| (w.to_string(), String::new()))
                .to_vec(),
            FieldType::File { .. } | FieldType::Directory { .. } => {
                let is_file = matches!(ty, FieldType::File { .. });
                let mut found = self.held(|v| match v {
                    Value::File(_) => is_file,
                    Value::Directory(_) => !is_file,
                    v => matches!(v, Value::Unknown),
                });
                found.push(function(if is_file { FILE } else { DIRECTORY }));
                found
            }
            _ => self.held(|v| v.is_constant() || matches!(v, Value::Unknown)),
        }
    }

    /// What the parameter `p` of `call` takes at the cursor: `inside` is the first
    /// bracket that is open in its argument, and `typed` the word at the cursor.
    fn of_parameter(
        &self,
        call: &OpenCall,
        params: &[ParamDef],
        p: &ParamDef,
        inside: Option<&Within>,
        begins: bool,
        typed: &str,
    ) -> Found {
        let in_string = typed.starts_with('"');
        if self.workflow(&call.function).is_some() {
            let is_item = begins || matches!(inside, Some(Within::List));
            return match p.ty().filter(|_| is_item) {
                Some(ty) => self.of_type(ty, inside.is_some(), in_string),
                None => Vec::new(),
            };
        }
        let columns = |of: &str| {
            let table = match call.given(params, of) {
                Some(table) => self.table_of(table),
                // A read has the columns of its file.
                None => call
                    .given(params, "file")
                    .filter(|_| call.function.starts_with("read"))
                    .and_then(|file| self.table_of(&format!("{}({file})", call.function))),
            };
            table.map_or_else(Vec::new, |t| columns_of(&t).collect())
        };
        let calculation = || {
            let mut found = columns("x");
            for (name, _) in &mut found {
                *name = bare(name);
            }
            // The functions are many: they wait for the first letter.
            if !typed.is_empty() {
                found.extend(functions(false));
            }
            found
        };
        match (Takes::of(p), inside) {
            (Takes::Table, None) if begins && !in_string => {
                let takes_array = ["filter", MAP].contains(&&*call.function);
                self.held(|v| match v {
                    Value::Table(_) | Value::Unknown => true,
                    Value::Typed(x) => takes_array && x.is_array(),
                    _ => false,
                })
            }
            (Takes::Value, None) if begins && !in_string => self.held(|_| true),
            (Takes::Condition, _) if !in_string => calculation(),
            (Takes::Entries, Some(Within::Record { in_entry: true })) if !in_string => {
                calculation()
            }
            // An entry of `set()` that takes the place of a column, or a function of
            // a calculation without a name.
            (Takes::Entries, Some(Within::Record { in_entry: false })) if !in_string => {
                let mut found = match call.function == "set" {
                    true => columns("x"),
                    false => Vec::new(),
                };
                for (name, _) in &mut found {
                    *name = format!("{}: ", bare(name));
                }
                if !typed.is_empty() {
                    found.extend(functions(false));
                }
                found
            }
            (Takes::Program, None) if begins && !in_string => {
                vec![("program(".to_string(), String::new())]
            }
            // The mark that `sensitive` or `unique` states of a column.
            (Takes::Marks, Some(Within::Record { in_entry: true })) => ["true", "false"]
                .map(|m| (m.to_string(), String::new()))
                .to_vec(),
            // The type of a column, without those that no column has.
            (Takes::Types, Some(Within::Record { in_entry: true })) if !in_string => {
                (type_text::NAMES.iter().filter(|n| is_type_of_a_column(n)))
                    .map(|n| (n.to_string(), String::new()))
                    .collect()
            }
            // The columns whose facts `set()` states, and the column that `of` names.
            (Takes::Facts | Takes::Marks | Takes::Types, Some(Within::Record { in_entry })) => {
                let mut found = match in_entry {
                    true if p.name() != "of" => Vec::new(),
                    _ => columns("x"),
                };
                for (name, _) in &mut found {
                    *name = match in_entry {
                        true => SYNTAX.string(name),
                        false => format!("{}: ", bare(name)),
                    };
                }
                if *in_entry && !in_string {
                    found.push(("missing".to_string(), String::new()));
                }
                found
            }
            (Takes::Strings, None | Some(Within::List)) if begins || inside.is_some() => match p {
                ParamDef::Full(p) if p.columns_of.is_some() => {
                    let names = columns("x").into_iter();
                    names.map(|(n, t)| (SYNTAX.string(&n), t)).collect()
                }
                _ => Vec::new(),
            },
            (Takes::Column { many }, None | Some(Within::List))
                if (begins || inside.is_some()) && (many || inside.is_none()) =>
            {
                let of = match p {
                    ParamDef::Full(p) => p.columns_of.as_deref().unwrap_or("x"),
                    ParamDef::Name(_) => "x",
                };
                let mut found = columns(of);
                // The keys of a join are columns of both tables.
                if (&*call.function, p.name()) == ("join", "by")
                    && let Some(y) = call.given(params, "y").and_then(|t| self.table_of(t))
                {
                    found.retain(|(name, _)| y.names().find(name).first().is_some());
                }
                for (name, _) in &mut found {
                    *name = match in_string {
                        true => SYNTAX.string(name),
                        false => bare(name),
                    };
                }
                // The functions wait for the first letter.
                if !typed.is_empty() && !in_string && p.ty().is_none() {
                    found.push((format!("{EACH}("), String::new()));
                }
                found
            }
            (Takes::Constant, None) if begins && is_path(p.name()) => {
                self.files(&call.function, typed.trim_start_matches('"'))
            }
            (Takes::Constant, None) if begins => constants(p),
            _ => Vec::new(),
        }
    }

    /// What the call of `each()` at `place` of `open` takes at the end of `text`: the
    /// arguments after those given, the columns of the table that the call around it
    /// takes, and the base types that these columns have.
    fn of_each(&self, open: &[Open], place: usize, text: &str, in_string: bool) -> Option<Found> {
        let Within::Call(each) = &open[place].of else {
            return None;
        };
        let outer = open[..place].iter().rev().find_map(|o| match &o.of {
            Within::Call(c) => Some(c),
            _ => None,
        })?;
        let (params, _) = self.parameters_of(&outer.function)?;
        let table = outer.given(params, "x").and_then(|t| self.table_of(t));
        let begins = match open.get(place + 1).map(|o| &o.of) {
            None => text[open[place].start..].trim().is_empty(),
            Some(Within::List) => open.len() == place + 2,
            Some(_) => false,
        };
        if !begins {
            return None;
        }
        // The names of columns stand first, without a name of their own.
        let takes = match &each.name {
            Some(name) => ArgumentTakes::of(name)?,
            None => ArgumentTakes::Columns,
        };
        let is_named = each.before.iter().any(|(name, _)| name.is_some());
        let mut found = match (takes, &table) {
            _ if each.name.is_none() && is_named => Vec::new(),
            (ArgumentTakes::Columns, Some(t)) => columns_of(t).collect(),
            (ArgumentTakes::BaseTypes, _) => {
                let held = |base: &&str| {
                    let is_of = |t: &Table| {
                        let mut kinds = t.columns().iter().map(|c| c.kind().base_type());
                        kinds.any(|k| k == *base)
                    };
                    table.as_ref().is_none_or(is_of)
                };
                let of = ColumnKind::BASE_TYPES.iter().filter(|b| held(b));
                of.map(|b| (base_type_word(b).to_string(), String::new()))
                    .collect()
            }
            _ => Vec::new(),
        };
        for (text, _) in &mut found {
            *text = match takes {
                ArgumentTakes::Columns if !in_string => bare(text),
                _ => SYNTAX.string(text),
            };
        }
        if !in_string && each.name.is_none() && open.len() == place + 1 {
            // The text of `each()` holds its arguments in this order.
            let position = |n: &str| ARGUMENTS.iter().position(|a| *a == n);
            let last = each.before.iter().map(|(n, _)| match n {
                Some(name) => position(name).unwrap_or(0),
                None => 0,
            });
            let from = last.max().unwrap_or(0) + 1;
            let names = ARGUMENTS.iter().skip(from);
            found.extend(names.map(|a| (argument(a), String::new())));
        }
        Some(found)
    }

    /// The files that a call of `function` can name after `typed`: those that the host
    /// knows, in a text that is followed.
    fn files(&self, function: &str, typed: &str) -> Found {
        let files = match (&self.known, self.follows) {
            (Some(known), _) => known.beside(typed, function),
            (None, true) => Vec::new(),
            (None, false) => files::beside(Path::new(""), typed, function).collect(),
        };
        let quoted = |path: String| match path.ends_with('/') {
            // The path goes on, without its closing quote.
            true => SYNTAX.string(&path).trim_end_matches('"').to_string(),
            false => SYNTAX.string(&path),
        };
        (files.into_iter())
            .map(|f| (quoted(f), String::new()))
            .collect()
    }

    /// The names of the session whose values are `wanted`.
    fn held(&self, wanted: impl Fn(&Value) -> bool) -> Found {
        let held = self.names().filter_map(|n| Some((n, self.get(n)?)));
        let held = held.filter(|(_, v)| wanted(v));
        held.map(|(n, v)| (n.to_string(), v.summary())).collect()
    }

    /// The table that `text` gives, without its rows: a name, a call, or a
    /// pipeline that reads and writes no file, but as a followed text knows one.
    fn table_of(&self, text: &str) -> Option<Table> {
        match self.value_of(text)? {
            Value::Table(t) => Some(t),
            _ => None,
        }
    }

    /// The value that `text` gives, a table without its rows, as
    /// [`Session::table_of()`] reads it.
    fn value_of(&self, text: &str) -> Option<Value> {
        let mut words = text.split(|c: char| !c.is_alphanumeric() && c != '_');
        if !self.follows
            && words.any(|w| {
                matches!(w, "read" | "read_table" | "write" | "write_table") || makes_file(w)
            })
        {
            return None;
        }
        let script = parse(text).ok()?;
        let [s] = script.statements() else {
            return None;
        };
        let StatementKind::Value(v) = s.kind() else {
            return None;
        };
        let mut empty = self.clone();
        for name in self.names() {
            if let Some(Value::Table(t)) = self.get(name) {
                empty.bind(name, Value::Table(t.slice(0..0)));
            }
        }
        let sink = &mut Transcript::default();
        let mut run = Run::new(text, s.span(), sink);
        empty.value(v, &mut run).ok()
    }
}

/// How a completion fits the word typed, from the nearest.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub(crate) enum Fit {
    /// The name begins with the word.
    Start,
    /// The name begins with the word where the underscores of both are left out.
    Letters,
    /// A word of the name after an underscore begins with the word: `tab` of `read_table`.
    Word,
}

/// How the completion `text` fits `typed`, but for a bracket and a quote before its name;
/// `None` where it does not.
pub(crate) fn fit(text: &str, typed: &str) -> Option<Fit> {
    let name = text.trim_start_matches(['[', '"', '`']);
    if name.starts_with(typed) {
        return Some(Fit::Start);
    }
    let letters = |s: &str| s.replace('_', "");
    let all = letters(typed);
    if !all.is_empty() && letters(name).starts_with(&all) {
        return Some(Fit::Letters);
    }
    // The value of an argument, after its name, is no part of the name.
    let name = name.split(" = ").next()?;
    let mut words = name.match_indices('_').map(|(i, _)| &name[i + 1..]);
    words.any(|w| w.starts_with(typed)).then_some(Fit::Word)
}

/// Where the name with a dot begins whose last part begins at the byte `start` of `text`,
/// `Sepal.Le`; `None` for a word without a dot before it.
fn dotted_word(text: &str, start: usize) -> Option<usize> {
    let before = text[..start].strip_suffix('.')?;
    let is_part = |c: char| c.is_alphanumeric() || matches!(c, '_' | '.');
    let start = before.trim_end_matches(is_part).len();
    let begins = |c: char| c.is_alphabetic() || c == '_';
    before[start..].starts_with(begins).then_some(start)
}

/// Where the word before the cursor, the end of `text`, begins, and whether it is
/// a string without its end; `None` in a comment, a line of `///`, and a number. A name in backticks
/// begins at the first one.
fn word(text: &str) -> Option<(usize, bool)> {
    // The quote that is open, and its place.
    let mut quote: Option<(char, usize)> = None;
    let mut chars = text.char_indices();
    while let Some((i, c)) = chars.next() {
        match (quote, c) {
            (Some(_), '\\') => {
                chars.next();
            }
            (Some((q, _)), _) if c == q => quote = None,
            (None, '"' | '`') => quote = Some((c, i)),
            // `#[` begins an attribute.
            (None, '#') if text[i..].starts_with("#[") => {}
            (None, '#' | '/') if c == '#' || text[i..].starts_with("///") => {
                chars.find(|(_, c)| *c == '\n')?;
            }
            _ => {}
        }
    }
    match quote {
        Some((quote, at)) => Some((at, quote == '"')),
        None => {
            let is_part = |c: char| c.is_alphanumeric() || c == '_';
            let start = text.trim_end_matches(is_part).len();
            (!text[start..].starts_with(|c: char| c.is_ascii_digit())).then_some((start, false))
        }
    }
}

/// What holds the end of `text`: `None` for no parenthesis or bracket, and
/// otherwise the function of the shell whose call it is, `Some(None)` for another.
pub(crate) fn enclosing(text: &str) -> Option<Option<String>> {
    let (mut open, _) = opened(text, &is_function)?;
    let last = open.pop().filter(|_| !open.is_empty())?;
    Some(match last.of {
        Within::Call(c) if c.function != EACH => Some(c.function),
        _ => None,
    })
}

fn is_function(name: &str) -> bool {
    FUNCTIONS.contains(&name)
}

/// The brackets that `text` leaves open, the statement first, and the last token
/// of `text`; `None` where it has a token that r8 lacks. `is_called` tells the names whose
/// calls take the parameters of a declaration.
fn opened(text: &str, is_called: &dyn Fn(&str) -> bool) -> Option<(Vec<Open>, Token)> {
    let value = |start| Open {
        of: Within::Value,
        start,
        pipe: None,
    };
    let mut tokens = Tokens::new(text, Mode::Statements).ok()?;
    let mut open = vec![value(0)];
    // The two tokens before the one that is read.
    let (mut first, mut last) = (Token::LineEnd, Token::LineEnd);
    loop {
        let (token, at) = tokens.next();
        let (start, end) = (at.start as usize, at.end as usize);
        // A line of `///` ends with its token, and a statement begins below it.
        let token = match token {
            Token::Rationale(_) => Token::LineEnd,
            token => token,
        };
        let top = open.last_mut()?;
        let go_on = |top: &mut Open| (top.start, top.pipe) = (end, None);
        // An entry goes on after its name with `:`, or is a calculation alone.
        if let Within::Record { in_entry } = &mut top.of
            && !matches!(token, Token::Name(_) | Token::QuotedName(_) | Token::End)
        {
            *in_entry = !token.is(",");
        }
        match &token {
            Token::End => return Some((open, last)),
            // A line that `|>` ends goes on.
            Token::LineEnd if last.is("|>") => continue,
            Token::LineEnd => go_on(top),
            t if t.is("|>") => top.pipe = Some(start),
            t if t.is("(") => {
                // `set({a: nan_to_missing(`: in a calculation, the function of a number.
                let is_calculated = matches!(top.of, Within::Record { .. } | Within::Function(_));
                let of = match &last {
                    Token::Name(n)
                        if is_called(n) && !(is_calculated && is_expression_function(n)) =>
                    {
                        let piped = top.pipe.filter(|_| first.is("|>"));
                        Within::Call(OpenCall {
                            function: n.clone(),
                            piped: piped.map(|p| text[top.start..p].trim().to_string()),
                            ..OpenCall::default()
                        })
                    }
                    Token::Name(n) if n == EACH => Within::Call(OpenCall {
                        function: n.clone(),
                        ..OpenCall::default()
                    }),
                    Token::Name(n) => Within::Function(OpenFunction {
                        name: n.clone(),
                        ..OpenFunction::default()
                    }),
                    _ => Within::Value,
                };
                open.push(Open { of, ..value(end) });
            }
            t if t.is("[") => open.push(Open {
                of: Within::List,
                ..value(end)
            }),
            t if t.is("{") => open.push(Open {
                of: Within::Record { in_entry: false },
                ..value(end)
            }),
            t if [")", "]", "}"].iter().any(|p| t.is(p)) => {
                open.pop();
            }
            t if t.is(",") => {
                if let Within::Call(c) = &mut top.of {
                    let written = text[top.start..start].trim().to_string();
                    c.before.push((c.name.take(), written));
                }
                if let Within::Function(f) = &mut top.of {
                    f.operands += 1;
                }
                go_on(top);
            }
            t if t.is("=") => {
                if let (Within::Call(c), Token::Name(n)) = (&mut top.of, &last) {
                    c.name = Some(n.clone());
                }
                if let Within::Function(f) = &mut top.of {
                    f.is_named = true;
                }
                go_on(top);
            }
            t if t.is(":") => go_on(top),
            _ => {}
        }
        first = std::mem::replace(&mut last, token);
    }
}

/// Whether a column of a table can have the type of the name `name`, a word of
/// [`type_text::NAMES`]: a type of single values.
fn is_type_of_a_column(name: &str) -> bool {
    !matches!(
        name,
        "Array" | "BTreeMap" | "IndexMap" | "File" | "Directory" | "optional"
    )
}

/// The columns of `t` and their types.
pub(crate) fn columns_of(t: &Table) -> impl Iterator<Item = (String, String)> {
    let types = t.columns().iter().map(type_words);
    t.names().iter().map(str::to_string).zip(types)
}

/// The type of the column `c` in brief: `double`, `categorical (3 levels)`.
pub(crate) fn type_words(c: &OwnedColumn) -> String {
    // A column of the default type of its kind stores none.
    let ty = c.stored_type().or_else(|| c.kind().default_type());
    ty.map_or_else(String::new, |ty| short_type(&ty, None, SYNTAX))
}

/// The name of a column as a calculation writes it.
pub(crate) fn bare(name: &str) -> String {
    match is_identifier(name) {
        true => name.to_string(),
        false => format!("`{}`", name.replace('\\', "\\\\").replace('`', "\\`")),
    }
}

/// The argument `name` as a call begins it.
fn argument(name: &str) -> String {
    format!("{name} = ")
}

/// The function `name` of the shell and its purpose.
fn function(name: &str) -> (String, String) {
    (format!("{name}("), help::purpose(name).to_string())
}

/// The function that selects columns.
const EACH: &str = "each";

/// The function of a calculation in whose parentheses `text` ends, with no call of the
/// shell's functions between, and the place of the argument there.
pub(crate) fn open_word(text: &str) -> Option<(FunctionHelp, Option<usize>)> {
    let (open, _) = opened(text, &is_function)?;
    for o in open.iter().rev() {
        let (name, operands, named) = match &o.of {
            Within::Call(c) if c.function == EACH => (EACH, c.before.len(), c.name.as_deref()),
            Within::Call(_) => return None,
            Within::Function(f) => {
                let named = f.is_named.then_some("skip_missing");
                (&*f.name, f.operands, named)
            }
            _ => continue,
        };
        if let Some(help) = words::help_of(name) {
            let active = words::argument_at(&help, operands, named);
            return Some((help, active));
        }
    }
    None
}

/// The functions of a calculation over values of the session where `of_values`, and
/// otherwise of one over a table.
fn functions(of_values: bool) -> Found {
    let names = Operator::ALL.iter();
    let names = names.filter_map(|op| r8_spelling(*op, Form::Function));
    // `range()` gives two values, and a calculation over a table has no place for them;
    // `row_number()`, `rownames()`, and `each()` read a table.
    let is_of_table = |f: &str| ["row_number", "rownames"].contains(&f);
    let names = names.filter(|f| is_expression_function(f));
    let names = names.filter(|f| {
        if of_values {
            !is_of_table(f)
        } else {
            *f != "range"
        }
    });
    let names = names.chain((!of_values).then_some(EACH));
    let about = |f| words::word_of(f).map_or(String::new(), |(_, w)| w.gives.replace('`', ""));
    let mut names: Vec<_> = names.map(|f| (format!("{f}("), about(f))).collect();
    names.sort();
    names.dedup();
    names
}

/// `found`, in the place of a function of an item, where the name of a function that takes
/// one operand stands alone: `sqrt`.
fn as_functions(mut found: Found) -> Found {
    for (text, _) in &mut found {
        let op = text.strip_suffix('(').and_then(r8_function);
        let takes_one = |op| operand_counts(op).is_none_or(|n| n.contains(&1));
        if op.is_some_and(takes_one) {
            text.pop();
        }
    }
    found
}

/// The values of the parameter `p` of `function` where it takes a few, and the files where it
/// takes a path.
fn constants(p: &ParamDef) -> Found {
    let quoted = |v: &str| (SYNTAX.string(v), String::new());
    match p.ty().map(FieldType::present) {
        Some(FieldType::Character(t)) => t.values.iter().flatten().map(|v| quoted(v)).collect(),
        Some(FieldType::Logical) => ["true", "false"]
            .map(|v| (v.to_string(), String::new()))
            .into(),
        _ => Vec::new(),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// The completions of `text` at its `‸`, in a session with two tables, a
    /// number, and a column whose name is no identifier.
    fn at(text: &str) -> Vec<String> {
        let mut session = Session::new();
        let place =
            crate::tests::path_text(concat!(env!("CARGO_MANIFEST_DIR"), "/tests/sessions/files"));
        let read = format!(
            "labs = read_table(\"{place}/labs.csv\")
             sites = read_table(\"{place}/sites.csv\") |> rename([\"beds\"], [\"n beds\"])
             cutoff = 10
             doses = [1.5, missing, 4]"
        );
        let read = session.run(&read, &mut Transcript::default());
        read.unwrap_or_else(|f| panic!("{}", f.error.headline));
        let cursor = text.find('‸').expect("a cursor");
        let text = text.replace('‸', &place[..0]);
        let found = session.completions(&text, cursor);
        found.into_iter().map(|c| c.text).collect()
    }

    #[test]
    fn a_statement_and_a_step_take_a_function() {
        assert_eq!(at("la‸"), ["labs", "last("]);
        assert_eq!(at("/// a \"b\n/// c's\nla‸"), ["labs", "last("]);
        assert_eq!(at("/// la‸"), [""; 0]);
        assert_eq!(
            at("x = r‸"),
            [
                "read(",
                "read_table(",
                "remove(",
                "rename(",
                "rename_levels(",
                "require_nonmissing(",
                "rule(",
                "range(",
                "rank(",
                "replace(",
                "replace_matches(",
                "round("
            ]
        );
        assert_eq!(
            at("labs |> s‸"),
            [
                "select(",
                "set(",
                "set_levels(",
                "sort(",
                "summarize(",
                "draw_scatter(",
                "draw_survival("
            ]
        );
        assert_eq!(
            at("labs |>\n  dr‸"),
            [
                "draw_bar(",
                "draw_boxplot(",
                "draw_density(",
                "draw_heatmap(",
                "draw_histogram(",
                "draw_line(",
                "draw_scatter(",
                "draw_survival(",
                "draw_violin(",
                "drop("
            ]
        );
        assert_eq!(at("labs |> ‸").len(), 30);
        assert_eq!(at("labs ‸"), [""; 0]);
        assert_eq!(at("labs |> filter(crp > 1‸"), [""; 0]);
        assert_eq!(at("labs # l‸"), [""; 0]);
    }

    /// `type_of()` takes any value, and the functions of tables take a table.
    #[test]
    fn an_argument_of_any_value_takes_every_name() {
        assert_eq!(
            at("type_of(‸"),
            ["labs", "sites", "cutoff", "doses", "x = "]
        );
        assert_eq!(
            at("drop(‸"),
            ["labs", "sites", "x = ", "columns = ", "verbosity = "]
        );
    }

    /// `File()` takes the path of any file, and `Directory()` that of a directory. Neither is
    /// a step.
    #[test]
    fn a_path_of_a_file_or_a_directory_completes() {
        let place = concat!(env!("CARGO_MANIFEST_DIR"), "/tests");
        let place = crate::tests::path_text(place);
        let of = |call: &str| -> Vec<String> {
            let found = at(&format!("{call}(\"{place}/s‸"));
            let name = |f: &String| f.rsplit_once("/tests/").map(|(_, n)| n.to_string());
            found.iter().filter_map(name).collect()
        };
        assert_eq!(of("Directory"), ["sessions/"]);
        assert_eq!(of("File"), ["session.rs\"", "sessions/"]);
        assert_eq!(at("genome = Fil‸"), ["File("]);
        assert_eq!(at("labs |> File‸"), [""; 0]);
        assert_eq!(at("File(\"a.fa\", sec‸"), ["secondary_files = "]);
    }

    /// A word without the underscores of a name completes to the name, after the
    /// names that begin with the word.
    #[test]
    fn underscores_are_no_part_of_the_match() {
        assert_eq!(at("typeo‸"), ["type_of("]);
        assert_eq!(at("labs |> typeof‸"), ["type_of("]);
        assert_eq!(at("readt‸"), ["read_table("]);
        assert_eq!(at("read_t‸"), ["read_table("]);
        assert_eq!(at("fil_ter‸"), ["filter("]);
        assert_eq!(at("_‸"), [""; 0]);
        assert_eq!(at("typeofx‸"), [""; 0]);
        let skip = "labs |> summarize({m: mean(crp, ";
        assert_eq!(at(&format!("{skip}skipm‸")), ["skip_missing = true"]);
        assert_eq!(at(&format!("{skip}skip_m‸")), ["skip_missing = true"]);
        assert_eq!(
            at("labs |> filter(crp > mean(crp, sk‸"),
            ["skip_missing = true"]
        );
        // The option comes first, and alone where the function takes no more operands.
        let with = |call: &str| at(&format!("labs |> summarize({{n(), {call}"));
        let option = ["skip_missing = true"];
        assert_eq!(with("mean(each(base_type = \"double\"), ‸)"), option);
        assert_eq!(with("sum(crp, ‸)"), option);
        assert_eq!(with("quantile(crp, 0.5, ‸)"), option);
        let of_max = with("max(crp, ‸)");
        assert_eq!((&*of_max[0], &*of_max[1]), (option[0], "id"));
        assert_eq!(at("mean([1, 2], ‸)"), option);
        for call in [
            "mean(crp, skip_missing = true, ‸)",
            "abs(crp, ‸)",
            "is_missing(crp, ‸)",
            "n(‸)",
            "quantile(crp, ‸)",
            "mean(crp, a‸)",
        ] {
            assert_eq!(with(call), [""; 0], "{call}");
        }
        for text in ["mean(sk‸", "round(crp, sk‸", "mean(crp, 1 + sk‸"] {
            assert_eq!(at(&format!("labs |> filter({text}")), [""; 0], "{text}");
        }
        assert_eq!(at("join(labs, sites, mustm‸"), ["must_match = "]);
        assert_eq!(
            at("read_table(\"a.csv\", missings‸"),
            ["missing_strings = ", "missing_strings_in = "]
        );
        assert_eq!(at("labs |> set(unit = {cr‸"), ["crp: "]);
        assert_eq!(at("labs |> set(of = {site: \"cr‸\"})"), ["\"crp\""]);
        assert_eq!(at("labs |> set(unit = {crp: mis‸"), ["missing"]);
        assert_eq!(at("labs |> set(sensitive = {cr‸"), ["crp: "]);
        assert_eq!(at("labs |> set(sensitive = {crp: fa‸"), ["false"]);
        let of = "labs |> set({l_x: crp, lx_y: crp}) |>";
        assert_eq!(at(&format!("{of} filter(lx‸")), ["lx_y", "l_x"]);
        assert_eq!(at(&format!("{of} drop([lxy‸])")), ["lx_y"]);
    }

    /// The start of a later word of a name completes to the name, after the names that begin
    /// with it.
    #[test]
    fn a_later_word_completes_to_its_name() {
        let with = |typed: &str| at(&format!("labs |> summarize({{{typed}‸"));
        assert_eq!(with("upper"), ["to_uppercase("]);
        assert_eq!(with("dist"), ["n_distinct("]);
        assert_eq!(at("labs |> tab‸"), ["write_table("]);
        assert_eq!(at("tab‸"), ["read_table(", "write_table("]);
        assert_eq!(at("join(labs, sites, match‸"), ["must_match = "]);
        assert_eq!(at("join(labs, sites, atch‸"), [""; 0]);
    }

    /// A column whose name has a dot takes its backticks, and its quotes in a list of
    /// names, whether the dot is typed or not.
    #[test]
    fn a_name_with_a_dot_completes_with_its_backticks() {
        let of = "labs |> rename(\"crp\", \"Sepal.Length\")";
        for typed in ["Sep", "Sepal.", "Sepal.L", "`Sepal.L"] {
            let of = |call: &str| at(&format!("{of} |> {call}{typed}‸"));
            assert_eq!(of("filter("), ["`Sepal.Length`"], "{typed}");
            assert_eq!(of("filter(age > 1 && "), ["`Sepal.Length`"], "{typed}");
            assert_eq!(of("set({x: "), ["`Sepal.Length`"], "{typed}");
            assert_eq!(of("set(unit = {"), ["`Sepal.Length`: "], "{typed}");
            assert_eq!(of("draw_histogram("), ["`Sepal.Length`"], "{typed}");
            if !typed.starts_with('`') {
                assert_eq!(of("select("), ["`Sepal.Length`"], "{typed}");
                assert_eq!(of("select([age, "), ["`Sepal.Length`"], "{typed}");
            }
        }
        for text in [
            "labs |> filter(a.‸",
            "labs |> filter(crp > 1.‸",
            "cutoff.‸",
            "@cutoff.‸",
        ] {
            assert_eq!(at(text), [""; 0], "{text}");
        }
    }

    /// A calculation over values of the session takes them, and the functions of
    /// calculations, `range()` among them. A function of an item takes `.x` or its own name.
    #[test]
    fn a_calculation_outside_a_table_takes_values_and_items() {
        assert_eq!(at("ran‸"), ["range(", "rank("]);
        assert_eq!(at("y = (dos‸"), ["doses"]);
        assert_eq!(at("mean(dos‸"), ["doses"]);
        assert_eq!(at("doses |> filter(‸")[..3], [".x", "cutoff", "doses"]);
        assert_eq!(at("map(‸")[..3], ["labs", "sites", "doses"]);
        assert_eq!(at("map(doses, sq‸"), ["sqrt"]);
        assert_eq!(at("map(doses, 1 + sq‸"), ["sqrt("]);
        assert_eq!(at("map(labs, ran‸"), ["range", "rank"]);
        assert_eq!(at("map(doses, |dose‸"), [""; 0]);
        assert_eq!(at("map(doses, |dose| dos‸"), ["dose", "doses"]);
        assert_eq!(at("map(doses, |a| ‸")[..2], ["a", "cutoff"]);
        assert_eq!(
            at("map(doses, |a| any(doses, ‸")[..3],
            [".x", "a", "cutoff"]
        );
        assert_eq!(at("any(doses, is_miss‸"), ["is_missing"]);
        assert_eq!(at("labs |> filter(any(‸")[..2], ["id", "site"]);
        assert_eq!(at("labs |> filter(any(crp, ‸")[..2], [".x", "id"]);
        assert_eq!(
            at("labs |> filter(any(crp, |v| v‸ > 1))"),
            ["visit", "variance(", "is_variant("]
        );
    }

    /// After `|>` stand the functions that take the value before it, in brackets too.
    #[test]
    fn a_pipe_takes_the_functions_of_its_value() {
        assert_eq!(at("doses |> medi‸"), ["median("]);
        assert_eq!(at("y = (doses |> medi‸"), ["median("]);
        assert_eq!(at("[cutoff |> sq‸"), ["sqrt("]);
        assert_eq!(at("sqrt(doses |> me‸"), ["mean(", "median("]);
        assert_eq!(at("doses |> filt‸"), ["filter("]);
        assert_eq!(at("labs |> filter((crp |> sq‸"), ["sqrt("]);
        assert_eq!(at("labs |> filter(crp |> sq‸"), ["sqrt("]);
        assert_eq!(at("labs |> summarize({m: crp |> medi‸"), ["median("]);
        assert_eq!(at("labs |> join(sites |> filt‸"), ["filter("]);
        assert_eq!(at("(labs |> filt‸"), ["filter("]);
        assert_eq!(at("(labs |> medi‸"), [""; 0]);
    }

    /// The columns are those that the steps before the cursor give.
    #[test]
    fn a_calculation_takes_the_columns_of_its_own_table() {
        assert_eq!(at("labs |> filter(ce‸"), ["ceiling("]);
        assert_eq!(
            at("filter(labs, crp > 1 && a‸ge)"),
            [
                "age",
                "abs(",
                "add(",
                "all(",
                "and(",
                "any(",
                "as_double(",
                "as_integer("
            ]
        );
        assert_eq!(
            at("labs |> select([id, age]) |> filter(‸"),
            ["id", "age", "rule = ", "n_threads = ", "verbosity = "]
        );
        assert_eq!(
            at("labs |> set({ratio: crp / age}) |> filter(log(ra‸"),
            ["ratio", "rank("]
        );
        assert_eq!(
            at("labs |> join(sites |> filter(‸"),
            [
                "site",
                "city",
                "`n beds`",
                "rule = ",
                "n_threads = ",
                "verbosity = "
            ]
        );
        assert_eq!(
            at("labs |> join(sites |> filter(city == \"Oslo\"), by = [site]) |> filter(cit‸"),
            ["city"]
        );
        assert_eq!(at("labs |> set({log_crp: log(cr‸"), ["crp"]);
        assert_eq!(at("labs |> set({cr‸"), ["crp: "]);
        assert_eq!(at("labs |> set({log(cr‸"), ["crp"]);
        assert_eq!(at("labs |> summarize({n(), medi‸"), ["median("]);
        assert_eq!(at("labs |> summarize({n(), median(cr‸"), ["crp"]);
        assert_eq!(at("labs |> summarize({m: mean(ag‸"), ["age"]);
        assert_eq!(
            at("labs |> filter(crp > @‸"),
            ["labs", "sites", "cutoff", "doses"]
        );
        assert_eq!(at("labs |> set(types = {ag‸"), ["age: "]);
        assert_eq!(at("labs |> set(types = {age: d‸"), ["double", "date"]);
        assert_eq!(at("labs |> set(types = {age: Ar‸"), [""; 0]);
        assert_eq!(at("labs |> filter(crp ‸"), [""; 0]);
        assert_eq!(at("nothing_here |> filter(cr‸"), [""; 0]);
    }

    #[test]
    fn a_list_takes_the_names_of_columns() {
        assert_eq!(at("labs |> select([id, \"v‸\"])"), ["\"visit\""]);
        assert_eq!(at("labs |> select([v‸"), ["visit"]);
        assert_eq!(at("labs |> summarize({n: n()}, by = s‸"), ["site"]);
        assert_eq!(at("labs |> join(sites, by = [‸"), ["site"]);
        assert_eq!(at("labs |> select([\"id\", ea‸"), ["each("]);
        assert_eq!(at("labs |> drop(ea‸"), ["each("]);
        assert!(at("labs |> sort(ea‸").is_empty());
        assert_eq!(
            at("labs |> join(sites, by = [site], by_y = [\"c‸"),
            ["\"city\""]
        );
    }

    /// `each()` takes its arguments in their order, the columns of the table, and the
    /// base types that the table has.
    #[test]
    fn each_takes_its_arguments_and_their_values() {
        let keys = [
            "base_type",
            "starts_with",
            "ends_with",
            "matches",
            "exclude",
        ];
        let keys = keys.map(|k| format!("{k} = "));
        let columns = ["id", "site", "visit", "crp", "age"].map(str::to_string);
        let both: Vec<String> = columns.iter().chain(&keys).cloned().collect();
        assert_eq!(at("labs |> select(each(‸"), both);
        assert_eq!(at("labs |> summarize({mean(each(b‸"), ["base_type = "]);
        assert_eq!(at("labs |> select(each(id, ‸")[5..], keys);
        assert_eq!(at("labs |> select(each(starts_with = \"a\", ‸"), keys[2..]);
        let types = ["\"integer\"", "\"double\"", "\"string\"", "\"date\""];
        for call in ["labs |> drop(", "drop(labs, columns = [id, "] {
            assert_eq!(at(&format!("{call}each(base_type = ‸")), types);
            let list = format!("{call}each(base_type = [\"date\", \"i‸");
            assert_eq!(at(&list), types[..1]);
        }
        assert_eq!(at("nothing_here |> drop(each(base_type = ‸").len(), 8);
        assert_eq!(at("labs |> select(each(exclude = \"i‸"), ["\"id\""]);
        for text in ["starts_with = ‸", "base_type = \"date\" ‸", "base_typ = ‸"] {
            assert!(
                at(&format!("labs |> select(each({text}")).is_empty(),
                "{text}"
            );
        }
    }

    #[test]
    fn a_call_takes_its_arguments_and_their_values() {
        assert_eq!(at("labs |> join(sites, ho‸"), ["how = "]);
        assert_eq!(at("labs |> join(sites, how = \"left\", ho‸"), [""; 0]);
        // A name in backticks is a column's or the session's.
        assert_eq!(at("labs |> filter(`cr‸`)"), ["crp"]);
        assert_eq!(at("labs |> filter(`ce‸"), [""; 0]);
        assert_eq!(at("labs |> join(sites, how = \"s‸\")"), ["\"semi\""]);
        assert_eq!(at("labs |> join(sites, how = ‸").len(), 6);
        assert_eq!(at("labs |> join(l‸"), ["labs"]);
        assert_eq!(
            at("labs |> write_table(\"a.csv\", overwrite = ‸"),
            ["true", "false"]
        );
    }

    #[test]
    fn a_path_takes_the_table_files_of_its_directory() {
        let place = crate::tests::path_text(concat!(env!("CARGO_MANIFEST_DIR"), "/tests/sessions"));
        let path = |p: &str| format!("\"{place}/{p}");
        assert_eq!(at(&format!("read_table({}‸", path("fi"))), [path("files/")]);
        assert_eq!(
            at(&format!("read_table({}‸\")", path("files/s"))),
            [path("files/sites.csv\"")]
        );
    }

    /// The parameters that no completion offers and no help lists, with the reason.
    const LEFT_OUT: [(&str, &str, &str); 5] = [
        (
            "read_table",
            "type",
            "takes a type, and the shell declares none",
        ),
        (
            "read_table",
            "recode_in",
            "has no decided form in r8's text",
        ),
        ("read_table", "limits", "has no decided form in r8's text"),
        (
            "read_table",
            "limits_in",
            "has no decided form in r8's text",
        ),
        (
            "set",
            "round_to_microsecond",
            "rounds times that no column of the session holds",
        ),
    ];

    /// Where an argument begins, Tab offers each parameter of the core's declaration that
    /// the call has not given, as `name = ` and after the values that fit there.
    #[test]
    fn each_function_offers_each_of_its_parameters() {
        let session = Session::new();
        let mut wrong = Vec::new();
        // `remove()` takes no name of a parameter before its names.
        for function in FUNCTIONS.into_iter().filter(|f| *f != REMOVE) {
            let (params, _) = session.parameters_of(function).expect("a declaration");
            let is_left_out = |p: &str| LEFT_OUT.iter().any(|(f, q, _)| *f == function && *q == p);
            let names: Vec<&str> = params.iter().map(|p| p.name()).collect();
            for (f, p, reason) in LEFT_OUT.iter().filter(|(f, ..)| *f == function) {
                assert!(names.contains(p) && !reason.is_empty(), "{f}: {p}");
            }
            let help = session.help(function).expect("a help").to_string();
            for p in &names {
                let mut entries = help.lines();
                let is_listed = entries.any(|l| l.split(' ').next() == Some(p));
                if is_listed == is_left_out(p) {
                    wrong.push(format!("help of {function}: {p}"));
                }
            }
            let is_piped = matches!(Takes::of(&params[0]), Takes::Table | Takes::Value);
            // The first argument by position, which is not the table of a chart.
            let first = first_position(params, false);
            let written = |p: &str| match p {
                "x" | "y" => "labs",
                _ => "1",
            };
            // The call, and how many of its first parameters it gives.
            let mut calls = vec![(format!("{function}("), 0)];
            for given in 1..names.len() {
                let named = |n: &&str| format!("{n} = {}, ", written(n));
                let named: String = names[..given].iter().map(named).collect();
                calls.push((format!("{function}({named}"), given));
            }
            if first == 0 {
                calls.push((format!("{function}({}, ", written(names[0])), 1));
            }
            if is_piped {
                calls.push((format!("labs |> {function}("), 1));
            }
            for (call, given) in calls {
                let expected = names[given..].iter().filter(|p| !is_left_out(p));
                let expected: Vec<String> = expected.map(|p| argument(p)).collect();
                for end in ["", ")"] {
                    let found = at(&format!("{call}‸{end}"));
                    // A value without a name goes to a parameter by position alone.
                    let is_exact = call.contains(" = ");
                    if !found.ends_with(&expected) || is_exact && found != expected {
                        wrong.push(format!("{call}‸{end}: {found:?}"));
                    }
                }
                for p in &expected {
                    let found = at(&format!("{call}{}‸)", &p[..1]));
                    if !found.contains(p) {
                        wrong.push(format!("{call}{}‸): {found:?}", &p[..1]));
                    }
                }
            }
        }
        assert!(wrong.is_empty(), "{wrong:#?}");
    }

    /// `each()` offers its arguments wherever it stands, each after those before it. The
    /// first, the names of columns, has no name in its text.
    #[test]
    fn each_offers_each_of_its_arguments() {
        let names: Vec<String> = ARGUMENTS[1..].iter().map(|a| argument(a)).collect();
        for call in [
            "labs |> select(",
            "drop(labs, ",
            "labs |> summarize({mean(",
            "labs |> set({log(",
        ] {
            for before in ["", "\"id\", ", "[\"id\", \"age\"], "] {
                let found = at(&format!("{call}each({before}‸)"));
                assert!(found.ends_with(&names), "{call}each({before}: {found:?}");
            }
            for (i, name) in names.iter().enumerate() {
                let found = at(&format!("{call}each({name}\"a\", ‸)"));
                assert_eq!(found, names[i + 1..], "{call}each({name}");
            }
        }
    }

    /// The one named argument of a calculation is offered by each function that takes it,
    /// once its operands are given, and a function that takes no more offers nothing.
    #[test]
    fn each_calculation_offers_what_it_takes() {
        for op in Operator::ALL {
            let name = r8_spelling(*op, Form::Function);
            let Some(name) = name.filter(|f| is_expression_function(f)) else {
                continue;
            };
            let Some(counts) = operand_counts(*op) else {
                continue;
            };
            for operands in 0..=3 {
                let before = "crp, ".repeat(operands);
                let found = at(&format!("labs |> set({{a: {name}({before}‸)}})"));
                let is_enough = is_na_rm_allowed(*op) && operands >= *counts.start();
                let is_offered = found.first().is_some_and(|f| f == "skip_missing = true");
                assert_eq!(is_offered, is_enough, "{name}({before}: {found:?}");
                if operands >= *counts.end() {
                    assert_eq!(
                        found.len(),
                        usize::from(is_enough),
                        "{name}({before}: {found:?}"
                    );
                }
            }
        }
    }

    /// The part that a completion replaces is the word, or the string with its
    /// quotes.
    #[test]
    fn a_completion_states_its_place() {
        let session = Session::new();
        let text = "read_t = 1";
        let found = session.completions(text, 6);
        assert_eq!((found[0].at.start, found[0].at.end), (0, 6));
        assert_eq!(found[0].about, "reads a CSV, TSV, or Parquet file");
        // The closing quote that stands is a file's, and a directory leaves it.
        let place = crate::tests::path_text(concat!(env!("CARGO_MANIFEST_DIR"), "/tests/sessions"));
        for (typed, over) in [("files/si", 1), ("fi", 0)] {
            let text = format!("read_table(\"{place}/{typed}");
            let found = session.completions(&format!("{text}\")"), text.len());
            assert_eq!((found[0].at.start, found.len()), (11, 1));
            assert_eq!(found[0].at.end as usize, text.len() + over);
        }
    }

    /// A directory goes on after its `/`, and a file's extension is read in either
    /// case.
    #[test]
    fn a_path_completes_as_a_string_of_r8() {
        let place = std::env::temp_dir().join(format!("r8-paths-{}", std::process::id()));
        std::fs::create_dir_all(place.join("b\u{202e}c")).expect("a directory");
        for file in ["labs.CSV", "labs.r8d"] {
            std::fs::write(place.join(file), "").expect("a file");
        }
        let typed = crate::tests::path_text(&place);
        let text = format!("read_table(\"{typed}/");
        let found = Session::new().completions(&text, text.len());
        let own = format!("read(\"{typed}/l");
        let own = Session::new().completions(&own, own.len());
        std::fs::remove_dir_all(&place).expect("the directory");
        let ends: Vec<&str> = found.iter().map(|c| &c.text[text.len() - 11..]).collect();
        assert_eq!(ends, ["b\\u{202e}c/", "labs.CSV\""]);
        // A read of an R8 data file takes files of that kind.
        assert!(own.len() == 1 && own[0].text.ends_with("labs.r8d\""));
    }

    #[test]
    fn a_column_states_its_type() {
        let mut session = Session::new();
        let place = crate::tests::path_text(concat!(
            env!("CARGO_MANIFEST_DIR"),
            "/tests/sessions/files/labs.csv"
        ));
        let read = format!("labs = read_table(\"{place}\")");
        assert!(session.run(&read, &mut Transcript::default()).is_ok());
        let text = "labs |> join(labs, by = [id], suffix_y = \"_y\") |> filter(v";
        let found = session.completions(text, text.len());
        let found: Vec<_> = found.iter().map(|c| (&*c.text, &*c.about)).collect();
        assert_eq!(found[..2], [("visit", "date"), ("visit_y", "date")]);
    }
}

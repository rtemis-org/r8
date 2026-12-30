//! The text of a workflow, as lines of spans with roles ([`crate::text`]): its
//! header, its call, its parameters and its result, as those of a typed
//! function, and its steps. One reading of a step (`steps`) gives its text to
//! every form: its lines in the print, its one line in the print of a long
//! workflow, and the count of the header's line.
//!
//! A step's lines state its call, the condition under which a run takes it,
//! each argument with the type of what it gives, the type of the result, and
//! the rules and the guarantees of what it calls. An argument whose type does
//! not decide whether it satisfies the parameter's is `checked when it runs`
//! ([`Connection::Depends`]).

use std::collections::HashMap;
use std::sync::Arc;

use crate::callable::{Signature, header, header_name, rows, rule_lines, usage};
use crate::compiled::Snapshot;
use crate::diagnostic::call::{CallExpr, call, field_type, source};
use crate::identity::{Digest, workflow_digest};
use crate::ir::build::{Facts, Produced, generic_method};
use crate::ir::files::format_of_name;
use crate::ir::fit::{Connection, connection};
use crate::ir::json::Chain;
use crate::ir::{
    Action, Argument, Branch, Callee, CharacterType, Command, Constant, FieldPath, FieldType,
    FileCall, Literal, Logic, Output, ParamDef, ProgramArgument, ProgramInput, ProgramResult,
    ProgramStep, RuleDef, StepCall, StepValue, TypeDef, WorkflowDef,
};
use crate::layout::cut;
use crate::layout::declaration::{default_line, literal_text, plain};
use crate::layout::declaration_line::callable_line;
use crate::name::{Name, QualifiedName};
use crate::problem::{Notation, Syntax};
use crate::record::RecordError;
use crate::registry::{Registry, names_an_output};
use crate::rules::text::text_in;
use crate::rules::{NoLookup, TypeLookup, reads};
use crate::text::{Line, Role, Span, Text};

/// The number of steps above which the print gives each step one line.
pub const LONG: usize = 12;

/// The columns of a constant in a call.
const CONSTANT_WIDTH: usize = 40;

/// What the value of a line comes from.
#[derive(Debug, Clone)]
struct Source {
    /// The call, the question, or the earlier step, as the body writes it.
    text: Vec<Span>,
    /// Whether it is a question.
    question: bool,
    /// Each argument, `param = value`, with the text of its type.
    inputs: Vec<(String, String)>,
    /// The rules and the guarantees of what it calls.
    rules: Vec<RuleDef>,
    ensures: Vec<RuleDef>,
    /// The parameters and the earlier steps that it reads.
    reads: Vec<Read>,
    /// The function that a map calls and the items that it calls it for,
    /// `f, each of x`.
    map: Option<String>,
    /// Whether the lookup lacks the function or the type that it calls.
    unheld: bool,
}

/// A parameter or an earlier step that a step reads.
#[derive(Debug, Clone, PartialEq, Eq)]
struct Read {
    /// Its name.
    from: String,
    /// The path to the field read, as the host writes it after the name; `""`
    /// for the whole value.
    field: String,
}

/// A step, read once for every form of its text.
#[derive(Debug, Clone)]
struct StepText {
    name: String,
    /// The condition of its first source; `None` for a step that every run
    /// takes.
    condition: Option<String>,
    /// The parameters and the earlier steps that the condition reads.
    condition_reads: Vec<String>,
    source: Source,
    /// What gives the value where the condition does not hold.
    otherwise: Option<Source>,
    /// The type of its value.
    returns: String,
}

impl StepText {
    fn questions(&self) -> usize {
        let sources = std::iter::once(&self.source).chain(&self.otherwise);
        sources.filter(|s| s.question).count()
    }

    /// `name <- call`, or `name = call` in r8's notation.
    fn head(&self, s: &dyn Syntax) -> Vec<Span> {
        let gives = match s.notation() {
            Notation::R => " <- ",
            Notation::R8 => " = ",
        };
        let mut spans = vec![
            Span::new(self.name.clone(), Role::Strong),
            Span::new(gives, Role::Plain),
        ];
        spans.extend(self.source.text.iter().cloned());
        spans
    }

    /// `name <- call -> type, if condition, otherwise call`.
    fn line(&self, s: &dyn Syntax, width: usize) -> Line {
        let mut spans = self.head(s);
        spans.push(Span::new(" -> ", Role::Muted));
        spans.push(Span::new(self.returns.clone(), Role::TypeName));
        if let Some(c) = &self.condition {
            spans.push(Span::new(", if ", Role::Muted));
            spans.push(Span::new(c.clone(), Role::Plain));
        }
        if let Some(o) = &self.otherwise {
            spans.push(Span::new(", otherwise ", Role::Muted));
            spans.extend(o.text.iter().cloned());
        }
        Line::new(1, cut_spans(spans, width.saturating_sub(2)))
    }

    /// The step's lines: what it calls, its condition, its arguments, its
    /// result, and the rules and the guarantees of what it calls. The lines of
    /// each side of an `else` stand below it.
    fn lines(&self, s: &dyn Syntax) -> Vec<Line> {
        let mut out = vec![Line::new(1, self.head(s))];
        if let Some(c) = &self.condition {
            out.push(Line::new(
                2,
                vec![
                    Span::new("if ", Role::Muted),
                    Span::new(c.clone(), Role::Plain),
                ],
            ));
        }
        let depth = if self.otherwise.is_some() { 3 } else { 2 };
        out.extend(input_lines(&self.source, depth));
        if self.otherwise.is_some() {
            out.extend(checks(&self.source, depth, s));
        }
        if let Some(o) = &self.otherwise {
            let mut spans = vec![Span::new("otherwise ", Role::Muted)];
            spans.extend(o.text.iter().cloned());
            out.push(Line::new(2, spans));
            out.extend(input_lines(o, depth));
            out.extend(checks(o, depth, s));
        }
        out.push(Line::new(
            2,
            vec![
                Span::new("-> ", Role::Muted),
                Span::new(self.returns.clone(), Role::TypeName),
            ],
        ));
        if self.otherwise.is_none() {
            out.extend(checks(&self.source, depth, s));
        }
        out
    }
}

/// Adds `read` where `reads` lacks it.
fn add(reads: &mut Vec<Read>, read: Read) {
    if !reads.contains(&read) {
        reads.push(read);
    }
}

fn checks(source: &Source, depth: usize, s: &dyn Syntax) -> Vec<Line> {
    let mut out = rule_lines(depth, "rule", &source.rules, s);
    out.extend(rule_lines(depth, "ensures", &source.ensures, s));
    out
}

/// The rows `param = value  type`, their types aligned.
fn input_lines(source: &Source, depth: usize) -> Vec<Line> {
    let width = |t: &str| crate::layout::display_width(t);
    let pad = (source.inputs.iter())
        .map(|(given, _)| width(given))
        .max()
        .unwrap_or(0)
        + 2;
    (source.inputs.iter())
        .map(|(given, ty)| {
            let mut spans = vec![Span::new(given.clone(), Role::FieldName)];
            if !ty.is_empty() {
                spans.push(Span::new(" ".repeat(pad - width(given)), Role::Plain));
                spans.push(Span::new(ty.clone(), Role::TypeName));
            }
            Line::new(depth, spans)
        })
        .collect()
}

/// `(spans, width) -> spans`: the spans in `width` columns, the one that passes
/// them cut with an ellipsis and the later ones left out.
fn cut_spans(spans: Vec<Span>, width: usize) -> Vec<Span> {
    let wide = |s: &Span| crate::layout::display_width(&s.text);
    if spans.iter().map(wide).sum::<usize>() <= width {
        return spans;
    }
    let mut out = Vec::new();
    // The ellipsis of a cut takes up to three columns.
    let mut left = width.saturating_sub(3);
    for mut span in spans {
        let w = wide(&span);
        if w > left {
            span.text = cut(&format!("{}   ", span.text), left + 3, false);
            out.push(span);
            break;
        }
        left -= w;
        out.push(span);
    }
    out
}

/// What a step calls, as its declaration states it.
#[derive(Default)]
struct Called<'a> {
    /// Whether the lookup holds what the step calls.
    held: bool,
    /// The parameters or the fields, in order, each with its type.
    params: Vec<(&'a str, Option<&'a FieldType>)>,
    /// The number of them that take an argument by position.
    positional: usize,
    rules: &'a [RuleDef],
    ensures: &'a [RuleDef],
}

fn called<'a>(callee: &Callee, lookup: &'a dyn TypeLookup) -> Called<'a> {
    let params = |all: &'a [ParamDef], positional: Option<usize>| {
        let params: Vec<_> = all.iter().map(|p| (p.name(), p.ty())).collect();
        (positional.unwrap_or(params.len()), params)
    };
    match callee {
        Callee::Function(q) => lookup.function_of(q).map(|f| {
            let (positional, params) = params(&f.params, f.positional);
            Called {
                held: true,
                params,
                positional,
                rules: &f.rules,
                ensures: &f.ensures,
            }
        }),
        Callee::Generic(q) => generic_method(q, lookup).map(|m| {
            let (positional, params) = params(&m.params, m.positional);
            Called {
                held: true,
                params,
                positional,
                rules: &m.rules,
                ensures: &m.ensures,
            }
        }),
        // A constructor takes its fields by their names.
        Callee::Struct(q) => match lookup.find(q) {
            Some(TypeDef::Struct(d)) => Some(Called {
                held: true,
                params: (d.fields.iter())
                    .map(|f| (f.name.as_str(), Some(&f.ty)))
                    .collect(),
                ..Called::default()
            }),
            _ => None,
        },
        Callee::Variant(q, variant) => match lookup.find(q) {
            Some(TypeDef::Enum(e)) => (e.variant(variant.as_str()))
                .and_then(|v| v.content(lookup).ok())
                .map(|held| Called {
                    held: true,
                    params: (held.fields.iter())
                        .map(|f| (f.name.as_str(), Some(&f.ty)))
                        .collect(),
                    ..Called::default()
                }),
            _ => None,
        },
    }
    .unwrap_or_default()
}

/// The call that names the output `o`, with its format where its name states
/// another one.
fn output_call(o: &Output) -> CallExpr {
    let texts = |items: &[Box<str>]| {
        let items = items.iter().map(|t| CallExpr::Text(t.to_string()));
        CallExpr::Vector(items.collect())
    };
    let mut args = vec![("", CallExpr::Text(o.name.to_string()))];
    match &o.ty {
        FieldType::Directory { must_contain } => {
            if !must_contain.is_empty() {
                args.push(("must_contain", texts(must_contain)));
            }
            return call("R8::output_directory", &args);
        }
        FieldType::File {
            format,
            secondary_files,
        } => {
            let stated = format.as_deref();
            if let Some(f) = stated.filter(|f| format_of_name(&o.name).as_deref() != Some(*f)) {
                args.push(("format", CallExpr::Text(f.to_string())));
            }
            if !secondary_files.is_empty() {
                args.push(("secondary_files", texts(secondary_files)));
            }
        }
        _ => {}
    }
    call("R8::output_file", &args)
}

/// `reads |> program("p") |> program("q", result = ...)`, or, where the host
/// has no such pipe, `program("q", stdin = program("p", stdin = reads), ...)`. Each call holds
/// every argument, so that the text is code to run.
pub(crate) fn program_text(program: &ProgramStep, s: &dyn Syntax) -> String {
    let pipes = s.pipes_programs();
    let mut before = program.stdin.as_ref().map(|p| source(&path_text(p, s)));
    let mut parts: Vec<String> = Vec::new();
    if pipes {
        parts.extend(before.take().map(|p| s.call(&p)));
    }
    for (i, c) in program.commands.iter().enumerate() {
        let last = i + 1 == program.commands.len();
        let result = last.then_some(&program.result);
        let call = command(c, before.take(), result, s);
        if pipes {
            parts.push(s.call(&call));
        } else {
            before = Some(call);
        }
    }
    parts.extend(before.map(|call| s.call(&call)));
    parts.join(" |> ")
}

/// `(command, syntax) -> line`: the call of `program()` that starts `c`, without what it reads
/// as its standard input and what its step gives. It holds every argument.
pub(crate) fn command_line(c: &Command, s: &dyn Syntax) -> String {
    s.call(&command(c, None, None, s))
}

/// The call of `program()` that starts `c`, which reads `stdin`, with the
/// `result` of the step where `c` is its last program.
fn command(
    c: &Command,
    stdin: Option<CallExpr>,
    result: Option<&ProgramResult>,
    s: &dyn Syntax,
) -> CallExpr {
    let text = |t: &str| CallExpr::Text(t.to_string());
    let value = |a: &ProgramArgument| match a {
        ProgramArgument::Text(t) => text(t),
        ProgramArgument::Source(p) => source(&path_text(p, s)),
    };
    let mut args = vec![("", text(&c.program))];
    if !c.args.is_empty() {
        args.push(("", CallExpr::Vector(c.args.iter().map(value).collect())));
    }
    args.extend(stdin.map(|x| ("stdin", x)));
    args.extend(result.map(|r| match r {
        ProgramResult::Written(o) => ("result", output_call(o)),
        ProgramResult::Printed(o) => ("stdout", output_call(o)),
        ProgramResult::Several(outputs) => {
            let named = outputs.iter().map(|(l, o)| (l.as_str(), output_call(o)));
            ("result", CallExpr::record(named))
        }
    }));
    if !c.env.is_empty() {
        let env = c.env.iter().map(|(name, a)| (&**name, value(a)));
        args.push(("env", CallExpr::record(env)));
    }
    if !c.pass_env.is_empty() {
        let names = c.pass_env.iter().map(|n| text(n)).collect();
        args.push(("pass_env", CallExpr::Vector(names)));
    }
    call("R8::program", &args)
}

pub(crate) fn path_text(p: &FieldPath, s: &dyn Syntax) -> String {
    text_in(&Logic::Path(p.clone()), s)
}

/// What the steps read so far give.
struct Known<'a> {
    facts: Facts<'a>,
    /// The steps whose value comes from a function or a type that the lookup
    /// lacks.
    unknown: Vec<String>,
}

impl Known<'_> {
    fn lacks(&self, p: &FieldPath) -> bool {
        self.unknown.iter().any(|u| u == p.first())
    }
}

/// The constant `c` as an expression of a call, which each host writes in its own code; `None`
/// for a value that no such expression holds, such as a date.
fn constant_call(c: &Constant) -> Option<CallExpr> {
    fn value(x: &Literal) -> Option<CallExpr> {
        Some(match x {
            Literal::Null | Literal::Missing => source("missing"),
            Literal::Logical(x) => (*x).into(),
            Literal::Integer(x) => (*x).into(),
            Literal::Double(x) => x.get().into(),
            Literal::Character(x) => (&**x).into(),
            Literal::List(items) => {
                CallExpr::Vector(items.iter().map(value).collect::<Option<_>>()?)
            }
            _ => return None,
        })
    }
    Some(match c {
        Constant::Value { value: x, .. } => value(x)?,
        Constant::Rule(r) if r.when.is_none() => CallExpr::Expression(r.invariant.clone()),
        Constant::Calc(c) if c.ty.is_none() && c.names.is_none() => {
            CallExpr::Expression(c.expr.clone())
        }
        Constant::Each(e) => CallExpr::Expression(e.clone()),
        Constant::List(items) if items.iter().all(|(n, _)| n.is_none()) => {
            // A name of a column among several items is the list of it.
            let item = |(_, c): &(Option<Box<str>>, Constant)| match constant_call(c)? {
                CallExpr::Vector(mut one) if one.len() == 1 => one.pop(),
                item => Some(item),
            };
            CallExpr::Vector(items.iter().map(item).collect::<Option<_>>()?)
        }
        Constant::List(items) => {
            let member = |(n, c): &(Option<Box<str>>, Constant)| {
                Some((n.as_deref()?.to_string(), constant_call(c)?))
            };
            let members = items.iter().map(member).collect::<Option<_>>()?;
            let more = false;
            CallExpr::Record { members, more }
        }
        _ => return None,
    })
}

struct Reader<'a> {
    def: &'a WorkflowDef,
    namespace: &'a str,
    lookup: &'a dyn TypeLookup,
    s: &'a dyn Syntax,
}

impl<'a> Reader<'a> {
    fn path(&self, p: &FieldPath) -> String {
        path_text(p, self.s)
    }

    fn read(&self, p: &FieldPath) -> Read {
        let from = p.first().to_string();
        let path = self.path(p);
        let whole = FieldPath::new(&[p.first()]).map(|first| self.path(&first));
        let field = whole
            .ok()
            .and_then(|w| path.strip_prefix(&w).map(str::to_string));
        Read {
            from,
            field: field.unwrap_or_default(),
        }
    }

    /// The name by which the body calls `q`: bare in its own namespace.
    fn name(&self, q: &QualifiedName) -> String {
        if q.namespace.as_str() == self.namespace {
            return q.name.to_string();
        }
        let call = self.s.function(&q.to_string());
        call.strip_suffix("()").unwrap_or(&call).to_string()
    }

    /// `R8's function, arguments -> call`, as the host writes it.
    fn word(&self, function: &str, inner: &str) -> String {
        let call = self.s.function(function);
        format!("{}({inner})", call.strip_suffix("()").unwrap_or(&call))
    }

    /// The call that writes `ty`, and the type's words where no call does.
    fn type_call(&self, ty: &FieldType) -> String {
        field_type(ty).map_or_else(|| plain(ty, self.s), |call| self.s.call_line(&call))
    }

    fn constant(&self, c: &Constant) -> String {
        let text = match c {
            Constant::Value { ty, value } => literal_text(value, ty, self.lookup, self.s),
            Constant::Rule(r) => self.word("R8::rule", &crate::report::rule_text(r, self.s)),
            Constant::Calc(c) => {
                let mut args = vec![text_in(&c.expr, self.s)];
                args.extend((c.ty.as_ref()).map(|t| format!("type = {}", self.type_call(t))));
                args.extend(c.names.as_ref().map(|names| {
                    let value = names.iter().cloned().map(Literal::Character).collect();
                    let ty = FieldType::Vec {
                        element: Box::new(FieldType::Character(CharacterType::default())),
                        min_length: None,
                        max_length: None,
                        unique: false,
                    };
                    let value = Literal::List(value);
                    format!("names = {}", literal_text(&value, &ty, self.lookup, self.s))
                }));
                self.word("R8::calc", &args.join(", "))
            }
            Constant::Each(e) => text_in(e, self.s),
            Constant::Type(t) => self.type_call(t),
            Constant::List(items) => {
                let item = |(name, c): &(Option<Box<str>>, Constant)| match name {
                    Some(n) => format!("{n} = {}", self.constant(c)),
                    None => self.constant(c),
                };
                let items: Vec<String> = items.iter().map(item).collect();
                self.word("list", &items.join(", "))
            }
        };
        cut(&text, CONSTANT_WIDTH, false)
    }

    /// The constant `c` for the parameter `param` of `function` in r8's text, where a condition
    /// and a calculation stand as they are, and the name of a column stands bare; `None` in
    /// another host's code, and for a constant that r8's text cannot write.
    fn r8_constant(&self, function: &QualifiedName, param: &str, c: &Constant) -> Option<String> {
        if self.s.notation() != Notation::R8 {
            return None;
        }
        let function = function.to_string();
        let mut constant = constant_call(c)?;
        if names_an_output(&function, param) {
            constant = call("R8::output_file", &[("", constant)]);
        }
        let text = self.s.call(&call(&function, &[(param, constant)]));
        let name = self.s.function(&function);
        let start = format!("{}(", name.strip_suffix("()")?);
        let text = text.strip_prefix(&start)?.strip_suffix(')')?;
        // The text of some calls leaves the parameter's name out.
        let text = text.strip_prefix(&format!("{param} = ")).unwrap_or(text);
        Some(cut(text, CONSTANT_WIDTH, false))
    }

    /// The type `t` in words, a table of any type as `table` in r8, whose text has no trait.
    fn type_words(&self, t: &FieldType) -> String {
        match t {
            FieldType::Dyn { r#trait }
                if self.s.notation() == Notation::R8 && r#trait.to_string() == "R8::Table" =>
            {
                "table".to_string()
            }
            t => plain(t, self.s),
        }
    }

    /// The types of `of`, `optional` before them where it may be absent, and
    /// whether the run checks them against `want`. A value without a type is
    /// `unknown` where the lookup lacks what gives it, and `any` otherwise.
    fn types(&self, of: &Produced<'_>, want: Option<&FieldType>, unknown: bool) -> String {
        let mut texts: Vec<String> = Vec::new();
        let mut depends = false;
        for side in &of.sides {
            let text = match (&side.ty, side.results) {
                (_, Some(outputs)) => {
                    let of = |(l, o): &(Name, Output)| format!("{l}: {}", plain(&o.ty, self.s));
                    outputs.iter().map(of).collect::<Vec<_>>().join(", ")
                }
                (Some(t), _) => self.type_words(t),
                _ if unknown => "unknown".to_string(),
                _ => "any".to_string(),
            };
            if !texts.contains(&text) {
                texts.push(text);
            }
            depends |= want.is_some_and(|w| {
                (side.ty.as_ref())
                    .is_none_or(|t| connection(self.lookup, t, w) != Connection::Always)
            });
        }
        let mut out = texts.join(" or ");
        if of.absent {
            depends |= want.is_some();
            out.insert_str(0, "optional ");
        }
        if depends {
            out.push_str(", checked when it runs");
        }
        out
    }

    /// The text of an argument, and that of its type for the parameter's type
    /// `want`.
    fn argument(
        &self,
        a: &Argument,
        want: Option<&FieldType>,
        known: &Known<'a>,
    ) -> (String, String) {
        match a {
            Argument::Source(p) => (
                self.path(p),
                self.types(&known.facts.source(p), want, known.lacks(p)),
            ),
            Argument::Constant(c) => {
                let ty = match c {
                    Constant::Value {
                        ty,
                        value: Literal::Null,
                    } => plain(ty, self.s),
                    // A value that is given is of the type that `optional()` holds.
                    Constant::Value { ty, .. } => plain(ty.present(), self.s),
                    _ => String::new(),
                };
                (self.constant(c), ty)
            }
            Argument::Function(q) => (self.name(q), "function".to_string()),
            // `call()` shows the arguments of a map's function one by one.
            Argument::Named(_) => Default::default(),
        }
    }

    fn call(&self, c: &StepCall, known: &Known<'a>) -> Source {
        let called = called(&c.callee, self.lookup);
        let name = match &c.callee {
            Callee::Variant(q, v) => format!("{}@{v}", self.name(q)),
            callee => self.name(callee.qualified_name()),
        };
        let function = c.args.iter().find_map(|(_, a)| match a {
            Argument::Function(q) => Some(q),
            _ => None,
        });
        let mapped = function.and_then(|q| self.lookup.function_of(q));
        let wanted = |n: &str| called.params.iter().find(|(p, _)| *p == n)?.1;
        let mut given: Vec<(&str, &Argument, Option<&FieldType>)> = Vec::new();
        for (n, a) in &c.args {
            match a {
                // The further arguments of a map, each a parameter of the function
                // that it calls.
                Argument::Named(more) => given.extend(more.iter().map(|(n, a)| {
                    let of = mapped.and_then(|f| f.params.iter().find(|p| p.name() == &**n));
                    (&**n, a, of.and_then(ParamDef::ty))
                })),
                a => given.push((n, a, wanted(n))),
            }
        }
        let mut inputs = Vec::new();
        let mut reads = Vec::new();
        let mut over: Option<String> = None;
        let mut shown: Vec<String> = Vec::new();
        // An argument stands by position while each before it does.
        let mut in_place = true;
        for (i, (n, a, want)) in given.into_iter().enumerate() {
            let (mut text, ty) = self.argument(a, want, known);
            if let Argument::Constant(constant) = a
                && let Some(written) = self.r8_constant(c.callee.qualified_name(), n, constant)
            {
                text = written;
            }
            let within = match a {
                Argument::Constant(c) => c.sources(),
                Argument::Source(p) => vec![p],
                _ => Vec::new(),
            };
            within.iter().for_each(|p| add(&mut reads, self.read(p)));
            if i == 0 {
                over = Some(text.clone());
            }
            in_place &= i < called.positional && called.params.get(i).is_some_and(|p| p.0 == n);
            shown.push(if in_place {
                text.clone()
            } else {
                format!("{n} = {text}")
            });
            inputs.push((format!("{n} = {text}"), ty));
        }
        Source {
            text: vec![Span::new(
                format!("{name}({})", shown.join(", ")),
                Role::Plain,
            )],
            question: false,
            inputs,
            rules: called.rules.to_vec(),
            ensures: called.ensures.to_vec(),
            reads,
            map: function
                .zip(over)
                .map(|(f, x)| format!("{}, each of {x}", self.name(f))),
            unheld: !called.held || (function.is_some() && mapped.is_none()),
        }
    }

    fn action(&self, a: &Action, known: &Known<'a>) -> Source {
        match a {
            Action::Call(c) => self.call(c, known),
            Action::Program(p) => self.program(p, known),
            Action::Question(q) => {
                let mut inner = match &q.ty {
                    FieldType::Named { name } => self.name(name),
                    ty => self.type_call(ty),
                };
                let mut inputs = Vec::new();
                if let Some(p) = &q.show {
                    let show = format!("show = {}", self.path(p));
                    inner.push_str(&format!(", {show}"));
                    inputs.push((
                        show,
                        self.types(&known.facts.source(p), None, known.lacks(p)),
                    ));
                }
                Source {
                    text: vec![Span::new(
                        self.word("R8::question", &inner),
                        Role::Highlight,
                    )],
                    question: true,
                    inputs,
                    rules: Vec::new(),
                    ensures: Vec::new(),
                    reads: q.show.iter().map(|p| self.read(p)).collect(),
                    map: None,
                    unheld: false,
                }
            }
        }
    }

    /// The calls of `program()`, each with what it reads, and the inputs of
    /// the step: its standard input, the parameters and the steps among the
    /// arguments, and those that give a variable its value.
    fn program(&self, program: &ProgramStep, known: &Known<'a>) -> Source {
        let mut reads = Vec::new();
        let mut inputs = Vec::new();
        for (_, input, p) in program.sources() {
            let path = self.path(p);
            let given = match input {
                ProgramInput::Stdin => format!("stdin = {path}"),
                ProgramInput::Argument => path,
                ProgramInput::Variable(name) => format!("{name} = {path}"),
            };
            let row = (
                given,
                self.types(&known.facts.source(p), None, known.lacks(p)),
            );
            if !inputs.contains(&row) {
                inputs.push(row);
            }
            add(&mut reads, self.read(p));
        }
        Source {
            text: vec![Span::new(program_text(program, self.s), Role::Plain)],
            question: false,
            inputs,
            rules: Vec::new(),
            ensures: Vec::new(),
            reads,
            map: None,
            unheld: false,
        }
    }

    fn branch(&self, b: &Branch, known: &Known<'a>) -> Source {
        match b {
            Branch::Action(a) => self.action(a, known),
            Branch::Earlier(p) => Source {
                text: vec![Span::new(self.path(p), Role::Plain)],
                question: false,
                inputs: Vec::new(),
                rules: Vec::new(),
                ensures: Vec::new(),
                reads: vec![self.read(p)],
                map: None,
                unheld: false,
            },
        }
    }

    /// Each step, in the order of the lines, and the type of the last.
    fn steps(&self) -> Vec<StepText> {
        let mut known = Known {
            facts: Facts::of_params(self.def, self.lookup),
            unknown: Vec::new(),
        };
        let mut out = Vec::new();
        for step in &self.def.steps {
            let (condition, source, otherwise) = match &step.value {
                StepValue::Always(a) => (None, self.action(a, &known), None),
                StepValue::If {
                    condition,
                    then,
                    otherwise,
                } => (
                    Some(text_in(condition, self.s)),
                    self.branch(then, &known),
                    otherwise.as_ref().map(|o| self.branch(o, &known)),
                ),
            };
            let condition_reads = match &step.value {
                StepValue::If { condition, .. } => reads(condition),
                StepValue::Always(_) => Vec::new(),
            };
            known.facts.add(step.name.as_str(), &step.value);
            let lacks =
                |x: &Source| x.unheld || x.reads.iter().any(|r| known.unknown.contains(&r.from));
            let unknown = std::iter::once(&source).chain(&otherwise).any(lacks);
            if unknown {
                known.unknown.push(step.name.to_string());
            }
            let own = FieldPath::new(&[step.name.as_str()]).expect("a step's name is a path");
            out.push(StepText {
                name: step.name.to_string(),
                condition,
                condition_reads,
                source,
                otherwise,
                returns: self.types(&known.facts.source(&own), None, unknown),
            });
        }
        out
    }
}

/// The steps of `def`, read against the declarations of `lookup`.
fn steps(
    q: &QualifiedName,
    def: &WorkflowDef,
    lookup: &dyn TypeLookup,
    s: &dyn Syntax,
) -> Vec<StepText> {
    Reader {
        def,
        namespace: q.namespace.as_str(),
        lookup,
        s,
    }
    .steps()
}

/// `6 steps, 1 question`.
fn counts(steps: &[StepText]) -> (String, String) {
    let count = |n: usize, one: &str| {
        let n_text = crate::message::group_digits(n as u64);
        format!("{n_text} {one}{}", if n == 1 { "" } else { "s" })
    };
    let questions: usize = steps.iter().map(StepText::questions).sum();
    let asked = match questions {
        0 => String::new(),
        n => format!(", {}", count(n, "question")),
    };
    (count(steps.len(), "step"), asked)
}

/// The signature of `def`, whose return type is that of the last step where the
/// declaration states none.
fn signature(
    q: &QualifiedName,
    def: &WorkflowDef,
    steps: &[StepText],
    defaults: &HashMap<String, String>,
    s: &dyn Syntax,
) -> Signature {
    let mut defaults = defaults.clone();
    for p in &def.params {
        let ParamDef::Full(p) = p else { continue };
        let (Some(ty), Some(d)) = (&p.ty, &p.default) else {
            continue;
        };
        if FileCall::of(ty, d).is_some() {
            let text = default_line(d, ty, &NoLookup, s);
            defaults.insert(p.name.clone(), text);
        }
    }
    let mut sig = Signature::of_function(q, &def.signature(), &defaults, s);
    if sig.returns.is_none() {
        sig.returns = steps.last().map(|l| l.returns.clone());
    }
    sig
}

/// The declaration that a host's object of a workflow stands for, and the
/// declarations that its steps are read against.
#[derive(Debug, Clone)]
pub struct HeldWorkflow {
    name: QualifiedName,
    def: WorkflowDef,
    /// The declarations of the object's own record, read before the session's.
    own: Option<Arc<Snapshot>>,
    session: Arc<Snapshot>,
}

/// Why the steps of a host's object of a workflow are not known.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Unheld {
    /// The registry holds another workflow of the name.
    Another,
    /// The registry holds no workflow of the name.
    Unregistered,
    /// The object carries neither its record nor the digest of its declaration.
    AttributesLost,
    /// Another version of R8 wrote the object's record.
    OtherVersion,
    /// The object's record does not read, or lacks the workflow.
    Damaged,
}

impl HeldWorkflow {
    /// `(registry, name, digest, record) -> workflow`: the workflow of `registry`
    /// where its digest is `copy`, that of the object's declaration, and that of
    /// the object's own `record` ([`Registry::workflow_record`]) otherwise. The
    /// registry stays as it is.
    pub fn of(
        registry: &Registry,
        q: &QualifiedName,
        copy: Option<&Digest>,
        record: Option<&[u8]>,
    ) -> Result<HeldWorkflow, Unheld> {
        let session = registry.snapshot();
        let held = workflow_of(&session, q);
        if let (Some(def), Some(copy)) = (held, copy)
            && workflow_digest(def) == *copy
        {
            return Ok(HeldWorkflow {
                name: q.clone(),
                def: def.clone(),
                own: None,
                session,
            });
        }
        let record = record.ok_or(match (held, copy) {
            (_, None) => Unheld::AttributesLost,
            (Some(_), _) => Unheld::Another,
            (None, _) => Unheld::Unregistered,
        })?;
        let entries = crate::record::decode(record).map_err(|e| match e {
            RecordError::Newer { .. } | RecordError::Writer(_) => Unheld::OtherVersion,
            _ => Unheld::Damaged,
        })?;
        // The entries enter without a check: they may name declarations of a
        // package, which a record leaves out and `session` may hold.
        let own = Registry::new();
        (own.declare_records(entries, "", false)).map_err(|_| Unheld::Damaged)?;
        let own = own.snapshot();
        let def = workflow_of(&own, q).ok_or(Unheld::Damaged)?.clone();
        Ok(HeldWorkflow {
            name: q.clone(),
            def,
            own: Some(own),
            session,
        })
    }

    /// The workflow's qualified name.
    pub fn name(&self) -> &QualifiedName {
        &self.name
    }

    /// The workflow's declaration.
    pub fn def(&self) -> &WorkflowDef {
        &self.def
    }

    /// `(defaults, full, syntax, width) -> text`: the print of the workflow: each
    /// step with its lines, or, above [`LONG`] steps and without `full`, one line
    /// for each, and the call that prints every line. `defaults` holds the
    /// defaults of its parameters by name, as the host writes them.
    pub fn text(
        &self,
        defaults: &HashMap<String, String>,
        full: bool,
        s: &dyn Syntax,
        width: usize,
    ) -> Text {
        let steps = self.steps(s);
        let sig = signature(&self.name, &self.def, &steps, defaults, s);
        let mut lines = vec![header("workflow", &header_name(&self.name, s))];
        lines.extend(usage(&sig, 0, width));
        lines.extend(rows(&sig, 1));
        if let (Some(last), Some(line)) = (self.def.steps.last(), lines.last_mut()) {
            line.spans.push(Span::new(", from step ", Role::Muted));
            line.spans.push(Span::new(last.name.as_str(), Role::Strong));
        }
        lines.extend(rule_lines(1, "rule", &self.def.rules, s));
        let (count, asked) = counts(&steps);
        lines.push(Line::new(
            0,
            vec![Span::new(format!("{count}{asked}:"), Role::Summary)],
        ));
        if full || steps.len() <= LONG {
            lines.extend(steps.iter().flat_map(|t| t.lines(s)));
        } else {
            lines.extend(steps.iter().map(|t| t.line(s, width)));
            let every = s.call_line(&CallExpr::Call {
                function: "print".to_string(),
                arguments: vec![
                    (String::new(), CallExpr::Reference("x".to_string())),
                    ("full".to_string(), CallExpr::Logical(true)),
                ],
            });
            lines.push(muted(format!("Every line: {every}")));
        }
        Text { lines }
    }

    /// `(syntax, width) -> line`: the one-line text of the workflow: its header,
    /// its parameters, its result, and the numbers of its steps and its
    /// questions, `<r8 workflow ns::clean> (file: character) -> table, 6 steps, 1
    /// question`.
    pub fn line(&self, s: &dyn Syntax, width: usize) -> String {
        let steps = self.steps(s);
        let sig = signature(&self.name, &self.def, &steps, &HashMap::new(), s);
        let (count, asked) = counts(&steps);
        let after = format!(", {count}{asked}");
        let name = header_name(&self.name, s);
        let room = width.saturating_sub(after.len());
        let line = callable_line("workflow", &name, None, &sig, room);
        format!("{line}{after}")
    }

    /// `syntax -> flowchart`: the workflow as a Mermaid flowchart
    /// (`mermaid`).
    pub fn mermaid(&self, s: &dyn Syntax) -> String {
        let last = self.def.steps.last().map(|l| l.name.as_str());
        let params: Vec<&str> = self.def.params.iter().map(ParamDef::name).collect();
        mermaid::flowchart(&params, &self.steps(s), last, s)
    }

    fn steps(&self, s: &dyn Syntax) -> Vec<StepText> {
        match &self.own {
            None => steps(&self.name, &self.def, &*self.session, s),
            Some(own) => {
                let lookup = Chain {
                    first: &**own,
                    then: &*self.session,
                };
                steps(&self.name, &self.def, &lookup, s)
            }
        }
    }
}

/// `(name, parameters, defaults, reason, syntax, width) -> text`: the print of
/// an object of the workflow `q` whose steps are not known: its header, its call
/// with the names of its parameters, the reason, and what gives the steps.
pub fn unheld_text(
    q: &QualifiedName,
    params: Vec<String>,
    defaults: &HashMap<String, String>,
    why: Unheld,
    s: &dyn Syntax,
    width: usize,
) -> Text {
    let sig = Signature::of_names(q.name.as_str(), params, defaults);
    let mut lines = vec![header("workflow", &header_name(q, s))];
    lines.extend(usage(&sig, 0, width));
    lines.extend(reason(q, why, s).map(muted));
    Text { lines }
}

/// `(name, reason, syntax) -> flowchart`: the Mermaid flowchart of an object of
/// the workflow `q` whose steps are not known: one node, which states the reason
/// and what gives the steps.
pub fn unheld_mermaid(q: &QualifiedName, why: Unheld, s: &dyn Syntax) -> String {
    mermaid::note(&reason(q, why, s).join("\n"))
}

/// Why the steps are not known, and what gives them.
fn reason(q: &QualifiedName, why: Unheld, s: &dyn Syntax) -> [String; 2] {
    let declare = s.function("R8::new_workflow");
    let again = format!("To see them, run its call of {declare} again.");
    let (why, action) = match why {
        Unheld::Another => (
            format!(
                "this workflow was kept without its steps, and the `{q}` of this session is another one"
            ),
            again,
        ),
        Unheld::Unregistered => (
            format!("`{q}` is not declared in this session"),
            format!("Load the package that declares it, or run its call of {declare}."),
        ),
        Unheld::AttributesLost => (
            "this workflow was kept without its steps".to_string(),
            again,
        ),
        Unheld::OtherVersion => (
            "another version of R8 saved this workflow, and this version cannot read it"
                .to_string(),
            again,
        ),
        Unheld::Damaged => ("the saved workflow is damaged".to_string(), again),
    };
    [format!("Steps not shown: {why}."), action]
}

/// `(name, syntax) -> line`: the one-line text of an object of the workflow `q`
/// whose steps are not known, its header.
pub fn unheld_line(q: &QualifiedName, s: &dyn Syntax) -> String {
    header("workflow", &header_name(q, s)).plain()
}

fn workflow_of<'a>(docs: &'a Snapshot, q: &QualifiedName) -> Option<&'a WorkflowDef> {
    let doc = docs.namespace(&q.namespace)?;
    doc.workflows.iter().find(|w| w.name == q.name)
}

fn muted(text: String) -> Line {
    Line::new(0, vec![Span::new(text, Role::Muted)])
}

mod mermaid;
#[cfg(test)]
mod tests;

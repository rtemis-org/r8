//! The statement `workflow`: its declaration in the registry of the session, or its first
//! refusal at the part of the text that it is about.
//!
//! The core reads the body as it reads that of every host ([`rtemis_r8::ir::build::Body`]):
//! each step as a line, what each name of it names, and its constants.
//!
//! Nothing of the body runs here. The core decides which calls a step can make, and what a
//! step can read. A step reads the workflow's parameters and its earlier steps alone, so that
//! a workflow gives the same result in every session.

mod call;
mod line;
mod one_call;
#[cfg(all(unix, feature = "program"))]
mod run;
mod tables;

use std::cell::OnceCell;
use std::path::Path;
use std::sync::Arc;

use rtemis_r8::compiled::Snapshot;
use rtemis_r8::diagnostic::{Object, Received};
use rtemis_r8::identity::workflow_digest;
use rtemis_r8::ir::build::{
    ArgSpec, Body, BodySpec, ConstantKind, ConstantSpec, DefaultSpec, DefaultValue, Form, Found,
    GivenArgument, Line, NamespaceSpec, Observed, OtherForm, ParamSpec, ParamValue, TextSpec,
    TypeSpec, WorkflowSpec, session_value_read,
};
use rtemis_r8::ir::type_text::{self, TypeFault};
use rtemis_r8::ir::{
    DeclError, FieldType, Literal, LiteralRef, Logic, Operator, Param, ParamDef, RuleDef,
    declaration_refusal,
};
use rtemis_r8::layout::declaration::default_line;
use rtemis_r8::name::{Name, QualifiedName};
use rtemis_r8::registry::Registry;
use rtemis_r8::rules::{ExprPlace, NoLookup, TypeLookup};
use rtemis_r8::workflow_text::HeldWorkflow;
use rtemis_r8_lang::{
    Argument, Call, Parameter, SourceSpan, Statement, StatementKind, Value, ValueKind, Workflow,
};
use rtemis_r8_parser::{
    ParsedExpr, ParsedExprKind, ParsedType, is_expression_function, r8_spelling,
};

use crate::call::{FUNCTIONS, condition_of_rule, takes_doubles, to_doubles};
use crate::refusal::{self as refuse, Refusal};
use crate::session::{SYNTAX, Session};
use crate::value::literal;

pub(crate) use line::FORMAT_SHELL;

/// The namespace of what a session declares.
const NAMESPACE: &str = "global";

/// The function that names a file of a program.
pub(crate) const OUTPUT_FILE: &str = "output_file";

/// The function that names a directory of a program.
pub(crate) const OUTPUT_DIRECTORY: &str = "output_directory";

/// The functions that the body of a workflow alone calls.
const STEP_FUNCTIONS: [&str; 5] = [
    "program",
    OUTPUT_FILE,
    OUTPUT_DIRECTORY,
    "question",
    "system",
];

/// Whether `function` is `program()` or a function of its arguments.
pub(crate) fn is_of_program(function: &str) -> bool {
    matches!(function, "program" | OUTPUT_FILE | OUTPUT_DIRECTORY)
}

/// Whether the place `at` stands in the body of a workflow of `text`, whose statement cannot be
/// read: after a line that begins one, and before a line that ends it.
pub(crate) fn is_in_workflow(text: &str, at: SourceSpan) -> bool {
    let mut lines = text[..at.start as usize].lines().rev();
    let edge = lines.find(|l| l.starts_with("workflow ") || l.starts_with('}'));
    edge.is_some_and(|l| l.starts_with('w'))
}

/// What the help of a workflow says of it, after its name.
pub(crate) const WORKFLOW: &str = "a workflow of this session";

/// A workflow that a session holds.
#[derive(Debug, Clone)]
#[non_exhaustive]
pub struct DeclaredWorkflow {
    /// The workflow with its declaration.
    pub held: HeldWorkflow,
    /// The folder from which the files of its defaults are read: that of the script which
    /// declares it, or the working folder for a statement of the prompt.
    pub folder: Arc<Path>,
}

/// The default of the parameter `p` of a workflow, as r8 writes it.
pub(crate) fn default_text(p: &Param) -> Option<String> {
    let default = p.default.as_deref()?;
    Some(default_line(default, p.ty.as_ref()?, &NoLookup, SYNTAX))
}

/// What a statement `workflow` changes.
#[derive(Debug)]
pub(crate) struct Declared {
    /// The declarations of the session with the workflow.
    pub declarations: Arc<Snapshot>,
    /// The workflow, which its name then holds.
    pub workflow: DeclaredWorkflow,
}

/// `(workflow, text, session) -> declarations`: the declaration of `w`, a statement of `text`,
/// in the namespace `global`, in place of an earlier one of its name. The session keeps its own
/// declarations until it takes these. The first refusal stands at the part that it is about.
///
/// The name of a function of r8 is refused, since its call would never reach the workflow. A
/// parameter and a step can have such a name: a body reads a name and a call apart.
pub(crate) fn declare(w: &Workflow, text: &str, session: &Session) -> Result<Declared, Refusal> {
    let name = w.name().name();
    if FUNCTIONS.contains(&name) || STEP_FUNCTIONS.contains(&name) || is_expression_function(name) {
        return Err(refuse::name_of_function(name, w.name().span()));
    }
    let held = Held::default();
    let reader = Walk {
        text,
        session,
        held: &held,
        own: &[],
        line: 0,
        step: None,
    };
    let parameters = w.parameters().iter().map(|p| reader.parameter(p));
    let params = parameters.collect::<Result<Vec<_>, _>>()?;
    let steps = body(w, text, session, &held)?;
    let result = TypeSpec::Type(declared_type(w.result(), session)?);
    let spec = specification(name, &params, steps, Some(result));
    let of = |path: &str| place(w, path);
    let (registry, held) = held_workflow(spec, session, w.name().span(), &of)
        .map_err(|refusal| one_call::with_steps(refusal, w, text, session))?;
    Ok(Declared {
        declarations: registry.snapshot(),
        workflow: DeclaredWorkflow {
            held,
            folder: call::folder_of(session.script.as_deref()),
        },
    })
}

/// The workflow `name` of the session as the core reads it.
fn specification<'p, 'a>(
    name: &str,
    params: &'p [ParamSpec<LiteralRef<'a>>],
    body: Body<Constant<'a>>,
    return_type: Option<TypeSpec>,
) -> WorkflowSpec<'p, LiteralRef<'a>> {
    WorkflowSpec {
        name: Some(name.to_string()),
        namespace: NamespaceSpec {
            name: Some(NAMESPACE.to_string()),
            text: NAMESPACE.to_string(),
            package: None,
            owner: None,
        },
        function: BodySpec::Host,
        params,
        body,
        return_type,
        rules: Ok(Vec::new()),
        description: TextSpec::Text(String::new()),
    }
}

/// `(workflow, session, place of its name, places) -> (declarations, workflow)`: the workflow
/// that the core has checked, in a registry of its own with the declarations of the session.
/// `place` gives the part of the text that the path of a problem leads to.
fn held_workflow(
    spec: WorkflowSpec<'_, LiteralRef<'_>>,
    session: &Session,
    at: SourceSpan,
    place: &dyn Fn(&str) -> SourceSpan,
) -> Result<(Registry, HeldWorkflow), Refusal> {
    let name = spec.name.clone().unwrap_or_default();
    let built = rtemis_r8::ir::build::workflow(spec, Observed::R8, &*session.declarations)
        .map_err(|problems| refused(&name, place, &problems))?;
    let own = |name| Name::new(name).expect("name");
    let plain = name;
    let name = QualifiedName::new(own(NAMESPACE), built.decl.name.clone());
    let digest = workflow_digest(&built.decl);
    let registry = Registry::of_snapshot(own("r8"), Arc::clone(&session.declarations));
    let outcome = registry
        .declare_workflow(&name.namespace, built.decl)
        .map_err(|e| Refusal::Record {
            error: Box::new(e.record(SYNTAX)),
            at,
        })?;
    if !outcome.problems.is_empty() {
        return Err(refused(&plain, place, &outcome.problems));
    }
    let workflow = HeldWorkflow::of(&registry, &name, Some(&digest), None);
    Ok((registry, workflow.expect("workflow")))
}

/// The type that `ty` states. A name without a namespace is one of the session's own types.
pub(crate) fn declared_type(ty: &ParsedType, session: &Session) -> Result<FieldType, Refusal> {
    let declared = |name: &str| {
        let name = match name.contains("::") {
            true => QualifiedName::parse(name),
            false => QualifiedName::parse(&[NAMESPACE, "::", name].concat()),
        };
        name.ok().filter(|q| session.declarations.find(q).is_some())
    };
    type_text::read(ty, &declared).map_err(|e| match e.record(SYNTAX) {
        Some(error) => Refusal::Record {
            error: Box::new(error),
            at: e.at(),
        },
        None => match e {
            TypeFault::Text(f) => Refusal::Fault(f),
            TypeFault::Limit { .. } => unreachable!("limit"),
        },
    })
}

/// The refusal of the workflow `name` for `problems`, one at least: the sentence of the first,
/// at its place.
fn refused(name: &str, place: &dyn Fn(&str) -> SourceSpan, problems: &[DeclError]) -> Refusal {
    let name = [NAMESPACE, "::", name].concat();
    let mut error = declaration_refusal(&name, problems, None, SYNTAX).expect("problem");
    let first = &problems[0];
    if first.own_record(SYNTAX).is_none() {
        let message = first.message_in(SYNTAX);
        let mut rest = message.chars();
        let initial = rest.next().map(|c| c.to_uppercase().to_string());
        let end = if message.ends_with('.') { "" } else { "." };
        error.headline = [&*initial.unwrap_or_default(), rest.as_str(), end].concat();
        error.detail = None;
    }
    Refusal::Record {
        error: Box::new(error),
        at: place(&first.path),
    }
}

/// `(workflow, path) -> place`: the innermost part of `w` that `path`, the path of a problem of
/// its declaration, leads to. Its name stands for a part that the text does not write.
fn place(w: &Workflow, path: &str) -> SourceSpan {
    let mut keys = path.split('/').skip(1);
    let mut next = || keys.next().unwrap_or_default();
    let index = |key: &str| key.parse::<usize>().ok();
    let first = next();
    let i = index(first).map_or_else(|| index(next()), Some);
    match first {
        "steps" => {
            let Some(s) = i.and_then(|i| w.steps().get(i)) else {
                return w.name().span();
            };
            match (next(), s.kind()) {
                ("name", StatementKind::Binding { name, .. }) => name.span(),
                ("value", StatementKind::Binding { value, .. } | StatementKind::Value(value)) => {
                    Part::of(value).at(&keys.collect::<Vec<_>>())
                }
                _ => s.span(),
            }
        }
        "return_type" => w.result().span,
        _ => match i.and_then(|i| w.parameters().get(i)) {
            Some(p) => match (next(), p.default()) {
                ("type", _) => p.ty().span,
                ("default" | "host_default" | "decided_default", Some(default)) => {
                    Part::of(default).at(&keys.collect::<Vec<_>>())
                }
                _ => p.name().span(),
            },
            None => w.name().span(),
        },
    }
}

/// A part of a step, as the core counts the parts of its value.
#[derive(Clone)]
enum Part<'w> {
    Value(&'w Value),
    /// The call after the first `|>` of a pipeline of these calls, with the value before it.
    Piped(&'w Value, &'w [Call]),
    Expression(&'w ParsedExpr),
    /// The rest of an `if` after `else`, `[condition, value, ...]`.
    Otherwise(&'w [ParsedExpr]),
}

impl<'w> Part<'w> {
    fn of(value: &'w Value) -> Part<'w> {
        match value.kind() {
            ValueKind::Pipeline { input, calls, .. } => Part::Piped(input, calls),
            ValueKind::Expression(e) => Part::Expression(e),
            _ => Part::Value(value),
        }
    }

    fn span(&self) -> SourceSpan {
        match self {
            Part::Value(v) => v.span(),
            Part::Piped(input, calls) => calls.last().map_or(input.span(), Call::span),
            Part::Expression(e) => e.span(),
            Part::Otherwise(items) => SourceSpan {
                start: items.first().map_or(0, |e| e.span().start),
                end: items.last().map_or(0, |e| e.span().end),
            },
        }
    }

    /// The place of the part that `keys` lead to from this one, or of the last one on the way.
    fn at(self, keys: &[&str]) -> SourceSpan {
        let number = |key: &str| key.parse::<usize>().ok();
        let (inner, rest) = match *keys {
            ["callee", ..] => return self.call().map_or(self.span(), |c| c.name().span()),
            ["value" | "constant" | "items" | "outputs", ref rest @ ..] => return self.at(rest),
            ["commands", k, ref rest @ ..] => (number(k).and_then(|k| self.command(k)), rest),
            // An item of the list that is the second argument of `program()`.
            ["args", k, "path" | "text", ..] => {
                let list = self.named("args").or_else(|| self.item(1));
                (list.and_then(|list| list.item(number(k)?)), &[][..])
            }
            // The core sorts the variables by their names.
            [key @ ("env" | "pass_env"), k, ref rest @ ..] => {
                let part = self.named(key);
                let variable = part.and_then(|p| p.variable(number(k)?));
                match (variable, rest) {
                    (Some((_, value)), ["value", rest @ ..]) => (Some(value), rest),
                    (Some((name, _)), _) => return name,
                    (None, _) => return self.span(),
                }
            }
            ["args", k, ref rest @ ..] => (number(k).and_then(|k| self.item(k)), rest),
            [key, ref rest @ ..] => match number(key) {
                Some(k) => (self.item(k), rest),
                None => (self.named(key), rest),
            },
            [] => (None, keys),
        };
        match inner {
            Some(inner) => inner.at(rest),
            None => self.span(),
        }
    }

    /// The place of the name of the variable `k` of `env` or `pass_env`, in the order of the
    /// bytes of the names, and its value.
    fn variable(self, k: usize) -> Option<(SourceSpan, Part<'w>)> {
        let of_text = |e: &'w ParsedExpr| match e.kind() {
            ParsedExprKind::String(name) => Some((&**name, e.span(), Part::Expression(e))),
            _ => None,
        };
        let of_item = |v: &'w Value| match v.kind() {
            ValueKind::Expression(e) => of_text(e),
            _ => None,
        };
        let mut all: Vec<_> = match self {
            Part::Expression(e) => match e.kind() {
                ParsedExprKind::Array(items) => items.iter().filter_map(of_text).collect(),
                _ => of_text(e).into_iter().collect(),
            },
            Part::Value(v) => match v.kind() {
                ValueKind::Record(entries) => (entries.iter())
                    .filter_map(|e| {
                        let name = e.name()?;
                        Some((name.name(), name.span(), Part::of(e.value())))
                    })
                    .collect(),
                ValueKind::List(items) => items.iter().filter_map(of_item).collect(),
                _ => return None,
            },
            _ => return None,
        };
        all.sort_by_key(|(name, ..)| *name);
        (k < all.len())
            .then(|| all.swap_remove(k))
            .map(|(_, at, v)| (at, v))
    }

    /// The program `k` of a step, whose first one can stand before the first `|>`.
    fn command(&self, k: usize) -> Option<Part<'w>> {
        let Part::Piped(input, calls) = self else {
            return self.call().filter(|_| k == 0).map(|_| self.clone());
        };
        let before = match input.kind() {
            ValueKind::Call(c) if c.name().name() == "program" => 1,
            _ => 0,
        };
        match (k + 1).checked_sub(before)? {
            0 => Some(Part::of(input)),
            n => Some(Part::Piped(input, calls.get(..n)?)),
        }
    }

    fn call(&self) -> Option<&'w Call> {
        match self {
            Part::Value(v) => match v.kind() {
                ValueKind::Call(c) => Some(c),
                _ => None,
            },
            Part::Piped(_, calls) => calls.last(),
            _ => None,
        }
    }

    /// The argument `k` of a call, or the item `k` of a list. The value before `|>` is the
    /// last argument of `program()` and the first one of another function ([`Walk::call()`]).
    fn item(&self, k: usize) -> Option<Part<'w>> {
        if let Part::Piped(input, calls) = self {
            let (last, before) = calls.split_last()?;
            let written = last.arguments();
            let (piped, k) = match last.name().name() {
                "program" => (k == written.len(), k),
                _ => (k == 0, k.wrapping_sub(1)),
            };
            return match (piped, before) {
                (true, []) => Some(Part::of(input)),
                (true, before) => Some(Part::Piped(input, before)),
                (false, _) => written.get(k).map(|a| Part::of(a.value())),
            };
        }
        match self {
            Part::Value(v) => match v.kind() {
                ValueKind::Call(c) => c.arguments().get(k).map(|a| Part::of(a.value())),
                ValueKind::List(items) => items.get(k).map(Part::of),
                ValueKind::Record(entries) => entries.get(k).map(|e| Part::of(e.value())),
                _ => None,
            },
            Part::Expression(e) => match e.kind() {
                ParsedExprKind::Array(items) => items.get(k).map(Part::Expression),
                _ => None,
            },
            _ => None,
        }
    }

    /// The part `key` of an `if`, or the argument of this name of a call, whose first one is
    /// its program or its file, and whose result can be its standard output.
    fn named(&self, key: &str) -> Option<Part<'w>> {
        if let Some(c) = self.call() {
            let given = |key: &str| {
                let of = |a: &&Argument| a.name().is_some_and(|n| n.name() == key);
                c.arguments().iter().find(of).map(|a| Part::of(a.value()))
            };
            return given(key).or_else(|| match (key, self) {
                ("name" | "program", _) => c.arguments().first().map(|a| Part::of(a.value())),
                ("result", _) => given("stdout"),
                ("stdin", Part::Piped(input, _)) => Some(Part::of(input)),
                _ => None,
            });
        }
        let items: &[ParsedExpr] = match self {
            Part::Otherwise(items) => items,
            Part::Expression(e) => match e.kind() {
                ParsedExprKind::Call {
                    op: Operator::If,
                    args,
                } => args,
                _ => return None,
            },
            _ => return None,
        };
        match (key, items) {
            ("condition", [e, ..]) | ("then", [_, e, ..]) => Some(Part::Expression(e)),
            ("otherwise", [_, _, e]) => Some(Part::Expression(e)),
            ("otherwise", [_, _, rest @ ..]) if !rest.is_empty() => Some(Part::Otherwise(rest)),
            _ => None,
        }
    }
}

/// A constant of a body, whose value stands in a [`Held`].
pub(crate) type Constant<'a> = ConstantSpec<LiteralRef<'a>>;

type Read<'a> = Result<Form<Constant<'a>>, Refusal>;

/// The values of the constants of a body, each at one place while the core reads the body.
#[derive(Default)]
pub(crate) struct Held(OnceCell<(Literal, Box<Held>)>);

impl Held {
    fn keep(&self, value: Literal) -> &Literal {
        let mut at = self;
        while let Some((_, next)) = at.0.get() {
            at = next;
        }
        &at.0.get_or_init(|| (value, Box::default())).0
    }
}

/// `(workflow, text, session, held) -> body`: the steps of `w`, a statement of `text`, or the
/// refusal of an expression that no function of r8 reads. A last step without a name has the
/// name `result`.
pub(crate) fn body<'a>(
    w: &Workflow,
    text: &'a str,
    session: &'a Session,
    held: &'a Held,
) -> Result<Body<Constant<'a>>, Refusal> {
    let of_step = |s: &Statement| match s.kind() {
        StatementKind::Binding { name, .. } => Some(name.name().to_string()),
        _ => None,
    };
    let mut names: Vec<Option<String>> = w.steps().iter().map(of_step).collect();
    let mut own: Vec<String> = w
        .parameters()
        .iter()
        .map(|p| p.name().name().into())
        .collect();
    own.extend(names.iter().flatten().cloned());
    if let Some(last @ None) = names.last_mut()
        && !own.iter().any(|n| n == "result")
    {
        *last = Some("result".into());
    }
    let mut lines = Vec::with_capacity(names.len());
    for (i, (s, name)) in w.steps().iter().zip(names).enumerate() {
        let (StatementKind::Binding { value, .. } | StatementKind::Value(value)) = s.kind() else {
            return Err(refuse::declaration("workflow", s.span()));
        };
        let walk = Walk {
            text,
            session,
            held,
            own: &own,
            line: i + 1,
            step: name.as_deref(),
        };
        let form = walk.value(value)?;
        let text = walk.written(value.span());
        lines.push(Line { name, form, text });
    }
    Ok(Body::new(lines))
}

/// The reader of one step.
struct Walk<'a, 'w> {
    text: &'a str,
    session: &'a Session,
    held: &'a Held,
    /// The names of the parameters and of the steps.
    own: &'w [String],
    /// The step's number, from 1, and its name.
    line: usize,
    step: Option<&'w str>,
}

impl<'a> Walk<'a, '_> {
    fn written(&self, at: SourceSpan) -> String {
        self.text[at.start as usize..at.end as usize].to_string()
    }

    /// The parameter `p` with its type and its default, a constant.
    fn parameter(&self, p: &Parameter) -> Result<ParamSpec<LiteralRef<'a>>, Refusal> {
        let ty = declared_type(p.ty(), self.session)?;
        let default = p.default().map(|v| self.default(v, &ty)).transpose()?;
        Ok(ParamSpec::Named {
            name: p.name().name().to_string(),
            value: ParamValue::Arg(Box::new(ArgSpec {
                others: Vec::new(),
                ty: Some(TypeSpec::Type(ty)),
                default,
                description: None,
                columns_of: None,
            })),
        })
    }

    /// The default `v` of a parameter of the type `ty`: `missing` is the null of an option,
    /// an integer for a double the double of its value, and a call of constants, such as
    /// `File("plot.R")`, the call, which the core reads for the type of a file or a folder.
    fn default(&self, v: &Value, ty: &FieldType) -> Result<DefaultSpec<LiteralRef<'a>>, Refusal> {
        let constant = |form: Form<Constant<'a>>| match form {
            Form::Constant(ConstantSpec::Value { value, .. })
            | Form::List(_, Some(ConstantSpec::Value { value, .. })) => Some(value),
            _ => None,
        };
        let value = match self.value(v)? {
            Form::Call { function, args, .. } if matches!(v.kind(), ValueKind::Call(_)) => {
                let args = args.into_iter().map(|a| (a.name, constant(a.form)));
                let args = args.collect();
                DefaultValue::Call { function, args }
            }
            Form::Constant(ConstantSpec::Value { value, kinds, .. })
            | Form::List(_, Some(ConstantSpec::Value { value, kinds, .. })) => {
                match value.literal() {
                    Some(Literal::Null) if matches!(ty, FieldType::Option { .. }) => {
                        DefaultValue::Null
                    }
                    Some(l) if takes_doubles(ty) => {
                        let mut l = l.clone();
                        to_doubles(&mut l);
                        let value = LiteralRef::new(self.held.keep(l));
                        let kinds = kinds.iter().map(|k| match k {
                            ConstantKind::Integer => ConstantKind::Double,
                            k => *k,
                        });
                        let kinds = kinds.collect();
                        DefaultValue::Constant { value, kinds }
                    }
                    _ => DefaultValue::Constant { value, kinds },
                }
            }
            _ => DefaultValue::Expression,
        };
        Ok(DefaultSpec {
            text: self.written(v.span()),
            symbol: None,
            calls_arg: false,
            is_type: false,
            value,
        })
    }

    fn value(&self, v: &Value) -> Read<'a> {
        Ok(match v.kind() {
            ValueKind::Expression(e) => self.expression(e)?,
            ValueKind::Call(c) => match condition_of_rule(v).and_then(Value::expression) {
                Some(e) => Form::Constant(ConstantSpec::Rule(self.logic(e)?.map(tables::rule))),
                None => self.call(c, None)?,
            },
            ValueKind::List(items) => {
                let items = items.iter().map(|v| self.given(None, v));
                self.list(items.collect::<Result<_, _>>()?)
            }
            ValueKind::Record(entries) => {
                let entry = |e: &rtemis_r8_lang::Entry| {
                    self.given(e.name().map(|n| n.name().to_string()), e.value())
                };
                let entries = entries.iter().map(entry);
                Form::List(entries.collect::<Result<_, _>>()?, None)
            }
            ValueKind::Nothing => Form::Constant(ConstantSpec::Null),
            ValueKind::Variant { of, name } => {
                return Err(refuse::variant_alone(of, name, v.span()));
            }
            ValueKind::Pipeline { input, calls, .. } => {
                let mut form = self.value(input)?;
                let mut at = input.span();
                for c in calls {
                    let before = GivenArgument {
                        name: None,
                        form,
                        text: self.written(at),
                    };
                    form = self.call(c, Some(before))?;
                    at.end = c.span().end;
                }
                form
            }
            _ => return Err(refuse::declaration("namespace", v.span())),
        })
    }

    fn given(
        &self,
        name: Option<String>,
        v: &Value,
    ) -> Result<GivenArgument<Constant<'a>>, Refusal> {
        Ok(GivenArgument {
            name,
            form: self.value(v)?,
            text: self.written(v.span()),
        })
    }

    /// The call `c`, which takes `piped`, the value before `|>`: `program()` as its `stdin`,
    /// after the arguments that the call writes, and another function as its first argument.
    fn call(&self, c: &Call, piped: Option<GivenArgument<Constant<'a>>>) -> Read<'a> {
        let found = self.callee(c);
        let of = |a: &Argument| self.given(a.name().map(|n| n.name().to_string()), a.value());
        let is_of_r8 = |q: &QualifiedName| q.namespace.as_str() == "R8";
        let mut args: Vec<_> = match &found {
            Found::Function(q) | Found::Generic { trait_name: q, .. } if is_of_r8(q) => {
                self.arguments_of_table(c.name().name(), c.arguments(), piped.is_some())?
            }
            _ => c.arguments().iter().map(of).collect::<Result<_, _>>()?,
        };
        if let Some(mut piped) = piped {
            if found == Found::Program {
                piped.name = Some("stdin".to_string());
                args.push(piped);
            } else {
                args.insert(0, piped);
            }
        }
        let name = c.name().name();
        Ok(Form::Call {
            function: match c.namespace() {
                Some(ns) => [ns.name(), "::", name].concat(),
                None => name.to_string(),
            },
            found,
            args,
        })
    }

    /// What the name of the call `c` names. `R8::` before a function of r8 changes nothing.
    fn callee(&self, c: &Call) -> Found {
        let name = c.name().name();
        let ns = c.namespace().map(|n| n.name()).filter(|n| *n != "R8");
        if let Some(ns) = ns {
            let name = QualifiedName::parse(&[ns, "::", name].concat());
            return name.map_or(Found::Nothing, Found::Function);
        }
        match name {
            "program" => Found::Program,
            OUTPUT_FILE => Found::OutputFile,
            OUTPUT_DIRECTORY => Found::OutputDirectory,
            "question" => Found::Question,
            "system" => Found::System,
            _ if FUNCTIONS.contains(&name) => tables::found(name, self.session),
            _ => match self.session.get(name) {
                Some(crate::Value::Workflow(_)) => {
                    let name = QualifiedName::parse(&[NAMESPACE, "::", name].concat());
                    name.map_or(Found::Object, Found::Workflow)
                }
                Some(_) => Found::Object,
                None => Found::Nothing,
            },
        }
    }

    fn expression(&self, e: &ParsedExpr) -> Read<'a> {
        use ParsedExprKind as K;
        Ok(match e.kind() {
            K::Path(names) => {
                let names: Vec<&str> = names.iter().map(|(n, _)| &**n).collect();
                self.path(names[0], &names[1..])
            }
            // The mark is a part of the name, so that no parameter of the name is read.
            K::SessionValue(names) => {
                let name = ["@", &*names[0].0].concat();
                Form::Name(name, Found::SessionValue)
            }
            K::Array(items) => {
                let item = |e: &ParsedExpr| {
                    Ok(GivenArgument {
                        name: None,
                        form: self.expression(e)?,
                        text: self.written(e.span()),
                    })
                };
                self.list(items.iter().map(item).collect::<Result<_, Refusal>>()?)
            }
            K::Closure { .. } | K::Element(_) => Form::Other(OtherForm::Function),
            K::SkipMissing(operands) => self.expression(&operands[0])?,
            K::Item { .. } => Form::Other(OtherForm::Index),
            K::Call {
                op: Operator::If,
                args,
            } => self.branches(args)?,
            K::Call { op, .. } => {
                use rtemis_r8_parser::Form as Written;
                let forms = [Written::Infix, Written::Function, Written::Prefix];
                let name = forms.into_iter().find_map(|f| r8_spelling(*op, f));
                Form::Other(OtherForm::Operator(name.unwrap_or_default().to_string()))
            }
            K::Missing | K::Bool(_) | K::Integer(_) | K::Double(_) | K::String(_) => {
                match self.logic(e)?.ok().as_ref().and_then(literal) {
                    Some(value) => Form::Constant(self.constant(value, true)),
                    None => Form::Constant(ConstantSpec::Null),
                }
            }
        })
    }

    /// The name `name`, or the field `fields` of it.
    fn path(&self, name: &str, fields: &[&str]) -> Form<Constant<'a>> {
        let found = match self.session.get(name) {
            _ if self.own.iter().any(|n| n == name) => Found::Nothing,
            Some(_) => Found::SessionValue,
            None if FUNCTIONS.contains(&name) => Found::Plain(Vec::new()),
            None => Found::Nothing,
        };
        let of = Form::Name(name.to_string(), found);
        let member = |of, field: &&str| Form::Member(Box::new(of), field.to_string());
        fields.iter().fold(of, member)
    }

    /// `if a { x } else if b { y } else { z }`, given as `a, x, b, y, z`.
    fn branches(&self, args: &[ParsedExpr]) -> Read<'a> {
        match args {
            [condition, then, rest @ ..] => Ok(Form::If {
                condition: self.logic(condition)?,
                then: Box::new(self.expression(then)?),
                otherwise: match rest {
                    [] => None,
                    rest => Some(Box::new(self.branches(rest)?)),
                },
            }),
            [value, ..] => self.expression(value),
            [] => Ok(Form::Other(OtherForm::EmptyArgument)),
        }
    }

    /// The list of `items`, and the whole of it where each is one constant.
    fn list(&self, items: Vec<GivenArgument<Constant<'a>>>) -> Form<Constant<'a>> {
        let one = |a: &GivenArgument<Constant<'a>>| match &a.form {
            Form::Constant(ConstantSpec::Value { value, .. }) => value.literal().cloned(),
            _ => None,
        };
        let values: Option<Vec<Literal>> = items.iter().map(one).collect();
        let whole = values.map(|v| self.constant(Literal::List(v.into()), false));
        Form::List(items, whole)
    }

    fn constant(&self, value: Literal, one: bool) -> Constant<'a> {
        let value = self.held.keep(value);
        let items = match value {
            Literal::List(items) => &**items,
            value => std::slice::from_ref(value),
        };
        let received = match one {
            true => Received::of(match value {
                Literal::Character(_) => Object::Text,
                Literal::Logical(_) => Object::Logical,
                Literal::Null => Object::Null,
                _ => Object::Number,
            }),
            false => Received::elements(Object::List, items.len() as u64),
        };
        ConstantSpec::Value {
            value: LiteralRef::new(value),
            kinds: items.iter().filter_map(kind).collect(),
            one,
            of: None,
            received,
        }
    }

    /// The expression `e`, whose names the core reads, or the problem of a value of the
    /// session in it.
    fn logic(&self, e: &ParsedExpr) -> Result<Result<Logic, DeclError>, Refusal> {
        if let Some(ParsedExprKind::SessionValue(names)) = e.session_value().map(ParsedExpr::kind) {
            return Ok(Err(session_value_read(self.line, self.step, &names[0].0)));
        }
        self.session.logic(e, ExprPlace::Rule).map(Ok)
    }
}

fn kind(value: &Literal) -> Option<ConstantKind> {
    match value {
        Literal::Logical(_) => Some(ConstantKind::Logical),
        Literal::Integer(_) => Some(ConstantKind::Integer),
        Literal::Double(_) => Some(ConstantKind::Double),
        Literal::Character(_) => Some(ConstantKind::Character),
        _ => None,
    }
}

#[cfg(test)]
mod tests;

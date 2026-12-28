//! The body of a statement `workflow` as the core reads the body of every host
//! ([`rtemis_r8::ir::build::Body`]): each step as a line, what each name of it names, and its
//! constants.
//!
//! Nothing of the body runs here. The core decides which calls a step can make, and what a
//! step can read. A step reads the workflow's parameters and its earlier steps alone, so that
//! a workflow gives the same result in every session.

use std::cell::OnceCell;

use rtemis_r8::diagnostic::{Object, Received};
use rtemis_r8::ir::build::{
    Body, ConstantKind, ConstantSpec, Form, Found, GivenArgument, Line, OtherForm,
    session_value_read,
};
use rtemis_r8::ir::{DeclError, Literal, LiteralRef, Logic, Operator, RuleDef};
use rtemis_r8::name::QualifiedName;
use rtemis_r8::rules::ExprPlace;
use rtemis_r8_lang::{
    Argument, Call, SourceSpan, Statement, StatementKind, Value, ValueKind, Workflow,
};
use rtemis_r8_parser::{ParsedExpr, ParsedExprKind, r8_spelling};

use crate::call::FUNCTIONS;
use crate::refusal::{self as refuse, Refusal};
use crate::session::Session;
use crate::value::literal;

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
    let mut own: Vec<String> = w.parameters().iter().map(|p| p.name().name().into()).collect();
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

    fn value(&self, v: &Value) -> Read<'a> {
        Ok(match v.kind() {
            ValueKind::Expression(e) => self.expression(e)?,
            ValueKind::Rule(e) => Form::Constant(ConstantSpec::Rule(self.logic(e)?.map(|l| {
                RuleDef {
                    id: None,
                    invariant: l,
                    when: None,
                    description: None,
                    inherited_from: None,
                }
            }))),
            ValueKind::Call(c) => self.call(c, None)?,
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

    fn given(&self, name: Option<String>, v: &Value) -> Result<GivenArgument<Constant<'a>>, Refusal> {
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
        let mut args: Vec<_> = c.arguments().iter().map(of).collect::<Result<_, _>>()?;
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
            "output_file" => Found::OutputFile,
            "output_directory" => Found::OutputDirectory,
            "question" => Found::Question,
            "system" => Found::System,
            _ if FUNCTIONS.contains(&name) => Found::HostFunction,
            _ if self.session.get(name).is_some() => Found::Object,
            _ => Found::Nothing,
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
        if let Some(ParsedExprKind::SessionValue(names)) =
            e.session_value().map(ParsedExpr::kind)
        {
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

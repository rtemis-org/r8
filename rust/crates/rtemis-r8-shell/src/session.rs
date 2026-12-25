//! The session: the values that names hold, and the run of a text.

use std::sync::Arc;

use rtemis_r8::compiled::Snapshot;
use rtemis_r8::diagnostic::Diagnostic;
use rtemis_r8::ir::{Logic, RuleDef};
use rtemis_r8::problem::{R8Syntax, Syntax};
use rtemis_r8::registry::Registry;
use rtemis_r8::rules::{ExprPlace, SessionValue, SessionValues, from_parsed};
use rtemis_r8_lang::{ParsedExpr, SourceSpan, Statement, StatementKind, ValueKind, parse};
use rtemis_r8_parser::ParsedExprKind;

use crate::output::{Bound, Sink};
use crate::refusal::{self as refuse, Refusal};
use crate::value::{Value, is_scalar};

/// The syntax in which the shell words its messages.
pub(crate) const SYNTAX: &dyn Syntax = &R8Syntax;

/// The error that ends the run of a text.
#[derive(Debug, Clone, PartialEq)]
pub struct Failure {
    /// The record of the error.
    pub error: Diagnostic,
    /// The part of the text that failed.
    pub at: SourceSpan,
}

/// The names of a session and the values that they hold, in the order in which
/// the names were first bound.
#[derive(Debug, Clone)]
pub struct Session {
    bindings: Vec<(Box<str>, Value)>,
    /// The declarations, of R8's functions among them.
    pub(crate) declarations: Arc<Snapshot>,
}

impl Default for Session {
    fn default() -> Session {
        Session::new()
    }
}

impl Session {
    /// A session that holds no value.
    pub fn new() -> Session {
        Session {
            bindings: Vec::new(),
            declarations: Registry::new().snapshot(),
        }
    }

    /// The value that `name` holds. A name in a statement and `@name` in an
    /// expression both read it here.
    pub fn get(&self, name: &str) -> Option<&Value> {
        let held = self.bindings.iter().find(|(n, _)| **n == *name);
        held.map(|(_, v)| v)
    }

    /// The names, in the order in which each was first bound.
    pub fn names(&self) -> impl Iterator<Item = &str> {
        self.bindings.iter().map(|(n, _)| &**n)
    }

    /// Runs the statements of `text` in order, and gives `sink` their values
    /// and messages. The text is read whole before its first statement runs,
    /// so a text with a syntax error runs none. A statement that fails binds no
    /// name and ends the run; the statements before it stay as they ran.
    pub fn run(&mut self, text: &str, sink: &mut dyn Sink) -> Result<(), Box<Failure>> {
        let script = parse(text).map_err(|e| {
            Box::new(Failure {
                error: e.record(text, SYNTAX),
                at: e.span(),
            })
        })?;
        for s in script.statements() {
            let ran = self.statement(s, text, sink);
            ran.map_err(|r| Box::new(r.failure(text)))?;
        }
        Ok(())
    }

    fn statement(&mut self, s: &Statement, text: &str, sink: &mut dyn Sink) -> Result<(), Refusal> {
        match s.kind() {
            StatementKind::Value(v) => sink.value(&self.value(v, text)?),
            StatementKind::Binding { name, value } => {
                let value = self.value(value, text)?;
                let bound = Bound {
                    name: name.name(),
                    value: &value,
                    replaces: self.get(name.name()).is_some(),
                };
                sink.message(&Diagnostic::message(&bound, SYNTAX));
                self.bind(name.name(), value);
            }
            _ => return Err(refuse::namespace(s.span())),
        }
        Ok(())
    }

    fn bind(&mut self, name: &str, value: Value) {
        match self.bindings.iter_mut().find(|(n, _)| **n == *name) {
            Some((_, held)) => *held = value,
            None => self.bindings.push((name.into(), value)),
        }
    }

    /// The value of `v`, a part of `text` that stands alone, after `=`, or as
    /// an argument that takes a value.
    pub(crate) fn value(&self, v: &rtemis_r8_lang::Value, text: &str) -> Result<Value, Refusal> {
        match v.kind() {
            ValueKind::Expression(e) => self.expression(e),
            ValueKind::Rule(e) => Ok(Value::Rule(Box::new(RuleDef {
                id: None,
                invariant: from_parsed(e, ExprPlace::Rule, self)?,
                when: None,
                description: None,
                inherited_from: None,
            }))),
            ValueKind::List(items) => {
                let item = |v: &rtemis_r8_lang::Value| match self.value(v, text)? {
                    Value::Constant(l) if is_scalar(&l) => Ok(l),
                    _ => Err(refuse::not_an_item(v.span())),
                };
                let items = items.iter().map(item).collect::<Result<_, _>>()?;
                Ok(Value::Constant(Logic::Array(items)))
            }
            ValueKind::Call(c) => self.call(c, None, text),
            ValueKind::Pipeline { input, calls } => {
                let mut value = (self.value(input, text)?, input.span());
                for c in calls {
                    value = (self.call(c, Some(value), text)?, c.span());
                }
                Ok(value.0)
            }
            ValueKind::Record(_) => Err(refuse::record_alone(v.span())),
            ValueKind::Nothing => Err(refuse::nothing_alone(v.span())),
            _ => Err(refuse::namespace(v.span())),
        }
    }

    /// The value of the expression `e`: that of the name `labs` or `@labs`, or
    /// a constant.
    fn expression(&self, e: &ParsedExpr) -> Result<Value, Refusal> {
        if let ParsedExprKind::Path(names) | ParsedExprKind::SessionValue(names) = e.kind()
            && let [(name, _)] = &**names
        {
            let held = self.get(name).cloned();
            return held.ok_or_else(|| refuse::unknown_name(name, e.span(), self.names()));
        }
        // No value that a session holds has members.
        if let ParsedExprKind::Path(names) = e.kind() {
            let names: Vec<&str> = names.iter().map(|(n, _)| &**n).collect();
            return Err(refuse::unknown_name(
                &names.join("."),
                e.span(),
                self.names(),
            ));
        }
        match from_parsed(e, ExprPlace::Calculation, self)? {
            l if is_scalar(&l) => Ok(Value::Constant(l)),
            _ => Err(refuse::calculation(e.span())),
        }
    }
}

impl SessionValues for Session {
    fn value(&self, path: &[&str]) -> Option<SessionValue> {
        match path {
            [name] => self.get(name).map(Value::in_expression),
            _ => None,
        }
    }

    fn names(&self) -> Vec<&str> {
        Session::names(self).collect()
    }
}

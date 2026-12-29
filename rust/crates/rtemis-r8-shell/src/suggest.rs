//! The suggestions of the core that a session can run: a call in the user's own
//! words, which r8's text writes and the shell has the functions of.

use rtemis_r8::diagnostic::Diagnostic;
use rtemis_r8::diagnostic::call::{CallExpr, source};
use rtemis_r8::ir::{Logic, ParamDef};
use rtemis_r8::rules::{ExprPlace, from_parsed};
use rtemis_r8_lang::{Call, StatementKind, Value as Written, ValueKind, parse};
use rtemis_r8_parser::ParsedExprKind;

use crate::call::{FUNCTIONS, Takes, first_position, is_required};
use crate::files;
use crate::select::each_of;
use crate::session::{SYNTAX, Session};
use crate::value::Value;

/// The arguments of a call by the parameters of a function.
pub(crate) struct Placed<'a> {
    pub given: Vec<(&'a ParamDef, &'a Written)>,
    /// Whether the call gives an argument that the function lacks.
    pub has_other: bool,
    /// Whether the call gives each argument that the function needs.
    pub is_complete: bool,
}

impl Session {
    /// Writes the calls that `error` suggests with the texts that the user gave,
    /// `written` by the parameter's name, and leaves out each suggestion whose
    /// call does not run here: one that r8's parser refuses, one of a function
    /// that the shell lacks, and one that reads a name which the session does not
    /// hold. A call of a value that has no text, such as that of a pipeline, is
    /// the step alone: `drop(columns = crp)`.
    pub(crate) fn keep_runnable(
        &self,
        error: &mut Diagnostic,
        written: &dyn Fn(&str) -> Option<String>,
    ) {
        error.suggestions.retain_mut(|s| {
            let Some(call) = s.call.take() else {
                return true;
            };
            let mut call = call.with_arguments(&|n| written(n).map(|t| source(&t)));
            if let CallExpr::Call { arguments, .. } = &mut call {
                arguments
                    .retain(|(k, v)| k != "x" || !matches!(v, CallExpr::Reference(n) if n == "x"));
            }
            let piped =
                matches!(&call, CallExpr::Call { arguments, .. } if arguments.iter().all(|(k, _)| k != "x"));
            let text = SYNTAX.call(&call);
            let runs = self.runs(&text) || piped && self.runs_after(&text);
            s.call = Some(call);
            runs
        });
    }

    /// Whether the statement `text` runs as far as its names tell.
    pub(crate) fn runs(&self, text: &str) -> bool {
        let Ok(script) = parse(text) else {
            return false;
        };
        script.statements().iter().all(|s| match s.kind() {
            StatementKind::Value(v) | StatementKind::Binding { value: v, .. } => self.reads(v),
            _ => false,
        })
    }

    /// Whether the call `text` runs after `|>`, as far as its names tell.
    pub(crate) fn runs_after(&self, text: &str) -> bool {
        parse(text).is_ok_and(|script| match script.statements() {
            [s] => {
                matches!(s.kind(), StatementKind::Value(v) if matches!(v.kind(), ValueKind::Call(c) if self.fits(c, true)))
            }
            _ => false,
        })
    }

    /// Whether the function of `c` is one of the shell that takes the arguments
    /// of `c` and needs no other, the first from a pipeline where `piped`.
    fn fits(&self, c: &Call, piped: bool) -> bool {
        let placed = self.placed(c, c.name().name(), piped);
        placed.is_some_and(|p| !p.has_other && self.is_enough(&p))
    }

    /// Whether a function that takes the arguments `placed` needs no other, and
    /// each is written as its parameter takes it.
    pub(crate) fn is_enough(&self, placed: &Placed) -> bool {
        let is_column = |p: &ParamDef, v: &Written| match v.kind() {
            ValueKind::Expression(e) => match e.kind() {
                ParsedExprKind::Path(names) => names.len() == 1,
                ParsedExprKind::String(_) => true,
                ParsedExprKind::SessionValue(_) => self.reads(v),
                _ => p.ty().is_none() && each_of(v).is_some() && self.reads(v),
            },
            _ => false,
        };
        let takes = |p: &ParamDef, v: &Written| match (Takes::of(p), v.kind()) {
            (Takes::Entries | Takes::Texts | Takes::Facts | Takes::Marks | Takes::Types, kind) => {
                matches!(kind, ValueKind::Record(_))
            }
            (Takes::Strings, ValueKind::Expression(e)) => matches!(
                e.kind(),
                ParsedExprKind::SessionValue(_) | ParsedExprKind::String(_)
            ),
            (Takes::Strings, kind) => matches!(kind, ValueKind::List(_)),
            (Takes::Condition, _) => true,
            (Takes::Column { many: true }, ValueKind::List(items)) => {
                items.iter().all(|v| is_column(p, v))
            }
            (Takes::Column { .. }, _) => is_column(p, v),
            (Takes::Constant, _) if files::is_path(p.name()) => self.is_string(v),
            _ => self.is_held(v),
        };
        placed.is_complete
            && placed.given.iter().all(|(p, v)| match Takes::of(p) {
                // A type is no value that the session holds.
                Takes::Column { .. } | Takes::Types => takes(p, v),
                _ => self.reads(v) && takes(p, v),
            })
    }

    /// Whether `function` can take the file that `c` gives: a path, where `read()`, one
    /// letter from `head()`, takes no table from a pipeline or a name; and one of its
    /// kind, a `.r8d` file for `read()` and `write()` alone.
    pub(crate) fn takes_file(&self, c: &Call, function: &str, piped: bool) -> bool {
        let is_reader = function.starts_with("read");
        let placed = self.placed(c, function, piped);
        !(is_reader && piped)
            && placed.is_none_or(|p| {
                let mut files = p.given.iter().filter(|(p, _)| p.name() == "file");
                files.all(|(_, v)| match v.kind() {
                    ValueKind::Expression(e) if let ParsedExprKind::String(s) = e.kind() => {
                        let is_r8d = s.to_ascii_lowercase().ends_with(".r8d");
                        match function {
                            "write" => is_r8d || crate::files::is_page(s),
                            _ => is_r8d == (function == "read"),
                        }
                    }
                    _ => !self.is_held(v) || self.is_path(v),
                })
            })
    }

    /// Whether `v` can be the path of a file: no name, or one of a string or of a file.
    fn is_path(&self, v: &Written) -> bool {
        match v.kind() {
            ValueKind::Expression(e) => match e.kind() {
                ParsedExprKind::Path(names) => matches!(
                    &**names,
                    [(name, _)] if matches!(
                        self.get(name),
                        Some(Value::Constant(Logic::String(_)) | Value::File(_))
                    )
                ),
                _ => true,
            },
            _ => true,
        }
    }

    /// Whether `v` is a string or the name of one, or names a value by its mark.
    pub(crate) fn is_string(&self, v: &Written) -> bool {
        let ValueKind::Expression(e) = v.kind() else {
            return false;
        };
        match e.kind() {
            ParsedExprKind::Path(_) => self.is_path(v),
            kind => matches!(
                kind,
                ParsedExprKind::String(_) | ParsedExprKind::SessionValue(_)
            ),
        }
    }

    /// The arguments of `c` as those of r8's function `function`.
    pub(crate) fn placed<'a>(
        &'a self,
        c: &'a Call,
        function: &str,
        piped: bool,
    ) -> Option<Placed<'a>> {
        if !FUNCTIONS.contains(&function) {
            return None;
        }
        let (params, positional, _) = self.declaration(function)?;
        let mut by_position = params[..positional.unwrap_or(params.len())].iter();
        let first = first_position(params, piped);
        by_position.by_ref().take(first).for_each(drop);
        let (mut given, mut has_other) = (Vec::new(), false);
        for a in c.arguments() {
            let p = match a.name() {
                None => by_position.next(),
                Some(n) => params.iter().find(|p| p.name() == n.name()),
            };
            match p {
                Some(p) => given.push((p, a.value())),
                None => has_other = true,
            }
        }
        let is_given = |p: &ParamDef| given.iter().any(|(q, _)| q.name() == p.name());
        let mut needed = params.iter().skip(usize::from(piped));
        let is_complete = needed.all(|p| !is_required(p) || is_given(p));
        Some(Placed {
            given,
            has_other,
            is_complete,
        })
    }

    /// Whether `v` is no name, or one of a value of the session.
    fn is_held(&self, v: &Written) -> bool {
        match v.kind() {
            ValueKind::Expression(e) => match e.kind() {
                ParsedExprKind::Path(names) => {
                    matches!(&**names, [(name, _)] if self.get(name).is_some())
                }
                _ => true,
            },
            _ => true,
        }
    }

    /// Whether the shell has each function of `v`, with the arguments that it
    /// needs, and the session each of its names.
    fn reads(&self, v: &Written) -> bool {
        let expression = |e| from_parsed(e, ExprPlace::Calculation, self).is_ok();
        match v.kind() {
            ValueKind::Expression(e) => expression(e),
            ValueKind::List(items) => items.iter().all(|v| self.reads(v) && self.is_held(v)),
            ValueKind::Record(entries) => entries.iter().all(|e| self.reads(e.value())),
            ValueKind::Call(c) => self.fits(c, false),
            ValueKind::Pipeline { input, calls, .. } => {
                v.expression().is_some_and(expression)
                    || self.reads(input) && calls.iter().all(|c| self.fits(c, true))
            }
            ValueKind::Nothing => true,
            _ => false,
        }
    }
}

#[cfg(test)]
mod tests {
    use rtemis_r8::diagnostic::call::{call, hole, reference};
    use rtemis_r8::diagnostic::{Kind, Severity, Suggestion};

    use super::*;
    use crate::Transcript;

    /// The suggestions that a session with `cutoff` keeps of `calls`, where the
    /// user wrote `labs` for `x` if `named`.
    fn kept(calls: Vec<CallExpr>, named: bool) -> Vec<String> {
        let mut session = Session::new();
        let ran = session.run("cutoff = 10\nlabs = 0", &mut Transcript::default());
        ran.expect("a binding");
        let mut error = Diagnostic::new("unknown_column", Kind::Argument, Severity::Error, "No.");
        error.suggestions = calls
            .into_iter()
            .map(|c| Suggestion::call(c, "does it"))
            .collect();
        error.suggestions.push(Suggestion::words("use `crp`"));
        session.keep_runnable(&mut error, &|n| {
            (named && n == "x").then(|| "labs".to_string())
        });
        error.suggestions.iter().map(|s| s.text(SYNTAX)).collect()
    }

    #[test]
    fn a_suggestion_that_runs_stays_in_the_user_s_words() {
        let drop = || {
            let columns = CallExpr::from(vec!["crp"]);
            call("R8::drop", &[("x", reference("x")), ("columns", columns)])
        };
        let val = |n| call("R8::val", &[("x", reference(n))]);
        assert_eq!(
            kept(vec![drop(), val("cutoff")], true),
            [
                "drop(labs, columns = crp) does it",
                "@cutoff does it",
                "use `crp`"
            ]
        );
        let types = CallExpr::record([("age", call("R8::double", &[]))]);
        let typed = call("R8::set", &[("x", reference("x")), ("types", types)]);
        assert_eq!(
            kept(vec![typed], true),
            ["set(labs, types = {age: double}) does it", "use `crp`"]
        );
        assert_eq!(
            kept(vec![drop()], false),
            ["drop(columns = crp) does it", "use `crp`"]
        );
    }

    /// A function that the shell lacks, also as an argument, a hole, and a name
    /// that the session does not hold.
    #[test]
    fn a_suggestion_that_does_not_run_is_left_out() {
        let x = || ("x", reference("x"));
        let raven = || call("R8::to_raven", &[x()]);
        let calls = vec![
            raven(),
            call("R8::set", &[("x", raven())]),
            call("R8::filter", &[x(), ("rule", hole("a rule"))]),
            call("R8::val", &[("x", reference("crpp"))]),
            call("R8::join", &[x(), ("y", reference("y"))]),
        ];
        assert_eq!(kept(calls, true), ["use `crp`"]);
    }
}

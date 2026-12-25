//! The suggestions of the core that a session can run: a call in the user's own
//! words, which r8's text writes and the shell has the functions of.

use rtemis_r8::diagnostic::Diagnostic;
use rtemis_r8::diagnostic::call::{CallExpr, source};
use rtemis_r8::rules::{ExprPlace, from_parsed};
use rtemis_r8_lang::{StatementKind, Value as Written, ValueKind, parse};
use rtemis_r8_parser::ParsedExprKind;

use crate::call::FUNCTIONS;
use crate::session::{SYNTAX, Session};

impl Session {
    /// Writes the calls that `error` suggests with the texts that the user gave,
    /// `written` by the parameter's name, and leaves out each suggestion whose
    /// call does not run here: one that r8's parser refuses, one of a function
    /// that the shell lacks, and one that reads a name which the session does not
    /// hold. A call of a value that has no text, such as that of a pipeline, is
    /// the step alone: `drop(columns = ["crp"])`.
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
            let runs = self.runs(&SYNTAX.call(&call));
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

    /// Whether the shell has each function of `v`, and the session each of its
    /// names.
    fn reads(&self, v: &Written) -> bool {
        let expression = |e| from_parsed(e, ExprPlace::Calculation, self).is_ok();
        // A name alone is a value of the session, but for a condition, whose
        // names are columns.
        let held = |a: &rtemis_r8_lang::Argument| match a.value().kind() {
            ValueKind::Expression(e) if a.name().is_none_or(|n| n.name() != "rule") => {
                match e.kind() {
                    ParsedExprKind::Path(names) => {
                        matches!(&**names, [(name, _)] if self.get(name).is_some())
                    }
                    _ => true,
                }
            }
            _ => true,
        };
        let call = |c: &rtemis_r8_lang::Call| {
            FUNCTIONS.contains(&c.name().name())
                && c.arguments()
                    .iter()
                    .all(|a| self.reads(a.value()) && held(a))
        };
        match v.kind() {
            ValueKind::Expression(e) | ValueKind::Rule(e) => expression(e),
            ValueKind::List(items) => items.iter().all(|v| self.reads(v)),
            ValueKind::Record(entries) => entries.iter().all(|e| self.reads(e.value())),
            ValueKind::Call(c) => call(c),
            ValueKind::Pipeline { input, calls } => self.reads(input) && calls.iter().all(call),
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
                "drop(labs, columns = [\"crp\"]) does it",
                "@cutoff does it",
                "use `crp`"
            ]
        );
        assert_eq!(
            kept(vec![drop()], false),
            ["drop(columns = [\"crp\"]) does it", "use `crp`"]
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

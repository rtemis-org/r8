//! The user's consent to the command line programs that workflows start.
//!
//! A host builds a [`ConsentRequest`] of the workflows that a script calls, with the file that
//! each program is, and asks once, before the first step. The user's answer is kept in a
//! [`ConsentRecord`] of the place: the script, or the working folder of a prompt. A request
//! whose every call the record allows asks nothing ([`ConsentRequest::is_allowed`]).
//!
//! A consent allows a start. It states nothing of what a program does.

use std::collections::HashSet;

use crate::diagnostic::{Condition, Severity, StateKind, Suggestion};
use crate::identity::Digest;
use crate::ir::Command;
use crate::message::{group_digits, pluralize};
use crate::name::{Name, QualifiedName};
use crate::problem::{Syntax, and_list};
use crate::text::escape_controls;
use crate::workflow_text::command_line;

/// What the user is asked: the programs that workflows start, and those that have changed since
/// they gave results that r8 keeps.
#[derive(Debug, Clone, Default, PartialEq)]
pub struct ConsentRequest {
    /// The workflows, in the order of their calls.
    pub workflows: Vec<RequestedWorkflow>,
    /// The programs whose file differs from the one that gave a kept result.
    pub changed: Vec<ChangedProgram>,
}

/// A workflow of a request.
#[derive(Debug, Clone, PartialEq)]
pub struct RequestedWorkflow {
    /// Its name.
    pub name: QualifiedName,
    /// Its steps that call programs, in order.
    pub steps: Vec<RequestedStep>,
}

/// A step that calls programs.
#[derive(Debug, Clone, PartialEq)]
pub struct RequestedStep {
    /// Its name.
    pub step: Name,
    /// Its programs, in the order of the pipe.
    pub programs: Vec<RequestedProgram>,
}

/// A program that a step starts.
#[derive(Debug, Clone, PartialEq)]
pub struct RequestedProgram {
    /// The call, as the workflow declares it.
    pub command: Command,
    /// The path of the program's file.
    pub path: String,
    /// The hash of the file, which the run compares again before the step.
    pub hash: Digest,
}

/// A program whose file has changed since it gave a result that r8 keeps.
#[derive(Debug, Clone, PartialEq)]
pub struct ChangedProgram {
    /// The workflow whose step has the kept result.
    pub workflow: QualifiedName,
    /// The step.
    pub step: Name,
    /// The program's name.
    pub program: String,
    /// The path of its file.
    pub path: String,
    /// The hash of the file that gave the result, `sha256:<hex>`.
    pub before: String,
    /// The hash of the file as it is, alike.
    pub now: String,
    /// The name of the run that holds the result.
    pub run: String,
    /// The seconds that the step took, where its record states them.
    pub elapsed: Option<f64>,
}

/// The calls that the user has allowed at one place.
///
/// A call is compared as the workflow declares it: the program's name, the arguments as
/// written, `env`, and `pass_env`, together with the path of the program's file. An argument
/// that reads a parameter or an earlier step is compared by the name of what it reads, so that
/// another value of a parameter asks nothing. The workflow and the step say where a call stood,
/// and a call that moves to another step stays allowed. The hash of the file is no part of the
/// record: a program that is updated at its path stays allowed.
#[derive(Debug, Clone, Default, PartialEq)]
pub struct ConsentRecord {
    /// The path of the script, or of the working folder of a prompt.
    pub place: String,
    /// The calls, in the order of the requests.
    pub programs: Vec<AllowedProgram>,
}

/// A call that the user has allowed.
#[derive(Debug, Clone, PartialEq)]
pub struct AllowedProgram {
    /// The workflow that holds the call.
    pub workflow: QualifiedName,
    /// The step that holds it.
    pub step: Name,
    /// The call, as the workflow declares it.
    pub command: Command,
    /// The path of the program's file.
    pub path: String,
    /// The time of the answer that allowed it, in microseconds from 1970-01-01T00:00:00Z.
    pub at: i64,
}

impl AllowedProgram {
    fn is_of(&self, command: &Command, path: &str) -> bool {
        self.path == path && self.command == *command
    }
}

impl ConsentRecord {
    /// `(command, path) -> whether`: whether the user has allowed the call with the program's
    /// file at `path`, in any workflow and step of the place.
    pub fn allows(&self, command: &Command, path: &str) -> bool {
        self.programs.iter().any(|p| p.is_of(command, path))
    }

    /// `(request, time) -> nothing`: takes in the user's yes to `request`. The calls of the
    /// request's workflows take the place of those that the record held for them, and those of
    /// the other workflows stay. A call that the record already allowed keeps the time of its
    /// answer, since the question did not list it.
    pub fn allow(&mut self, request: &ConsentRequest, at: i64) {
        let of: HashSet<_> = request.workflows.iter().map(|w| &w.name).collect();
        let asked: Vec<AllowedProgram> = request
            .programs()
            .map(|(w, s, p)| {
                let earlier = self.programs.iter().find(|a| a.is_of(&p.command, &p.path));
                AllowedProgram {
                    workflow: w.clone(),
                    step: s.clone(),
                    command: p.command.clone(),
                    path: p.path.clone(),
                    at: earlier.map_or(at, |a| a.at),
                }
            })
            .collect();
        self.programs.retain(|p| !of.contains(&p.workflow));
        self.programs.extend(asked);
    }
}

impl ConsentRequest {
    fn programs(&self) -> impl Iterator<Item = (&QualifiedName, &Name, &RequestedProgram)> {
        self.workflows.iter().flat_map(|w| {
            w.steps
                .iter()
                .flat_map(|s| s.programs.iter().map(|p| (&w.name, &s.step, p)))
        })
    }

    /// Whether the record allows every call, so that r8 starts the programs without a question
    /// about them. A changed program with a kept result ([`ConsentRequest::changed`]) is a
    /// question of its own.
    pub fn is_allowed(&self, record: &ConsentRecord) -> bool {
        self.programs()
            .all(|(_, _, p)| record.allows(&p.command, &p.path))
    }

    /// `record -> time`: the time of the last answer that allowed a call of the request, in
    /// microseconds from 1970-01-01T00:00:00Z; `None` where the record does not allow every
    /// call, and for a request without calls.
    pub fn allowed_at(&self, record: &ConsentRecord) -> Option<i64> {
        let at = |p: &RequestedProgram| {
            let of = |a: &&AllowedProgram| a.is_of(&p.command, &p.path);
            record.programs.iter().filter(of).map(|a| a.at).min()
        };
        let times: Option<Vec<i64>> = self.programs().map(|(_, _, p)| at(p)).collect();
        times?.into_iter().max()
    }

    /// `record -> calls`: the calls that the record does not allow, in order, each with the
    /// call that it replaces: one of the same program in the same step that the request lacks.
    /// A call without one is new. A recorded call that the request lacks is no difference by
    /// itself.
    pub fn difference<'a>(&'a self, record: &'a ConsentRecord) -> Vec<NotAllowed<'a>> {
        let mut taken = HashSet::new();
        let mut out = Vec::new();
        for (workflow, step, asked) in self.programs() {
            if record.allows(&asked.command, &asked.path) {
                continue;
            }
            let is_made = |p: &AllowedProgram| {
                self.programs()
                    .any(|(w, s, r)| w == workflow && s == step && p.is_of(&r.command, &r.path))
            };
            let before = record.programs.iter().enumerate().find(|(i, p)| {
                (&p.workflow, &p.step) == (workflow, step)
                    && p.command.program == asked.command.program
                    && !taken.contains(i)
                    && !is_made(p)
            });
            taken.extend(before.map(|(i, _)| i));
            out.push(NotAllowed {
                workflow,
                step,
                asked,
                before: before.map(|(_, p)| p),
            });
        }
        out
    }

    /// `(record, syntax) -> text`: what the user reads before the question: the calls that the
    /// record does not allow, by workflow and step, each with the path of its program, and a
    /// changed one with the call before; then what a yes means. Empty where the record allows
    /// every call.
    pub fn text(&self, record: &ConsentRecord, s: &dyn Syntax) -> String {
        let calls = self.difference(record);
        if calls.is_empty() {
            return String::new();
        }
        let (n, all) = (calls.len(), self.programs().count());
        let head = if n < all || calls.iter().any(|c| c.before.is_some()) {
            format!(
                "{} of {} {} new, or changed since you allowed the programs here:",
                group_digits(n as u64),
                pluralize(all as u64, "program", "programs"),
                if n == 1 { "is" } else { "are" }
            )
        } else {
            let programs = pluralize(n as u64, "program", "programs");
            format!("r8 is about to start {programs} on this computer:")
        };
        format!(
            "{head}\n\n{}\n\nIf you allow this, r8 starts these programs now, and in later runs without asking again. r8 does not check what a program does.",
            lines(&calls, s)
        )
    }

    /// `syntax -> text`: the programs that have changed since they gave results that r8 keeps,
    /// each with the step and the run of its result, and what a reuse does not compare. Empty
    /// where none has changed.
    pub fn changed_text(&self, s: &dyn Syntax) -> String {
        if self.changed.is_empty() {
            return String::new();
        }
        let head = if self.changed.len() == 1 {
            "A program has changed since an earlier run, whose result r8 can use again:"
        } else {
            "Programs have changed since earlier runs, whose results r8 can use again:"
        };
        let each = self.changed_lines(s);
        format!("{head}\n\n{each}\n\n{}", reuse_text(s))
    }

    /// The changed programs, two lines each.
    fn changed_lines(&self, s: &dyn Syntax) -> String {
        let of = |c: &ChangedProgram| {
            let took = c.elapsed.map(|t| format!(", which took {}", time_taken(t)));
            format!(
                "  {} ({})\n    {} of {}, run {}{}",
                s.string(&c.program),
                escape_controls(&c.path),
                s.name(c.step.as_str()),
                s.name(c.workflow.name.as_str()),
                escape_controls(&c.run),
                took.unwrap_or_default()
            )
        };
        let each: Vec<String> = self.changed.iter().map(of).collect();
        each.join("\n")
    }
}

/// What a run does for a step whose kept result comes from another version of a program. One
/// answer holds for the whole run.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum OnCodeChange {
    /// It runs the step again.
    Rerun,
    /// It takes the kept result. The next run asks again, since no result of the changed
    /// program is kept.
    Keep,
}

impl OnCodeChange {
    /// Every answer, in the order of the question.
    pub const ALL: [OnCodeChange; 2] = [OnCodeChange::Rerun, OnCodeChange::Keep];

    /// What stands after [`ConsentRequest::changed_text()`], before the user's answer.
    pub const QUESTION: &str =
        "Run the steps again, or keep their results for this run? `rerun` or `keep`: ";

    /// The word of the answer, which the question and an option of a host take.
    pub fn name(self) -> &'static str {
        match self {
            OnCodeChange::Rerun => "rerun",
            OnCodeChange::Keep => "keep",
        }
    }

    /// `word -> answer`: the answer that `word` names; `None` for any other word.
    pub fn of(word: &str) -> Option<OnCodeChange> {
        OnCodeChange::ALL.into_iter().find(|a| a.name() == word)
    }
}

/// `syntax -> sentence`: what r8 does not compare where it uses a kept result again. The
/// question about a changed program states it, and so does the report of a reuse.
pub fn reuse_text(s: &dyn Syntax) -> String {
    format!(
        "Before r8 uses the result of an earlier run again, it compares the programs, their arguments, the variables in {}, and the input files. It does not compare the values of `PATH`, of `TMPDIR`, and of the variables in {}, the files in your home folder that a program reads by itself, or the libraries that a program loads.",
        s.name("env"),
        s.name("pass_env")
    )
}

/// A call that a record does not allow.
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct NotAllowed<'a> {
    /// The workflow that holds the call.
    pub workflow: &'a QualifiedName,
    /// The step that holds it.
    pub step: &'a Name,
    /// The call, with the program's file.
    pub asked: &'a RequestedProgram,
    /// The allowed call that it replaces; `None` for a new call.
    pub before: Option<&'a AllowedProgram>,
}

/// The calls, below a line for each workflow and each step.
fn lines(calls: &[NotAllowed], s: &dyn Syntax) -> String {
    let mut out: Vec<String> = Vec::new();
    let mut at = None;
    for c in calls {
        if at.map(|(w, _)| w) != Some(c.workflow) {
            out.push(s.name(c.workflow.name.as_str()));
        }
        if at != Some((c.workflow, c.step)) {
            out.push(format!("  {}", s.name(c.step.as_str())));
        }
        at = Some((c.workflow, c.step));
        let mut push = |label: &str, command: &Command, path: &str| {
            out.push(format!("    {label}{}", command_line(command, s)));
            let indent = " ".repeat(label.len());
            out.push(format!("      {indent}{}", escape_controls(path)));
        };
        match c.before {
            Some(b) => {
                push("before: ", &b.command, &b.path);
                push("now:    ", &c.asked.command, &c.asked.path);
            }
            None => push("", &c.asked.command, &c.asked.path),
        }
    }
    out.join("\n")
}

/// `seconds -> text`: the time that a step took: `45 s`, `12 min`, `2 h 5 min`.
fn time_taken(seconds: f64) -> String {
    if seconds < 60.0 {
        return crate::message::duration(seconds);
    }
    let minutes = (seconds / 60.0).round() as u64;
    match (minutes / 60, minutes % 60) {
        (0, m) => format!("{m} min"),
        (h, 0) => format!("{} h", group_digits(h)),
        (h, m) => format!("{} h {m} min", group_digits(h)),
    }
}

/// The refusal of a run that has no terminal to ask at, and whose calls the record does not all
/// allow. The host adds the option by which its caller allows them.
#[derive(Debug, Clone, Copy)]
pub struct ProgramsNotAllowed<'a> {
    /// What the run asks.
    pub request: &'a ConsentRequest,
    /// What the user has allowed at its place.
    pub record: &'a ConsentRecord,
}

impl Condition for ProgramsNotAllowed<'_> {
    fn code(&self) -> String {
        "programs_not_allowed".to_string()
    }
    fn kind(&self) -> StateKind {
        StateKind::Operation
    }
    fn severity(&self) -> Severity {
        Severity::Error
    }
    fn headline(&self, s: &dyn Syntax) -> String {
        let calls = self.request.difference(self.record);
        let mut names: Vec<String> = Vec::new();
        for c in &calls {
            let name = s.name(c.workflow.name.as_str());
            if !names.contains(&name) {
                names.push(name);
            }
        }
        format!(
            "{} {} {} that you have not allowed.",
            and_list(&names),
            if names.len() == 1 { "starts" } else { "start" },
            pluralize(calls.len() as u64, "program", "programs")
        )
    }
    fn detail(&self, s: &dyn Syntax) -> Option<String> {
        Some(lines(&self.request.difference(self.record), s))
    }
    fn suggestions(&self, _s: &dyn Syntax) -> Vec<Suggestion> {
        vec![Suggestion::words(
            "run it once in a terminal, where r8 asks whether it may start them",
        )]
    }
}

/// The refusal of a run that has no terminal to ask at, and whose request names a changed
/// program ([`ConsentRequest::changed`]). The host adds the option that takes an
/// [`OnCodeChange`].
#[derive(Debug, Clone, Copy)]
pub struct ProgramsChanged<'a> {
    /// What the run asks.
    pub request: &'a ConsentRequest,
}

impl Condition for ProgramsChanged<'_> {
    fn code(&self) -> String {
        "programs_changed".to_string()
    }
    fn kind(&self) -> StateKind {
        StateKind::Operation
    }
    fn severity(&self) -> Severity {
        Severity::Error
    }
    fn headline(&self, s: &dyn Syntax) -> String {
        match &*self.request.changed {
            [c] => format!(
                "The program {} has changed since it gave the kept result of {}.",
                s.string(&c.program),
                s.name(c.step.as_str())
            ),
            all => format!(
                "{} have changed since they gave results that r8 keeps.",
                pluralize(all.len() as u64, "program", "programs")
            ),
        }
    }
    fn detail(&self, s: &dyn Syntax) -> Option<String> {
        Some(self.request.changed_lines(s))
    }
    fn suggestions(&self, _s: &dyn Syntax) -> Vec<Suggestion> {
        vec![Suggestion::words(
            "run it once in a terminal, where r8 asks whether to run the steps again or to keep their results",
        )]
    }
}

#[cfg(test)]
mod tests;

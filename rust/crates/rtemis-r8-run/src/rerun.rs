//! Why a step runs again: what differs from the newest earlier run of the workflow with the same
//! arguments.

use std::fs;
use std::path::Path;

use rtemis_r8::compiled::Snapshot;
use rtemis_r8::value::workflow_run::{
    ByName, Names, ProgramChange, RecordedArgument, RecordedValue, RerunReason, StepRecord,
    StepStatus, WorkflowRun,
};

use crate::environment::{is_language, is_library_path};
use crate::folder::read_record;

/// The most records of earlier runs that are read.
const READ_RUNS: usize = 100;

/// `(folder of runs, record of this run, declarations) -> record`: the newest earlier run of the
/// workflow with the same arguments whose record states its steps. A file or a directory is the
/// same argument where its contents or its path are, so that contents that changed at a path are
/// a reason of their own.
///
/// Of the runs of the workflow's name, the newest [`READ_RUNS`] are read.
pub(crate) fn earlier_run(runs: &Path, now: &WorkflowRun, docs: &Snapshot) -> Option<WorkflowRun> {
    let part = format!("-{}-", now.workflow.rsplit("::").next().unwrap_or_default());
    let entries = fs::read_dir(runs).ok()?.flatten();
    let names = entries.filter_map(|e| e.file_name().into_string().ok());
    let mut names: Vec<String> = names
        .filter(|n| *n != now.name && n.contains(&part))
        .collect();
    // The name of a run begins with its start.
    names.sort_by(|a, b| b.cmp(a));
    names.truncate(READ_RUNS);
    let read = |name: String| read_record(&runs.join(name).join("run.r8d"), docs);
    let found = names.into_iter().filter_map(read);
    let is_same = |run: &WorkflowRun| {
        let mut pairs = run.arguments.iter().zip(&now.arguments);
        run.workflow == now.workflow
            && !run.steps.is_empty()
            && run.arguments.len() == now.arguments.len()
            && pairs.all(|(a, b)| a.name == b.name && is_given_again(&a.value, &b.value))
    };
    found.filter(is_same).max_by_key(|run| run.started.0)
}

/// Whether two calls gave the same argument.
fn is_given_again(a: &RecordedValue, b: &RecordedValue) -> bool {
    match (a, b) {
        (RecordedValue::File { value: a }, RecordedValue::File { value: b }) => {
            a == b || (a.path().is_some() && a.path() == b.path())
        }
        (RecordedValue::Directory { value: a }, RecordedValue::Directory { value: b }) => {
            a == b || (a.path().is_some() && a.path() == b.path())
        }
        (a, b) => is_same_value(a, b),
    }
}

/// Whether two records state the same contents. Each run holds a table in a file of its own, and
/// a result of a step is known by its hash, whatever the step's name.
fn is_same_value(a: &RecordedValue, b: &RecordedValue) -> bool {
    match (a, b) {
        (RecordedValue::Stored { hash: a, .. }, RecordedValue::Stored { hash: b, .. })
        | (RecordedValue::FromStep { hash: a, .. }, RecordedValue::FromStep { hash: b, .. })
        | (RecordedValue::Computed { key: a, .. }, RecordedValue::Computed { key: b, .. }) => {
            a == b
        }
        (a, b) => a == b,
    }
}

/// A step that is to run, as its record states it.
pub(crate) struct RerunStep<'a> {
    /// Its name.
    pub name: &'a str,
    /// Its key.
    pub key: &'a str,
    /// The names of its programs, each once, or that of its function.
    pub programs: Vec<String>,
    /// Whether r8 computes it, by its build and its settings, in place of programs.
    pub is_function: bool,
    /// Its arguments.
    pub inputs: &'a [RecordedArgument],
    /// Its programs that have changed.
    pub changed: &'a [ProgramChange],
}

/// `(step, record of this run, earlier run, folder of runs, declarations) -> reason`: why `step`
/// runs, where the earlier run had completed it or had taken its results from another one.
pub(crate) fn rerun_reason(
    step: &RerunStep<'_>,
    now: &WorkflowRun,
    earlier: Option<&WorkflowRun>,
    runs: &Path,
    docs: &Snapshot,
) -> Option<RerunReason> {
    if !step.changed.is_empty() {
        let names = step.changed.iter().map(|p| p.name.clone()).collect();
        return Some(RerunReason::Program {
            names: Names(names),
        });
    }
    let earlier = earlier?;
    let before = earlier.steps.iter().find(|s| s.step == step.name)?;
    // The step's own record holds its arguments, and that of a run which took its results does
    // not.
    let own: Option<StepRecord> = match before.status {
        StepStatus::Completed => None,
        StepStatus::Reused | StepStatus::Kept => {
            let at = runs.join(before.reused_from.as_ref()?);
            let at = at.join(before.folder.as_ref()?).join("step.r8d");
            Some(read_record(&at, docs)?)
        }
        _ => return None,
    };
    if step.is_function {
        if earlier.r8_build != now.r8_build {
            return Some(RerunReason::Build);
        }
        let names = changed_names(&earlier.settings, &now.settings);
        if !names.is_empty() {
            return Some(RerunReason::Setting {
                names: Names(names),
            });
        }
    }
    let inputs = &own.as_ref().unwrap_or(before).inputs;
    if before.key.as_deref() != Some(step.key) {
        let names = changed_inputs(inputs, step.inputs);
        if !names.is_empty() {
            return Some(RerunReason::Input {
                names: Names(names),
            });
        }
    }
    let mut names = changed_names(&earlier.environment, &now.environment);
    names.retain(|n| !step.is_function && (is_language(n.as_ref()) || is_library_path(n.as_ref())));
    Some(match before.key.as_deref() == Some(step.key) {
        _ if !names.is_empty() => RerunReason::Variable {
            names: Names(names),
        },
        true => RerunReason::Result,
        false => RerunReason::Call {
            names: Names(step.programs.clone()),
        },
    })
}

/// The names that both lists hold with other values. An argument of several values has an entry
/// for each of them.
fn changed_inputs(before: &[RecordedArgument], now: &[RecordedArgument]) -> Vec<String> {
    let mut out: Vec<String> = Vec::new();
    for x in now {
        if out.contains(&x.name) {
            continue;
        }
        let is_named = |a: &&RecordedArgument| a.name == x.name;
        let a: Vec<&RecordedArgument> = before.iter().filter(is_named).collect();
        let b: Vec<&RecordedArgument> = now.iter().filter(is_named).collect();
        let is_same = a.len() == b.len() && a.iter().zip(&b).all(|(a, b)| is_same_input(a, b));
        if !a.is_empty() && !is_same {
            out.push(x.name.clone());
        }
    }
    out
}

/// Whether the programs read the same: the contents, and the name of the file, which the key of
/// a step holds as well.
fn is_same_input(a: &RecordedArgument, b: &RecordedArgument) -> bool {
    let name = |x: &RecordedArgument| {
        let place = x.place.as_deref()?;
        Some(place.rsplit('/').next().unwrap_or(place).to_string())
    };
    is_same_value(&a.value, &b.value) && name(a) == name(b)
}

/// The names whose values differ, in order.
fn changed_names(before: &ByName<String>, now: &ByName<String>) -> Vec<String> {
    let of = |all: &ByName<String>, name: &str| {
        let found = all.0.iter().find(|(n, _)| n == name);
        found.map(|(_, x)| x.clone())
    };
    let names = before.0.iter().chain(&now.0).map(|(n, _)| n);
    let mut names: Vec<String> = names
        .filter(|n| of(before, n) != of(now, n))
        .cloned()
        .collect();
    names.sort();
    names.dedup();
    names
}

#[cfg(test)]
mod tests {
    use std::sync::Arc;

    use rtemis_r8::identity::Digest;
    use rtemis_r8::value::{FileContents, OwnedFile};

    use super::*;

    /// A file of the contents `text` at `path`.
    fn file(path: &str, text: &str) -> Arc<OwnedFile> {
        let contents = FileContents {
            basename: "1.r8d".into(),
            digest: Digest::of(text.as_bytes()),
            size: text.len() as u64,
        };
        let file = OwnedFile::new(contents, Some(path.into()), None, Vec::new());
        Arc::new(file.expect("a file"))
    }

    fn argument(value: RecordedValue) -> RecordedArgument {
        RecordedArgument {
            name: "x".into(),
            place: None,
            value,
        }
    }

    #[test]
    fn a_table_is_compared_by_its_hash_and_a_file_of_an_argument_by_its_path_too() {
        // Both the file and its bytes differ between two runs.
        let table = |run: &str, hash: &str| RecordedValue::Stored {
            value: file(&format!("/runs/{run}/arguments/1.r8d"), run),
            hash: hash.into(),
        };
        let at = |path, text| RecordedValue::File {
            value: file(path, text),
        };
        for (a, b, is_given, is_input) in [
            (table("a", "one"), table("b", "one"), true, true),
            (table("a", "one"), table("b", "two"), false, false),
            (at("/x", "one"), at("/y", "one"), true, true),
            (at("/x", "one"), at("/x", "two"), true, false),
            (at("/x", "one"), at("/y", "two"), false, false),
        ] {
            assert_eq!(is_given_again(&a, &b), is_given, "{a:?} {b:?}");
            let changed = changed_inputs(&[argument(a)], &[argument(b)]);
            assert_eq!(changed.is_empty(), is_input, "{changed:?}");
        }
    }
}

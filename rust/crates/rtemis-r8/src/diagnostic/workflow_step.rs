//! The errors of a step of a workflow that cannot run, found before the run starts anything.

use std::path::Path;

use super::{Condition, Severity, StateKind, Suggestion};
use crate::ir::FieldPath;
use crate::problem::Syntax;
use crate::rules::ComputedError;
use crate::workflow_text::path_text;

/// A step that cannot run, and why.
#[derive(Debug, Clone, Copy)]
pub struct StepNotRun<'a> {
    /// The step's name.
    pub step: &'a str,
    /// The cause.
    pub cause: StepCause<'a>,
}

/// Why a step cannot run.
#[derive(Debug, Clone, Copy)]
pub enum StepCause<'a> {
    /// No folder of `PATH` holds the program: `program_missing`.
    ProgramMissing {
        /// The program's name.
        program: &'a str,
        /// The program of `PATH` whose name is near ([`crate::name::nearest()`]).
        nearest: Option<&'a str>,
    },
    /// The user may not run the program's file: `program_not_executable`.
    ProgramNotExecutable {
        /// The program's name.
        program: &'a str,
        /// The file.
        path: &'a Path,
    },
    /// A variable of `pass_env` is not set: `variable_unset`.
    VariableUnset {
        /// The program that is handed the variable.
        program: &'a str,
        /// The variable's name.
        variable: &'a str,
    },
    /// The condition of the step's `if` is missing: `step_condition_undecided`.
    ConditionMissing,
    /// The condition of the step's `if` is not a logical, but of this kind, such as
    /// `a number`: `step_condition_undecided`.
    ConditionNotLogical(&'a str),
    /// The condition of the step's `if` has no value: `step_condition_undecided`.
    ConditionWithoutValue(&'a ComputedError),
    /// A program gets a value that the run does not have: `step_value_absent`.
    ValueAbsent(&'a FieldPath),
    /// The step calls a function or asks a question: `step_unsupported`.
    Unsupported,
}

impl Condition for StepNotRun<'_> {
    fn code(&self) -> String {
        match self.cause {
            StepCause::ProgramMissing { .. } => "program_missing",
            StepCause::ProgramNotExecutable { .. } => "program_not_executable",
            StepCause::VariableUnset { .. } => "variable_unset",
            StepCause::ConditionMissing
            | StepCause::ConditionNotLogical(_)
            | StepCause::ConditionWithoutValue(_) => "step_condition_undecided",
            StepCause::ValueAbsent(_) => "step_value_absent",
            StepCause::Unsupported => "step_unsupported",
        }
        .into()
    }

    fn kind(&self) -> StateKind {
        match self.cause {
            StepCause::ProgramMissing { .. } | StepCause::ProgramNotExecutable { .. } => {
                StateKind::File
            }
            _ => StateKind::Operation,
        }
    }

    fn severity(&self) -> Severity {
        Severity::Error
    }

    fn headline(&self, s: &dyn Syntax) -> String {
        let step = format!("step `{}`", self.step);
        match self.cause {
            StepCause::ProgramMissing { program, .. } => format!(
                "The {step} cannot start `{program}`: no folder of `PATH` holds a program of this name."
            ),
            StepCause::ProgramNotExecutable { program, path } => format!(
                "The {step} cannot start `{program}`: you do not have permission to run `{}`.",
                path.display()
            ),
            StepCause::VariableUnset { program, variable } => format!(
                "The {step} cannot start `{program}`: `pass_env` names the environment variable `{variable}`, which is not set."
            ),
            StepCause::ConditionMissing => {
                format!("The condition of the {step} must be true or false, not a missing value.")
            }
            StepCause::ConditionNotLogical(kind) => {
                format!("The condition of the {step} must be true or false, not {kind}.")
            }
            StepCause::ConditionWithoutValue(_) => {
                format!("The condition of the {step} could not be evaluated.")
            }
            StepCause::ValueAbsent(path) => format!(
                "The {step} reads `{}`, which has no value in this run.",
                path_text(path, s)
            ),
            StepCause::Unsupported => format!(
                "The {step} cannot run: a step can start command line programs, and not call a function or ask a question."
            ),
        }
    }

    fn detail(&self, s: &dyn Syntax) -> Option<String> {
        let StepCause::ConditionWithoutValue(error) = self.cause else {
            return None;
        };
        let line = |x: String| format!("  {x}");
        Some(match error {
            ComputedError::Compile(faults) => {
                let lines: Vec<String> = faults.iter().map(|f| line(f.message(s))).collect();
                lines.join("\n")
            }
            ComputedError::Eval(e) => line(e.sentence(s)),
        })
    }

    fn suggestions(&self, _: &dyn Syntax) -> Vec<Suggestion> {
        let words = match self.cause {
            StepCause::ProgramMissing { program, nearest } => {
                let mut out = Vec::new();
                out.extend(nearest.map(|n| {
                    Suggestion::words(format!("write `{n}`, the program whose name is nearest"))
                }));
                out.push(Suggestion::words(format!(
                    "install `{program}`, or, where it is installed, add its folder to `PATH`"
                )));
                return out;
            }
            StepCause::ProgramNotExecutable { .. } => {
                "give yourself the permission with `chmod u+x`, if you trust the file".into()
            }
            StepCause::VariableUnset { variable, .. } => {
                format!("set `{variable}` before the session starts, or leave it out of `pass_env`")
            }
            StepCause::ConditionNotLogical(_) => "write a comparison, such as `n > 10`".into(),
            StepCause::ConditionMissing => {
                "test in the condition whether a value that it reads is missing".into()
            }
            StepCause::ValueAbsent(path) => format!(
                "give `{0}` a value in every run, or start the step only where `{0}` has one",
                path.first()
            ),
            StepCause::ConditionWithoutValue(_) | StepCause::Unsupported => return Vec::new(),
        };
        vec![Suggestion::words(words)]
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::diagnostic::Diagnostic;
    use crate::ir::{FieldDef, FieldType, Logic};
    use crate::name::Name;
    use crate::problem::R8Syntax;
    use crate::rules::{NoLookup, check_computed};

    fn text(cause: StepCause<'_>) -> String {
        let step = StepNotRun {
            step: "sorted",
            cause,
        };
        Diagnostic::condition(&step, &R8Syntax).render(&R8Syntax)
    }

    #[test]
    fn each_cause_names_the_step_and_what_to_do() {
        let (reads, bam) = (
            FieldPath::new(&["trimmed", "r1"]),
            Path::new("/opt/samtools"),
        );
        let reads = reads.expect("a path");
        let reeds = Logic::Path(FieldPath::new(&["reeds"]).expect("a path"));
        let own = FieldDef::new(Name::new("condition").expect("a name"), FieldType::Logical);
        let faults = check_computed(&reeds, &[], &NoLookup, &own).expect_err("no such name");
        let compile = ComputedError::Compile(faults);
        let program = "samtols";
        let missing = |nearest| StepCause::ProgramMissing { program, nearest };
        let causes = [
            missing(Some("samtools")),
            missing(None),
            StepCause::ProgramNotExecutable {
                program: "samtools",
                path: bam,
            },
            StepCause::VariableUnset {
                program: "samtools",
                variable: "LICENSE",
            },
            StepCause::ConditionMissing,
            StepCause::ConditionNotLogical("a number"),
            StepCause::ConditionWithoutValue(&compile),
            StepCause::ValueAbsent(&reads),
            StepCause::Unsupported,
        ];
        assert_eq!(causes.map(text).join("\n"), EXPECTED);
    }

    const EXPECTED: &str = r#"The step `sorted` cannot start `samtols`: no folder of `PATH` holds a program of this name. [program_missing]
  Suggestion: write `samtools`, the program whose name is nearest;
              install `samtols`, or, where it is installed, add its folder to `PATH`
The step `sorted` cannot start `samtols`: no folder of `PATH` holds a program of this name. [program_missing]
  Suggestion: install `samtols`, or, where it is installed, add its folder to `PATH`
The step `sorted` cannot start `samtools`: you do not have permission to run `/opt/samtools`. [program_not_executable]
  Suggestion: give yourself the permission with `chmod u+x`, if you trust the file
The step `sorted` cannot start `samtools`: `pass_env` names the environment variable `LICENSE`, which is not set. [variable_unset]
  Suggestion: set `LICENSE` before the session starts, or leave it out of `pass_env`
The condition of the step `sorted` must be true or false, not a missing value. [step_condition_undecided]
  Suggestion: test in the condition whether a value that it reads is missing
The condition of the step `sorted` must be true or false, not a number. [step_condition_undecided]
  Suggestion: write a comparison, such as `n > 10`
The condition of the step `sorted` could not be evaluated. [step_condition_undecided]
  `reeds` is not a field in scope
The step `sorted` reads `trimmed.r1`, which has no value in this run. [step_value_absent]
  Suggestion: give `trimmed` a value in every run, or start the step only where `trimmed` has one
The step `sorted` cannot run: a step can start command line programs, and not call a function or ask a question. [step_unsupported]"#;
}

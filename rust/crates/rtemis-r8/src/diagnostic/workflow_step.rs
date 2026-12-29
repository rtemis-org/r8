//! The messages of the run of a workflow: the errors of a step, those found before a run starts
//! anything and those that end a step of the run, and what a run tells as it goes on.

use std::path::Path;

use super::call::CallExpr;
use super::{Condition, Diagnostic, Kind, Severity, StateKind, Suggestion};
use crate::command_line::{TerminalLine, WITHHELD};
use crate::consent::time_taken;
use crate::ir::FieldPath;
use crate::problem::{Syntax, and_list};
use crate::progress::clock;
use crate::rules::ComputedError;
use crate::text::escape_controls;
use crate::validate::ValueError;
use crate::workflow_text::path_text;

/// A step without a value, and why.
#[derive(Debug, Clone, Copy)]
pub struct StepError<'a> {
    /// The step's name.
    pub step: &'a str,
    /// The cause.
    pub cause: StepCause<'a>,
}

/// Why a step has no value.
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
    /// An expression reads a value that no expression holds: `step_value_not_constant`.
    ValueNotConstant {
        /// Its path.
        path: &'a FieldPath,
        /// What it is in words, such as `a list with a missing value`.
        found: &'a str,
    },
    /// The step calls this function, which no run calls: `step_unsupported`.
    FunctionUnsupported(&'a str),
    /// The step asks a question, which no run does: `step_unsupported`.
    Question,
    /// The step needs what no run does: `step_unsupported`.
    Unsupported,
    /// The run was stopped while the step ran: `step_stopped`.
    Stopped,
    /// A program failed: `program_failed`.
    ProgramFailed {
        /// The program's name.
        program: &'a str,
        /// Its number in the pipe, from 1, and the number of programs there.
        place: (usize, usize),
        /// How it ended.
        end: ProgramEnd,
        /// The last lines that it printed as its errors, without a line break at the end.
        last: &'a str,
        /// The file that holds all of them.
        errors: &'a Path,
        /// The user's environment variables that the program did not get.
        held_back: &'a HeldBack,
        /// The programs of the step for a terminal.
        by_hand: Option<&'a TerminalLine>,
    },
    /// The file of a program is another than the one that the run was allowed to start:
    /// `program_changed`.
    ProgramChanged(&'a Path),
    /// A file that the step reads changed: `input_changed`.
    InputChanged {
        /// The path.
        path: &'a Path,
        /// Whether the programs of the step had started. Otherwise the file changed after the
        /// run had begun, and none has started.
        is_started: bool,
    },
    /// The programs did not write a result: `result_missing`.
    ResultMissing {
        /// The path of the result.
        path: &'a Path,
        /// The programs of the step for a terminal.
        by_hand: Option<&'a TerminalLine>,
    },
    /// A result is not of its declared type: `result_type_differs`.
    ResultType(&'a [ValueError]),
    /// The system refuses what the step needs, at the path where it states one:
    /// `step_system`.
    System {
        /// The path.
        path: Option<&'a Path>,
        /// The error of the system.
        error: &'a std::io::Error,
    },
}

/// The user's environment variables that a program did not get, for the message of its failure.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct HeldBack {
    /// The names that the message lists.
    pub names: Vec<String>,
    /// How many others there are.
    pub others: usize,
}

/// How a program that failed ended.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ProgramEnd {
    /// By itself, with this exit code.
    Code(i32),
    /// By this signal.
    Signal(i32),
    /// By itself, but it left a process, which was stopped.
    LeftProcesses,
}

impl Condition for StepError<'_> {
    fn code(&self) -> String {
        match self.cause {
            StepCause::ProgramMissing { .. } => "program_missing",
            StepCause::ProgramNotExecutable { .. } => "program_not_executable",
            StepCause::VariableUnset { .. } => "variable_unset",
            StepCause::ConditionMissing
            | StepCause::ConditionNotLogical(_)
            | StepCause::ConditionWithoutValue(_) => "step_condition_undecided",
            StepCause::ValueAbsent(_) => "step_value_absent",
            StepCause::ValueNotConstant { .. } => "step_value_not_constant",
            StepCause::FunctionUnsupported(_) | StepCause::Question | StepCause::Unsupported => {
                "step_unsupported"
            }
            StepCause::Stopped => "step_stopped",
            StepCause::ProgramFailed { .. } => "program_failed",
            StepCause::ProgramChanged(_) => "program_changed",
            StepCause::InputChanged { .. } => "input_changed",
            StepCause::ResultMissing { .. } => "result_missing",
            StepCause::ResultType(_) => "result_type_differs",
            StepCause::System { .. } => "step_system",
        }
        .into()
    }

    fn kind(&self) -> StateKind {
        match self.cause {
            StepCause::ProgramMissing { .. }
            | StepCause::ProgramNotExecutable { .. }
            | StepCause::ProgramChanged(_)
            | StepCause::InputChanged { .. }
            | StepCause::ResultMissing { .. } => StateKind::File,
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
            StepCause::ValueNotConstant { path, found } => format!(
                "`{}` must be one value or a list of values in the {step}, not {found}.",
                path_text(path, s)
            ),
            StepCause::FunctionUnsupported(function) => format!(
                "The {step} cannot call `{}` in a run, which calls only r8's functions of tables, such as `filter()`.",
                s.function(function)
            ),
            StepCause::Question => {
                let question = s.function("question");
                format!(
                    "The {step} calls `{question}`, and a running workflow cannot ask for an answer."
                )
            }
            StepCause::Unsupported => format!(
                "The {step} cannot run: a step can start command line programs or call one of r8's functions of tables, such as `filter()`."
            ),
            StepCause::Stopped => format!("The {step} was stopped before it completed."),
            StepCause::ProgramFailed {
                program,
                place,
                end,
                ..
            } => {
                let end = match end {
                    ProgramEnd::Code(code) => format!("failed with exit code {code}"),
                    ProgramEnd::Signal(signal) => format!("was ended by signal {signal}"),
                    ProgramEnd::LeftProcesses => {
                        "ended, but a process that it had started did not, and r8 stopped it".into()
                    }
                };
                match place {
                    (_, 1) => format!("The program `{program}` of the {step} {end}."),
                    (number, of) => {
                        format!(
                            "The program `{program}`, number {number} of {of} in the {step}, {end}."
                        )
                    }
                }
            }
            StepCause::ProgramChanged(path) => format!(
                "The {step} did not start: the program `{}` changed after the run had begun.",
                path.display()
            ),
            StepCause::InputChanged {
                path,
                is_started: true,
            } => format!(
                "The input `{}` changed while the {step} read it.",
                path.display()
            ),
            StepCause::InputChanged { path, .. } => format!(
                "The {step} did not start: its input `{}` changed after the run had begun.",
                path.display()
            ),
            StepCause::ResultMissing { path, .. } => format!(
                "The programs of the {step} ended without writing `{}`.",
                name_of(path)
            ),
            StepCause::ResultType(_) => {
                format!("A result of the {step} does not have its declared type.")
            }
            StepCause::System { path, error } => match path {
                Some(path) => format!("The {step} failed at `{}`: {error}.", path.display()),
                None => format!("The {step} failed: {error}."),
            },
        }
    }

    fn detail(&self, s: &dyn Syntax) -> Option<String> {
        let line = |x: &str| format!("  {x}");
        let lines: Vec<String> = match self.cause {
            StepCause::ConditionWithoutValue(ComputedError::Compile(faults)) => {
                faults.iter().map(|f| line(&f.message(s))).collect()
            }
            StepCause::ConditionWithoutValue(ComputedError::Eval(e)) => {
                vec![line(&e.sentence(s))]
            }
            StepCause::ProgramFailed {
                program,
                last,
                held_back,
                by_hand,
                ..
            } => {
                let last = last.lines().map(|x| line(&escape_controls(x)));
                let held_back = held_back.text(program).map(|x| line(&x));
                last.chain(held_back)
                    .chain(terminal_lines(by_hand))
                    .collect()
            }
            StepCause::ResultMissing { by_hand, .. } => terminal_lines(by_hand),
            StepCause::ResultType(problems) => (problems.iter())
                .map(|p| line(&p.sentence(s).unwrap_or_else(|| p.message.clone())))
                .collect(),
            _ => Vec::new(),
        };
        (!lines.is_empty()).then(|| lines.join("\n"))
    }

    fn suggestions(&self, s: &dyn Syntax) -> Vec<Suggestion> {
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
            StepCause::ValueNotConstant { path, .. } => format!(
                "give `{}` a number, a string, a logical, a date, or a list of these, without a \
                 missing value, `NaN`, or `Inf`",
                path_text(path, s)
            ),
            StepCause::ProgramFailed {
                program,
                end: ProgramEnd::LeftProcesses,
                errors,
                held_back,
                ..
            } => {
                let words = [
                    format!(
                        "where `{program}` is a script of yours, write `wait` as its last line, so \
                         that each program that it starts with `&` ends first"
                    ),
                    format!("read `{}`, which holds its errors", errors.display()),
                ];
                let words = words.into_iter().map(Suggestion::words);
                return words.chain(held_back.suggestion(program, s)).collect();
            }
            StepCause::ProgramFailed {
                program,
                errors,
                held_back,
                ..
            } => {
                let read = Suggestion::words(format!(
                    "read `{}`, which holds what the program printed as its errors",
                    errors.display()
                ));
                let given = held_back.suggestion(program, s);
                return std::iter::once(read).chain(given).collect();
            }
            StepCause::FunctionUnsupported(function) => format!(
                "call `{}` outside the workflow, and give the workflow a file of its result",
                s.function(function)
            ),
            StepCause::Question => {
                "give the workflow a parameter for the answer, use it in place of the step, and give its value in the call".into()
            }
            StepCause::ProgramChanged(_) => "run the workflow again to use the new program".into(),
            StepCause::InputChanged {
                is_started: false, ..
            } => "run the workflow again to use the new contents".into(),
            StepCause::InputChanged { .. } => {
                "check the file, since a program of the step can have written into it".into()
            }
            StepCause::ResultMissing { path, .. } => format!(
                "compare `{}` with the name of the file that the program writes",
                name_of(path)
            ),
            StepCause::ConditionWithoutValue(_)
            | StepCause::Unsupported
            | StepCause::Stopped
            | StepCause::ResultType(_)
            | StepCause::System { .. } => return Vec::new(),
        };
        vec![Suggestion::words(words)]
    }
}

impl HeldBack {
    fn text(&self, program: &str) -> Option<String> {
        let names: Vec<_> = self.names.iter().map(|n| escape_controls(n)).collect();
        let others = match self.others {
            0 => String::new(),
            n => format!(", and {n} more"),
        };
        (!names.is_empty()).then(|| {
            format!(
                "`{program}` ran without these variables of your environment, which can be the cause: {}{others}",
                names.join(", ")
            )
        })
    }

    fn suggestion(&self, program: &str, s: &dyn Syntax) -> Option<Suggestion> {
        let name = self.names.first()?;
        let call = s.argument(
            "pass_env",
            &CallExpr::Vector(vec![CallExpr::Text(name.clone())]),
        );
        Some(Suggestion::words(format!(
            "where `{program}` needs one of these variables, name it in the call, such as `{call}`"
        )))
    }
}

/// The lines of a message that give the programs of a step for a terminal.
fn terminal_lines(by_hand: Option<&TerminalLine>) -> Vec<String> {
    let Some(x) = by_hand else {
        return Vec::new();
    };
    let head = match x.is_withheld {
        true => format!(
            "To try the step in a terminal, first put the secret value, which r8 does not print, in place of `{WITHHELD}`:"
        ),
        false => "To try the step in a terminal:".to_string(),
    };
    // An argument can hold line breaks and tabs, which stay, so that the line runs as it stands.
    let as_is = |c: &str| {
        let parts = c.split_inclusive(['\n', '\t']).map(|part| {
            let text = part.trim_end_matches(['\n', '\t']);
            format!("{}{}", escape_controls(text), &part[text.len()..])
        });
        parts.collect::<String>()
    };
    let commands = x.commands().map(|c| format!("    {}", as_is(&c)));
    let mut out = vec![format!("  {head}")];
    out.extend(commands);
    out
}

/// How a step ended whose workflow goes on.
#[derive(Debug, Clone, PartialEq)]
pub enum StepEnd<'a> {
    /// Its programs ran for these seconds; `None` for a step that gives the value of an
    /// earlier one, which starts no program.
    Completed(Option<f64>),
    /// Its results are those of the run of this name.
    Reused(&'a str),
    /// The user kept its results, although its programs have changed since.
    Kept {
        /// The name of the run that gave them.
        run: &'a str,
        /// The names of the programs that have changed.
        programs: Vec<&'a str>,
    },
    /// Its condition does not hold.
    Skipped,
    /// It calls a function whose value no step that ran reads.
    NotComputed,
    /// It calls a function whose value no step reads, which the run of this name computed from
    /// the same inputs.
    ComputedBefore(&'a str),
}

/// `(step, end, number, steps) -> message`: how the step `number` of `steps`, from 1, ended:
///
/// ``Step 1 of 3, `sorted`: completed in 12 min.``
pub fn step_ended(step: &str, end: StepEnd<'_>, number: usize, steps: usize) -> Diagnostic {
    let end = match end {
        StepEnd::Completed(Some(seconds)) => format!("completed in {}", time_taken(seconds)),
        StepEnd::Completed(None) => "completed".into(),
        StepEnd::Reused(run) => {
            let run = escape_controls(run);
            format!("not started again, since r8 has its result from the earlier run `{run}`")
        }
        StepEnd::Kept { run, programs } => {
            let its = match programs.len() {
                1 => "program",
                _ => "programs",
            };
            let names: Vec<_> = programs
                .iter()
                .map(|p| format!("`{}`", escape_controls(p)))
                .collect();
            let (names, run) = (and_list(&names), escape_controls(run));
            format!(
                "not started again, although its {its} {names} changed; its result is from the earlier run `{run}`"
            )
        }
        StepEnd::Skipped => "skipped, since its condition does not hold".into(),
        StepEnd::NotComputed => "not computed, since no other step that ran uses it".into(),
        StepEnd::ComputedBefore(run) => {
            let run = escape_controls(run);
            format!(
                "not computed again, since no other step uses it and the earlier run `{run}` computed it from the same inputs"
            )
        }
    };
    let text = format!("{}: {end}.", step_text(step, number, steps));
    told("step_ended", text)
}

/// `(step, function, error) -> error`: the error of r8's function `function` as that of the
/// step `step` that called it, which a line after the headline names.
pub fn step_function_failed(step: &str, function: &str, mut error: Diagnostic) -> Diagnostic {
    let line = format!("  The step `{step}` calls `{function}()`.");
    error.detail = Some(match error.detail {
        Some(detail) => format!("{line}\n{detail}"),
        None => line,
    });
    error
}

/// `(step, reason, number, steps) -> message`: why a step starts its programs although
/// an earlier run had completed it:
///
/// ``Step 1 of 3, `sorted`: runs again, since its input `reads.bam` changed.``
pub fn step_rerun(step: &str, reason: &str, number: usize, steps: usize) -> Diagnostic {
    let step = step_text(step, number, steps);
    let text = format!("{step}: runs again, since {reason}.");
    told("step_rerun", text)
}

/// `(step, number, steps, seconds) -> line`: the line of a step that runs for `seconds`:
///
/// ``Step 1 of 3, `sorted`: running (0:12 elapsed)``
pub fn step_running_text(step: &str, number: usize, steps: usize, seconds: f64) -> String {
    let step = step_text(step, number, steps);
    format!("{step}: running ({} elapsed)", clock(seconds))
}

/// `path -> message`: where the files of a run are, its records, its results, and what its
/// programs printed.
pub fn run_folder(path: &Path) -> Diagnostic {
    let path = path.to_string_lossy();
    let path = escape_controls(&path);
    told(
        "run_folder",
        format!("The files of this run are in `{path}`."),
    )
}

fn step_text(step: &str, number: usize, steps: usize) -> String {
    format!("Step {number} of {steps}, `{step}`")
}

fn told(code: &'static str, text: String) -> Diagnostic {
    Diagnostic::new(code, Kind::Progress, Severity::Info, text)
}

/// The name of the file `path`.
fn name_of(path: &Path) -> String {
    let name = path.file_name().unwrap_or(path.as_os_str());
    name.to_string_lossy().into_owned()
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ir::{FieldDef, FieldType, Logic};
    use crate::name::Name;
    use crate::problem::R8Syntax;
    use crate::rules::{NoLookup, check_computed};

    fn text(cause: StepCause<'_>) -> String {
        let step = StepError {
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
        let none = HeldBack::default();
        let failed = |end, last| StepCause::ProgramFailed {
            program: "samtools",
            place: (1, 1),
            end,
            last,
            errors: Path::new("/runs/r/01-sorted/errors-1.txt"),
            held_back: &none,
            by_hand: None,
        };
        let changed = |is_started| StepCause::InputChanged {
            path: Path::new("/data/reads.fq"),
            is_started,
        };
        let by_hand = TerminalLine {
            folder: "/runs/r/01-sorted/work".into(),
            line: "samtools sort ../inputs/1/a.bam > s.bam".into(),
            is_withheld: false,
        };
        let types = [ValueError {
            code: "file_format_differs",
            message: "`s.bam` must be a BAM file, not a SAM file".into(),
            ..Default::default()
        }];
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
            StepCause::ValueNotConstant {
                path: &reads,
                found: "`Inf`",
            },
            StepCause::FunctionUnsupported("stats::fit"),
            StepCause::Question,
            StepCause::Unsupported,
            StepCause::Stopped,
            failed(ProgramEnd::Code(1), "[sort] no such file\n[sort] ended"),
            failed(ProgramEnd::Signal(9), ""),
            failed(ProgramEnd::LeftProcesses, ""),
            StepCause::ProgramChanged(bam),
            changed(true),
            changed(false),
            StepCause::ResultMissing {
                path: Path::new("/runs/r/01-sorted/work/s.bam"),
                by_hand: Some(&by_hand),
            },
            StepCause::ResultType(&types),
            StepCause::System {
                path: Some(Path::new("/runs/r")),
                error: &std::io::ErrorKind::StorageFull.into(),
            },
            StepCause::System {
                path: None,
                error: &std::io::ErrorKind::OutOfMemory.into(),
            },
        ];
        assert_eq!(causes.map(text).join("\n"), EXPECTED);
    }

    #[test]
    fn a_failed_program_states_its_variables_and_its_line() {
        let held_back = HeldBack {
            names: vec!["HF_TOKEN".into(), "TZ".into()],
            others: 3,
        };
        let by_hand = TerminalLine {
            folder: "/my runs/01-called/work".into(),
            line: "fetch -k <withheld> | awk '{\n\tprint \u{1b}}'".into(),
            is_withheld: true,
        };
        let failed = StepCause::ProgramFailed {
            program: "awk",
            place: (2, 2),
            end: ProgramEnd::Code(1),
            last: "HF_TOKEN is not set",
            errors: Path::new("/my runs/01-called/errors-2.txt"),
            held_back: &held_back,
            by_hand: Some(&by_hand),
        };
        assert_eq!(text(failed), FAILED);
    }

    #[test]
    fn a_step_that_ended_states_how() {
        let text = |end| step_ended("sorted", end, 1, 3).headline;
        let says = |end: &str| format!("Step 1 of 3, `sorted`: {end}.");
        for (end, words) in [
            (StepEnd::Completed(Some(720.0)), "completed in 12 min"),
            (StepEnd::Completed(None), "completed"),
            (
                StepEnd::Reused("r-1"),
                "not started again, since r8 has its result from the earlier run `r-1`",
            ),
            (
                StepEnd::Kept {
                    run: "r-1",
                    programs: vec!["bwa", "samtools"],
                },
                "not started again, although its programs `bwa` and `samtools` changed; its result is from the earlier run `r-1`",
            ),
            (
                StepEnd::Skipped,
                "skipped, since its condition does not hold",
            ),
            (
                StepEnd::NotComputed,
                "not computed, since no other step that ran uses it",
            ),
            (
                StepEnd::ComputedBefore("r-1"),
                "not computed again, since no other step uses it and the earlier run `r-1` computed it from the same inputs",
            ),
        ] {
            assert_eq!(text(end), says(words));
        }
        assert_eq!(
            step_rerun("sorted", "its input `a` changed", 1, 3).headline,
            says("runs again, since its input `a` changed")
        );
        assert_eq!(
            step_running_text("sorted", 1, 3, 12.0),
            "Step 1 of 3, `sorted`: running (0:12 elapsed)"
        );
    }

    const FAILED: &str = r#"The program `awk`, number 2 of 2 in the step `sorted`, failed with exit code 1. [program_failed]
  HF_TOKEN is not set
  `awk` ran without these variables of your environment, which can be the cause: HF_TOKEN, TZ, and 3 more
  To try the step in a terminal, first put the secret value, which r8 does not print, in place of `<withheld>`:
    cd '/my runs/01-called/work'
    fetch -k <withheld> | awk '{
	print \u{1b}}'
  Suggestion: read `/my runs/01-called/errors-2.txt`, which holds what the program printed as its errors;
              where `awk` needs one of these variables, name it in the call, such as `pass_env = ["HF_TOKEN"]`"#;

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
`trimmed.r1` must be one value or a list of values in the step `sorted`, not `Inf`. [step_value_not_constant]
  Suggestion: give `trimmed.r1` a number, a string, a logical, a date, or a list of these, without a missing value, `NaN`, or `Inf`
The step `sorted` cannot call `fit()` in a run, which calls only r8's functions of tables, such as `filter()`. [step_unsupported]
  Suggestion: call `fit()` outside the workflow, and give the workflow a file of its result
The step `sorted` calls `question()`, and a running workflow cannot ask for an answer. [step_unsupported]
  Suggestion: give the workflow a parameter for the answer, use it in place of the step, and give its value in the call
The step `sorted` cannot run: a step can start command line programs or call one of r8's functions of tables, such as `filter()`. [step_unsupported]
The step `sorted` was stopped before it completed. [step_stopped]
The program `samtools` of the step `sorted` failed with exit code 1. [program_failed]
  [sort] no such file
  [sort] ended
  Suggestion: read `/runs/r/01-sorted/errors-1.txt`, which holds what the program printed as its errors
The program `samtools` of the step `sorted` was ended by signal 9. [program_failed]
  Suggestion: read `/runs/r/01-sorted/errors-1.txt`, which holds what the program printed as its errors
The program `samtools` of the step `sorted` ended, but a process that it had started did not, and r8 stopped it. [program_failed]
  Suggestion: where `samtools` is a script of yours, write `wait` as its last line, so that each program that it starts with `&` ends first;
              read `/runs/r/01-sorted/errors-1.txt`, which holds its errors
The step `sorted` did not start: the program `/opt/samtools` changed after the run had begun. [program_changed]
  Suggestion: run the workflow again to use the new program
The input `/data/reads.fq` changed while the step `sorted` read it. [input_changed]
  Suggestion: check the file, since a program of the step can have written into it
The step `sorted` did not start: its input `/data/reads.fq` changed after the run had begun. [input_changed]
  Suggestion: run the workflow again to use the new contents
The programs of the step `sorted` ended without writing `s.bam`. [result_missing]
  To try the step in a terminal:
    cd /runs/r/01-sorted/work
    samtools sort ../inputs/1/a.bam > s.bam
  Suggestion: compare `s.bam` with the name of the file that the program writes
A result of the step `sorted` does not have its declared type. [result_type_differs]
  `s.bam` must be a BAM file, not a SAM file
The step `sorted` failed at `/runs/r`: no storage space. [step_system]
The step `sorted` failed: out of memory. [step_system]"#;
}

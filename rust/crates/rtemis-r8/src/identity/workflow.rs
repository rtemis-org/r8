//! The form and the digest of a workflow's declaration.
//!
//! The digest is the SHA-256 of `"R8WD"` and the workflow, in the conventions
//! of the form ([`crate::identity`]): its name, its parameters, an optional
//! count of positional parameters (`u64`), its return type as stated (an
//! optional field type), its rules, and its steps (a count, then each). It
//! reads the workflow alone: a callee enters by its qualified name, and the
//! declaration that the name stands for does not. The description is left
//! out; the names of the steps and their order are not.
//!
//! A step is its name and its value: 0 and an action, or, under a condition, 1
//! with the condition (an expression), the side `then`, and an optional side
//! `otherwise`. A side is an action or an earlier step, which share one set of
//! tags. A path is a count, then each of its names. Every other part is
//! a tag and its members:
//!
//! | Part | Tag | Then |
//! |---|---|---|
//! | Action | 0 a call | the callee, then the arguments (a count, then each its name and the argument) |
//! | | 1 a question | the answer's type, an optional path `show`, the flags ([`QuestionDef::FLAGS`], `u8`) |
//! | | 3 programs | the flags ([`ProgramStep::FLAGS`], `u8`), an optional path `stdin`, the commands (a count, then each), and the result |
//! | Earlier step | 2 | its path |
//! | Command | none | the flags ([`Command::FLAGS`], `u8`), the program's name, the arguments (a count, then each), the variables set (a count, then each its name and its value), and the names of the variables passed on (a count, then each) |
//! | Argument of a program | 0 a text | the text |
//! | | 1 a parameter or a step | its path; 2 is reserved for an argument joined of several |
//! | Result of programs | 0 written, 1 printed | the output |
//! | | 2 several | a count, then each its label and the output |
//! | Output | none | its name, then its field type |
//! | Callee | 0 a function, 1 a generic, 2 a struct | its qualified name |
//! | | 3 a variant | the enum's qualified name, the variant's name |
//! | Argument | 0 a parameter or a step | its path |
//! | | 1 a constant | the constant |
//! | | 2 a function | its qualified name |
//! | | 3 named arguments | a count, then each its name and the argument |
//! | Constant | 0 a value | its type, then its literal |
//! | | 1 a rule | the rule |
//! | | 2 a `calc()` | its expression, its optional type, its optional names (a count, then each) |
//! | | 3 an `each()` | its expression |
//! | | 4 a type | the field type |
//! | | 5 a list | a count, then each item: its optional name and the constant |

use super::{Digest, Form, Strip};
use crate::ir::{
    Action, Argument, Branch, CalcDef, Callee, Command, Constant, FieldPath, Output,
    ProgramArgument, ProgramResult, ProgramStep, QuestionDef, Step, StepCall, StepValue,
    WorkflowDef,
};

impl Form {
    /// A workflow's declaration.
    pub fn workflow(&mut self, def: &WorkflowDef) {
        let WorkflowDef {
            name,
            description: _,
            params,
            positional,
            return_type,
            rules,
            steps,
            reached: _,
        } = def;
        self.str(name.as_str());
        self.seq(params, Self::param);
        self.option(*positional, |w, k| w.count(k));
        self.option(return_type.as_ref(), Self::field_type);
        self.seq(rules, Self::rule);
        self.seq(steps, Self::step);
    }

    fn step(&mut self, step: &Step) {
        let Step { name, value } = step;
        self.str(name.as_str());
        match value {
            StepValue::Always(action) => {
                self.u8(0);
                self.action(action);
            }
            StepValue::If {
                condition,
                then,
                otherwise,
            } => {
                self.u8(1);
                self.logic(condition);
                self.branch(then);
                self.option(otherwise.as_ref(), Self::branch);
            }
        }
    }

    fn branch(&mut self, branch: &Branch) {
        match branch {
            Branch::Action(action) => self.action(action),
            Branch::Earlier(path) => {
                self.u8(2);
                self.path(path);
            }
        }
    }

    fn action(&mut self, action: &Action) {
        match action {
            Action::Call(StepCall { callee, args }) => {
                self.u8(0);
                self.callee(callee);
                self.arguments(args);
            }
            Action::Question(QuestionDef { ty, show }) => {
                self.u8(1);
                self.field_type(ty);
                self.option(show.as_ref(), Self::path);
                self.u8(QuestionDef::FLAGS);
            }
            Action::Program(program) => {
                self.u8(3);
                self.program(program);
            }
        }
    }

    fn program(&mut self, step: &ProgramStep) {
        let ProgramStep {
            stdin,
            commands,
            result,
        } = step;
        self.u8(ProgramStep::FLAGS);
        self.option(stdin.as_ref(), Self::path);
        self.seq(commands, |w, command| {
            let Command {
                program,
                args,
                env,
                pass_env,
            } = command;
            w.u8(Command::FLAGS);
            w.str(program);
            w.seq(args, Self::program_argument);
            w.seq(env, |w, (name, value)| {
                w.str(name);
                w.program_argument(value);
            });
            w.strs(pass_env);
        });
        self.program_result(result);
    }

    /// The results of a step that starts programs: how it gives them, their names, their
    /// labels, and their types.
    pub(super) fn program_result(&mut self, result: &ProgramResult) {
        match result {
            ProgramResult::Written(output) => {
                self.u8(0);
                self.output(output);
            }
            ProgramResult::Printed(output) => {
                self.u8(1);
                self.output(output);
            }
            ProgramResult::Several(outputs) => {
                self.u8(2);
                self.seq(outputs, |w, (label, output)| {
                    w.str(label.as_str());
                    w.output(output);
                });
            }
        }
    }

    fn program_argument(&mut self, argument: &ProgramArgument) {
        match argument {
            ProgramArgument::Text(text) => {
                self.u8(0);
                self.str(text);
            }
            ProgramArgument::Source(path) => {
                self.u8(1);
                self.path(path);
            }
        }
    }

    fn output(&mut self, output: &Output) {
        let Output { name, ty } = output;
        self.str(name);
        self.field_type(ty);
    }

    fn callee(&mut self, callee: &Callee) {
        self.u8(match callee {
            Callee::Function(_) => 0,
            Callee::Generic(_) => 1,
            Callee::Struct(_) => 2,
            Callee::Variant(..) => 3,
        });
        self.qn(callee.qualified_name());
        if let Callee::Variant(_, variant) = callee {
            self.str(variant.as_str());
        }
    }

    fn arguments(&mut self, args: &[(Box<str>, Argument)]) {
        self.seq(args, |w, (name, argument)| {
            w.str(name);
            w.argument(argument);
        });
    }

    fn argument(&mut self, argument: &Argument) {
        match argument {
            Argument::Source(path) => {
                self.u8(0);
                self.path(path);
            }
            Argument::Constant(constant) => {
                self.u8(1);
                self.constant(constant);
            }
            Argument::Function(function) => {
                self.u8(2);
                self.qn(function);
            }
            Argument::Named(args) => {
                self.u8(3);
                self.arguments(args);
            }
        }
    }

    pub(super) fn constant(&mut self, constant: &Constant) {
        match constant {
            Constant::Value { ty, value } => {
                self.u8(0);
                self.field_type(ty);
                self.literal(value);
            }
            Constant::Rule(rule) => {
                self.u8(1);
                self.rule(rule);
            }
            Constant::Calc(CalcDef { expr, ty, names }) => {
                self.u8(2);
                self.logic(expr);
                self.option(ty.as_ref(), Self::field_type);
                self.option(names.as_deref(), Self::strs);
            }
            Constant::Each(expr) => {
                self.u8(3);
                self.logic(expr);
            }
            Constant::Type(ty) => {
                self.u8(4);
                self.field_type(ty);
            }
            Constant::List(items) => {
                self.u8(5);
                self.seq(items, |w, (name, item)| {
                    w.option(name.as_deref(), Self::str);
                    w.constant(item);
                });
            }
        }
    }

    fn path(&mut self, path: &FieldPath) {
        self.strs(path.names());
    }
}

/// The preimage of a workflow's digest.
pub fn workflow_preimage(def: &WorkflowDef) -> Vec<u8> {
    let mut w = Form::new(b"R8WD", Strip::Declaration);
    w.workflow(def);
    w.into_bytes()
}

/// The digest of a workflow's declaration: the SHA-256 of `"R8WD"` and the
/// workflow, its callees by their qualified names.
pub fn workflow_digest(def: &WorkflowDef) -> Digest {
    Digest::of(&workflow_preimage(def))
}

#[cfg(test)]
mod tests;

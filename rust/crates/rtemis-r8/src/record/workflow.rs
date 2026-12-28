//! The workflow of a declaration record: its members in the order of the IR,
//! each step, action, callee, argument, and constant at its tag.

use super::{
    R, RecordError, Res, W, r_literal, r_logic, r_param, r_path, r_positional, r_rule, r_type,
    w_literal, w_logic, w_param, w_rule, w_strs, w_type,
};
use crate::identity::{Digest, Provider, Reached, ReachedKind};
use crate::ir::{
    Action, Argument, Branch, CalcDef, Callee, Command, Constant, Output, ProgramArgument,
    ProgramResult, ProgramStep, QuestionDef, Step, StepCall, StepValue, WorkflowDef,
};

pub(super) fn w_workflow(w: &mut W, def: &WorkflowDef) {
    let WorkflowDef {
        name,
        description,
        params,
        positional,
        return_type,
        rules,
        steps,
        reached,
    } = def;
    w.name(name);
    w.str(description);
    w.seq(params, w_param);
    w.u8(u8::from(positional.is_some()) | u8::from(return_type.is_some()) << 1);
    if let Some(k) = positional {
        w.len(*k);
    }
    if let Some(t) = return_type {
        w_type(w, t);
    }
    w.seq(rules, w_rule);
    w.seq(steps, w_step);
    w.seq(reached, w_reached);
}

/// A declaration that the workflow reaches: its kind, its qualified name, a flag
/// byte, bit 0 where its digest follows and bit 1 where its package does, and
/// the host.
fn w_reached(w: &mut W, r: &Reached) {
    let Reached {
        kind,
        name,
        digest,
        provider: Provider { host, package },
    } = r;
    w.u8(*kind as u8);
    w.qn(name);
    w.u8(u8::from(digest.is_some()) | u8::from(package.is_some()) << 1);
    if let Some(d) = digest {
        w.0.extend_from_slice(d.bytes());
    }
    w.name(host);
    if let Some(p) = package {
        w.str(p);
    }
}

fn w_step(w: &mut W, step: &Step) {
    let Step { name, value } = step;
    w.name(name);
    match value {
        StepValue::Always(action) => {
            w.u8(0);
            w_action(w, action);
        }
        StepValue::If {
            condition,
            then,
            otherwise,
        } => {
            w.u8(1);
            w.u8(u8::from(otherwise.is_some()));
            w_logic(w, condition);
            w_branch(w, then);
            if let Some(b) = otherwise {
                w_branch(w, b);
            }
        }
    }
}

fn w_branch(w: &mut W, branch: &Branch) {
    match branch {
        Branch::Action(action) => w_action(w, action),
        Branch::Earlier(path) => {
            w.u8(2);
            w_strs(w, path.names());
        }
    }
}

fn w_action(w: &mut W, action: &Action) {
    match action {
        Action::Call(StepCall { callee, args }) => {
            w.u8(0);
            w_callee(w, callee);
            w.seq(args, w_argument);
        }
        Action::Question(QuestionDef { ty, show }) => {
            w.u8(1);
            w_type(w, ty);
            w.u8(u8::from(show.is_some()));
            if let Some(path) = show {
                w_strs(w, path.names());
            }
            w.u8(QuestionDef::FLAGS);
        }
        Action::Program(program) => {
            w.u8(3);
            w_program(w, program);
        }
    }
}

fn w_program(w: &mut W, step: &ProgramStep) {
    let ProgramStep {
        stdin,
        commands,
        result,
    } = step;
    w.u8(ProgramStep::FLAGS);
    w.u8(u8::from(stdin.is_some()));
    if let Some(path) = stdin {
        w_strs(w, path.names());
    }
    w.seq(commands, w_command);
    match result {
        ProgramResult::Written(output) => {
            w.u8(0);
            w_output(w, output);
        }
        ProgramResult::Printed(output) => {
            w.u8(1);
            w_output(w, output);
        }
        ProgramResult::Several(outputs) => {
            w.u8(2);
            w.seq(outputs, |w, (label, output)| {
                w.name(label);
                w_output(w, output);
            });
        }
    }
}

pub(super) fn w_command(w: &mut W, command: &Command) {
    let Command {
        program,
        args,
        env,
        pass_env,
    } = command;
    w.u8(Command::FLAGS);
    w.str(program);
    w.seq(args, w_program_argument);
    w.seq(env, |w, (name, value)| {
        w.str(name);
        w_program_argument(w, value);
    });
    w_strs(w, pass_env);
}

fn w_program_argument(w: &mut W, argument: &ProgramArgument) {
    match argument {
        ProgramArgument::Text(text) => {
            w.u8(0);
            w.str(text);
        }
        ProgramArgument::Source(path) => {
            w.u8(1);
            w_strs(w, path.names());
        }
    }
}

fn w_output(w: &mut W, Output { name, ty }: &Output) {
    w.str(name);
    w_type(w, ty);
}

fn w_callee(w: &mut W, callee: &Callee) {
    w.u8(match callee {
        Callee::Function(_) => 0,
        Callee::Generic(_) => 1,
        Callee::Struct(_) => 2,
        Callee::Variant(..) => 3,
    });
    w.qn(callee.qualified_name());
    if let Callee::Variant(_, variant) = callee {
        w.name(variant);
    }
}

fn w_argument(w: &mut W, (name, argument): &(Box<str>, Argument)) {
    w.str(name);
    match argument {
        Argument::Source(path) => {
            w.u8(0);
            w_strs(w, path.names());
        }
        Argument::Constant(constant) => {
            w.u8(1);
            w_constant(w, constant);
        }
        Argument::Function(function) => {
            w.u8(2);
            w.qn(function);
        }
        Argument::Named(args) => {
            w.u8(3);
            w.seq(args, w_argument);
        }
    }
}

fn w_constant(w: &mut W, constant: &Constant) {
    match constant {
        Constant::Value { ty, value } => {
            w.u8(0);
            w_type(w, ty);
            w_literal(w, value);
        }
        Constant::Rule(rule) => {
            w.u8(1);
            w_rule(w, rule);
        }
        Constant::Calc(CalcDef { expr, ty, names }) => {
            w.u8(2);
            w.u8(u8::from(ty.is_some()) | u8::from(names.is_some()) << 1);
            w_logic(w, expr);
            if let Some(t) = ty {
                w_type(w, t);
            }
            if let Some(names) = names {
                w_strs(w, names);
            }
        }
        Constant::Each(expr) => {
            w.u8(3);
            w_logic(w, expr);
        }
        Constant::Type(ty) => {
            w.u8(4);
            w_type(w, ty);
        }
        Constant::List(items) => {
            w.u8(5);
            w.seq(items, |w, (name, item)| {
                w.u8(u8::from(name.is_some()));
                if let Some(name) = name {
                    w.str(name);
                }
                w_constant(w, item);
            });
        }
    }
}

pub(super) fn r_workflow(r: &mut R) -> Res<WorkflowDef> {
    let name = r.name()?;
    let description = r.str()?.to_owned();
    let params = r.seq(2, r_param)?;
    let f = r.flags(0b11, "workflow")?;
    let positional = if f & 1 != 0 {
        Some(r_positional(r)?)
    } else {
        None
    };
    let return_type = if f & 2 != 0 { Some(r_type(r)?) } else { None };
    Ok(WorkflowDef {
        name,
        description,
        params,
        positional,
        return_type,
        rules: r.seq(5, r_rule)?,
        steps: r.seq(3, r_step)?,
        reached: r.seq(8, r_reached)?,
    })
}

fn r_reached(r: &mut R) -> Res<Reached> {
    let kind = match r.u8()? {
        0 => ReachedKind::Type,
        1 => ReachedKind::Function,
        2 => ReachedKind::Generic,
        3 => ReachedKind::Trait,
        t => return Err(RecordError::Tag("reached", t)),
    };
    let name = r.qn()?;
    let f = r.flags(0b11, "reached")?;
    let digest = if f & 1 != 0 {
        let (d, rest) = r.b.split_first_chunk().ok_or(RecordError::Truncated)?;
        r.b = rest;
        Some(Digest(*d))
    } else {
        None
    };
    Ok(Reached {
        kind,
        name,
        digest,
        provider: Provider {
            host: r.name()?,
            package: if f & 2 != 0 {
                Some(r.str()?.into())
            } else {
                None
            },
        },
    })
}

fn r_step(r: &mut R) -> Res<Step> {
    let name = r.name()?;
    let value = match r.u8()? {
        0 => {
            let tag = r.u8()?;
            StepValue::Always(r_action(r, tag)?)
        }
        1 => {
            let f = r.flags(1, "step")?;
            StepValue::If {
                condition: r_logic(r)?,
                then: r_branch(r)?,
                otherwise: if f != 0 { Some(r_branch(r)?) } else { None },
            }
        }
        t => return Err(RecordError::Tag("step", t)),
    };
    Ok(Step { name, value })
}

fn r_branch(r: &mut R) -> Res<Branch> {
    Ok(match r.u8()? {
        2 => Branch::Earlier(r_path(r)?),
        tag => Branch::Action(r_action(r, tag)?),
    })
}

/// The action at the tag `tag`, which the caller has read.
fn r_action(r: &mut R, tag: u8) -> Res<Action> {
    Ok(match tag {
        0 => Action::Call(StepCall {
            callee: r_callee(r)?,
            args: r.seq(3, r_argument)?,
        }),
        1 => {
            let ty = r_type(r)?;
            let show = if r.flags(1, "question")? != 0 {
                Some(r_path(r)?)
            } else {
                None
            };
            r.flags(QuestionDef::FLAGS, "question")?;
            Action::Question(QuestionDef { ty, show })
        }
        3 => Action::Program(r_program(r)?),
        t => return Err(RecordError::Tag("action", t)),
    })
}

fn r_program(r: &mut R) -> Res<ProgramStep> {
    r.flags(ProgramStep::FLAGS, "program")?;
    let stdin = if r.flags(1, "program")? != 0 {
        Some(r_path(r)?)
    } else {
        None
    };
    let commands = r.seq(5, r_command)?;
    let result = match r.u8()? {
        0 => ProgramResult::Written(r_output(r)?),
        1 => ProgramResult::Printed(r_output(r)?),
        2 => ProgramResult::Several(r.seq(3, |r| Ok((r.name()?, r_output(r)?)))?),
        t => return Err(RecordError::Tag("program result", t)),
    };
    Ok(ProgramStep {
        stdin,
        commands,
        result,
    })
}

pub(super) fn r_command(r: &mut R) -> Res<Command> {
    r.flags(Command::FLAGS, "command")?;
    Ok(Command {
        program: r.str()?.into(),
        args: r.seq(2, r_program_argument)?,
        env: r.seq(3, |r| Ok((r.str()?.into(), r_program_argument(r)?)))?,
        pass_env: r.seq(1, |r| Ok(r.str()?.into()))?,
    })
}

fn r_program_argument(r: &mut R) -> Res<ProgramArgument> {
    Ok(match r.u8()? {
        0 => ProgramArgument::Text(r.str()?.into()),
        1 => ProgramArgument::Source(r_path(r)?),
        t => return Err(RecordError::Tag("program argument", t)),
    })
}

fn r_output(r: &mut R) -> Res<Output> {
    Ok(Output {
        name: r.str()?.into(),
        ty: r_type(r)?,
    })
}

fn r_callee(r: &mut R) -> Res<Callee> {
    Ok(match r.u8()? {
        0 => Callee::Function(r.qn()?),
        1 => Callee::Generic(r.qn()?),
        2 => Callee::Struct(r.qn()?),
        3 => Callee::Variant(r.qn()?, r.name()?),
        t => return Err(RecordError::Tag("callee", t)),
    })
}

fn r_argument(r: &mut R) -> Res<(Box<str>, Argument)> {
    r.deeper(|r| {
        let name = r.str()?.into();
        let argument = match r.u8()? {
            0 => Argument::Source(r_path(r)?),
            1 => Argument::Constant(r_constant(r)?),
            2 => Argument::Function(r.qn()?),
            3 => Argument::Named(r.seq(3, r_argument)?),
            t => return Err(RecordError::Tag("argument", t)),
        };
        Ok((name, argument))
    })
}

fn r_constant(r: &mut R) -> Res<Constant> {
    r.deeper(|r| {
        Ok(match r.u8()? {
            0 => Constant::Value {
                ty: r_type(r)?,
                value: r_literal(r)?,
            },
            1 => Constant::Rule(r_rule(r)?),
            2 => {
                let f = r.flags(0b11, "calculation")?;
                Constant::Calc(CalcDef {
                    expr: r_logic(r)?,
                    ty: if f & 1 != 0 { Some(r_type(r)?) } else { None },
                    names: if f & 2 != 0 {
                        Some(r.seq(1, |r| Ok(r.str()?.into()))?)
                    } else {
                        None
                    },
                })
            }
            3 => Constant::Each(r_logic(r)?),
            4 => Constant::Type(r_type(r)?),
            5 => Constant::List(r.seq(3, |r| {
                let name = if r.flags(1, "list item")? != 0 {
                    Some(r.str()?.into())
                } else {
                    None
                };
                Ok((name, r_constant(r)?))
            })?),
            t => return Err(RecordError::Tag("constant", t)),
        })
    })
}

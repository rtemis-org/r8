//! The step of programs with its constants: the text of each argument, and the
//! type of the result.

use super::super::body::program::{ReadOutput, ReadProgram, ReadResult};
use super::{ConstantSpec, Constants, For, constant_type};
use crate::access::Access;
use crate::ir::build::body::ReadArgument;
use crate::ir::build::body_fault::{BodyFault as Fault, Place};
use crate::ir::build::{character, directory, file};
use crate::ir::check::DeclError;
use crate::ir::files::format_of_name;
use crate::ir::program::{NoArgument, ProgramFault};
use crate::ir::workflow::Constant;
use crate::ir::{
    Command, Literal, Output, ProgramArgument, ProgramResult, ProgramStep, number_text,
};
use crate::metadata::ColumnKind;

impl Constants<'_> {
    pub(super) fn program<'a, V: Access<'a>>(
        &mut self,
        at: &Place,
        read: ReadProgram<'_, ConstantSpec<V>>,
        path: &str,
    ) -> Option<ProgramStep> {
        let before = self.faults.len();
        let mut commands = Vec::with_capacity(read.commands.len());
        for (k, c) in read.commands.into_iter().enumerate() {
            let path = format!("{path}/commands/{k}");
            let name = self.text(at, "R8::program", "name", c.name, &path);
            let mut args = Vec::with_capacity(c.args.len());
            for (j, a) in c.args.into_iter().enumerate() {
                args.extend(match a {
                    ReadArgument::Source(p) => Some(ProgramArgument::Source(p)),
                    ReadArgument::Constant(c) => {
                        (self.argument_text(at, c, &format!("{path}/args/{j}/text")))
                            .map(ProgramArgument::Text)
                    }
                    _ => None,
                });
            }
            commands.extend(name.map(|program| Command {
                program,
                args,
                env: Vec::new(),
                pass_env: Vec::new(),
            }));
        }
        let path = format!("{path}/result");
        let result = match read.result {
            ReadResult::Written(o) => self.output(at, o, &path).map(ProgramResult::Written),
            ReadResult::Printed(o) => self.output(at, o, &path).map(ProgramResult::Printed),
            ReadResult::Several(outputs) => {
                let read = outputs.into_iter().enumerate();
                let read = read.filter_map(|(k, (label, o))| {
                    Some((label, self.output(at, o, &format!("{path}/outputs/{k}"))?))
                });
                Some(ProgramResult::Several(read.collect()))
            }
        };
        (self.faults.len() == before).then_some(ProgramStep {
            stdin: read.stdin,
            commands,
            result: result?,
        })
    }

    fn output<'a, V: Access<'a>>(
        &mut self,
        at: &Place,
        read: ReadOutput<'_, ConstantSpec<V>>,
        path: &str,
    ) -> Option<Output> {
        let (function, param) = if read.is_directory {
            ("R8::output_directory", "must_contain")
        } else {
            ("R8::output_file", "secondary_files")
        };
        let name = self.text(at, function, "name", read.name, path);
        let stated = match read.format {
            Some(c) => Some(self.text(at, function, "format", c, path)?),
            None => None,
        };
        let mut items = Vec::with_capacity(read.items.len());
        for a in &read.items {
            if let ReadArgument::Constant(c) = a {
                items.push(String::from(self.text(at, function, param, c, path)?));
            }
        }
        let name = name?;
        let format = stated.map(String::from).or_else(|| format_of_name(&name));
        let ty = if read.is_directory {
            directory(items)
        } else {
            file(format.as_deref(), items)
        };
        match ty {
            Ok(ty) => Some(Output { name, ty }),
            Err(e) => {
                let e = DeclError::of_build(format!("{path}/type"), e);
                self.faults.push(e);
                None
            }
        }
    }

    /// The one text that the constant `c` is, for the parameter `param` of
    /// `function`.
    fn text<'a, V: Access<'a>>(
        &mut self,
        at: &Place,
        function: &str,
        param: &str,
        c: &ConstantSpec<V>,
        path: &str,
    ) -> Option<Box<str>> {
        let ty = character(None, None).ok()?;
        let of = For {
            at,
            function,
            param,
            ty: Some(&ty),
            names_columns: false,
        };
        match self.constant(of, c, &format!("{path}/{param}"))? {
            Constant::Value {
                value: Literal::Character(text),
                ..
            } => Some(text),
            _ => {
                let why = ProgramFault::NoText {
                    function: function.to_string(),
                    param: param.to_string(),
                };
                let at = at.clone();
                self.push(&format!("{path}/{param}"), Fault::Program { at, why });
                None
            }
        }
    }

    /// The text that a program gets for the constant `c`.
    fn argument_text<'a, V: Access<'a>>(
        &mut self,
        at: &Place,
        c: &ConstantSpec<V>,
        path: &str,
    ) -> Option<Box<str>> {
        let why = match c {
            ConstantSpec::Value { one: false, .. } => NoArgument::Several,
            ConstantSpec::Value {
                value, of: None, ..
            } if !value.is_absent() => {
                let kind = constant_type(*value, true).and_then(|t| ColumnKind::of(&t));
                match kind {
                    Some(ColumnKind::Character) => match value.character() {
                        Ok(text) => return Some(Box::from(&*text)),
                        Err(_) => NoArgument::Other,
                    },
                    Some(ColumnKind::Integer) => match value.integer() {
                        Ok(x) => return Some(x.to_string().into()),
                        Err(_) => NoArgument::Other,
                    },
                    Some(ColumnKind::Double) => match value.double().ok().and_then(number_text) {
                        Some(text) => return Some(text.into()),
                        None => NoArgument::NotFinite,
                    },
                    Some(ColumnKind::Logical) => match value.logical() {
                        Ok(x) => NoArgument::Logical(x),
                        Err(_) => NoArgument::Missing,
                    },
                    _ => NoArgument::Other,
                }
            }
            ConstantSpec::Value { of: None, .. } | ConstantSpec::Null => NoArgument::Missing,
            ConstantSpec::Unheld(_) | ConstantSpec::Failed { .. } => {
                let of = For {
                    at,
                    function: "R8::program",
                    param: "args",
                    ty: None,
                    names_columns: false,
                };
                self.constant(of, c, path)?;
                return None;
            }
            _ => NoArgument::Other,
        };
        let (at, why) = (at.clone(), ProgramFault::Argument(why));
        self.push(path, Fault::Program { at, why });
        None
    }
}

#[cfg(test)]
mod tests;

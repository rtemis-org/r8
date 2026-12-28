//! `program()` in the body of a workflow: the reader of its call, and of the
//! calls that stand as its `stdin`, into one step.

use super::{
    Fault, Form, Found, GivenArgument, OtherForm, ReadArgument, Reader, Requires, Site, Takes,
    Target, matched, path_of,
};
use crate::ir::FieldPath;
use crate::ir::program::{NoArgument, ProgramFault};

/// A step of programs, with the constants of the host.
#[derive(Debug, Clone, PartialEq)]
pub(crate) struct ReadProgram<'a, C> {
    pub stdin: Option<FieldPath>,
    pub commands: Vec<ReadCommand<'a, C>>,
    pub result: ReadOutput<'a, C>,
}

/// A call of `program()`.
#[derive(Debug, Clone, PartialEq)]
pub(crate) struct ReadCommand<'a, C> {
    pub name: &'a C,
    /// The arguments, each a constant or a source.
    pub args: Vec<ReadArgument<'a, C>>,
}

/// A call of `output_file()`.
#[derive(Debug, Clone, PartialEq)]
pub(crate) struct ReadOutput<'a, C> {
    pub name: &'a C,
    pub format: Option<&'a C>,
    /// The endings, each a constant.
    pub secondary_files: Vec<ReadArgument<'a, C>>,
}

/// A parameter of `program()` or `output_file()`.
fn takes(name: &'static str, required: bool) -> Takes<'static> {
    Takes {
        name,
        required,
        ty: None,
        columns_of: None,
    }
}

/// `program()`, whose last call in a pipe gives the step's `result`.
fn program_target(last: bool) -> Target<'static> {
    Target {
        callee: None,
        function: "R8::program".to_string(),
        params: vec![
            takes("name", true),
            takes("args", false),
            takes("result", last),
            takes("stdin", false),
        ],
        positional: 2,
        dots: false,
    }
}

fn output_target() -> Target<'static> {
    Target {
        callee: None,
        function: "R8::output_file".to_string(),
        params: vec![
            takes("name", true),
            takes("format", false),
            takes("secondary_files", false),
        ],
        positional: 1,
        dots: false,
    }
}

/// The items of `args`, or the one argument that stands without a list.
fn items_of<C>(a: &GivenArgument<C>) -> &[GivenArgument<C>] {
    match &a.form {
        Form::List(items, _) => items,
        _ => std::slice::from_ref(a),
    }
}

/// The arguments of the call of `program()` that `form` is.
fn program_call<C>(form: &Form<C>) -> Option<&[GivenArgument<C>]> {
    match form {
        Form::Call {
            found: Found::Program,
            args,
            ..
        } => Some(args),
        _ => None,
    }
}

impl<'a, C> Reader<'a, C> {
    /// The first phase of a call of `program()`: `stdin` holds a name or
    /// another call of `program()`, `result` a call of `output_file()`, and an
    /// argument of the program one value.
    pub(super) fn program_form(&mut self, i: usize, args: &[GivenArgument<C>], path: &str) {
        for (j, a) in args.iter().enumerate() {
            let at = format!("{path}/args/{j}/value");
            match (a.name.as_deref(), &a.form) {
                (Some("stdin"), form) => match (program_call(form), form) {
                    (Some(args), _) => self.program_form(i, args, &at),
                    (None, Form::Constant(_)) => {}
                    (None, form) if path_of(form).is_some() => {}
                    (None, form) => self.form(i, Site::Argument, form, &at),
                },
                (Some("result"), form) => match form {
                    Form::Call {
                        found: Found::OutputFile,
                        args,
                        ..
                    } => self.arguments_form(i, args, &at),
                    form => {
                        let text = matches!(form, Form::Constant(_)).then(|| a.text.clone());
                        self.program_fault(i, &at, ProgramFault::Result(text));
                    }
                },
                _ => {
                    let list = matches!(a.form, Form::List(..));
                    for (k, item) in items_of(a).iter().enumerate() {
                        let at = match list {
                            true => format!("{at}/args/{k}/value"),
                            false => at.clone(),
                        };
                        // The name of an argument of the call is no part of
                        // the list.
                        let name = item.name.as_ref().filter(|_| list);
                        self.program_argument_form(i, name, &item.form, &at);
                    }
                }
            }
        }
    }

    fn program_argument_form(&mut self, i: usize, name: Option<&String>, form: &Form<C>, at: &str) {
        let why = match form {
            _ if name.is_some() => NoArgument::Named(name.cloned().unwrap_or_default()),
            Form::Constant(_) => return,
            form if path_of(form).is_some() => return,
            Form::List(..) => NoArgument::Several,
            Form::Call {
                found: Found::OutputFile,
                ..
            } => NoArgument::Output,
            Form::Call {
                found: Found::Plain(_),
                ..
            }
            | Form::Other(OtherForm::Operator(_)) => NoArgument::Joined,
            form => return self.form(i, Site::Argument, form, at),
        };
        self.program_fault(i, at, ProgramFault::Argument(why));
    }

    fn program_fault(&mut self, i: usize, path: &str, why: ProgramFault) {
        let at = self.at(i);
        self.faults.push(path, Fault::Program { at, why });
    }

    /// The step of the call of `program()` with the arguments `args`, or
    /// `None` with its refusals.
    pub(super) fn program(
        &mut self,
        i: usize,
        args: &'a [GivenArgument<C>],
        path: &str,
    ) -> Option<ReadProgram<'a, C>> {
        let mut calls = vec![args];
        while let Some(earlier) = (calls[calls.len() - 1].iter())
            .filter(|a| a.name.as_deref() == Some("stdin"))
            .find_map(|a| program_call(&a.form))
        {
            calls.push(earlier);
        }
        calls.reverse();
        let before = self.faults.0.len();
        let (mut commands, mut stdin, mut result) = (Vec::new(), None, None);
        for (k, args) in calls.iter().copied().enumerate() {
            let last = k + 1 == calls.len();
            let t = program_target(last);
            let at = format!("{path}/commands/{k}");
            let (mut name, mut given) = (None, Vec::new());
            for (param, j) in matched(&t, &self.at(i), args, &at, None, &mut self.faults) {
                let a = &args[j];
                match &*param {
                    "name" => name = self.constant_of(i, &t, &param, &a.form, &at),
                    "args" => given = self.program_arguments(i, items_of(a), &at),
                    "stdin" => match (program_call(&a.form), path_of(&a.form)) {
                        (Some(_), _) => {}
                        (None, Some(names)) => {
                            stdin = self.source(i, &a.form, &names, &format!("{path}/stdin"));
                        }
                        (None, None) => {
                            let fault = Fault::Kind {
                                at: self.at(i),
                                function: t.function.clone(),
                                param,
                                takes: Requires::Words(
                                    "a file that a parameter or an earlier step gives, or a program",
                                ),
                                given: "a constant",
                            };
                            self.faults.push(&format!("{path}/stdin"), fault);
                        }
                    },
                    _ if !last => {
                        self.program_fault(i, &at, ProgramFault::EarlierResult);
                    }
                    _ => {
                        if let Form::Call { args, .. } = &a.form {
                            result = self.output(i, args, &format!("{path}/result"));
                        }
                    }
                }
            }
            commands.extend(name.map(|name| ReadCommand { name, args: given }));
        }
        (self.faults.0.len() == before).then_some(ReadProgram {
            stdin,
            commands,
            result: result?,
        })
    }

    fn program_arguments(
        &mut self,
        i: usize,
        items: &'a [GivenArgument<C>],
        path: &str,
    ) -> Vec<ReadArgument<'a, C>> {
        let mut out = Vec::with_capacity(items.len());
        for (j, item) in items.iter().enumerate() {
            let path = format!("{path}/args/{j}/value");
            out.extend(match &item.form {
                Form::Constant(c) => Some(ReadArgument::Constant(c)),
                form => path_of(form)
                    .and_then(|names| self.source(i, form, &names, &path))
                    .map(ReadArgument::Source),
            });
        }
        out
    }

    fn output(
        &mut self,
        i: usize,
        args: &'a [GivenArgument<C>],
        path: &str,
    ) -> Option<ReadOutput<'a, C>> {
        let t = output_target();
        let (mut name, mut format, mut secondary_files) = (None, None, Vec::new());
        for (param, j) in matched(&t, &self.at(i), args, path, None, &mut self.faults) {
            let a = &args[j];
            match &*param {
                "name" => name = self.constant_of(i, &t, &param, &a.form, path),
                "format" => format = self.constant_of(i, &t, &param, &a.form, path),
                _ => {
                    let items = self.items(i, &param, items_of(a), path);
                    secondary_files = items?.into_iter().map(|(_, a)| a).collect();
                }
            }
        }
        Some(ReadOutput {
            name: name?,
            format,
            secondary_files,
        })
    }

    /// The constant that `form` is, for the parameter `param` of `t`, which r8
    /// reads before the workflow runs.
    fn constant_of(
        &mut self,
        i: usize,
        t: &Target<'_>,
        param: &str,
        form: &'a Form<C>,
        path: &str,
    ) -> Option<&'a C> {
        if let Form::Constant(c) = form {
            return Some(c);
        }
        let fault = Fault::Kind {
            at: self.at(i),
            function: t.function.clone(),
            param: param.to_string(),
            takes: Requires::Words("a constant text"),
            given: match form {
                Form::List(..) => "a list",
                _ => "a value of the workflow",
            },
        };
        self.faults.push(&format!("{path}/{param}"), fault);
        None
    }
}

#[cfg(test)]
mod tests;

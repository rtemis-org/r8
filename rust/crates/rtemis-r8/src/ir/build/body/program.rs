//! `program()` in the body of a workflow: the reader of its call, and of the
//! calls that stand as its `stdin`, into one step.

use super::{
    Fault, Form, Found, GivenArgument, OtherForm, ReadArgument, Reader, Requires, Site, Takes,
    Target, matched, path_of,
};
use crate::ir::FieldPath;
use crate::ir::program::{NoArgument, ProgramFault};
use crate::name::Name;

/// A step of programs, with the constants of the host.
#[derive(Debug, Clone, PartialEq)]
pub(crate) struct ReadProgram<'a, C> {
    pub stdin: Option<FieldPath>,
    pub commands: Vec<ReadCommand<'a, C>>,
    pub result: ReadResult<'a, C>,
}

/// What the last program gives.
#[derive(Debug, Clone, PartialEq)]
pub(crate) enum ReadResult<'a, C> {
    Written(ReadOutput<'a, C>),
    Printed(ReadOutput<'a, C>),
    Several(Vec<(Name, ReadOutput<'a, C>)>),
}

/// A call of `program()`.
#[derive(Debug, Clone, PartialEq)]
pub(crate) struct ReadCommand<'a, C> {
    pub name: &'a C,
    /// The arguments, each a constant or a source.
    pub args: Vec<ReadArgument<'a, C>>,
    /// The variables that the call sets, each a constant or a source.
    pub env: Vec<(&'a str, ReadArgument<'a, C>)>,
    /// The names of the variables that the program gets, each a constant.
    pub pass_env: Vec<ReadArgument<'a, C>>,
}

/// A call of `output_file()` or `output_directory()`.
#[derive(Debug, Clone, PartialEq)]
pub(crate) struct ReadOutput<'a, C> {
    pub is_directory: bool,
    pub name: &'a C,
    pub format: Option<&'a C>,
    /// The endings of the secondary files, or the paths that the directory must
    /// contain, each a constant.
    pub items: Vec<ReadArgument<'a, C>>,
}

/// A parameter of `program()`, `output_file()`, or `output_directory()`.
fn takes(name: &'static str, required: bool) -> Takes<'static> {
    Takes {
        name,
        required,
        ty: None,
        columns_of: None,
    }
}

fn program_target() -> Target<'static> {
    Target {
        callee: None,
        function: "R8::program".to_string(),
        params: vec![
            takes("name", true),
            takes("args", false),
            takes("result", false),
            takes("stdout", false),
            takes("stdin", false),
            takes("env", false),
            takes("pass_env", false),
        ],
        positional: 2,
        dots: false,
    }
}

fn output_target(is_directory: bool) -> Target<'static> {
    let (function, optional): (_, &[_]) = if is_directory {
        ("R8::output_directory", &["must_contain"])
    } else {
        ("R8::output_file", &["format", "secondary_files"])
    };
    let optional = optional.iter().map(|p| takes(p, false));
    Target {
        callee: None,
        function: function.to_string(),
        params: std::iter::once(takes("name", true))
            .chain(optional)
            .collect(),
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

/// Whether `form` is a call of `output_directory()`, with its arguments, or of
/// `output_file()`; `None` for another form.
pub(super) fn output_call<C>(form: &Form<C>) -> Option<(bool, &[GivenArgument<C>])> {
    match form {
        Form::Call {
            found: found @ (Found::OutputFile | Found::OutputDirectory),
            args,
            ..
        } => Some((*found == Found::OutputDirectory, args)),
        _ => None,
    }
}

impl<'a, C> Reader<'a, C> {
    /// The first phase of a call of `program()`: `stdin` holds a name or
    /// another call of `program()`, `result` and `stdout` name what the step
    /// gives, and an argument of the program is one value.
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
                (Some("result"), Form::List(items, _)) => {
                    for (k, item) in items.iter().enumerate() {
                        self.output_form(i, "result", item, &format!("{at}/args/{k}/value"));
                    }
                }
                (Some(param @ ("result" | "stdout")), _) => self.output_form(i, param, a, &at),
                (Some("env"), Form::List(items, _)) => {
                    for (k, item) in items.iter().enumerate() {
                        let at = format!("{at}/args/{k}/value");
                        match item.name.clone() {
                            Some(name) => self.value_form(i, Some(name), &item.form, &at),
                            None => {
                                let why = ProgramFault::VariableUnnamed(item.text.clone());
                                self.program_fault(i, &at, why);
                            }
                        }
                    }
                }
                (Some("pass_env"), Form::List(items, _)) => self.arguments_form(i, items, &at),
                (Some("env" | "pass_env"), Form::Constant(_)) => {}
                _ => {
                    let list = matches!(a.form, Form::List(..));
                    for (k, item) in items_of(a).iter().enumerate() {
                        let at = match list {
                            true => format!("{at}/args/{k}/value"),
                            false => at.clone(),
                        };
                        // The name of an argument of the call is no part of
                        // the list.
                        match item.name.clone().filter(|_| list) {
                            Some(name) => {
                                let why = ProgramFault::Argument(NoArgument::Named(name));
                                self.program_fault(i, &at, why);
                            }
                            None => self.value_form(i, None, &item.form, &at),
                        }
                    }
                }
            }
        }
    }

    fn output_form(&mut self, i: usize, param: &str, a: &GivenArgument<C>, at: &str) {
        if let Some((_, args)) = output_call(&a.form) {
            return self.arguments_form(i, args, at);
        }
        let why = ProgramFault::Result {
            param: a.name.as_deref().unwrap_or(param).to_string(),
            given: matches!(a.form, Form::Constant(_)).then(|| a.text.clone()),
        };
        self.program_fault(i, at, why);
    }

    /// An argument of a program, or the value of `variable`.
    fn value_form(&mut self, i: usize, variable: Option<String>, form: &Form<C>, at: &str) {
        let why = match form {
            Form::Constant(_) => return,
            form if path_of(form).is_some() => return,
            Form::List(..) => NoArgument::Several,
            form if output_call(form).is_some() => NoArgument::Output {
                is_directory: output_call(form).is_some_and(|(d, _)| d),
            },
            Form::Call {
                found: Found::Plain(_),
                ..
            }
            | Form::Other(OtherForm::Operator(_)) => NoArgument::Joined,
            form => return self.form(i, Site::Argument, form, at),
        };
        self.program_fault(i, at, ProgramFault::of_value(variable, why));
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
            let t = program_target();
            let at = format!("{path}/commands/{k}");
            let of_command = self.faults.0.len();
            let (mut name, mut given, mut outputs) = (None, Vec::new(), Vec::new());
            let (mut env, mut pass_env) = (Vec::new(), Vec::new());
            for (param, j) in matched(&t, &self.at(i), args, &at, None, &mut self.faults) {
                let a = &args[j];
                match &*param {
                    "name" => name = self.constant_of(i, &t, &param, &a.form, &at),
                    "args" => given = self.program_arguments(i, items_of(a), &at),
                    "env" => env = self.variables(i, &t, &a.form, &at),
                    "pass_env" => {
                        let items = self.items(i, &param, items_of(a), &format!("{at}/pass_env"));
                        pass_env = items.unwrap_or_default().into_iter().map(|p| p.1).collect();
                    }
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
                                given: "a constant".into(),
                            };
                            self.faults.push(&format!("{path}/stdin"), fault);
                        }
                    },
                    _ if !last => {
                        self.program_fault(i, &at, ProgramFault::EarlierResult(param));
                    }
                    _ => outputs.push((param, &a.form)),
                }
            }
            match outputs[..] {
                [(ref param, form)] => {
                    result = self.result(i, param == "stdout", form, &format!("{path}/result"));
                }
                [] if last && self.faults.0.len() == of_command => {
                    self.program_fault(i, &at, ProgramFault::NoOutput);
                }
                [] => {}
                _ => self.program_fault(i, &at, ProgramFault::TwoOutputs),
            }
            commands.extend(name.map(|name| ReadCommand {
                name,
                args: given,
                env,
                pass_env,
            }));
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
            let path = format!("{path}/args/{j}/path");
            out.extend(self.program_value(i, &item.form, &path));
        }
        out
    }

    /// The constant or the source that `form` is; the first phase refuses
    /// another form.
    fn program_value(
        &mut self,
        i: usize,
        form: &'a Form<C>,
        path: &str,
    ) -> Option<ReadArgument<'a, C>> {
        match form {
            Form::Constant(c) => Some(ReadArgument::Constant(c)),
            form => path_of(form)
                .and_then(|names| self.source(i, form, &names, path))
                .map(ReadArgument::Source),
        }
    }

    /// The variables of `env`, in the order of the bytes of their names.
    fn variables(
        &mut self,
        i: usize,
        t: &Target<'_>,
        form: &'a Form<C>,
        path: &str,
    ) -> Vec<(&'a str, ReadArgument<'a, C>)> {
        let Form::List(items, _) = form else {
            let fault = Fault::Kind {
                at: self.at(i),
                function: t.function.clone(),
                param: "env".to_string(),
                takes: Requires::Words("a list of values, each with the name of a variable"),
                given: "one value".into(),
            };
            self.faults.push(&format!("{path}/env"), fault);
            return Vec::new();
        };
        let mut named: Vec<_> = (items.iter())
            .filter_map(|item| Some((item.name.as_deref()?, &item.form)))
            .collect();
        named.sort_by_key(|(name, _)| *name);
        (named.into_iter().enumerate())
            .filter_map(|(j, (name, form))| {
                let path = format!("{path}/env/{j}/value/path");
                Some((name, self.program_value(i, form, &path)?))
            })
            .collect()
    }

    /// The value `form` of `result`, or of `stdout` where `printed` holds.
    fn result(
        &mut self,
        i: usize,
        printed: bool,
        form: &'a Form<C>,
        path: &str,
    ) -> Option<ReadResult<'a, C>> {
        let Form::List(items, _) = form else {
            let output = self.output(i, form, path)?;
            return Some(if printed {
                ReadResult::Printed(output)
            } else {
                ReadResult::Written(output)
            });
        };
        let mut out = Vec::with_capacity(items.len());
        for (k, item) in items.iter().enumerate() {
            let path = format!("{path}/outputs/{k}");
            let label = match item.name.as_deref().map(Name::new) {
                Some(Ok(label)) => Some(label),
                Some(Err(error)) => {
                    let why = ProgramFault::Label(error);
                    self.program_fault(i, &format!("{path}/label"), why);
                    None
                }
                None => {
                    let why = ProgramFault::Unlabeled(item.text.clone());
                    self.program_fault(i, &format!("{path}/label"), why);
                    None
                }
            };
            let output = self.output(i, &item.form, &path);
            out.extend(label.zip(output));
        }
        Some(ReadResult::Several(out))
    }

    pub(super) fn output(
        &mut self,
        i: usize,
        form: &'a Form<C>,
        path: &str,
    ) -> Option<ReadOutput<'a, C>> {
        // The first phase refuses another form.
        let (is_directory, args) = output_call(form)?;
        let t = output_target(is_directory);
        let (mut name, mut format, mut listed) = (None, None, Vec::new());
        for (param, j) in matched(&t, &self.at(i), args, path, None, &mut self.faults) {
            let a = &args[j];
            match &*param {
                "name" => name = self.constant_of(i, &t, &param, &a.form, path),
                "format" => format = self.constant_of(i, &t, &param, &a.form, path),
                _ => {
                    let items = self.items(i, &param, items_of(a), path);
                    listed = items?.into_iter().map(|(_, a)| a).collect();
                }
            }
        }
        Some(ReadOutput {
            is_directory,
            name: name?,
            format,
            items: listed,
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
            takes: Requires::Words("a constant string"),
            given: match form {
                Form::List(..) => "a list",
                _ => "a value of the workflow",
            }
            .into(),
        };
        self.faults.push(&format!("{path}/{param}"), fault);
        None
    }
}

#[cfg(test)]
mod tests;

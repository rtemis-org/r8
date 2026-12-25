//! The refusals of a workflow's body ([`super::body`]): what a line holds,
//! with its code and its sentence.

use crate::diagnostic::call::{assign, call, elided, short_name, source, suggested};
use crate::diagnostic::call::{member, typed_function, variable};
use crate::ir::decl_error::name_sentence;
use crate::name::{Name, NameError};
use crate::problem::Syntax;

use super::body::OtherForm;

/// A line of the body, as a message names it: by its step, or by its number
/// where it has none.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) struct Place {
    /// The line's number, from 1.
    pub line: usize,
    /// The name of its step.
    pub name: Option<String>,
}

impl Place {
    fn text(&self, s: &dyn Syntax) -> String {
        match &self.name {
            Some(n) => format!("step {}", s.name(n)),
            None => format!("line {}", self.line),
        }
    }
}

/// The part of a line that a form stands in.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum Site {
    /// The whole value of the step.
    Step,
    /// A side of its condition.
    Branch,
    /// An argument of its call.
    Argument,
}

/// A form that its site does not take.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) enum Misplaced {
    /// A call of this function, inside another expression.
    Call(String),
    /// A parameter or a step alone, by the names of its path.
    Alias(Vec<String>),
    /// A constant.
    Constant,
    /// A condition.
    Condition,
    /// Lines in a block.
    Block,
    /// A construct of the host's language.
    Other(OtherForm),
}

/// Why a step cannot call what its line names.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) enum NoStep {
    /// The name names nothing, or a function that the registry lacks.
    Undeclared,
    /// A function without types, with its parameters and their defaults.
    Plain(Vec<(String, Option<String>)>),
    /// A typed function or a generic that states no return type.
    NoReturnType,
    /// A workflow.
    Workflow,
    /// A table type.
    TableType,
    /// An enum, whose variants have the constructors.
    Enum,
    /// An object that is no function.
    NoFunction,
}

/// A refusal of a workflow's body.
#[derive(Debug, Clone, PartialEq)]
pub(crate) enum BodyFault {
    /// A body without a line.
    Empty,
    /// A line whose value has no name, with a name that is free and the
    /// line's text.
    Unnamed {
        at: Place,
        free: String,
        text: String,
    },
    /// A form that its site does not take.
    Form {
        at: Place,
        site: Site,
        found: Misplaced,
    },
    /// A step's name that is no name.
    NameInvalid { at: Place, error: NameError },
    /// The name of an earlier step, that of the line `first`.
    NameRepeated {
        line: usize,
        name: String,
        first: usize,
    },
    /// The name of a parameter.
    NameOfParameter { line: usize, name: String },
    /// A step that calls `function`, as the line writes it, which no step can.
    Callee {
        at: Place,
        function: String,
        why: NoStep,
    },
}

/// The call `f()` of the qualified name `function`, as code in `s`.
fn called(function: &str, s: &dyn Syntax) -> String {
    format!("`{}`", s.call(&call(function, &[])))
}

/// `code` where it is one short line, `None` otherwise.
fn short(code: String) -> Option<String> {
    (!code.contains('\n') && code.chars().count() <= 80).then_some(code)
}

impl Misplaced {
    /// `(syntax) -> (what the site holds, what to write in its place)`.
    fn words(&self, s: &dyn Syntax) -> (String, String) {
        let (found, fix) = match self {
            Misplaced::Call(f) => {
                return (
                    format!("a call of `{f}()` inside another expression"),
                    format!("give the call of `{f}()` a line of its own, and write its name here"),
                );
            }
            Misplaced::Alias(path) => {
                let first = variable(path.first().map_or("", String::as_str));
                let path = (path.iter().skip(1)).fold(first, |x, n| member(x, n));
                let path = s.call(&path);
                return (
                    format!("`{path}` alone"),
                    format!("read `{path}` itself in the lines after it"),
                );
            }
            Misplaced::Other(OtherForm::Operator(op)) => {
                return (
                    format!("an expression with `{op}`"),
                    "compute it in a typed function, and call that function here".to_string(),
                );
            }
            Misplaced::Other(OtherForm::Loop) => {
                let map = called("R8::map", s);
                return (
                    "a loop".to_string(),
                    format!("use {map} to call a function for each item"),
                );
            }
            Misplaced::Other(OtherForm::Index) => {
                let field = s.call(&member(variable("x"), "name"));
                return (
                    "an index".to_string(),
                    format!(
                        "read a field by its name, as `{field}`, or take the part in a typed function"
                    ),
                );
            }
            Misplaced::Constant => ("a constant", "write the constant in the call that reads it"),
            Misplaced::Condition => (
                "a condition",
                "give the condition a line of its own, and write its name here",
            ),
            Misplaced::Block => (
                "a block of lines",
                "write each call as a line of its own, under its own condition where it has one",
            ),
            Misplaced::Other(OtherForm::Pipe) => (
                "a pipe",
                "give each call of the pipe a line of its own, which reads the step before it",
            ),
            Misplaced::Other(OtherForm::Function) => (
                "a function",
                "declare the function with new_function() before the workflow",
            ),
            Misplaced::Other(OtherForm::Return) => (
                "a call of `return()`",
                "leave `return()` out: the last line gives the result of the workflow",
            ),
            Misplaced::Other(OtherForm::Replacement) => (
                "a change of a part of a value",
                "call a function that returns the changed value, and give that value a new name",
            ),
            Misplaced::Other(OtherForm::EmptyArgument) => {
                ("an empty one", "remove the comma that nothing follows")
            }
        };
        (found.to_string(), fix.to_string())
    }
}

impl NoStep {
    /// `(function, syntax) -> (what the function is, what to do)`.
    fn words(&self, function: &str, s: &dyn Syntax) -> (&'static str, String) {
        match self {
            NoStep::Undeclared => (
                "which is not declared",
                "declare it with new_function() before the workflow".to_string(),
            ),
            NoStep::Plain(params) => {
                let words = "declare it as a typed function";
                let declared = short_name(function);
                // The function of a package is called in the body; that of a
                // script gives its own body to the declaration.
                let body = if declared == function {
                    "...".to_string()
                } else {
                    let names: Vec<&str> = params.iter().map(|p| p.0.as_str()).collect();
                    format!("{function}({})", names.join(", "))
                };
                let params: Vec<_> = (params.iter())
                    .map(|(n, d)| (n.clone(), elided(), d.clone()))
                    .collect();
                let code = suggested(typed_function(declared, &params, &body, elided()));
                let fix = match code {
                    Some(c) => format!("{words}, with its types: `{}`", s.call_line(&c)),
                    None => format!("{words} with new_function()"),
                };
                ("which is a function without types", fix)
            }
            NoStep::NoReturnType => (
                "which states no `return_type`",
                "add `return_type` to its declaration".to_string(),
            ),
            NoStep::Workflow => (
                "which is a workflow",
                "write the lines of that workflow here".to_string(),
            ),
            NoStep::TableType => (
                "which is a table type",
                "declare a function with new_function() that returns the table".to_string(),
            ),
            NoStep::Enum => (
                "which is an enum",
                "call the constructor of one of its variants".to_string(),
            ),
            NoStep::NoFunction => (
                "which is not a function",
                "give the name of a function declared with new_function()".to_string(),
            ),
        }
    }
}

impl BodyFault {
    /// The code of the refusal, by the phase that finds it.
    pub(crate) fn code(&self) -> &'static str {
        use BodyFault as B;
        match self {
            B::Empty | B::Unnamed { .. } | B::Form { .. } => "workflow_form",
            B::NameInvalid { .. } | B::NameRepeated { .. } | B::NameOfParameter { .. } => {
                "workflow_step_name"
            }
            B::Callee { .. } => "workflow_callee",
        }
    }

    /// The sentence of the refusal in the syntax `s`.
    pub(crate) fn sentence(&self, s: &dyn Syntax) -> String {
        use BodyFault as B;
        match self {
            B::Empty => {
                let line = assign("result", call("f", &[("", variable("x"))]));
                format!(
                    "the body of the workflow must hold at least one line, such as `{}`",
                    s.call(&line)
                )
            }
            B::Unnamed { at, free, text } => {
                let line = short(s.call(&assign(free, source(text))))
                    .unwrap_or_else(|| s.call(&assign(free, elided())));
                format!("{} must give its value a name: `{line}`", at.text(s))
            }
            B::Form { at, site, found } => {
                let at = at.text(s);
                let requirement = match site {
                    Site::Step => format!("{at} must be one call"),
                    Site::Branch => {
                        format!(
                            "each side of the condition of {at} must be one call or an earlier step"
                        )
                    }
                    Site::Argument => format!(
                        "each argument of {at} must be a parameter, an earlier step, a field of one, or a constant"
                    ),
                };
                let (found, fix) = found.words(s);
                format!("{requirement}, not {found}; {fix}")
            }
            B::NameInvalid { at, error } => {
                let other = (at.name.as_deref())
                    .map(|n| n.replace('.', "_"))
                    .filter(|n| Name::new(n.as_str()).is_ok())
                    .map(|n| format!(", such as {}", s.name(&n)));
                format!(
                    "{}; choose another name{}",
                    name_sentence(error, "step name"),
                    other.unwrap_or_default()
                )
            }
            B::NameRepeated { line, name, first } => format!(
                "line {line} must have a name of its own, not {}, the name of line {first}; choose another name, and read it in the lines after",
                s.name(name)
            ),
            B::NameOfParameter { line, name } => format!(
                "line {line} must have a name of its own, not {}, the name of a parameter; choose another name, and read it in the lines after",
                s.name(name)
            ),
            B::Callee { at, function, why } => {
                let (is, fix) = why.words(function, s);
                let shown = match why {
                    NoStep::NoFunction | NoStep::TableType | NoStep::Enum => s.name(function),
                    _ => format!("`{function}()`"),
                };
                format!(
                    "{} must call a typed function, a generic, or a constructor, not {shown}, {is}; {fix}",
                    at.text(s)
                )
            }
        }
    }
}

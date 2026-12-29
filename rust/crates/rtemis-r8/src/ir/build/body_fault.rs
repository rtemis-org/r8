//! The refusals of a workflow's body ([`super::body`]): what a line holds,
//! with its code and its sentence.

use std::borrow::Cow;

use crate::command_line::answer;
use crate::diagnostic::call::{CallExpr, assign, call, elided, short_name, source, suggested};
use crate::diagnostic::call::{member, typed_function, variable};
use crate::diagnostic::messages::string_literal;
use crate::diagnostic::relations::{Relation, Unmatched, unmatched_received};
use crate::diagnostic::{Received, Refusal};
use crate::ir::decl_error::name_sentence;
use crate::ir::program::{example_program, is_file_name};
use crate::ir::{FieldPath, FieldType, Logic, ProgramFault, ProgramInput};
use crate::name::{Name, NameError, QualifiedName, nearest, nearest_clause};
use crate::problem::{Syntax, and_list, listed_names, or_list};
use crate::rules::TypeLookup;

use super::body::OtherForm;
use super::produced::{MapOver, Misfit};
use super::source_fit::NoOperand;
use super::workflow::UnheldConstant;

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
            None => format!("step {}", self.line),
        }
    }
}

/// The part of a line that a form stands in.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum Site {
    /// The whole value of the step.
    Step,
    /// What its condition gives a value, for an `if` with an `else` or without.
    Branch { otherwise: bool },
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
    /// A block of this number of lines: zero, or more than one.
    Block(usize),
    /// An assignment of this name in a block.
    Assignment(String),
    /// A construct of the host's language.
    Other(OtherForm),
}

/// Why a step cannot call what its line names.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) enum NoStep {
    /// The name names nothing, or a function that the registry lacks, with the
    /// qualified names of the declared ones, of which a message suggests the
    /// nearest.
    Undeclared(Vec<String>),
    /// A function without types, with its parameters and their defaults.
    Plain(Vec<(String, Option<String>)>),
    /// A typed function or a generic that states no return type.
    NoReturnType,
    /// A workflow.
    Workflow,
    /// `program()`, given as the function of `map`.
    Program,
    /// `output_file()`.
    OutputFile,
    /// `output_directory()`.
    OutputDirectory,
    /// `system()`, with the line that it gives where that is a constant.
    System(Option<String>),
    /// A table type.
    TableType,
    /// An enum, by the code of its first variant with a constructor, or `None`
    /// where each variant is a value.
    Enum(Option<String>),
    /// An object that is no function.
    NoFunction,
    /// A function of the host's own.
    HostFunction,
    /// A function that `map` does not call for each item: a generic or a
    /// constructor.
    NotMapped,
}

impl NoStep {
    /// The reason for the argument `f` of `map`, which takes a function alone:
    /// it suggests no generic and no constructor.
    pub(super) fn of_mapped(mut self, lookup: &dyn TypeLookup) -> NoStep {
        if let NoStep::Undeclared(names) = &mut self {
            names.retain(|n| {
                QualifiedName::parse(n).is_ok_and(|q| lookup.function_of(&q).is_some())
            });
        }
        self
    }
}

/// The name of a function in a refusal.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) enum Written {
    /// As the host's code writes it.
    Host(String),
    /// The qualified name that the declaration holds.
    Qualified(String),
}

impl Written {
    fn text(&self, s: &dyn Syntax) -> String {
        match self {
            Written::Host(text) => text.clone(),
            Written::Qualified(q) => bare(&s.function(q)).to_string(),
        }
    }
}

/// The function's name in `call`, its call without arguments.
fn bare(call: &str) -> &str {
    call.strip_suffix("()").unwrap_or(call)
}

/// What stands in the place of a file.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) enum PathOfFile {
    /// A path, with a name that no parameter of the workflow has.
    Constant { path: String, free: &'static str },
    /// A parameter that is a string.
    Param(String),
}

/// What stands in the place of the name of a file that a step writes.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) enum NameOfFile {
    /// A path in double quotes.
    Path(String),
    /// A parameter or an earlier step.
    Source(String),
    /// A name in `output_file()` that holds a folder or is no name.
    Folder(String),
    /// `output_file()` with an argument beside the name.
    Further,
}

/// What an argument must be.
#[derive(Debug, Clone, PartialEq)]
pub(crate) enum Requires {
    Words(&'static str),
    /// A value of the parameter's type.
    Type(Box<FieldType>),
}

impl Requires {
    fn text(&self, s: &dyn Syntax) -> String {
        match self {
            Requires::Words(w) => (*w).to_string(),
            Requires::Type(t) => {
                format!("a value of type {}", crate::ir::notation::notation(t, s))
            }
        }
    }
}

/// The type `t` as a refusal names it: "integer"; a type of objects by the
/// relation that they have to it.
fn type_words(t: &FieldType, s: &dyn Syntax) -> String {
    match t {
        // r8's text has one kind of table.
        FieldType::Dyn { r#trait }
            if s.has_type_text() && r#trait.to_string() == crate::ir::dispatch::TABLE =>
        {
            "a table".to_string()
        }
        FieldType::Dyn { r#trait } => {
            crate::diagnostic::facts::implementor_expected(&r#trait.to_string())
        }
        FieldType::Subtype { of } => format!("`{of}` or a struct that extends it"),
        FieldType::Table { .. } | FieldType::TableOf { .. } => "a data frame".to_string(),
        t => crate::ir::notation::notation(t, s),
    }
}

/// Why a constant is none that a workflow holds.
#[derive(Debug, Clone, PartialEq)]
pub(crate) enum ConstantFault {
    /// A value of the host that no constant holds.
    Unheld(UnheldConstant),
    /// The host's null, for a parameter of this type.
    Null(Option<Box<FieldType>>),
    /// A vector of elements of these kinds, which the host coerces to one.
    Mixed(Vec<&'static str>),
    /// An expression whose evaluation fails, with the host's message.
    Failed { text: String, condition: String },
    /// A value of no kind that states a type, at a parameter without a type, in
    /// the host's terms.
    Untyped(Box<Received>),
    /// A value of the type `ty`, or that holds one, whose field `field` is
    /// `sensitive`.
    Sensitive { ty: QualifiedName, field: String },
    /// A value of this many bytes in its stored form.
    Size(usize),
}

impl ConstantFault {
    /// `(parameter, syntax) -> (requirement, what was given, what to do)`.
    fn words(&self, param: &str, s: &dyn Syntax) -> (String, String, String) {
        let constant = || "a constant".to_string();
        let as_parameter = |what: &str| format!("make {what} a parameter of the workflow");
        match self {
            ConstantFault::Unheld(UnheldConstant::Function) => (
                constant(),
                "not a function".into(),
                as_parameter("the function"),
            ),
            ConstantFault::Unheld(UnheldConstant::Table) => {
                (constant(), "not a table".into(), as_parameter("the table"))
            }
            ConstantFault::Unheld(UnheldConstant::Object(class)) => (
                constant(),
                format!("not an object of class `{class}`"),
                as_parameter("the object"),
            ),
            ConstantFault::Unheld(UnheldConstant::Reads(name)) => (
                constant(),
                format!(
                    "not an expression that reads {}, which has no value until the workflow runs",
                    s.name(name)
                ),
                "write the value itself, or add a step that computes it with a typed function"
                    .into(),
            ),
            ConstantFault::Null(ty) => (
                ty.as_ref()
                    .map_or("a value".to_string(), |t| Requires::Type(t.clone()).text(s)),
                format!("not {}", s.call(&CallExpr::Nothing)),
                format!("give a value, or leave {param} out where it has a default"),
            ),
            ConstantFault::Mixed(kinds) => {
                let kinds: Vec<String> = kinds.iter().map(|k| k.to_string()).collect();
                (
                    "values of one kind".into(),
                    format!("not {} together", and_list(&kinds)),
                    "write each value in the same kind".into(),
                )
            }
            ConstantFault::Failed { text, condition } => {
                let text = crate::message::cut_text(text, 40);
                let condition = condition.trim_end().trim_end_matches('.');
                (
                    constant(),
                    format!("but `{text}` failed: {condition}"),
                    format!("correct `{text}`, or {}", as_parameter("its value")),
                )
            }
            ConstantFault::Untyped(received) => (
                "a logical, a number, a string, a date, a date-time, or a factor".into(),
                format!("not {}", received.words(s)),
                as_parameter("the value"),
            ),
            ConstantFault::Sensitive { ty, field } => (
                "a constant without a sensitive field".into(),
                format!("not a value with the field {} of `{ty}`", s.name(field)),
                as_parameter("the value"),
            ),
            ConstantFault::Size(bytes) => (
                "a constant of at most 64 KiB".into(),
                format!(
                    "not one of {} KiB",
                    crate::message::group_digits(bytes.div_ceil(1024) as u64)
                ),
                as_parameter("the value"),
            ),
        }
    }
}

/// Why a name that a line reads gives no value.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) enum NoSource {
    /// The line's own step.
    Itself,
    /// The step of a later line.
    Later,
    /// No parameter and no step, with the nearest name that the line can read.
    Unknown(Option<String>),
    /// An object of the host outside the workflow.
    Outside,
    /// A value of the host's session, which no step reads.
    Session,
    /// A function.
    Function,
}

/// A side of an `if`, as a message names it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum IfSide {
    /// The value after `if`.
    Then,
    /// The value after `else`.
    Otherwise,
}

/// A value that a line reads, with the type that does not fit there.
#[derive(Debug, Clone, PartialEq)]
pub(crate) struct Given {
    /// The names of the path of a parameter or a step.
    pub path: Vec<String>,
    /// Whether the first of them is a parameter of the workflow.
    pub is_param: bool,
    /// The type of the value, or of its items where the line reads each of them.
    pub ty: FieldType,
    /// The side of the step's `if` that gives a value of the type, where the
    /// other gives one of another type.
    pub side: Option<IfSide>,
}

impl Given {
    /// The value as a message names it: "step `a`", "`file`", or "`a$mg`".
    fn name(&self, s: &dyn Syntax) -> String {
        let step = if self.is_step() { "step " } else { "" };
        format!("{step}`{}`", path_text(&self.path, s))
    }

    /// Whether the value is a whole step, no parameter and no field.
    fn is_step(&self) -> bool {
        self.path.len() == 1 && !self.is_param
    }

    /// What gives the value, after the name of its type: "step `a` gives", "the
    /// `else` part of step `a` gives", or "`file` holds".
    fn giver(&self, s: &dyn Syntax) -> String {
        format!("{} {}", self.part_of(&self.name(s)), self.verb())
    }

    /// `name`, or the part of the `if` in it that gives the value.
    fn part_of(&self, name: &str) -> String {
        match self.side {
            Some(IfSide::Then) => format!("the `if` part of {name}"),
            Some(IfSide::Otherwise) => format!("the `else` part of {name}"),
            None => name.to_string(),
        }
    }

    /// What to do where the value does not satisfy `takes`: a data frame is
    /// converted to an R8 table by the function that does so.
    fn fix(&self, takes: &FieldType, s: &dyn Syntax) -> String {
        let to_table = matches!(takes, FieldType::Dyn { r#trait }
            if r#trait.to_string() == crate::ir::dispatch::TABLE);
        let is_frame = matches!(self.ty, FieldType::Table { .. } | FieldType::TableOf { .. });
        if !(is_frame && to_table) {
            return "give another value, or add a step that converts it".into();
        }
        let step = format!(
            "add a step that converts it with {}",
            called("R8::to_raven", s)
        );
        match (&self.path[..], self.is_param) {
            ([name], true) => format!("{step}, or declare {} as an R8 table", s.name(name)),
            _ => step,
        }
    }

    /// A step gives its value, and a parameter or a field holds it.
    fn verb(&self) -> &'static str {
        if self.is_step() { "gives" } else { "holds" }
    }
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
    /// A step that calls `function`, which no step can;
    /// or, where `mapped` holds, that gives it as `f` of `map`.
    Callee {
        at: Place,
        function: Written,
        mapped: bool,
        why: NoStep,
    },
    /// An argument that matches no parameter of `function`, a qualified name:
    /// `positional` are the parameters that take an argument by its position,
    /// `free` those without an argument that the argument may be for.
    Unmatched {
        at: Place,
        function: String,
        positional: Vec<String>,
        free: Vec<String>,
        argument: Unmatched,
    },
    /// An argument without a name that the `...` of `function` would take.
    DotsUnnamed {
        at: Place,
        function: String,
        text: String,
    },
    /// A second argument for one parameter.
    Twice {
        at: Place,
        function: String,
        param: String,
    },
    /// The parameters without a default that the call leaves out; where
    /// `mapped` states what a map is over, the call that `map` makes with its
    /// `args`.
    Missing {
        at: Place,
        function: String,
        params: Vec<String>,
        mapped: Option<MapOver>,
    },
    /// The `args` of `map`, with the items `params`, for the call of `function`
    /// over a table, whose columns give every argument.
    ArgsOfTable {
        at: Place,
        map: String,
        function: String,
        params: Vec<String>,
    },
    /// An argument of `function` that must be of another kind: `takes` says
    /// which, and `given` what it is, with what to do where the requirement does
    /// not say it.
    Kind {
        at: Place,
        function: String,
        param: String,
        takes: Requires,
        given: Cow<'static, str>,
    },
    /// A path or a string for `param` of `function`, which reads a file inside a step: `path`
    /// holds the path, or the parameter that is a string.
    PathOfFile {
        at: Place,
        function: String,
        param: String,
        path: PathOfFile,
    },
    /// An argument of `function`, which writes a file inside a step, that does not name the
    /// file.
    NameOfFile {
        at: Place,
        function: String,
        param: String,
        name: NameOfFile,
    },
    /// An item without a name of the list `args` of `map`.
    ItemUnnamed { at: Place, text: String },
    /// A name that gives no value.
    Source {
        at: Place,
        name: String,
        why: NoSource,
    },
    /// A list for the parameter `param` that holds the parameter or the step
    /// `name`.
    ListHolds {
        at: Place,
        param: String,
        name: String,
    },
    /// A constant for `param` of `function` that does not fit the columns of
    /// `table`, the names of the path of a parameter or a step.
    Columns {
        at: Place,
        function: String,
        param: String,
        table: Vec<String>,
        why: Misfit,
    },
    /// A value for `param` of `function` whose type never satisfies `takes`, the
    /// type of the parameter; where `item` holds, an item of the value, for which
    /// `map` calls the function.
    Mismatch {
        at: Place,
        function: String,
        param: String,
        takes: Box<FieldType>,
        given: Box<Given>,
        item: bool,
    },
    /// The value of `source`, of the type `ty` where it is known, in an expression for `param`
    /// of `function`, which does not take it.
    Operand {
        at: Place,
        function: String,
        param: String,
        source: FieldPath,
        is_param: bool,
        ty: Option<Box<FieldType>>,
        why: NoOperand,
    },
    /// A last step whose value never satisfies `return_type`.
    Result {
        takes: Box<FieldType>,
        given: Box<Given>,
    },
    /// The last step `step`, which has no value in a run where a condition does not hold,
    /// under a `return_type` that takes a value alone.
    ResultAbsent { step: String },
    /// A field or a column `name` that the value `of` does not have, with those
    /// that it has.
    Field {
        at: Place,
        name: String,
        of: Box<Given>,
        names: Vec<String>,
        is_table: bool,
    },
    /// A value for `input` of a program whose type is none that it takes.
    ProgramInput {
        at: Place,
        input: ProgramInput,
        given: Box<Given>,
    },
    /// The results `names` of `step`, of which the step `at` reads `name`,
    /// which is none of them, or the whole; without `at`, the workflow's own
    /// result.
    Results {
        at: Option<Place>,
        step: String,
        name: Option<String>,
        names: Vec<String>,
    },
    /// A constant for `param` of `function` that no declaration holds.
    Constant {
        at: Place,
        function: String,
        param: String,
        why: ConstantFault,
    },
    /// A parameter of the workflow without a type, or `...` (`None`).
    ParamUntyped { param: Option<String> },
    /// `val()` in a condition that reads the parameter or the step `name`.
    ValReads { name: String },
    /// A condition `text` whose `val()` fails, with the host's message.
    ConditionFailed { text: String, condition: String },
    /// A type that a step names and that is not declared, by its qualified
    /// name.
    TypeUndeclared { at: Place, name: String },
    /// A part of the programs of a step that no step can hold.
    Program { at: Place, why: ProgramFault },
}

/// The call `f()` of the qualified name `function`, as code in `s`.
fn called(function: &str, s: &dyn Syntax) -> String {
    format!("`{}`", s.call(&call(function, &[])))
}

/// `f = calc(function(each(), param = ...))`, which gives `function` more than
/// the column in a map over a table.
fn as_calc(function: &str, params: &[String], s: &dyn Syntax) -> String {
    let mut args = vec![("", call("R8::each", &[]))];
    args.extend(params.iter().map(|p| (p.as_str(), elided())));
    let calc = call("R8::calc", &[("", call(function, &args))]);
    format!("`f = {}`", s.call(&calc))
}

/// The names `names` as `s` writes each, joined by `and`.
fn all(names: &[String], s: &dyn Syntax) -> String {
    and_list(&names.iter().map(|n| s.name(n)).collect::<Vec<_>>())
}

/// The path of the names `path` as code in `s`, such as `raw$a`.
fn path_text(path: &[String], s: &dyn Syntax) -> String {
    let first = variable(path.first().map_or("", String::as_str));
    s.call(&(path.iter().skip(1)).fold(first, |x, n| member(x, n)))
}

/// `code` where it is one short line, `None` otherwise.
fn short(code: String) -> Option<String> {
    (!code.contains('\n') && code.chars().count() <= 80).then_some(code)
}

impl Misplaced {
    /// `(site, syntax) -> (what the site holds, what to write in its place)`.
    fn words(&self, site: Site, s: &dyn Syntax) -> (String, String) {
        let (found, fix) = match self {
            Misplaced::Call(_) => unreachable!("a sentence of its own"),
            Misplaced::Alias(path) => {
                let path = path_text(path, s);
                return (
                    format!("`{path}` alone"),
                    format!("read `{path}` itself in the steps after it"),
                );
            }
            Misplaced::Other(OtherForm::Operator(op)) => {
                return (
                    format!("an expression with `{op}`"),
                    "compute it in a typed function, and call that function here".to_string(),
                );
            }
            Misplaced::Other(OtherForm::Replacement(text)) => {
                let found = match short(text.clone()) {
                    Some(t) => format!("`{t}`, which changes a part of a value"),
                    None => "a change of a part of a value".to_string(),
                };
                let fix = "call a function that returns the changed value, and give that value a new name";
                return (found, fix.to_string());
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
            Misplaced::Assignment(name_of) => {
                let name = s.name(name_of);
                let fix = match site {
                    Site::Branch { .. } => format!(
                        "give {name} a step of its own, as `{}`",
                        s.call(&assign(name_of, source("if (condition) call()")))
                    ),
                    Site::Step | Site::Argument => {
                        format!("give {name} a step of its own, and read it in the steps after")
                    }
                };
                return (format!("an assignment of {name}"), fix);
            }
            Misplaced::Constant => ("a constant", "write the constant in the call that reads it"),
            Misplaced::Condition if matches!(site, Site::Branch { .. }) => (
                "an `if` inside another `if`",
                "give the inner `if` a step of its own, and write its name here",
            ),
            Misplaced::Condition => (
                "an `if`",
                "give the `if` a step of its own, and write its name here",
            ),
            Misplaced::Block(0) => ("an empty block", "write one call in it"),
            Misplaced::Block(_) => (
                "a block of several lines",
                "write each line as a step of its own, with the condition where it needs one",
            ),
            Misplaced::Other(OtherForm::Pipe) => (
                "a pipe",
                "give each call of the pipe a step of its own, which reads the step before it",
            ),
            Misplaced::Other(OtherForm::Function) => (
                "a function",
                "declare the function with new_function() before the workflow",
            ),
            Misplaced::Other(OtherForm::Return) => (
                "a call of `return()`",
                "leave `return()` out: the last step gives the result of the workflow",
            ),
            Misplaced::Other(OtherForm::EmptyArgument) => {
                ("an empty argument", "remove the comma that nothing follows")
            }
        };
        (found.to_string(), fix.to_string())
    }
}

impl NoStep {
    /// `(function, syntax) -> (what the function is, what to do)`.
    fn words(&self, function: &str, s: &dyn Syntax) -> (&'static str, String) {
        match self {
            NoStep::Undeclared(names) => {
                let declare = "declare it with new_function() before the workflow";
                let fix = match nearest_declared(function, names, s) {
                    Some((near, clause)) => format!("use `{near}`, {clause}, or {declare}"),
                    None => declare.to_string(),
                };
                ("which is not declared", fix)
            }
            NoStep::Plain(params) => {
                let words = "declare it as a typed function";
                let declared = short_name(function);
                // The function of a package is called in the body; that of a
                // script gives its own body to the declaration.
                let params = without_dots(params);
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
                "write the steps of that workflow here".to_string(),
            ),
            NoStep::Program => (
                "which starts a program once",
                "write a step for each file, or give the program the whole list of files"
                    .to_string(),
            ),
            NoStep::OutputFile | NoStep::OutputDirectory => (
                if *self == NoStep::OutputFile {
                    "which names a file that a program writes"
                } else {
                    "which names a directory that a program writes"
                },
                format!("give it to a program, as `{}`", s.call(&example_program())),
            ),
            NoStep::System(line) => (
                "which gives a line to the system shell",
                line.as_deref().and_then(|l| answer(l, s)).unwrap_or_else(|| format!(
                    "name the program, give each of its arguments as an item of the list, and name the file that it writes: `{}`",
                    s.call(&example_program())
                )),
            ),
            NoStep::TableType => (
                "which is a table type",
                "declare a function with new_function() that returns the table".to_string(),
            ),
            NoStep::Enum(variant) => (
                "which is an enum",
                match variant {
                    Some(v) => format!(
                        "call the constructor of a variant, such as {}",
                        called(v, s)
                    ),
                    None => "write a variant as an argument of the call that reads it".to_string(),
                },
            ),
            NoStep::NoFunction => (
                "which is not the name of a function",
                "give the name of a function declared with new_function()".to_string(),
            ),
            NoStep::HostFunction => (
                "which no step can call",
                "call it outside the workflow, on a file that the workflow gives".to_string(),
            ),
            NoStep::NotMapped => (
                "which is a generic or a constructor",
                "declare a function with new_function() that calls it, and give that one as `f`"
                    .to_string(),
            ),
        }
    }
}

/// The parameters `params` of a function of the host as a typed function
/// declares them: `...` takes no type, so that a parameter `x` stands for a
/// leading one, and the parameters after it are left out, as is a later `...`.
fn without_dots(params: &[(String, Option<String>)]) -> Vec<(String, Option<String>)> {
    let dots = params.iter().position(|(n, _)| n == "...");
    match dots {
        Some(0) => vec![("x".to_string(), None)],
        Some(at) => params[..at].to_vec(),
        None => params.to_vec(),
    }
}

/// `(function, declared, syntax) -> (call, clause)`: the call of the function of
/// `declared`, qualified names, whose name in the host is nearest to
/// `function`, among those of its namespace where it states one.
fn nearest_declared(
    function: &str,
    declared: &[String],
    s: &dyn Syntax,
) -> Option<(String, &'static str)> {
    let given = short_name(function);
    let of = function.strip_suffix(given).filter(|ns| !ns.is_empty());
    let calls: Vec<String> = (declared.iter())
        .filter(|q| of.is_none_or(|ns| q.starts_with(ns)))
        .map(|q| s.function(q))
        .collect();
    let near = nearest(given, calls.iter().map(|c| short_name(bare(c))))?;
    let call = calls.iter().find(|c| short_name(bare(c)) == near)?;
    Some((call.clone(), nearest_clause(given, near)))
}

impl NoSource {
    /// `(name, step, syntax) -> (what the name is, what to do)`.
    fn words(&self, name: &str, at: &Place, s: &dyn Syntax) -> (String, String) {
        let shown = s.name(name.trim_start_matches('@'));
        let param = format!("make {shown} a parameter of the workflow");
        match self {
            NoSource::Itself => (
                "the step itself".to_string(),
                "read an earlier step".to_string(),
            ),
            NoSource::Later => (
                "a later step".to_string(),
                format!("move {shown} before {}", at.text(s)),
            ),
            NoSource::Unknown(near) => (
                "a name that the workflow lacks".to_string(),
                match near {
                    Some(n) => format!("use {}, {}", s.name(n), nearest_clause(name, n)),
                    None => param,
                },
            ),
            NoSource::Outside => {
                let val = s.call(&call("R8::val", &[("", variable(name))]));
                (
                    "an object outside the workflow".to_string(),
                    format!("write `{val}` to use the value that it has now, or {param}"),
                )
            }
            NoSource::Session => ("a value of the session".to_string(), param),
            NoSource::Function => (
                "a function".to_string(),
                format!(
                    "call it in a step of its own, or give it as `f` of {}",
                    called("R8::map", s)
                ),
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
            B::Unmatched { .. }
            | B::DotsUnnamed { .. }
            | B::Twice { .. }
            | B::Missing { .. }
            | B::ArgsOfTable { .. }
            | B::Kind { .. }
            | B::PathOfFile { .. }
            | B::NameOfFile { .. }
            | B::ItemUnnamed { .. }
            | B::Columns { .. }
            | B::TypeUndeclared { .. } => "workflow_argument",
            B::Results { at: None, .. } => "workflow_result",
            B::Source { .. } | B::Field { .. } | B::Results { .. } => "workflow_source",
            B::Mismatch { .. } | B::Operand { .. } | B::ProgramInput { .. } => {
                "workflow_type_mismatch"
            }
            B::Result { .. } | B::ResultAbsent { .. } => "workflow_result",
            B::ListHolds { .. }
            | B::Constant { .. }
            | B::ValReads { .. }
            | B::ConditionFailed { .. } => "workflow_constant",
            B::ParamUntyped { .. } => "workflow_param_untyped",
            B::Program { .. } => "workflow_program",
        }
    }

    /// The sentence of the refusal in the syntax `s`.
    pub(crate) fn sentence(&self, s: &dyn Syntax) -> String {
        use BodyFault as B;
        match self {
            B::Empty => {
                let line = assign("result", call("f", &[("", variable("x"))]));
                format!(
                    "the body of the workflow must hold at least one step, such as `{}`",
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
                if let Misplaced::Call(f) = found {
                    return format!(
                        "a step of a workflow must be one call, and {at} has a call of `{f}()` inside it; make that call a step of its own before {at}, and write the name of the new step in place of the call"
                    );
                }
                let requirement = match site {
                    Site::Step => format!("{at} must be one call"),
                    Site::Branch { otherwise: true } => format!(
                        "in {at}, the value after `if` and the value after `else` must each be one call or an earlier step"
                    ),
                    Site::Branch { otherwise: false } => {
                        format!("in {at}, the value after `if` must be one call or an earlier step")
                    }
                    Site::Argument => format!(
                        "each argument of {at} must be a parameter, an earlier step, a field of one, or a constant"
                    ),
                };
                let (found, fix) = found.words(*site, s);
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
                "step {line} must have a name of its own, not {}, the name of step {first}; choose another name, and read it in the steps after",
                s.name(name)
            ),
            B::NameOfParameter { line, name } => format!(
                "step {line} must have a name of its own, not {}, the name of a parameter; choose another name, and read it in the steps after",
                s.name(name)
            ),
            B::Callee {
                at,
                function,
                mapped,
                why,
            } => {
                let function = &function.text(s);
                let (is, fix) = why.words(function, s);
                let shown = match why {
                    // An expression, such as `x$f`, is the host's code and no name.
                    NoStep::NoFunction => format!("`{function}`"),
                    NoStep::TableType | NoStep::Enum(_) => s.name(function),
                    _ => format!("`{function}()`"),
                };
                let at = at.text(s);
                let requirement = if *mapped {
                    let map = called("R8::map", s);
                    format!("{} of {map} in {at} must be a typed function", s.name("f"))
                } else if *why == NoStep::HostFunction {
                    let (program, filter) = (called("R8::program", s), called("R8::filter", s));
                    format!("{at} must call {program} or a function of tables, such as {filter}")
                } else if matches!(
                    why,
                    NoStep::OutputFile | NoStep::OutputDirectory | NoStep::System(_)
                ) {
                    format!("{at} must call a typed function or a program")
                } else {
                    format!("{at} must call a typed function, a generic, or a constructor")
                };
                format!("{requirement}, not {shown}, {is}; {fix}")
            }
            B::Unmatched {
                at,
                function,
                positional,
                free,
                argument,
            } => {
                let arguments = vec![argument.clone()];
                let relation = Relation::CallArgumentsUnmatched {
                    function: function.clone(),
                    parameters: positional.clone(),
                    keyword: free.clone(),
                    given: Vec::new(),
                    received: unmatched_received(&arguments, s),
                    arguments,
                };
                let headline = relation.headline(s);
                let headline = headline.trim_end_matches('.');
                let headline = match headline.strip_prefix("The ") {
                    Some(rest) => format!("the {rest}"),
                    None => headline.to_string(),
                };
                let fix = match relation.suggestions(s).first() {
                    Some(f) => f.gloss.clone(),
                    None if argument.name.is_some() && !free.is_empty() => format!(
                        "give it as {}, or leave it out",
                        or_list(&listed_names(free, s))
                    ),
                    None => "leave it out".to_string(),
                };
                format!("in {}, {headline}; {fix}", at.text(s))
            }
            B::DotsUnnamed { at, function, text } => {
                let text = crate::message::cut_text(text, 40);
                format!(
                    "in {}, the argument `{text}` must have a name, as each further argument of {} does; write `name = {text}`, with the name that the function gives it",
                    at.text(s),
                    called(function, s)
                )
            }
            B::Twice {
                at,
                function,
                param,
            } => format!(
                "{} must give {} to {} once, not twice; remove one of the two arguments",
                at.text(s),
                s.name(param),
                called(function, s)
            ),
            B::Missing {
                at,
                function,
                params,
                mapped,
            } => {
                let given: Vec<String> = params.iter().map(|p| format!("`{p} = ...`")).collect();
                let given = and_list(&given);
                let fix = match mapped {
                    None => format!("add {given} to the call"),
                    Some(MapOver::Table) => format!("write {}", as_calc(function, params, s)),
                    Some(_) => format!("add {given} to `args` of {}", called("R8::map", s)),
                };
                format!(
                    "{} must give {} to {}, which has no default for {}; {fix}",
                    at.text(s),
                    all(params, s),
                    called(function, s),
                    if params.len() == 1 { "it" } else { "them" },
                )
            }
            B::ArgsOfTable {
                at,
                map,
                function,
                params,
            } => format!(
                "`args` must be left out of {} in {}, which maps the columns of a table; write {}",
                called(map, s),
                at.text(s),
                as_calc(function, params, s)
            ),
            B::Kind {
                at,
                function,
                param,
                takes,
                given,
            } => format!(
                "{} of {} in {} must be {takes}, not {given}",
                s.name(param),
                called(function, s),
                at.text(s),
                takes = takes.text(s)
            ),
            B::PathOfFile {
                at,
                function,
                param,
                path,
            } => {
                let ty = FieldType::File {
                    format: None,
                    secondary_files: Box::default(),
                };
                let (given, fix) = match path {
                    PathOfFile::Constant { path, free } => {
                        let file = crate::ir::FileCall {
                            path: path.as_str().into(),
                            secondary_files: Box::default(),
                        };
                        let (parameter, file) = (s.parameter(free, &ty), file.code(false, s));
                        let fix = format!(
                            "add the parameter `{parameter} = {file}` to the workflow, and give `{free}` here"
                        );
                        ("a path in double quotes".to_string(), fix)
                    }
                    PathOfFile::Param(name) => (
                        format!("{}, which is a string", s.name(name)),
                        format!("declare the parameter as `{}`", s.parameter(name, &ty)),
                    ),
                };
                format!(
                    "{} of {} in {} must be a file that a parameter or an earlier step gives, not {given}; {fix}",
                    s.name(param),
                    called(function, s),
                    at.text(s)
                )
            }
            B::NameOfFile {
                at,
                function,
                param,
                name,
            } => {
                let output = |path: &str| {
                    let name = path.rsplit(['/', '\\']).next().unwrap_or_default();
                    let name = if is_file_name(name) {
                        name
                    } else {
                        "table.csv"
                    };
                    let name = CallExpr::Text(name.to_string());
                    s.call(&call("R8::output_file", &[("", name)]))
                };
                let own = called("R8::output_file", s);
                let (must, given, path) = match name {
                    NameOfFile::Path(path) => (
                        format!("name the file by {own}"),
                        "a path in double quotes".to_string(),
                        &**path,
                    ),
                    NameOfFile::Source(name) => (
                        format!("name the file by {own}"),
                        format!("the value of {}", s.name(name)),
                        "",
                    ),
                    NameOfFile::Folder(path) => (
                        "hold the name of a file without its folder".to_string(),
                        string_literal(s, path),
                        &**path,
                    ),
                    NameOfFile::Further => (
                        format!("give {own} the name of the file alone"),
                        "further arguments".to_string(),
                        "",
                    ),
                };
                format!(
                    "{} of {} in {} must {must}, not {given}; write `{}`, and the run keeps the file in its own folder",
                    s.name(param),
                    called(function, s),
                    at.text(s),
                    output(path)
                )
            }
            B::ItemUnnamed { at, text } => format!(
                "each item of `args` in {} must have the name of a parameter of `f`, not `{text}` without a name; write `name = {text}`, with the name that `f` gives it",
                at.text(s),
                text = crate::message::cut_text(text, 40)
            ),
            B::Source { at, name, .. } if name == "..." => format!(
                "{} must name each of its arguments, not pass them on with `...`; write each argument by itself, such as `f({})`",
                at.text(s),
                crate::diagnostic::messages::named_argument(s, "x", &variable("x"))
            ),
            B::Source { at, name, why } => {
                let (is, fix) = why.words(name, at, s);
                format!(
                    "{}, which {} reads, must be a parameter or an earlier step, not {is}; {fix}",
                    s.name(name),
                    at.text(s)
                )
            }
            B::ConditionFailed { text, condition } => {
                let text = crate::message::cut_text(text, 40);
                let condition = condition.trim_end().trim_end_matches('.');
                format!(
                    "the condition `{text}` failed: {condition}; correct what its {} reads",
                    called("R8::val", s)
                )
            }
            B::ValReads { name } => format!(
                "{} in a condition must read an object outside the workflow, not {}; write {} itself",
                called("R8::val", s),
                s.name(name),
                s.name(name)
            ),
            B::ListHolds { at, param, name } => format!(
                "the list for {} in {} must hold constants alone, not {}; build the list in a typed function",
                s.name(param),
                at.text(s),
                s.name(name)
            ),
            B::Columns {
                at,
                function,
                param,
                table,
                why,
            } => {
                let of = format!(
                    "{} of {} in {}",
                    s.name(param),
                    called(function, s),
                    at.text(s)
                );
                let table = path_text(table, s);
                match why {
                    Misfit::Unknown { name, columns } => {
                        let near = nearest(name, columns.iter().map(String::as_str));
                        let fix = match near {
                            Some(n) => format!("use {}, {}", s.name(n), nearest_clause(name, n)),
                            None if columns.is_empty() => {
                                let shown = s.name(name);
                                format!(
                                    "`{table}` has no columns, so change `{table}` to have {shown}"
                                )
                            }
                            None => format!("use {}", or_list(&listed_names(columns, s))),
                        };
                        format!(
                            "{of} must name columns of `{table}`, not {}; {fix}",
                            s.name(name)
                        )
                    }
                    Misfit::Expression { error, .. } => format!(
                        "{of} must fit the columns of `{table}`: {}",
                        error.message(s)
                    ),
                    Misfit::Source { .. } => unreachable!("refused as `Operand`"),
                }
            }
            B::Mismatch {
                at,
                function,
                param,
                takes,
                given,
                item,
            } => {
                let of = format!(
                    "{} of {} in {}",
                    s.name(param),
                    called(function, s),
                    at.text(s)
                );
                let (name, ty) = (given.name(s), type_words(&given.ty, s));
                let given_text = if *item {
                    format!("{ty}, the type of each item of {name}")
                } else {
                    format!("{ty}, which {}", given.giver(s))
                };
                format!(
                    "{of} must be {}, not {given_text}; {}",
                    type_words(takes, s),
                    given.fix(takes, s)
                )
            }
            B::Operand {
                at,
                function,
                param,
                source,
                is_param,
                ty,
                why,
            } => {
                let text = |l: &Logic| crate::rules::text::text_in(l, s);
                let value = text(&Logic::Source(source.clone()));
                let of = format!(
                    "`{value}` in {} of {} in {}",
                    s.name(param),
                    called(function, s),
                    at.text(s)
                );
                let ty = ty.as_ref().map(|t| type_words(t, s)).unwrap_or_default();
                let name = s.name(source.first());
                let giver = if *is_param { "parameter" } else { "step" };
                match why {
                    NoOperand::Type => format!(
                        "{of} must be a logical, a number, a string, a date, or a list of these, not {ty}; read one of its fields, or give the workflow a parameter for the value"
                    ),
                    NoOperand::Sensitive => format!(
                        "{of} must not come from a field marked `sensitive`, since a message of the run could show its value; give the workflow a parameter for it"
                    ),
                    NoOperand::NotLogical(part) => {
                        let logical = type_words(&FieldType::Logical, s);
                        format!(
                            "{of} must be {logical} for `{}`, not {ty}; change the type of the {giver} {name} to {logical}",
                            text(part)
                        )
                    }
                    NoOperand::Unfit(part) => format!(
                        "{of} must have a type that `{}` takes, not {ty}; change the type of the {giver} {name}, or the expression",
                        text(part)
                    ),
                }
            }
            B::ProgramInput { at, input, given } => {
                let fix = match &given.ty {
                    FieldType::Option { .. } => {
                        "a program takes no missing value, so give a value that is never missing"
                    }
                    _ => "give another value, or add a step that converts it",
                };
                format!(
                    "{}, not {}, which {}; {fix}",
                    input.requirement(&at.text(s), s),
                    type_words(&given.ty, s),
                    given.giver(s)
                )
            }
            B::Results {
                at,
                step,
                name,
                names,
            } => {
                let first = names.first().map_or("name", String::as_str);
                let one = s.call(&member(variable(step), first));
                let results = and_list(&listed_names(names, s));
                let shown = s.name(step);
                match (at, name) {
                    // A step of r8's text makes no value of a struct.
                    (None, _) if s.pipes_programs() => format!(
                        "the workflow must give one value, not the results {results} of its last step, {shown}; give one directory that holds them, with {}",
                        called("R8::output_directory", s)
                    ),
                    (None, _) => {
                        let field = |n: &String| (n.clone(), member(variable(step), n));
                        let code = CallExpr::Call {
                            function: "Results".to_string(),
                            arguments: names.iter().map(field).collect(),
                        };
                        let such = short(s.call_line(&code))
                            .map_or(String::new(), |c| format!(", such as `{c}`"));
                        format!(
                            "the workflow must give one value, not the results {results} of its last step, {shown}; declare a struct with a field for each result, and add a last step that makes a value of it{such}, or give one directory, with {}",
                            called("R8::output_directory", s)
                        )
                    }
                    (Some(at), None) => format!(
                        "{} must read one result of step {shown}, such as `{one}`, not the whole step, which gives {results}",
                        at.text(s)
                    ),
                    (Some(at), Some(name)) => {
                        let near = nearest(name, names.iter().map(String::as_str))
                            .map_or(String::new(), |n| {
                                format!("; use {}, {}", s.name(n), nearest_clause(name, n))
                            });
                        format!(
                            "{} must read a result that step {shown} has, not {}: {shown} gives {results}{near}",
                            at.text(s),
                            s.name(name)
                        )
                    }
                }
            }
            B::Result { takes, given } => {
                let returns = s.name("return_type");
                format!(
                    "the workflow must give {}, as {returns} states, not {}, which {} gives; change {returns}, or the last step",
                    type_words(takes, s),
                    type_words(&given.ty, s),
                    given.part_of(&format!("its last step, `{}`,", path_text(&given.path, s)))
                )
            }
            B::ResultAbsent { step } => format!(
                "the workflow must give a value in every run, and its last step, {}, gives none where its condition does not hold; add an `else` that gives one, or make the type of the result optional",
                s.name(step)
            ),
            B::Field {
                at,
                name,
                of,
                names,
                is_table,
            } => {
                let what = if *is_table { "column" } else { "field" };
                let (reader, name_of) = (at.text(s), of.name(s));
                let shown = format!("`{}`", path_text(&of.path, s));
                let has = format!(
                    "{shown} {} a value of type {}",
                    of.verb(),
                    crate::ir::notation::notation(&of.ty, s)
                );
                let bad = s.name(name);
                if names.is_empty() {
                    return format!(
                        "{reader} must read {name_of} itself, not its {what} {bad}: {has}, which has no {what}s"
                    );
                }
                let plural = if names.len() == 1 { "" } else { "s" };
                let listed = and_list(&listed_names(names, s));
                let near = nearest(name, names.iter().map(String::as_str))
                    .map_or(String::new(), |n| {
                        format!("; use {}, {}", s.name(n), nearest_clause(name, n))
                    });
                format!(
                    "{reader} must read a {what} that {name_of} has, not {bad}: {has}, with the {what}{plural} {listed}{near}"
                )
            }
            B::Constant {
                at,
                function,
                param,
                why,
            } => {
                let shown = s.name(param);
                let (requirement, given, fix) = why.words(&shown, s);
                format!(
                    "{shown} of {} in {} must be {requirement}, {given}; {fix}",
                    called(function, s),
                    at.text(s)
                )
            }
            B::ParamUntyped { param } => {
                let text = FieldType::Character(Default::default());
                let written = |p: &str| s.parameter(p, &text);
                match param {
                    Some(p) => format!(
                        "{} must have a type, as every parameter of a workflow does; write `{}`, with the type that it takes",
                        s.name(p),
                        written(p),
                    ),
                    None => format!(
                        "a workflow must name each of its parameters, not take `...`; write a parameter for each value, such as `{}`",
                        written("x"),
                    ),
                }
            }
            B::TypeUndeclared { at, name } => format!(
                "the type in {} must be a declared type, not `{name}`, which is not declared; declare it before the workflow",
                at.text(s)
            ),
            B::Program { at, why } => why.sentence(&at.text(s), s),
        }
    }
}

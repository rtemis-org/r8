//! The body of a workflow: the tree of its lines, as a host reads them from
//! its own syntax, and the reader that turns the tree into steps.
//!
//! The host judges nothing: a construct that no step holds has a form in the
//! tree, and a name states what it names in the host's code. [`read_body`]
//! checks in four phases, the forms, the steps' names, what they call, and
//! their arguments, and gives every refusal of the first phase that has one.

use super::body_fault::{
    BodyFault as Fault, Misplaced, NameOfFile, NoSource, NoStep, Place, Requires, Site, Written,
};
use super::produced::{MapOver, ResultRule};
use crate::diagnostic::relations::Unmatched;
use crate::ir::check::DeclError;
use crate::ir::decl::{FieldDef, MethodDef, ParamDef, TraitDef, VariantKind};
use crate::ir::decl_error::DeclErrorKind;
use crate::ir::document::TypeDef;
use crate::ir::{Callee, FieldPath, FieldType, Logic};
use crate::name::{Name, QualifiedName, nearest};
use crate::registry::{names_an_output, result_rule};
use crate::rules::TypeLookup;

pub(super) mod program;

use program::{ReadProgram, output_call};

/// A line of a workflow's body; `C` is the host's value of a constant.
#[derive(Debug, Clone, PartialEq)]
pub struct Line<C> {
    /// The name that the line assigns, `None` where it assigns none.
    pub name: Option<String>,
    /// What the line gives the name.
    pub form: Form<C>,
    /// The text of `form` in the host's code.
    pub text: String,
}

/// An expression of a workflow's body.
#[derive(Debug, Clone, PartialEq)]
pub enum Form<C> {
    /// A name, and what it names in the host's code. A parameter or a step of
    /// the workflow of this name comes before it.
    Name(String, Found),
    /// The field of this name of an expression.
    Member(Box<Form<C>>, String),
    /// A call.
    Call {
        /// The function, as the call writes it, such as `demo::clean`.
        function: String,
        /// What the function's name names in the host's code.
        found: Found,
        /// The arguments, in the order of the call.
        args: Vec<GivenArgument<C>>,
    },
    /// A condition.
    If {
        /// The condition as an expression of the rules' language, or the
        /// problem of its reading.
        condition: Result<Logic, DeclError>,
        /// The value where the condition holds.
        then: Box<Form<C>>,
        /// The value where the condition does not hold.
        otherwise: Option<Box<Form<C>>>,
    },
    /// A list of expressions, each with its name where it has one, and the
    /// whole list as one constant where the host reads it as a value: each item
    /// is a value, and none is a rule, a type, or a name of the workflow.
    List(Vec<GivenArgument<C>>, Option<C>),
    /// A constant, which the host reads.
    Constant(C),
    /// The lines in a block, such as R's braces. An assignment that a side of a
    /// condition holds without braces is a block of that line.
    Block(Vec<Line<C>>),
    /// A construct that no workflow holds.
    Other(OtherForm),
}

/// An argument of a call, or an item of a list.
#[derive(Debug, Clone, PartialEq)]
pub struct GivenArgument<C> {
    /// Its name, where the call gives one.
    pub name: Option<String>,
    /// Its value.
    pub form: Form<C>,
    /// The text of its value in the host's code.
    pub text: String,
}

/// A construct of the host's language that no workflow holds.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum OtherForm {
    /// A loop.
    Loop,
    /// A function written in place.
    Function,
    /// An operator, such as `+`.
    Operator(String),
    /// A pipe that the host's parser keeps as an operator, such as `%>%`.
    Pipe,
    /// An index, such as `x[1]`.
    Index,
    /// `return()`.
    Return,
    /// A change of a part of a value, by its text, such as `x$a <- 1`.
    Replacement(String),
    /// An argument that a comma announces and the call leaves empty.
    EmptyArgument,
}

/// The lines of a workflow's body, with each block of one expression read as
/// that expression, wherever it stands: braces around one call mean what the
/// call means. An `if` whose sides each assign one and the same name, or that
/// has one side, is the step of that name. The blocks that are left hold
/// several lines, no line, or an assignment that names no step.
#[derive(Debug, Clone, PartialEq)]
pub struct Body<C>(Vec<Line<C>>);

impl<C> Body<C> {
    /// The body of the lines `lines`, as the host's code writes them.
    pub fn new(lines: Vec<Line<C>>) -> Body<C> {
        Body(lines.into_iter().map(Line::open).collect())
    }

    /// The lines, as the core reads them.
    pub fn lines(&self) -> &[Line<C>] {
        &self.0
    }
}

impl<C> Line<C> {
    /// The line without the blocks that hold one expression, and with the name
    /// that its own block or the sides of its condition assign.
    fn open(self) -> Line<C> {
        let Line { name, form, text } = self;
        let mut form = form.open();
        let assigned = match &form {
            Form::Block(_) => form.assigned(),
            Form::If {
                then, otherwise, ..
            } => (then.assigned())
                .filter(|n| otherwise.as_ref().is_none_or(|o| o.assigned() == Some(n))),
            _ => None,
        };
        let Some(given) = assigned.map(String::from).filter(|_| name.is_none()) else {
            return Line { name, form, text };
        };
        match &mut form {
            Form::If {
                then, otherwise, ..
            } => {
                for side in std::iter::once(then).chain(otherwise) {
                    side.value_of_assignment();
                }
            }
            block => block.value_of_assignment(),
        }
        Line {
            name: Some(given),
            form,
            text,
        }
    }
}

impl<C> Form<C> {
    /// The form without the blocks that hold one expression, at every depth.
    fn open(self) -> Form<C> {
        let all = |args: Vec<GivenArgument<C>>| {
            let open = |a: GivenArgument<C>| GivenArgument {
                form: a.form.open(),
                ..a
            };
            args.into_iter().map(open).collect()
        };
        match self {
            Form::Block(lines) => {
                let mut lines: Vec<_> = lines.into_iter().map(Line::open).collect();
                match lines.as_slice() {
                    [Line { name: None, .. }] => lines.remove(0).form,
                    _ => Form::Block(lines),
                }
            }
            Form::Member(of, name) => Form::Member(Box::new(of.open()), name),
            Form::Call {
                function,
                found,
                args,
            } => Form::Call {
                function,
                found,
                args: all(args),
            },
            Form::If {
                condition,
                then,
                otherwise,
            } => Form::If {
                condition,
                then: Box::new(then.open()),
                otherwise: otherwise.map(|o| Box::new(o.open())),
            },
            Form::List(items, whole) => Form::List(all(items), whole),
            form @ (Form::Name(..) | Form::Constant(_) | Form::Other(_)) => form,
        }
    }

    /// The name that a block of one line assigns.
    fn assigned(&self) -> Option<&str> {
        match self {
            Form::Block(lines) if lines.len() == 1 => lines[0].name.as_deref(),
            _ => None,
        }
    }

    /// Puts what a block of one line gives its name in the block's place.
    fn value_of_assignment(&mut self) {
        if let Form::Block(lines) = self
            && let Some(line) = lines.pop()
        {
            *self = line.form;
        }
    }
}

/// What a name names in the host's code.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Found {
    /// A typed function.
    Function(QualifiedName),
    /// The generic of a trait's method.
    Generic {
        /// The trait.
        trait_name: QualifiedName,
        /// The method.
        method: String,
    },
    /// A type, whose constructor has its name.
    Type(QualifiedName),
    /// A variant of an enum.
    Variant(QualifiedName, Name),
    /// `question()`.
    Question,
    /// `program()`.
    Program,
    /// `output_file()`, which names a file that a program writes.
    OutputFile,
    /// `output_directory()`, which names a directory that a program writes.
    OutputDirectory,
    /// The function of the host that gives a line to the system shell, such as
    /// `system()`, where the host has `program()`.
    System,
    /// A workflow.
    Workflow(QualifiedName),
    /// A function without types: its parameters, each with its default in the
    /// host's code.
    Plain(Vec<(String, Option<String>)>),
    /// An object that is none of these.
    Object,
    /// A function of the host's own that no step can call, such as `inspect()` of r8.
    HostFunction,
    /// A value of an interactive session, in a host whose workflows read none. A host's
    /// mark can stand before the name, `@cutoff`.
    SessionValue,
    /// Nothing.
    Nothing,
}

/// A step, as its line gives it: its calls resolved, and each argument with
/// its parameter.
#[derive(Debug, Clone, PartialEq)]
pub(crate) struct ReadStep<'a, C> {
    pub name: Name,
    pub value: ReadValue<'a, C>,
}

/// The value of a step.
#[derive(Debug, Clone, PartialEq)]
pub(crate) enum ReadValue<'a, C> {
    Always(ReadAction<'a, C>),
    If {
        condition: &'a Result<Logic, DeclError>,
        then: ReadBranch<'a, C>,
        otherwise: Option<ReadBranch<'a, C>>,
    },
}

/// A side of a condition.
#[derive(Debug, Clone, PartialEq)]
pub(crate) enum ReadBranch<'a, C> {
    Action(ReadAction<'a, C>),
    Earlier(FieldPath),
}

/// A call, a question, or a step of programs.
#[derive(Debug, Clone, PartialEq)]
pub(crate) enum ReadAction<'a, C> {
    /// A call, with its arguments in the order of the callee's parameters,
    /// then those of its `...`.
    Call(Callee, Vec<(Box<str>, ReadArgument<'a, C>)>),
    Question {
        /// The type of the answer: a constant or a type.
        ty: ReadArgument<'a, C>,
        show: Option<FieldPath>,
    },
    Program(ReadProgram<'a, C>),
}

/// An argument.
#[derive(Debug, Clone, PartialEq)]
pub(crate) enum ReadArgument<'a, C> {
    Source(FieldPath),
    Constant(&'a C),
    /// The name in a call of `output_file()`, for a function that writes the file.
    Output(&'a C),
    /// A type, by its name.
    Type(FieldType),
    /// A list of constants, each with its name where it has one, and the
    /// whole list where the host reads it as a value.
    List(Vec<(Option<&'a str>, ReadArgument<'a, C>)>, Option<&'a C>),
    /// The typed function `f` of `map` and `map_columns`.
    Function(QualifiedName),
    /// The further arguments of that function, `args` of `map`.
    Named(Vec<(Box<str>, ReadArgument<'a, C>)>),
}

/// What a step calls, with the parameters that its arguments match.
pub(super) struct Target<'a> {
    /// `None` for `question()`.
    callee: Option<Callee>,
    /// The qualified name of the function, for a message.
    pub(super) function: String,
    /// Each parameter but `...`.
    pub(super) params: Vec<Takes<'a>>,
    /// The number of parameters, from the first, that an argument without a
    /// name matches.
    positional: usize,
    /// The function takes further arguments through `...`.
    dots: bool,
}

/// A parameter of a [`Target`], or a field of its constructor.
#[derive(Clone, Copy)]
pub(super) struct Takes<'a> {
    pub(super) name: &'a str,
    /// Whether a call must give it.
    required: bool,
    /// Its type, where the declaration states one.
    pub(super) ty: Option<&'a FieldType>,
    /// The parameter whose columns it names.
    pub(super) columns_of: Option<&'a str>,
}

impl<'a> Target<'a> {
    fn of_params(
        callee: Callee,
        function: String,
        params: &'a [ParamDef],
        positional: Option<usize>,
    ) -> Target<'a> {
        // A parameter after `...` takes its argument by name alone.
        let dots = params.iter().position(|p| p.name() == "...");
        let before = dots.unwrap_or(params.len());
        Target {
            callee: Some(callee),
            function,
            params: (params.iter().filter(|p| p.name() != "..."))
                .map(|p| Takes {
                    name: p.name(),
                    required: p.is_required(),
                    ty: p.ty(),
                    columns_of: match p {
                        ParamDef::Full(p) => p.columns_of.as_deref(),
                        ParamDef::Name(_) => None,
                    },
                })
                .collect(),
            positional: positional.unwrap_or(before).min(before),
            dots: dots.is_some(),
        }
    }

    fn of_fields(callee: Callee, function: String, fields: &'a [FieldDef]) -> Target<'a> {
        Target {
            callee: Some(callee),
            function,
            params: (fields.iter())
                .map(|f| Takes {
                    name: f.name.as_str(),
                    required: f.is_required(),
                    ty: Some(&f.ty),
                    columns_of: None,
                })
                .collect(),
            positional: fields.len(),
            dots: false,
        }
    }

    /// Whether it is `map` or `map_columns`, whose `f` takes a function.
    pub(super) fn is_map(&self) -> bool {
        matches!(&*self.function, "R8::map" | "R8::map_columns")
    }
}

/// `lookup -> names`: the qualified names of what a step can call and a name
/// may stand for: the functions, the generics, and the structs that `lookup`
/// lists ([`TypeLookup::held_documents`]).
fn callables(lookup: &dyn TypeLookup) -> Vec<String> {
    (lookup.held_documents().into_iter())
        .flat_map(|d| {
            let functions = d.functions.iter().map(|f| f.name.as_str());
            let methods = d.traits.iter().flat_map(|t| &t.methods);
            let structs = (d.types.iter()).filter(|t| matches!(t, TypeDef::Struct(_)));
            functions
                .chain(methods.map(|m| m.name.as_str()))
                .chain(structs.map(|t| t.name().as_str()))
                .map(|n| format!("{}::{n}", d.namespace))
        })
        .collect()
}

/// The refusal of a name that `lookup` does not declare.
fn undeclared(lookup: &dyn TypeLookup) -> NoStep {
    NoStep::Undeclared(callables(lookup))
}

/// The method of `t` that a [`Callee::Generic`] of the name `q` calls.
fn method_of<'a>(t: &'a TraitDef, q: &QualifiedName) -> Option<&'a MethodDef> {
    (t.methods.iter()).find(|m| m.name.host_identifier() == q.name.as_str())
}

/// `(generic, lookup) -> method`: the method that a [`Callee::Generic`] names:
/// that of the trait of its name, as each generic has, or that of any trait of
/// the namespace.
pub(crate) fn generic_method<'a>(
    q: &QualifiedName,
    lookup: &'a dyn TypeLookup,
) -> Option<&'a MethodDef> {
    (lookup.trait_of(q).and_then(|t| method_of(t, q)))
        .or_else(|| generic_trait(q, lookup).and_then(|(_, t)| method_of(t, q)))
}

/// `(generic, lookup) -> trait`: the trait whose method [`generic_method`]
/// finds, with its namespace, among the documents that `lookup` holds.
pub(crate) fn generic_trait<'a>(
    q: &QualifiedName,
    lookup: &'a dyn TypeLookup,
) -> Option<(&'a Name, &'a TraitDef)> {
    let docs = lookup.held_documents().into_iter();
    let mut all = (docs.filter(|d| d.namespace == q.namespace))
        .flat_map(|d| d.traits.iter().map(move |t| (&d.namespace, t)))
        .filter(|(_, t)| method_of(t, q).is_some());
    let first = all.next()?;
    let named = |(_, t): &(&Name, &TraitDef)| t.name == q.name;
    Some(if named(&first) {
        first
    } else {
        all.find(named).unwrap_or(first)
    })
}

/// `(function, lookup) -> target`: what `found` calls, or why no step can.
fn target<'a>(found: &Found, lookup: &'a dyn TypeLookup) -> Result<Target<'a>, NoStep> {
    match found {
        Found::Function(q) => callee_target(&Callee::Function(q.clone()), lookup),
        Found::Generic { trait_name, method } => {
            let m: &MethodDef = (lookup.trait_of(trait_name))
                .and_then(|t| t.methods.iter().find(|m| m.name.as_str() == method))
                .ok_or_else(|| undeclared(lookup))?;
            method_target(&trait_name.namespace, m)
        }
        Found::Type(q) => callee_target(&Callee::Struct(q.clone()), lookup),
        Found::Variant(q, v) => callee_target(&Callee::Variant(q.clone(), v.clone()), lookup),
        Found::Question => {
            let takes = |name, required| Takes {
                name,
                required,
                ty: None,
                columns_of: None,
            };
            Ok(Target {
                callee: None,
                function: "R8::question".to_string(),
                params: vec![takes("type", true), takes("show", false)],
                positional: 1,
                dots: false,
            })
        }
        Found::Program => Err(NoStep::Program),
        Found::OutputFile => Err(NoStep::OutputFile),
        Found::OutputDirectory => Err(NoStep::OutputDirectory),
        Found::System => Err(NoStep::System(None)),
        Found::Workflow(_) => Err(NoStep::Workflow),
        Found::Plain(params) => Err(NoStep::Plain(params.clone())),
        Found::HostFunction => Err(NoStep::HostFunction),
        Found::Object | Found::SessionValue => Err(NoStep::NoFunction),
        Found::Nothing => Err(undeclared(lookup)),
    }
}

/// The target of the generic of the method `m` in the namespace `ns`.
fn method_target<'a>(ns: &Name, m: &'a MethodDef) -> Result<Target<'a>, NoStep> {
    // The method's identifier names one method of the namespace, where the
    // trait's name may stand for several.
    let id = Name::new(m.name.host_identifier()).map_err(|_| NoStep::NoFunction)?;
    let generic = QualifiedName::new(ns.clone(), id);
    // A generic of R8 without a return type may state how its result follows
    // from its arguments.
    if m.return_type.is_none() && result_rule(&generic) == ResultRule::Declared {
        return Err(NoStep::NoReturnType);
    }
    let callee = Callee::Generic(generic);
    let function = format!("{ns}::{}", m.name.as_str());
    Ok(Target::of_params(callee, function, &m.params, m.positional))
}

/// `(callee, lookup) -> target`: the parameters of `callee`, or why no step
/// can call it.
pub(super) fn callee_target<'a>(
    callee: &Callee,
    lookup: &'a dyn TypeLookup,
) -> Result<Target<'a>, NoStep> {
    match callee {
        Callee::Function(q) => {
            let Some(f) = lookup.function_of(q) else {
                let mut docs = lookup.held_documents().into_iter();
                let is_workflow = docs.any(|d| {
                    d.namespace == q.namespace && d.workflows.iter().any(|w| w.name == q.name)
                });
                return Err(if is_workflow {
                    NoStep::Workflow
                } else {
                    undeclared(lookup)
                });
            };
            // As for a generic, below.
            if f.return_type.is_none() && result_rule(q) == ResultRule::Declared {
                return Err(NoStep::NoReturnType);
            }
            let (callee, function) = (callee.clone(), q.to_string());
            Ok(Target::of_params(callee, function, &f.params, f.positional))
        }
        Callee::Generic(q) => match generic_method(q, lookup) {
            Some(m) => method_target(&q.namespace, m),
            None => Err(undeclared(lookup)),
        },
        Callee::Struct(q) => match lookup.find(q).ok_or_else(|| undeclared(lookup))? {
            TypeDef::Struct(s) => Ok(Target::of_fields(callee.clone(), q.to_string(), &s.fields)),
            TypeDef::Table(_) => Err(NoStep::TableType),
            TypeDef::Enum(e) => {
                let built = (e.variants.iter()).find(|v| !matches!(v.kind, VariantKind::Unit));
                Err(NoStep::Enum(built.map(|v| format!("{q}@{}", v.name))))
            }
        },
        Callee::Variant(q, v) => {
            let Some(TypeDef::Enum(e)) = lookup.find(q) else {
                return Err(undeclared(lookup));
            };
            let v = (e.variants.iter().find(|d| d.name == *v)).ok_or_else(|| undeclared(lookup))?;
            let fields = match &v.kind {
                VariantKind::Unit => return Err(NoStep::NoFunction),
                VariantKind::Struct { fields, .. } => fields,
                VariantKind::Newtype { of } => match lookup.find(of) {
                    Some(TypeDef::Struct(s)) => &s.fields,
                    _ => return Err(undeclared(lookup)),
                },
            };
            let function = format!("{q}@{}", v.name);
            Ok(Target::of_fields(callee.clone(), function, fields))
        }
    }
}

/// The names of the path that a form is: a name, or a field of one.
fn path_of<C>(form: &Form<C>) -> Option<Vec<&str>> {
    match form {
        Form::Name(n, _) => Some(vec![n]),
        Form::Member(of, n) => {
            let mut path = path_of(of)?;
            path.push(n);
            Some(path)
        }
        _ => None,
    }
}

/// What a form is, where its site does not take it.
fn misplaced<C>(form: &Form<C>) -> Misplaced {
    match form {
        Form::Name(n, _) => Misplaced::Alias(vec![n.clone()]),
        Form::Member(of, _) => match path_of(form) {
            Some(path) => Misplaced::Alias(path.into_iter().map(String::from).collect()),
            None => misplaced(of),
        },
        Form::Call { function, .. } => Misplaced::Call(function.clone()),
        Form::If { .. } => Misplaced::Condition,
        Form::List(..) | Form::Constant(_) => Misplaced::Constant,
        Form::Block(lines) => match form.assigned() {
            Some(name) => Misplaced::Assignment(name.to_string()),
            None => Misplaced::Block(lines.len()),
        },
        Form::Other(o) => Misplaced::Other(o.clone()),
    }
}

/// The refusals of a phase, each at its path.
#[derive(Default)]
pub(super) struct Faults(pub(super) Vec<DeclError>);

impl Faults {
    pub(super) fn push(&mut self, path: &str, fault: Fault) {
        let kind = DeclErrorKind::WorkflowBody(Box::new(fault));
        self.0.push(DeclError::of_kind(path, kind));
    }

    fn end(self) -> Result<(), Vec<DeclError>> {
        if self.0.is_empty() {
            Ok(())
        } else {
            Err(self.0)
        }
    }
}

/// The calls of a line, each with its path: that of the step, or those of the
/// sides of its condition.
fn calls<'a, C>(form: &'a Form<C>, path: &str) -> Vec<(&'a Form<C>, String)> {
    match form {
        Form::Call { .. } => vec![(form, path.to_string())],
        Form::If {
            then, otherwise, ..
        } => [
            Some(("then", then)),
            otherwise.as_ref().map(|o| ("otherwise", o)),
        ]
        .into_iter()
        .flatten()
        .filter(|(_, f)| matches!(***f, Form::Call { .. }))
        .map(|(side, f)| (&**f, format!("{path}/{side}")))
        .collect(),
        _ => Vec::new(),
    }
}

/// The lines of a body with the names that they can read.
struct Reader<'a, C> {
    lines: &'a [Line<C>],
    params: Vec<&'a str>,
    lookup: &'a dyn TypeLookup,
    /// The text that a constant is.
    text_of: &'a dyn Fn(&C) -> Option<String>,
    faults: Faults,
}

/// `(body, parameters, lookup, text_of) -> steps, or refusals`: the steps of the body
/// `body` of a workflow of the parameters `params`, against the declarations
/// of `lookup`; or every refusal of the first phase that has one, at paths of
/// the workflow's declaration.
/// `text_of` gives the text of a constant that is one, for the refusal of `system()`.
pub(crate) fn read_body<'a, C>(
    body: &'a Body<C>,
    params: &'a [ParamDef],
    lookup: &'a dyn TypeLookup,
    text_of: &'a dyn Fn(&C) -> Option<String>,
) -> Result<Vec<ReadStep<'a, C>>, Vec<DeclError>> {
    let mut r = Reader {
        lines: &body.0,
        params: params.iter().map(ParamDef::name).collect(),
        lookup,
        text_of,
        faults: Faults::default(),
    };
    r.forms();
    std::mem::take(&mut r.faults).end()?;
    let names = r.names();
    std::mem::take(&mut r.faults).end()?;
    r.callees();
    std::mem::take(&mut r.faults).end()?;
    let steps = (names.into_iter().enumerate())
        .filter_map(|(i, name)| {
            Some(ReadStep {
                name,
                value: r.value(i)?,
            })
        })
        .collect();
    r.faults.end()?;
    Ok(steps)
}

impl<'a, C> Reader<'a, C> {
    fn at(&self, i: usize) -> Place {
        Place {
            line: i + 1,
            name: self.lines[i].name.clone(),
        }
    }

    /// The first phase: each line is a named call, a question, or a condition
    /// of two sides, and holds no other expression inside it.
    fn forms(&mut self) {
        if self.lines.is_empty() {
            self.faults.push("/steps", Fault::Empty);
        }
        for (i, line) in self.lines.iter().enumerate() {
            let path = format!("/steps/{i}/value");
            let before = self.faults.0.len();
            match &line.form {
                Form::Call { found, args, .. } => self.call_form(i, found, args, &path),
                Form::If {
                    then, otherwise, ..
                } => {
                    let site = Site::Branch {
                        otherwise: otherwise.is_some(),
                    };
                    self.branch_form(i, site, then, &format!("{path}/then"));
                    if let Some(o) = otherwise {
                        self.branch_form(i, site, o, &format!("{path}/otherwise"));
                    }
                }
                other => self.form(i, Site::Step, other, &path),
            }
            // A line of another form has that refusal alone.
            if line.name.is_none() && self.faults.0.len() == before {
                let taken = |n: &str| {
                    self.params.contains(&n)
                        || self.lines.iter().any(|l| l.name.as_deref() == Some(n))
                };
                let free = if taken("result") {
                    format!("step_{}", i + 1)
                } else {
                    "result".to_string()
                };
                let at = self.at(i);
                let text = line.text.clone();
                self.faults
                    .push(&format!("/steps/{i}"), Fault::Unnamed { at, free, text });
            }
        }
    }

    fn form(&mut self, i: usize, site: Site, form: &Form<C>, path: &str) {
        let (at, found) = (self.at(i), misplaced(form));
        self.faults.push(path, Fault::Form { at, site, found });
    }

    fn branch_form(&mut self, i: usize, site: Site, form: &Form<C>, path: &str) {
        match form {
            Form::Call { found, args, .. } => self.call_form(i, found, args, path),
            f if path_of(f).is_some() => {}
            other => self.form(i, site, other, path),
        }
    }

    fn call_form(&mut self, i: usize, found: &Found, args: &[GivenArgument<C>], path: &str) {
        match found {
            Found::Program => self.program_form(i, args, path),
            // Its refusal gives the call to write, whatever its arguments are
            // and also where the line has no name.
            Found::System => {
                let of_line =
                    |a: &&GivenArgument<C>| a.name.as_deref().is_none_or(|n| n == "command");
                let text = args.iter().find(of_line).and_then(|a| match &a.form {
                    Form::Constant(c) => (self.text_of)(c),
                    _ => None,
                });
                let fault = Fault::Callee {
                    at: self.at(i),
                    function: Written::Host("system".to_string()),
                    mapped: false,
                    why: NoStep::System(text),
                };
                self.faults.push(&format!("{path}/callee"), fault);
            }
            Found::Function(q) if names_an_output(&q.to_string(), "file") => {
                for (j, a) in args.iter().enumerate() {
                    let one = std::slice::from_ref(a);
                    match output_call(&a.form) {
                        Some((false, args)) => {
                            self.arguments_form(i, args, &format!("{path}/args/{j}/value"));
                        }
                        _ => self.arguments_from(i, one, j, path),
                    }
                }
            }
            _ => self.arguments_form(i, args, path),
        }
    }

    fn arguments_form(&mut self, i: usize, args: &[GivenArgument<C>], path: &str) {
        self.arguments_from(i, args, 0, path);
    }

    /// The form of each of `args`, of which the first is the argument `first` of its call.
    fn arguments_from(&mut self, i: usize, args: &[GivenArgument<C>], first: usize, path: &str) {
        for (j, a) in (first..).zip(args) {
            let path = format!("{path}/args/{j}/value");
            match &a.form {
                Form::Constant(_) => {}
                Form::List(items, _) => self.arguments_form(i, items, &path),
                f if path_of(f).is_some() => {}
                other => self.form(i, Site::Argument, other, &path),
            }
        }
    }

    /// The second phase: the names of the steps, each a name, and distinct
    /// from the parameters' and the other steps'.
    fn names(&mut self) -> Vec<Name> {
        let mut out: Vec<Name> = Vec::with_capacity(self.lines.len());
        for (i, line) in self.lines.iter().enumerate() {
            let name = line.name.clone().unwrap_or_default();
            let first = (self.lines[..i].iter()).position(|l| l.name == line.name);
            let fault = match Name::new(name.as_str()) {
                Err(error) => Fault::NameInvalid {
                    at: self.at(i),
                    error,
                },
                Ok(_) if self.params.contains(&name.as_str()) => {
                    Fault::NameOfParameter { line: i + 1, name }
                }
                Ok(n) => match first {
                    None => {
                        out.push(n);
                        continue;
                    }
                    Some(first) => Fault::NameRepeated {
                        line: i + 1,
                        name,
                        first: first + 1,
                    },
                },
            };
            self.faults.push(&format!("/steps/{i}/name"), fault);
        }
        out
    }

    /// The third phase: each call is one that a step can make.
    fn callees(&mut self) {
        for (i, line) in self.lines.iter().enumerate() {
            for (form, path) in calls(&line.form, &format!("/steps/{i}/value")) {
                if let Form::Call {
                    function, found, ..
                } = form
                    && *found != Found::Program
                    && let Err(why) = target(found, self.lookup)
                {
                    let fault = Fault::Callee {
                        at: self.at(i),
                        function: Written::Host(function.clone()),
                        mapped: false,
                        why,
                    };
                    self.faults.push(&format!("{path}/callee"), fault);
                }
            }
        }
    }

    /// The fourth phase, for the line `i`: its value, or `None` with the
    /// refusals of its arguments.
    fn value(&mut self, i: usize) -> Option<ReadValue<'a, C>> {
        let path = format!("/steps/{i}/value");
        match &self.lines[i].form {
            Form::If {
                condition,
                then,
                otherwise,
            } => {
                let then = self.branch(i, then, &format!("{path}/then"));
                let otherwise =
                    (otherwise.as_ref()).map(|o| self.branch(i, o, &format!("{path}/otherwise")));
                Some(ReadValue::If {
                    condition,
                    then: then?,
                    otherwise: match otherwise {
                        Some(o) => Some(o?),
                        None => None,
                    },
                })
            }
            form => self.action(i, form, &path).map(ReadValue::Always),
        }
    }

    fn branch(&mut self, i: usize, form: &'a Form<C>, path: &str) -> Option<ReadBranch<'a, C>> {
        match path_of(form) {
            Some(names) => self.source(i, form, &names, path).map(ReadBranch::Earlier),
            None => self.action(i, form, path).map(ReadBranch::Action),
        }
    }

    fn action(&mut self, i: usize, form: &'a Form<C>, path: &str) -> Option<ReadAction<'a, C>> {
        // The phases before refuse a form other than a call and a call
        // without a target.
        let Form::Call { found, args, .. } = form else {
            return None;
        };
        if *found == Found::Program {
            return self.program(i, args, path).map(ReadAction::Program);
        }
        let t = target(found, self.lookup).ok()?;
        let at = self.at(i);
        let given = matched(&t, &at, args, path, None, &mut self.faults);
        let mut out = Vec::with_capacity(given.len());
        for (name, j) in given {
            // The declaration holds the type and what a question shows as
            // members of the question.
            let path = match t.callee {
                Some(_) => format!("{path}/args/{j}/value"),
                None => format!("{path}/{name}"),
            };
            if let Some(a) = self.argument(i, &t, &name, &args[j].form, &path) {
                out.push((Box::from(name), a));
            }
        }
        let Some(callee) = t.callee else {
            let mut out = out.into_iter();
            let (_, ty) = out.next()?;
            let show = out.next().and_then(|(_, a)| match a {
                ReadArgument::Source(p) => Some(p),
                _ => None,
            });
            return Some(ReadAction::Question { ty, show });
        };
        Some(ReadAction::Call(callee, out))
    }

    /// The argument `form` for the parameter `param` of `t`.
    fn argument(
        &mut self,
        i: usize,
        t: &Target<'_>,
        param: &str,
        form: &'a Form<C>,
        path: &str,
    ) -> Option<ReadArgument<'a, C>> {
        if t.is_map() && param == "f" {
            return match form {
                // The check of the steps reads which constant it is.
                Form::Constant(c) => Some(ReadArgument::Constant(c)),
                form => (self.mapped(i, t, form, path)).map(ReadArgument::Function),
            };
        }
        if let (true, "args", Form::List(items, _)) = (t.is_map(), param, form) {
            return self.further(i, items, path).map(ReadArgument::Named);
        }
        let read = match form {
            Form::Call { .. } => self.output_name(i, t, param, form, path)?,
            Form::List(items, whole) => {
                ReadArgument::List(self.items(i, param, items, path)?, whole.as_ref())
            }
            form => self.plain(i, form, path)?,
        };
        let is_source = matches!(read, ReadArgument::Source(_));
        if t.callee.is_none() && is_source != (param == "show") {
            let (takes, given) = if is_source {
                (
                    "a type, such as a struct or an enum",
                    "a value of the workflow",
                )
            } else {
                (
                    "a parameter, an earlier step, or a field of one",
                    "a constant",
                )
            };
            let fault = Fault::Kind {
                at: self.at(i),
                function: t.function.clone(),
                param: param.to_string(),
                takes: Requires::Words(takes),
                given: given.into(),
            };
            self.faults.push(path, fault);
            return None;
        }
        Some(read)
    }

    /// The name in `form`, a call of `output_file()`, which holds a name alone: the function
    /// `t` states the format, and writes the files beside it.
    fn output_name(
        &mut self,
        i: usize,
        t: &Target<'_>,
        param: &str,
        form: &'a Form<C>,
        path: &str,
    ) -> Option<ReadArgument<'a, C>> {
        let call = output_call(form).filter(|_| names_an_output(&t.function, param));
        let Some((_, args)) = call else {
            self.form(i, Site::Argument, form, path);
            return None;
        };
        let read = self.output(i, form, path)?;
        if args.len() > 1 {
            let fault = Fault::NameOfFile {
                at: self.at(i),
                function: t.function.clone(),
                param: param.to_string(),
                name: NameOfFile::Further,
            };
            self.faults.push(path, fault);
            return None;
        }
        Some(ReadArgument::Output(read.name))
    }

    /// An argument that is no list: a constant, a type, or a source.
    fn plain(&mut self, i: usize, form: &'a Form<C>, path: &str) -> Option<ReadArgument<'a, C>> {
        match form {
            Form::Constant(c) => Some(ReadArgument::Constant(c)),
            Form::Name(n, Found::Type(q)) if !self.holds(n) => {
                Some(ReadArgument::Type(FieldType::Named { name: q.clone() }))
            }
            form => {
                let names = path_of(form)?;
                self.source(i, form, &names, path).map(ReadArgument::Source)
            }
        }
    }

    /// The items of a list for `param`, each a constant.
    fn items(
        &mut self,
        i: usize,
        param: &str,
        items: &'a [GivenArgument<C>],
        path: &str,
    ) -> Option<Vec<(Option<&'a str>, ReadArgument<'a, C>)>> {
        let mut out = Vec::with_capacity(items.len());
        for (j, item) in items.iter().enumerate() {
            let path = format!("{path}/args/{j}/value");
            let read = match &item.form {
                Form::List(inner, whole) => (self.items(i, param, inner, &path))
                    .map(|items| ReadArgument::List(items, whole.as_ref())),
                form => self.plain(i, form, &path),
            };
            match read {
                Some(ReadArgument::Source(p)) => {
                    let fault = Fault::ListHolds {
                        at: self.at(i),
                        param: param.to_string(),
                        name: p.first().to_string(),
                    };
                    self.faults.push(&path, fault);
                }
                Some(read) => out.push((item.name.as_deref(), read)),
                None => {}
            }
        }
        (out.len() == items.len()).then_some(out)
    }

    /// The list `args` of `map`, whose items are arguments of the function `f`
    /// by their names.
    fn further(
        &mut self,
        i: usize,
        items: &'a [GivenArgument<C>],
        path: &str,
    ) -> Option<Vec<(Box<str>, ReadArgument<'a, C>)>> {
        let mut out = Vec::with_capacity(items.len());
        for (j, item) in items.iter().enumerate() {
            let path = format!("{path}/args/{j}/value");
            let Some(name) = item.name.as_deref() else {
                let (at, text) = (self.at(i), item.text.clone());
                self.faults.push(&path, Fault::ItemUnnamed { at, text });
                continue;
            };
            let read = match &item.form {
                Form::List(inner, whole) => (self.items(i, name, inner, &path))
                    .map(|items| ReadArgument::List(items, whole.as_ref())),
                form => self.plain(i, form, &path),
            };
            out.extend(read.map(|r| (Box::from(name), r)));
        }
        (out.len() == items.len()).then_some(out)
    }

    /// The typed function that the argument `f` of `map` names.
    fn mapped(
        &mut self,
        i: usize,
        t: &Target<'_>,
        form: &Form<C>,
        path: &str,
    ) -> Option<QualifiedName> {
        let (function, why) = match form {
            Form::Name(n, found) if !self.holds(n) => match (found, target(found, self.lookup)) {
                (Found::Function(q), Ok(_)) => return Some(q.clone()),
                (_, Ok(_)) => (n.clone(), NoStep::NotMapped),
                (_, Err(why)) => (n.clone(), why.of_mapped(self.lookup)),
            },
            form => match path_of(form) {
                Some(names) => (names[names.len() - 1].to_string(), NoStep::NoFunction),
                None => {
                    let fault = Fault::Kind {
                        at: self.at(i),
                        function: t.function.clone(),
                        param: "f".to_string(),
                        takes: Requires::Words("a typed function"),
                        given: "a constant".into(),
                    };
                    self.faults.push(path, fault);
                    return None;
                }
            },
        };
        let fault = Fault::Callee {
            at: self.at(i),
            function: Written::Host(function),
            mapped: true,
            why,
        };
        self.faults.push(path, fault);
        None
    }

    /// Whether `name` is a parameter or a step of the workflow.
    fn holds(&self, name: &str) -> bool {
        self.params.contains(&name) || self.step(name).is_some()
    }

    fn step(&self, name: &str) -> Option<usize> {
        (self.lines.iter()).position(|l| l.name.as_deref() == Some(name))
    }

    /// The path `names`, which the line `i` reads: a parameter, an earlier
    /// step, or a field of one.
    fn source(
        &mut self,
        i: usize,
        form: &Form<C>,
        names: &[&str],
        path: &str,
    ) -> Option<FieldPath> {
        let name = names[0];
        let steps: Vec<Option<&str>> = self.lines.iter().map(|l| l.name.as_deref()).collect();
        let why = match (no_source(i, name, &self.params, &steps), outermost(form)) {
            (Some(NoSource::Unknown(_)), Some(Found::Object)) => Some(NoSource::Outside),
            (Some(NoSource::Unknown(_)), Some(Found::SessionValue)) => Some(NoSource::Session),
            (Some(NoSource::Unknown(near)), Some(Found::Nothing) | None) => {
                Some(NoSource::Unknown(near))
            }
            (Some(NoSource::Unknown(_)), Some(_)) => Some(NoSource::Function),
            (why, _) => why,
        };
        // A field's name that no value holds is that of no source.
        let read = FieldPath::new(names).ok();
        let why = why.or_else(|| read.is_none().then_some(NoSource::Unknown(None)));
        let Some(why) = why else { return read };
        let (at, name) = (self.at(i), name.to_string());
        self.faults.push(path, Fault::Source { at, name, why });
        None
    }
}

/// `(step, name, parameters, steps) -> reason`: why the step at `i` reads no
/// value by `name`, given the names of the parameters and of the steps, or
/// `None` for a parameter or an earlier step.
pub(super) fn no_source(
    i: usize,
    name: &str,
    params: &[&str],
    steps: &[Option<&str>],
) -> Option<NoSource> {
    if params.contains(&name) {
        return None;
    }
    match steps.iter().position(|n| *n == Some(name)) {
        Some(k) if k < i => None,
        Some(k) if k == i => Some(NoSource::Itself),
        Some(_) => Some(NoSource::Later),
        None => {
            let known = params
                .iter()
                .copied()
                .chain(steps[..i].iter().copied().flatten());
            Some(NoSource::Unknown(nearest(name, known).map(String::from)))
        }
    }
}

/// `(target, arguments) -> matches`: the parameter of each argument, with
/// the argument's position in the call, in the order of the parameters and
/// then of the arguments of `...`. An argument with a name matches the
/// parameter of that full name, and one without takes the next positional
/// parameter that no name gives. Where `mapped` states what a map is over, `t` is
/// the function that `map` calls, the first of `args` is the item that `map` gives it, and the
/// others are the arguments at `path`.
pub(super) fn matched<C>(
    t: &Target<'_>,
    at: &Place,
    args: &[GivenArgument<C>],
    path: &str,
    mapped: Option<MapOver>,
    out: &mut Faults,
) -> Vec<(String, usize)> {
    let function = || t.function.clone();
    let mut of: Vec<Option<usize>> = vec![None; t.params.len()];
    let mut further: Vec<(String, usize)> = Vec::new();
    let mut faults: Vec<(usize, Fault)> = Vec::new();
    let mut unknown: Vec<usize> = Vec::new();
    for (j, a) in args.iter().enumerate() {
        let Some(n) = &a.name else { continue };
        let twice = match t.params.iter().position(|p| p.name == n) {
            Some(k) => of[k].replace(j).is_some(),
            None if t.dots => {
                let twice = further.iter().any(|f| f.0 == *n);
                further.push((n.clone(), j));
                twice
            }
            None => {
                unknown.push(j);
                false
            }
        };
        if twice {
            let (at, param) = (at.clone(), n.clone());
            faults.push((
                j,
                Fault::Twice {
                    at,
                    function: function(),
                    param,
                },
            ));
        }
    }
    for (j, a) in args.iter().enumerate().filter(|(_, a)| a.name.is_none()) {
        match of[..t.positional].iter().position(Option::is_none) {
            Some(k) => of[k] = Some(j),
            None if t.dots => faults.push((
                j,
                Fault::DotsUnnamed {
                    at: at.clone(),
                    function: function(),
                    text: a.text.clone(),
                },
            )),
            None => unknown.push(j),
        }
    }
    // The parameters without an argument, from the k-th.
    let free = |k: usize| -> Vec<String> {
        (t.params.iter().zip(&of).skip(k))
            .filter(|(_, j)| j.is_none())
            .map(|(p, _)| p.name.to_string())
            .collect()
    };
    let any_unknown = !unknown.is_empty();
    for j in unknown {
        let a = &args[j];
        let (positional, free) = match a.name {
            Some(_) => (Vec::new(), free(0)),
            None => (
                (t.params[..t.positional].iter().map(|p| p.name.to_string())).collect(),
                free(t.positional),
            ),
        };
        let argument = Unmatched {
            name: a.name.clone(),
            text: a.text.clone(),
        };
        let fault = Fault::Unmatched {
            at: at.clone(),
            function: function(),
            positional,
            free,
            argument,
        };
        faults.push((j, fault));
    }
    faults.sort_by_key(|f| f.0);
    for (j, fault) in faults {
        let j = j - usize::from(mapped.is_some());
        out.push(&format!("{path}/args/{j}"), fault);
    }
    let params: Vec<String> = (t.params.iter().zip(&of))
        .filter(|(p, j)| p.required && j.is_none())
        .map(|(p, _)| p.name.to_string())
        .collect();
    // An argument that matches no parameter may be one that is missing.
    if !params.is_empty() && !any_unknown {
        let function = function();
        out.push(
            path,
            Fault::Missing {
                at: at.clone(),
                function,
                params,
                mapped,
            },
        );
    }
    (t.params.iter().zip(of))
        .filter_map(|(p, j)| Some((p.name.to_string(), j?)))
        .chain(further)
        .collect()
}

/// What the first name of a path names in the host's code.
fn outermost<C>(form: &Form<C>) -> Option<&Found> {
    match form {
        Form::Name(_, found) => Some(found),
        Form::Member(of, _) => outermost(of),
        _ => None,
    }
}

#[cfg(test)]
pub(super) mod tests;

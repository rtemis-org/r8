//! The body of a workflow: the tree of its lines, as a host reads them from
//! its own syntax, and the reader that turns the tree into steps.
//!
//! The host judges nothing: a construct that no step holds has a form in the
//! tree, and a name states what it names in the host's code. [`read_body`]
//! checks in phases, the forms, the steps' names, and what they call, and
//! gives every refusal of the first phase that has one.

use super::body_fault::{BodyFault as Fault, Misplaced, NoStep, Place, Site};
use crate::ir::check::DeclError;
use crate::ir::decl::{FieldDef, MethodDef, ParamDef, VariantKind};
use crate::ir::decl_error::DeclErrorKind;
use crate::ir::document::TypeDef;
use crate::ir::{Callee, Logic};
use crate::name::{Name, QualifiedName};
use crate::rules::TypeLookup;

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
    /// A list of expressions, each with its name where it has one.
    List(Vec<GivenArgument<C>>),
    /// A constant, which the host reads.
    Constant(C),
    /// Lines in a block, such as R's braces.
    Block,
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
    /// A change of a part of a value, such as `x$a <- 1`.
    Replacement,
    /// An argument that a comma announces and the call leaves empty.
    EmptyArgument,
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
    /// A workflow.
    Workflow(QualifiedName),
    /// A function without types: its parameters, each with its default in the
    /// host's code.
    Plain(Vec<(String, Option<String>)>),
    /// An object that is none of these.
    Object,
    /// Nothing.
    Nothing,
}

/// The generics of R8 without a return type whose result follows from their
/// arguments. They are named here because no declaration holds the rule of
/// its result; a rule beside each declaration takes the place of this list.
const COMPUTED_RESULT: [&str; 3] = ["map", "select", "drop"];

/// What a step calls, with the parameters that its arguments match.
struct Target<'a> {
    /// `None` for `question()`.
    callee: Option<Callee>,
    /// The qualified name of the function, for a message.
    function: String,
    /// Each parameter but `...`, and whether a call must give it.
    params: Vec<(&'a str, bool)>,
    /// The number of parameters, from the first, that an argument without a
    /// name matches.
    positional: usize,
    /// The function takes further arguments through `...`.
    dots: bool,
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
                .map(|p| (p.name(), p.is_required()))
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
                .map(|f| (f.name.as_str(), f.is_required()))
                .collect(),
            positional: fields.len(),
            dots: false,
        }
    }
}

/// `(function, lookup) -> target`: what `found` calls, or why no step can.
fn target<'a>(found: &Found, lookup: &'a dyn TypeLookup) -> Result<Target<'a>, NoStep> {
    match found {
        Found::Function(q) => {
            let f = lookup.function_of(q).ok_or(NoStep::Undeclared)?;
            if f.return_type.is_none() {
                return Err(NoStep::NoReturnType);
            }
            let callee = Callee::Function(q.clone());
            Ok(Target::of_params(
                callee,
                q.to_string(),
                &f.params,
                f.positional,
            ))
        }
        Found::Generic { trait_name, method } => {
            let m: &MethodDef = (lookup.trait_of(trait_name))
                .and_then(|t| t.methods.iter().find(|m| m.name.as_str() == method))
                .ok_or(NoStep::Undeclared)?;
            let ns = &trait_name.namespace;
            let computed = ns.as_str() == "R8" && COMPUTED_RESULT.contains(&method.as_str());
            if m.return_type.is_none() && !computed {
                return Err(NoStep::NoReturnType);
            }
            // The method's identifier names one method of the namespace, where
            // the trait's name may stand for several.
            let id = Name::new(m.name.host_identifier()).map_err(|_| NoStep::Undeclared)?;
            let q = QualifiedName::new(ns.clone(), id);
            let function = format!("{ns}::{method}");
            Ok(Target::of_params(
                Callee::Generic(q),
                function,
                &m.params,
                m.positional,
            ))
        }
        Found::Type(q) => match lookup.find(q).ok_or(NoStep::Undeclared)? {
            TypeDef::Struct(s) => {
                let callee = Callee::Struct(q.clone());
                Ok(Target::of_fields(callee, q.to_string(), &s.fields))
            }
            TypeDef::Table(_) => Err(NoStep::TableType),
            TypeDef::Enum(_) => Err(NoStep::Enum),
        },
        Found::Variant(q, v) => {
            let Some(TypeDef::Enum(e)) = lookup.find(q) else {
                return Err(NoStep::Undeclared);
            };
            let v = (e.variants.iter().find(|d| d.name == *v)).ok_or(NoStep::Undeclared)?;
            let fields = match &v.kind {
                VariantKind::Unit => return Err(NoStep::NoFunction),
                VariantKind::Struct { fields, .. } => fields,
                VariantKind::Newtype { of } => match lookup.find(of) {
                    Some(TypeDef::Struct(s)) => &s.fields,
                    _ => return Err(NoStep::Undeclared),
                },
            };
            let callee = Callee::Variant(q.clone(), v.name.clone());
            Ok(Target::of_fields(callee, format!("{q}@{}", v.name), fields))
        }
        Found::Question => Ok(Target {
            callee: None,
            function: "R8::question".to_string(),
            params: vec![("type", true), ("show", false)],
            positional: 1,
            dots: false,
        }),
        Found::Workflow(_) => Err(NoStep::Workflow),
        Found::Plain(params) => Err(NoStep::Plain(params.clone())),
        Found::Object => Err(NoStep::NoFunction),
        Found::Nothing => Err(NoStep::Undeclared),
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
        Form::List(_) | Form::Constant(_) => Misplaced::Constant,
        Form::Block => Misplaced::Block,
        Form::Other(o) => Misplaced::Other(o.clone()),
    }
}

/// The refusals of a phase, each at its path.
#[derive(Default)]
struct Faults(Vec<DeclError>);

impl Faults {
    fn push(&mut self, path: &str, fault: Fault) {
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
    faults: Faults,
}

/// `(lines, parameters, lookup) -> names, or refusals`: the steps' names of the
/// body `lines` of a workflow of the parameters `params`, against the declarations
/// of `lookup`; or every refusal of the first phase that has one, at paths of
/// the workflow's declaration.
pub(crate) fn read_body<'a, C>(
    lines: &'a [Line<C>],
    params: &'a [ParamDef],
    lookup: &'a dyn TypeLookup,
) -> Result<Vec<Name>, Vec<DeclError>> {
    let mut r = Reader {
        lines,
        params: params.iter().map(ParamDef::name).collect(),
        lookup,
        faults: Faults::default(),
    };
    r.forms();
    std::mem::take(&mut r.faults).end()?;
    let names = r.names();
    std::mem::take(&mut r.faults).end()?;
    r.callees();
    std::mem::take(&mut r.faults).end()?;
    Ok(names)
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
                Form::Call { args, .. } => self.arguments_form(i, args, &path),
                Form::If {
                    then, otherwise, ..
                } => {
                    self.branch_form(i, then, &format!("{path}/then"));
                    if let Some(o) = otherwise {
                        self.branch_form(i, o, &format!("{path}/otherwise"));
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

    fn branch_form(&mut self, i: usize, form: &Form<C>, path: &str) {
        match form {
            Form::Call { args, .. } => self.arguments_form(i, args, path),
            f if path_of(f).is_some() => {}
            other => self.form(i, Site::Branch, other, path),
        }
    }

    fn arguments_form(&mut self, i: usize, args: &[GivenArgument<C>], path: &str) {
        for (j, a) in args.iter().enumerate() {
            let path = format!("{path}/args/{j}/value");
            match &a.form {
                Form::Constant(_) => {}
                Form::List(items) => self.arguments_form(i, items, &path),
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
                    && let Err(why) = target(found, self.lookup)
                {
                    self.callee(i, function, why, &format!("{path}/callee"));
                }
            }
        }
    }

    fn callee(&mut self, i: usize, function: &str, why: NoStep, path: &str) {
        let (at, function) = (self.at(i), function.to_string());
        self.faults.push(path, Fault::Callee { at, function, why });
    }
}

#[cfg(test)]
mod tests;

//! The builder of a workflow: the call that declares it, as a host captured
//! it, to the declaration.
//!
//! The host reads each constant of the body once, at the declaration, and
//! states what it is ([`ConstantSpec`]). At a parameter with a type, the
//! constant is read as a parameter's default is, so that a constant and a
//! default of one type take the same values. At a parameter without one, the
//! type follows from the value ([`constant_type`]), and the names of columns
//! are a vector of texts.

use super::body::{
    Body, ReadAction, ReadArgument, ReadBranch, ReadStep, ReadValue, Target, callee_target,
    read_body,
};
use super::body_fault::{
    BodyFault as Fault, ConstantFault, NameOfFile, NoSource, PathOfFile, Place, Requires,
};
use super::function::{BodySpec, FunctionSpec, NamespaceSpec, check_function};
use super::method::return_type;
use super::params::{
    ConstantKind, Observed, ParamSpec, ParamsOf, TextSpec, TypeSpec, Unheld, check_params,
    constant_value, mixed_kinds, params_within,
};
use super::{BuildError, character, vec, with_missing};
use crate::access::{Access, infer_column_type};
use crate::diagnostic::Received;
use crate::diagnostic::conversions::{Conversions, Named, Subject};
use crate::ir::check::{DeclError, workflow_constant_error};
use crate::ir::decl::{FieldDef, ReturnType, VariantKind, null_default};
use crate::ir::decl_error::DeclErrorKind;
use crate::ir::program::is_file_name;
use crate::ir::{
    Action, Argument, Branch, CalcDef, Callee, Constant, FieldPath, FieldType, Literal, Logic,
    ParamDef, QuestionDef, RuleDef, Step, StepCall, StepValue, TypeDef, WorkflowDef,
};
use crate::metadata::ColumnKind;
use crate::name::QualifiedName;
use crate::problem::Segment;
use crate::registry::{names_an_output, takes_a_file};
use crate::rules::TypeLookup;

/// A constant of a workflow's body, as the host read it; `V` is the host's
/// value ([`Access`]).
#[derive(Debug, Clone, PartialEq)]
pub enum ConstantSpec<V> {
    /// The host's null.
    Null,
    /// A value.
    Value {
        /// The value.
        value: V,
        /// The kind of each element that the body writes, a missing one left
        /// out; empty for a value that an object of the host gives.
        kinds: Vec<ConstantKind>,
        /// It is one value: R's vector of one item, or Python's scalar.
        one: bool,
        /// The declared type of an object of one.
        of: Option<QualifiedName>,
        /// The value in the host's terms, which a refusal states.
        received: Received,
    },
    /// `rule()`, or the problem of its reading.
    Rule(Result<RuleDef, DeclError>),
    /// `calc()`, or the problem of its reading.
    Calc(Result<CalcDef, DeclError>),
    /// `each()`, or the problem of its reading.
    Each(Result<Logic, DeclError>),
    /// `type_*()`, or the problem of its reading.
    Type(Result<FieldType, BuildError>),
    /// A value that no workflow holds.
    Unheld(UnheldConstant),
    /// An expression whose evaluation fails.
    Failed {
        /// The expression's text.
        text: String,
        /// The host's message.
        condition: String,
    },
}

/// A value of the host that no constant of a workflow holds.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum UnheldConstant {
    /// A function.
    Function,
    /// A table.
    Table,
    /// An object of a class of the host, by the class's name.
    Object(String),
    /// An expression that the host evaluates at the declaration and that reads
    /// a parameter or a step of the workflow, by its name.
    Reads(String),
}

mod program;

/// The call that declares a workflow.
#[derive(Debug, Clone, PartialEq)]
pub struct WorkflowSpec<'p, V> {
    /// The workflow's name, where the call gives one string.
    pub name: Option<String>,
    /// The namespace of the declaration.
    pub namespace: NamespaceSpec,
    /// The function given.
    pub function: BodySpec,
    /// The function's parameters.
    pub params: &'p [ParamSpec<V>],
    /// The function's body, which the host reads once
    /// [`check_workflow_call`] accepts the parts before it.
    pub body: Body<ConstantSpec<V>>,
    /// The type of the workflow's result.
    pub return_type: Option<TypeSpec>,
    /// The rules over the parameters, or the problem of the first that does
    /// not read.
    pub rules: Result<Vec<RuleDef>, DeclError>,
    /// What the workflow does.
    pub description: TextSpec,
}

/// A workflow built from its call.
#[derive(Debug, Clone, PartialEq)]
pub struct BuiltWorkflow {
    /// The declaration, which the registry checks and holds.
    pub decl: WorkflowDef,
    /// The changes of storage of the constants, each at its step and its
    /// parameter, which the host states in one message once the registry holds
    /// the declaration.
    pub conversions: Conversions,
}

/// `call -> qualified name`: the name of the workflow that a call declares,
/// or the refusal of the first part before the parameters that has one, as
/// [`check_function`] gives it.
pub fn check_workflow_call<V>(spec: &WorkflowSpec<'_, V>) -> Result<QualifiedName, Vec<DeclError>> {
    check_function(&FunctionSpec::<V> {
        name: spec.name.clone(),
        namespace: spec.namespace.clone(),
        body: spec.function.clone(),
        params: &[],
        refuses_dots: false,
        unchecked_return: None,
        masked: None,
        return_type: None,
        rules: Ok(Vec::new()),
        ensures: Ok(Vec::new()),
        description: spec.description.clone(),
        version: 1,
        typed: Some("strict".to_string()),
    })
}

/// `name -> refusal`: that of a condition whose `val()` reads the parameter or
/// the step `name`, which has no value until the workflow runs.
pub fn condition_reads(name: &str) -> DeclError {
    let name = name.to_string();
    let kind = DeclErrorKind::WorkflowBody(Box::new(Fault::ValReads { name }));
    DeclError::of_kind("", kind)
}

/// `(line, step, name) -> refusal`: that of the value `name` of a session in a rule or a
/// condition of the step `step` at the line `line`, from 1.
pub fn session_value_read(line: usize, step: Option<&str>, name: &str) -> DeclError {
    let at = Place {
        line,
        name: step.map(String::from),
    };
    let (name, why) = (name.to_string(), NoSource::Session);
    let kind = DeclErrorKind::WorkflowBody(Box::new(Fault::Source { at, name, why }));
    DeclError::of_kind("", kind)
}

/// `(text, message) -> refusal`: that of the condition `text`, whose evaluation
/// of `val()` fails with the host's message `condition`.
pub fn condition_failed(text: String, condition: String) -> DeclError {
    let fault = Fault::ConditionFailed { text, condition };
    DeclError::of_kind("", DeclErrorKind::WorkflowBody(Box::new(fault)))
}

/// `(call, host, registry) -> declaration`: a workflow's declaration, or each
/// refusal of the first part that has one: those of [`check_workflow_call`],
/// the parameters, the return type, the rules, the body's lines, and the
/// constants. The registry checks the steps against what they call
/// ([`crate::registry::Registry::declare_workflow_for`]).
pub fn workflow<'a, V: Access<'a>>(
    spec: WorkflowSpec<'_, V>,
    observed: Observed,
    lookup: &dyn TypeLookup,
) -> Result<BuiltWorkflow, Vec<DeclError>> {
    let qname = check_workflow_call(&spec)?;
    let boundary = check_params(spec.params, ParamsOf::Function, observed)?;
    let built = params_within(spec.params, boundary, &[], "/params", observed, lookup)?;
    let untyped: Vec<DeclError> = (built.params.iter().enumerate())
        .filter_map(|(i, p)| untyped_param(p, &format!("/params/{i}")))
        .collect();
    if !untyped.is_empty() {
        return Err(untyped);
    }
    let one = |e| vec![e];
    let return_type = (spec.return_type)
        .map(|t| return_type(t, false, "/return_type"))
        .transpose()
        .map_err(one)?
        .and_then(|t| match t {
            ReturnType::Type(t) => Some(*t),
            ReturnType::SelfType(_) => None,
        });
    let rules = spec.rules.map_err(one)?;
    let text_of = |c: &ConstantSpec<V>| match c {
        ConstantSpec::Value { value, .. } if !value.is_absent() => {
            value.character().ok().map(|t| t.into_owned())
        }
        _ => None,
    };
    let read = read_body(&spec.body, &built.params, lookup, &text_of)?;
    let mut c = Constants {
        lookup,
        observed,
        params: &built.params,
        faults: Vec::new(),
        conversions: Conversions::default(),
    };
    let steps = (read.into_iter().enumerate())
        .filter_map(|(i, s)| c.step(i, s))
        .collect();
    let (faults, conversions) = (c.faults, c.conversions);
    if !faults.is_empty() {
        return Err(faults);
    }
    let TextSpec::Text(description) = spec.description else {
        unreachable!("the check of the call refuses another description")
    };
    Ok(BuiltWorkflow {
        decl: WorkflowDef {
            name: qname.name,
            description,
            params: built.params,
            positional: built.boundary.positional,
            return_type,
            rules,
            steps,
            reached: Vec::new(),
        },
        conversions,
    })
}

/// `workflow_param_untyped` for the parameter `p` at `path`, `None` for one
/// that has a type.
pub(crate) fn untyped_param(p: &ParamDef, path: &str) -> Option<DeclError> {
    p.ty().is_none().then(|| {
        let param = Some(p.name()).filter(|n| *n != "...").map(String::from);
        let kind = DeclErrorKind::WorkflowBody(Box::new(Fault::ParamUntyped { param }));
        DeclError::of_kind(path, kind)
    })
}

/// `value -> type`: the type of a constant at a parameter without a type, from
/// the kind that the host's value states, which is part of the workflow's
/// hash; `None` for a value of no kind of a column, such as R's `raw(1)`.
///
/// | R | Python | Type of one value |
/// |---|---|---|
/// | `TRUE` | `True` | an option of a logical |
/// | `1L` | `1` | an option of an integer |
/// | `1` | `1.0` | an option of a double |
/// | `"a"` | `"a"` | an option of a text |
/// | a `Date` | a `date` | an option of a date |
/// | a `POSIXct` | a `datetime` with a zone | an option of a date-time of the zone that the value states |
/// | an `r8_civil_datetime` | a `datetime` without one | an option of a civil date-time |
/// | a factor | a categorical | a factor of its levels, in their order, that admits a missing cell |
///
/// So `1L` and `1` in R are two constants, and Python's `1` is R's `1L`. A
/// value that is not `one`, such as R's `c(1, 2)` and `character(0)`, is a
/// vector of the type of one value. A missing value has the type of its kind,
/// which R's `NA` states as a logical.
#[doc(hidden)]
pub fn constant_type<'a, V: Access<'a>>(value: V, one: bool) -> Option<FieldType> {
    let ty = infer_column_type(value, "", value)?;
    // A factor's type is that of all its cells.
    if one || matches!(ColumnKind::of(&ty), Some(ColumnKind::Factor { .. })) {
        return Some(ty);
    }
    vec(ty, None, None, false).ok()
}

/// The type of a constant whose value has the type `ty`, at a parameter that
/// names columns of a table and has no type, such as `columns` of `select`:
/// one text or several are the names, a vector of texts, none missing,
/// so that every host states one type for one selection. Another value keeps
/// its type.
fn column_names(ty: FieldType) -> FieldType {
    let item = match &ty {
        FieldType::Vec { element, .. } => element,
        ty => ty,
    };
    if ColumnKind::of(item) != Some(ColumnKind::Character) {
        return ty;
    }
    (character(None, None).and_then(|text| vec(text, None, None, false))).unwrap_or(ty)
}

/// The steps of a body with their constants typed.
struct Constants<'l> {
    lookup: &'l dyn TypeLookup,
    observed: Observed,
    /// The parameters of the workflow.
    params: &'l [ParamDef],
    faults: Vec<DeclError>,
    conversions: Conversions,
}

/// The parameter that a constant is for.
#[derive(Clone, Copy)]
struct For<'a> {
    at: &'a Place,
    function: &'a str,
    param: &'a str,
    ty: Option<&'a FieldType>,
    /// Whether the parameter names columns of a table.
    names_columns: bool,
}

impl Constants<'_> {
    fn step<'a, V: Access<'a>>(
        &mut self,
        i: usize,
        s: ReadStep<'_, ConstantSpec<V>>,
    ) -> Option<Step> {
        let at = Place {
            line: i + 1,
            name: Some(s.name.to_string()),
        };
        let path = format!("/steps/{i}/value");
        let value = match s.value {
            ReadValue::Always(a) => self.action(&at, a, &path).map(StepValue::Always),
            ReadValue::If {
                condition,
                then,
                otherwise,
            } => {
                let condition = self.read(condition, &format!("{path}/condition"));
                let then = self.branch(&at, then, &format!("{path}/then"));
                let otherwise =
                    otherwise.map(|o| self.branch(&at, o, &format!("{path}/otherwise")));
                match (condition, then, otherwise) {
                    (Some(condition), Some(then), None) => Some(StepValue::If {
                        condition,
                        then,
                        otherwise: None,
                    }),
                    (Some(condition), Some(then), Some(Some(o))) => Some(StepValue::If {
                        condition,
                        then,
                        otherwise: Some(o),
                    }),
                    _ => None,
                }
            }
        };
        let name = s.name;
        value.map(|value| Step { name, value })
    }

    /// The expression `read`, or `None` with the problem of its reading, whose
    /// path starts at `path`.
    fn read<T: Clone>(&mut self, read: &Result<T, DeclError>, path: &str) -> Option<T> {
        match read {
            Ok(x) => Some(x.clone()),
            Err(e) => {
                let mut e = e.clone();
                e.path.insert_str(0, path);
                self.faults.push(e);
                None
            }
        }
    }

    fn branch<'a, V: Access<'a>>(
        &mut self,
        at: &Place,
        b: ReadBranch<'_, ConstantSpec<V>>,
        path: &str,
    ) -> Option<Branch> {
        match b {
            ReadBranch::Earlier(p) => Some(Branch::Earlier(p)),
            ReadBranch::Action(a) => self.action(at, a, path).map(Branch::Action),
        }
    }

    fn action<'a, V: Access<'a>>(
        &mut self,
        at: &Place,
        a: ReadAction<'_, ConstantSpec<V>>,
        path: &str,
    ) -> Option<Action> {
        match a {
            ReadAction::Question { ty, show } => {
                let of = For {
                    at,
                    function: "R8::question",
                    param: "type",
                    ty: None,
                    names_columns: false,
                };
                let path = format!("{path}/type");
                let ty = match &ty {
                    ReadArgument::Type(t) => t.clone(),
                    ReadArgument::Constant(
                        c @ (ConstantSpec::Type(_)
                        | ConstantSpec::Failed { .. }
                        | ConstantSpec::Unheld(UnheldConstant::Reads(_))),
                    ) => match self.constant(of, c, &path)? {
                        Constant::Type(t) => t,
                        _ => return None,
                    },
                    _ => {
                        let fault = Fault::Kind {
                            at: at.clone(),
                            function: of.function.to_string(),
                            param: of.param.to_string(),
                            takes: Requires::Words("a type, such as a struct or an enum"),
                            given: "a constant".into(),
                        };
                        self.push(&path, fault);
                        return None;
                    }
                };
                Some(Action::Question(QuestionDef { ty, show }))
            }
            ReadAction::Program(p) => self.program(at, p, path).map(Action::Program),
            ReadAction::Call(callee, args) => {
                // The reader of the body refuses a callee without a target.
                let t = callee_target(&callee, self.lookup).ok()?;
                let mapped = args.iter().find_map(|(n, a)| match a {
                    ReadArgument::Function(q) if &**n == "f" => {
                        callee_target(&Callee::Function(q.clone()), self.lookup).ok()
                    }
                    _ => None,
                });
                let args = self.arguments(at, &t, mapped.as_ref(), args, path)?;
                Some(Action::Call(StepCall { callee, args }))
            }
        }
    }

    /// The arguments `args` of `t`, or `None` with the refusal of each that
    /// has one. The items of `args` of a map are arguments of `mapped`.
    fn arguments<'a, V: Access<'a>>(
        &mut self,
        at: &Place,
        t: &Target<'_>,
        mapped: Option<&Target<'_>>,
        args: Vec<(Box<str>, ReadArgument<'_, ConstantSpec<V>>)>,
        path: &str,
    ) -> Option<Vec<(Box<str>, Argument)>> {
        let n = args.len();
        let mut out = Vec::with_capacity(n);
        for (j, (name, a)) in args.into_iter().enumerate() {
            let path = format!("{path}/args/{j}/value");
            let fault = self.path_of_file(at, &t.function, &name, &a);
            let fault = fault.or_else(|| self.name_of_file(at, &t.function, &name, &a));
            if let Some(fault) = fault {
                self.push(&path, fault);
                continue;
            }
            let read = match a {
                ReadArgument::Source(p) => Some(Argument::Source(p)),
                ReadArgument::Function(q) => Some(Argument::Function(q)),
                ReadArgument::Named(items) => self
                    .arguments(at, mapped.unwrap_or(t), None, items, &path)
                    .map(Argument::Named),
                a => {
                    let a = match a {
                        ReadArgument::Output(c) => ReadArgument::Constant(c),
                        a => a,
                    };
                    let param = t.params.iter().find(|p| p.name == &*name);
                    let of = For {
                        at,
                        function: &t.function,
                        param: &name,
                        ty: param.and_then(|p| p.ty),
                        names_columns: param.is_some_and(|p| p.columns_of.is_some()),
                    };
                    self.item(of, &a, &format!("{path}/constant"))
                        .map(Argument::Constant)
                }
            };
            out.extend(read.map(|a| (name, a)));
        }
        (out.len() == n).then_some(out)
    }

    /// The refusal of a path for a file that a step of r8 reads. A step there reads the files
    /// alone that the workflow takes and its programs write, whose contents a run knows. The
    /// file's descriptor takes `true` and `false` alone: the reader of a step would leave out a
    /// path or a file without a word.
    fn path_of_file<'a, V: Access<'a>>(
        &self,
        at: &Place,
        function: &str,
        param: &str,
        a: &ReadArgument<'_, ConstantSpec<V>>,
    ) -> Option<Fault> {
        if self.observed != Observed::R8 || !takes_a_file(function, "file") {
            return None;
        }
        let (at, function, param) = (at.clone(), function.to_string(), param.to_string());
        let text = match a {
            ReadArgument::Constant(ConstantSpec::Value { value, .. }) => value.character().ok(),
            _ => None,
        };
        match (&*param, a, &text) {
            ("file", _, Some(path)) => {
                let is_free = |n: &&str| self.params.iter().all(|p| p.name() != *n);
                let free = ["data", "file"].into_iter().find(is_free);
                let path = PathOfFile::Constant {
                    path: path.to_string(),
                    free: free.unwrap_or("table_file"),
                };
                Some(Fault::PathOfFile {
                    at,
                    function,
                    param,
                    path,
                })
            }
            ("file", ReadArgument::Source(p), _) => {
                let is_text = |q: &ParamDef| {
                    q.name() == p.first() && matches!(q.ty(), Some(FieldType::Character(_)))
                };
                let is_param = p.names().len() == 1 && self.params.iter().any(is_text);
                is_param.then(|| Fault::PathOfFile {
                    at,
                    function,
                    param,
                    path: PathOfFile::Param(p.first().to_string()),
                })
            }
            ("descriptor", ..) => {
                let given = match a {
                    _ if text.is_some() => "a path in double quotes".into(),
                    ReadArgument::Constant(ConstantSpec::Value { value, .. })
                        if value.logical().is_err() =>
                    {
                        "a value of another type".into()
                    }
                    ReadArgument::Source(p) if !self.may_be_logical(p) => {
                        format!("the value of `{}`", p.names().join(".")).into()
                    }
                    _ => return None,
                };
                Some(Fault::Kind {
                    at,
                    function,
                    param,
                    takes: Requires::Words("`true` or `false`"),
                    given,
                })
            }
            _ => None,
        }
    }

    /// Whether `p` can hold a logical: a parameter of that type, or a field of one. No step gives
    /// a logical.
    fn may_be_logical(&self, p: &FieldPath) -> bool {
        let is_logical = |q: &ParamDef| {
            q.name() == p.first() && (p.names().len() > 1 || q.ty() == Some(&FieldType::Logical))
        };
        self.params.iter().any(is_logical)
    }

    /// The refusal of an argument that does not name a file as a step of r8 writes one: by
    /// `output_file()`, and without a folder, since the run keeps the file in its own.
    fn name_of_file<'a, V: Access<'a>>(
        &self,
        at: &Place,
        function: &str,
        param: &str,
        a: &ReadArgument<'_, ConstantSpec<V>>,
    ) -> Option<Fault> {
        if !names_an_output(function, param) {
            return None;
        }
        let string = |c: &ConstantSpec<V>| match c {
            ConstantSpec::Value { value, .. } => Some(value.character().ok()?.into_owned()),
            _ => None,
        };
        let name = match a {
            ReadArgument::Output(c) => {
                let name = string(c).filter(|n| !is_file_name(n))?;
                NameOfFile::Folder(name)
            }
            _ if self.observed != Observed::R8 => return None,
            ReadArgument::Constant(c) => NameOfFile::Path(string(c)?),
            ReadArgument::Source(p) => NameOfFile::Source(p.names().join(".")),
            _ => return None,
        };
        Some(Fault::NameOfFile {
            at: at.clone(),
            function: function.to_string(),
            param: param.to_string(),
            name,
        })
    }

    /// The constant that the argument `a`, no source and no function, gives.
    fn item<'a, V: Access<'a>>(
        &mut self,
        of: For<'_>,
        a: &ReadArgument<'_, ConstantSpec<V>>,
        path: &str,
    ) -> Option<Constant> {
        match a {
            ReadArgument::Type(t) => Some(Constant::Type(t.clone())),
            ReadArgument::Constant(c) => self.constant(of, c, path),
            // A list of values is a value of the parameter's type.
            ReadArgument::List(_, Some(whole)) if of.ty.is_some() => self.constant(of, whole, path),
            ReadArgument::List(items, _) => {
                let of = For { ty: None, ..of };
                let read: Vec<_> = (items.iter().enumerate())
                    .map(|(k, (name, a))| {
                        let c = self.item(of, a, &format!("{path}/items/{k}/constant"))?;
                        Some((name.map(Box::from), c))
                    })
                    .collect();
                (read.into_iter().collect::<Option<_>>()).map(Constant::List)
            }
            ReadArgument::Source(_)
            | ReadArgument::Output(_)
            | ReadArgument::Function(_)
            | ReadArgument::Named(_) => None,
        }
    }

    fn constant<'a, V: Access<'a>>(
        &mut self,
        of: For<'_>,
        c: &ConstantSpec<V>,
        path: &str,
    ) -> Option<Constant> {
        let why = match c {
            ConstantSpec::Rule(r) => {
                return self.read(r, &format!("{path}/rule")).map(Constant::Rule);
            }
            ConstantSpec::Calc(r) => return self.read(r, path).map(Constant::Calc),
            ConstantSpec::Each(r) => return self.read(r, path).map(Constant::Each),
            ConstantSpec::Type(Ok(t)) => return Some(Constant::Type(t.clone())),
            ConstantSpec::Type(Err(e)) => {
                let e = DeclError::of_build(format!("{path}/type"), e.clone());
                self.faults.push(e);
                return None;
            }
            ConstantSpec::Null => {
                let null = (of.ty)
                    .and_then(|ty| null_default(ty, self.observed.scalar_null(), "", "").ok()?);
                match (null, of.ty) {
                    (Some(value), Some(ty)) => {
                        let ty = ty.clone();
                        return Some(Constant::Value { ty, value });
                    }
                    (_, ty) => ConstantFault::Null(ty.map(|t| Box::new(t.clone()))),
                }
            }
            ConstantSpec::Unheld(u) => ConstantFault::Unheld(u.clone()),
            ConstantSpec::Failed { text, condition } => ConstantFault::Failed {
                text: text.clone(),
                condition: condition.clone(),
            },
            ConstantSpec::Value {
                value,
                kinds,
                one,
                of: object,
                received,
            } => {
                if let Some(kinds) = mixed_kinds(kinds) {
                    ConstantFault::Mixed(kinds)
                } else if let Some(ty) = (of.ty.cloned())
                    .or_else(|| object.clone().map(|name| FieldType::Named { name }))
                    .or_else(|| match constant_type(*value, *one) {
                        Some(ty) if of.names_columns => Some(column_names(ty)),
                        ty => ty,
                    })
                    // `missing` of r8 states no kind, and is R's `NA`, a logical.
                    .or_else(|| {
                        value
                            .is_absent()
                            .then(|| with_missing(FieldType::Logical, true))
                    })
                {
                    return self.value(of, *value, ty, path);
                } else {
                    ConstantFault::Untyped(Box::new(received.clone()))
                }
            }
        };
        let fault = Fault::Constant {
            at: of.at.clone(),
            function: of.function.to_string(),
            param: of.param.to_string(),
            why,
        };
        self.push(path, fault);
        None
    }

    /// The value `value` of the type `ty`, or `None` with its refusal.
    fn value<'a, V: Access<'a>>(
        &mut self,
        of: For<'_>,
        value: V,
        ty: FieldType,
        path: &str,
    ) -> Option<Constant> {
        let error = match constant_value(value, &ty, self.lookup) {
            Ok((value, mut changes)) => {
                for c in &mut changes {
                    c.path = format!("/{}{}", of.param, c.path);
                    c.segments.insert(0, Segment::Field(of.param.to_string()));
                }
                let step = of.at.name.clone().unwrap_or_default();
                let function = of.function.to_string();
                let subject = Subject::given_values(Named::Step { step, function });
                self.conversions.add(subject, changes);
                return Some(Constant::Value { ty, value });
            }
            Err(Unheld::Refused(e)) => *e,
            Err(Unheld::Unwritten(e)) => e.into_value_error(),
        };
        let e = workflow_constant_error(&format!("{path}/value"), of.param, error);
        self.faults.push(e);
        None
    }

    fn push(&mut self, path: &str, fault: Fault) {
        let kind = DeclErrorKind::WorkflowBody(Box::new(fault));
        self.faults.push(DeclError::of_kind(path, kind));
    }
}

/// The greatest size of a constant in its stored form, in bytes.
const MAX_CONSTANT: usize = 64 * 1024;

/// `(type, value, lookup) -> fault`: why no declaration holds the value
/// `value` of the type `ty`: a value of a type with a `sensitive` field, whose
/// values a declaration would show, or one of more than 64 KiB.
pub(super) fn unheld_value(
    ty: &FieldType,
    value: &Literal,
    lookup: &dyn TypeLookup,
) -> Option<ConstantFault> {
    let mut types = Vec::new();
    ty.collect_named_types(true, &mut types);
    concrete_types(value, &mut types);
    if let Some((ty, field)) = sensitive_field(types, lookup) {
        return Some(ConstantFault::Sensitive { ty, field });
    }
    let bytes = crate::record::literal_bytes(value).len();
    (bytes > MAX_CONSTANT).then_some(ConstantFault::Size(bytes))
}

/// Pushes the concrete types that the value `value` states.
fn concrete_types<'t>(value: &'t Literal, out: &mut Vec<&'t QualifiedName>) {
    match value {
        Literal::List(xs) => xs.iter().for_each(|x| concrete_types(x, out)),
        Literal::Record(m) | Literal::Map(m) => m.iter().for_each(|(_, x)| concrete_types(x, out)),
        Literal::Variant { value, .. } => {
            (value.members().iter()).for_each(|(_, x)| concrete_types(x, out));
        }
        Literal::Concrete { ty, value } => {
            out.push(ty);
            concrete_types(value, out);
        }
        _ => {}
    }
}

/// The first `sensitive` field that a value of the types `types` may hold,
/// with its type.
fn sensitive_field<'t>(
    types: Vec<&'t QualifiedName>,
    lookup: &'t dyn TypeLookup,
) -> Option<(QualifiedName, String)> {
    let mut queue = types;
    let mut i = 0;
    while let Some(q) = queue.get(i).copied() {
        i += 1;
        if queue[..i - 1].contains(&q) {
            continue;
        }
        let mut fields: Vec<&FieldDef> = Vec::new();
        match lookup.find(q) {
            Some(TypeDef::Struct(s)) => fields.extend(&s.fields),
            Some(TypeDef::Table(t)) => fields.extend(t.columns.iter().map(|c| &c.field)),
            Some(TypeDef::Enum(e)) => {
                for v in &e.variants {
                    match &v.kind {
                        VariantKind::Unit => {}
                        VariantKind::Struct { fields: f, .. } => fields.extend(f),
                        VariantKind::Newtype { of } => queue.push(of),
                    }
                }
            }
            None => {}
        }
        for f in fields {
            if f.sensitive {
                return Some((q.clone(), f.name.to_string()));
            }
            f.ty.collect_named_types(true, &mut queue);
        }
    }
    None
}

#[cfg(test)]
mod tests;

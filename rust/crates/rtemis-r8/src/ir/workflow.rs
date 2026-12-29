//! The declaration of a workflow: a function whose body is held as a graph of
//! steps, each a call, a question, the start of command line programs, or a
//! choice between two of these.
//!
//! A step reads the workflow's parameters and the steps before it by their
//! names, so the order of the steps is an order in which they can run. The
//! names and the order are part of the declaration's identity
//! ([`crate::identity::workflow_digest`]).

use super::decl::{FunctionDef, ParamDef, ReturnType, RuleDef, Typed};
use super::literal::Literal;
use super::logic::{FieldPath, Logic};
use super::program::ProgramStep;
use super::types::FieldType;
use crate::identity::Reached;
use crate::name::{Name, QualifiedName};

/// `new_workflow()`: a workflow, called by its name with typed arguments.
#[derive(Debug, Clone, PartialEq)]
pub struct WorkflowDef {
    /// The workflow's name.
    pub name: Name,
    /// The workflow's description.
    pub description: String,
    /// The parameters, in order, each with a type; none dispatches, and none
    /// is `...`.
    pub params: Vec<ParamDef>,
    /// The number of parameters, from the first, that an argument matches
    /// by its position or by its name, as for a function
    /// ([`FunctionDef::positional`]). Absent, every parameter is positional.
    pub positional: Option<usize>,
    /// The type of the workflow's result as the declaration states it.
    /// Absent, the result has the type of the last step.
    pub return_type: Option<FieldType>,
    /// The rules over the parameters, which every call satisfies after each
    /// argument satisfies its type.
    pub rules: Vec<RuleDef>,
    /// The steps, in the order of the body's lines. The value of the last is
    /// the workflow's result.
    pub steps: Vec<Step>,
    /// What the workflow reaches, as the check of its steps found it: each
    /// type, function, generic, and trait with its own digest and who provides it
    /// ([`crate::identity::reached`]). Empty for a declaration that no registry
    /// has checked, and left out of a document.
    pub reached: Vec<Reached>,
}

impl WorkflowDef {
    /// The workflow as a function of its parameters, from which the schema
    /// and the documents of its call derive: strict, since every parameter
    /// has a type, of version 1, without guarantees, and with the return type
    /// that the declaration states.
    pub fn signature(&self) -> FunctionDef {
        FunctionDef {
            name: self.name.clone(),
            description: self.description.clone(),
            version: 1,
            params: self.params.clone(),
            positional: self.positional,
            return_type: self
                .return_type
                .as_ref()
                .map(|t| ReturnType::Type(Box::new(t.clone()))),
            rules: self.rules.clone(),
            ensures: Vec::new(),
            typed: Typed::Strict,
            stochastic: false,
            on: None,
        }
    }
}

/// A step of a workflow: a line of its body, `name <- value`.
#[derive(Debug, Clone, PartialEq)]
pub struct Step {
    /// The step's name, distinct from every other step's and from every
    /// parameter's.
    pub name: Name,
    /// What gives the step its value.
    pub value: StepValue,
}

/// What gives a step its value.
#[derive(Debug, Clone, PartialEq)]
pub enum StepValue {
    /// One action, which every run takes.
    Always(Action),
    /// `if (condition) then else otherwise`.
    If {
        /// The condition, over the parameters and the earlier steps, which
        /// gives one logical.
        condition: Logic,
        /// What gives the value where the condition holds.
        then: Branch,
        /// What gives the value where the condition does not hold. Without
        /// it, the step is then absent.
        otherwise: Option<Branch>,
    },
}

/// A side of a condition: what gives the step its value there.
#[derive(Debug, Clone, PartialEq)]
pub enum Branch {
    /// An action.
    Action(Action),
    /// The value of an earlier step or of a field of one.
    Earlier(FieldPath),
}

/// An action that gives a value.
#[derive(Debug, Clone, PartialEq)]
pub enum Action {
    /// A call of a function, a generic, or a constructor.
    Call(StepCall),
    /// `question()`: a value that a person or a model gives.
    Question(QuestionDef),
    /// `program()`: the files that command line programs write.
    Program(ProgramStep),
}

/// A call that a step makes.
#[derive(Debug, Clone, PartialEq)]
pub struct StepCall {
    /// What the step calls.
    pub callee: Callee,
    /// The arguments that the call gives, each by the full name of its
    /// parameter or field, in the order that the callee declares; an argument
    /// that the callee's `...` takes has its own name, after the others.
    /// A name is text, since a parameter's may hold a period.
    pub args: Vec<(Box<str>, Argument)>,
}

/// What a step calls, by its qualified name.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum Callee {
    /// A typed function.
    Function(QualifiedName),
    /// The generic of a trait's method, by the trait's namespace and the
    /// method's identifier ([`crate::name::MethodName::host_identifier`]),
    /// which names one method of the namespace: a trait may have several.
    Generic(QualifiedName),
    /// The constructor of a struct.
    Struct(QualifiedName),
    /// The constructor of an enum's variant.
    Variant(QualifiedName, Name),
}

impl Callee {
    /// The qualified name of the function, the generic, or the type; for a
    /// variant, that of its enum.
    pub fn qualified_name(&self) -> &QualifiedName {
        match self {
            Callee::Function(q)
            | Callee::Generic(q)
            | Callee::Struct(q)
            | Callee::Variant(q, _) => q,
        }
    }
}

/// An argument of a step's call.
#[derive(Debug, Clone, PartialEq)]
pub enum Argument {
    /// The value of a parameter or of an earlier step, or of a field of one.
    Source(FieldPath),
    /// A constant, read once, at the declaration.
    Constant(Constant),
    /// The typed function that `map` calls for each item.
    Function(QualifiedName),
    /// The further arguments that `map` gives that function, each by the name
    /// of its parameter.
    Named(Vec<(Box<str>, Argument)>),
}

/// A constant of a workflow's body.
#[derive(Debug, Clone, PartialEq)]
pub enum Constant {
    /// A value, with its type. The type is part of the constant's identity,
    /// so that the digest tells `c(1, 2)` from `list(1, 2)`, an ordered factor
    /// from an unordered one, and two structs of equal fields, and changes
    /// when the type of a parameter that takes a constant changes.
    Value {
        /// The parameter's type, or, at a parameter without a type, the type
        /// that is inferred from the value alone.
        ty: FieldType,
        /// The value, in the stored form of `ty`.
        value: Literal,
    },
    /// `rule()`.
    Rule(RuleDef),
    /// `calc()`.
    Calc(CalcDef),
    /// `each()`: a selection of columns, held as the expression that `calc()`
    /// holds for it.
    Each(Logic),
    /// `type_*()`.
    Type(FieldType),
    /// `list()`: its items in order, each with its name where it has one.
    List(Vec<(Option<Box<str>>, Constant)>),
}

impl Constant {
    /// The values of the workflow that the expressions of the constant read, each once in an
    /// expression.
    pub fn sources(&self) -> Vec<&FieldPath> {
        match self {
            Constant::Rule(r) => {
                let when = r.when.iter().flat_map(Logic::sources);
                r.invariant.sources().into_iter().chain(when).collect()
            }
            Constant::Calc(c) => c.expr.sources(),
            Constant::Each(e) => e.sources(),
            Constant::List(items) => items.iter().flat_map(|(_, c)| c.sources()).collect(),
            Constant::Value { .. } | Constant::Type(_) => Vec::new(),
        }
    }

    /// The first aggregate whose `skip_missing` is the value `path` of the workflow.
    pub(crate) fn skipping_by(&self, path: &FieldPath) -> Option<&Logic> {
        match self {
            Constant::Rule(r) => (r.invariant.skipping_by(path))
                .or_else(|| r.when.as_ref().and_then(|when| when.skipping_by(path))),
            Constant::Calc(c) => c.expr.skipping_by(path),
            Constant::List(items) => items.iter().find_map(|(_, c)| c.skipping_by(path)),
            Constant::Each(_) | Constant::Value { .. } | Constant::Type(_) => None,
        }
    }

    /// The constant with what `value` gives in the place of each value of the workflow
    /// ([`Logic::with_sources`]).
    pub fn with_sources<E>(
        &self,
        value: &mut dyn FnMut(&FieldPath) -> Result<Logic, E>,
    ) -> Result<Constant, E> {
        let mut out = self.clone();
        match &mut out {
            Constant::Rule(r) => {
                r.invariant = r.invariant.with_sources(value)?;
                if let Some(when) = &mut r.when {
                    *when = when.with_sources(value)?;
                }
            }
            Constant::Calc(c) => c.expr = c.expr.with_sources(value)?,
            Constant::Each(e) => *e = e.with_sources(value)?,
            Constant::List(items) => {
                for (_, c) in items {
                    *c = c.with_sources(value)?;
                }
            }
            Constant::Value { .. } | Constant::Type(_) => {}
        }
        Ok(out)
    }
}

/// `calc(expr, type = , names = )`: an expression that computes columns.
#[derive(Debug, Clone, PartialEq)]
pub struct CalcDef {
    /// The expression, over the columns of a table.
    pub expr: Logic,
    /// The type of the computed columns, where the declaration states it.
    pub ty: Option<FieldType>,
    /// The names of the computed columns, where the declaration states them,
    /// one for each column that the expression computes.
    pub names: Option<Vec<Box<str>>>,
}

/// `question(type, show = )`: a step whose value a person or a model gives
/// during the run, or the caller in advance.
#[derive(Debug, Clone, PartialEq)]
pub struct QuestionDef {
    /// The type of the answer.
    pub ty: FieldType,
    /// What the question shows: a parameter, an earlier step, or a field of
    /// one.
    pub show: Option<FieldPath>,
}

impl QuestionDef {
    /// The byte that states which further members the question holds, in its
    /// form and in its record. It is 0, a question with a type and `show`
    /// alone; bit 0 is reserved for who answers and bit 1 for how several
    /// answers become one, so that a question without them keeps its bytes.
    pub const FLAGS: u8 = 0;
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ir::Param;

    fn name(s: &str) -> Name {
        Name::new(s).unwrap()
    }

    /// The signature holds the parameters, the rules, and the stated return
    /// type of the workflow, and none of its steps.
    #[test]
    fn the_signature_of_a_workflow_is_a_strict_function() {
        let mut def = WorkflowDef {
            name: name("w"),
            description: "Counts.".into(),
            params: vec![ParamDef::Full(Param {
                name: "x".into(),
                dispatch: false,
                ty: Some(FieldType::Logical),
                default: None,
                host_default: None,
                decided_default: false,
                compute: None,
                description: "".into(),
                columns_of: None,
            })],
            positional: Some(1),
            return_type: Some(FieldType::Date),
            rules: vec![RuleDef {
                id: Some(name("R")),
                invariant: Logic::Path(FieldPath::new(&["x"]).unwrap()),
                when: None,
                description: None,
                inherited_from: None,
            }],
            steps: Vec::new(),
            reached: Vec::new(),
        };
        let f = def.signature();
        assert_eq!((&f.name, &f.description), (&def.name, &def.description));
        assert_eq!((&f.params, f.positional), (&def.params, def.positional));
        assert_eq!((&f.rules, f.typed), (&def.rules, Typed::Strict));
        let date = ReturnType::Type(Box::new(FieldType::Date));
        assert_eq!(f.return_type, Some(date));
        def.return_type = None;
        assert_eq!(def.signature().return_type, None);
    }
}

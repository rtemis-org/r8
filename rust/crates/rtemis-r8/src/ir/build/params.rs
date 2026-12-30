//! The builder of parameters: the arguments of the call that declares them,
//! as a host captured them, to the IR's parameters or the refusal of each
//! argument.
//!
//! A host fills one [`ParamSpec`] for each argument, in the call's order, an
//! empty, an unnamed, a repeated, and an invalid one included, and states in
//! it what it observes: a name, the text of an expression, whether the
//! expression calls `arg()`, the value of a type, and a constant. The builder
//! decides every refusal.

use super::BuildError;
use super::refusal::{ArgumentRefusal, refused};
use crate::access::Access;
use crate::diagnostic::messages::{Source, params as text};
use crate::ir::check::DeclError;
use crate::ir::decl::{HostDefault, Param, ParamDef, null_default};
use crate::ir::decl_error::DeclErrorKind;
use crate::ir::{CallFault, FieldType, FileCall, Literal, LiteralError};
use crate::name::is_syntactic_r_name;
use crate::rules::TypeLookup;
use crate::validate::{Change, Options, RuleCache, ValueError, check_field_access};

/// The prefix of R8's names in the frame of a generic's body, which no
/// parameter's name begins with.
const FRAME_PREFIX: &str = ".r8_";

/// The functions that the body of a typed generic or function in R calls by
/// name before the caller's code, whose names no parameter takes.
const R_BODY_CALLS: [&str; 9] = [
    ".Call",
    "$",
    "quote",
    "withVisible",
    "invisible",
    "[[",
    "{",
    "<-",
    "if",
];

/// The parameters of `arg()` after its type and its default, which take
/// their arguments by name alone.
const ARG_KEYWORDS: [&str; 2] = ["description", "columns_of"];

/// The host whose call the specifications state, with what that host alone
/// observes.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Observed {
    /// R.
    R,
    /// r8, whose statement declares the parameters. The session reads each step
    /// itself, so that no name around a body is reserved.
    R8,
}

impl Observed {
    /// The names that the host's own code around a function's body reserves.
    fn body_calls(self) -> &'static [&'static str] {
        match self {
            Observed::R => &R_BODY_CALLS,
            Observed::R8 => &[],
        }
    }

    /// The host's name in [`HostDefault::host`].
    fn host(self) -> &'static str {
        match self {
            Observed::R => "r",
            Observed::R8 => "r8",
        }
    }
}

/// What the parameters belong to.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ParamsOf {
    /// A typed function, which takes any number of parameters.
    Function,
    /// A method of a trait, a generic's included, whose first parameter is
    /// the value dispatched on.
    Method,
}

/// One argument of a call that declares parameters, as the caller wrote it;
/// `V` is the host's value of a constant default ([`Access`]).
#[derive(Debug, Clone, PartialEq)]
pub enum ParamSpec<V> {
    /// An empty argument, as a trailing comma leaves it.
    Empty,
    /// `"..."`: further arguments, and before another parameter the end of
    /// the positional ones.
    Open,
    /// `"*"`: the end of the positional parameters.
    Closed,
    /// `...`, a symbol in place of the string.
    OpenSymbol,
    /// A bare name: a parameter without a type or a default.
    Bare(String),
    /// A string other than the two boundaries.
    Quoted(String),
    /// Any other expression without a name.
    Unnamed {
        /// The expression's text, on one line.
        expr: String,
        /// The expression calls `arg()`.
        calls_arg: bool,
    },
    /// An argument by name.
    Named {
        /// The name.
        name: String,
        /// What the name is given.
        value: ParamValue<V>,
    },
}

/// What a named argument gives its parameter.
#[derive(Debug, Clone, PartialEq)]
pub enum ParamValue<V> {
    /// Nothing, as `x = ` leaves it.
    Empty,
    /// A call of `arg()`.
    Arg(Box<ArgSpec<V>>),
    /// A call of `arg()` that the host does not match with its parameters.
    Unmatched {
        /// The host's message.
        condition: String,
    },
    /// An expression that holds a call of `arg()` and is none.
    Nested {
        /// The expression's text, on one line.
        expr: String,
    },
    /// Any other expression: the default of a parameter without a type.
    Default(DefaultSpec<V>),
}

/// The arguments of one call of `arg()`, matched with its parameters.
#[derive(Debug, Clone, PartialEq)]
pub struct ArgSpec<V> {
    /// The arguments that match no parameter, in the call's order: each
    /// one's name, empty for one without, and its text on one line.
    pub others: Vec<(String, String)>,
    /// The type.
    pub ty: Option<TypeSpec>,
    /// The default.
    pub default: Option<DefaultSpec<V>>,
    /// The description.
    pub description: Option<TextSpec>,
    /// The earlier parameter whose columns this one's strings name.
    pub columns_of: Option<TextSpec>,
}

/// The type of a parameter, as the host evaluated it.
#[derive(Debug, Clone, PartialEq)]
pub enum TypeSpec {
    /// A type.
    Type(FieldType),
    /// A type object that does not read.
    Invalid(BuildError),
    /// A type object that the host has not read, which [`check_params`] takes
    /// as a type; a builder takes none.
    Unread,
    /// A trait, by its qualified name.
    Trait(String),
    /// An expression that calls `arg()`, not evaluated.
    Declaration {
        /// The expression's text, on one line.
        expr: String,
    },
    /// An expression whose evaluation fails.
    Failed {
        /// The host's message.
        condition: String,
    },
    /// A value that is no type.
    Other,
}

/// A string that `arg()` takes, as the host evaluated it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum TextSpec {
    /// One string.
    Text(String),
    /// An expression whose evaluation fails.
    Failed {
        /// The host's message.
        condition: String,
    },
    /// A value that is not one string.
    Other,
}

/// A parameter's default, as the host read it without evaluating it.
#[derive(Debug, Clone, PartialEq)]
pub struct DefaultSpec<V> {
    /// The expression's text.
    pub text: String,
    /// The name that the expression consists of, if any.
    pub symbol: Option<String>,
    /// The expression calls `arg()`.
    pub calls_arg: bool,
    /// The expression is visibly a type: it calls a type constructor, or
    /// names a type, a field type, or a trait.
    pub is_type: bool,
    /// What the expression gives without evaluation.
    pub value: DefaultValue<V>,
}

/// The value of a default that is a constant.
#[derive(Debug, Clone, PartialEq)]
pub enum DefaultValue<V> {
    /// The host's null.
    Null,
    /// One value, or a vector of values.
    Constant {
        /// The value.
        value: V,
        /// The kind of each element as the caller wrote it, a missing
        /// element of no kind left out.
        kinds: Vec<ConstantKind>,
    },
    /// A call over constants, which a parameter of a workflow takes as the default of a
    /// file or of a directory ([`crate::ir::FileCall`]), and any other parameter as an
    /// [`DefaultValue::Expression`].
    Call {
        /// The function as the text writes it, such as `File`.
        function: String,
        /// Each argument with its name and its constant, `None` for one that is no constant.
        args: Vec<(Option<String>, Option<V>)>,
    },
    /// An expression, which the host evaluates at each call.
    Expression,
}

/// The kind of an element of a constant.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ConstantKind {
    /// A logical.
    Logical,
    /// An integer.
    Integer,
    /// A double.
    Double,
    /// A string.
    Character,
}

impl ConstantKind {
    /// The kind's name in a message.
    fn name(self) -> &'static str {
        match self {
            ConstantKind::Logical => "logical",
            ConstantKind::Integer => "integer",
            ConstantKind::Double => "double",
            ConstantKind::Character => "character",
        }
    }

    fn is_number(self) -> bool {
        matches!(self, ConstantKind::Integer | ConstantKind::Double)
    }
}

/// The end of the positional parameters of a declaration.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct Boundary {
    /// The number of parameters before the boundary, where another follows
    /// it; `None` where every parameter is positional.
    pub positional: Option<usize>,
    /// The boundary refuses every further argument (`"*"`).
    pub closed: bool,
}

/// The text of an expression on one line.
fn one_line(text: &str) -> Source {
    Source(text.replace('\n', " "))
}

/// The refusals of a phase, which end the check where there are any.
fn none_of(found: Vec<DeclError>) -> Result<(), Vec<DeclError>> {
    if found.is_empty() { Ok(()) } else { Err(found) }
}

/// `(arguments, what they declare, host) -> boundary`: the check of each
/// argument that declares a parameter, before the declaration that takes the
/// parameters is known: the end of the positional parameters, or each
/// refusal in the order of its check, of the names, of the boundary, of each
/// call of `arg()`, and of each default. The path of a refusal is the
/// argument's position, from 0, and below it `type`,
/// `description`, `columns_of`, or `default` where that
/// part of the argument is refused.
pub fn check_params<V>(
    spec: &[ParamSpec<V>],
    of: ParamsOf,
    observed: Observed,
) -> Result<Boundary, Vec<DeclError>> {
    if spec.is_empty() && of == ParamsOf::Method {
        return Err(vec![refused("", text::ParamsEmpty {})]);
    }
    let mut found = Vec::new();
    let mut names = Vec::with_capacity(spec.len());
    for (i, s) in spec.iter().enumerate() {
        match argument_name(s, i, of, observed) {
            Ok(n) => names.push(n),
            Err(m) => found.push(refused(format!("/{i}"), m)),
        }
    }
    none_of(found)?;
    let boundary = boundary_of(spec, &names, of)?;
    let mut found = Vec::new();
    for (i, n) in names.iter().enumerate() {
        if names[..i].contains(n) {
            found.push(refused(
                format!("/{i}"),
                text::ParamDeclaredTwice {
                    nms: (*n).to_string(),
                },
            ));
        }
    }
    none_of(found)?;
    let mut found = Vec::new();
    for (i, s) in spec.iter().enumerate() {
        let ParamSpec::Named { name, value } = s else {
            continue;
        };
        if let Err(m) = check_value(name, value) {
            // A string that `arg()` refuses is at its own place, where the host
            // finds the object that it describes.
            let part = match m {
                ArgumentRefusal::ParamDescriptionInvalid(_) => "/description",
                ArgumentRefusal::ParamColumnsOfInvalid(_) => "/columns_of",
                _ => "",
            };
            found.push(refused(format!("/{i}{part}"), m));
        } else if let ParamValue::Arg(a) = value
            && let Err(m) = check_type(name, a.ty.as_ref())
        {
            found.push(refused(format!("/{i}/type"), m));
        }
    }
    none_of(found)?;
    let mut found = Vec::new();
    for (i, s) in spec.iter().enumerate() {
        if let Some((name, d, untyped)) = default_of(s)
            && let Err(m) = check_default(name, d, untyped, &names)
        {
            found.push(refused(format!("/{i}/default"), m));
        }
    }
    none_of(found)?;
    Ok(boundary)
}

/// The name of the parameter that the argument `s`, the one at `i` from 0,
/// declares; `...` for either boundary. The parameters of a function are its
/// own formals.
fn argument_name<V>(
    s: &ParamSpec<V>,
    i: usize,
    of: ParamsOf,
    observed: Observed,
) -> Result<&str, ArgumentRefusal> {
    let position = i as i64 + 1;
    let (name, value) = match s {
        ParamSpec::Empty => return Err(text::ParamsArgumentEmpty { i: position }.into()),
        ParamSpec::Open | ParamSpec::Closed => return Ok("..."),
        ParamSpec::OpenSymbol => return Err(text::ParamsDotsBare {}.into()),
        ParamSpec::Quoted(e) => return Err(text::ParamNameQuoted { e: e.clone() }.into()),
        ParamSpec::Unnamed { expr, calls_arg } => {
            return Err(text::ParamsArgumentUnnamed {
                i: position,
                expr: Source(expr.clone()),
                typed: *calls_arg,
            }
            .into());
        }
        ParamSpec::Bare(n) => (n, None),
        ParamSpec::Named { name, value } => (name, Some(value)),
    };
    let given = || name.clone();
    if name == "..." {
        let formal = of == ParamsOf::Function;
        return Err(text::ParamsDotsTyped { formal }.into());
    }
    if name.starts_with(FRAME_PREFIX) {
        return Err(text::ParamNameReservedPrefix { given: given() }.into());
    }
    if !is_syntactic_r_name(name) {
        return Err(text::ParamNameInvalid { given: given() }.into());
    }
    if observed.body_calls().contains(&name.as_str()) {
        return Err(text::ParamNameReserved { given: given() }.into());
    }
    if matches!(value, Some(ParamValue::Empty)) {
        return Err(text::ParamValueEmpty { name: given() }.into());
    }
    Ok(name)
}

/// The end of the positional parameters: `"*"`, which refuses every further
/// argument, or `"..."` before another parameter.
fn boundary_of<V>(
    spec: &[ParamSpec<V>],
    names: &[&str],
    of: ParamsOf,
) -> Result<Boundary, Vec<DeclError>> {
    let stars: Vec<usize> = (0..spec.len())
        .filter(|&i| matches!(spec[i], ParamSpec::Closed))
        .collect();
    if let [_, second, ..] = stars[..] {
        return Err(vec![refused(
            format!("/{second}"),
            text::ParamsBoundaryTwice {},
        )]);
    }
    if let Some(&k) = stars.first() {
        if spec.iter().any(|s| matches!(s, ParamSpec::Open)) {
            return Err(vec![refused(format!("/{k}"), text::ParamsBoundaryBoth {})]);
        }
        if k + 1 == spec.len() {
            return Err(vec![refused(format!("/{k}"), text::ParamsBoundaryLast {})]);
        }
    }
    if of == ParamsOf::Method && names.first() == Some(&"...") {
        return Err(vec![refused("/0", text::ParamsFirstNotName {})]);
    }
    Ok(Boundary {
        positional: names
            .iter()
            .position(|n| *n == "...")
            .filter(|k| k + 1 < names.len()),
        closed: !stars.is_empty(),
    })
}

/// The check of what the parameter `name` is given, other than of its type.
fn check_value<V>(name: &str, value: &ParamValue<V>) -> Result<(), ArgumentRefusal> {
    let name = name.to_string();
    match value {
        // `argument_name()` refuses an empty value.
        ParamValue::Empty | ParamValue::Default(_) => Ok(()),
        ParamValue::Unmatched { condition } => Err(text::ParamArgUnmatched {
            name,
            condition: condition.clone(),
        }
        .into()),
        ParamValue::Nested { expr } => Err(text::ParamArgNested {
            name,
            expr: Source(expr.clone()),
        }
        .into()),
        ParamValue::Arg(a) => check_arg(name, a),
    }
}

/// The check of one call of `arg()`, that of the parameter `name`, other than
/// of its type.
fn check_arg<V>(name: String, a: &ArgSpec<V>) -> Result<(), ArgumentRefusal> {
    if let Some((given, expr)) = a.others.first() {
        return Err(misplaced(name, a, given, Source(expr.clone())));
    }
    for (s, columns_of) in [(&a.description, false), (&a.columns_of, true)] {
        match s {
            Some(TextSpec::Failed { condition }) => {
                return Err(text::ParamEvaluationFailed {
                    name,
                    condition: condition.clone(),
                }
                .into());
            }
            Some(TextSpec::Other) if !columns_of => {
                return Err(text::ParamDescriptionInvalid { name }.into());
            }
            Some(TextSpec::Other) => return Err(text::ParamColumnsOfInvalid { name }.into()),
            Some(TextSpec::Text(t)) if columns_of && t.is_empty() => {
                return Err(text::ParamColumnsOfInvalid { name }.into());
            }
            Some(TextSpec::Text(_)) | None => {}
        }
    }
    if a.default.as_ref().is_some_and(|d| d.calls_arg) {
        return Err(text::ParamDefaultCallsArg { name }.into());
    }
    // A description that is empty gives nothing.
    if a.ty.is_none()
        && a.default.is_none()
        && string(&a.description).is_empty()
        && string(&a.columns_of).is_empty()
    {
        return Err(text::ParamArgEmpty { name }.into());
    }
    Ok(())
}

/// The check of the type `ty` that `arg()` gives the parameter `name`.
fn check_type(name: &str, ty: Option<&TypeSpec>) -> Result<(), ArgumentRefusal> {
    let name = name.to_string();
    match ty {
        // `params()` refuses a type that does not read, at its path.
        None | Some(TypeSpec::Type(_) | TypeSpec::Invalid(_) | TypeSpec::Unread) => Ok(()),
        Some(TypeSpec::Declaration { expr }) => Err(text::ParamTypeIsDeclaration {
            name,
            expr: Source(expr.clone()),
        }
        .into()),
        Some(TypeSpec::Failed { condition }) => Err(text::ParamEvaluationFailed {
            name,
            condition: condition.clone(),
        }
        .into()),
        Some(TypeSpec::Trait(trait_name)) => Err(text::ParamTypeTrait {
            name,
            trait_name: trait_name.clone(),
        }
        .into()),
        Some(TypeSpec::Other) => Err(text::ParamTypeInvalid { name }.into()),
    }
}

/// The refusal of the argument `given`, of the text `expr`, that matches no
/// parameter of `arg()`: it stands for the keyword parameter that its name
/// begins, or, without a name, for the first that the call leaves free.
fn misplaced<V>(name: String, a: &ArgSpec<V>, given: &str, expr: Source) -> ArgumentRefusal {
    let taken = [a.description.is_some(), a.columns_of.is_some()];
    let arg = if given.is_empty() {
        ARG_KEYWORDS
            .iter()
            .zip(taken)
            .find(|(_, t)| !t)
            .map(|(k, _)| *k)
    } else {
        ARG_KEYWORDS.into_iter().find(|k| k.starts_with(given))
    };
    match arg {
        Some(arg) => text::ParamArgPositional {
            name,
            arg: arg.to_string(),
            expr,
        }
        .into(),
        None if given.is_empty() => text::ParamArgExtra { name, expr }.into(),
        None => text::UnknownArgParameter {
            name,
            given: given.to_string(),
        }
        .into(),
    }
}

/// The string that `arg()` took, empty where it took none.
fn string(s: &Option<TextSpec>) -> &str {
    match s {
        Some(TextSpec::Text(t)) => t,
        _ => "",
    }
}

/// The name and the default of the parameter that `s` declares, and whether
/// the default may not be a type: `arg(default = T)` alone gives a default
/// that is one.
pub(super) fn default_of<V>(s: &ParamSpec<V>) -> Option<(&str, &DefaultSpec<V>, bool)> {
    match s {
        ParamSpec::Named {
            name,
            value: ParamValue::Default(d),
        } => Some((name, d, true)),
        ParamSpec::Named {
            name,
            value: ParamValue::Arg(a),
        } => a
            .default
            .as_ref()
            .map(|d| (name.as_str(), d, a.ty.is_some())),
        _ => None,
    }
}

/// The check of the default `d` of the parameter `name` among `names`: a
/// type, where `no_type`, and a vector of elements that the host coerces.
/// Elements of two kinds of numbers are of one kind, and a missing element is
/// of any.
fn check_default<V>(
    name: &str,
    d: &DefaultSpec<V>,
    no_type: bool,
    names: &[&str],
) -> Result<(), ArgumentRefusal> {
    // A name that is another parameter's is that parameter.
    let parameter = d.symbol.as_deref().is_some_and(|s| names.contains(&s));
    if no_type && d.is_type && !parameter {
        return Err(text::ParamDefaultIsType {
            name: name.to_string(),
            expr: one_line(&d.text),
        }
        .into());
    }
    if let DefaultValue::Constant { kinds, .. } = &d.value
        && let Some(kinds) = mixed_kinds(kinds)
    {
        return Err(text::DefaultMixesKinds {
            expr: one_line(&d.text),
            kinds: kinds.into_iter().map(String::from).collect(),
        }
        .into());
    }
    Ok(())
}

/// The names of the kinds `kinds` of a vector's elements, each once, where the
/// host coerces some to another kind; `None` for one kind and for numbers.
pub(super) fn mixed_kinds(kinds: &[ConstantKind]) -> Option<Vec<&'static str>> {
    let mut distinct: Vec<ConstantKind> = Vec::new();
    for k in kinds {
        if !distinct.contains(k) {
            distinct.push(*k);
        }
    }
    (distinct.len() > 1 && !distinct.iter().all(|k| k.is_number()))
        .then(|| distinct.into_iter().map(ConstantKind::name).collect())
}

/// The parameters that a call declares, as [`params_within`] gives them.
#[derive(Debug, Clone, PartialEq)]
pub(super) struct Params {
    /// The parameters in the order of the IR: `...` last where it takes
    /// further arguments, and left out where it is the closed boundary.
    pub params: Vec<ParamDef>,
    /// The end of the positional parameters.
    pub boundary: Boundary,
}

/// `(checked arguments, boundary, dispatched names, path, host, registry)
/// -> parameters`: the arguments `spec` that [`check_params`] checked, whose
/// positional ones end at `boundary`, to the IR's parameters, each default the
/// literal of its parameter's type, or each refusal, at the path of the
/// parameter in the declaration (`at`): a type that does not read and a
/// default that is no value of its type.
pub(super) fn params_within<'a, V: Access<'a>>(
    spec: &[ParamSpec<V>],
    boundary: Boundary,
    dispatch: &[String],
    at: &str,
    observed: Observed,
    lookup: &dyn TypeLookup,
) -> Result<Params, Vec<DeclError>> {
    let mut order: Vec<&ParamSpec<V>> = spec.iter().collect();
    if let Some(k) = boundary.positional {
        let dots = order.remove(k);
        if !boundary.closed {
            order.push(dots);
        }
    }
    // A method that dispatches on its first parameter alone carries no mark.
    let first_only = matches!(
        (dispatch, order.first().and_then(|s| name_of(s))),
        ([d], Some(first)) if d == first
    );
    let mut params = Vec::with_capacity(order.len());
    let mut found = Vec::new();
    for (i, s) in order.into_iter().enumerate() {
        let name = name_of(s).unwrap_or("...");
        let mut p = Param {
            name: name.to_string(),
            dispatch: !first_only && dispatch.iter().any(|d| d == name),
            ty: None,
            default: None,
            host_default: None,
            compute: None,
            description: "".into(),
            columns_of: None,
        };
        match fill(&mut p, s, &format!("{at}/{i}"), observed, lookup) {
            Ok(()) => params.push(ParamDef::from(p)),
            Err(e) => found.push(e.of_member(name)),
        }
    }
    none_of(found)?;
    Ok(Params { params, boundary })
}

/// The name of the parameter that a checked argument declares; `None` for a
/// boundary.
pub(super) fn name_of<V>(s: &ParamSpec<V>) -> Option<&str> {
    match s {
        ParamSpec::Bare(n) | ParamSpec::Named { name: n, .. } => Some(n),
        _ => None,
    }
}

/// The type, the default, the description, and `columns_of` of the
/// parameter `p`, at `path`, from its checked argument `s`.
fn fill<'a, V: Access<'a>>(
    p: &mut Param,
    s: &ParamSpec<V>,
    path: &str,
    observed: Observed,
    lookup: &dyn TypeLookup,
) -> Result<(), DeclError> {
    if let ParamSpec::Named {
        value: ParamValue::Arg(a),
        ..
    } = s
    {
        p.description = string(&a.description).into();
        p.columns_of = Some(string(&a.columns_of))
            .filter(|c| !c.is_empty())
            .map(Into::into);
        match &a.ty {
            Some(TypeSpec::Type(t)) => p.ty = Some(t.clone()),
            Some(TypeSpec::Invalid(e)) => {
                return Err(DeclError::of_build(format!("{path}/type"), e.clone()));
            }
            Some(TypeSpec::Unread) => {
                let e = BuildError::NotFieldType;
                return Err(DeclError::of_build(format!("{path}/type"), e));
            }
            _ => {}
        }
    }
    let Some((name, d, _)) = default_of(s) else {
        return Ok(());
    };
    let path = format!("{path}/default");
    match (&p.ty, &d.value) {
        (Some(ty), DefaultValue::Null) => {
            let null = null_default(ty, name, &path)?;
            p.default = Some(Box::new(null));
        }
        (Some(ty), value) if FileCall::is_of(ty) => {
            let call = match value {
                DefaultValue::Call { function, args } => {
                    FileCall::from_call(ty, function, args, &one_line(&d.text).0)
                }
                DefaultValue::Constant { value, .. } => Err((None, CallFault::of_value(*value))),
                _ => Err((
                    None,
                    CallFault::NotCall(format!("`{}`", one_line(&d.text).0)),
                )),
            };
            let call = call.map_err(|(at, fault)| {
                let path = at.map_or(path.clone(), |j| format!("{path}/args/{j}/value"));
                DeclError::default_call(path, name, ty, fault)
            })?;
            p.default = Some(Box::new(call.literal()));
        }
        (Some(ty), DefaultValue::Constant { value, .. }) if has_literal(ty) => {
            p.default = Some(Box::new(literal(*value, ty, lookup, &path, name)?));
        }
        // An untyped parameter's default, which the host evaluates, and a
        // typed one's other default, which the check of the declaration
        // refuses (`param_host_default`).
        _ => {
            p.host_default = Some(HostDefault {
                host: observed.host().into(),
                text: d.text.as_str().into(),
            });
        }
    }
    Ok(())
}

/// Whether a constant is a value of a type: a host's class has none.
fn has_literal(ty: &FieldType) -> bool {
    match ty {
        FieldType::HostClass { .. } => false,
        FieldType::Option { inner } | FieldType::AllowMissing { inner } => has_literal(inner),
        _ => true,
    }
}

/// `(value, type) -> (type, literal?)?`: the type inside `optional()` or inside an atomic type
/// that admits a missing value, with the literal of `value` where it is the absent or the
/// missing value of `ty`; `None` for another type.
fn without_value<'a, 't, V: Access<'a>>(
    value: V,
    ty: &'t FieldType,
) -> Option<(&'t FieldType, Option<Literal>)> {
    Some(match ty {
        FieldType::Option { inner } => {
            let none = value.is_absent_of(inner).then_some(Literal::Null);
            (inner, none)
        }
        FieldType::AllowMissing { inner } if inner.is_scalar() => {
            let is_missing = value.is_null_of(inner) || value.is_absent();
            (inner, is_missing.then_some(Literal::Missing))
        }
        _ => return None,
    })
}

/// The refusal of the default `value` at `path` of `name`, a missing value whose type is
/// `optional(T)` of a `T` that admits none: `option_default`.
fn missing_at_option<'a, V: Access<'a>>(
    value: V,
    ty: &FieldType,
    path: &str,
    name: &str,
) -> Option<DeclError> {
    let FieldType::Option { inner } = ty else {
        return None;
    };
    let is_missing = inner.is_scalar() && !value.is_absent_of(inner) && value.is_null_of(inner);
    is_missing.then(|| {
        DeclError::of_kind(
            path.to_string(),
            DeclErrorKind::OptionDefault {
                name: name.to_string(),
                inner: inner.clone(),
                missing: true,
            },
        )
    })
}

/// The constant `value`, the default at `path` of the parameter `name`, as
/// the literal of its type `ty`; a host's missing value is that of an
/// atomic type that admits it.
fn literal<'a, V: Access<'a>>(
    value: V,
    ty: &FieldType,
    lookup: &dyn TypeLookup,
    path: &str,
    name: &str,
) -> Result<Literal, DeclError> {
    if let Some(e) = missing_at_option(value, ty, path, name) {
        return Err(e);
    }
    if let Some((inner, none)) = without_value(value, ty) {
        return match none {
            Some(l) => Ok(l),
            None => literal(value, inner, lookup, path, name).map_err(DeclError::of_option),
        };
    }
    match ty {
        FieldType::Named { name: ty } => {
            return Err(DeclError::default_not_value(path, name, ty));
        }
        ty => {
            if let Some(e) = DeclError::default_of_type(path, name, ty) {
                return Err(e);
            }
        }
    }
    match constant_value(value, ty, lookup) {
        Ok((value, _)) => Ok(value),
        Err(Unheld::Refused(e)) => Err(DeclError::default_refused(path, name, *e)),
        Err(Unheld::Unwritten(e)) => Err(DeclError::default_unwritten(path, name, e)),
    }
}

/// Why a constant is no literal of a type.
#[derive(Debug, Clone, PartialEq)]
pub(super) enum Unheld {
    /// The type refuses the value.
    Refused(Box<ValueError>),
    /// The value has no literal.
    Unwritten(LiteralError),
}

/// `(value, type, lookup, path, name) -> default`: the default `value` that a
/// declaration states at `path` for the field `name` of the type `ty`, as a literal of
/// the type; `None` for the null of an option, which is no default
/// ([`crate::ir::field_default`]). A value that the type refuses is the problem
/// `default_invalid`.
pub(super) fn field_constant<'a, V: Access<'a>>(
    value: V,
    ty: &FieldType,
    lookup: &dyn TypeLookup,
    path: &str,
    name: &str,
) -> Result<Option<Box<Literal>>, DeclError> {
    if let Some(e) = missing_at_option(value, ty, path, name) {
        return Err(e);
    }
    match constant_value(value, ty, lookup) {
        Ok((l, _)) => Ok(crate::ir::field_default(Some(Box::new(l)), ty)),
        Err(Unheld::Refused(e)) => Err(DeclError::default_refused(path, name, *e)),
        Err(Unheld::Unwritten(e)) => Err(DeclError::default_unwritten(path, name, e)),
    }
}

/// `(value, type, lookup) -> (literal, changes)`: the constant `value` of a
/// declaration, a default or a constant of a workflow, as the literal of the
/// type `ty`, with the changes of storage that the literal makes; or why it is
/// none. The problem of an undeclared type is left to the check of the
/// declaration.
pub(super) fn constant_value<'a, V: Access<'a>>(
    value: V,
    ty: &FieldType,
    lookup: &dyn TypeLookup,
) -> Result<(Literal, Vec<Change>), Unheld> {
    if let Some((inner, none)) = without_value(value, ty) {
        return match none {
            Some(l) => Ok((l, Vec::new())),
            None => constant_value(value, inner, lookup),
        };
    }
    let mut cache = RuleCache::new();
    let checked = check_field_access(value, ty, lookup, &mut cache, Options::default());
    if let Some(e) = (checked.errors.into_iter()).find(|e| !e.is_unknown_type()) {
        return Err(Unheld::Refused(Box::new(e)));
    }
    let literal = Literal::of(value, ty, lookup).map_err(Unheld::Unwritten)?;
    Ok((literal, checked.changes))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ir::LiteralRef;
    use crate::problem::RSyntax;
    use crate::rules::DocumentSet;

    type Spec<'a> = ParamSpec<LiteralRef<'a>>;

    /// The default `text`, an expression.
    fn expression<'a>(text: &str) -> DefaultSpec<LiteralRef<'a>> {
        DefaultSpec {
            text: text.to_string(),
            symbol: None,
            calls_arg: false,
            is_type: false,
            value: DefaultValue::Expression,
        }
    }

    /// The default `text`, the constant `value` of elements of `kinds`.
    fn constant<'a>(
        text: &str,
        value: &'a Literal,
        kinds: &[ConstantKind],
    ) -> DefaultSpec<LiteralRef<'a>> {
        DefaultSpec {
            value: DefaultValue::Constant {
                value: LiteralRef::Of(value),
                kinds: kinds.to_vec(),
            },
            ..expression(text)
        }
    }

    /// `NULL`.
    fn null<'a>() -> DefaultSpec<LiteralRef<'a>> {
        DefaultSpec {
            value: DefaultValue::Null,
            ..expression("NULL")
        }
    }

    /// `arg(ty, default)`.
    fn arg<'a>(
        ty: Option<TypeSpec>,
        default: Option<DefaultSpec<LiteralRef<'a>>>,
    ) -> ArgSpec<LiteralRef<'a>> {
        ArgSpec {
            others: Vec::new(),
            ty,
            default,
            description: None,
            columns_of: None,
        }
    }

    fn bare<'a>(name: &str) -> Spec<'a> {
        ParamSpec::Bare(name.to_string())
    }

    fn named<'a>(name: &str, value: ParamValue<LiteralRef<'a>>) -> Spec<'a> {
        ParamSpec::Named {
            name: name.to_string(),
            value,
        }
    }

    fn of_arg<'a>(name: &str, a: ArgSpec<LiteralRef<'a>>) -> Spec<'a> {
        named(name, ParamValue::Arg(Box::new(a)))
    }

    fn integer() -> FieldType {
        crate::ir::build::integer(Default::default(), Default::default(), None, false).unwrap()
    }

    fn typed() -> Option<TypeSpec> {
        Some(TypeSpec::Type(integer()))
    }

    /// Each refusal of `check_params()`: its code and its path.
    fn refusals(spec: &[Spec<'_>], of: ParamsOf) -> Vec<(&'static str, String)> {
        check_params(spec, of, Observed::R)
            .expect_err("a refusal")
            .into_iter()
            .map(|e| {
                assert!(e.own_record(&RSyntax).is_some());
                (e.code, e.path)
            })
            .collect()
    }

    #[test]
    fn each_argument_that_declares_no_parameter_is_refused_under_its_code() {
        let failed = || TextSpec::Failed {
            condition: "no x".into(),
        };
        let text = |t: &str| Some(TextSpec::Text(t.into()));
        // `arg(type_integer())` with the change `f`.
        let changed = |f: &dyn Fn(&mut ArgSpec<LiteralRef<'static>>)| {
            let mut a = arg(typed(), None);
            f(&mut a);
            of_arg("n", a)
        };
        let other = |name: &str| vec![(name.to_string(), "1".to_string())];
        let of_type = |t: TypeSpec| of_arg("n", arg(Some(t), None));
        let expr = || "f(arg())".to_string();
        let cases: Vec<(Spec<'_>, &str)> = vec![
            (ParamSpec::Empty, "params_argument_empty"),
            (ParamSpec::OpenSymbol, "params_dots_bare"),
            (ParamSpec::Quoted("n".into()), "param_name_quoted"),
            (
                ParamSpec::Unnamed {
                    expr: expr(),
                    calls_arg: true,
                },
                "params_argument_unnamed",
            ),
            (named("...", ParamValue::Empty), "params_dots_typed"),
            (bare(".r8_x"), "param_name_reserved_prefix"),
            (bare("a b"), "param_name_invalid"),
            (bare("quote"), "param_name_reserved"),
            (named("n", ParamValue::Empty), "param_value_empty"),
            (bare("x"), "param_declared_twice"),
            (
                named(
                    "n",
                    ParamValue::Unmatched {
                        condition: "matched twice".into(),
                    },
                ),
                "param_arg_unmatched",
            ),
            (
                named("n", ParamValue::Nested { expr: expr() }),
                "param_arg_nested",
            ),
            (changed(&|a| a.others = other("")), "param_arg_positional"),
            (
                changed(&|a| a.others = other("desc")),
                "param_arg_positional",
            ),
            (
                changed(&|a| a.others = other("unit")),
                "unknown_arg_parameter",
            ),
            (
                changed(&|a| {
                    a.others = other("");
                    a.description = text("N.");
                    a.columns_of = text("x");
                }),
                "param_arg_extra",
            ),
            (
                changed(&|a| a.description = Some(failed())),
                "param_evaluation_failed",
            ),
            (
                changed(&|a| a.description = Some(TextSpec::Other)),
                "param_description_invalid",
            ),
            (
                changed(&|a| a.columns_of = Some(TextSpec::Other)),
                "param_columns_of_invalid",
            ),
            (
                changed(&|a| a.columns_of = text("")),
                "param_columns_of_invalid",
            ),
            (
                changed(&|a| {
                    a.default = Some(DefaultSpec {
                        calls_arg: true,
                        ..expression("arg()")
                    });
                }),
                "param_default_calls_arg",
            ),
            (of_arg("n", arg(None, None)), "param_arg_empty"),
            (
                of_type(TypeSpec::Declaration { expr: expr() }),
                "param_type_is_declaration",
            ),
            (
                of_type(TypeSpec::Failed {
                    condition: "no f".into(),
                }),
                "param_evaluation_failed",
            ),
            (of_type(TypeSpec::Trait("a::T".into())), "param_type_trait"),
            (of_type(TypeSpec::Other), "param_type_invalid"),
        ];
        let unread = of_type(TypeSpec::Unread);
        assert!(check_params(&[unread], ParamsOf::Method, Observed::R).is_ok());
        for (s, code) in cases {
            // The refusal of a type stands at the type.
            let of_the_type = matches!(&s, ParamSpec::Named { value: ParamValue::Arg(a), .. }
                if a.ty.is_some() && a.ty != typed());
            let path = match code {
                _ if of_the_type => "/1/type",
                "param_description_invalid" => "/1/description",
                "param_columns_of_invalid" => "/1/columns_of",
                _ => "/1",
            };
            assert_eq!(
                refusals(&[bare("x"), s.clone()], ParamsOf::Method),
                [(code, path.to_string())],
                "{s:?}"
            );
        }
    }

    #[test]
    fn the_boundary_ends_the_positional_parameters() {
        let of = |spec: &[Spec<'_>]| check_params(spec, ParamsOf::Method, Observed::R).unwrap();
        assert_eq!(of(&[bare("x"), bare("n")]), Boundary::default());
        assert_eq!(of(&[bare("x"), ParamSpec::Open]), Boundary::default());
        assert_eq!(
            of(&[bare("x"), ParamSpec::Open, bare("n")]),
            Boundary {
                positional: Some(1),
                closed: false
            }
        );
        assert_eq!(
            of(&[bare("x"), ParamSpec::Closed, bare("n")]),
            Boundary {
                positional: Some(1),
                closed: true
            }
        );
        for (spec, code) in [
            (
                vec![bare("x"), ParamSpec::Closed, ParamSpec::Closed, bare("n")],
                "params_boundary_twice",
            ),
            (
                vec![bare("x"), ParamSpec::Closed, bare("n"), ParamSpec::Open],
                "params_boundary_both",
            ),
            (vec![bare("x"), ParamSpec::Closed], "params_boundary_last"),
            (vec![ParamSpec::Open, bare("x")], "params_first_not_name"),
            (vec![], "params_empty"),
        ] {
            assert_eq!(refusals(&spec, ParamsOf::Method)[0].0, code);
        }
        // `...` takes no value: neither in params() nor in a function's own
        // formals, where the refusal names no call of params().
        for (of, params) in [(ParamsOf::Method, true), (ParamsOf::Function, false)] {
            let dots = named("...", ParamValue::Default(expression("1")));
            let e = check_params(&[bare("x"), dots], of, Observed::R).unwrap_err();
            assert_eq!((e[0].code, e[0].path.as_str()), ("params_dots_typed", "/1"));
            assert_eq!(e[0].message_in(&RSyntax).contains("params("), params);
        }
        // A function's parameters may be none, or begin with `...`.
        let none: [Spec<'_>; 0] = [];
        assert!(check_params(&none, ParamsOf::Function, Observed::R).is_ok());
        assert_eq!(
            check_params(
                &[ParamSpec::Open, bare("x")],
                ParamsOf::Function,
                Observed::R
            ),
            Ok(Boundary {
                positional: Some(0),
                closed: false
            })
        );
    }

    #[test]
    fn the_refusals_stand_in_the_order_of_their_checks() {
        // Every name before the boundary, the repeated names, the calls of
        // arg(), and the defaults; each refusal of one check is given.
        let bad_arg = || of_arg("n", arg(None, None));
        let bad_default = || {
            named(
                "m",
                ParamValue::Default(DefaultSpec {
                    is_type: true,
                    ..expression("type_integer()")
                }),
            )
        };
        assert_eq!(
            refusals(
                &[bad_default(), bad_arg(), ParamSpec::Empty, bare("if")],
                ParamsOf::Method
            ),
            [
                ("params_argument_empty", "/2".to_string()),
                ("param_name_invalid", "/3".to_string())
            ]
        );
        assert_eq!(
            refusals(
                &[bad_default(), bad_arg(), bare("m"), ParamSpec::Closed],
                ParamsOf::Method
            )[0]
            .0,
            "params_boundary_last"
        );
        assert_eq!(
            refusals(&[bad_default(), bad_arg(), bare("m")], ParamsOf::Method)[0].0,
            "param_declared_twice"
        );
        assert_eq!(
            refusals(&[bad_default(), bad_arg()], ParamsOf::Method),
            [("param_arg_empty", "/1".to_string())]
        );
    }

    #[test]
    fn a_default_that_names_a_parameter_or_stands_alone_in_arg_may_be_a_type() {
        let of_type = |symbol: Option<&str>| DefaultSpec {
            symbol: symbol.map(str::to_string),
            is_type: true,
            ..expression("Point")
        };
        let ok = |spec: &[Spec<'_>]| check_params(spec, ParamsOf::Method, Observed::R).is_ok();
        assert!(!ok(&[
            bare("x"),
            named("n", ParamValue::Default(of_type(Some("Point"))))
        ]));
        assert!(ok(&[
            bare("Point"),
            named("n", ParamValue::Default(of_type(Some("Point"))))
        ]));
        assert!(ok(&[
            bare("x"),
            of_arg("n", arg(None, Some(of_type(Some("Point")))))
        ]));
        assert!(!ok(&[
            bare("x"),
            of_arg("n", arg(typed(), Some(of_type(None))))
        ]));
    }

    #[test]
    fn a_refusal_names_an_expression_on_one_line_and_every_kind_of_a_vector() {
        let v = Literal::Null;
        let spec = [named(
            "n",
            ParamValue::Default(constant(
                "c(1L, TRUE,\n\"a\", 2L)",
                &v,
                &[
                    ConstantKind::Integer,
                    ConstantKind::Logical,
                    ConstantKind::Character,
                    ConstantKind::Integer,
                ],
            )),
        )];
        let e = check_params(&spec, ParamsOf::Method, Observed::R).unwrap_err();
        assert_eq!(
            e[0].message_in(&RSyntax),
            "The default `c(1L, TRUE, \"a\", 2L)` must hold elements of one kind, not integer, logical, and character elements, which c() coerces."
        );
        // Whole numbers and doubles are one kind, and a missing element of
        // none is of any.
        for kinds in [&[ConstantKind::Integer, ConstantKind::Double][..], &[]] {
            let spec = [named("n", ParamValue::Default(constant("c()", &v, kinds)))];
            assert!(check_params(&spec, ParamsOf::Method, Observed::R).is_ok());
        }
    }

    fn built(spec: &[Spec<'_>], dispatch: &[&str]) -> Result<Params, Vec<DeclError>> {
        let dispatch: Vec<String> = dispatch.iter().map(|d| (*d).to_string()).collect();
        params_within(
            spec,
            check_params(spec, ParamsOf::Method, Observed::R)?,
            &dispatch,
            "/methods/0/params",
            Observed::R,
            &DocumentSet::default(),
        )
    }

    fn full(p: &ParamDef) -> &Param {
        match p {
            ParamDef::Full(p) => p,
            ParamDef::Name(n) => panic!("`{n}` holds its name alone"),
        }
    }

    #[test]
    fn the_parameters_stand_in_the_order_of_the_ir_with_their_boundary() {
        let open = built(&[bare("x"), ParamSpec::Open, bare("n")], &["x"]).unwrap();
        assert_eq!(open.params, [ParamDef::from("x"), "n".into(), "...".into()]);
        assert_eq!(open.boundary.positional, Some(1));
        let closed = built(&[bare("x"), ParamSpec::Closed, bare("n")], &["x"]).unwrap();
        assert_eq!(closed.params, [ParamDef::from("x"), "n".into()]);
        assert_eq!(
            closed.boundary,
            Boundary {
                positional: Some(1),
                closed: true
            }
        );
        // A dispatch other than on the first parameter alone is marked.
        let two = built(&[bare("x"), bare("y")], &["x", "y"]).unwrap();
        assert!(two.params.iter().all(ParamDef::is_dispatch));
        let second = built(&[bare("x"), bare("y")], &["y"]).unwrap();
        assert_eq!(
            second
                .params
                .iter()
                .map(ParamDef::is_dispatch)
                .collect::<Vec<_>>(),
            [false, true]
        );
    }

    /// A call over constants is the default of a file, at its argument where it is refused,
    /// and an expression of the host at another type.
    #[test]
    fn a_default_of_a_file_is_its_call() {
        let file = crate::ir::build::file(None, Vec::new()).unwrap();
        let text = Literal::Character("plot.R".into());
        let of = |ty: &FieldType, value| {
            let default = DefaultSpec {
                value,
                ..expression("File(\"plot.R\", 1)")
            };
            let a = arg(Some(TypeSpec::Type(ty.clone())), Some(default));
            built(&[of_arg("plot", a)], &[])
        };
        let call = |extra: &[(Option<String>, Option<LiteralRef<'static>>)]| DefaultValue::Call {
            function: "File".into(),
            args: [&[(None, Some(LiteralRef::new(&text)))], extra].concat(),
        };
        let made = of(&file, call(&[])).unwrap().params;
        let held = full(&made[0]).default.as_deref().unwrap();
        assert_eq!(&*FileCall::of(&file, held).unwrap().path, "plot.R");
        let other = of(&integer(), call(&[])).unwrap().params;
        assert!(full(&other[0]).host_default.is_some());
        let constant = DefaultValue::Constant {
            value: LiteralRef::new(&text),
            kinds: vec![ConstantKind::Character],
        };
        for (value, path, why) in [
            (
                call(&[(None, None)]),
                "/0/default/args/1/value",
                "as strings",
            ),
            (constant, "/0/default", "not \"plot.R\""),
            (DefaultValue::Expression, "/0/default", "not `File("),
        ] {
            let e = &of(&file, value).unwrap_err()[0];
            assert_eq!(e.code, "default_invalid");
            assert!(e.path.ends_with(path), "{}", e.path);
            assert!(
                e.message_in(&RSyntax).contains(why),
                "{}",
                e.message_in(&RSyntax)
            );
        }
    }

    #[test]
    fn a_default_is_a_literal_a_host_s_expression_or_the_function_s() {
        let one = Literal::Integer(1);
        let missing = Literal::Null;
        let option = |t| Some(TypeSpec::Type(crate::ir::build::option(t).unwrap()));
        let list = FieldType::Vec {
            element: Box::new(integer()),
            min_length: None,
            max_length: None,
            unique: false,
        };
        let spec = [
            bare("x"),
            of_arg(
                "literal",
                ArgSpec {
                    description: Some(TextSpec::Text("N.".into())),
                    columns_of: Some(TextSpec::Text("x".into())),
                    ..arg(
                        typed(),
                        Some(constant("1L", &one, &[ConstantKind::Integer])),
                    )
                },
            ),
            of_arg(
                "missing",
                arg(option(integer()), Some(constant("NA", &missing, &[]))),
            ),
            of_arg("absent", arg(option(list), Some(null()))),
            named("host", ParamValue::Default(expression("length(x)"))),
            of_arg("typed_host", arg(typed(), Some(expression("length(x)")))),
            named("untyped", ParamValue::Default(null())),
            of_arg("required", arg(typed(), None)),
        ];
        let p = built(&spec, &["x"]).unwrap().params;
        let literal = full(&p[1]);
        assert_eq!(literal.default.as_deref(), Some(&one));
        assert_eq!(&*literal.description, "N.");
        assert_eq!(literal.columns_of.as_deref(), Some("x"));
        assert_eq!(full(&p[2]).default.as_deref(), Some(&Literal::Null));
        assert_eq!(full(&p[3]).default.as_deref(), Some(&Literal::Null));
        for (i, text) in [(4, "length(x)"), (5, "length(x)"), (6, "NULL")] {
            let h = full(&p[i]).host_default.as_ref().unwrap();
            assert_eq!((&*h.host, &*h.text), ("r", text));
        }
        assert!(full(&p[7]).is_required());
        let e = built(
            &[bare("x"), of_arg("n", arg(typed(), Some(null())))],
            &["x"],
        );
        assert_eq!(e.unwrap_err()[0].code, "default_null");
    }

    #[test]
    fn a_type_and_a_default_that_do_not_read_are_refused_at_their_paths() {
        let text = Literal::Character("a".into());
        let constant = || Some(constant("\"a\"", &text, &[ConstantKind::Character]));
        let named_type = FieldType::Named {
            name: crate::name::QualifiedName::parse("a::T").unwrap(),
        };
        let spec = [
            bare("x"),
            ParamSpec::Closed,
            of_arg("a", arg(typed(), constant())),
            of_arg(
                "b",
                arg(Some(TypeSpec::Invalid(BuildError::NotFieldType)), None),
            ),
            of_arg("u", arg(Some(TypeSpec::Unread), None)),
            of_arg("c", arg(Some(TypeSpec::Type(named_type)), constant())),
            of_arg(
                "d",
                arg(
                    Some(TypeSpec::Type(crate::ir::build::with_missing(
                        integer(),
                        true,
                    ))),
                    Some(null()),
                ),
            ),
        ];
        let e = built(&spec, &["x"]).unwrap_err();
        let found: Vec<(&str, &str)> = e.iter().map(|e| (e.code, e.path.as_str())).collect();
        assert_eq!(
            found,
            [
                ("default_invalid", "/methods/0/params/1/default"),
                ("field_type", "/methods/0/params/2/type"),
                ("field_type", "/methods/0/params/3/type"),
                ("field_default", "/methods/0/params/4/default"),
                ("default_null", "/methods/0/params/5/default"),
            ]
        );
        assert!(e.iter().all(|e| e.own_record(&RSyntax).is_none()));
    }

    #[test]
    fn a_default_of_a_host_s_class_is_the_host_s_expression() {
        let one = Literal::Integer(1);
        let class = crate::ir::build::host_class("lm", "stats", crate::ir::ClassSystem::S3);
        let ty = crate::ir::build::option(class).unwrap();
        let spec = [of_arg(
            "m",
            arg(
                Some(TypeSpec::Type(ty)),
                Some(constant("1L", &one, &[ConstantKind::Integer])),
            ),
        )];
        let p = built(&spec, &["m"]).unwrap().params;
        assert_eq!(
            full(&p[0]).host_default.as_ref().map(|h| &*h.text),
            Some("1L")
        );
    }
}

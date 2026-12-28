//! Calls in a suggestion and in the text of a message, and the writer of their
//! text in a host's syntax.
//!
//! A suggestion's call is a [`CallExpr`]: a call of a function by its
//! qualified name with its arguments in their order, each by its parameter's
//! name or, where the name is empty, by its position, and each a value or one
//! of these:
//!
//! - a call, whose result is the value;
//! - a reference, the value of an argument of the failed call;
//! - a hole, a value for the caller to fill, described in words;
//! - an expression of the dialect of rules and of `calc()`, which every host
//!   writes alike ([`expression`]);
//! - the type object of a declared type;
//! - a duration, a number of a unit ([`DurationUnit`]), which each host
//!   writes in its own form;
//! - a call whose arguments are the elements of a list (a splice);
//! - the declaration of a typed function, assigned to its name: each parameter
//!   its name, its type, and, where it has one, its default in the host's
//!   code; its body in the host's code; and its return type, a call of a type
//!   constructor ([`typed_function`]).
//!
//! An example in the text of a message holds, besides these, the forms of the
//! caller's code: a name of the caller's code ([`variable`]), code left out
//! (`...`, [`elided`]), code written as it is in every syntax, the caller's
//! or the dialect's ([`source`]), a function literal ([`function_literal`]), the declaration
//! of a method of a generic ([`method`]), and an assignment ([`assign`]).
//!
//! A function of R8 is named in the namespace `R8` by its name in the shell,
//! such as `R8::to_raven`, `R8::double`, and `R8::Raven`; each host writes its
//! own spelling of it. The argument `x`, or `file` in a call without `x`, or
//! `type` in a call without either, the subject of R8's functions and of its
//! type constructors, is written first and by position, and every other
//! argument by name in its order. The arguments
//! of `list` and `calcs` are entries by name, and `type` of `calc` follows its
//! expression, so those calls have no subject.
//!
//! [`CallExpr::to_document`] writes a call as the call document of
//! `r8call_to_json()`, `{"$function": "ns::f", "arguments": {...}}`.

use crate::duration::DurationUnit;
use crate::ir::{CharacterType, FieldType, Logic};

/// A call of a suggestion, or a value of one, which each host writes in its
/// own syntax ([`Writer`]).
#[derive(Debug, Clone, PartialEq, Default)]
pub enum CallExpr {
    /// A call of the function `function`, by its qualified name, with
    /// `arguments` in their order, each by its parameter's name, or by its
    /// position where the name is empty, as R names an unnamed argument.
    Call {
        /// The function's qualified name, such as `R8::to_raven`.
        function: String,
        /// The arguments by parameter name, `""` for one by position.
        arguments: Vec<(String, CallExpr)>,
    },
    /// A call of `function` whose arguments are the elements of `list`.
    Splice {
        /// The function's qualified name.
        function: String,
        /// The list whose elements are the arguments.
        list: Box<CallExpr>,
    },
    /// The value of the argument of this name of the failed call.
    Reference(String),
    /// A value for the caller to fill, described in words.
    Hole(String),
    /// An expression of the dialect of rules and of `calc()`.
    Expression(Logic),
    /// The type object of the declared type of this qualified name.
    Type(String),
    /// The absent value, such as an argument left out: `NULL` in R, and
    /// `nothing` in r8's text.
    #[default]
    Nothing,
    /// A logical value.
    Logical(bool),
    /// A whole number.
    Integer(i64),
    /// A number.
    Double(f64),
    /// A duration of `value` units, as the failed call gives it, which each
    /// host writes in its own form ([`Writer::duration`]).
    Duration {
        /// The number of units.
        value: f64,
        /// The unit.
        unit: DurationUnit,
    },
    /// A string.
    Text(String),
    /// A vector or a list of items.
    Vector(Vec<CallExpr>),
    /// A record of `members` by name, in their order; `more` stands for
    /// members not written.
    Record {
        /// The members by name.
        members: Vec<(String, CallExpr)>,
        /// Whether the record stands for members not written.
        more: bool,
    },
    /// The declaration of the typed function `name`, assigned to the name
    /// `name`.
    TypedFunction {
        /// The function's name.
        name: String,
        /// The parameters, in their order.
        parameters: Vec<Parameter>,
        /// The body, in the host's code.
        body: String,
        /// The call of the return type's constructor.
        return_type: Box<CallExpr>,
    },
    /// A name of the caller's code, such as a variable or the type object that
    /// an example names: `x`, `Planar`.
    Variable(String),
    /// Code that an example leaves out: `...`.
    Elided,
    /// Code written as it is in every syntax: the caller's code, or an
    /// expression of the dialect of rules and of `calc()`, such as `n()`.
    Source(String),
    /// A function literal: its parameters, each a name and an optional
    /// default, and its body.
    Function {
        /// The parameters, in their order.
        parameters: Vec<(String, Option<CallExpr>)>,
        /// The body.
        body: Box<CallExpr>,
    },
    /// The declaration of the method `function` of the generic `generic` for
    /// `types`, one for each dispatched argument: `implement(f, T) <-
    /// function(x) ...` in R.
    Method {
        /// The generic, by its name in the caller's code.
        generic: String,
        /// The types, in the order of the dispatched arguments.
        types: Vec<CallExpr>,
        /// The method, a function literal.
        function: Box<CallExpr>,
    },
    /// The assignment of `value` to the name `name`: `x <- value` in R.
    Assign {
        /// The name assigned.
        name: String,
        /// The value.
        value: Box<CallExpr>,
    },
    /// The member `name` of the value of `object`, as the caller's code
    /// reads it: `tys$site` in R, `tys["site"]` in the neutral syntax
    /// ([`Writer::member`]).
    Member {
        /// The value whose member it is.
        object: Box<CallExpr>,
        /// The member's name.
        name: String,
    },
}

/// A parameter of a typed function in a suggestion: its name, the call of its
/// type ([`field_type`]), and its default in the host's code.
#[derive(Debug, Clone, PartialEq)]
pub struct Parameter {
    /// The parameter's name.
    pub name: String,
    /// The call of the parameter's type.
    pub ty: CallExpr,
    /// The default, in the host's code.
    pub default: Option<String>,
}

impl From<bool> for CallExpr {
    fn from(b: bool) -> CallExpr {
        CallExpr::Logical(b)
    }
}

impl From<&str> for CallExpr {
    fn from(s: &str) -> CallExpr {
        CallExpr::Text(s.to_string())
    }
}

impl From<String> for CallExpr {
    fn from(s: String) -> CallExpr {
        CallExpr::Text(s)
    }
}

impl From<&String> for CallExpr {
    fn from(s: &String) -> CallExpr {
        CallExpr::Text(s.clone())
    }
}

impl From<i64> for CallExpr {
    fn from(n: i64) -> CallExpr {
        CallExpr::Integer(n)
    }
}

impl From<i32> for CallExpr {
    fn from(n: i32) -> CallExpr {
        CallExpr::Integer(i64::from(n))
    }
}

impl From<u64> for CallExpr {
    fn from(n: u64) -> CallExpr {
        i64::try_from(n).map_or(CallExpr::Double(n as f64), CallExpr::Integer)
    }
}

impl From<usize> for CallExpr {
    fn from(n: usize) -> CallExpr {
        CallExpr::from(n as u64)
    }
}

impl From<f64> for CallExpr {
    fn from(x: f64) -> CallExpr {
        CallExpr::Double(x)
    }
}

impl<T: Into<CallExpr>> From<Vec<T>> for CallExpr {
    fn from(items: Vec<T>) -> CallExpr {
        CallExpr::Vector(items.into_iter().map(Into::into).collect())
    }
}

impl<T: Into<CallExpr> + Clone> From<&[T]> for CallExpr {
    fn from(items: &[T]) -> CallExpr {
        CallExpr::Vector(items.iter().cloned().map(Into::into).collect())
    }
}

impl<T: Into<CallExpr>> From<Option<T>> for CallExpr {
    fn from(x: Option<T>) -> CallExpr {
        x.map_or(CallExpr::Nothing, Into::into)
    }
}

impl CallExpr {
    /// A record of `members` by name, in their order.
    pub fn record<K: Into<String>>(members: impl IntoIterator<Item = (K, CallExpr)>) -> CallExpr {
        CallExpr::Record {
            members: members.into_iter().map(|(k, v)| (k.into(), v)).collect(),
            more: false,
        }
    }
}

/// A call of the function `function` with `arguments` in their order, each by
/// name, or by position where the name is `""`.
pub fn call(function: &str, arguments: &[(&str, CallExpr)]) -> CallExpr {
    CallExpr::Call {
        function: function.to_string(),
        arguments: arguments
            .iter()
            .map(|(k, v)| ((*k).to_string(), v.clone()))
            .collect(),
    }
}

/// The name `name` of the caller's code.
pub fn variable(name: &str) -> CallExpr {
    CallExpr::Variable(name.to_string())
}

/// Code that an example leaves out.
pub fn elided() -> CallExpr {
    CallExpr::Elided
}

/// The code `text`, written as it is in every syntax: the caller's code, or
/// an expression of the dialect of rules and of `calc()`.
pub fn source(text: &str) -> CallExpr {
    CallExpr::Source(text.to_string())
}

/// A function literal of `parameters`, each a name and an optional default,
/// and of `body`.
pub fn function_literal(parameters: &[(&str, Option<CallExpr>)], body: CallExpr) -> CallExpr {
    CallExpr::Function {
        parameters: parameters
            .iter()
            .map(|(n, d)| ((*n).to_string(), d.clone()))
            .collect(),
        body: Box::new(body),
    }
}

/// The declaration of the method `function` of the generic `generic` for
/// `types`: a generic of R8 by its qualified name, such as `R8::partial_cmp`,
/// which each host writes as it calls it, and another by its name in the
/// caller's code, such as `describe`.
pub fn method(generic: &str, types: &[CallExpr], function: CallExpr) -> CallExpr {
    CallExpr::Method {
        generic: generic.to_string(),
        types: types.to_vec(),
        function: Box::new(function),
    }
}

/// The assignment of `value` to the name `name`.
pub fn assign(name: &str, value: CallExpr) -> CallExpr {
    CallExpr::Assign {
        name: name.to_string(),
        value: Box::new(value),
    }
}

/// `object` and `name` -> the member `name` of the value of `object`:
/// `tys$site` in R.
pub fn member(object: CallExpr, name: &str) -> CallExpr {
    CallExpr::Member {
        object: Box::new(object),
        name: name.to_string(),
    }
}

/// The value of the argument `name` of the failed call.
pub fn reference(name: &str) -> CallExpr {
    CallExpr::Reference(name.to_string())
}

/// A value for the caller to fill, described by `what`.
pub fn hole(what: &str) -> CallExpr {
    CallExpr::Hole(what.to_string())
}

/// The logical value `on`, as an argument of a call.
pub fn logical(on: bool) -> CallExpr {
    CallExpr::Logical(on)
}

/// The expression `e` of the dialect of rules and of `calc()`.
pub fn expression(e: &Logic) -> CallExpr {
    CallExpr::Expression(e.clone())
}

/// The type object of the declared type `qualified`.
pub fn type_object(qualified: &str) -> CallExpr {
    CallExpr::Type(qualified.to_string())
}

/// A call of `function` whose arguments are the elements of `list`.
pub fn splice(function: &str, list: CallExpr) -> CallExpr {
    CallExpr::Splice {
        function: function.to_string(),
        list: Box::new(list),
    }
}

/// The declaration of the typed function `name`, assigned to the name `name`,
/// of `parameters`, each its name, the call of its type ([`field_type`]), and
/// its default in the host's code; of `body`, the host's code; and of the
/// result type `return_type`.
pub fn typed_function(
    name: &str,
    parameters: &[(String, CallExpr, Option<String>)],
    body: &str,
    return_type: CallExpr,
) -> CallExpr {
    CallExpr::TypedFunction {
        name: name.to_string(),
        parameters: parameters
            .iter()
            .map(|(n, t, d)| Parameter {
                name: n.clone(),
                ty: t.clone(),
                default: d.clone(),
            })
            .collect(),
        body: body.to_string(),
        return_type: Box::new(return_type),
    }
}

/// The call document of the field type `ty`, a call of R8's type
/// constructors with each member that the type states, such as
/// `R8::vec(R8::double(min = 0, allow_missing = true))`: an option of an atomic
/// type is the type's call with the argument `allow_missing`, as is a factor type whose
/// codes may be missing.
/// `None` for a type that
/// is neither a column's type nor a vector or an option of one, such as a
/// matrix, a map, or a struct, and for a bound or a value that is `NaN`.
pub fn field_type(ty: &FieldType) -> Option<CallExpr> {
    type_call(ty, false)
}

/// `type -> call`: [`field_type()`], and the call of raw bytes, of a
/// semi-structured value, of a map, and of a matrix or an array, at any depth:
/// the whole declaration of a type, by which Python prints a type. `None` for a
/// type that names a struct, an enum, a table, or a trait. The element of a matrix
/// is the argument `type` without its name ([`Writer::written`]), a form that
/// Python takes, while R's `type_matrix()` takes `type` by its name.
pub fn whole_type(ty: &FieldType) -> Option<CallExpr> {
    type_call(ty, true)
}

/// `type -> text`: the code of a type in the syntax `s` ([`whole_type()`]), or, for a
/// type without one, its notation in angle brackets, which is no code.
pub fn type_text(ty: &FieldType, s: &dyn crate::problem::Syntax) -> String {
    whole_type(ty).map_or_else(
        || format!("<{}>", crate::ir::notation::notation(ty, s)),
        |c| s.call(&c),
    )
}

/// The call of `ty`; with `whole`, that of a type outside the columns as well.
fn type_call(ty: &FieldType, whole: bool) -> Option<CallExpr> {
    let number = |x: f64| (!x.is_nan()).then_some(CallExpr::Double(x));
    let numbers = |xs: &[f64]| -> Option<CallExpr> {
        xs.iter()
            .map(|x| number(*x))
            .collect::<Option<Vec<_>>>()
            .map(CallExpr::Vector)
    };
    let flag = |a: &mut Vec<(&'static str, CallExpr)>, name: &'static str, on: bool| {
        if on {
            a.push((name, logical(true)));
        }
    };
    let texts =
        |xs: &[Box<str>]| CallExpr::Vector(xs.iter().map(|x| CallExpr::from(&**x)).collect());
    let mut a: Vec<(&'static str, CallExpr)> = Vec::new();
    let function = match ty {
        FieldType::Logical => "R8::logical",
        FieldType::Integer(t) => {
            for (name, v) in [("min", t.min), ("max", t.max)] {
                if let Some(v) = v {
                    a.push((name, CallExpr::from(v)));
                }
            }
            if let Some(v) = &t.values {
                a.push((
                    "values",
                    CallExpr::Vector(v.iter().map(|x| CallExpr::from(*x)).collect()),
                ));
            }
            flag(&mut a, "whole_doubles", t.whole_doubles);
            "R8::integer"
        }
        FieldType::Double(t) => {
            for (name, v) in [
                ("min", t.min()),
                ("max", t.max()),
                ("exclusive_min", t.exclusive_min()),
                ("exclusive_max", t.exclusive_max()),
            ] {
                if let Some(v) = v {
                    a.push((name, number(v)?));
                }
            }
            if let Some(v) = &t.values {
                a.push(("values", numbers(v)?));
            }
            flag(&mut a, "integers", t.integers);
            "R8::double"
        }
        FieldType::Character(t) => {
            if let Some(p) = &t.pattern {
                a.push(("pattern", CallExpr::from(p.as_str())));
            }
            if let Some(v) = &t.values {
                a.push((
                    "values",
                    CallExpr::Vector(v.iter().map(|x| CallExpr::from(&**x)).collect()),
                ));
            }
            "R8::character"
        }
        FieldType::Date => "R8::date",
        FieldType::Posixct {
            zone,
            round_to_microsecond,
        } => {
            if let Some(z) = zone {
                a.push(("zone", CallExpr::from(&**z)));
            }
            flag(&mut a, "round_to_microsecond", *round_to_microsecond);
            "R8::posixct"
        }
        FieldType::PosixctOpen {
            round_to_microsecond,
        } => {
            flag(&mut a, "round_to_microsecond", *round_to_microsecond);
            "R8::posixct_open"
        }
        FieldType::CivilDatetime => "R8::civil_datetime",
        FieldType::Position => "R8::position",
        FieldType::Factor {
            levels,
            ordered,
            missing,
        } => {
            a.push((
                "levels",
                CallExpr::Vector(levels.iter().map(|l| CallExpr::from(&**l)).collect()),
            ));
            flag(&mut a, "ordered", *ordered);
            flag(&mut a, "allow_missing", *missing);
            "R8::factor"
        }
        FieldType::FactorOpen { ordered, missing } => {
            flag(&mut a, "ordered", *ordered);
            flag(&mut a, "allow_missing", *missing);
            "R8::factor_open"
        }
        FieldType::Vec {
            element,
            min_length,
            max_length,
            unique,
        } => {
            a.push(("type", type_call(element, whole)?));
            if let Some(n) = min_length {
                a.push(("min_length", CallExpr::from(u64::from(*n))));
            }
            if let Some(n) = max_length {
                a.push(("max_length", CallExpr::from(u64::from(*n))));
            }
            flag(&mut a, "unique", *unique);
            "R8::vec"
        }
        FieldType::Option { inner } if inner.is_scalar() => {
            let mut atomic = type_call(inner, whole)?;
            if let CallExpr::Call { arguments, .. } = &mut atomic {
                arguments.push(("allow_missing".to_string(), logical(true)));
            }
            return Some(atomic);
        }
        FieldType::Option { inner } => {
            a.push(("type", type_call(inner, whole)?));
            "R8::option"
        }
        _ if !whole => return None,
        FieldType::Raw => "R8::raw",
        FieldType::SemiStructured => "R8::semi_structured",
        FieldType::BtreeMap { value, keys } | FieldType::IndexMap { value, keys } => {
            a.push(("type", type_call(value, whole)?));
            if *keys != CharacterType::default() {
                a.push((
                    "keys",
                    type_call(&FieldType::Character(keys.clone()), whole)?,
                ));
            }
            match ty {
                FieldType::BtreeMap { .. } => "R8::btree_map",
                _ => "R8::index_map",
            }
        }
        FieldType::Matrix {
            element,
            nrow,
            ncol,
        }
        | FieldType::SparseMatrix {
            element,
            nrow,
            ncol,
        } => {
            a.push(("type", type_call(element, whole)?));
            for (name, n) in [("nrow", nrow), ("ncol", ncol)] {
                if let Some(n) = n {
                    a.push((name, CallExpr::from(u64::from(*n))));
                }
            }
            match ty {
                FieldType::Matrix { .. } => "R8::matrix",
                _ => "R8::sparse_matrix",
            }
        }
        FieldType::File {
            format,
            secondary_files,
        } => {
            if let Some(f) = format {
                a.push(("format", CallExpr::from(&**f)));
            }
            if !secondary_files.is_empty() {
                a.push(("secondary_files", texts(secondary_files)));
            }
            "R8::file"
        }
        FieldType::Directory { must_contain } => {
            if !must_contain.is_empty() {
                a.push(("must_contain", texts(must_contain)));
            }
            "R8::directory"
        }
        FieldType::Array { element, dim } => {
            a.push(("type", type_call(element, whole)?));
            if let Some(d) = dim {
                let d = d.iter().map(|n| CallExpr::from(u64::from(*n)));
                a.push(("dim", CallExpr::Vector(d.collect())));
            }
            "R8::array"
        }
        _ => return None,
    };
    Some(call(function, &a))
}

/// Whether `v` is written as one element of a host's vector: a string, a
/// number, a logical value, null, or a hole.
pub fn is_scalar(v: &CallExpr) -> bool {
    matches!(
        v,
        CallExpr::Nothing
            | CallExpr::Logical(_)
            | CallExpr::Integer(_)
            | CallExpr::Double(_)
            | CallExpr::Text(_)
            | CallExpr::Hole(_)
    )
}

/// The name of a function without its namespace.
pub fn short_name(qualified: &str) -> &str {
    qualified.rsplit("::").next().unwrap_or(qualified)
}

/// `(function, syntax) -> code`: the function of the qualified name `qualified`
/// in a sentence: its call without arguments, `` `r8select()` ``, and an
/// operator, such as `base::[`, by its name, `` `[` ``, as the user wrote it.
pub(crate) fn named(qualified: &str, s: &dyn crate::problem::Syntax) -> String {
    let short = short_name(qualified);
    let is_name = |c: char| c.is_alphanumeric() || c == '_' || c == '.';
    match short.chars().all(is_name) {
        true => format!("`{}`", s.call(&call(qualified, &[]))),
        false => format!("`{short}`"),
    }
}

/// How a host writes the parts of a call; [`Writer::write`] writes a whole
/// call from them.
pub trait Writer {
    /// The name of the function `qualified`, as the host calls it.
    fn function(&self, qualified: &str) -> String;
    /// A name of the call: an argument's name or the name of a value.
    fn symbol(&self, name: &str) -> String;
    /// The argument `value`, already written, of the parameter `name`.
    fn named(&self, name: &str, value: &str) -> String {
        format!("{} = {value}", self.symbol(name))
    }
    /// A string literal.
    fn string(&self, s: &str) -> String;
    /// A number literal.
    fn number(&self, x: f64) -> String {
        crate::problem::number_text(x)
    }
    /// An integer literal: the number by default.
    fn integer(&self, n: i64) -> String {
        self.number(n as f64)
    }
    /// Code that an example leaves out.
    fn elided(&self) -> String {
        "...".to_string()
    }
    /// A function literal of `parameters`, each its name and its default,
    /// already written, and of `body`, already written.
    fn function_literal(&self, parameters: &[(String, Option<String>)], body: &str) -> String;
    /// The declaration of the method `function` of the generic `generic` for
    /// `types`, each already written.
    fn method(&self, generic: &str, types: &[String], function: &str) -> String;
    /// The assignment of `value`, already written, to the name `name`.
    fn assign(&self, name: &str, value: &str) -> String;
    /// An expression of the rule dialect, as the host writes it
    /// ([`crate::rules::text::text_in`]); the host-neutral text by default.
    fn expression(&self, e: &Logic) -> String {
        crate::rules::text::text(e)
    }
    /// A logical literal.
    fn boolean(&self, b: bool) -> String;
    /// The literal of the absent value.
    fn nothing(&self) -> String;
    /// A hole for the caller to fill, described by `what`.
    fn hole(&self, what: &str) -> String;
    /// The type object of the declared type `qualified`.
    fn type_object(&self, qualified: &str) -> String {
        short_name(qualified).to_string()
    }
    /// A duration of `value` units of `unit`, the number as the call gives it.
    fn duration(&self, value: f64, unit: DurationUnit) -> String;
    /// A vector or a list of `items`, each written by
    /// [`Writer::written`] with `line`; in the one-line text, the first
    /// [`crate::problem::LISTED`] of more items, then [`crate::problem::more`].
    fn array(&self, items: &[CallExpr], line: bool) -> String;
    /// A record of `members`, each written by [`Writer::written`] with
    /// `line`; `more` stands for the members not written.
    fn record(&self, members: &[(String, CallExpr)], more: bool, line: bool) -> String;
    /// A call of `function`, already written, with the elements of the list
    /// `list`, already written, as its arguments.
    fn splice(&self, function: &str, list: &str) -> String;
    /// The member `name` of `object`, already written.
    fn member(&self, object: &str, name: &str) -> String;
    /// The declaration of the typed function `name`, assigned to the name
    /// `name`: its parameters, each its name, its type, already written, and
    /// its default in the host's code; its body in the host's code; and its
    /// return type, already written.
    fn typed_function(
        &self,
        name: &str,
        parameters: &[(String, String, Option<String>)],
        body: &str,
        return_type: &str,
    ) -> String;

    /// `e` -> its code: the text of a call, or of a value of one, that the
    /// host runs.
    fn write(&self, e: &CallExpr) -> String {
        self.written(e, false)
    }

    /// `e` -> its one-line text: the text that a message writes in its
    /// prose, as [`Writer::write`] writes it, except a vector of more than
    /// [`crate::problem::LISTED`] items, of which it writes the first [`crate::problem::LISTED`] and `and n
    /// more` ([`crate::problem::more`]). The text is no code to run; the
    /// call stays whole.
    fn write_line(&self, e: &CallExpr) -> String {
        self.written(e, true)
    }

    /// The text of `e`, its code ([`Writer::write`]) or, where `line`, its
    /// one-line text ([`Writer::write_line`]).
    fn written(&self, e: &CallExpr, line: bool) -> String {
        match e {
            CallExpr::Nothing => self.nothing(),
            CallExpr::Logical(b) => self.boolean(*b),
            CallExpr::Integer(n) => self.integer(*n),
            CallExpr::Double(x) => self.number(*x),
            CallExpr::Duration { value, unit } => self.duration(*value, *unit),
            CallExpr::Text(s) => self.string(s),
            CallExpr::Vector(items) => self.array(items, line),
            CallExpr::Record { members, more } => self.record(members, *more, line),
            CallExpr::Splice { function, list } => {
                self.splice(&self.function(function), &self.written(list, line))
            }
            CallExpr::Call {
                function,
                arguments,
            } => {
                let subject = ["x", "file", "type"]
                    .into_iter()
                    .filter(|_| !matches!(short_name(function), "list" | "calc" | "calcs"))
                    .find(|s| arguments.iter().any(|(k, _)| k == s));
                let mut written: Vec<String> = Vec::new();
                if let Some((_, v)) = arguments.iter().find(|(k, _)| Some(k.as_str()) == subject) {
                    written.push(self.written(v, line));
                }
                for (k, v) in arguments {
                    if k.is_empty() {
                        written.push(self.written(v, line));
                    } else if Some(k.as_str()) != subject {
                        written.push(self.named(k, &self.written(v, line)));
                    }
                }
                format!("{}({})", self.function(function), written.join(", "))
            }
            CallExpr::Reference(r) => self.symbol(r),
            CallExpr::TypedFunction {
                name,
                parameters,
                body,
                return_type,
            } => {
                let parameters: Vec<(String, String, Option<String>)> = parameters
                    .iter()
                    .map(|p| (p.name.clone(), self.written(&p.ty, line), p.default.clone()))
                    .collect();
                self.typed_function(name, &parameters, body, &self.written(return_type, line))
            }
            CallExpr::Expression(x) => self.expression(x),
            CallExpr::Hole(h) => self.hole(h),
            CallExpr::Type(t) => self.type_object(t),
            CallExpr::Variable(n) => self.symbol(n),
            CallExpr::Elided => self.elided(),
            CallExpr::Source(t) => t.clone(),
            CallExpr::Function { parameters, body } => {
                let parameters: Vec<(String, Option<String>)> = parameters
                    .iter()
                    .map(|(n, d)| (n.clone(), d.as_ref().map(|d| self.written(d, line))))
                    .collect();
                self.function_literal(&parameters, &self.written(body, line))
            }
            CallExpr::Method {
                generic,
                types,
                function,
            } => {
                let types: Vec<String> = types.iter().map(|t| self.written(t, line)).collect();
                let generic = if generic.contains("::") {
                    self.function(generic)
                } else {
                    self.symbol(generic)
                };
                self.method(&generic, &types, &self.written(function, line))
            }
            CallExpr::Assign { name, value } => self.assign(name, &self.written(value, line)),
            CallExpr::Member { object, name } => self.member(&self.written(object, line), name),
        }
    }
}

impl CallExpr {
    /// `self` and `caller`, the caller's expression of an argument of the
    /// failed call by its parameter's name -> the call with each reference to
    /// an argument written as the caller wrote it: `r8set(dat, ...)` for
    /// `r8set(x, ...)`. A reference to an argument for which `caller` gives
    /// `None` stays its parameter's name.
    pub fn with_arguments(mut self, caller: &dyn Fn(&str) -> Option<CallExpr>) -> CallExpr {
        self.substitute(caller);
        self
    }

    /// Replaces in place each reference for which `caller` gives an
    /// expression, at any depth.
    fn substitute(&mut self, callers: &dyn Fn(&str) -> Option<CallExpr>) {
        let each = |v: &mut [CallExpr]| v.iter_mut().for_each(|e| e.substitute(callers));
        match self {
            CallExpr::Reference(r) => {
                if let Some(e) = callers(r) {
                    *self = e;
                }
            }
            CallExpr::Call { arguments: m, .. } | CallExpr::Record { members: m, .. } => {
                m.iter_mut().for_each(|(_, e)| e.substitute(callers))
            }
            CallExpr::Vector(items) => each(items),
            CallExpr::Method {
                types, function, ..
            } => {
                each(types);
                function.substitute(callers);
            }
            CallExpr::TypedFunction {
                parameters,
                return_type,
                ..
            } => {
                parameters.iter_mut().for_each(|p| p.ty.substitute(callers));
                return_type.substitute(callers);
            }
            CallExpr::Function { parameters, body } => {
                parameters
                    .iter_mut()
                    .flat_map(|(_, d)| d)
                    .for_each(|d| d.substitute(callers));
                body.substitute(callers);
            }
            CallExpr::Splice { list: e, .. }
            | CallExpr::Assign { value: e, .. }
            | CallExpr::Member { object: e, .. } => e.substitute(callers),
            CallExpr::Hole(_)
            | CallExpr::Expression(_)
            | CallExpr::Type(_)
            | CallExpr::Nothing
            | CallExpr::Logical(_)
            | CallExpr::Integer(_)
            | CallExpr::Double(_)
            | CallExpr::Duration { .. }
            | CallExpr::Text(_)
            | CallExpr::Variable(_)
            | CallExpr::Elided
            | CallExpr::Source(_) => {}
        }
    }
}

/// `e` -> the number of its values: each null, logical, number, duration, and
/// string that the call holds at any depth, the measure of a call's size that
/// [`suggested`] reads.
pub fn leaves(e: &CallExpr) -> usize {
    match e {
        CallExpr::Nothing
        | CallExpr::Logical(_)
        | CallExpr::Integer(_)
        | CallExpr::Double(_)
        | CallExpr::Duration { .. }
        | CallExpr::Text(_) => 1,
        CallExpr::Vector(items) => items.iter().map(leaves).sum(),
        CallExpr::Method {
            types, function, ..
        } => types.iter().map(leaves).sum::<usize>() + leaves(function),
        CallExpr::Record { members, .. }
        | CallExpr::Call {
            arguments: members, ..
        } => members.iter().map(|(_, v)| leaves(v)).sum(),
        CallExpr::Splice { list, .. } => leaves(list),
        CallExpr::TypedFunction {
            parameters,
            return_type,
            ..
        } => parameters.iter().map(|p| leaves(&p.ty)).sum::<usize>() + leaves(return_type),
        CallExpr::Function { parameters, body } => {
            parameters
                .iter()
                .flat_map(|(_, d)| d)
                .map(leaves)
                .sum::<usize>()
                + leaves(body)
        }
        CallExpr::Assign { value, .. } => leaves(value),
        CallExpr::Member { object, .. } => leaves(object),
        CallExpr::Reference(_)
        | CallExpr::Hole(_)
        | CallExpr::Expression(_)
        | CallExpr::Type(_)
        | CallExpr::Variable(_)
        | CallExpr::Elided
        | CallExpr::Source(_) => 0,
    }
}

/// `e` -> the call that a suggestion writes in full, or `None`: a suggestion
/// is code to run and is never shortened, so a call of more than
/// [`crate::problem::SUGGESTED`] values ([`leaves`]) is no suggestion, and
/// the message keeps its other suggestions.
pub fn suggested(e: CallExpr) -> Option<CallExpr> {
    (leaves(&e) <= crate::problem::SUGGESTED).then_some(e)
}

/// The most characters of the caller's code that a suggestion writes
/// ([`caller_code`]), the width at which R's `deparse1()` writes one line.
const CALLER_CHARACTERS: usize = 500;

/// `text` and `lengths`, the caller's code and the length of each value it
/// writes -> its [`CallExpr::Source`], or `None` where the values number more
/// than [`crate::problem::SUGGESTED`] or the code holds more than 500
/// characters (`CALLER_CHARACTERS`), so that a suggestion keeps the
/// parameter's name in place of code it would not write in full.
pub fn caller_code(text: &str, lengths: &[usize]) -> Option<CallExpr> {
    (lengths.iter().sum::<usize>() <= crate::problem::SUGGESTED
        && text.chars().count() <= CALLER_CHARACTERS)
        .then(|| source(text))
}

/// The text of a data object of the class `class` in the caller's code, where
/// a call that a program built holds the object itself: `<data.frame>`.
pub fn data_object(class: &str) -> String {
    format!("<{class}>")
}

/// The items of a vector that a writer writes, each by `write`: every item of
/// its code, and in its one-line text (`line`) the first
/// [`crate::problem::LISTED`] of more items, then `and n more`
/// ([`crate::problem::more`]).
pub fn listed(items: &[CallExpr], line: bool, write: impl Fn(&CallExpr) -> String) -> Vec<String> {
    let shown = if line {
        crate::problem::LISTED.min(items.len())
    } else {
        items.len()
    };
    let mut written: Vec<String> = items[..shown].iter().map(write).collect();
    if shown < items.len() {
        written.push(crate::problem::more(items.len() - shown));
    }
    written
}

/// Whether `n` is an identifier of the neutral syntax: a letter or an
/// underscore, then letters, digits, and underscores.
fn identifier(n: &str) -> bool {
    let mut c = n.chars();
    c.next()
        .is_some_and(|f| f.is_ascii_alphabetic() || f == '_')
        && c.all(|ch| ch.is_ascii_alphanumeric() || ch == '_')
}

/// The neutral syntax of calls, the shell's typed calls: `to_raven(x, types =
/// {ratio: double(min = 0, allow_missing = true)})`. Literals are JSON, a record
/// is `{name: value}`, a hole is `?`, and a spliced list is `f(...x)`.
impl Writer for crate::problem::Neutral {
    fn function(&self, qualified: &str) -> String {
        short_name(qualified).to_string()
    }
    fn symbol(&self, name: &str) -> String {
        if identifier(name) {
            name.to_string()
        } else {
            format!("`{}`", name.replace('`', "\\`"))
        }
    }
    fn string(&self, s: &str) -> String {
        crate::emit::string_text(s)
    }
    fn boolean(&self, b: bool) -> String {
        b.to_string()
    }
    fn nothing(&self) -> String {
        "nothing".to_string()
    }
    fn hole(&self, _what: &str) -> String {
        "?".to_string()
    }
    /// `duration(1.5, "days")`: the number and the unit's name.
    fn duration(&self, value: f64, unit: DurationUnit) -> String {
        format!(
            "duration({}, {})",
            self.number(value),
            self.string(unit.name())
        )
    }
    fn array(&self, items: &[CallExpr], line: bool) -> String {
        format!(
            "[{}]",
            listed(items, line, |v| self.written(v, line)).join(", ")
        )
    }
    fn record(&self, members: &[(String, CallExpr)], more: bool, line: bool) -> String {
        let mut items: Vec<String> = members
            .iter()
            .map(|(k, v)| {
                if identifier(k) {
                    format!("{k}: {}", self.written(v, line))
                } else {
                    format!("{}: {}", self.string(k), self.written(v, line))
                }
            })
            .collect();
        if more {
            items.push("...".to_string());
        }
        format!("{{{}}}", items.join(", "))
    }
    fn splice(&self, function: &str, list: &str) -> String {
        format!("{function}(...{list})")
    }
    fn member(&self, object: &str, name: &str) -> String {
        format!("{object}[{}]", self.string(name))
    }
    /// `fn(x, n = 1) body`, as the shell writes a typed function's body.
    fn function_literal(&self, parameters: &[(String, Option<String>)], body: &str) -> String {
        let parameters: Vec<String> = parameters
            .iter()
            .map(|(p, d)| match d {
                Some(d) => format!("{} = {d}", self.symbol(p)),
                None => self.symbol(p),
            })
            .collect();
        format!("fn({}) {body}", parameters.join(", "))
    }
    /// `implement(f, T, fn(x) ...)`: the generic, the types, and the method.
    fn method(&self, generic: &str, types: &[String], function: &str) -> String {
        let mut args = vec![generic.to_string()];
        args.extend(types.iter().cloned());
        args.push(function.to_string());
        format!("implement({})", args.join(", "))
    }
    fn assign(&self, name: &str, value: &str) -> String {
        format!("{} = {value}", self.symbol(name))
    }
    fn typed_function(
        &self,
        name: &str,
        parameters: &[(String, String, Option<String>)],
        body: &str,
        return_type: &str,
    ) -> String {
        let parameters: Vec<String> = parameters
            .iter()
            .map(|(p, t, d)| match d {
                Some(d) => format!("{}: {t} = {d}", self.symbol(p)),
                None => format!("{}: {t}", self.symbol(p)),
            })
            .collect();
        format!(
            "{} = new_function({}, fn({}) {body}, return_type = {return_type})",
            self.symbol(name),
            self.string(name),
            parameters.join(", ")
        )
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::problem::{Neutral, Syntax};

    /// The whole declaration of a map or of a matrix is a call at any depth, which
    /// `field_type()` does not give; a named type has none.
    #[test]
    fn a_type_outside_the_columns_has_a_whole_call() {
        use crate::ir::build;
        use crate::problem::PythonSyntax;
        let keys = build::character(Some("^a"), None).unwrap();
        let matrix = build::matrix(build::logical(), Some(2.0), None).unwrap();
        let map = build::index_map(matrix, Some(keys)).unwrap();
        let ty = build::vec(map, None, Some(3.0), false).unwrap();
        assert_eq!(field_type(&ty), None);
        assert_eq!(
            PythonSyntax.call(&whole_type(&ty).unwrap()),
            "r8.type_vec(r8.type_index_map(r8.type_matrix(r8.type_logical(), nrow=2), \
             keys=r8.type_character(pattern=\"^a\")), max_length=3)"
        );
        let named = build::named_type(crate::name::QualifiedName::parse("p::S").unwrap());
        let option = build::option(named).unwrap();
        assert_eq!(whole_type(&option), None);
        assert_eq!(type_text(&option, &PythonSyntax), "<optional `p::S`>");
        let file = build::file(Some("bam"), vec![".bai".into(), ".csi".into()]).unwrap();
        assert_eq!(
            PythonSyntax.call(&whole_type(&file).unwrap()),
            "r8.type_file(format=\"bam\", secondary_files=[\".bai\", \".csi\"])"
        );
        let directory = build::directory(Vec::new()).unwrap();
        assert_eq!(
            PythonSyntax.call(&whole_type(&directory).unwrap()),
            "r8.type_directory()"
        );
    }

    /// The caller's code is a suggestion's argument up to 50 values.
    #[test]
    fn the_caller_s_code_of_more_than_suggested_values_is_no_argument() {
        let at = |n: usize| caller_code("c(...)", &vec![1; n]);
        assert_eq!(at(50), Some(source("c(...)")));
        assert_eq!(at(51), None);
        // One value of 500 characters is code, and of 501 none, where the
        // values alone admitted it.
        let long = |n: usize| format!("\"{}\"", "a".repeat(n - 2));
        assert_eq!(caller_code(&long(500), &[1]), Some(source(&long(500))));
        assert_eq!(caller_code(&long(501), &[1]), None);
    }

    /// A member of the caller's value is written in each syntax and in its
    /// call document, and takes the place of a reference that the caller's
    /// expressions name.
    #[test]
    fn a_member_of_the_caller_s_value_is_written_in_each_syntax() {
        use crate::problem::RSyntax;
        let of_tys = |name: &str| member(variable("tys"), name);
        assert_eq!(RSyntax.write(&of_tys("site")), "tys$site");
        assert_eq!(RSyntax.write(&of_tys("a b")), "tys$`a b`");
        assert_eq!(Neutral.write(&of_tys("site")), r#"tys["site"]"#);
        assert_eq!(
            of_tys("site").to_document(),
            serde_json::json!({"$member": "site", "of": {"$variable": "tys"}})
        );
        let quoted = member(variable("my var"), "if");
        assert_eq!(RSyntax.write(&quoted), "`my var`$`if`");
        let set = call(
            "R8::set",
            &[
                ("x", reference("x")),
                ("types", reference("types")),
                ("by", reference("by")),
            ],
        );
        let callers = |name: &str| match name {
            "x" => Some(variable("dat")),
            "types" => Some(of_tys("site")),
            _ => None,
        };
        assert_eq!(
            RSyntax.write(&set.with_arguments(&callers)),
            "r8set(dat, types = tys$site, by = by)"
        );
    }

    /// The one-line text writes a vector of more than `LISTED` items as its
    /// first `LISTED` and the count of the rest, in each syntax; the code
    /// writes it whole, and R's range `a:b` stays whole in both.
    #[test]
    fn the_one_line_text_lists_the_first_items_of_a_long_vector() {
        use crate::problem::RSyntax;
        let factor = |n: usize| {
            call(
                "R8::factor",
                &[(
                    "levels",
                    CallExpr::Vector((1..=n).map(|i| CallExpr::from(format!("L{i}"))).collect()),
                )],
            )
        };
        assert_eq!(
            RSyntax.write_line(&factor(5)),
            r#"type_factor(levels = c("L1", "L2", "L3", "L4", "L5"))"#
        );
        assert_eq!(
            RSyntax.write_line(&factor(6)),
            r#"type_factor(levels = c("L1", "L2", "L3", "L4", "L5", and 1 more))"#
        );
        assert_eq!(
            Neutral.write_line(&factor(6)),
            r#"factor(levels = ["L1", "L2", "L3", "L4", "L5", and 1 more])"#
        );
        assert_eq!(RSyntax.write(&factor(6)), RSyntax.call(&factor(6)));
        assert!(RSyntax.write(&factor(6)).ends_with(r#""L5", "L6"))"#));
        let range = CallExpr::Vector((1..=10_000).map(CallExpr::Integer).collect());
        assert_eq!(RSyntax.write_line(&range), "1:10000");
        let six = CallExpr::Vector([3, 1, 4, 1, 5, 9].map(CallExpr::Integer).to_vec());
        assert_eq!(
            RSyntax.write_line(&six),
            "c(3L, 1L, 4L, 1L, 5L, and 1 more)"
        );
        assert_eq!(leaves(&factor(6)), 6);
        assert_eq!(
            suggested(factor(crate::problem::SUGGESTED)),
            Some(factor(50))
        );
        assert_eq!(suggested(factor(crate::problem::SUGGESTED + 1)), None);
    }

    #[test]
    fn writes_the_shells_typed_calls() {
        let doc = call(
            "R8::to_raven",
            &[
                ("x", reference("x")),
                (
                    "types",
                    CallExpr::record([(
                        "ratio",
                        call(
                            "R8::double",
                            &[("min", 0.0.into()), ("allow_missing", true.into())],
                        ),
                    )]),
                ),
            ],
        );
        assert_eq!(
            Neutral.call(&doc),
            "to_raven(x, types = {ratio: double(min = 0, allow_missing = true)})"
        );
        assert_eq!(
            crate::problem::RSyntax.call(&doc),
            "r8to_raven(x, types = list(ratio = type_double(min = 0, allow_missing = TRUE)))"
        );
        assert_eq!(
            Neutral.call(&CallExpr::Record {
                members: vec![(
                    "Sepal.Length".into(),
                    CallExpr::Vector(vec![1.into(), 2.5.into()])
                )],
                more: true,
            }),
            "{\"Sepal.Length\": [1, 2.5], ...}"
        );
        assert_eq!(
            Neutral.call(&call("R8::option", &[("type", call("R8::double", &[]))])),
            "option(double())"
        );
        assert_eq!(
            Neutral.call(&splice("R8::Raven", reference("x"))),
            "Raven(...x)"
        );
        assert_eq!(
            Neutral.call(&call(
                "R8::convert",
                &[("x", reference("x")), ("type", type_object("demo::Vitals"))]
            )),
            "convert(x, type = Vitals)"
        );
        assert_eq!(
            Neutral.call(&CallExpr::record([("a", hole("value"))])),
            "{a: ?}"
        );
    }

    /// The call document writes each argument in the order of the call, and
    /// each form of a value as its JSON.
    #[test]
    fn writes_the_call_document() {
        let doc = call(
            "R8::to_raven",
            &[
                ("x", reference("x")),
                (
                    "types",
                    CallExpr::Record {
                        members: vec![
                            (
                                "b".into(),
                                call("R8::double", &[("allow_missing", true.into())]),
                            ),
                            ("a".into(), vec![1, 2].into()),
                            (
                                "c".into(),
                                CallExpr::Vector(vec![2.5.into(), CallExpr::Nothing]),
                            ),
                            ("d".into(), hole("value")),
                        ],
                        more: true,
                    },
                ),
                ("y", splice("R8::Raven", reference("x"))),
                ("z", type_object("demo::Vitals")),
            ],
        );
        assert_eq!(
            doc.to_document(),
            serde_json::json!({
                "$function": "R8::to_raven",
                "arguments": {
                    "x": {"$ref": "x"},
                    "types": {
                        "b": {"$function": "R8::double", "arguments": {"allow_missing": true}},
                        "a": [1, 2],
                        "c": [2.5, null],
                        "d": {"$hole": "value"},
                        "...": true,
                    },
                    "y": {"$function": "R8::Raven", "$splice": {"$ref": "x"}},
                    "z": {"$type": "demo::Vitals"},
                },
            })
        );
    }

    /// A duration as the call gives it, the fraction of a unit included: in R,
    /// `as.difftime()` in the units of R's `difftime`, microseconds as seconds;
    /// in the neutral syntax, `duration()` of the unit's name; and its document.
    #[test]
    fn writes_a_duration_in_each_hosts_syntax() {
        use crate::problem::RSyntax;
        let r: &dyn Syntax = &RSyntax;
        let neutral: &dyn Syntax = &Neutral;
        let d = |value, unit| CallExpr::Duration { value, unit };
        for (value, unit, in_r, in_neutral) in [
            (
                1.5,
                DurationUnit::Days,
                "as.difftime(1.5, units = \"days\")",
                "duration(1.5, \"days\")",
            ),
            (
                15.0,
                DurationUnit::Minutes,
                "as.difftime(15, units = \"mins\")",
                "duration(15, \"minutes\")",
            ),
            (
                30.0,
                DurationUnit::Seconds,
                "as.difftime(30, units = \"secs\")",
                "duration(30, \"seconds\")",
            ),
            (
                0.1,
                DurationUnit::Hours,
                "as.difftime(0.1, units = \"hours\")",
                "duration(0.1, \"hours\")",
            ),
            (
                2.0,
                DurationUnit::Weeks,
                "as.difftime(2, units = \"weeks\")",
                "duration(2, \"weeks\")",
            ),
            (
                250.0,
                DurationUnit::Microseconds,
                "as.difftime(0.00025, units = \"secs\")",
                "duration(250, \"microseconds\")",
            ),
        ] {
            assert_eq!(r.call(&d(value, unit)), in_r);
            assert_eq!(neutral.call(&d(value, unit)), in_neutral);
        }
        let c = call(
            "R8::join_asof",
            &[
                ("x", reference("x")),
                ("max_distance", d(1.5, DurationUnit::Days)),
            ],
        );
        assert_eq!(
            neutral.call(&c),
            "join_asof(x, max_distance = duration(1.5, \"days\"))"
        );
        let doc = d(1.5, DurationUnit::Days).to_document();
        assert_eq!(doc, serde_json::json!({"$duration": 1.5, "unit": "days"}));
    }

    /// The code of an example: arguments by position among named ones, a name of the caller's
    /// code, code left out, the caller's own code, a function literal, a
    /// method, and an assignment, in R and in the neutral syntax, which
    /// its document holds.
    #[test]
    fn writes_the_code_of_an_example() {
        use crate::problem::RSyntax;
        let params = call(
            "R8::params",
            &[
                ("", variable("x")),
                ("", "*".into()),
                (
                    "verbosity",
                    call(
                        "R8::arg",
                        &[("", call("R8::integer", &[("min", 0.into())]))],
                    ),
                ),
            ],
        );
        let r: &dyn Syntax = &RSyntax;
        let neutral: &dyn Syntax = &Neutral;
        assert_eq!(
            r.call(&params),
            "params(x, \"*\", verbosity = arg(type_integer(min = 0L)))"
        );
        assert_eq!(
            neutral.call(&params),
            "params(x, \"*\", verbosity = arg(integer(min = 0)))"
        );
        let m = method(
            "describe",
            &[type_object("demo::Fit")],
            function_literal(&[("x", None)], elided()),
        );
        assert_eq!(r.call(&m), "implement(describe, Fit) <- function(x) ...");
        assert_eq!(neutral.call(&m), "implement(describe, Fit, fn(x) ...)");
        let f = function_literal(
            &[("x", Some(call("R8::arg", &[("", call("R8::double", &[]))])))],
            call("R8::rust", &[]),
        );
        assert_eq!(r.call(&f), "function(x = arg(type_double())) rust()");
        let a = assign(
            "as_target",
            call("R8::converter", &[("", variable("Target"))]),
        );
        assert_eq!(r.call(&a), "as_target <- r8converter(Target)");
        assert_eq!(neutral.call(&a), "as_target = converter(Target)");
        let c = call(
            "R8::calcs",
            &[
                ("n", call("R8::n", &[])),
                (
                    "",
                    call(
                        "base::list",
                        &[("", call("R8::calc", &[("", source("mean(sbp)"))]))],
                    ),
                ),
            ],
        );
        assert_eq!(r.call(&c), "calcs(n = r8n(), list(calc(mean(sbp))))");
        let typed = call(
            "R8::calc",
            &[
                ("", source("mean(each(xs))")),
                ("type", call("R8::double", &[])),
            ],
        );
        assert_eq!(r.call(&typed), "calc(mean(each(xs)), type = type_double())");
        for e in [params, m, f, a, c, typed] {
            assert_eq!(
                e.to_document(),
                serde_json::json!({"$source": Writer::write(&Neutral, &e)}),
                "the document of an example's form holds its text in the neutral syntax"
            );
        }
    }
}

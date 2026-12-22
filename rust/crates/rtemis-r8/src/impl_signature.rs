//! The signatures of a compiled impl's methods, against the declaration of
//! their trait, and of a function's compiled body, against the function's
//! declaration.
//!
//! Compiled code states a signature as the methods of a [`TraitDef`], or as a
//! [`FunctionDef`], whose types are those of its parameters and results: a
//! parameter without a type is one that the code receives as a value of the
//! host. [`check_method`] compares a method with the registered trait's,
//! [`check_function`] a function's body with the registered function, and
//! [`own_return_type`] gives the result type of a method that returns a
//! narrower type than its trait declares; [`crate::identity::trait_hash`]
//! identifies a trait's declaration.
//! spec: R8/class-system#signatures-of-impls-in-rust

use crate::ir::notation::notation;
use crate::ir::{
    CharacterType, DoubleType, FieldType, FunctionDef, IntegerType, Literal, MethodDef, ParamDef,
    RequiredField, ReturnType, TraitDef, TypeRef,
};
use crate::layout::declaration::{DEFAULT_WIDTH, literal_text};
use crate::message::cut_text;
use crate::name::Name;
use crate::problem::Syntax;
use crate::rules::{NoLookup, Shown, TypeLookup};

/// A difference of a method's signature from its trait's declaration, or of
/// a required field's accessor.
#[derive(Debug, Clone, PartialEq)]
pub struct Mismatch {
    /// The name of the method in the trait, or of the required field.
    pub member: String,
    /// The difference.
    pub difference: SignatureMismatch,
}

/// A difference of the signature that compiled code states for a method, a
/// function, or an accessor from its declaration, which
/// [`text()`](SignatureMismatch::text) words in one clause, such as "its
/// parameter `by` is integer, and in the declaration double".
/// spec: R8/class-system#signatures-of-impls-in-rust
#[derive(Debug, Clone, PartialEq)]
pub enum SignatureMismatch {
    /// The parameters differ in their names or their number: `stated`, as
    /// compiled code states them, the receiver named as declared, and
    /// `declared`.
    Params {
        /// The names of the parameters that compiled code states.
        stated: Vec<String>,
        /// The names of the declared parameters.
        declared: Vec<String>,
    },
    /// Compiled code dispatches on the parameter `name`, and the declaration
    /// does not.
    DispatchStated {
        /// The parameter.
        name: String,
    },
    /// The declaration dispatches on the parameter `name`, and compiled code
    /// does not.
    DispatchDeclared {
        /// The parameter.
        name: String,
    },
    /// The parameter `name` is of the type `stated`, and of `declared` in the
    /// declaration; `None` is a parameter without a type.
    ParamType {
        /// The parameter.
        name: String,
        /// The type that compiled code states.
        stated: Option<FieldType>,
        /// The declared type.
        declared: Option<FieldType>,
    },
    /// The parameter `name`, whose value the function decides where a call
    /// omits it, is of the type `stated`, and compiled code takes it as an
    /// option of `declared` without its constraints.
    DecidedParamType {
        /// The parameter.
        name: String,
        /// The type that compiled code states.
        stated: Option<FieldType>,
        /// The declared type.
        declared: FieldType,
    },
    /// The default `stated` of the parameter `name`, of the type `ty`, is not
    /// the declared default.
    Default {
        /// The parameter.
        name: String,
        /// The default that compiled code states.
        stated: Literal,
        /// The parameter's type that compiled code states.
        ty: Option<FieldType>,
    },
    /// A method that returns the type of its first argument returns
    /// `stated` in an impl for `target`.
    ReturnsOther {
        /// The result type that compiled code states.
        stated: FieldType,
        /// The impl's target.
        target: TypeRef,
    },
    /// The result type `stated` does not fit `declared`.
    Returns {
        /// The result type that compiled code states.
        stated: FieldType,
        /// The declared result type.
        declared: FieldType,
    },
    /// The tag member `stated` differs from the declared one, `None` where the
    /// declaration has none.
    Tag {
        /// The tag member that compiled code states.
        stated: Name,
        /// The declared tag member.
        declared: Option<Name>,
    },
    /// An accessor gives a field that the trait does not require.
    FieldNotRequired,
    /// An accessor gives the type `stated`, and the trait requires `declared`.
    Accessor {
        /// The type that the accessor gives.
        stated: FieldType,
        /// The type that the trait requires.
        declared: FieldType,
    },
}

impl SignatureMismatch {
    /// `(self, syntax) -> text`: the difference in one clause, the parameters'
    /// and the result's types in their notation ([`notation()`]), and a
    /// default in the host's syntax ([`Syntax::literal()`]), cut at 60
    /// characters.
    pub fn text(&self, s: &dyn Syntax) -> String {
        let list = |n: &[String]| format!("({})", n.join(", "));
        match self {
            SignatureMismatch::Params { stated, declared } => format!(
                "it takes the parameters {}, and the declaration {}",
                list(stated),
                list(declared)
            ),
            SignatureMismatch::DispatchStated { name } => {
                format!("it dispatches on `{name}`, and the declaration does not")
            }
            SignatureMismatch::DispatchDeclared { name } => {
                format!("the declaration dispatches on `{name}`, and it does not")
            }
            SignatureMismatch::ParamType {
                name,
                stated,
                declared,
            } => format!(
                "its parameter `{name}` is {}, and in the declaration {}",
                type_text(stated.as_ref(), s),
                type_text(declared.as_ref(), s)
            ),
            SignatureMismatch::DecidedParamType {
                name,
                stated,
                declared,
            } => format!(
                "its parameter `{name}` is {}, and in the declaration {}, whose value the function decides where a call omits it",
                type_text(stated.as_ref(), s),
                type_text(
                    Some(&FieldType::Option {
                        inner: Box::new(bare(declared))
                    }),
                    s
                )
            ),
            SignatureMismatch::Default { name, stated, ty } => {
                let text = match (stated, ty) {
                    (Literal::Null, _) => s.shown(&Shown::Absent),
                    (l, Some(t)) => literal_text(l, t, &NoLookup, s),
                    (l, None) => l.kind().to_string(),
                };
                let text = cut_text(&text, DEFAULT_WIDTH);
                format!(
                    "the default of its parameter `{name}` is {text}, and the declaration's is another"
                )
            }
            SignatureMismatch::ReturnsOther { stated, target } => format!(
                "it returns {}, and the declaration the type of its first argument, {target}",
                notation(stated, s)
            ),
            SignatureMismatch::Returns { stated, declared } => format!(
                "it returns {}, and the declaration {}",
                notation(stated, s),
                notation(declared, s)
            ),
            SignatureMismatch::Tag {
                stated,
                declared: Some(d),
            } => format!("its tag member is `{stated}`, and in the declaration `{d}`"),
            SignatureMismatch::Tag {
                stated,
                declared: None,
            } => format!("its tag member is `{stated}`, and the declaration has none"),
            SignatureMismatch::FieldNotRequired => {
                "the declaration requires no field of this name".to_string()
            }
            SignatureMismatch::Accessor { stated, declared } => format!(
                "its accessor gives {}, and the declaration requires {}",
                notation(stated, s),
                notation(declared, s)
            ),
        }
    }
}

/// `t` without its constraints: bounds, allowed values, patterns, and
/// lengths, through `option()` and `vec()`.
pub fn bare(t: &FieldType) -> FieldType {
    match t {
        FieldType::Integer(_) => FieldType::Integer(IntegerType::default()),
        FieldType::Double(_) => FieldType::Double(DoubleType::default()),
        FieldType::Character(_) => FieldType::Character(CharacterType::default()),
        FieldType::Option { inner } => FieldType::Option {
            inner: Box::new(bare(inner)),
        },
        FieldType::Vec { element, .. } => FieldType::Vec {
            element: Box::new(bare(element)),
            min_length: None,
            max_length: None,
            unique: false,
        },
        other => other.clone(),
    }
}

/// Whether compiled code has a parameter type of its own for the bare type
/// `t`, and so states it: a scalar of a number, a logical, or a string, a
/// vector of numbers or logicals, bytes, and `option()` of one. It may
/// receive a value of any other type as a value of the host.
fn has_own_type(t: &FieldType) -> bool {
    match t {
        FieldType::Logical
        | FieldType::Integer(_)
        | FieldType::Double(_)
        | FieldType::Character(_)
        | FieldType::Raw => true,
        FieldType::Option { inner } => has_own_type(inner),
        FieldType::Vec { element, .. } => matches!(
            **element,
            FieldType::Logical | FieldType::Integer(_) | FieldType::Double(_)
        ),
        _ => false,
    }
}

/// The names of the parameters `params`.
fn names(params: &[ParamDef]) -> Vec<String> {
    params.iter().map(|p| p.name().to_string()).collect()
}

/// The notation of a parameter's type, or that it has none.
fn type_text(t: Option<&FieldType>, s: &dyn Syntax) -> String {
    t.map_or_else(|| "without a type".to_string(), |t| notation(t, s))
}

fn check_params(have: &MethodDef, want: &MethodDef, out: &mut Vec<SignatureMismatch>) {
    check_param_list(
        &have.params,
        &want.params,
        (&have.dispatch_positions(), &want.dispatch_positions()),
        out,
    );
}

/// The differences of the parameters `have` from `want`, whose dispatched
/// positions are `dispatched`. The first parameter of `have` may have no name,
/// the receiver of compiled code, which has a name only when the code states
/// it.
fn check_param_list(
    have: &[ParamDef],
    want: &[ParamDef],
    dispatched: (&[usize], &[usize]),
    out: &mut Vec<SignatureMismatch>,
) {
    let named = have.len() == want.len()
        && have
            .iter()
            .zip(want)
            .enumerate()
            .all(|(i, (h, w))| h.name() == w.name() || (i == 0 && h.name().is_empty()));
    if !named {
        let mut stated = have.to_vec();
        if let (Some(h), Some(w)) = (stated.first_mut(), want.first())
            && h.name().is_empty()
        {
            *h = ParamDef::Name(w.name().to_string());
        }
        out.push(SignatureMismatch::Params {
            stated: names(&stated),
            declared: names(want),
        });
        return;
    }
    let (hd, wd) = dispatched;
    for (i, (h, w)) in have.iter().zip(want).enumerate() {
        let name = w.name();
        match (hd.contains(&i), wd.contains(&i)) {
            (true, true) => continue,
            (true, false) => {
                out.push(SignatureMismatch::DispatchStated { name: name.into() });
                continue;
            }
            (false, true) => {
                out.push(SignatureMismatch::DispatchDeclared { name: name.into() });
                continue;
            }
            (false, false) => {}
        }
        if name == "..." {
            continue;
        }
        // A parameter whose value the function decides receives the host's
        // null where a call omits it, which compiled code takes as an option
        // of the declared type.
        let decided = matches!(w, ParamDef::Full(q) if q.decided_default);
        let same = match (h.ty(), w.ty()) {
            (Some(FieldType::Option { inner }), Some(w)) if decided => {
                **inner == *w || **inner == bare(w)
            }
            (Some(_), Some(_)) if decided => false,
            (Some(h), Some(w)) => h == w || *h == bare(w),
            (Some(_), None) => false,
            (None, Some(w)) => !has_own_type(&bare(w)),
            (None, None) => true,
        };
        if !same {
            out.push(match w.ty() {
                Some(t) if decided => SignatureMismatch::DecidedParamType {
                    name: name.into(),
                    stated: h.ty().cloned(),
                    declared: t.clone(),
                },
                _ => SignatureMismatch::ParamType {
                    name: name.into(),
                    stated: h.ty().cloned(),
                    declared: w.ty().cloned(),
                },
            });
            continue;
        }
        fn default(p: &ParamDef) -> Option<&crate::ir::Literal> {
            match p {
                ParamDef::Full(p) => p.default.as_deref(),
                ParamDef::Name(_) => None,
            }
        }
        if let Some(d) = default(h)
            && default(w) != Some(d)
        {
            out.push(SignatureMismatch::Default {
                name: name.into(),
                stated: d.clone(),
                ty: h.ty().cloned(),
            });
        }
    }
}

/// The qualified name of the type an impl is for, when it is an R8 type.
fn target_name(target: &TypeRef) -> Option<FieldType> {
    match target {
        TypeRef::Named { name } => Some(FieldType::Named { name: name.clone() }),
        _ => None,
    }
}

fn check_return(
    have: &MethodDef,
    want: &MethodDef,
    target: &TypeRef,
    lookup: &dyn TypeLookup,
    out: &mut Vec<SignatureMismatch>,
) {
    let Some(ReturnType::Type(h)) = &have.return_type else {
        return;
    };
    let is_self =
        want.name.is_replacement() || matches!(want.return_type, Some(ReturnType::SelfType(_)));
    if is_self {
        if target_name(target).is_some_and(|t| t != **h) {
            out.push(SignatureMismatch::ReturnsOther {
                stated: (**h).clone(),
                target: target.clone(),
            });
        }
        return;
    }
    if let Some(ReturnType::Type(w)) = &want.return_type
        && !crate::ir::fits(lookup, h, &bare(w))
    {
        out.push(SignatureMismatch::Returns {
            stated: (**h).clone(),
            declared: (**w).clone(),
        });
    }
}

/// The differences of `have`, the signature of a method of an impl for
/// `target`, from `want`, its method of the trait.
///
/// The parameters have the names of the declaration, in order, and dispatch
/// on the same ones. A parameter's type is the declared one without its
/// constraints, or with them; a parameter without a declared type has none,
/// and neither may one of a declared type that compiled code receives as a
/// value of the host. A stated default is the declared one. The result fits
/// the declared return type, without its constraints; the result of a method
/// that returns `Self` and of a replacement method is of the target.
pub fn check_method(
    have: &MethodDef,
    want: &MethodDef,
    target: &TypeRef,
    lookup: &dyn TypeLookup,
) -> Vec<Mismatch> {
    let mut lines = Vec::new();
    check_params(have, want, &mut lines);
    check_return(have, want, target, lookup, &mut lines);
    lines
        .into_iter()
        .map(|difference| Mismatch {
            member: want.name.to_string(),
            difference,
        })
        .collect()
}

/// The differences of `have`, the declaration of a function as its compiled
/// body states it, from `want`, the function's declaration.
///
/// The parameters have the names of the declaration, in order, each of the
/// declared type without its constraints, or with them, as for a method
/// ([`check_method()`]); a parameter without a declared type has none, and
/// neither may one of a declared type that compiled code receives as a value
/// of the host. A stated default is the declared one. The result fits the
/// declared return type without its constraints.
pub fn check_function(
    have: &FunctionDef,
    want: &FunctionDef,
    lookup: &dyn TypeLookup,
) -> Vec<SignatureMismatch> {
    let mut lines = Vec::new();
    check_param_list(&have.params, &want.params, (&[], &[]), &mut lines);
    if let (Some(ReturnType::Type(h)), Some(ReturnType::Type(w))) =
        (&have.return_type, &want.return_type)
        && !crate::ir::fits(lookup, h, &bare(w))
    {
        lines.push(SignatureMismatch::Returns {
            stated: (**h).clone(),
            declared: (**w).clone(),
        });
    }
    lines
}

/// The differences of the tag member and the accessors of required fields of
/// `have`, the signatures of an impl, from its trait `want`: a stated tag
/// member is the trait's, and each accessor gives a field that the trait
/// requires, of its type, without its constraints.
pub fn check_members(have: &TraitDef, want: &TraitDef) -> Vec<Mismatch> {
    let tag = have
        .tag
        .as_ref()
        .filter(|t| want.tag.as_ref() != Some(t))
        .map(|t| Mismatch {
            member: t.to_string(),
            difference: SignatureMismatch::Tag {
                stated: t.clone(),
                declared: want.tag.clone(),
            },
        });
    tag.into_iter()
        .chain(check_fields(&have.required_fields, want))
        .collect()
}

fn check_fields(have: &[RequiredField], want: &TraitDef) -> Vec<Mismatch> {
    have.iter()
        .filter_map(|h| {
            let declared = want.required_fields.iter().find(|w| w.name == h.name);
            let difference = match declared {
                None => SignatureMismatch::FieldNotRequired,
                Some(w) if h.ty == w.ty || h.ty == bare(&w.ty) => return None,
                Some(w) => SignatureMismatch::Accessor {
                    stated: h.ty.clone(),
                    declared: w.ty.clone(),
                },
            };
            Some(Mismatch {
                member: h.name.to_string(),
                difference,
            })
        })
        .collect()
}

/// The result type of a method that returns a narrower type than `want`, its
/// method of the trait, declares.
pub fn own_return_type(
    have: &MethodDef,
    want: &MethodDef,
    lookup: &dyn TypeLookup,
) -> Option<FieldType> {
    match (&have.return_type, &want.return_type) {
        (Some(ReturnType::Type(h)), Some(ReturnType::Type(w)))
            if h != w && !want.name.is_replacement() && crate::ir::fits(lookup, h, w) =>
        {
            Some((**h).clone())
        }
        _ => None,
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ir::IrDocument;
    use crate::problem::{Neutral, r::RSyntax};
    use serde_json::json;

    fn doc() -> IrDocument {
        crate::ir::json::test_support::from_value(json!({
            "$ir": 1,
            "namespace": "p",
            "types": [
                {"kind": "struct", "name": "Range", "version": 1, "fields": []},
                {"kind": "struct", "name": "Window", "version": 1, "fields": [], "extends": "p::Range"},
            ],
        }), &crate::rules::NoLookup)
        .unwrap()
    }

    fn method(v: serde_json::Value) -> MethodDef {
        crate::ir::json::test_support::from_value(v, &crate::rules::NoLookup).unwrap()
    }

    fn range() -> TypeRef {
        TypeRef::Named {
            name: crate::name::QualifiedName::parse("p::Range").unwrap(),
        }
    }

    fn found(have: serde_json::Value, want: serde_json::Value) -> Vec<String> {
        check_method(&method(have), &method(want), &range(), &doc())
            .into_iter()
            .map(|m| m.difference.text(&RSyntax))
            .collect()
    }

    fn m(params: serde_json::Value) -> serde_json::Value {
        json!({"name": "f", "params": params})
    }

    #[test]
    fn a_type_equals_the_declared_one_without_its_constraints() {
        let by = |t: serde_json::Value| m(json!(["x", {"name": "by", "type": t}]));
        let double = json!({"kind": "double"});
        let bounded = json!({"kind": "double", "min": 0});
        assert!(found(by(double.clone()), by(bounded.clone())).is_empty());
        assert!(found(by(bounded.clone()), by(bounded.clone())).is_empty());
        assert_eq!(
            found(by(bounded), by(double.clone())),
            ["its parameter `by` is double [0, Inf), and in the declaration double"]
        );
        let option = json!({"kind": "option", "inner": {"kind": "double", "max": 1}});
        let bare_option = json!({"kind": "option", "inner": {"kind": "double"}});
        assert!(found(by(bare_option), by(option)).is_empty());
        let vec = json!({"kind": "vec", "element": {"kind": "integer", "min": 1}, "min_length": 1});
        let bare_vec = json!({"kind": "vec", "element": {"kind": "integer"}});
        assert!(found(by(bare_vec), by(vec)).is_empty());
        assert_eq!(
            found(by(json!({"kind": "integer"})), by(double)),
            ["its parameter `by` is integer, and in the declaration double"]
        );
    }

    #[test]
    fn a_parameter_without_a_type_in_either_is_one_in_both() {
        let typed = |t: serde_json::Value| m(json!(["x", {"name": "by", "type": t}]));
        let double = json!({"kind": "double"});
        assert_eq!(
            found(typed(double.clone()), m(json!(["x", "by"]))),
            ["its parameter `by` is double, and in the declaration without a type"]
        );
        assert_eq!(
            found(m(json!(["x", "by"])), typed(double)),
            ["its parameter `by` is without a type, and in the declaration double"]
        );
        // Compiled code receives a value of these types as the host's.
        for t in [
            json!({"kind": "date"}),
            json!({"kind": "matrix", "element": {"kind": "double"}}),
            json!({"kind": "vec", "element": {"kind": "character"}}),
            json!({"kind": "named", "name": "p::Range"}),
            json!({"kind": "subtype", "of": "p::Range"}),
            json!({"kind": "option", "inner": {"kind": "named", "name": "p::Range"}}),
        ] {
            assert!(found(m(json!(["x", "by"])), typed(t)).is_empty());
        }
    }

    #[test]
    fn the_parameters_have_the_declared_names_and_dispatch() {
        assert!(
            found(
                m(json!(["", "by", "..."])),
                m(json!(["object", "by", "..."]))
            )
            .is_empty()
        );
        assert_eq!(
            found(m(json!(["", "to"])), m(json!(["x", "by"]))),
            ["it takes the parameters (x, to), and the declaration (x, by)"]
        );
        assert_eq!(
            found(m(json!(["y", "by"])), m(json!(["x", "by"]))),
            ["it takes the parameters (y, by), and the declaration (x, by)"]
        );
        let pair = |y: bool| {
            m(
                json!([{"name": "x", "dispatch": true}, if y { json!({"name": "y", "dispatch": true}) } else { json!("y") }]),
            )
        };
        assert!(found(pair(true), pair(true)).is_empty());
        assert_eq!(
            found(pair(true), pair(false)),
            ["it dispatches on `y`, and the declaration does not"]
        );
        assert_eq!(
            found(pair(false), pair(true)),
            ["the declaration dispatches on `y`, and it does not"]
        );
    }

    #[test]
    fn a_stated_default_is_the_declared_one() {
        let by = |d: serde_json::Value| {
            m(json!(["x", {"name": "by", "type": {"kind": "double"}, "default": d}]))
        };
        let none = || m(json!(["x", {"name": "by", "type": {"kind": "double"}}]));
        assert!(found(none(), by(json!(1))).is_empty());
        assert!(found(by(json!(1.0)), by(json!(1))).is_empty());
        assert_eq!(
            found(by(json!(2)), by(json!(1))),
            ["the default of its parameter `by` is 2, and the declaration's is another"]
        );
        // The default is written in the host's syntax.
        let stated = |ty: FieldType, stated: Literal| SignatureMismatch::Default {
            name: "by".into(),
            stated,
            ty: Some(ty),
        };
        let clause = |x: &str| {
            format!("the default of its parameter `by` is {x}, and the declaration's is another")
        };
        let yes = stated(FieldType::Logical, Literal::Logical(true));
        assert_eq!(yes.text(&RSyntax), clause("TRUE"));
        assert_eq!(yes.text(&Neutral), clause("true"));
        let absent = stated(
            FieldType::Option {
                inner: Box::new(FieldType::Logical),
            },
            Literal::Null,
        );
        assert_eq!(absent.text(&RSyntax), clause("NULL"));
        assert_eq!(found(by(json!(1)), none()).len(), 1);
    }

    #[test]
    fn a_result_fits_the_declared_return_type() {
        let r = |t: serde_json::Value| json!({"name": "f", "params": ["x"], "return_type": t});
        let named = |n: &str| json!({"kind": "named", "name": n});
        let subtype = json!({"kind": "subtype", "of": "p::Range"});
        let none = || m(json!(["x"]));
        assert!(found(r(json!({"kind": "double"})), none()).is_empty());
        assert!(found(none(), r(json!({"kind": "double"}))).is_empty());
        assert!(
            found(
                r(json!({"kind": "double"})),
                r(json!({"kind": "double", "min": 0}))
            )
            .is_empty()
        );
        assert!(found(r(named("p::Window")), r(subtype.clone())).is_empty());
        assert_eq!(
            found(r(json!({"kind": "double"})), r(subtype.clone())),
            ["it returns double, and the declaration subtype of `p::Range`"]
        );
        assert!(found(r(named("p::Range")), r(json!("Self"))).is_empty());
        assert_eq!(
            found(r(named("p::Window")), r(json!("Self"))),
            [
                "it returns `p::Window`, and the declaration the type of its first argument, p::Range"
            ]
        );
        let replace = json!({"name": "f<-", "params": ["x", "value"]});
        let have =
            json!({"name": "with_f", "params": ["", "value"], "return_type": named("p::Window")});
        assert_eq!(found(have, replace).len(), 1);
        let own = |h: serde_json::Value, w: serde_json::Value| {
            own_return_type(&method(h), &method(w), &doc())
        };
        assert!(matches!(
            own(r(named("p::Window")), r(subtype.clone())),
            Some(FieldType::Named { .. })
        ));
        assert_eq!(own(r(subtype.clone()), r(subtype)), None);
        assert_eq!(
            own(
                r(json!({"kind": "double"})),
                r(json!({"kind": "double", "min": 0}))
            ),
            None
        );
    }

    #[test]
    fn an_accessor_gives_a_required_field() {
        let t: TraitDef = crate::ir::json::test_support::from_value(json!({
            "name": "T",
            "methods": [{"name": "f", "params": ["x"]}],
            "required_fields": [{"name": "label", "type": {"kind": "character", "pattern": "a"}}],
        }), &crate::rules::NoLookup)
        .unwrap();
        let field = |n: &str, k: &str| -> RequiredField {
            crate::ir::json::test_support::from_value(
                json!({"name": n, "type": {"kind": k}}),
                &crate::rules::NoLookup,
            )
            .unwrap()
        };
        assert!(check_fields(&[field("label", "character")], &t).is_empty());
        let wrong = check_fields(&[field("label", "double"), field("name", "character")], &t);
        assert_eq!(wrong.len(), 2);
        assert_eq!(
            wrong[0].difference.text(&RSyntax),
            "its accessor gives double, and the declaration requires character matching `a`"
        );
        assert_eq!(
            wrong[1].difference.text(&RSyntax),
            "the declaration requires no field of this name"
        );
        let mut tagged = t.clone();
        tagged.tag = Some(crate::name::Name::new("kind").unwrap());
        assert!(check_members(&t, &tagged).is_empty());
        assert!(check_members(&tagged, &tagged).is_empty());
        assert_eq!(
            check_members(&tagged, &t)
                .iter()
                .map(|m| m.difference.text(&RSyntax))
                .collect::<Vec<_>>(),
            ["its tag member is `kind`, and the declaration has none"]
        );
        assert_eq!(
            check_members(&tagged, &{
                let mut other = t.clone();
                other.tag = Some(crate::name::Name::new("type").unwrap());
                other
            })[0]
                .difference
                .text(&RSyntax),
            "its tag member is `kind`, and in the declaration `type`"
        );
    }

    #[test]
    fn the_hash_of_a_trait_excludes_descriptions() {
        let t =
            |d: &str, min: i32| -> TraitDef {
                crate::ir::json::test_support::from_value(json!({
                "name": "T", "description": d,
                "methods": [{"name": "f", "description": d, "params": ["x",
                    {"name": "by", "type": {"kind": "double", "min": min}, "description": d}]}],
            }), &crate::rules::NoLookup)
            .unwrap()
            };
        assert_eq!(
            crate::identity::trait_hash(&t("a", 0)),
            crate::identity::trait_hash(&t("b", 0))
        );
        assert_ne!(
            crate::identity::trait_hash(&t("a", 0)),
            crate::identity::trait_hash(&t("a", 1))
        );
        let described: TraitDef = crate::ir::json::test_support::from_value(json!({
            "name": "T", "methods": [{"name": "f", "params": ["x", {"name": "y", "description": "d"}]}],
        }), &crate::rules::NoLookup)
        .unwrap();
        let plain: TraitDef = crate::ir::json::test_support::from_value(
            json!({
                "name": "T", "methods": [{"name": "f", "params": ["x", "y"]}],
            }),
            &crate::rules::NoLookup,
        )
        .unwrap();
        assert_eq!(
            crate::identity::trait_hash(&described),
            crate::identity::trait_hash(&plain)
        );
    }

    fn function(v: serde_json::Value) -> FunctionDef {
        crate::ir::json::test_support::from_value(v, &crate::rules::NoLookup).unwrap()
    }

    fn function_found(have: serde_json::Value, want: serde_json::Value) -> Vec<String> {
        check_function(&function(have), &function(want), &doc())
            .iter()
            .map(|d| d.text(&RSyntax))
            .collect()
    }

    #[test]
    fn a_function_body_has_the_declared_parameters_and_result() {
        let doubles = json!({"kind": "vec", "element": {"kind": "double"}});
        let bounded = json!({"kind": "vec", "element": {"kind": "double", "min": 0}});
        let have = json!({
            "name": "level",
            "params": [{"name": "x", "type": doubles}, {"name": "lo", "type": {"kind": "double"}}],
            "return_type": doubles,
        });
        // A declared constraint, a rule, and a description are the declaration's.
        let want = json!({
            "name": "level",
            "description": "A level.",
            "params": [
                {"name": "x", "type": bounded, "description": "Inflows."},
                {"name": "lo", "type": {"kind": "double"}},
            ],
            "return_type": bounded,
            "rules": [{"invariant": {">=": [{"val": ["lo"]}, 0]}}],
        });
        assert!(function_found(have.clone(), want).is_empty());
        let renamed = json!({
            "name": "level",
            "params": [{"name": "x", "type": doubles}, {"name": "low", "type": {"kind": "double"}}],
        });
        assert_eq!(
            function_found(have.clone(), renamed),
            ["it takes the parameters (x, lo), and the declaration (x, low)"]
        );
        let integers = json!({
            "name": "level",
            "params": [
                {"name": "x", "type": {"kind": "vec", "element": {"kind": "integer"}}},
                {"name": "lo", "type": {"kind": "double"}},
            ],
            "return_type": {"kind": "integer"},
        });
        assert_eq!(
            function_found(have, integers),
            [
                "its parameter `x` is vector of double, and in the declaration vector of integer",
                "it returns vector of double, and the declaration integer",
            ]
        );
    }

    #[test]
    fn a_function_body_takes_a_decided_parameter_as_an_option() {
        let want = json!({
            "name": "f",
            "params": [{
                "name": "k",
                "type": {"kind": "integer", "min": 1},
                "decided_default": true,
                "description": "The count.",
            }],
        });
        let option = json!({
            "name": "f",
            "params": [{"name": "k", "type": {"kind": "option", "inner": {"kind": "integer"}}}],
        });
        assert!(function_found(option, want.clone()).is_empty());
        let plain = json!({"name": "f", "params": [{"name": "k", "type": {"kind": "integer"}}]});
        assert_eq!(
            function_found(plain, want),
            [
                "its parameter `k` is integer, and in the declaration integer or NA, whose value the function decides where a call omits it"
            ]
        );
    }

    #[test]
    fn a_function_body_receives_an_r_value_for_a_type_without_a_rust_form() {
        let have = json!({"name": "f", "params": ["data", "..."]});
        let want = json!({
            "name": "f",
            "params": [{"name": "data", "type": {"kind": "date"}}, "..."],
        });
        assert!(function_found(have, want).is_empty());
        let have = json!({"name": "f", "params": ["x"]});
        let want = json!({"name": "f", "params": [{"name": "x", "type": {"kind": "double"}}]});
        assert_eq!(
            function_found(have, want),
            ["its parameter `x` is without a type, and in the declaration double"]
        );
    }
}

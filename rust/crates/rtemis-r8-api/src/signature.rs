//! The signatures of the methods of `#[r8::methods]` and of the functions of
//! `#[r8::function]`: the R8 types of their parameters and results, which
//! registration checks against the declaration of the trait or the function,
//! and [`TraitDecl`], the declaration of a trait in Rust.
//! spec: R8/class-system#signatures-of-impls-in-rust

use rtemis_r8::derive::{Constraints, FieldValue, constrain};
use rtemis_r8::ir::{
    FieldType, FunctionDef, Literal, MethodDef, Param, ParamDef, RequiredField, ReturnType,
    SelfMarker, TraitDef,
};
use rtemis_r8::name::{MethodName, Name};
use rtemis_r8::rules::DocumentSet;

/// The R8 type of a Rust parameter type.
#[derive(Debug, Clone, PartialEq)]
pub enum ParamType {
    /// A field type, which R8 checks at a call.
    Typed(FieldType),
    /// A value of R, of any type.
    Untyped,
    /// `...`.
    Dots,
}

impl ParamType {
    /// `option()` of a type.
    pub(crate) fn optional(self) -> Self {
        match self {
            ParamType::Typed(t) => ParamType::Typed(FieldType::Option { inner: Box::new(t) }),
            other => other,
        }
    }
}

/// What the attributes of a parameter state beside its Rust type: its
/// constraints, its default as a literal of its owned type
/// (`rtemis_r8::derive::param_default`), and its description.
#[doc(hidden)]
#[derive(Default)]
pub struct ParamAttrs {
    pub constraints: Constraints,
    pub default: Option<Box<Literal>>,
    pub description: &'static str,
}

/// A parameter's default is an expression of the parameter's owned type
/// (`FromR::Default`, `Borrowed::Default`), which rustc checks: a value of
/// another type, `None` on a parameter that is no `Option`, and a default on
/// a parameter that takes none (`Sexp`, `Dots`) are compile errors.
///
/// ```compile_fail,E0308
/// use rtemis_r8_api as r8;
/// #[r8::methods(trait = "demo::shifted")]
/// pub trait Shifted {
///     fn shifted(&self, #[r8(default = 1)] by: f64) -> Self;
/// }
/// ```
///
/// ```compile_fail,E0308
/// use rtemis_r8_api as r8;
/// #[r8::methods(trait = "demo::shifted")]
/// pub trait Shifted {
///     fn shifted(&self, #[r8(default = None)] by: f64) -> Self;
/// }
/// ```
///
/// ```compile_fail,E0308
/// use rtemis_r8_api as r8;
/// #[r8::methods(trait = "demo::shifted")]
/// pub trait Shifted {
///     fn shifted(&self, #[r8(default = 1.0)] by: r8::Sexp) -> Self;
/// }
/// ```
#[cfg(doctest)]
struct RefusedDefaults;

/// A parameter of a method or a function.
///
/// # Panics
///
/// When a constraint does not apply to the parameter's type, or a parameter
/// without a type has a constraint or a default.
#[doc(hidden)]
pub fn param(name: &str, ty: ParamType, attrs: ParamAttrs) -> ParamDef {
    let (name, ty) = match ty {
        ParamType::Dots => ("...", None),
        ParamType::Untyped => (name, None),
        ParamType::Typed(t) => (
            name,
            Some(
                constrain(t, attrs.constraints, false)
                    .unwrap_or_else(|e| panic!("parameter `{name}`: {e}")),
            ),
        ),
    };
    if ty.is_none() && (attrs.default.is_some() || attrs.constraints != Constraints::default()) {
        panic!("parameter `{name}`: a parameter without a type has no constraints and no default");
    }
    Param {
        name: name.to_string(),
        dispatch: false,
        ty,
        default: attrs.default,
        host_default: None,
        decided_default: false,
        compute: None,
        description: attrs.description.into(),
        columns_of: None,
    }
    .into()
}

/// A parameter that the method dispatches on; `marked` in a method that
/// dispatches on several.
#[doc(hidden)]
pub fn dispatch_param(name: &str, marked: bool, description: &str) -> ParamDef {
    Param {
        name: name.to_string(),
        dispatch: marked,
        ty: None,
        default: None,
        host_default: None,
        decided_default: false,
        compute: None,
        description: description.into(),
        columns_of: None,
    }
    .into()
}

/// The result of a method, of a type that R8 knows, or of any.
#[doc(hidden)]
pub fn returns(ty: Option<FieldType>) -> Option<ReturnType> {
    ty.map(|t| ReturnType::Type(Box::new(t)))
}

/// The result of a method that returns the type of its first argument.
#[doc(hidden)]
pub fn returns_self() -> Option<ReturnType> {
    Some(ReturnType::SelfType(SelfMarker::SelfType))
}

/// A method.
///
/// # Panics
///
/// When `name` is not a method name, which the macro checks.
#[doc(hidden)]
pub fn method(
    name: &str,
    description: &str,
    params: Vec<ParamDef>,
    return_type: Option<ReturnType>,
) -> MethodDef {
    MethodDef {
        name: MethodName::new(name).expect("the macro checks the name"),
        description: description.to_string(),
        params,
        positional: None,
        return_type,
        stochastic: false,
        has_default_impl: false,
        rules: Vec::new(),
        ensures: Vec::new(),
    }
}

/// A function, as the signature of its compiled body states it.
///
/// # Panics
///
/// When `name` is not an R8 name, which the macro checks.
#[doc(hidden)]
pub fn function(
    name: &str,
    description: &str,
    params: Vec<ParamDef>,
    return_type: Option<ReturnType>,
) -> FunctionDef {
    FunctionDef {
        name: Name::new(name).expect("the macro checks the name"),
        description: description.to_string(),
        version: 1,
        params,
        positional: None,
        return_type,
        rules: Vec::new(),
        ensures: Vec::new(),
        typed: Default::default(),
        stochastic: false,
        on: None,
    }
}

/// The field that an accessor marked `#[r8(field)]` gives.
#[doc(hidden)]
pub fn required_field<T: FieldValue>(name: &str, description: &str) -> RequiredField {
    RequiredField {
        name: Name::new(name).expect("the macro checks the name"),
        ty: T::field_type(),
        description: description.into(),
    }
}

/// A trait.
#[doc(hidden)]
pub fn trait_def(
    name: &str,
    description: &str,
    tag: Option<&str>,
    generic: bool,
    methods: Vec<MethodDef>,
    required_fields: Vec<RequiredField>,
) -> TraitDef {
    TraitDef {
        name: Name::new(name).expect("the macro checks the name"),
        description: description.to_string(),
        methods,
        required_fields,
        supertraits: Vec::new(),
        tag: tag.map(|t| Name::new(t).expect("the macro checks the tag")),
        generic,
        extra_type_params: 0,
    }
}

/// The declaration of a trait of `#[r8::methods]`, a constant with the
/// trait's name and path, which `traits` of `r8::exports!` lists when Rust
/// declares the trait.
pub struct TraitDecl {
    /// The qualified trait name.
    #[doc(hidden)]
    pub name: &'static str,
    /// Why the trait is not declared in Rust; `None` when it may be.
    #[doc(hidden)]
    pub unsupported: Option<&'static str>,
    /// The declaration.
    #[doc(hidden)]
    pub def: fn() -> TraitDef,
    /// Adds the declarations of the types that the trait names.
    #[doc(hidden)]
    pub register: fn(&mut DocumentSet),
}

impl TraitDecl {
    /// Whether the trait is of the namespace `ns`.
    #[doc(hidden)]
    pub const fn is_of(&self, ns: &str) -> bool {
        let (name, ns) = (self.name.as_bytes(), ns.as_bytes());
        if name.len() < ns.len() + 2 || name[ns.len()] != b':' || name[ns.len() + 1] != b':' {
            return false;
        }
        let mut i = 0;
        while i < ns.len() {
            if name[i] != ns[i] {
                return false;
            }
            i += 1;
        }
        true
    }
}

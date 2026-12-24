//! The dispatched positions that the types of an impl name, and the classes of
//! other class systems among them.
//! spec: R8/class-system#host-classes

use super::refusal::{ArgumentRefusal, refused};
use crate::diagnostic::messages::CodeToWrite;
use crate::diagnostic::messages::declaration::{
    DispatchedPositionConstrained, DispatchedPositionInvalid, DispatchedPositionNull, HostClassAny,
    HostClassClassInvalid, HostClassImplicitPackage, HostClassImplicitSystem, HostClassNotImplicit,
    HostClassPackageInvalid, HostClassQualified, HostClassR8Value, HostClassS4OldClass,
    HostClassS4PackageMissing, HostClassS7Invalid, ImplTypesCount, ImplWithoutType,
    PositionClassEmpty,
};
use crate::diagnostic::messages::dispatch::{
    DispatchedPositionFieldType, DispatchedPositionScalar, ImplArgumentNotDispatched,
    ImplArgumentTwice,
};
use crate::diagnostic::{Object, Received, call};
use crate::ir::check::DeclError;
use crate::ir::dispatch::{IMPLICIT_CLASSES, NoPosition, base_position, field_type_class};
use crate::ir::{BaseShape, ClassSystem, FieldType, TypeRef};
use crate::name::QualifiedName;

/// A class of another class system of R, as `host_class()` takes it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct HostClassSpec {
    /// The class; `None` for an argument that is not one string.
    pub class: Option<String>,
    /// The package that defines it, `""` for none; `None` for an argument that
    /// is not one string.
    pub package: Option<String>,
    /// The class system, where the call states one.
    pub system: Option<ClassSystem>,
}

/// An object that names a dispatched position, by what kind of object it is.
#[derive(Debug, Clone, PartialEq)]
pub enum PositionSpec {
    /// The host's null.
    Null,
    /// An R8 type, by its qualified name.
    Type(QualifiedName),
    /// A field type, `host_class()` included, whose class
    /// [`checked_host_class()`] accepted.
    FieldType(FieldType),
    /// A matrix or an array that states no element type and no extent,
    /// `type_matrix()` in R, which is no field type.
    Shape(BaseShape),
    /// A string, which names a class as `host_class()` of it does.
    Text(String),
    /// The class object of an S4 class.
    S4 {
        /// The class.
        class: String,
        /// The package that defines it.
        package: String,
        /// The class is an S3 class that `methods::setOldClass()` registered.
        old_class: bool,
    },
    /// An object that declares types in S7; `None` for one that is no class of
    /// `S7::new_class()`.
    S7(Option<S7Class>),
    /// Another object.
    Other,
}

/// The class object of an S7 class.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct S7Class {
    /// Its name.
    pub name: String,
    /// The package that defines it, `""` for none; `None` for an attribute
    /// that is not one string.
    pub package: Option<String>,
}

/// `class -> host_class() of it, or refusal`: the class that a call of
/// `host_class()` names, as a field type: an S3 class, or the implicit class of
/// one of [`IMPLICIT_CLASSES`], where the call states no system. An S4 class
/// states its package, an implicit class none, and an S7 class of a package is
/// written `pkg::Class`, as S7 writes it in an object's class vector.
/// spec: R8/class-system#host-classes
pub fn checked_host_class(spec: &HostClassSpec) -> Result<FieldType, DeclError> {
    let refuse = |m: ArgumentRefusal| refused("", m);
    let Some(class) = spec.class.clone().filter(|c| !c.is_empty()) else {
        return Err(refused("/class", HostClassClassInvalid {}));
    };
    let Some(package) = spec.package.as_deref() else {
        return Err(refused("/package", HostClassPackageInvalid {}));
    };
    if let Some((first, _)) = class.split_once("::") {
        let last = class.strip_suffix("::").unwrap_or(&class);
        let m = HostClassQualified {
            name: last.rsplit("::").next().unwrap_or_default().to_string(),
            package: first.to_string(),
            class_name: class,
        };
        return Err(refuse(m.into()));
    }
    if class == "ANY" {
        return Err(refuse(HostClassAny {}.into()));
    }
    if class == "r8_value" {
        return Err(refuse(HostClassR8Value {}.into()));
    }
    if spec.system == Some(ClassSystem::S4) && package.is_empty() {
        return Err(refuse(HostClassS4PackageMissing { x_class: class }.into()));
    }
    let implicit = IMPLICIT_CLASSES.contains(&&*class);
    let system = match spec.system {
        None if implicit => ClassSystem::Implicit,
        Some(ClassSystem::Implicit) if !implicit => {
            let m = HostClassNotImplicit {
                implicit: IMPLICIT_CLASSES.iter().map(ToString::to_string).collect(),
                class_name: class,
            };
            return Err(refuse(m.into()));
        }
        Some(s) if implicit && s != ClassSystem::Implicit => {
            return Err(refuse(HostClassImplicitSystem { x_class: class }.into()));
        }
        given => given.unwrap_or(ClassSystem::S3),
    };
    if implicit && !package.is_empty() {
        return Err(refuse(HostClassImplicitPackage { x_class: class }.into()));
    }
    let class = if system == ClassSystem::S7 && !package.is_empty() {
        format!("{package}::{class}")
    } else {
        class
    };
    Ok(super::host_class(&class, package, system))
}

/// `class object -> host_class() of it, or refusal`: the class that the object
/// of an S7 class names, or the refusal of another object that declares types
/// in S7, a union, a base class, or a class of `S7::new_S3_class()`.
/// spec: R8/class-system#host-classes
pub fn s7_host_class(class: Option<&S7Class>) -> Result<FieldType, DeclError> {
    let Some(class) = class else {
        return Err(refused("", HostClassS7Invalid {}));
    };
    checked_host_class(&HostClassSpec {
        class: Some(class.name.clone()),
        package: class.package.clone(),
        system: Some(ClassSystem::S7),
    })
}

/// `object -> dispatched position, or refusal`: the position that an object
/// names: an R8 type; the kind of an object by its field type
/// ([`base_position()`]), where a scalar type is refused with its `type_vec()`
/// form; or a class of another class system, where one whose objects a field
/// type states ([`crate::ir::dispatch::FIELD_TYPE_CLASSES`]) is refused with
/// that field type.
/// spec: R8/class-system#host-classes
pub fn position(spec: &PositionSpec) -> Result<TypeRef, DeclError> {
    let refuse = |m: ArgumentRefusal| refused("", m);
    let class = match spec {
        PositionSpec::Null => return Err(refuse(DispatchedPositionNull {}.into())),
        PositionSpec::Other => return Err(refuse(DispatchedPositionInvalid {}.into())),
        PositionSpec::Type(name) => return Ok(TypeRef::Named { name: name.clone() }),
        PositionSpec::Shape(shape) => {
            return Ok(TypeRef::Base {
                shape: *shape,
                element: None,
            });
        }
        PositionSpec::FieldType(ty @ FieldType::HostClass { .. }) => ty.clone(),
        PositionSpec::FieldType(ty) => {
            return base_position(ty).map_err(|e| match e {
                NoPosition::Scalar(vec) => {
                    let write = call::field_type(&vec).map(CodeToWrite::Call);
                    refuse(write.map_or_else(
                        || DispatchedPositionConstrained {}.into(),
                        |write| DispatchedPositionScalar { write }.into(),
                    ))
                }
                NoPosition::Other => refuse(DispatchedPositionConstrained {}.into()),
            });
        }
        PositionSpec::Text(class) if class.is_empty() => {
            let given = Received {
                text: Some(String::new()),
                ..Received::of(Object::Text)
            };
            return Err(refuse(PositionClassEmpty::default().into()).with_received(given));
        }
        PositionSpec::Text(class) => checked_host_class(&HostClassSpec {
            class: Some(class.clone()),
            package: Some(String::new()),
            system: None,
        })?,
        PositionSpec::S4 {
            class: class_name,
            old_class: true,
            ..
        } => {
            let class_name = class_name.clone();
            return Err(refuse(HostClassS4OldClass { class_name }.into()));
        }
        PositionSpec::S4 { class, package, .. } => checked_host_class(&HostClassSpec {
            class: Some(class.clone()),
            package: Some(package.clone()),
            system: Some(ClassSystem::S4),
        })?,
        PositionSpec::S7(class) => s7_host_class(class.as_ref())?,
    };
    let FieldType::HostClass {
        host,
        package,
        class,
        system,
    } = class
    else {
        return Err(refuse(DispatchedPositionInvalid {}.into()));
    };
    if package.is_empty() && field_type_class(&host, &class).is_some() {
        let class = class.into();
        return Err(refuse(DispatchedPositionFieldType { class }.into()));
    }
    Ok(TypeRef::HostClass {
        host: host.into(),
        package: package.into(),
        class: class.into(),
        system,
    })
}

/// `types, dispatched arguments, label -> one position per argument, or
/// refusal`: matches the types that an impl of the generic or trait `label`
/// names to its dispatched arguments `dispatch`, as R matches the arguments of
/// a call: by name, then those without a name in order. An argument without a
/// type is any. The names are checked before any position, and the positions of
/// the named types before the number of the others.
/// spec: R8/class-system#multiple-dispatch
pub fn positions(
    types: &[(Option<String>, PositionSpec)],
    dispatch: &[String],
    label: &str,
) -> Result<Vec<TypeRef>, DeclError> {
    let refuse = |m: ArgumentRefusal| refused("", m);
    let label = || label.to_string();
    let all = || dispatch.to_vec();
    if types.is_empty() {
        let (label, dispatch) = (label(), all());
        return Err(refuse(ImplWithoutType { label, dispatch }.into()));
    }
    let names: Vec<&String> = types.iter().filter_map(|(n, _)| n.as_ref()).collect();
    let mut bad: Vec<String> = Vec::new();
    for &n in names.iter().filter(|n| !dispatch.contains(n)) {
        if !bad.contains(n) {
            bad.push(n.clone());
        }
    }
    if !bad.is_empty() {
        let (label, dispatch) = (label(), all());
        return Err(refuse(
            ImplArgumentNotDispatched {
                label,
                dispatch,
                bad,
            }
            .into(),
        ));
    }
    if (1..names.len()).any(|i| names[..i].contains(&names[i])) {
        let (label, dispatch) = (label(), all());
        return Err(refuse(ImplArgumentTwice { label, dispatch }.into()));
    }
    let mut out = vec![TypeRef::Any; dispatch.len()];
    let of =
        |at: usize, e: DeclError| e.of_empty_class(|c| c.dispatched = Some(dispatch[at].clone()));
    for (n, spec) in types {
        if let Some(at) = n
            .as_ref()
            .and_then(|n| dispatch.iter().position(|d| d == n))
        {
            out[at] = position(spec).map_err(|e| of(at, e))?;
        }
    }
    let mut free = (0..dispatch.len()).filter(|&i| !names.contains(&&dispatch[i]));
    let unnamed = || types.iter().filter(|(n, _)| n.is_none());
    if unnamed().count() > free.clone().count() {
        let m = ImplTypesCount {
            label: label(),
            n_dispatch: dispatch.len() as i64,
            dispatch: all(),
            n_types: types.len() as i64,
        };
        return Err(refuse(m.into()));
    }
    for ((_, spec), at) in unnamed().zip(&mut free) {
        out[at] = position(spec).map_err(|e| of(at, e))?;
    }
    Ok(out)
}

#[cfg(test)]
mod tests {
    use super::super::{factor_open, matrix};
    use super::*;
    use crate::ir::{BaseElement, DoubleType};
    use crate::problem::RSyntax;

    fn code(e: &DeclError) -> String {
        e.code.to_string()
    }

    /// `host_class(class, package = , system = )`.
    fn given(class: &str, package: &str, system: Option<ClassSystem>) -> HostClassSpec {
        HostClassSpec {
            class: Some(class.into()),
            package: Some(package.into()),
            system,
        }
    }

    fn gbm() -> PositionSpec {
        PositionSpec::Type(QualifiedName::parse("demo::GBM").unwrap())
    }

    fn text(class: &str) -> PositionSpec {
        PositionSpec::Text(class.into())
    }

    fn names(all: &[&str]) -> Vec<String> {
        all.iter().map(ToString::to_string).collect()
    }

    #[test]
    fn a_class_without_a_system_is_an_s3_class_or_an_implicit_one() {
        use ClassSystem::{Implicit, S3, S4, S7};
        for (class, package, system, held, named) in [
            ("lm", "", None, S3, "lm"),
            ("lm", "stats", None, S3, "lm"),
            ("factor", "pkg", None, S3, "factor"),
            ("NULL", "", None, Implicit, "NULL"),
            ("call", "", Some(Implicit), Implicit, "call"),
            ("dgCMatrix", "Matrix", Some(S4), S4, "dgCMatrix"),
            ("Audio", "", Some(S7), S7, "Audio"),
            ("Audio", "pkg", Some(S7), S7, "pkg::Audio"),
        ] {
            let found = checked_host_class(&given(class, package, system));
            assert_eq!(found, Ok(super::super::host_class(named, package, held)));
        }
    }

    #[test]
    fn a_class_that_names_none_of_another_class_system_is_refused_under_its_code() {
        use ClassSystem::{Implicit, S3, S4, S7};
        let without = |class: Option<&str>, package: Option<&str>| HostClassSpec {
            class: class.map(Into::into),
            package: package.map(Into::into),
            system: None,
        };
        for (spec, expected) in [
            (without(None, None), "host_class_class_invalid"),
            (without(Some(""), Some("")), "host_class_class_invalid"),
            (without(Some("a::b"), None), "host_class_package_invalid"),
            (given("pkg::A", "", None), "host_class_qualified"),
            (given("ANY", "", Some(S4)), "host_class_any"),
            (given("r8_value", "", Some(S4)), "host_class_r8_value"),
            // The package of an S4 class is checked before an implicit name.
            (given("list", "", Some(S4)), "host_class_s4_package_missing"),
            (given("list", "p", Some(S4)), "host_class_implicit_system"),
            (given("matrix", "", Some(S3)), "host_class_implicit_system"),
            (given("list", "p", Some(S7)), "host_class_implicit_system"),
            (given("lm", "", Some(Implicit)), "host_class_not_implicit"),
            (
                given("matrix", "Matrix", None),
                "host_class_implicit_package",
            ),
        ] {
            let e = checked_host_class(&spec).unwrap_err();
            assert_eq!(code(&e), expected, "{spec:?}");
        }
    }

    #[test]
    fn a_qualified_class_names_the_call_of_its_parts() {
        for (class, call) in [
            (
                "pkg::A",
                "host_class(\"A\", package = \"pkg\", system = \"s7\")",
            ),
            (
                "a::b::C",
                "host_class(\"C\", package = \"a\", system = \"s7\")",
            ),
            (
                "pkg::",
                "host_class(\"pkg\", package = \"pkg\", system = \"s7\")",
            ),
        ] {
            let e = checked_host_class(&given(class, "", None)).unwrap_err();
            let message = e.message_in(&RSyntax);
            assert!(message.contains(call), "{message}");
        }
    }

    fn class(class: &str, package: &str, system: ClassSystem) -> TypeRef {
        TypeRef::HostClass {
            host: "r".into(),
            package: package.into(),
            class: class.into(),
            system,
        }
    }

    fn number() -> FieldType {
        FieldType::Double(DoubleType::default())
    }

    fn vec_of(element: FieldType) -> PositionSpec {
        PositionSpec::FieldType(super::super::vec(element, None, None, false).unwrap())
    }

    fn s4(old_class: bool) -> PositionSpec {
        PositionSpec::S4 {
            class: "dgCMatrix".into(),
            package: "Matrix".into(),
            old_class,
        }
    }

    fn s7(name: &str) -> PositionSpec {
        PositionSpec::S7(Some(S7Class {
            name: name.into(),
            package: Some("pkg".into()),
        }))
    }

    #[test]
    fn an_object_names_the_position_of_its_kind() {
        use ClassSystem::{Implicit, S3, S4, S7};
        let base = |shape, element| TypeRef::Base { shape, element };
        let double = Some(BaseElement::Double);
        let audio = || class("pkg::Audio", "pkg", S7);
        let held = super::super::host_class("pkg::Audio", "pkg", S7);
        let of_matrix = matrix(number(), None, None).unwrap();
        for (spec, found) in [
            (
                gbm(),
                TypeRef::Named {
                    name: QualifiedName::parse("demo::GBM").unwrap(),
                },
            ),
            (vec_of(number()), base(BaseShape::Vector, double)),
            (vec_of(factor_open(false, false)), class("factor", "", S3)),
            (
                PositionSpec::FieldType(of_matrix),
                base(BaseShape::Matrix, double),
            ),
            (
                PositionSpec::Shape(BaseShape::Matrix),
                base(BaseShape::Matrix, None),
            ),
            (text("lm"), class("lm", "", S3)),
            (text("NULL"), class("NULL", "", Implicit)),
            (s4(false), class("dgCMatrix", "Matrix", S4)),
            (s7("Audio"), audio()),
            (PositionSpec::FieldType(held), audio()),
            // A class of a package shares no name with a class of R's own.
            (
                PositionSpec::FieldType(super::super::host_class("factor", "pkg", S3)),
                class("factor", "pkg", S3),
            ),
        ] {
            assert_eq!(position(&spec), Ok(found), "{spec:?}");
        }
    }

    #[test]
    fn an_object_that_names_no_position_is_refused_under_its_code() {
        for (spec, expected) in [
            (PositionSpec::Null, "dispatched_position_null"),
            (PositionSpec::Other, "dispatched_position_invalid"),
            (
                PositionSpec::FieldType(number()),
                "dispatched_position_scalar",
            ),
            (
                vec_of(factor_open(true, false)),
                "dispatched_position_constrained",
            ),
            (text("numeric"), "dispatched_position_field_type"),
            (text("Date"), "dispatched_position_field_type"),
            (text("pkg::A"), "host_class_qualified"),
            (text(""), "host_class_class_invalid"),
            (s4(true), "host_class_s4_old_class"),
            (PositionSpec::S7(None), "host_class_s7_invalid"),
            (s7("list"), "host_class_implicit_system"),
        ] {
            let e = position(&spec).unwrap_err();
            assert_eq!(code(&e), expected, "{spec:?}");
        }
        let e = position(&PositionSpec::FieldType(number())).unwrap_err();
        let message = e.message_in(&RSyntax);
        assert!(
            message.contains("write type_vec(type_double())"),
            "{message}"
        );
    }

    #[test]
    fn types_match_the_dispatched_arguments_by_name_then_in_order() {
        let dispatch = names(&["x", "y", "z"]);
        let lm = || class("lm", "", ClassSystem::S3);
        let glm = || class("glm", "", ClassSystem::S3);
        for (types, found) in [
            (vec![(None, text("lm"))], [lm(), TypeRef::Any, TypeRef::Any]),
            (
                vec![(Some("y".into()), text("lm"))],
                [TypeRef::Any, lm(), TypeRef::Any],
            ),
            (
                vec![(None, text("glm")), (Some("x".into()), text("lm"))],
                [lm(), glm(), TypeRef::Any],
            ),
        ] {
            assert_eq!(positions(&types, &dispatch, "f"), Ok(found.to_vec()));
        }
    }

    #[test]
    fn types_that_fit_no_dispatched_argument_are_refused_in_the_order_of_the_checks() {
        let by_name = |n: &str, p: PositionSpec| (Some(n.to_string()), p);
        let bad = || PositionSpec::Null;
        for (types, expected) in [
            (vec![], "impl_without_type"),
            (
                vec![by_name("z", bad()), by_name("z", bad())],
                "impl_argument_not_dispatched",
            ),
            (
                vec![by_name("x", bad()), by_name("x", bad())],
                "impl_argument_twice",
            ),
            // The position of a named type comes before the number of the types,
            // and that number before the position of a type without a name.
            (
                vec![by_name("x", bad()), (None, gbm()), (None, gbm())],
                "dispatched_position_null",
            ),
            (
                vec![(None, bad()), (None, gbm()), (None, gbm())],
                "impl_types_count",
            ),
            (vec![(None, bad())], "dispatched_position_null"),
        ] {
            let e = positions(&types, &names(&["x", "y"]), "f").unwrap_err();
            assert_eq!(code(&e), expected);
        }
        let types = [
            by_name("b", gbm()),
            by_name("a", gbm()),
            by_name("b", gbm()),
        ];
        let e = positions(&types, &names(&["x"]), "f").unwrap_err();
        let message = e.message_in(&RSyntax);
        assert!(message.contains("`b`, `a` is not one of them"), "{message}");
    }
}

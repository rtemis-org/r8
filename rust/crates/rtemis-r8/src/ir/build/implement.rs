//! What a call of `implement()` declares: a conversion, the impl of a trait's
//! method, or a method of another package's S3 generic.
//! spec: R8/class-system#generics-and-methods-in-r

use super::function::NamespaceSpec;
use super::generic::{GenericIdentity, GenericTarget, generic_target};
use super::method::{ImplFunction, check_formals};
use super::refusal::{ArgumentRefusal, refused};
use crate::diagnostic::messages::declaration::{
    ConverterSourceCount, DispatchedPositionNull, ImplementTypeInvalid, MethodOtherSystem,
    MethodReturnType, S3MethodOrphan, S3MethodTypes, TableMethodReserved,
};
use crate::ir::TypeDef;
use crate::ir::check::DeclError;
use crate::name::QualifiedName;
use crate::rules::TypeLookup;

/// The object that a call of `implement()` gives as the generic.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ImplementGeneric {
    /// The converter of a type, `r8converter()` in R, whose method is a
    /// conversion from the type given.
    Converter,
    /// A generic, or another object.
    Generic(GenericIdentity),
}

/// A type that a call of `implement()` gives, by what kind of object it is.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum GivenPosition {
    /// The host's null.
    Null,
    /// An R8 type, by its qualified name.
    Type(QualifiedName),
    /// A field type, or a class of another class system.
    Class,
    /// Another object.
    Other,
}

/// The call that declares a method for a type:
/// `implement(generic, Type) <- function(...)` in R.
#[derive(Debug, Clone, PartialEq)]
pub struct ImplementSpec {
    /// The generic.
    pub generic: ImplementGeneric,
    /// The types, each with the name of the argument that it stands for,
    /// `None` for one by position.
    pub types: Vec<(Option<String>, GivenPosition)>,
    /// The call gives a return type.
    pub returns: bool,
    /// The method.
    pub method: ImplFunction,
    /// The namespace of the declaration.
    pub namespace: NamespaceSpec,
}

/// What a call of `implement()` declares.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Implemented {
    /// A conversion from the one type given to the converter's.
    Conversion,
    /// The method of an impl of a trait for the types given.
    Impl {
        /// The trait.
        trait_name: QualifiedName,
        /// The trait's method.
        method: String,
    },
    /// The method of an S3 generic for an R8 type.
    S3Method {
        /// The name that the generic dispatches on.
        name: String,
        /// The package that owns the generic; `None` for one made outside a
        /// package.
        package: Option<String>,
        /// The type.
        type_name: QualifiedName,
    },
}

/// `(call, registry) -> what it declares, or refusal`: the namespace, which a
/// host checks before it evaluates the types ([`NamespaceSpec::check()`]), and
/// the generic, the types, and the return type of a call of `implement()`,
/// checked together: a return type belongs to a generic of R8, a conversion
/// has one source, and a method of another package's generic is of one R8
/// type, whose namespace the declaring code owns, and takes the generic's
/// formals; a table type takes no method of `[`, whose rows and columns R8's
/// own methods read by it. The impl of a trait checks its method and its types where it is
/// built, and the source and the function of a conversion are checked where it
/// is declared. The result claims no namespace: the host claims it for the
/// declaring package where it registers the method.
/// spec: R8/class-system#generics-and-methods-in-r
pub fn implement(spec: &ImplementSpec, lookup: &dyn TypeLookup) -> Result<Implemented, DeclError> {
    let refuse = |m: ArgumentRefusal| refused("", m);
    let namespace = spec.namespace.check()?;
    let converter = spec.generic == ImplementGeneric::Converter;
    let of_r8 = matches!(
        spec.generic,
        ImplementGeneric::Generic(GenericIdentity::Trait { .. })
    );
    if spec.returns && !of_r8 {
        return Err(refuse(MethodReturnType { converter }.into()));
    }
    let generic = match &spec.generic {
        ImplementGeneric::Generic(g) => g,
        ImplementGeneric::Converter if spec.types.len() != 1 => {
            return Err(refuse(ConverterSourceCount {}.into()));
        }
        ImplementGeneric::Converter => return Ok(Implemented::Conversion),
    };
    let single = match &spec.types[..] {
        [(None, GivenPosition::Null)] => return Err(refuse(DispatchedPositionNull {}.into())),
        [(None, GivenPosition::Other)] => {
            return Err(refused("/types/0", ImplementTypeInvalid {}));
        }
        [(None, p)] => Some(p),
        _ if generic == &GenericIdentity::NotFunction => None,
        _ if !of_r8 => return Err(refuse(S3MethodTypes {}.into())),
        _ => None,
    };
    let type_name = match single {
        Some(GivenPosition::Type(q)) => Some(q),
        _ => None,
    };
    let shown = type_name.map(ToString::to_string);
    let (name, package) = match generic_target(generic, shown.as_deref(), lookup)? {
        GenericTarget::Trait { trait_name, method } => {
            return Ok(Implemented::Impl { trait_name, method });
        }
        GenericTarget::S3 { name, package } => (name, package),
    };
    let Some(type_name) = type_name.cloned() else {
        let name = Some(name);
        return Err(refuse(MethodOtherSystem { package, name }.into()));
    };
    if namespace != type_name.namespace {
        let m = S3MethodOrphan {
            package: package.unwrap_or_default(),
            name,
            type_name: type_name.to_string(),
            namespace: namespace.to_string(),
        };
        return Err(refuse(m.into()));
    }
    check_table_method(&name, &type_name, lookup)?;
    let formals: Option<Vec<&str>> = match generic {
        GenericIdentity::R(f) => (f.formals.as_ref()).map(|n| n.iter().map(|n| &**n).collect()),
        _ => None,
    };
    check_formals(&spec.method, formals.as_deref(), &name).map_err(|m| refused("/method", m))?;
    Ok(Implemented::S3Method {
        name,
        package,
        type_name,
    })
}

/// `generic, type -> ()`: checks that a table type is given no method of `[`,
/// by which R8 reads the rows and the columns of every table; a struct and an
/// enum take one.
/// spec: R8/class-system#generics-and-methods-in-r
///
/// # Errors
///
/// `table_method_reserved` where `name` is `[` and `type_name` names a table
/// type of `lookup`.
pub fn check_table_method(
    name: &str,
    type_name: &QualifiedName,
    lookup: &dyn TypeLookup,
) -> Result<(), DeclError> {
    if name != "[" || !matches!(lookup.find(type_name), Some(TypeDef::Table(_))) {
        return Ok(());
    }
    let m = TableMethodReserved {
        name: name.to_owned(),
        type_name: type_name.to_string(),
    };
    Err(refused("", m))
}

#[cfg(test)]
mod tests {
    use super::super::generic::RFunctionKind;
    use super::super::trait_def::tests::{by, demo, existing, s3, s4};
    use super::*;
    use crate::problem::RSyntax;
    use crate::rules::{DocumentSet, NoLookup};

    /// `implement(fit, GBM) <- function(x, ...) x` in the package `demo`, whose
    /// type `GBM` is, on the S3 generic `stats::fit`.
    fn fit() -> ImplementSpec {
        let of = existing(s3(), Some(&["x", "..."])).unwrap();
        ImplementSpec {
            generic: ImplementGeneric::Generic(GenericIdentity::R(of.function)),
            types: vec![(None, gbm())],
            returns: false,
            method: by("x,...").unwrap(),
            namespace: demo(),
        }
    }

    fn gbm() -> GivenPosition {
        GivenPosition::Type(QualifiedName::parse("demo::GBM").unwrap())
    }

    /// The generic `demo::describe` of R8.
    fn describe() -> ImplementGeneric {
        ImplementGeneric::Generic(GenericIdentity::Trait {
            trait_name: "demo::describe".into(),
            method: "describe".into(),
        })
    }

    fn s4_generic() -> ImplementGeneric {
        let of = existing(s4(true), None).unwrap();
        ImplementGeneric::Generic(GenericIdentity::R(of.function))
    }

    type Case = (fn(&mut ImplementSpec), &'static str);

    /// Each call that is refused, in the order of the checks.
    const REFUSED: [Case; 14] = [
        (
            |s| s.namespace.owner = Some("other".into()),
            "namespace_owned",
        ),
        (|s| s.returns = true, "method_return_type"),
        (
            |s| {
                s.returns = true;
                s.generic = ImplementGeneric::Converter;
            },
            "method_return_type",
        ),
        (
            |s| {
                s.generic = ImplementGeneric::Converter;
                s.types.clear();
            },
            "converter_source_count",
        ),
        (
            |s| s.types = vec![(None, GivenPosition::Null)],
            "dispatched_position_null",
        ),
        (
            |s| s.types = vec![(None, GivenPosition::Other)],
            "implement_type_invalid",
        ),
        (
            |s| s.generic = ImplementGeneric::Generic(GenericIdentity::NotFunction),
            "implement_generic_invalid",
        ),
        (
            |s| s.types = vec![(Some("x".into()), gbm())],
            "s3_method_types",
        ),
        (|s| s.types.push((None, gbm())), "s3_method_types"),
        (|s| s.generic = describe(), "generic_trait_unregistered"),
        (|s| s.generic = s4_generic(), "implement_generic_s4"),
        (
            |s| s.types = vec![(None, GivenPosition::Class)],
            "method_other_system",
        ),
        (
            |s| s.namespace.name = Some("elsewhere".into()),
            "s3_method_orphan",
        ),
        (|s| s.method = by("object,...").unwrap(), "method_formals"),
    ];

    #[test]
    fn each_call_that_declares_no_method_is_refused_under_its_code() {
        for (change, code) in REFUSED {
            let mut s = fit();
            change(&mut s);
            let e = implement(&s, &NoLookup).unwrap_err();
            // The path of the argument that is refused alone.
            let path = match code {
                "implement_type_invalid" => "/types/0",
                "method_formals" => "/method",
                _ => "",
            };
            assert_eq!((e.code, &*e.path), (code, path));
            assert!(!e.message_in(&RSyntax).is_empty());
        }
        // Without a generic, whatever the types are.
        let mut s = fit();
        s.generic = ImplementGeneric::Generic(GenericIdentity::NotFunction);
        s.types.clear();
        let e = implement(&s, &NoLookup).unwrap_err();
        assert_eq!(e.code, "implement_generic_invalid");
    }

    #[test]
    fn the_first_refused_part_gives_the_refusal() {
        for (i, (first, code)) in REFUSED.iter().enumerate() {
            for (second, other) in &REFUSED[i + 1..] {
                // A generic of R8 takes a return type and several types.
                if *other == "generic_trait_unregistered"
                    && ["method_return_type", "s3_method_types"].contains(code)
                {
                    continue;
                }
                let mut s = fit();
                second(&mut s);
                first(&mut s);
                let e = implement(&s, &NoLookup).unwrap_err();
                assert_eq!(e.code, *code, "before {other}");
            }
        }
    }

    #[test]
    fn a_method_of_an_s3_generic_takes_its_formals() {
        let of = |s: &ImplementSpec| implement(s, &NoLookup).unwrap();
        let method = |package: Option<&str>| Implemented::S3Method {
            name: "fit".into(),
            package: package.map(str::to_string),
            type_name: QualifiedName::parse("demo::GBM").unwrap(),
        };
        let mut s = fit();
        assert_eq!(of(&s), method(Some("stats")));
        s.method = by("x,...,digits=2").unwrap();
        assert_eq!(of(&s), method(Some("stats")));
        // A primitive that states no formals, such as `[`, fits any.
        s.method = by("x,i").unwrap();
        let ImplementGeneric::Generic(GenericIdentity::R(f)) = &mut s.generic else {
            panic!("a function of R")
        };
        f.formals = None;
        assert_eq!(of(&s), method(Some("stats")));
        for (f, code) in [
            // The value dispatched on needs a formal.
            (Some(ImplFunction::Function(Vec::new())), "method_formals"),
            (Some(ImplFunction::Other), "method_not_function"),
            (by("x,i=arg(T)"), "method_param_typed"),
        ] {
            s.method = f.unwrap();
            assert_eq!(implement(&s, &NoLookup).unwrap_err().code, code);
        }
    }

    /// R8's `head()`, `split()`, and others read a table by `[`, so that a table
    /// type takes no other method of it; a struct does.
    #[test]
    fn a_table_type_takes_no_method_of_the_bracket() {
        let doc = r#"{"$ir": 1, "namespace": "demo", "types": [
            {"kind": "struct", "name": "Track", "version": 1,
             "fields": [{"name": "at", "type": {"kind": "double"}}]},
            {"kind": "table", "name": "GBM", "version": 1,
             "columns": [{"name": "id", "type": {"kind": "integer"}}]}]}"#;
        let docs = DocumentSet::from_json(&[doc], &NoLookup).unwrap();
        let mut s = fit();
        assert!(implement(&s, &docs).is_ok());
        let ImplementGeneric::Generic(GenericIdentity::R(f)) = &mut s.generic else {
            panic!("a function of R")
        };
        f.kind = RFunctionKind::S3 {
            name: "[".into(),
            package: Some("base".into()),
        };
        f.formals = None;
        let e = implement(&s, &docs).unwrap_err();
        assert_eq!(e.code, "table_method_reserved");
        let struct_type = QualifiedName::parse("demo::Track").unwrap();
        s.types = vec![(None, GivenPosition::Type(struct_type))];
        assert!(implement(&s, &docs).is_ok());
    }

    #[test]
    fn a_method_of_a_generic_of_r8_is_an_impl_of_its_trait() {
        let doc = r#"{"$ir": 1, "namespace": "demo", "traits": [{"name": "describe",
            "generic": true, "methods": [{"name": "describe", "params": ["x"]}]}]}"#;
        let docs = DocumentSet::from_json(&[doc], &NoLookup).unwrap();
        let mut s = fit();
        s.generic = describe();
        s.returns = true;
        // The impl checks its types and its method.
        s.namespace.name = Some("elsewhere".into());
        for types in [
            vec![(None, gbm())],
            vec![(None, GivenPosition::Class)],
            vec![(None, gbm()), (Some("y".into()), GivenPosition::Other)],
        ] {
            s.types = types;
            let impl_of = Implemented::Impl {
                trait_name: QualifiedName::parse("demo::describe").unwrap(),
                method: "describe".into(),
            };
            assert_eq!(implement(&s, &docs), Ok(impl_of));
        }
    }

    #[test]
    fn a_method_of_a_converter_is_a_conversion_from_one_source() {
        let mut s = fit();
        s.generic = ImplementGeneric::Converter;
        assert_eq!(implement(&s, &NoLookup), Ok(Implemented::Conversion));
    }
}

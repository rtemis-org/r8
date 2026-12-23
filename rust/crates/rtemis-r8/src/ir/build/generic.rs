//! The identity of a function given as a generic, as its host observes it, and
//! what the function that declares a method for one type does with it.
//! spec: R8/class-system#generics-and-methods-in-r

use super::refusal::refused;
use crate::diagnostic::messages::declaration::{
    GenericRefused, GenericTraitUnregistered, ImplementFollowsDim, ImplementGenericConvert,
    ImplementGenericInvalid, ImplementGenericRefused, ImplementGenericS4, ImplementNotGeneric,
};
use crate::ir::check::DeclError;
use crate::name::QualifiedName;
use crate::problem::r::KNOWN_FUNCTIONS;
use crate::rules::TypeLookup;

/// The identity of the object given as a generic.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum GenericIdentity {
    /// An object that is no function.
    NotFunction,
    /// A generic of R8, which a trait declares.
    Trait {
        /// The trait's qualified name, as the generic states it.
        trait_name: String,
        /// The trait's method.
        method: String,
    },
    /// Any other function of R.
    R(RFunction),
}

/// What R alone observes of a function that is no generic of R8.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct RFunction {
    /// What R8 makes of the function, where it is one that R8 knows
    /// ([`crate::problem::r::KNOWN_FUNCTIONS`]).
    pub known: Option<KnownAs>,
    /// How the function dispatches.
    pub kind: RFunctionKind,
    /// The names of the function's formals, those that `args()` gives for a
    /// primitive; `None` for a primitive without them, such as `[`.
    /// [`generic_target()`] decides without them.
    pub formals: Option<Vec<String>>,
}

/// How a function of R dispatches, as R states it from what R alone has: the
/// calls of `UseMethod()` in the function's body, its internal generics, and
/// the classes of 'methods'.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum RFunctionKind {
    /// An S3 generic: a function that calls `UseMethod()`, or an internal
    /// generic of R.
    S3 {
        /// The name that it dispatches on, whose methods are
        /// `<name>.<class>`.
        name: String,
        /// The package that owns it; `None` for one made outside a package.
        package: Option<String>,
    },
    /// An S4 generic.
    S4 {
        /// Its name.
        name: String,
        /// Its default method is an S3 generic, which reaches the S3
        /// methods. [`generic_target()`] refuses an S4 generic of either kind.
        reaches_s3: bool,
    },
    /// A function that does not dispatch.
    Plain,
}

/// What R8 makes of a function that it knows by its identity.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum KnownAs {
    /// The generic of a method of a standard trait.
    Method {
        /// The trait's qualified name.
        trait_name: &'static str,
        /// The trait's method.
        method: &'static str,
    },
    /// A generic whose methods R8 holds for itself.
    Refused(GenericRefused),
    /// `r8convert()` or `r8converter()`, whose methods are conversions.
    Convert,
    /// A function whose value follows the method of `dim()`.
    FollowsDim,
}

/// `method's name -> the trait that defines it`: whether R8 holds a method's
/// name for itself: the methods of its standard traits, and the functions
/// that read, write, and compare its values, which no trait defines.
/// `dim` is free: a method of that name maps base R's generic.
/// spec: R8/class-system#traits-equality-and-conformance-in-r
pub(super) fn reserved_method(name: &str) -> Option<Option<&'static str>> {
    let known = KNOWN_FUNCTIONS.iter().find(|k| k.name == name)?;
    match known.known_as {
        KnownAs::Method { method: "dim", .. } => None,
        KnownAs::Method { trait_name, .. } => Some(Some(trait_name)),
        KnownAs::Refused(
            GenericRefused::Read | GenericRefused::Write | GenericRefused::Equality,
        ) => Some(None),
        _ => None,
    }
}

/// What a method for a type is declared on.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum GenericTarget {
    /// A method of a trait: the declaration is an impl.
    Trait {
        /// The trait.
        trait_name: QualifiedName,
        /// The trait's method.
        method: String,
    },
    /// An S3 generic of another package: the declaration is an S3 method.
    S3 {
        /// The name that the generic dispatches on.
        name: String,
        /// The package that owns the generic; `None` for one made outside a
        /// package.
        package: Option<String>,
    },
}

/// `(generic, type's name, registry) -> target or refusal`: what `implement()`
/// declares a method on: the trait of a generic of R8 or of a function that a
/// standard trait maps, or another package's S3 generic. `type_name` is the
/// qualified name of the method's type, where the call names one type, which
/// the call of a suggestion writes. A function that R8 knows
/// ([`KnownAs`]) is read as such whatever way it dispatches.
/// spec: R8/class-system#generics-and-methods-in-r
pub fn generic_target(
    generic: &GenericIdentity,
    type_name: Option<&str>,
    lookup: &dyn TypeLookup,
) -> Result<GenericTarget, DeclError> {
    let type_name = type_name.map(str::to_string);
    let f = match generic {
        GenericIdentity::NotFunction => {
            return Err(refused("", ImplementGenericInvalid { type_name }));
        }
        GenericIdentity::Trait { trait_name, method } => {
            let held = QualifiedName::parse(trait_name)
                .ok()
                .filter(|q| lookup.trait_of(q).is_some());
            let Some(q) = held else {
                let trait_name = trait_name.clone();
                return Err(refused("", GenericTraitUnregistered { trait_name }));
            };
            return Ok(GenericTarget::Trait {
                trait_name: q,
                method: method.clone(),
            });
        }
        GenericIdentity::R(f) => f,
    };
    match (f.known, &f.kind) {
        (Some(KnownAs::Method { trait_name, method }), _) => Ok(GenericTarget::Trait {
            trait_name: QualifiedName::parse(trait_name).expect("the name of a standard trait"),
            method: method.to_string(),
        }),
        (Some(KnownAs::Refused(refused_as)), _) => Err(refused(
            "",
            ImplementGenericRefused {
                refused: refused_as,
                type_name,
            },
        )),
        (Some(KnownAs::Convert), _) => Err(refused("", ImplementGenericConvert { type_name })),
        (Some(KnownAs::FollowsDim), _) => Err(refused("", ImplementFollowsDim { type_name })),
        (None, RFunctionKind::S4 { name, .. }) => Err(refused(
            "",
            ImplementGenericS4 {
                generic: name.clone(),
            },
        )),
        (None, RFunctionKind::S3 { name, package }) => Ok(GenericTarget::S3 {
            name: name.clone(),
            package: package.clone(),
        }),
        (None, RFunctionKind::Plain) => Err(refused("", ImplementNotGeneric {})),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::diagnostic::messages::Message;
    use crate::problem::RSyntax;
    use crate::rules::{DocumentSet, NoLookup};

    fn plain(known: Option<KnownAs>) -> GenericIdentity {
        GenericIdentity::R(RFunction {
            known,
            kind: RFunctionKind::Plain,
            formals: Some(vec!["x".into()]),
        })
    }

    fn known(package: &str, name: &str) -> KnownAs {
        KNOWN_FUNCTIONS
            .iter()
            .find(|k| (k.package, k.name) == (package, name))
            .map(|k| k.known_as)
            .unwrap()
    }

    fn target(g: &GenericIdentity) -> Result<GenericTarget, DeclError> {
        generic_target(g, Some("demo::GBM"), &NoLookup)
    }

    /// The code and the text in R of the refusal of `g` for the type `GBM`.
    fn refusal(g: &GenericIdentity) -> (&'static str, String) {
        let e = target(g).unwrap_err();
        assert_eq!(e.path, "");
        (e.code, e.own_record(&RSyntax).unwrap().headline)
    }

    #[test]
    fn a_function_that_a_standard_trait_maps_gives_its_method() {
        let of = |package, name| match target(&plain(Some(known(package, name)))).unwrap() {
            GenericTarget::Trait { trait_name, method } => (trait_name.to_string(), method),
            t => panic!("{t:?}"),
        };
        for (package, name, trait_name) in [
            ("base", "format", "R8::Display"),
            ("R8", "format_line", "R8::Display"),
            ("utils", "str", "R8::Debug"),
            ("base", "dim", "R8::Shape"),
            ("base", "print", "R8::Print"),
        ] {
            assert_eq!(of(package, name), (trait_name.into(), name.into()));
        }
    }

    #[test]
    fn a_generic_of_r8_gives_its_trait_where_the_registry_holds_it() {
        let trait_name = QualifiedName::parse("demo::describe").unwrap();
        let g = GenericIdentity::Trait {
            trait_name: trait_name.to_string(),
            method: "describe".into(),
        };
        let (code, text) = refusal(&g);
        assert_eq!(code, "generic_trait_unregistered");
        assert!(text.contains("`demo::describe`"), "{text}");
        let docs = DocumentSet::from_json(
            &[
                r#"{"$ir": 1, "namespace": "demo", "traits": [{"name": "describe",
                "generic": true, "methods": [{"name": "describe", "params": ["x"]}]}]}"#,
            ],
            &NoLookup,
        )
        .unwrap();
        assert_eq!(
            generic_target(&g, None, &docs).unwrap(),
            GenericTarget::Trait {
                trait_name,
                method: "describe".into()
            }
        );
    }

    #[test]
    fn an_s3_generic_gives_the_name_that_it_dispatches_on_and_its_package() {
        let s3 = |package: Option<&str>| {
            target(&GenericIdentity::R(RFunction {
                known: None,
                kind: RFunctionKind::S3 {
                    name: "summary".into(),
                    package: package.map(str::to_string),
                },
                formals: Some(vec!["object".into(), "...".into()]),
            }))
            .unwrap()
        };
        for package in [Some("base"), None] {
            assert_eq!(
                s3(package),
                GenericTarget::S3 {
                    name: "summary".into(),
                    package: package.map(str::to_string)
                }
            );
        }
    }

    #[test]
    fn each_other_function_is_refused_under_its_code() {
        let s4 = |reaches_s3| {
            GenericIdentity::R(RFunction {
                known: None,
                kind: RFunctionKind::S4 {
                    name: "show".into(),
                    reaches_s3,
                },
                formals: None,
            })
        };
        for (g, code, part) in [
            (
                GenericIdentity::NotFunction,
                "implement_generic_invalid",
                "implement(describe, ",
            ),
            (s4(false), "implement_generic_s4", "`show`"),
            (s4(true), "implement_generic_s4", "`show`"),
            (
                plain(Some(known("R8", "r8convert"))),
                "implement_generic_convert",
                "implement(as_target, ",
            ),
            (
                plain(Some(known("base", "ncol"))),
                "implement_follows_dim",
                "implement(dim, ",
            ),
            (plain(None), "implement_not_generic", "generic("),
        ] {
            let (got, text) = refusal(&g);
            assert_eq!(got, code);
            assert!(text.contains(part), "{text}");
        }
    }

    #[test]
    fn a_function_that_r8_knows_is_read_before_the_way_it_dispatches() {
        for (package, name, refused) in [
            ("base", "$", GenericRefused::Read),
            ("base", "[[<-", GenericRefused::Write),
            ("base", "@<-", GenericRefused::Write),
            ("base", "==", GenericRefused::Equality),
            ("base", "<", GenericRefused::Order),
            ("base", "+", GenericRefused::Operator),
            ("methods", "Ops", GenericRefused::Operator),
        ] {
            let known = Some(known(package, name));
            assert_eq!(known, Some(KnownAs::Refused(refused)));
            // An operator is an internal S3 generic, and `Ops` an S4 one.
            for kind in [
                RFunctionKind::S3 {
                    name: name.into(),
                    package: Some("base".into()),
                },
                RFunctionKind::S4 {
                    name: name.into(),
                    reaches_s3: false,
                },
            ] {
                let g = GenericIdentity::R(RFunction {
                    known,
                    kind,
                    formals: None,
                });
                let code = ImplementGenericRefused {
                    refused,
                    type_name: None,
                }
                .key();
                assert_eq!(refusal(&g).0, code);
            }
        }
    }

    #[test]
    fn each_known_function_is_refused_with_its_group() {
        for (refused, names) in [
            (GenericRefused::Read, "$ [[ @ as.list"),
            (
                GenericRefused::Write,
                "$<- [[<- [<- @<- names<- length<- dim<- levels<-",
            ),
            (GenericRefused::Equality, "== !="),
            (GenericRefused::Order, "< <= > >="),
            (
                GenericRefused::Operator,
                "+ - * / ^ %% %/% & | ! %*% Ops Arith Compare Logic",
            ),
        ] {
            let of_group =
                |k: &&crate::problem::r::KnownFunction| k.known_as == KnownAs::Refused(refused);
            let group = KNOWN_FUNCTIONS.iter().filter(of_group).map(|k| k.name);
            assert_eq!(group.collect::<Vec<_>>().join(" "), names);
        }
    }

    #[test]
    fn each_known_function_is_listed_once_and_names_a_method_of_a_trait() {
        for (i, k) in KNOWN_FUNCTIONS.iter().enumerate() {
            let same =
                |o: &&crate::problem::r::KnownFunction| (o.package, o.name) == (k.package, k.name);
            assert_eq!(KNOWN_FUNCTIONS[..i].iter().filter(same).count(), 0);
            if let KnownAs::Method { trait_name, .. } = k.known_as {
                assert!(QualifiedName::parse(trait_name).is_ok(), "{trait_name}");
            }
        }
    }
}

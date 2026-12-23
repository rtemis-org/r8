//! The refusals of the arguments of a call that declares, each raised under
//! the code of its own message and not as a problem of `declaration_failed`.
//! spec: R8/cleanup#typed-messages

use crate::diagnostic::Diagnostic;
use crate::diagnostic::facts::{Takes, WrongKind};
use crate::diagnostic::messages::{Message, declaration, dispatch, params, r_package};
use crate::ir::check::DeclError;
use crate::ir::decl_error::DeclErrorKind as K;
use crate::problem::Syntax;

/// Declares [`ArgumentRefusal`] from the messages of each module.
macro_rules! refusals {
    ($($module:ident { $($name:ident),* $(,)? })*) => {
        /// The refusal of an argument of a call that declares: a message of
        /// its own code, or an argument of the wrong kind of object.
        #[derive(Debug, Clone, PartialEq)]
        #[allow(missing_docs, reason = "each variant holds the message of its name")]
        pub(crate) enum ArgumentRefusal {
            $($($name($module::$name),)*)*
            /// An argument that is no function of the host.
            NotHostFunction(Box<WrongKind>),
        }

        impl ArgumentRefusal {
            /// The message; `None` for an argument of the wrong kind, whose
            /// record holds what the function takes and what it received.
            fn message(&self) -> Option<&dyn Message> {
                match self {
                    $($(ArgumentRefusal::$name(m) => Some(m),)*)*
                    ArgumentRefusal::NotHostFunction(_) => None,
                }
            }
        }

        $($(impl From<$module::$name> for ArgumentRefusal {
            fn from(m: $module::$name) -> ArgumentRefusal {
                ArgumentRefusal::$name(m)
            }
        })*)*
    };
}

refusals! {
    params {
        DefaultMixesKinds, ParamArgEmpty, ParamArgExtra, ParamArgNested, ParamArgPositional,
        ParamArgUnmatched, ParamColumnsOfInvalid, ParamDeclaredTwice, ParamDefaultCallsArg,
        ParamDefaultIsType, ParamDescriptionInvalid, ParamEvaluationFailed, ParamNameInvalid,
        ParamNameQuoted, ParamNameReserved, ParamNameReservedPrefix, ParamTypeInvalid,
        ParamTypeIsDeclaration, ParamTypeTrait, ParamValueEmpty, ParamsArgumentEmpty,
        ParamsArgumentUnnamed, ParamsBoundaryBoth, ParamsBoundaryLast, ParamsBoundaryTwice,
        ParamsDotsBare, ParamsDotsTyped, ParamsEmpty, ParamsFirstNotName, ParamsInvalid,
        ReturnTypeInvalid, UnknownArgParameter,
    }
    declaration {
        BaseMasked, ConverterSourceCount, ConverterSourceInvalid, DefaultsWithoutExtends, DescriptionInvalid, DispatchCount, DispatchInvalid,
        DispatchNameReserved, DispatchedPositionConstrained, DispatchedPositionInvalid,
        DispatchedPositionNull, ExtendsInvalid, FromReserved, FunctionNameInvalid, GenericExists,
        GenericNameInvalid, GenericNameReserved, GenericNameTaken, GenericTraitTaken,
        GenericTraitUnregistered, HostClassAny, HostClassClassInvalid, HostClassImplicitPackage,
        HostClassImplicitSystem, HostClassNotImplicit, HostClassPackageInvalid, HostClassQualified,
        HostClassR8Value, HostClassS4OldClass, HostClassS4PackageMissing, HostClassS4Unknown, HostClassS7Invalid, HostMethodExists,
        HostMethodS4, ImplMethodMissing, ImplTargetForSeveral, ImplTargetInvalid,
        ImplTargetsForOne, ImplTargetsInvalid,
        ImplTypesCount, ImplWithoutType, ImplementFollowsDim,
        ImplementGenericConvert, ImplementGenericInvalid, ImplementGenericRefused,
        ImplementGenericS4, ImplementNotGeneric, ImplementTypeInvalid, MembersNamedTwice, MembersNotList,
        MembersUnnamed, MethodDefault, MethodFormals, MethodNameReserved, MethodNameTaken,
        MethodNotFunction, MethodNotTraitMethod, MethodOtherSystem, MethodParamTyped,
        MethodReturnType, MethodVerbosity,
        ReplacementGenericDispatch, ReplacementGenericParams, S3MethodBoundary, S3MethodDispatch, S3MethodFormals, S3MethodOrphan, S3MethodTypes,
        S3MethodTyped, TableMethodReserved, StorageDiffers, TableTypeNameMissing, TraitGenericS4, TraitNameInvalid, TraitNameTaken, TypeNameInvalid, TypeStaleDeclaration, TypedInvalid,
        UnknownDispatchArgument, UnknownImplMethod, VariantsUnnamed,
    }
    dispatch {
        DispatchedPositionFieldType, DispatchedPositionScalar, ImplArgumentNotDispatched,
        ImplArgumentTwice, TraitUnregistered,
    }
    r_package {
        NamespaceInvalid, NamespaceOptionInvalid, NamespaceOwned, RustBodyOutsidePackage,
        FunctionBodyDispatches,
        FunctionReturnUnchecked,
        RustBodyPartial,
    }
}

impl ArgumentRefusal {
    /// The code of the refusal.
    pub(crate) fn code(&self) -> &'static str {
        self.message().map_or("not_host_function", |m| m.key())
    }

    /// The text of the refusal in the syntax `s`.
    pub(crate) fn text(&self, s: &dyn Syntax) -> String {
        match self.message() {
            Some(m) => m.text(s),
            None => self.record(s).headline,
        }
    }

    /// The record of the refusal in the syntax `s`.
    pub(crate) fn record(&self, s: &dyn Syntax) -> Diagnostic {
        match self {
            ArgumentRefusal::NotHostFunction(f) => f.record(s),
            _ => match self.message() {
                Some(m) => Diagnostic::message(m, s),
                None => unreachable!("every other refusal holds a message"),
            },
        }
    }

    /// The refusal of the argument `argument`, a `received`, that is no
    /// function of the host.
    pub(super) fn not_host_function(
        argument: &str,
        received: crate::diagnostic::Received,
    ) -> ArgumentRefusal {
        ArgumentRefusal::NotHostFunction(Box::new(WrongKind {
            argument: argument.to_string(),
            takes: Takes::HostFunction,
            received,
        }))
    }
}

/// The refusal `m` of the argument at `path`.
pub(super) fn refused(path: impl Into<String>, m: impl Into<ArgumentRefusal>) -> DeclError {
    DeclError::of_kind(path, K::Argument { refusal: m.into() })
}

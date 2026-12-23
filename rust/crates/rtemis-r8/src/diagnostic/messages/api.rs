//! The messages of the errors of `rtemis-r8-api`, the crate of a package's
//! Rust code: the crate returns each as the code and the headline of its
//! record, which R8 raises as the package's compiled error.
//!
//! spec: R8/cleanup#the-catalog, R8/class-system#c-interface

use super::services::TypeRead;
use super::{Fact, FactError, FactProblem, FactSource, messages};
use crate::message::{group_digits, pluralize};

messages! {
    /// A read of a Rust-stored value runs on a thread other than R's main
    /// thread, where it calls R.
    ThreadNotMain = "thread_not_main" {
        /// The read.
        read: OffThreadRead,
    }
    |m, s| format!(
        "{} calls R from a thread other than R's main thread, the only thread that calls R.",
        m.read.subject()
    );

    /// A package's compiled method or function receives another number of
    /// arguments than it declares.
    ArgumentCountDiffers = "argument_count_differs" {
        /// The callee.
        callee: Callee,
        /// The number of arguments that the callee declares.
        declared: u64,
        /// The number of arguments that it receives.
        given: u64,
    }
    |m, s| format!(
        "The compiled {} declares {} and received {}.",
        m.callee.noun(),
        pluralize(m.declared, "argument", "arguments"),
        group_digits(m.given)
    );

    /// R's `Get_region` of an ALTREP vector copies fewer elements than the
    /// crate asks.
    RegionIncomplete = "region_incomplete" {
        /// The argument that holds the vector, where it is one.
        argument: Option<String>,
        /// The number of elements asked.
        asked: u64,
        /// The number of elements copied.
        copied: u64,
    }
    |m, s| {
        let vector = match &m.argument {
            Some(a) => format!("the R vector `{a}`"),
            None => "an R vector".to_string(),
        };
        format!(
            "The ALTREP class of {vector} copied {} of the {} elements asked of its region.",
            group_digits(m.copied),
            group_digits(m.asked)
        )
    };

    /// A Rust string longer than R's strings.
    StringLengthExceeded = "string_length_exceeded" {
        /// The string's length in bytes.
        bytes: u64,
        /// The length in bytes of the longest R string.
        limit: u64,
    }
    |m, s| format!(
        "The string holds {} bytes; an R string holds at most {} bytes.",
        group_digits(m.bytes),
        group_digits(m.limit)
    );

    /// A package's compiled code reads an R value, or the elements of an R
    /// vector, that cannot be missing, and receives `NA`.
    NaValue = "na_value" {
        /// What the code reads: `"scalar"`, one value, or `"vector"`, every
        /// element.
        reads: TypeRead,
        /// R's type of the object, as `typeof()` gives it.
        type_name: String = "type",
    }
    |m, s| match m.reads {
        TypeRead::Vector => format!(
            "The compiled code reads an R vector of type `{}` without NA; it holds NA.",
            m.type_name
        ),
        _ => format!(
            "The compiled code reads an R value of type `{}` that is not NA; it received NA.",
            m.type_name
        ),
    };

    /// A package's compiled code reads an R string that R marks as UTF-8, or
    /// that is ASCII, and whose bytes are not UTF-8.
    StringNotUtf8 = "string_not_utf8" {
        /// The offset of the first byte that begins no UTF-8 character.
        offset: u64,
    }
    |m, s| format!(
        "The compiled code reads an R string that R marks as UTF-8; its bytes are not UTF-8 from byte {}.",
        group_digits(m.offset)
    );

    /// `r_variant()` of a value without a variant, a value of a struct.
    ValueWithoutVariant = "value_without_variant" {
        /// The value's qualified type name.
        type_name: String = "type",
    }
    |m, s| format!(
        "The value of `{}` names no variant; `r_variant()` reads the variant of a value of an enum.",
        m.type_name
    );

    /// R holds no C interface of R8: R8 is not loaded.
    ApiUnregistered = "api_unregistered" {}
    |m, s| "R holds no C interface of R8 (`r8_api`), since R8 is not loaded. Add R8 to the Imports of the package's DESCRIPTION, so that R loads R8 before the package.".to_string();
}

/// A place in a call of a package's compiled code that an error of
/// `rtemis-r8-api` names before its line ([`placed()`]): an argument or a
/// field, by its name.
#[doc(hidden)]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Place<'a> {
    /// The argument of this name.
    Argument(&'a str),
    /// The field of this name.
    Field(&'a str),
}

/// `place, line -> String`: the line of an error that the core worded,
/// prefixed by the argument or the field that gives it, as `rtemis-r8-api`
/// reports the error of a package's argument or field.
/// spec: R8/class-system#c-interface
#[doc(hidden)]
pub fn placed(place: Place<'_>, line: &str) -> String {
    match place {
        Place::Argument(name) => format!("`{name}`: {line}"),
        Place::Field(name) => format!("field `{name}`: {line}"),
    }
}

/// `field -> String`: the fact `message` of `declaration_changed` for a
/// value that lacks the field `field` of the registered declaration of its
/// type, which `rtemis-r8-api` finds as it reads the value's fields by name.
/// spec: R8/class-system#c-interface
#[doc(hidden)]
pub fn field_absent(field: &str) -> String {
    format!(
        "made under another declaration of its type than the registered one: it holds no field `{field}`, which the registered one declares"
    )
}

/// The read of a Rust-stored value that calls R (`thread_not_main`), the fact
/// `read`: `"downcast_ref"`, `"replaced_holder"`, or `"new_holder"`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum OffThreadRead {
    /// `downcast_ref()` of a value of another package's codec.
    DowncastRef,
    /// The R value of a holder that holds another value of its struct.
    ReplacedHolder,
    /// The value of a holder of a new value.
    NewHolder,
}

impl OffThreadRead {
    /// The read as the subject of a sentence.
    fn subject(self) -> &'static str {
        match self {
            OffThreadRead::DowncastRef => "`downcast_ref()` of a value of another package's codec",
            OffThreadRead::ReplacedHolder => "A holder with another value of its struct",
            OffThreadRead::NewHolder => "A holder of a new value",
        }
    }
}

impl Fact for OffThreadRead {
    fn read(src: &dyn FactSource, name: &str) -> Result<Self, FactError> {
        match src.string(name)?.as_str() {
            "downcast_ref" => Ok(OffThreadRead::DowncastRef),
            "replaced_holder" => Ok(OffThreadRead::ReplacedHolder),
            "new_holder" => Ok(OffThreadRead::NewHolder),
            _ => Err(FactError::new(src.key(), name, FactProblem::Unknown)),
        }
    }
}

/// A package's compiled callee that R8 calls (`argument_count_differs`), the
/// fact `callee`: `"method"`, an impl's method, or `"function"`, a typed
/// function's body.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Callee {
    /// An impl's method.
    Method,
    /// A typed function's body.
    Function,
}

impl Callee {
    /// The callee's noun.
    fn noun(self) -> &'static str {
        match self {
            Callee::Method => "method",
            Callee::Function => "function",
        }
    }
}

impl Fact for Callee {
    fn read(src: &dyn FactSource, name: &str) -> Result<Self, FactError> {
        match src.string(name)?.as_str() {
            "method" => Ok(Callee::Method),
            "function" => Ok(Callee::Function),
            _ => Err(FactError::new(src.key(), name, FactProblem::Unknown)),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::super::Message;
    use super::*;
    use crate::diagnostic::{Diagnostic, Kind};
    use crate::problem::RSyntax;

    /// Each message takes its entry's code and the kind `compiled`, and
    /// states its facts.
    #[test]
    fn each_message_of_the_crate_states_its_facts() {
        let (method, function) = (Callee::Method, Callee::Function);
        let cases: [(&dyn Message, &str, &str); 13] = [
            (
                &ThreadNotMain {
                    read: OffThreadRead::DowncastRef,
                },
                "thread_not_main",
                "`downcast_ref()` of a value of another package's codec calls R from a thread other than R's main thread, the only thread that calls R.",
            ),
            (
                &ThreadNotMain {
                    read: OffThreadRead::ReplacedHolder,
                },
                "thread_not_main",
                "A holder with another value of its struct calls R from",
            ),
            (
                &ThreadNotMain {
                    read: OffThreadRead::NewHolder,
                },
                "thread_not_main",
                "A holder of a new value calls R from",
            ),
            (
                &ArgumentCountDiffers {
                    callee: function,
                    declared: 2,
                    given: 3,
                },
                "argument_count_differs",
                "The compiled function declares 2 arguments and received 3.",
            ),
            (
                &ArgumentCountDiffers {
                    callee: method,
                    declared: 1,
                    given: 0,
                },
                "argument_count_differs",
                "The compiled method declares 1 argument and received 0.",
            ),
            (
                &RegionIncomplete {
                    argument: Some("x".into()),
                    asked: 4096,
                    copied: 10,
                },
                "region_incomplete",
                "The ALTREP class of the R vector `x` copied 10 of the 4,096 elements asked of its region.",
            ),
            (
                &RegionIncomplete {
                    argument: None,
                    asked: 2,
                    copied: 1,
                },
                "region_incomplete",
                "The ALTREP class of an R vector copied 1 of the 2 elements",
            ),
            (
                &StringLengthExceeded {
                    bytes: 2_147_483_648,
                    limit: 2_147_483_647,
                },
                "string_length_exceeded",
                "The string holds 2,147,483,648 bytes; an R string holds at most 2,147,483,647 bytes.",
            ),
            (
                &ValueWithoutVariant {
                    type_name: "pkgr::Interval".into(),
                },
                "value_without_variant",
                "The value of `pkgr::Interval` names no variant; `r_variant()` reads the variant of a value of an enum.",
            ),
            (
                &NaValue {
                    reads: TypeRead::Scalar,
                    type_name: "double".into(),
                },
                "na_value",
                "The compiled code reads an R value of type `double` that is not NA; it received NA.",
            ),
            (
                &NaValue {
                    reads: TypeRead::Vector,
                    type_name: "logical".into(),
                },
                "na_value",
                "The compiled code reads an R vector of type `logical` without NA; it holds NA.",
            ),
            (
                &StringNotUtf8 { offset: 6 },
                "string_not_utf8",
                "The compiled code reads an R string that R marks as UTF-8; its bytes are not UTF-8 from byte 6.",
            ),
            (
                &ApiUnregistered {},
                "api_unregistered",
                "R holds no C interface of R8 (`r8_api`)",
            ),
        ];
        for (m, code, start) in cases {
            let d = Diagnostic::message(m, &RSyntax);
            assert_eq!((d.code.as_str(), d.kind), (code, Kind::Compiled));
            assert!(d.headline.starts_with(start), "{}", d.headline);
        }
    }

    /// An argument's or a field's error names its place before the core's
    /// line, and a value without a field of its registered declaration
    /// states the field.
    #[test]
    fn places_and_absent_fields_are_worded_by_the_core() {
        let line = "The compiled code reads an R vector of type `double`; it received an object of type `character`.";
        assert_eq!(placed(Place::Argument("x"), line), format!("`x`: {line}"));
        assert_eq!(
            placed(Place::Field("rows"), line),
            format!("field `rows`: {line}")
        );
        let d = Diagnostic::message(
            &super::super::declaration::DeclarationChanged {
                subject: super::super::declaration::ChangedValue::Value,
                message: field_absent("rows"),
            },
            &RSyntax,
        );
        assert_eq!(
            d.headline,
            "The value is made under another declaration of its type than the registered one: it holds no field `rows`, which the registered one declares."
        );
    }
}

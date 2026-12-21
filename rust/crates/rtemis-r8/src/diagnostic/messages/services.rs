//! The messages of R8's services, the functions of `R8Api` that a package's
//! compiled code calls: each refusal that a service fills into the package's
//! error report (`R8Error`), as a record that the service keeps
//! ([`crate::abi::Error::fill_record()`]) and that R8 raises where the
//! package returns the report unchanged ([`crate::abi::take_if_matches()`]).
//!
//! spec: R8/class-system#c-interface, R8/cleanup#the-catalog

use super::messages;
use crate::message::group_digits;
use crate::problem::or_list;

messages! {
    /// The codec of a Rust-stored type refuses the fields from which a
    /// service builds the type's state. The codec's own code and message are
    /// facts.
    CodecStateBuildFailed = "codec_state_build_failed" {
        /// The type's qualified name.
        type_name: String = "type",
        /// The code that the codec returned.
        code: String,
        /// The message that the codec returned.
        message: String,
    }
    |m, s| format!(
        "The codec of `{}` refuses its fields: {} [{}].",
        m.type_name,
        m.message.trim_end_matches('.'),
        m.code
    );

    /// R raises an error inside a service, outside a scope that holds the
    /// jump.
    HostCallFailed = "host_call_failed" {
        /// What the service was doing, and R's message.
        message: String,
    }
    |m, s| format!("R raised an error inside R8's service: {}.", m.message.trim_end_matches('.'));

    /// A service receives a null pointer for an argument that it reads.
    PointerNull = "pointer_null" {
        /// The service, the member of `R8Api`.
        service: String,
        /// The arguments, one of which is null.
        arguments: Vec<String>,
    }
    |m, s| {
        let names: Vec<String> = m.arguments.iter().map(|a| format!("`{a}`")).collect();
        format!("`R8Api.{}` received a null pointer for {}.", m.service, or_list(&names))
    };

    /// The fields that `R8Api.value_of_fields` receives are not a list
    /// without attributes.
    FieldsNotList = "fields_not_list" {
        /// The type's qualified name.
        type_name: String = "type",
        /// The number of the type's fields.
        count: i64,
    }
    |m, s| format!(
        "The fields given for `{}` are not a list without attributes; `R8Api.value_of_fields` reads the list of its {} fields.",
        m.type_name,
        group_digits(m.count.unsigned_abs())
    );

    /// The list of fields that `R8Api.value_of_fields` receives holds
    /// another number of fields than the type declares.
    FieldCountDiffers = "field_count_differs" {
        /// The type's qualified name.
        type_name: String = "type",
        /// The number of fields that the type declares.
        declared: i64,
        /// The number of fields that the list holds.
        given: i64,
    }
    |m, s| format!(
        "The list holds {} fields; `{}` declares {}.",
        group_digits(m.given.unsigned_abs()),
        m.type_name,
        group_digits(m.declared.unsigned_abs())
    );

    /// A view service receives a length above the length of an R vector.
    ViewLengthExceeded = "view_length_exceeded" {
        /// The service, the member of `R8Api`.
        service: String,
        /// The length that the service receives.
        length: u64,
        /// The length of the longest R vector.
        limit: u64,
    }
    |m, s| format!(
        "`R8Api.{}` received the length {}; an R vector holds at most {} elements.",
        m.service,
        group_digits(m.length),
        group_digits(m.limit)
    );

    /// The fields that `R8Api.with_fields` receives are not a named list.
    FieldsNotNamedList = "fields_not_named_list" {}
    |m, s| "The fields given to `R8Api.with_fields` are not a named list.".to_string();

    /// The declaration record that `R8Api.pin` receives declares no type.
    RecordEntryNotType = "record_entry_not_type" {}
    |m, s| "The declaration record given to `R8Api.pin` declares no type.".to_string();

    /// R8 holds no exports of the module that calls `R8Api.pin`.
    ModuleUnregistered = "module_unregistered" {}
    |m, s| "R8 holds no exports of the calling module: its package is unloaded, or registered again.".to_string();
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::diagnostic::{Diagnostic, Kind};
    use crate::problem::RSyntax;

    /// Each message takes its entry's code and kind, and states its facts.
    #[test]
    fn each_service_message_states_its_facts_under_its_entry() {
        let d = Diagnostic::message(
            &CodecStateBuildFailed {
                type_name: "pkgr::Count".into(),
                code: "pkgr_odd".into(),
                message: "field `n`: 3 is odd".into(),
            },
            &RSyntax,
        );
        assert_eq!(d.code, "codec_state_build_failed");
        assert_eq!(d.kind, Kind::Compiled);
        assert_eq!(
            d.headline,
            "The codec of `pkgr::Count` refuses its fields: field `n`: 3 is odd [pkgr_odd]."
        );
        let d = Diagnostic::message(
            &PointerNull {
                service: "new_value".into(),
                arguments: vec!["state".into(), "value".into()],
            },
            &RSyntax,
        );
        assert_eq!((d.code.as_str(), d.kind), ("pointer_null", Kind::Internal));
        assert_eq!(
            d.headline,
            "`R8Api.new_value` received a null pointer for `state` or `value`."
        );
        let d = Diagnostic::message(
            &FieldCountDiffers {
                type_name: "pkgr::Wide".into(),
                declared: 1200,
                given: 3,
            },
            &RSyntax,
        );
        assert_eq!(
            (d.code.as_str(), d.kind),
            ("field_count_differs", Kind::Argument)
        );
        assert_eq!(
            d.headline,
            "The list holds 3 fields; `pkgr::Wide` declares 1,200."
        );
        let d = Diagnostic::message(
            &ViewLengthExceeded {
                service: "view_doubles".into(),
                length: 4_503_599_627_370_497,
                limit: 4_503_599_627_370_496,
            },
            &RSyntax,
        );
        assert_eq!(
            (d.code.as_str(), d.kind),
            ("view_length_exceeded", Kind::Argument)
        );
        assert_eq!(
            d.headline,
            "`R8Api.view_doubles` received the length 4,503,599,627,370,497; an R vector holds at most 4,503,599,627,370,496 elements."
        );
        let kinds: Vec<(String, Kind)> = [
            Diagnostic::message(
                &HostCallFailed {
                    message: "x".into(),
                },
                &RSyntax,
            ),
            Diagnostic::message(
                &FieldsNotList {
                    type_name: "a::T".into(),
                    count: 2,
                },
                &RSyntax,
            ),
            Diagnostic::message(&FieldsNotNamedList {}, &RSyntax),
            Diagnostic::message(&RecordEntryNotType {}, &RSyntax),
            Diagnostic::message(&ModuleUnregistered {}, &RSyntax),
        ]
        .into_iter()
        .map(|d| (d.code, d.kind))
        .collect();
        assert_eq!(
            kinds,
            vec![
                ("host_call_failed".to_string(), Kind::Called),
                ("fields_not_list".to_string(), Kind::Argument),
                ("fields_not_named_list".to_string(), Kind::Argument),
                ("record_entry_not_type".to_string(), Kind::Declaration),
                ("module_unregistered".to_string(), Kind::Declaration),
            ]
        );
    }
}

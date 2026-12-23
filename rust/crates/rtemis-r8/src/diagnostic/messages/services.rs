//! The messages of R8's services, the functions of `R8Api` that a package's
//! compiled code calls: each refusal that a service fills into the package's
//! error report (`R8Error`), as a record that the service keeps
//! ([`crate::abi::Error::fill_record()`]) and that R8 raises where the
//! package returns the report unchanged ([`crate::abi::take_if_matches()`]).
//!
//! spec: R8/class-system#c-interface, R8/cleanup#the-catalog

use super::{Fact, FactError, FactProblem, FactSource, messages};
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

    /// The codec of a Rust-stored enum gives a state whose variant differs
    /// from the one that R8 builds or reads, or that the enum does not
    /// declare. A variant that the codec names none of is `None`.
    CodecVariant = "codec_variant" {
        /// Where the codec gives the state.
        form: VariantMismatch,
        /// The enum's qualified name.
        type_name: String = "type",
        /// The variant of the state.
        state: Option<String>,
        /// The variant that R8 builds, or that the document names; `None`
        /// for the form `undeclared`.
        expected: Option<String>,
    }
    |m, s| {
        let q = &m.type_name;
        let state = variant_phrase(&m.state);
        match m.form {
            VariantMismatch::Built => format!(
                "The codec of `{q}` built a state of {state} for {}.",
                variant_phrase(&m.expected)
            ),
            VariantMismatch::Read => format!(
                "The codec of `{q}` read a state of {state} from a document of {}.",
                variant_phrase(&m.expected)
            ),
            VariantMismatch::Undeclared => match &m.state {
                Some(v) => format!(
                    "The codec of `{q}` built a state of the variant `{v}`, which `{q}` does not declare."
                ),
                None => format!("The codec of `{q}` built a state of no variant."),
            },
        }
    };

    /// An object of another type than its receiver reads: `R8Api.value_state`
    /// or `R8Api.upcast_state` receives an object other than a value of the
    /// type whose state it lends, or a package's compiled code, through
    /// `rtemis-r8-api`, receives an R8 value of another type or an R object
    /// of another R type or length. `reads` gives the form of the facts.
    TypeMismatch = "type_mismatch" {
        /// What the receiver reads.
        reads: TypeRead,
        /// The service, the member of `R8Api`, for `reads = "state"`.
        service: Option<String>,
        /// The type that the receiver reads: an R8 type's qualified name for
        /// `"state"` and `"value"`, `None` where any R8 value is read; R's
        /// type, as `typeof()` gives it, for `"vector"` and `"scalar"`.
        type_name: Option<String> = "type",
        /// The type of the object received: an R8 type's qualified name for
        /// `"state"` and `"value"`, `None` for an object that is not an R8
        /// value; R's type for `"vector"` and `"scalar"`.
        held: Option<String>,
        /// The length of the R object received, for `"scalar"`.
        length: Option<u64>,
    }
    |m, s| {
        let t = m.type_name.as_deref().unwrap_or_default();
        let h = m.held.as_deref().unwrap_or_default();
        match (m.reads, &m.held) {
            (TypeRead::State, _) => {
                let received = match &m.held {
                    Some(h) => format!("a value of `{h}`"),
                    None => "an object that is not an R8 value".to_string(),
                };
                format!(
                    "`R8Api.{}` received {received}; it lends the state of a `{t}`.",
                    m.service.as_deref().unwrap_or_default()
                )
            }
            (TypeRead::Value, held) => {
                let object = match held {
                    Some(h) => format!("The object is a value of `{h}`"),
                    None => "The object is not an R8 value".to_string(),
                };
                match &m.type_name {
                    Some(t) => format!("{object}; the compiled code reads a value of `{t}`."),
                    None => format!("{object}."),
                }
            }
            (TypeRead::Vector, _) => format!(
                "The compiled code reads an R vector of type `{t}`; it received an object of type `{h}`."
            ),
            (TypeRead::Scalar, _) => format!(
                "The compiled code reads an R vector of type `{t}` and length 1; it received an object of type `{h}` and length {}.",
                group_digits(m.length.unwrap_or_default())
            ),
        }
    };

    /// R raises an error inside a service, outside a scope that holds the
    /// jump.
    HostCallFailed = "host_call_failed" {
        /// What the service was doing, and R's message.
        message: String,
    }
    |m, s| format!("R raised an error inside R8's service: {}.", m.message.trim_end_matches('.'));

    /// A service receives a null pointer for an argument that it reads.
    PointerNull = "pointer_null" {
        /// The C table of functions that holds the service.
        table: FunctionTable,
        /// The service, the member of the table.
        service: String,
        /// The arguments, one of which is null.
        arguments: Vec<String>,
    }
    |m, s| {
        let names: Vec<String> = m.arguments.iter().map(|a| format!("`{a}`")).collect();
        format!(
            "`{}.{}` received a null pointer for {}.",
            m.table,
            m.service,
            or_list(&names)
        )
    };

    /// A codec reads a node of a document through `R8Reader` as another
    /// kind than the node's, or, where `whole`, reads a number that is no
    /// whole number in the range of an R integer as an integer.
    NodeKindMismatch = "node_kind_mismatch" {
        /// The kind that the read requests.
        requested: NodeKind,
        /// Whether the read requests a whole number in the range of an R
        /// integer, a requirement beside the kind `number`.
        whole: bool,
        /// The kind of the node, or of the item.
        found: NodeKind,
        /// The item of the array that a block read reads; `None` for the
        /// node itself.
        item: Option<u64>,
    }
    |m, s| {
        let requested = if m.whole { "a whole number" } else { m.requested.phrase() };
        let found = match (m.whole, m.found) {
            (true, NodeKind::Number) => "a number outside R's integers or with a fraction",
            (_, found) => found.phrase(),
        };
        match m.item {
            Some(i) => format!(
                "The codec reads item {} of an array as {requested}; the item is {found}.",
                group_digits(i)
            ),
            None => format!("The codec reads a node as {requested}; the node is {found}."),
        }
    };

    /// A block read through `R8Reader` extends past the end of the array.
    NodeBlockOutOfRange = "node_block_out_of_range" {
        /// The index of the block's first item, from 0.
        start: u64,
        /// The number of items that the block reads.
        count: u64,
        /// The number of items of the array.
        length: u64,
    }
    |m, s| format!(
        "The codec reads {} from index {} of an array of {}, past its end.",
        crate::message::pluralize(m.count, "item", "items"),
        group_digits(m.start),
        crate::message::pluralize(m.length, "item", "items")
    );

    /// A member of `R8Reader` receives an absent node (`R8_NODE_ABSENT`), a
    /// member or an item that the value does not hold.
    NodeAbsent = "node_absent" {
        /// The member of `R8Reader`.
        member: String,
    }
    |m, s| format!(
        "`R8Reader.{}` received an absent node, a member or an item that the value does not hold.",
        m.member
    );

    /// `R8Reader.value` receives a kind that is no `R8_VALUE_*` constant.
    ReaderValueKindInvalid = "reader_value_kind_invalid" {
        /// The kind received.
        kind: u64,
    }
    |m, s| format!(
        "`R8Reader.value` received the kind {}, which is not an `R8_VALUE_*` constant.",
        m.kind
    );

    /// `R8Reader.value` receives a type name whose bytes are not UTF-8.
    TypeNameNotUtf8 = "type_name_not_utf8" {
        /// The offset of the first byte that begins no UTF-8 character.
        offset: u64,
    }
    |m, s| format!(
        "The type name given to `R8Reader.value` is not UTF-8 from its byte {}.",
        group_digits(m.offset)
    );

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

    /// The fields of a Rust-stored value number otherwise than its type
    /// declares: the list that `R8Api.value_of_fields` receives, or the
    /// fields that a value's codec gives `rtemis-r8-api` beyond its
    /// `field_count()`.
    FieldCountDiffers = "field_count_differs" {
        /// Where the fields come from.
        fields_of: FieldsOf,
        /// The type's qualified name.
        type_name: String = "type",
        /// The number of fields that the type declares.
        declared: i64,
        /// The number of fields that the list holds or the value gives.
        given: i64,
    }
    |m, s| match m.fields_of {
        FieldsOf::List => format!(
            "The list holds {} fields; `{}` declares {}.",
            group_digits(m.given.unsigned_abs()),
            m.type_name,
            group_digits(m.declared.unsigned_abs())
        ),
        FieldsOf::Value => format!(
            "The value of `{}` gives {} fields; its `field_count()` is {}.",
            m.type_name,
            group_digits(m.given.unsigned_abs()),
            group_digits(m.declared.unsigned_abs())
        ),
    };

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

/// The C table of functions that holds a service (`pointer_null`), the fact
/// `table`: `"R8Api"` or `"R8Reader"`, the structs of `R8.h`.
#[doc(hidden)]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum FunctionTable {
    /// `R8Api`, the services that a package's compiled code calls.
    Api,
    /// `R8Reader`, the reader of a document that R8 lends a codec.
    Reader,
}

impl std::fmt::Display for FunctionTable {
    /// The struct's name in `R8.h`.
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(match self {
            FunctionTable::Api => "R8Api",
            FunctionTable::Reader => "R8Reader",
        })
    }
}

impl Fact for FunctionTable {
    fn read(src: &dyn FactSource, name: &str) -> Result<Self, FactError> {
        match src.string(name)?.as_str() {
            "R8Api" => Ok(FunctionTable::Api),
            "R8Reader" => Ok(FunctionTable::Reader),
            _ => Err(FactError::new(src.key(), name, FactProblem::Unknown)),
        }
    }
}

/// The kind of a node of a document that `R8Reader` reads
/// (`node_kind_mismatch`), each an `R8_NODE_*` constant of `R8.h` but
/// `R8_NODE_ABSENT`, whose node is `node_absent`; the facts `requested` and
/// `found`: `"null"`, `"logical"`, `"number"`, `"string"`, `"array"`, or
/// `"object"`.
#[doc(hidden)]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum NodeKind {
    /// `R8_NODE_NULL`.
    Null,
    /// `R8_NODE_LOGICAL`.
    Logical,
    /// `R8_NODE_NUMBER`.
    Number,
    /// `R8_NODE_STRING`.
    String,
    /// `R8_NODE_ARRAY`.
    Array,
    /// `R8_NODE_OBJECT`.
    Object,
}

impl NodeKind {
    /// The kind in words, with its article.
    pub fn phrase(self) -> &'static str {
        match self {
            NodeKind::Null => "null",
            NodeKind::Logical => "a logical",
            NodeKind::Number => "a number",
            NodeKind::String => "a string",
            NodeKind::Array => "an array",
            NodeKind::Object => "an object",
        }
    }
}

impl Fact for NodeKind {
    fn read(src: &dyn FactSource, name: &str) -> Result<Self, FactError> {
        match src.string(name)?.as_str() {
            "null" => Ok(NodeKind::Null),
            "logical" => Ok(NodeKind::Logical),
            "number" => Ok(NodeKind::Number),
            "string" => Ok(NodeKind::String),
            "array" => Ok(NodeKind::Array),
            "object" => Ok(NodeKind::Object),
            _ => Err(FactError::new(src.key(), name, FactProblem::Unknown)),
        }
    }
}

/// Where the codec of a Rust-stored enum gives a state of another variant
/// (`codec_variant`), the fact `form`: `"built"`, `"read"`, or
/// `"undeclared"`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum VariantMismatch {
    /// The codec built a state of one variant for another.
    Built,
    /// The codec read a state of one variant from a document of another.
    Read,
    /// The codec built a state of a variant that the enum does not declare.
    Undeclared,
}

impl Fact for VariantMismatch {
    fn read(src: &dyn FactSource, name: &str) -> Result<Self, FactError> {
        match src.string(name)?.as_str() {
            "built" => Ok(VariantMismatch::Built),
            "read" => Ok(VariantMismatch::Read),
            "undeclared" => Ok(VariantMismatch::Undeclared),
            _ => Err(FactError::new(src.key(), name, FactProblem::Unknown)),
        }
    }
}

/// What the receiver of an object of another type reads (`type_mismatch`),
/// the fact `reads`: `"state"`, `"value"`, `"vector"`, or `"scalar"`.
#[doc(hidden)]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum TypeRead {
    /// A service of `R8Api` lends the state of a value of an R8 type.
    State,
    /// A package's compiled code reads an R8 value, of a type where it names
    /// one.
    Value,
    /// A package's compiled code reads an R vector of an R type.
    Vector,
    /// A package's compiled code reads an R vector of an R type and length 1.
    Scalar,
}

impl Fact for TypeRead {
    fn read(src: &dyn FactSource, name: &str) -> Result<Self, FactError> {
        match src.string(name)?.as_str() {
            "state" => Ok(TypeRead::State),
            "value" => Ok(TypeRead::Value),
            "vector" => Ok(TypeRead::Vector),
            "scalar" => Ok(TypeRead::Scalar),
            _ => Err(FactError::new(src.key(), name, FactProblem::Unknown)),
        }
    }
}

/// Where the fields of `field_count_differs` come from, the fact
/// `fields_of`: `"list"`, the list that `R8Api.value_of_fields` receives, or
/// `"value"`, the fields that a value's codec gives.
#[doc(hidden)]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum FieldsOf {
    /// The list that `R8Api.value_of_fields` receives.
    List,
    /// The fields that a value's codec gives.
    Value,
}

impl Fact for FieldsOf {
    fn read(src: &dyn FactSource, name: &str) -> Result<Self, FactError> {
        match src.string(name)?.as_str() {
            "list" => Ok(FieldsOf::List),
            "value" => Ok(FieldsOf::Value),
            _ => Err(FactError::new(src.key(), name, FactProblem::Unknown)),
        }
    }
}

/// `variant -> phrase`: the variant `v` as "the variant `v`", and `None` as
/// "no variant".
fn variant_phrase(variant: &Option<String>) -> String {
    match variant {
        Some(v) => format!("the variant `{v}`"),
        None => "no variant".to_string(),
    }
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
                table: FunctionTable::Api,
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
                fields_of: FieldsOf::List,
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
        let codec = |form, state: Option<&str>, expected: Option<&str>| {
            Diagnostic::message(
                &CodecVariant {
                    form,
                    type_name: "geo::Shape".into(),
                    state: state.map(String::from),
                    expected: expected.map(String::from),
                },
                &RSyntax,
            )
        };
        let d = codec(VariantMismatch::Built, Some("Circle"), Some("Square"));
        assert_eq!((d.code.as_str(), d.kind), ("codec_variant", Kind::Compiled));
        assert_eq!(
            d.headline,
            "The codec of `geo::Shape` built a state of the variant `Circle` for the variant `Square`."
        );
        assert_eq!(
            codec(VariantMismatch::Built, None, Some("Square")).headline,
            "The codec of `geo::Shape` built a state of no variant for the variant `Square`."
        );
        assert_eq!(
            codec(VariantMismatch::Read, Some("Circle"), Some("Square")).headline,
            "The codec of `geo::Shape` read a state of the variant `Circle` from a document of the variant `Square`."
        );
        assert_eq!(
            codec(VariantMismatch::Undeclared, Some("Hexagon"), None).headline,
            "The codec of `geo::Shape` built a state of the variant `Hexagon`, which `geo::Shape` does not declare."
        );
        assert_eq!(
            codec(VariantMismatch::Undeclared, None, None).headline,
            "The codec of `geo::Shape` built a state of no variant."
        );
        let mismatch = |reads, ty: Option<&str>, held: Option<&str>, length| {
            Diagnostic::message(
                &TypeMismatch {
                    reads,
                    service: (reads == TypeRead::State).then(|| "value_state".into()),
                    type_name: ty.map(String::from),
                    held: held.map(String::from),
                    length,
                },
                &RSyntax,
            )
        };
        let lend = |held| mismatch(TypeRead::State, Some("pkgr::Strip"), held, None);
        let d = lend(Some("pkgr::Signal"));
        assert_eq!((d.code.as_str(), d.kind), ("type_mismatch", Kind::Type));
        assert_eq!(
            d.headline,
            "`R8Api.value_state` received a value of `pkgr::Signal`; it lends the state of a `pkgr::Strip`."
        );
        assert_eq!(
            lend(None).headline,
            "`R8Api.value_state` received an object that is not an R8 value; it lends the state of a `pkgr::Strip`."
        );
        let read = |reads, ty, held, length| mismatch(reads, ty, held, length).headline;
        assert_eq!(
            read(
                TypeRead::Value,
                Some("pkgr::Strip"),
                Some("pkgr::Signal"),
                None
            ),
            "The object is a value of `pkgr::Signal`; the compiled code reads a value of `pkgr::Strip`."
        );
        assert_eq!(
            read(TypeRead::Value, Some("pkgr::Strip"), None, None),
            "The object is not an R8 value; the compiled code reads a value of `pkgr::Strip`."
        );
        assert_eq!(
            read(TypeRead::Value, None, None, None),
            "The object is not an R8 value."
        );
        assert_eq!(
            read(TypeRead::Vector, Some("double"), Some("character"), None),
            "The compiled code reads an R vector of type `double`; it received an object of type `character`."
        );
        assert_eq!(
            read(
                TypeRead::Scalar,
                Some("integer"),
                Some("integer"),
                Some(1200)
            ),
            "The compiled code reads an R vector of type `integer` and length 1; it received an object of type `integer` and length 1,200."
        );
        let d = Diagnostic::message(
            &FieldCountDiffers {
                fields_of: FieldsOf::Value,
                type_name: "pkgr::Wide".into(),
                declared: 2,
                given: 3,
            },
            &RSyntax,
        );
        assert_eq!(
            d.headline,
            "The value of `pkgr::Wide` gives 3 fields; its `field_count()` is 2."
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

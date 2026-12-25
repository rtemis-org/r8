//! The messages of dispatch: a call that names what its type does not hold, a
//! call on a value of a type whose parent has changed since the type was
//! declared, a call that finds no method or impl, the next impl of an impl, and
//! an operator on R8 values.

use super::{CodeToWrite, Fact, FactError, FactSource, messages};
use crate::diagnostic::Suggestion;
use crate::diagnostic::call::{
    CallExpr, call, elided, function_literal, short_name, type_object, variable,
};
use crate::diagnostic::facts::{RAVEN, class_words};
use crate::problem::Syntax;

/// The clause of a refusal that names the declared classes of the name given.
fn of_classes(classes: &Option<Vec<String>>) -> String {
    match classes.as_deref() {
        None | Some([]) => String::new(),
        Some(c) => format!("; for a class of that name, it has {}", c.join(", ")),
    }
}

/// What a conversion to a raven takes.
pub(crate) const TO_RAVEN_TAKES: &str = "a data frame, a named list of columns, or an R8 table";

/// `(target, sources) -> suggestion`: the call that declares the conversion of
/// the first of `sources` to `target`, for a type that the session declares:
/// the code of a package holds the conversions of its types.
fn conversion_to_declare(target: &str, sources: &[String]) -> Vec<Suggestion> {
    let (Some(source), true) = (sources.first(), target.starts_with("global::")) else {
        return Vec::new();
    };
    let given = match source.split_once(" of ") {
        Some(("vector", element)) => call("R8::vec", &[("", call(&format!("R8::{element}"), &[]))]),
        Some(_) => return Vec::new(),
        None if source.contains("::") => type_object(source),
        None => CallExpr::from(source.as_str()),
    };
    let from = function_literal(&[("x", None)], elided());
    vec![Suggestion::call(
        call(
            "R8::impl",
            &[
                ("", call("R8::From", &[("", given)])),
                ("target", type_object(target)),
                ("methods", CallExpr::record([("from", from)])),
            ],
        ),
        "declares one",
    )]
}

messages! {
    /// A name is not an item of an enum type of items.
    UnknownItem = "unknown_item" {
        /// The name given.
        name: String,
        /// The type's qualified name.
        type_name: String = "type",
    }
    |m, s| format!("`{}` is not an item of `{}`.", m.name, m.type_name);

    /// A dispatched call reads a stale type.
    TypeStaleDispatch = "type_stale_dispatch" {
        /// The type's qualified name.
        type_name: String = "type",
        /// The ancestor that changed.
        parent: String,
        /// The stale types between them, the type's parent first.
        through: Option<Vec<String>>,
    }
    |m, s| super::declaration::StaleNames {
        type_name: &m.type_name,
        changed: &m.parent,
        through: m.through.as_deref().unwrap_or_default(),
    }
    .text();

    /// A name is not a method of a trait.
    UnknownTraitMethod = "unknown_trait_method" {
        /// The name given.
        name: String,
        /// The trait's qualified name.
        trait_name: String = "fact",
    }
    |m, s| format!("`{}` is not a method of `{}`.", m.name, m.trait_name);

    /// An argument of a dispatched call has the class of an R8 value and is
    /// not one.
    ObjectAlteredDispatch = "object_altered_dispatch" {
        /// The trait's qualified name.
        trait_name: String,
        /// The method's name.
        method: String,
    }
    |m, s| not_a_value(
        &format!("An argument of the call of `{}` (method `{}`)", m.trait_name, m.method),
        s,
    );

    /// `r8method()` is given no generic, or a generic by an argument name.
    MethodGenericInvalid = "r8method_generic_invalid" {}
    |m, s| format!(
        "{} takes a generic, without an argument name, then the types of one of its methods: {}.",
        s.function("R8::method"),
        s.call(&call(
            "R8::method",
            &[("", variable("describe")), ("", type_object("GBM"))]
        ))
    );

    /// A declaration that a call reads is not registered, and its package does
    /// not load.
    FunctionPackageLoadFailed = "function_package_load_failed" {
        /// The declaration's qualified name, written as it is.
        key_text: String,
        /// The package.
        pkg: String,
        /// The host's message of the failed load, as the host words it.
        condition: String,
    }
    |m, s| format!(
        "`{}` is not registered, and its package `{}` does not load: {}",
        m.key_text, m.pkg, m.condition
    );

    /// `r8next_impl()` is called outside the body of an impl.
    NextImplOutsideImpl = "next_impl_outside_impl" {}
    |m, s| format!(
        "{} is called from the body of an impl that R8 registers: a method declared with {} or {}.",
        s.function("R8::next_impl"),
        s.function("R8::implement"),
        s.function("R8::impl")
    );

    /// `r8next_impl()` is called in the body of a From impl.
    NextImplOfFrom = "next_impl_of_from" {}
    |m, s| format!(
        "A From impl has no next impl; convert the value of an ancestor explicitly, as {}.",
        s.call(&call(
            "R8::convert",
            &[
                (
                    "",
                    call(
                        "R8::upcast",
                        &[("", variable("x")), ("", type_object("Parent"))]
                    )
                ),
                ("", type_object("Target")),
            ]
        ))
    );

    /// `r8next_impl()` continues an impl on a value of a type that is not
    /// its type or a descendant of it.
    NextImplNotDescendant = "next_impl_not_descendant" {
        /// The type of the impl.
        after: String,
        /// The value's type.
        type_name: String = "type",
    }
    |m, s| format!(
        "{} continues the impl for `{}` on a value of `{}`, which is neither `{}` nor one of its descendants.",
        s.function("R8::next_impl"),
        m.after,
        m.type_name,
        m.after
    );

    /// The impl that `r8next_impl()` continues left the registry during its
    /// call.
    NextImplUnregistered = "next_impl_unregistered" {
        /// The trait's qualified name.
        trait_name: String,
        /// The method.
        method: String,
        /// The types of the running impl.
        positions: Vec<String>,
    }
    |m, s| format!(
        "The impl of `{}` (method `{}`) for ({}) calls {}, and left the registry during its call: its package registered again without it.",
        m.trait_name,
        m.method,
        m.positions.join(", "),
        s.function("R8::next_impl"),
    ), suggests [format!(
        "call `{}()` again, which runs an impl that is registered",
        m.method
    )];

    /// A comparison of two R8 values of two types.
    ComparisonTypesDiffer = "comparison_types_differ" {
        /// The operator.
        op: String,
    }
    |m, s| format!("`{}` compares two values of one type.", m.op);

    /// An operator that R8 values do not take.
    OperatorOfValue = "operator_of_value" {
        /// The operator.
        op: String,
    }
    |m, s| format!(
        "`{}` is not defined for R8 values; `==` and `!=` compare them, and a type that implements PartialOrd orders them.",
        m.op
    );

    /// A generic has no method for the types of a call.
    GenericMethodMissing = "generic_method_missing" {
        /// The generic's method.
        method: String,
        /// The types or classes of the dispatched positions.
        positions: Vec<String>,
        /// The calls of `host_class()` of the declared classes of the same
        /// name ([`crate::compiled::Snapshot::classes_named`]).
        classes: Option<Vec<String>>,
    }
    |m, s| format!(
        "`{}` has no method for ({}){}.",
        m.method,
        m.positions.join(", "),
        of_classes(&m.classes)
    );

    /// A trait has no impl for the types of a call.
    ImplMissing = "impl_missing" {
        /// The trait's qualified name.
        trait_name: String,
        /// The types or classes of the dispatched positions.
        positions: Vec<String>,
        /// The calls of `host_class()` of the declared classes of the same
        /// name ([`crate::compiled::Snapshot::classes_named`]).
        classes: Option<Vec<String>>,
    }
    |m, s| format!(
        "`{}` has no impl for ({}){}.",
        m.trait_name,
        m.positions.join(", "),
        of_classes(&m.classes)
    );

    /// An impl found for a call does not apply to one of its arguments.
    ImplDoesNotApply = "impl_does_not_apply" {
        /// The trait's qualified name.
        trait_name: String,
        /// The types or classes of the impl's positions.
        positions: Vec<String>,
        /// The argument.
        arg: String,
        /// The argument's type.
        type_name: String = "type",
    }
    |m, s| format!(
        "The impl of `{}` for ({}) does not apply to `{}`, a value of `{}`.",
        m.trait_name,
        m.positions.join(", "),
        m.arg,
        m.type_name
    );

    /// A conversion finds no From impl for its source.
    FromImplMissing = "from_impl_missing" {
        /// The target's qualified name.
        target: String,
        /// The source's types or classes.
        sources: Vec<String>,
        /// The calls of `host_class()` of the declared classes of the same
        /// name ([`crate::compiled::Snapshot::classes_named`]).
        classes: Option<Vec<String>>,
    }
    |m, s| {
        let source = class_words(m.sources.first().map_or("another object", String::as_str));
        if m.target == RAVEN {
            format!("`x` must be {TO_RAVEN_TAKES}, not {source}.")
        } else {
            format!(
                "No conversion from {source} to `{}` is declared{}.",
                m.target,
                of_classes(&m.classes)
            )
        }
    }, suggests { conversion_to_declare(&m.target, &m.sources) };

    /// A call of a trait method finds two impls, each more specific in one
    /// dispatched position.
    DispatchAmbiguous = "dispatch_ambiguous" {
        /// The trait's qualified name.
        trait_name: String,
        /// The method.
        method: String,
        /// The type of the value at each dispatched position, none for a
        /// value of no R8 type.
        types: Vec<Option<String>>,
        /// Whether the call continues after a running impl.
        above: bool,
        /// The types of one impl.
        tuple: Vec<String>,
        /// The types of the other impl.
        other: Vec<String>,
        /// The types of an impl more specific than both; none for two impls
        /// for classes of one name that the call cannot tell apart.
        meet: Vec<String>,
    }
    |m, s| {
        let types: Vec<&str> = m
            .types
            .iter()
            .map(|t| t.as_deref().unwrap_or("a value of no R8 type"))
            .collect();
        format!(
            "The call of `{}` (method `{}`) on ({}) is ambiguous{}: the impls for ({}) and for ({}) {}; {}.",
            m.trait_name,
            m.method,
            types.join(", "),
            if m.above { " after the running impl" } else { "" },
            m.tuple.join(", "),
            m.other.join(", "),
            if m.meet.is_empty() {
                "are for classes of one name, whose package the object does not state"
            } else {
                "are each more specific in one position"
            },
            if m.above {
                format!(
                    "name the impl to continue to, as {}",
                    s.call(&call(
                        "R8::next_impl",
                        &[("", type_object("Type")), ("", elided())]
                    ))
                )
            } else if m.meet.is_empty() {
                "unload one of the packages that declare them".to_string()
            } else {
                format!("implement it for ({})", m.meet.join(", "))
            }
        )
    };

    /// An impl continues to the next impl, and none applies after it.
    NextImplMissing = "next_impl_missing" {
        /// The trait's qualified name.
        trait_name: String,
        /// The method.
        method: String,
        /// The types of the values of the call.
        types: Vec<String>,
        /// The types of the running impl, separated by `,`; none for the
        /// trait's default implementation.
        after: Option<String>,
    }
    |m, s| format!(
        "The impl of `{}` (method `{}`) for ({}) has no next impl: no impl after `{}` applies.",
        m.trait_name,
        m.method,
        m.types.join(", "),
        m.after
            .as_ref()
            .map_or_else(|| "the trait's default implementation".to_string(), |a| a.replace(',', ", "))
    );

    /// An impl names a dispatched argument twice.
    ImplArgumentTwice = "impl_argument_twice" {
        /// The generic or the trait method.
        label: String,
        /// Its dispatched arguments.
        dispatch: Vec<String>,
    }
    |m, s| format!(
        "`{}` dispatches on {}; each is named at most once.",
        m.label,
        in_backticks(&m.dispatch)
    );

    /// An impl names an argument that its generic does not dispatch on.
    ImplArgumentNotDispatched = "impl_argument_not_dispatched" {
        /// The generic or the trait method.
        label: String,
        /// Its dispatched arguments.
        dispatch: Vec<String>,
        /// The names that are none of them.
        bad: Vec<String>,
    }
    |m, s| format!(
        "`{}` dispatches on {}; `{}` is not one of them.",
        m.label,
        in_backticks(&m.dispatch),
        m.bad.join("`, `")
    );

    /// A dispatched position names a class whose objects a field type
    /// states (`crate::ir::dispatch::FIELD_TYPE_CLASSES`).
    DispatchedPositionFieldType = "dispatched_position_field_type" {
        /// The class.
        class: String,
    }
    |m, s| format!(
        "A dispatched position names the objects of `{}` by their field type: {}.",
        m.class,
        crate::ir::dispatch::field_type_class("r", &m.class).map_or("its field type", |c| c.position)
    );

    /// A dispatched position names a scalar type, where it names the kind of
    /// a vector by `type_vec()` of its element.
    DispatchedPositionScalar = "dispatched_position_scalar" {
        /// The field type that names the position.
        write: CodeToWrite,
    }
    |m, s| format!(
        "A dispatched position names the kind of an R object, which holds one value as a vector of one, so a scalar type names no position: write {}.",
        m.write.text(s)
    );

    /// A typed function is not registered.
    FunctionUnregistered = "function_unregistered" {
        /// The function's qualified name.
        key_text: String,
        /// The package that owns its namespace, `""` for none.
        pkg: String,
        /// Whether that package is loaded.
        loaded: bool,
    }
    |m, s| format!(
        "`{}()` is not registered{}.",
        m.key_text,
        if m.loaded {
            format!(
                ", and `{}` is loaded: its `.onLoad()` registers its declarations with R8::{}",
                m.pkg,
                s.function("R8::register")
            )
        } else {
            "; load the package that declares it".to_string()
        }
    );

    /// A typed function or generic is called whose name another declaration
    /// has taken. A function differs from it in more than its descriptions and
    /// its body, so that the call would check the other declaration's types and
    /// rules; a generic differs in the names, the order, or the defaults of its
    /// parameters, which the call would pass to the current method.
    FunctionDeclaredAgain = "function_declared_again" {
        /// The function's qualified name, or a generic's trait's.
        key_text: String,
        /// Whether it is a generic.
        generic: bool,
        /// The generic's method, where the trait's name is another.
        method: Option<String>,
    }
    |m, _s| {
        let changed = if m.generic {
            "other arguments or defaults"
        } else {
            "other arguments, another return type, or other rules"
        };
        let (of, given, one) = match &m.method {
            Some(method) => (
                format!("@{method}"),
                "the method of the trait that the last declaration returned",
                "this trait",
            ),
            None => (
                String::new(),
                "the function that the last declaration returned",
                "this one",
            ),
        };
        format!(
            "`{}{of}()` was declared again with {changed}, so this copy of it did not run. Call {given}, or declare {one} again under another name.",
            m.key_text
        )
    };

    /// The trait of a typed generic or of a call is not registered.
    TraitUnregistered = "trait_unregistered" {
        /// The trait's qualified name.
        trait_name: String,
        /// The method that the call names, where it names one.
        method: Option<String>,
        /// The code that names the trait declares into the trait's namespace.
        own: bool,
    }
    |m, s| format!(
        "`{}` is not a registered trait{}.",
        m.trait_name,
        m.method
            .as_ref()
            .map(|x| format!(" (method `{x}`)"))
            .unwrap_or_default()
    ),
    suggests [if m.own {
        let name = CallExpr::Text(short_name(&m.trait_name).to_string());
        let new_trait = call("R8::new_trait", &[("", name), ("methods", elided())]);
        Suggestion::call(new_trait, "declares it")
    } else {
        Suggestion::words("load the package that declares it")
    }];

    /// No package registered the body in Rust of a typed function, or of an
    /// impl whose package was unloaded after R8 registered it.
    RustBodyUnregistered = "rust_body_unregistered" {
        /// The function's qualified name, or the trait's for an impl.
        key_text: String,
        /// The package that owns its namespace, where one does.
        pkg: Option<String>,
        /// The impl's method, for an impl.
        method: Option<String>,
        /// The impl's types, as the key of their positions (`tuple_key()`),
        /// for an impl.
        tuple: Option<String>,
    }
    |m, s| format!(
        "The body of {} is in Rust, and {}.",
        match (&m.method, &m.tuple) {
            (Some(method), Some(tuple)) => format!(
                "the impl of `{}` (method `{method}`) for ({tuple})",
                m.key_text
            ),
            _ => format!("`{}()`", m.key_text),
        },
        match &m.pkg {
            Some(p) => format!("package '{p}' has not registered it; load the package again"),
            None => "no loaded package registers it; load the package that declares it".to_string(),
        }
    );

    /// The codec of a Rust-stored type is of an earlier declaration of the
    /// type than the registered one.
    CodecStale = "codec_stale" {
        /// The type's qualified name.
        type_name: String,
        /// The package that registered the codec, where R8 holds it.
        pkg: Option<String>,
    }
    |m, s| match &m.pkg {
        Some(p) => format!(
            "The codec of package '{p}' for `{t}` is of an earlier declaration of `{t}`; load the package again.",
            t = m.type_name
        ),
        None => format!(
            "The codec of `{t}` is of an earlier declaration of `{t}`; load its package again.",
            t = m.type_name
        ),
    };

    /// A package's compiled code returned an error. The record's code is the
    /// one that the compiled code returned, or `compiled_error` where it
    /// returned none.
    CompiledError = "compiled_error" {
        /// The compiled code's message, where it gives one.
        message: Option<String>,
        /// The compiled code's code, where it gives one.
        code: Option<String>,
    }
    |m, s| compiled_message(&m.message);

    /// A package's compiled code panicked. The record's code is `panic`.
    CompiledPanic = "compiled_panic" {
        /// The panic's message, where it gives one.
        message: Option<String>,
        /// The code that the compiled code returned, `panic`.
        code: Option<String>,
    }
    |m, s| match &m.message {
        Some(message) => format!(
            "the compiled code panicked, which is a defect of its package: {message}"
        ),
        None => "the compiled code panicked without a message, which is a defect of its package"
            .to_string(),
    };

    /// A package's compiled code returned one of R8's protocol signals
    /// ([`crate::abi::PROTOCOL_CODES`]) as its error: the signal directs the
    /// next call of the code that receives it, which returned it instead.
    ProtocolCodeUnhandled = "protocol_code_unhandled" {
        /// The protocol signal.
        code: String,
        /// The compiled code's message, where it gives one.
        message: Option<String>,
    }
    |m, s| format!(
        "The compiled code returned `{}`, a protocol signal of R8's C interface, as its error: {}.",
        m.code,
        compiled_message(&m.message).trim_end_matches('.')
    );

    /// A value's update is refused.
    UpdateRefused = "update_refused" {
        /// Why, as the core words it.
        message: String,
    }
    |m, s| format!("Cannot update the value: {}.", m.message),
    suggests [Suggestion::words(
        "make the value again from its data, with the declaration in this session",
    )];
}

/// Strings each in backticks, separated by `", "`; a pair of backticks for
/// none.
fn in_backticks(x: &[String]) -> String {
    if x.is_empty() {
        return "``".to_string();
    }
    x.iter()
        .map(|s| format!("`{s}`"))
        .collect::<Vec<_>>()
        .join(", ")
}

/// The message of a compiled error, or the sentence that it has none.
fn compiled_message(message: &Option<String>) -> String {
    message
        .clone()
        .unwrap_or_else(|| "the compiled code returned an error without a message".to_string())
}

/// The code of the record of the compiled error or panic `key`: the code that
/// the compiled code returned, or the key, `compiled_error` or
/// `compiled_panic`, where it returned none.
pub(super) fn compiled_code(key: &str, src: &dyn FactSource) -> Result<String, FactError> {
    Ok(<Option<String> as Fact>::read(src, "code")?.unwrap_or_else(|| key.to_string()))
}

/// `(code, message) -> Diagnostic`: the record of an error that a package's
/// compiled code returned with `code` and `message`, as `view.c`'s
/// `r8_compiled_abort()` raises it: `protocol_code_unhandled` for a protocol
/// signal of R8's C interface ([`crate::abi::PROTOCOL_CODES`]),
/// `compiled_panic` of the code `panic` for `panic`, and otherwise
/// `compiled_error` of the code `code`, or of the code `compiled_error` where
/// `code` is empty.
pub fn compiled_refusal(
    code: &str,
    message: &str,
    s: &dyn Syntax,
) -> crate::diagnostic::Diagnostic {
    let message = (!message.is_empty()).then(|| message.to_string());
    if crate::abi::PROTOCOL_CODES.contains(&code) {
        let code = code.to_string();
        return crate::diagnostic::Diagnostic::message(&ProtocolCodeUnhandled { code, message }, s);
    }
    let code = (!code.is_empty()).then(|| code.to_string());
    let mut d = if code.as_deref() == Some("panic") {
        crate::diagnostic::Diagnostic::message(
            &CompiledPanic {
                message,
                code: code.clone(),
            },
            s,
        )
    } else {
        crate::diagnostic::Diagnostic::message(
            &CompiledError {
                message,
                code: code.clone(),
            },
            s,
        )
    };
    if let Some(c) = code {
        d.code = c;
    }
    d
}

/// The sentence of `subject`, an object that has the class of an R8 value and
/// is not one, and how it arises.
pub fn not_a_value(subject: &str, s: &dyn Syntax) -> String {
    format!(
        "{subject} has the class of an R8 value and is not one: it is a list, as `{}`, copied attributes, and a write of its elements in C code give. Construct the value with its type.",
        s.function("base::dput")
    )
}

/// The first line of a print of an object that has the class of an R8 value
/// and is not one.
pub fn not_a_value_print(s: &dyn Syntax) -> String {
    not_a_value("This object", s)
}

//! The messages of dispatch: a call that names what its type does not hold, a
//! call on a value of a type declared against an earlier declaration of its
//! parent, a call that finds no method or impl, the next impl of an impl, and
//! an operator on R8 values.
//!
//! spec: R8/cleanup#typed-messages

use super::{messages, string_literal};
use crate::diagnostic::call::{call, type_object, variable};

messages! {
    /// A name is not an item of an enum type of items.
    UnknownItem = "unknown_item" {
        /// The name given.
        name: String,
        /// The type's qualified name.
        type_name: String = "type",
    }
    |m, s| format!("`{}` is not an item of `{}`.", m.name, m.type_name);

    /// A dispatched call reads a type declared against an earlier
    /// declaration of its parent.
    TypeStaleDispatch = "type_stale_dispatch" {
        /// The type's qualified name.
        type_name: String = "type",
        /// The parent's qualified name.
        parent: String,
    }
    |m, s| super::declaration::type_stale(&m.type_name, &m.parent);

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
    |m, s| format!(
        "An argument of the call of `{}` (method `{}`) has the class of an R8 value and is not one: it is a list, as `{}`, copied attributes, and a write of its elements in C code give. Construct the value with its type.",
        m.trait_name,
        m.method,
        s.function("base::dput")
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

    /// A typed function is not registered, and its package does not load.
    FunctionPackageLoadFailed = "function_package_load_failed" {
        /// The typed function's qualified name, written as it is.
        key_text: String,
        /// The package.
        pkg: String,
        /// The host's message of the failed load, as the host words it.
        condition: String,
    }
    |m, s| format!(
        "`{}()` is not registered, and its package `{}` does not load: {}",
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
    }
    |m, s| format!(
        "`{}` has no method for ({}).",
        m.method,
        m.positions.join(", ")
    );

    /// A trait has no impl for the types of a call.
    ImplMissing = "impl_missing" {
        /// The trait's qualified name.
        trait_name: String,
        /// The types or classes of the dispatched positions.
        positions: Vec<String>,
    }
    |m, s| format!(
        "`{}` has no impl for ({}).",
        m.trait_name,
        m.positions.join(", ")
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
    }
    |m, s| {
        let sources: Vec<String> = m.sources.iter().map(|x| string_literal(s, x)).collect();
        format!(
            "`{}` has no From impl for {}.",
            m.target,
            sources.join(", ")
        )
    };
}

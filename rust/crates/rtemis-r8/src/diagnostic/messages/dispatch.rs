//! The messages of dispatch: a call that names what its type does not hold,
//! and a call on a value of a type declared against an earlier declaration of
//! its parent.
//!
//! spec: R8/cleanup#typed-messages

use super::messages;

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
}

//! The messages of dispatch: a call that names what its type does not hold.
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
}

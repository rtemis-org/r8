//! The messages of R8's text objects.
//!
//! spec: R8/cleanup#typed-messages

use super::messages;

messages! {
    /// The text of an `r8_text` object differs from its plain copy, so its
    /// roles are dropped.
    TextRolesDropped = "warn_text_roles_dropped" {}
    |m, s| "The text of an `r8_text` object differs from its plain copy; its roles are dropped.".to_string();
}

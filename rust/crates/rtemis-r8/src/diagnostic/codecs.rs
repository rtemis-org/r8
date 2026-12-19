//! The faults of the codec of a Rust-stored enum whose state holds another
//! variant than the call expects, under the code `codec_variant`: a C service
//! of R8's interface returns the code and the message as its error, and the
//! read of a document and the change of a field raise the message, which ends
//! with the code.
//!
//! spec: R8/class-system#rust-impls-and-rust-stored-types-rtemis-r8-api

use crate::name::QualifiedName;

/// A state of the codec of a Rust-stored enum whose variant differs from the
/// one that the call expects. A variant that the codec names none of is
/// `None`, and the message writes it as the empty name.
pub enum VariantMismatch<'a> {
    /// `Built(found, expected)`: the codec built a state of the variant
    /// `found` for the variant `expected`.
    Built(Option<&'a str>, &'a str),
    /// The codec of an enum read a state of one variant from a document of
    /// another.
    Read {
        /// The enum's qualified name.
        type_name: &'a QualifiedName,
        /// The variant of the state.
        state: Option<&'a str>,
        /// The variant of the document.
        document: Option<&'a str>,
    },
    /// `Undeclared(type_name, variant)`: the codec of the enum `type_name`
    /// built a state of the variant `variant`, which the declaration of
    /// `type_name` does not hold.
    Undeclared(&'a QualifiedName, Option<&'a str>),
}

impl VariantMismatch<'_> {
    /// The code `codec_variant` and the message.
    pub fn fault(&self) -> (&'static str, String) {
        let or = |v: &Option<&str>| v.unwrap_or_default().to_string();
        let message = match self {
            VariantMismatch::Built(found, expected) => format!(
                "the codec built a state of the variant `{}` for the variant `{expected}`",
                or(found)
            ),
            VariantMismatch::Read {
                type_name: q,
                state,
                document,
            } => format!(
                "the codec of `{q}` read the variant `{}` from a document of the variant `{}`",
                or(state),
                or(document)
            ),
            VariantMismatch::Undeclared(q, variant) => format!(
                "the codec of `{q}` built a state of the variant `{}`, which `{q}` does not declare",
                or(variant)
            ),
        };
        ("codec_variant", message)
    }

    /// The message followed by its code in brackets, for a path that carries
    /// only text.
    pub fn text(&self) -> String {
        let (code, message) = self.fault();
        format!("{message} [{code}]")
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Each fault names the variants, and its text ends with the code.
    #[test]
    fn a_codec_variant_fault_names_the_variants() {
        let q = QualifiedName::parse("geo::Shape").unwrap();
        let built = VariantMismatch::Built(Some("Circle"), "Square");
        assert_eq!(
            built.text(),
            "the codec built a state of the variant `Circle` for the variant `Square` [codec_variant]"
        );
        let read = VariantMismatch::Read {
            type_name: &q,
            state: Some("Circle"),
            document: None,
        };
        assert_eq!(
            read.fault(),
            (
                "codec_variant",
                "the codec of `geo::Shape` read the variant `Circle` from a document of the variant ``".to_string()
            )
        );
        let undeclared = VariantMismatch::Undeclared(&q, Some("Hexagon"));
        assert_eq!(
            undeclared.fault().1,
            "the codec of `geo::Shape` built a state of the variant `Hexagon`, which `geo::Shape` does not declare"
        );
    }
}

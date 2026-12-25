//! The rules of names that r8's rule text reads: the words that R reserves
//! and those that Rust cannot escape, the predicate of a name that rule text
//! writes bare, and the predicate of a column's name.
//!
//! A name of a field, a variant, or a type follows rules 1 and 2, which
//! [`check_name`] checks: (1) it matches `[A-Za-z][A-Za-z0-9_]*`, and (2) it is
//! not an R reserved word ([`R_RESERVED`]) and not a word that Rust cannot
//! escape ([`RUST_UNESCAPABLE`]).

/// R reserved words, as `?Reserved` lists them; each fails as `x$word` or as
/// a formal argument.
pub const R_RESERVED: &[&str] = &[
    "if",
    "else",
    "repeat",
    "while",
    "function",
    "for",
    "in",
    "next",
    "break",
    "TRUE",
    "FALSE",
    "NULL",
    "Inf",
    "NaN",
    "NA",
    "NA_integer_",
    "NA_real_",
    "NA_character_",
    "NA_complex_",
];

/// Rust path keywords that have no raw-identifier form.
pub const RUST_UNESCAPABLE: &[&str] = &["self", "Self", "super", "crate"];

/// The words that r8's rule text reserves: a name among them is written in
/// backticks.
const R8_RESERVED: &[&str] = &[
    "true", "false", "missing", "nothing", "null", "na", "none", "if", "else", "in",
];

/// The words by which other languages write a missing or an absent value. r8's
/// text refuses each as a value and names its own word, `missing`.
const FOREIGN_MISSING: &[&str] = &["null", "na", "none", "NULL", "NA"];

/// Whether `word` is a word of another language for a missing or an absent
/// value (`FOREIGN_MISSING`).
pub(crate) fn is_foreign_missing(word: &str) -> bool {
    FOREIGN_MISSING.contains(&word)
}

/// The rule of [`check_name`] that a name breaks.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum NameErrorKind {
    /// Rule 1: the name does not match `[A-Za-z][A-Za-z0-9_]*`.
    Pattern,
    /// Rule 2: the name is an R reserved word ([`R_RESERVED`]) or a word that
    /// Rust cannot escape ([`RUST_UNESCAPABLE`]).
    Reserved,
}

/// Checks `name` against rules 1 and 2 of a name of a field, a variant, or a
/// type, in that order, and gives the rule it breaks. `rtemis_r8::name::Name`
/// and [`is_identifier`] read this one check.
pub fn check_name(name: &str) -> Result<(), NameErrorKind> {
    if !matches_pattern(name) {
        return Err(NameErrorKind::Pattern);
    }
    if R_RESERVED.contains(&name) || RUST_UNESCAPABLE.contains(&name) {
        return Err(NameErrorKind::Reserved);
    }
    Ok(())
}

/// Rule 1: `s` matches `[A-Za-z][A-Za-z0-9_]*`.
fn matches_pattern(s: &str) -> bool {
    let mut chars = s.chars();
    match chars.next() {
        Some(c) if c.is_ascii_alphabetic() => {}
        _ => return false,
    }
    chars.all(|c| c.is_ascii_alphanumeric() || c == '_')
}

/// `true` when `s` is an identifier of r8's rule text, which rule text writes
/// without backticks: a name that satisfies rules 1 and 2 of `rtemis_r8::name` and
/// is none of r8's reserved words (`R8_RESERVED`). Every other name of a
/// field or a column is written in backticks. r8's parser and the host-neutral
/// writer of rule text (`rtemis_r8::problem::Syntax::is_identifier`) read this
/// one predicate, so that a name has one spelling.
pub fn is_identifier(s: &str) -> bool {
    check_name(s).is_ok() && !R8_RESERVED.contains(&s)
}

/// Whether `s` is the name of a declared or an extra column of a table: not
/// empty, not beginning with `$`, which a document's members of its own take,
/// and without a control character. A column is data addressed by its name, so
/// the identifier rule of fields, variants, and types does not apply.
pub fn is_column_name(s: &str) -> bool {
    let b = s.as_bytes();
    // A name of printable ASCII, the common case, is read in one pass.
    let printable = b.iter().all(|c| (0x20..0x7F).contains(c));
    !b.is_empty() && b[0] != b'$' && (printable || !has_control(b))
}

/// Whether the UTF-8 text `b` holds a control character, Unicode's category
/// Cc as [`char::is_control`] gives it: a byte below 0x20, the byte 0x7F, or a
/// character of U+0080 to U+009F, which UTF-8 encodes as 0xC2 and then a byte
/// of 0x80 to 0x9F. In valid UTF-8, 0xC2 is a lead byte and never a
/// continuation byte, so each such pair is one of these characters; a
/// continuation byte of 0x80 to 0x9F after another lead byte, as in U+0880
/// (0xE0 0xA2 0x80), is part of no control character.
fn has_control(b: &[u8]) -> bool {
    b.iter().enumerate().any(|(i, &c)| {
        c < 0x20 || c == 0x7F || (c == 0xC2 && matches!(b.get(i + 1), Some(0x80..=0x9F)))
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    /// The scan of bytes refuses the control characters that
    /// `char::is_control` gives and accepts every other text: 0xC2 then 0x80
    /// to 0x9F is a control character, the same continuation bytes after
    /// another lead byte are not.
    #[test]
    fn a_column_name_holds_no_control_character_by_its_bytes() {
        for c in ['\u{0}', '\u{1f}', '\u{7f}', '\u{80}', '\u{85}', '\u{9f}'] {
            assert!(!is_column_name(&format!("a{c}b")), "{c:?}");
        }
        // U+00A0 (C2 A0), U+00C0 (C3 80), U+0100 (C4 80), U+0880 (E0 A2 80),
        // U+1080 (E1 82 80), and U+10080 (F0 90 82 80).
        for s in [
            "\u{a0}",
            "\u{c0}",
            "\u{100}",
            "\u{880}",
            "\u{1080}",
            "\u{10080}",
            "\u{3b1}\u{3b2}",
        ] {
            assert!(is_column_name(s), "{s:?}");
            assert!(!s.chars().any(char::is_control), "{s:?}");
        }
    }

    /// Each ASCII character, alone, first, inside, and last in a name and
    /// beside a letter of two bytes, is a column name exactly where the rule
    /// stated by characters accepts it.
    #[test]
    fn each_ascii_character_is_read_as_the_rule_states() {
        let rule =
            |s: &str| !s.is_empty() && !s.starts_with('$') && !s.chars().any(char::is_control);
        for c in (0u8..0x80).map(char::from) {
            for s in [
                c.to_string(),
                format!("{c}ab"),
                format!("a{c}b"),
                format!("ab{c}"),
                format!("\u{3b1}{c}"),
            ] {
                assert_eq!(is_column_name(&s), rule(&s), "{s:?}");
            }
        }
    }

    /// Each name breaks the first rule it fails, rule 1 before rule 2, and a
    /// name that follows both is accepted.
    #[test]
    fn check_name_gives_the_rule_a_name_breaks() {
        for ok in ["a", "x1", "kernel_width", "True", "true", "val", "Self_"] {
            assert_eq!(check_name(ok), Ok(()), "{ok}");
        }
        for no in ["", "1a", "_a", "a.b", "a b", "\u{3b1}", "a-b"] {
            assert_eq!(check_name(no), Err(NameErrorKind::Pattern), "{no}");
        }
        for no in [
            "if", "TRUE", "NA", "NA_real_", "function", "self", "Self", "super", "crate",
        ] {
            assert_eq!(check_name(no), Err(NameErrorKind::Reserved), "{no}");
        }
    }

    /// A name that rule text writes bare follows rules 1 and 2 and is none of
    /// r8's reserved words; every other name is written in backticks.
    #[test]
    fn an_identifier_follows_rules_1_and_2_and_is_no_reserved_word() {
        for ok in [
            "a",
            "sbp",
            "x1",
            "kernel_width",
            "True",
            "Null",
            "None",
            "val",
        ] {
            assert!(is_identifier(ok), "{ok}");
        }
        for no in [
            "", "1a", "_a", "a.b", "a b", "\u{3b1}", "if", "TRUE", "NA", "self", "crate", "true",
            "false", "missing", "nothing", "null", "na", "none", "else", "in",
        ] {
            assert!(!is_identifier(no), "{no}");
        }
    }
}

//! Names of R8 declarations and the rule they follow.
//!
//! Every name of a field, variant, type, trait, namespace, or tag member, and
//! every tag value, is an identifier that each host language can hold:
//!
//! 1. It matches `[A-Za-z][A-Za-z0-9_]*`.
//! 2. It is not an R reserved word, and not `self`, `Self`, `super`, or
//!    `crate`, which Rust cannot escape.
//! 3. A type, trait, or variant name is in addition not a reserved word of
//!    Rust, Python, or ECMAScript, since each becomes a class name in a host.
//!
//! [`Name`] enforces rules 1 and 2; [`is_host_keyword`] supplies rule 3, which
//! the declaration checks apply where a name becomes a class name. A field
//! name that is a keyword of one host keeps its name, and each binding escapes
//! it (`r#type` in Rust, `lambda_` in Python).
//!
//! Method names follow R's syntax instead, since a trait method is an R
//! generic: see [`MethodName`].

use std::fmt;

pub mod clean;
mod greek;
mod hangul;
mod transliteration;

use serde::{Deserialize, Deserializer, Serialize, Serializer};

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

/// Rust strict and reserved keywords of the 2024 edition.
pub const RUST_KEYWORDS: &[&str] = &[
    "as", "async", "await", "break", "const", "continue", "crate", "dyn", "else", "enum", "extern",
    "false", "fn", "for", "gen", "if", "impl", "in", "let", "loop", "match", "mod", "move", "mut",
    "pub", "ref", "return", "self", "Self", "static", "struct", "super", "trait", "true", "type",
    "unsafe", "use", "where", "while", "abstract", "become", "box", "do", "final", "macro",
    "override", "priv", "try", "typeof", "unsized", "virtual", "yield",
];

/// Python hard keywords (`keyword.kwlist`, Python 3.15).
pub const PYTHON_KEYWORDS: &[&str] = &[
    "False", "None", "True", "and", "as", "assert", "async", "await", "break", "class", "continue",
    "def", "del", "elif", "else", "except", "finally", "for", "from", "global", "if", "import",
    "in", "is", "lambda", "nonlocal", "not", "or", "pass", "raise", "return", "try", "while",
    "with", "yield",
];

/// ECMAScript reserved words, including those reserved in strict mode.
pub const ECMASCRIPT_RESERVED: &[&str] = &[
    "await",
    "break",
    "case",
    "catch",
    "class",
    "const",
    "continue",
    "debugger",
    "default",
    "delete",
    "do",
    "else",
    "enum",
    "export",
    "extends",
    "false",
    "finally",
    "for",
    "function",
    "if",
    "implements",
    "import",
    "in",
    "instanceof",
    "interface",
    "let",
    "new",
    "null",
    "package",
    "private",
    "protected",
    "public",
    "return",
    "static",
    "super",
    "switch",
    "this",
    "throw",
    "true",
    "try",
    "typeof",
    "var",
    "void",
    "while",
    "with",
    "yield",
];

/// Why a string is not a valid name.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum NameError {
    /// Empty, or a character outside `[A-Za-z0-9_]`, or a first character
    /// that is not a letter.
    Pattern(String),
    /// An R reserved word or an unescapable Rust keyword.
    Reserved(String),
    /// A qualified name without exactly one `::` separator.
    Qualified(String),
    /// A method name that is not a syntactic R name.
    Method(String),
    /// A column name that is empty, begins with `$`, or holds a control
    /// character.
    Column(String),
}

impl fmt::Display for NameError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            NameError::Pattern(s) => write!(
                f,
                "`{s}` is not a valid name: a name starts with a letter and holds only letters, digits, and underscores"
            ),
            NameError::Reserved(s) => write!(
                f,
                "`{s}` is a reserved word in R or Rust; choose another name"
            ),
            NameError::Qualified(s) => write!(
                f,
                "`{s}` is not a qualified name of the form `namespace::Name`"
            ),
            NameError::Method(s) => write!(
                f,
                "`{s}` is not a valid method name: use a syntactic R name, optionally ending in `<-`"
            ),
            NameError::Column(s) => write!(f, "{}", column_name_text(s)),
        }
    }
}

impl std::error::Error for NameError {}

impl NameError {
    /// The code `type_name_invalid` and the message, for a type's name that
    /// the binding reports as a code and a message.
    pub fn type_fault(self) -> (&'static str, String) {
        ("type_name_invalid", self.to_string())
    }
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

/// The message of a name `s` that is not a column name.
pub fn column_name_text(s: &str) -> String {
    format!(
        "`{}` is not a name of a column: a name is not empty, does not begin with `$`, and holds no control character",
        s.escape_debug()
    )
}

fn matches_pattern(s: &str) -> bool {
    let mut chars = s.chars();
    match chars.next() {
        Some(c) if c.is_ascii_alphabetic() => {}
        _ => return false,
    }
    chars.all(|c| c.is_ascii_alphanumeric() || c == '_')
}

/// `true` when `s` is one of the words of rule 2: an R reserved word, or a
/// word that Rust cannot escape.
fn is_reserved(s: &str) -> bool {
    R_RESERVED.contains(&s) || RUST_UNESCAPABLE.contains(&s)
}

/// The words that r8's rule text reserves: a name among them is written in
/// backticks.
pub(crate) const R8_RESERVED: &[&str] = &["true", "false", "null", "if", "else", "in", "val"];

/// `true` when `s` is an identifier of r8's rule text, which rule text writes
/// without backticks: a name that satisfies rules 1 and 2 ([`Name::new`]) and
/// is none of r8's reserved words ([`R8_RESERVED`]). Every other name of a
/// field or a column is written in backticks. r8's parser and the host-neutral
/// writer of rule text ([`crate::problem::Syntax::is_identifier`]) read this
/// one predicate, so that a name has one spelling.
/// spec: R8/cleanup#aggregates-if-val-and--in-r8s-rule-text
pub fn is_identifier(s: &str) -> bool {
    matches_pattern(s) && !is_reserved(s) && !R8_RESERVED.contains(&s)
}

/// `true` when `s` is a reserved word of Rust, Python, or ECMAScript (rule 3).
pub fn is_host_keyword(s: &str) -> bool {
    RUST_KEYWORDS.contains(&s) || PYTHON_KEYWORDS.contains(&s) || ECMASCRIPT_RESERVED.contains(&s)
}

/// A name that satisfies rules 1 and 2.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct Name(Box<str>);

impl Name {
    /// Checks `s` against rules 1 and 2.
    pub fn new(s: impl Into<String>) -> Result<Self, NameError> {
        let s = s.into();
        if !matches_pattern(&s) {
            return Err(NameError::Pattern(s));
        }
        if is_reserved(&s) {
            return Err(NameError::Reserved(s));
        }
        Ok(Name(s.into_boxed_str()))
    }

    /// Checks `s` as the name of a column of a table ([`is_column_name`]).
    pub fn column(s: impl Into<String>) -> Result<Self, NameError> {
        let s = s.into();
        if !is_column_name(&s) {
            return Err(NameError::Column(s));
        }
        Ok(Name(s.into_boxed_str()))
    }

    /// The name as text.
    pub fn as_str(&self) -> &str {
        &self.0
    }
}

impl fmt::Display for Name {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(&self.0)
    }
}

impl Serialize for Name {
    fn serialize<S: Serializer>(&self, s: S) -> Result<S::Ok, S::Error> {
        s.serialize_str(&self.0)
    }
}

impl<'de> Deserialize<'de> for Name {
    fn deserialize<D: Deserializer<'de>>(d: D) -> Result<Self, D::Error> {
        let s = String::deserialize(d)?;
        Name::new(s).map_err(serde::de::Error::custom)
    }
}

/// A type's or trait's identity in every host, `namespace::Name`.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct QualifiedName {
    /// The namespace.
    pub namespace: Name,
    /// The name within the namespace.
    pub name: Name,
}

impl QualifiedName {
    /// The qualified name `namespace::name`.
    pub fn new(namespace: Name, name: Name) -> Self {
        QualifiedName { namespace, name }
    }

    /// Parses `namespace::Name`; both parts follow rules 1 and 2.
    pub fn parse(s: &str) -> Result<Self, NameError> {
        let mut parts = s.split("::");
        match (parts.next(), parts.next(), parts.next()) {
            (Some(ns), Some(name), None) => Ok(QualifiedName {
                namespace: Name::new(ns)?,
                name: Name::new(name)?,
            }),
            _ => Err(NameError::Qualified(s.to_string())),
        }
    }
}

impl fmt::Display for QualifiedName {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}::{}", self.namespace, self.name)
    }
}

impl Serialize for QualifiedName {
    fn serialize<S: Serializer>(&self, s: S) -> Result<S::Ok, S::Error> {
        s.collect_str(self)
    }
}

impl<'de> Deserialize<'de> for QualifiedName {
    fn deserialize<D: Deserializer<'de>>(d: D) -> Result<Self, D::Error> {
        let s = String::deserialize(d)?;
        QualifiedName::parse(&s).map_err(serde::de::Error::custom)
    }
}

/// A trait method's name: a syntactic R name that is not reserved, optionally
/// ending in `<-` for a replacement method, or `[`.
///
/// Each binding names the method by its host identifier
/// ([`MethodName::host_identifier`]): periods become underscores
/// (`as.data.frame` becomes `as_data_frame`), and a replacement method `f<-`,
/// which returns a new value, becomes `with_f`.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct MethodName(Box<str>);

impl MethodName {
    /// A method name: a name, `...`, or an R function name.
    pub fn new(s: impl Into<String>) -> Result<Self, NameError> {
        let s = s.into();
        if s == "[" {
            return Ok(MethodName(s.into_boxed_str()));
        }
        let base = s.strip_suffix("<-").unwrap_or(&s);
        if !is_syntactic_r_name(base) {
            return Err(NameError::Method(s));
        }
        Ok(MethodName(s.into_boxed_str()))
    }

    /// The name as text.
    pub fn as_str(&self) -> &str {
        &self.0
    }

    /// `true` for a replacement method, whose name ends in `<-`.
    pub fn is_replacement(&self) -> bool {
        self.0.ends_with("<-")
    }

    /// The identifier that names the method in the bindings other than R:
    /// periods become underscores, and a replacement method `f<-` becomes
    /// `with_f` (`labels<-` is `with_labels`, `row.names<-` is
    /// `with_row_names`); `[` keeps its name.
    pub fn host_identifier(&self) -> String {
        match self.0.strip_suffix("<-") {
            Some(base) => format!("with_{}", base.replace('.', "_")),
            None => self.0.replace('.', "_"),
        }
    }
}

impl fmt::Display for MethodName {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(&self.0)
    }
}

impl Serialize for MethodName {
    fn serialize<S: Serializer>(&self, s: S) -> Result<S::Ok, S::Error> {
        s.serialize_str(&self.0)
    }
}

impl<'de> Deserialize<'de> for MethodName {
    fn deserialize<D: Deserializer<'de>>(d: D) -> Result<Self, D::Error> {
        let s = String::deserialize(d)?;
        MethodName::new(s).map_err(serde::de::Error::custom)
    }
}

#[cfg(feature = "schema")]
mod schema {
    //! JSON Schemas of the name types: the pattern of rule 1 and the reserved
    //! words of rule 2, so a schema validator rejects what [`Name::new()`]
    //! rejects. Rule 3 depends on the declaration a name is used in and is
    //! left to the declaration checks.

    use std::borrow::Cow;

    use schemars::{JsonSchema, Schema, SchemaGenerator, json_schema};

    use super::{MethodName, Name, QualifiedName, R_RESERVED, RUST_UNESCAPABLE};

    fn reserved_words() -> Vec<&'static str> {
        R_RESERVED.iter().chain(RUST_UNESCAPABLE).copied().collect()
    }

    impl JsonSchema for Name {
        fn schema_name() -> Cow<'static, str> {
            "Name".into()
        }

        fn json_schema(_: &mut SchemaGenerator) -> Schema {
            json_schema!({
                "description": "A name: a letter followed by letters, digits, and underscores; not an R reserved word or `self`, `Self`, `super`, or `crate`.",
                "type": "string",
                "pattern": "^[A-Za-z][A-Za-z0-9_]*$",
                "not": {"enum": reserved_words()}
            })
        }
    }

    impl JsonSchema for QualifiedName {
        fn schema_name() -> Cow<'static, str> {
            "QualifiedName".into()
        }

        fn json_schema(_: &mut SchemaGenerator) -> Schema {
            let word = reserved_words().join("|");
            json_schema!({
                "description": "A qualified name, `namespace::Name`; both parts are names.",
                "type": "string",
                "pattern": "^[A-Za-z][A-Za-z0-9_]*::[A-Za-z][A-Za-z0-9_]*$",
                "not": {"pattern": format!("^({word})::|::({word})$")}
            })
        }
    }

    impl JsonSchema for MethodName {
        fn schema_name() -> Cow<'static, str> {
            "MethodName".into()
        }

        fn json_schema(_: &mut SchemaGenerator) -> Schema {
            let word = super::R_RESERVED.join("|");
            json_schema!({
                "description": "A method name: a syntactic R name that is not reserved, optionally ending in `<-`, or `[`.",
                "type": "string",
                "anyOf": [
                    {"const": "["},
                    {"pattern": "^([A-Za-z][._A-Za-z0-9]*|[.]([._A-Za-z][._A-Za-z0-9]*)?)(<-)?$"}
                ],
                "not": {"pattern": format!("^({word})(<-)?$")}
            })
        }
    }
}

/// `true` when `s` is a syntactic R name (`make.names()` leaves it unchanged)
/// and not a reserved word. Restricted to ASCII.
pub fn is_syntactic_r_name(s: &str) -> bool {
    if s.is_empty() || R_RESERVED.contains(&s) {
        return false;
    }
    let bytes = s.as_bytes();
    let valid_char = |c: u8| c.is_ascii_alphanumeric() || c == b'.' || c == b'_';
    if !bytes.iter().all(|&c| valid_char(c)) {
        return false;
    }
    match bytes[0] {
        c if c.is_ascii_alphabetic() => true,
        b'.' => !matches!(bytes.get(1), Some(c) if c.is_ascii_digit()),
        _ => false,
    }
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

    #[test]
    fn host_identifiers_map_periods_and_replacement_methods() {
        let id = |s: &str| MethodName::new(s).unwrap().host_identifier();
        assert_eq!(id("as.data.frame"), "as_data_frame");
        assert_eq!(id("labels<-"), "with_labels");
        assert_eq!(id("row.names<-"), "with_row_names");
        assert_eq!(id("fit"), "fit");
        assert_eq!(id("["), "[");
    }

    #[test]
    fn names_follow_the_pattern() {
        for ok in [
            "cost",
            "Svm",
            "mtry",
            "x1",
            "kernel_width",
            "lambda",
            "type",
        ] {
            assert!(Name::new(ok).is_ok(), "{ok}");
        }
        for bad in ["", "1x", "_x", "x.y", "x-y", "ç", "x y"] {
            assert!(
                matches!(Name::new(bad), Err(NameError::Pattern(_))),
                "{bad}"
            );
        }
    }

    #[test]
    fn reserved_words_abort() {
        for bad in [
            "if",
            "in",
            "NULL",
            "TRUE",
            "NA_complex_",
            "self",
            "Self",
            "super",
            "crate",
        ] {
            assert!(
                matches!(Name::new(bad), Err(NameError::Reserved(_))),
                "{bad}"
            );
        }
    }

    #[test]
    fn identifiers_follow_rules_one_and_two_outside_r8s_reserved_words() {
        for ok in ["age", "Sepal_Length", "x1", "lambda", "value", "True", "na"] {
            assert!(is_identifier(ok), "{ok}");
        }
        for bad in [
            "",
            "Sepal.Length",
            "Age (years)",
            "_x",
            "1x",
            ".x",
            "if",
            "TRUE",
            "self",
            "\u{e9}t\u{e9}",
            "true",
            "false",
            "null",
            "in",
            "val",
        ] {
            assert!(!is_identifier(bad), "{bad}");
        }
    }

    #[test]
    fn host_keywords_are_detected_case_sensitively() {
        for kw in [
            "type", "match", "lambda", "class", "None", "True", "function", "gen",
        ] {
            assert!(is_host_keyword(kw), "{kw}");
        }
        for ok in ["Type", "none", "Rbf", "Linear", "cost"] {
            assert!(!is_host_keyword(ok), "{ok}");
        }
    }

    #[test]
    fn qualified_names_parse_and_print() {
        let q = QualifiedName::parse("rtemis::Svm").unwrap();
        assert_eq!(q.namespace.as_str(), "rtemis");
        assert_eq!(q.to_string(), "rtemis::Svm");
        for bad in ["Svm", "a::b::c", "rtemis.ml::Svm", "::Svm"] {
            assert!(QualifiedName::parse(bad).is_err(), "{bad}");
        }
    }

    #[test]
    fn method_names_follow_r_syntax() {
        for ok in [
            "fit",
            "labels<-",
            "as.data.frame",
            ".hidden",
            "[",
            "summary",
        ] {
            assert!(MethodName::new(ok).is_ok(), "{ok}");
        }
        for bad in ["", "1fit", ".1x", "if", "a-b", "<-", "$"] {
            assert!(MethodName::new(bad).is_err(), "{bad}");
        }
        assert!(MethodName::new("labels<-").unwrap().is_replacement());
    }
}

/// The key of `name` for a comparison that ignores case and accents: its
/// canonical decomposition without combining marks, a Hangul syllable kept
/// whole (conjoining letters composed into it), then Unicode's full case
/// folding, so that `Σ`, `σ`, and `ς` are `σ`, `ß` is `ss`, and `ΗΛΙΚΙΑ` and
/// `Ηλικία` have one key. A name of ASCII is its lowercase.
///
/// spec: R8/io#cleaning-names
pub fn folded(name: &str) -> String {
    use unicode_normalization::char::{decompose_canonical, is_combining_mark};
    if name.is_ascii() {
        return name.to_ascii_lowercase();
    }
    let chars: Vec<char> = name.chars().collect();
    let mut base: Vec<char> = Vec::with_capacity(chars.len());
    let mut i = 0;
    while i < chars.len() {
        if hangul::syllable(chars[i]).is_some() {
            base.push(chars[i]);
            i += 1;
        } else if let Some((y, k)) = hangul::conjoined(&chars[i..]) {
            base.push(y.char());
            i += k;
        } else {
            decompose_canonical(chars[i], |d| {
                if !is_combining_mark(d) {
                    base.push(d);
                }
            });
            i += 1;
        }
    }
    let mut out = String::with_capacity(name.len());
    for c in base {
        match transliteration::FOLD.binary_search_by(|(k, _)| k.cmp(&c)) {
            Ok(i) => out.push_str(transliteration::FOLD[i].1),
            Err(_) => out.extend(c.to_lowercase()),
        }
    }
    out
}

/// The candidate nearest to `name`: the first whose key ([`folded()`]) equals
/// the key of `name`, a name that differs in case or accents alone; otherwise
/// the nearest by edit distance between the keys (Levenshtein, in characters),
/// when it is within one edit, or two for a name of six characters or more,
/// and the edits are fewer than the characters of the shorter of the two keys,
/// so that no name of one character is near another; the first of equally near
/// candidates.
///
/// spec: R8/io#cleaning-names
pub fn nearest<'a>(name: &str, candidates: impl IntoIterator<Item = &'a str>) -> Option<&'a str> {
    let keyed: Vec<(&'a str, String)> = candidates
        .into_iter()
        .filter(|&c| c != name)
        .map(|c| (c, folded(c)))
        .collect();
    nearest_keyed(name, &keyed)
}

/// [`nearest()`] over candidates paired with their keys ([`folded()`]), so that
/// a search of several names folds the candidates once. A candidate equal to
/// `name` is skipped.
pub fn nearest_keyed<'a>(name: &str, keyed: &[(&'a str, String)]) -> Option<&'a str> {
    fn distance(a: &[char], b: &str) -> usize {
        let mut row: Vec<usize> = (0..=a.len()).collect();
        for (i, cb) in b.chars().enumerate() {
            let mut prev = row[0];
            row[0] = i + 1;
            for (j, &ca) in a.iter().enumerate() {
                let next = (prev + usize::from(ca != cb))
                    .min(row[j] + 1)
                    .min(row[j + 1] + 1);
                prev = row[j + 1];
                row[j + 1] = next;
            }
        }
        row[a.len()]
    }
    let key = folded(name);
    let candidates = keyed.iter().filter(|(c, _)| *c != name);
    if let Some(&(c, _)) = candidates.clone().find(|(_, k)| *k == key) {
        return Some(c);
    }
    let chars: Vec<char> = key.chars().collect();
    let length = chars.len();
    let limit = if length >= 6 { 2 } else { 1 };
    // The edit distance is at least the difference of the lengths, so a key
    // whose length differs by more than `limit` is never near.
    candidates
        .filter_map(|(c, k)| {
            let n = k.chars().count();
            (n.abs_diff(length) <= limit).then(|| (distance(&chars, k), *c, n))
        })
        .filter(|&(d, _, n)| d <= limit && d < length.min(n))
        .min_by_key(|&(d, _, _)| d)
        .map(|(_, c, _)| c)
}

/// The clause of a suggestion of the name `near` for the name `given`
/// ([`nearest()`]): that the two write the same text in another Unicode
/// normalization form, where they print alike, and otherwise that `near` is
/// nearest.
pub fn nearest_clause(given: &str, near: &str) -> &'static str {
    use unicode_normalization::UnicodeNormalization;
    if given != near && given.nfc().eq(near.nfc()) {
        "whose name is the same text in another Unicode normalization form"
    } else {
        "whose name is nearest"
    }
}

#[cfg(test)]
mod nearest_tests {
    use super::nearest;

    #[test]
    fn nearest_within_the_limit() {
        assert_eq!(nearest("hj", ["lo", "hi", "values"]), Some("hi"));
        assert_eq!(nearest("valeus", ["lo", "hi", "values"]), Some("values"));
        assert_eq!(nearest("mean", ["min", "max"]), None);
        assert_eq!(nearest("sum", ["sum"]), None);
    }

    #[test]
    fn a_name_of_one_character_is_near_no_other() {
        assert_eq!(nearest("k", ["z", "a"]), None);
        assert_eq!(nearest("z", ["k", "a"]), None);
        assert_eq!(nearest("ab", ["a", "b"]), None);
        assert_eq!(nearest("a", ["ab"]), None);
        assert_eq!(nearest("id", ["ix", "a"]), Some("ix"));
    }

    #[test]
    fn a_name_in_another_case_or_without_its_accents_is_nearest() {
        use super::folded;
        assert_eq!(folded("ΗΛΙΚΙΑ"), folded("Ηλικία"));
        assert_eq!(folded("ΟΔΟΣ"), folded("οδός"));
        assert_eq!(folded("οδοσ"), folded("οδος"));
        assert_eq!(folded("Straße"), "strasse");
        assert_eq!(folded("Ηλικ\u{03b9}\u{0301}α"), folded("Ηλικία"));
        assert_eq!(folded("혈압"), "혈압");
        assert_eq!(folded("\u{1112}\u{1167}\u{11af}"), "혈");
        assert_eq!(nearest("ηλικια", ["Βάρος", "ΗΛΙΚΙΑ"]), Some("ΗΛΙΚΙΑ"));
        assert_eq!(nearest("AGE", ["sex", "age"]), Some("age"));
        assert_eq!(nearest("ηλικα", ["Ηλικία", "Βάρος"]), Some("Ηλικία"));
    }

    #[test]
    fn the_clause_states_a_name_in_another_normalization_form() {
        use super::nearest_clause;
        assert_eq!(
            nearest_clause("Ηλικ\u{03b9}\u{0301}α", "Ηλικία"),
            "whose name is the same text in another Unicode normalization form"
        );
        assert_eq!(nearest_clause("ηλικια", "Ηλικία"), "whose name is nearest");
    }
}

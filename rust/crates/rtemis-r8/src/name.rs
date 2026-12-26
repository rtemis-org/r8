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

use rtemis_r8_parser::{NameErrorKind, check_name};
pub use rtemis_r8_parser::{R_RESERVED, RUST_UNESCAPABLE, is_column_name, is_identifier};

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
#[non_exhaustive]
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

/// The message of a name `s` that is not a column name.
pub fn column_name_text(s: &str) -> String {
    format!(
        "the name of a column must not be empty, begin with `$`, or hold a control character, as `{}` does",
        s.escape_debug()
    )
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
        match check_name(&s) {
            Ok(()) => Ok(Name(s.into_boxed_str())),
            Err(NameErrorKind::Pattern) => Err(NameError::Pattern(s)),
            Err(NameErrorKind::Reserved) => Err(NameError::Reserved(s)),
        }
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
        for ok in ["age", "Sepal_Length", "x1", "lambda", "value", "True"] {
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
            "missing",
            "nothing",
            "na",
            "self",
            "\u{e9}t\u{e9}",
            "true",
            "false",
            "null",
            "in",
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
/// the nearest by edit distance between the keys (in characters: one added, left
/// out, or replaced, or two neighbors swapped), when it is within one edit, or two for a name of six characters or more,
/// and the edits are fewer than the characters of the shorter of the two keys,
/// so that no name of one character is near another; the first of equally near
/// candidates.
pub fn nearest<'a>(name: &str, candidates: impl IntoIterator<Item = &'a str>) -> Option<&'a str> {
    let keyed: Vec<(&'a str, String)> = candidates
        .into_iter()
        .filter(|&c| c != name)
        .map(|c| (c, folded(c)))
        .collect();
    nearest_keyed(name, &keyed)
}

/// The column of `columns` nearest to `name`: that of [`nearest()`], and otherwise the one
/// that shares the longest beginning with `name`, where it is alone and one name begins the
/// other (`bill_len` and `bill_length`, `glu` and `glucose`), or both begin with the same two
/// words (`body_mass_g` and `body_mass_kg`), by their keys ([`folded()`]). The beginning has
/// three characters or more, and four where `name` goes on with letters after the column.
pub fn nearest_column<'a>(
    name: &str,
    columns: impl IntoIterator<Item = &'a str>,
) -> Option<&'a str> {
    let columns = columns.into_iter().filter(|&c| c != name);
    let keyed: Vec<(&'a str, String)> = columns.map(|c| (c, folded(c))).collect();
    if let Some(near) = nearest_keyed(name, &keyed) {
        return Some(near);
    }
    let key = folded(name);
    let is_apart = |c: char| !c.is_alphanumeric();
    let mut best = (0, None);
    for (column, k) in &keyed {
        let both = key.char_indices().zip(k.chars());
        let same = both.take_while(|((_, a), b)| a == b).last();
        let shared = same.map_or(0, |((i, c), _)| i + c.len_utf8());
        if shared < best.0.max(3) {
            continue;
        }
        let begins = shared == key.len()
            || shared == k.len() && (shared > 3 || key[shared..].starts_with(is_apart));
        let words = key[..shared].split(is_apart).filter(|w| !w.is_empty());
        let is_word_end = key[..shared].ends_with(is_apart);
        if begins || words.count() > if is_word_end { 1 } else { 2 } {
            best = (shared, (shared > best.0).then_some(*column));
        }
    }
    best.1
}

/// The edits from the characters `a` to the text `b`: one added, left out, or
/// replaced, or two neighbors swapped.
fn distance(a: &[char], b: &str) -> usize {
    // The rows of the character before the last, of the last, and of this one.
    let mut earlier = vec![0; a.len() + 1];
    let mut last: Vec<usize> = (0..=a.len()).collect();
    let mut row = earlier.clone();
    let mut before = None;
    for (i, cb) in b.chars().enumerate() {
        row[0] = i + 1;
        for (j, &ca) in a.iter().enumerate() {
            row[j + 1] = (last[j] + usize::from(ca != cb))
                .min(row[j] + 1)
                .min(last[j + 1] + 1);
            if j > 0 && before == Some(ca) && a[j - 1] == cb {
                row[j + 1] = row[j + 1].min(earlier[j - 1] + 1);
            }
        }
        before = Some(cb);
        std::mem::swap(&mut earlier, &mut last);
        std::mem::swap(&mut last, &mut row);
    }
    last[a.len()]
}

/// Whether one edit of [`nearest()`] gives `b` from `a`, or their keys are equal.
pub fn is_one_edit(a: &str, b: &str) -> bool {
    distance(&folded(a).chars().collect::<Vec<_>>(), &folded(b)) <= 1
}

/// [`nearest()`] over candidates paired with their keys ([`folded()`]), so that
/// a search of several names folds the candidates once. A candidate equal to
/// `name` is skipped.
pub fn nearest_keyed<'a>(name: &str, keyed: &[(&'a str, String)]) -> Option<&'a str> {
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

/// The candidates that share a whole word with `name`, in their order, where `_`
/// separates the words and case and accents are left out ([`folded()`]): `read`
/// and `read_file` share one with `read_table`. For a name that [`nearest()`]
/// finds no typing error in.
pub fn sharing_word<'a>(name: &str, candidates: impl IntoIterator<Item = &'a str>) -> Vec<&'a str> {
    let key = folded(name);
    let words: Vec<&str> = key.split('_').filter(|w| !w.is_empty()).collect();
    let shares = |c: &&str| folded(c).split('_').any(|w| words.contains(&w));
    candidates.into_iter().filter(shares).collect()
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
    use super::{is_one_edit, nearest, nearest_column, sharing_word};

    #[test]
    fn a_column_is_near_by_its_beginning() {
        let of = |name: &str, columns: &[&'static str]| nearest_column(name, columns.to_vec());
        let bill = ["bill_len", "bill_dep", "year"];
        assert_eq!(of("bill_length", &bill), Some("bill_len"));
        assert_eq!(of("Bill_Length_mm", &bill), Some("bill_len"));
        assert_eq!(of("glu", &["id", "glucose"]), Some("glucose"));
        assert_eq!(of("age_at_visit", &["id", "age"]), Some("age"));
        assert_eq!(
            of("body_mass_pounds", &["body_mass_g"]),
            Some("body_mass_g")
        );
        // Two columns are equally near, one word is shared, or the beginning is short.
        for (name, columns) in [
            ("bill", &bill[..]),
            ("bill_width", &bill),
            ("patient_name", &["patient_id"]),
            ("body_mask", &["body_mass_index"]),
            ("agent", &["age"]),
            ("id_number", &["id"]),
        ] {
            assert_eq!(of(name, columns), None, "{name}");
        }
        assert_eq!(of("crpp", &["crp", "crpp_max"]), Some("crp"));
    }

    /// Two neighbors that are swapped are one edit, which a short name may have.
    #[test]
    fn a_swap_of_neighbors_is_one_edit() {
        assert_eq!(nearest("cpr", ["age", "crp"]), Some("crp"));
        assert_eq!(nearest("fitler", ["filter"]), Some("filter"));
        assert_eq!(nearest("ietms", ["items"]), Some("items"));
        assert_eq!(nearest("rcp", ["crpx"]), None);
        assert_eq!(nearest("pcr", ["crp"]), None);
        assert!(is_one_edit("fitler", "filter") && !is_one_edit("dropna", "drop"));
        // The nearer of two, by one edit against two.
        assert_eq!(nearest("valeus", ["valves", "values"]), Some("values"));
    }

    #[test]
    fn a_name_shares_whole_words() {
        let all = ["read_table", "set", "write_table"];
        assert_eq!(sharing_word("read", all), ["read_table"]);
        assert_eq!(sharing_word("Read_file", all), ["read_table"]);
        assert_eq!(sharing_word("table", all), ["read_table", "write_table"]);
        assert_eq!(sharing_word("reader", all), [""; 0]);
        assert_eq!(sharing_word("_", all), [""; 0]);
    }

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

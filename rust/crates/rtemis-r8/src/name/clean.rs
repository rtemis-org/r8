//! Clean names: identifiers made from the names of a table's columns, in one of
//! six styles.
//!
//! A name is split into words and joined again in the style. Letters of the Latin
//! script are written in ASCII by one table in every host and locale
//! (`name::transliteration`, after ICAO Doc 9303 for `ä`, `ö`, `ü`, `å`, `æ`,
//! `ø`, `œ`, `ß`, `þ`, `ð`, `đ`, `ł`, `ı`, `ħ`, `ŀ`, `ŋ`, and `ŧ`, and every other
//! diacritic stripped after the compatibility decomposition); a letter of
//! another script is dropped. `%`, `#`, `&`, and `+` are the words `percent`,
//! `number`, `and`, and `plus`. Words split at any other character, at a change
//! from a lowercase letter to an uppercase one, and before the last capital of
//! an acronym that a word follows (`HTTPCode` is `HTTP` and `Code`). A name whose
//! first word begins with a digit takes `x` before it, a name without words is
//! `x` and the column's position, and a reserved word of R, Rust, Python, or
//! ECMAScript takes `_` after it, in the style's case.
//!
//! [`clean_names()`] keeps every name that is already an identifier of the
//! style, and numbers the others that would repeat a name, `_2`, `_3`, in
//! column order, so that a second cleaning changes nothing.
//!
//! spec: R8/io#cleaning-names

use std::collections::HashSet;

use super::transliteration::TABLE;
use super::{ECMASCRIPT_RESERVED, PYTHON_KEYWORDS, R_RESERVED, RUST_KEYWORDS, RUST_UNESCAPABLE};

/// A style of clean names: one case of the words and one joint between them.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Style {
    /// `age_years`.
    Snake,
    /// `ageYears`.
    Camel,
    /// `AgeYears`.
    Pascal,
    /// `AGE_YEARS`.
    UpperSnake,
    /// `Age_years`.
    Sentence,
    /// `Age_Years`.
    Title,
}

impl Style {
    /// Every style, by its name.
    pub const ALL: [(&'static str, Style); 6] = [
        ("snake", Style::Snake),
        ("camel", Style::Camel),
        ("pascal", Style::Pascal),
        ("upper_snake", Style::UpperSnake),
        ("sentence", Style::Sentence),
        ("title", Style::Title),
    ];

    /// The style of the name `s`, or `None`.
    pub fn parse(s: &str) -> Option<Style> {
        Self::ALL.iter().find(|(n, _)| *n == s).map(|&(_, st)| st)
    }

    /// The style's name.
    pub fn name(self) -> &'static str {
        Self::ALL
            .iter()
            .find(|&&(_, st)| st == self)
            .map_or("snake", |(n, _)| n)
    }

    /// The words, each in lowercase ASCII, joined in the style.
    fn join(self, words: &[String]) -> String {
        let cap = |w: &str| {
            let mut c = w.chars();
            match c.next() {
                Some(f) => f.to_ascii_uppercase().to_string() + c.as_str(),
                None => String::new(),
            }
        };
        match self {
            Style::Snake => words.join("_"),
            Style::UpperSnake => words.join("_").to_ascii_uppercase(),
            Style::Camel => {
                let mut out = words.first().cloned().unwrap_or_default();
                words[1..].iter().for_each(|w| out.push_str(&cap(w)));
                out
            }
            Style::Pascal => words.iter().map(|w| cap(w)).collect(),
            Style::Sentence => {
                let mut parts: Vec<String> = words.to_vec();
                if let Some(first) = parts.first_mut() {
                    *first = cap(first);
                }
                parts.join("_")
            }
            Style::Title => words.iter().map(|w| cap(w)).collect::<Vec<_>>().join("_"),
        }
    }

    /// Whether `s` is an identifier of the style, without a reserved suffix or a
    /// number.
    fn holds(self, s: &str) -> bool {
        let b = s.as_bytes();
        let words: Vec<&[u8]> = s.split('_').map(str::as_bytes).collect();
        let all = |w: &[u8], f: fn(&u8) -> bool| w.iter().all(f);
        let lower_or_digit = |c: &u8| c.is_ascii_lowercase() || c.is_ascii_digit();
        let upper_or_digit = |c: &u8| c.is_ascii_uppercase() || c.is_ascii_digit();
        if b.is_empty() || words.iter().any(|w| w.is_empty()) {
            return false;
        }
        match self {
            Style::Snake => {
                b[0].is_ascii_lowercase() && words.iter().all(|w| all(w, lower_or_digit))
            }
            Style::UpperSnake => {
                b[0].is_ascii_uppercase() && words.iter().all(|w| all(w, upper_or_digit))
            }
            Style::Camel | Style::Pascal => {
                let first = if self == Style::Camel {
                    b[0].is_ascii_lowercase()
                } else {
                    b[0].is_ascii_uppercase()
                };
                first && words.len() == 1 && all(b, u8::is_ascii_alphanumeric)
            }
            Style::Sentence => {
                b[0].is_ascii_uppercase()
                    && all(&words[0][1..], lower_or_digit)
                    && words[1..].iter().all(|w| all(w, lower_or_digit))
            }
            Style::Title => {
                b[0].is_ascii_uppercase()
                    && words
                        .iter()
                        .all(|w| upper_or_digit(&w[0]) && all(&w[1..], lower_or_digit))
            }
        }
    }
}

/// Whether `s` is a reserved word of R, Rust, Python, or ECMAScript.
fn is_reserved(s: &str) -> bool {
    R_RESERVED.contains(&s)
        || RUST_UNESCAPABLE.contains(&s)
        || RUST_KEYWORDS.contains(&s)
        || PYTHON_KEYWORDS.contains(&s)
        || ECMASCRIPT_RESERVED.contains(&s)
}

/// The base of a name before a number `_2`, `_3`, and the number's text.
fn split_number(s: &str) -> (&str, Option<&str>) {
    match s.rsplit_once('_') {
        Some((base, n))
            if !base.is_empty()
                && !n.is_empty()
                && n.bytes().all(|c| c.is_ascii_digit())
                && !n.starts_with('0') =>
        {
            (base, Some(n))
        }
        _ => (s, None),
    }
}

/// Whether `s` is a clean name of `style`: an identifier of the style that is not
/// a reserved word, a reserved word of the style followed by `_`, or either of
/// these followed by a number, `_2`, `_3`.
pub fn is_clean(s: &str, style: Style) -> bool {
    let plain = |t: &str| {
        (style.holds(t) && !is_reserved(t))
            || t.strip_suffix('_')
                .is_some_and(|r| style.holds(r) && is_reserved(r))
    };
    if plain(s) {
        return true;
    }
    match split_number(s) {
        (base, Some(_)) => {
            plain(base)
                || base
                    .strip_suffix('_')
                    .is_some_and(|r| style.holds(r) && is_reserved(r))
        }
        _ => false,
    }
}

/// The text of a symbol that a clean name writes as a word.
fn symbol_word(c: char) -> Option<&'static str> {
    match c {
        '%' => Some("percent"),
        '#' => Some("number"),
        '&' => Some("and"),
        '+' => Some("plus"),
        _ => None,
    }
}

/// Whether `c` is a combining mark, which a decomposed letter carries after it.
fn combining(c: char) -> bool {
    matches!(
        c as u32,
        0x0300..=0x036F | 0x1AB0..=0x1AFF | 0x1DC0..=0x1DFF | 0x20D0..=0x20FF | 0xFE20..=0xFE2F
    )
}

/// The ASCII text of the letter or digit `c` from the table.
fn transliterate(c: char) -> Option<&'static str> {
    TABLE
        .binary_search_by(|(k, _)| k.cmp(&c))
        .ok()
        .map(|i| TABLE[i].1)
}

/// The letter that `c` followed by the combining mark `m` composes, for the
/// letters of ICAO Doc 9303 that a decomposed name writes as a base and a mark:
/// `a`, `o`, and `u` with a diaeresis, and `a` with a ring above.
fn compose(c: char, m: char) -> Option<char> {
    Some(match (c, m) {
        ('a', '\u{0308}') => 'ä',
        ('A', '\u{0308}') => 'Ä',
        ('o', '\u{0308}') => 'ö',
        ('O', '\u{0308}') => 'Ö',
        ('u', '\u{0308}') => 'ü',
        ('U', '\u{0308}') => 'Ü',
        ('a', '\u{030A}') => 'å',
        ('A', '\u{030A}') => 'Å',
        _ => return None,
    })
}

/// The words of `name`, each in lowercase ASCII.
fn words(name: &str) -> Vec<String> {
    let source: Vec<char> = name.chars().collect();
    // The name in ASCII letters and digits, with a space between two parts.
    let mut text = String::with_capacity(name.len());
    let mut i = 0;
    while i < source.len() {
        let mut c = source[i];
        if let Some(l) = source.get(i + 1).and_then(|&m| compose(c, m)) {
            c = l;
            i += 1;
        }
        let next = source.get(i + 1).copied();
        i += 1;
        if c.is_ascii_alphanumeric() {
            text.push(c);
        } else if let Some(w) = symbol_word(c) {
            text.push(' ');
            text.push_str(w);
            text.push(' ');
        } else if let Some(t) = transliterate(c) {
            // A capital of two letters is a capitalized word before a lowercase
            // letter (`Ärzte`, `Aerzte`) and capitals otherwise (`ÄRZTE`).
            if t.len() > 1 && c.is_uppercase() && next.is_some_and(char::is_lowercase) {
                let mut l = t.chars();
                text.extend(l.next());
                text.extend(l.map(|x| x.to_ascii_lowercase()));
            } else {
                text.push_str(t);
            }
        } else if combining(c) || (!c.is_ascii() && c.is_alphanumeric()) {
            // A mark, and a letter of another script, are dropped.
        } else {
            text.push(' ');
        }
    }
    let mut out = Vec::new();
    for part in text.split(' ').filter(|p| !p.is_empty()) {
        let b = part.as_bytes();
        let mut start = 0;
        for k in 1..b.len() {
            if !b[k].is_ascii_uppercase() {
                continue;
            }
            let before = b[k - 1];
            let next_lower = b.get(k + 1).is_some_and(u8::is_ascii_lowercase);
            if before.is_ascii_lowercase()
                || ((before.is_ascii_uppercase() || before.is_ascii_digit()) && next_lower)
            {
                out.push(part[start..k].to_ascii_lowercase());
                start = k;
            }
        }
        out.push(part[start..].to_ascii_lowercase());
    }
    out
}

/// The name `name` cleaned in `style`, without regard to the other names; the
/// column's position, from 1, names a name without words.
pub fn clean_name(name: &str, style: Style, position: usize) -> String {
    let mut w = words(name);
    if w.is_empty() {
        w = vec!["x".to_string(), position.to_string()];
    } else if w[0].starts_with(|c: char| c.is_ascii_digit()) {
        w[0].insert(0, 'x');
    }
    let out = style.join(&w);
    if is_reserved(&out) { out + "_" } else { out }
}

/// A column of the table whose names a cleaning takes: its name, and the name
/// that its column had before a cleaning, if it records one.
#[derive(Debug, Clone, Copy)]
pub struct Like<'a> {
    /// The name.
    pub name: &'a str,
    /// The original name, the column's fact `source_name`.
    pub source_name: Option<&'a str>,
}

/// The clean names of the columns `names`, in their order, distinct.
///
/// A column whose name equals a name or a `source_name` of `like` takes that
/// name, the first such column in column order; a name already clean in `style`
/// ([`is_clean()`]) stays; and every other name is cleaned ([`clean_name()`]) and,
/// where its clean name is taken, numbered `_2`, `_3` in column order. No name of
/// `like` goes to another column. The result of the result is the result.
pub fn clean_names(names: &[&str], style: Style, like: &[Like<'_>]) -> Vec<String> {
    let mut taken: HashSet<String> = like.iter().map(|l| l.name.to_string()).collect();
    let mut given: HashSet<&str> = HashSet::new();
    let mut out: Vec<Option<String>> = vec![None; names.len()];
    for (i, n) in names.iter().enumerate() {
        let found = like
            .iter()
            .find(|l| l.name == *n)
            .or_else(|| like.iter().find(|l| l.source_name == Some(*n)));
        if let Some(l) = found
            && given.insert(l.name)
        {
            out[i] = Some(l.name.to_string());
        }
    }
    for (i, n) in names.iter().enumerate() {
        if out[i].is_none() && is_clean(n, style) && !taken.contains(*n) {
            taken.insert(n.to_string());
            out[i] = Some(n.to_string());
        }
    }
    for (i, n) in names.iter().enumerate() {
        if out[i].is_some() {
            continue;
        }
        let base = clean_name(n, style, i + 1);
        let mut name = base.clone();
        let mut k = 2;
        while taken.contains(&name) {
            name = if base.ends_with('_') {
                format!("{base}{k}")
            } else {
                format!("{base}_{k}")
            };
            k += 1;
        }
        taken.insert(name.clone());
        out[i] = Some(name);
    }
    out.into_iter().map(Option::unwrap_or_default).collect()
}

#[cfg(test)]
mod tests {
    use super::*;

    fn snake(s: &str) -> String {
        clean_name(s, Style::Snake, 1)
    }

    #[test]
    fn words_split_at_symbols_case_and_acronyms() {
        assert_eq!(snake("Age (years)"), "age_years");
        assert_eq!(snake("HTTPCode"), "http_code");
        assert_eq!(snake("iPhone"), "i_phone");
        assert_eq!(snake("COVID19Cases"), "covid19_cases");
        assert_eq!(snake("Q17b"), "q17b");
        assert_eq!(snake("% fat"), "percent_fat");
        assert_eq!(snake("R&D"), "r_and_d");
        assert_eq!(snake("2nd visit"), "x2nd_visit");
        assert_eq!(snake("???"), "x_1");
        assert_eq!(snake("if"), "if_");
    }

    #[test]
    fn letters_take_one_table() {
        assert_eq!(snake("Größe"), "groesse");
        assert_eq!(snake("Ärzte"), "aerzte");
        assert_eq!(snake("ÄRZTE"), "aerzte");
        assert_eq!(snake("A\u{0308}rzte"), "aerzte");
        assert_eq!(snake("Ångström"), "aangstroem");
        assert_eq!(snake("Łódź"), "lodz");
        assert_eq!(snake("Ελληνικά name"), "name");
        assert_eq!(snake("café"), "cafe");
    }

    #[test]
    fn six_styles() {
        let of = |s: Style| clean_name("Age in Years", s, 1);
        assert_eq!(of(Style::Snake), "age_in_years");
        assert_eq!(of(Style::Camel), "ageInYears");
        assert_eq!(of(Style::Pascal), "AgeInYears");
        assert_eq!(of(Style::UpperSnake), "AGE_IN_YEARS");
        assert_eq!(of(Style::Sentence), "Age_in_years");
        assert_eq!(of(Style::Title), "Age_In_Years");
        assert_eq!(clean_name("true", Style::Pascal, 1), "True_");
    }

    #[test]
    fn collisions_numbered_and_clean_names_kept() {
        let got = clean_names(&["Age", "age", "AGE", "a b"], Style::Snake, &[]);
        assert_eq!(got, ["age_2", "age", "age_3", "a_b"]);
        for (_, st) in Style::ALL {
            let names = ["Age", "age", "AGE", "a b c", "if", "", "2nd"];
            let once = clean_names(&names, st, &[]);
            let refs: Vec<&str> = once.iter().map(String::as_str).collect();
            assert_eq!(clean_names(&refs, st, &[]), once, "{}", st.name());
            assert!(once.iter().all(|n| is_clean(n, st)), "{once:?}");
        }
    }

    #[test]
    fn like_keeps_the_names_of_another_table() {
        let like = [
            Like {
                name: "age",
                source_name: Some("Age (y)"),
            },
            Like {
                name: "sex",
                source_name: None,
            },
        ];
        let got = clean_names(&["Sex", "Age (y)", "sex", "BMI"], Style::Snake, &like);
        assert_eq!(got, ["sex_2", "age", "sex", "bmi"]);
    }
}

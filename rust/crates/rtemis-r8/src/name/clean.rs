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
//! column order, so that a second cleaning changes nothing. [`cleaning()`]
//! gives the same names with the facts that a host states in one message
//! ([`Cleaning::record()`]): each name that loses a letter or a digit of
//! another script, or a symbol (Unicode's general category S) that the
//! cleaning holds no word for, or that becomes `x` and its position; each
//! column that takes a name of `like` by its clean name, where `like` records
//! another header; and each column numbered because `like` holds its clean
//! name.
//!
//! spec: R8/io#cleaning-names

use std::collections::HashSet;

use super::transliteration::{SYMBOLS, TABLE};
use super::{ECMASCRIPT_RESERVED, PYTHON_KEYWORDS, R_RESERVED, RUST_KEYWORDS, RUST_UNESCAPABLE};
use crate::diagnostic::call::call;
use crate::diagnostic::{Diagnostic, Kind, Severity, Suggestion};
use crate::message::pluralize;
use crate::problem::{Lit, Syntax, and_list};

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

/// Whether `c` is a symbol, a character of Unicode's general category S, other
/// than `+`, which a clean name writes as the word `plus`.
fn is_symbol(c: char) -> bool {
    if c.is_ascii() {
        return matches!(c, '$' | '<' | '=' | '>' | '^' | '`' | '|' | '~');
    }
    SYMBOLS
        .binary_search_by(|&(lo, hi)| {
            if hi < c {
                std::cmp::Ordering::Less
            } else if lo > c {
                std::cmp::Ordering::Greater
            } else {
                std::cmp::Ordering::Equal
            }
        })
        .is_ok()
}

/// The words of `name`, each in lowercase ASCII, and whether the name loses a
/// character: a letter or a digit outside ASCII that [`TABLE`] does not hold,
/// which is dropped, or a symbol ([`is_symbol()`]), which is a break.
fn words(name: &str) -> (Vec<String>, bool) {
    let source: Vec<char> = name.chars().collect();
    let mut lost = false;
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
        } else if combining(c) {
            // A mark, which a decomposed letter carries, is dropped.
        } else if !c.is_ascii() && c.is_alphanumeric() {
            // A letter or a digit of another script is dropped, and lost.
            lost = true;
        } else {
            lost |= is_symbol(c);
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
    (out, lost)
}

/// The name `name` cleaned in `style`, without regard to the other names; the
/// column's position, from 1, names a name without words.
pub fn clean_name(name: &str, style: Style, position: usize) -> String {
    cleaned(name, style, position).0
}

/// The name `name` cleaned in `style`, as [`clean_name()`] gives it, and
/// whether the cleaning loses a character of it or finds no word in it.
fn cleaned(name: &str, style: Style, position: usize) -> (String, bool) {
    let (mut w, mut lost) = words(name);
    if w.is_empty() {
        w = vec!["x".to_string(), position.to_string()];
        lost = true;
    } else if w[0].starts_with(|c: char| c.is_ascii_digit()) {
        w[0].insert(0, 'x');
    }
    let out = style.join(&w);
    (if is_reserved(&out) { out + "_" } else { out }, lost)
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

/// The clean names of the columns `names`, in their order, distinct, as
/// [`cleaning()`] gives them.
pub fn clean_names(names: &[&str], style: Style, like: &[Like<'_>]) -> Vec<String> {
    cleaning(names, style, like).names
}

/// A column whose cleaning loses a character, a letter or a digit of another
/// script or a symbol, or whose name holds no word and becomes `x` and its
/// position.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Lost {
    /// The name as given.
    pub given: String,
    /// The name in the result.
    pub name: String,
}

/// A column that takes a name of `like` by its clean name, where `like`
/// records another header for that name.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Matched {
    /// The name as given.
    pub given: String,
    /// The name of `like` that it takes.
    pub name: String,
    /// The header that `like` records for the name, its `source_name`.
    pub header: String,
}

/// The columns of one clean name that `like` holds and that no column took,
/// each numbered after the names of `like`, since the third step of
/// [`cleaning()`] does not match them: more than one column has the clean
/// name, or `like` holds a name numbered from it that no column took.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Numbered {
    /// The clean name.
    pub clean: String,
    /// Each column of the clean name: its name as given, and its name in the
    /// result.
    pub columns: Vec<(String, String)>,
    /// The names of `like` numbered from the clean name that no column took,
    /// such as `sex_2` beside `sex`.
    pub numbered: Vec<String>,
    /// Whether `like` records a header for the clean name or for a name
    /// numbered from it.
    pub headers: bool,
}

/// The clean names of a table's columns, with the facts that a host states
/// in one message of the call ([`Cleaning::record()`]).
#[derive(Debug, Clone, PartialEq, Eq, Default)]
pub struct Cleaning {
    /// The names, in column order, distinct.
    pub names: Vec<String>,
    /// Each column whose cleaning loses a character or finds no word.
    pub lost: Vec<Lost>,
    /// Each column that takes a name of `like` by its clean name, where
    /// `like` records another header.
    pub matched: Vec<Matched>,
    /// The columns numbered because `like` holds their clean name, by clean
    /// name, in the order of their first column.
    pub numbered: Vec<Numbered>,
}

/// Whether `name` is `clean` numbered, `clean` followed by `_2`, `_3`, or,
/// after a name ending in `_`, by the number alone.
fn numbered_from(name: &str, clean: &str) -> bool {
    let Some(rest) = name.strip_prefix(clean) else {
        return false;
    };
    let digits = if clean.ends_with('_') {
        rest
    } else {
        match rest.strip_prefix('_') {
            Some(d) => d,
            None => return false,
        }
    };
    !digits.is_empty() && !digits.starts_with('0') && digits.bytes().all(|c| c.is_ascii_digit())
}

/// The clean names of the columns `names`, in their order, distinct, with the
/// facts of the cleaning.
///
/// A column takes a name of `like` in three steps: a column whose name equals
/// a name of `like`; then one whose name equals a `source_name` of `like`;
/// then one whose clean name, the name that a cleaning without `like` gives
/// before its number, equals a name of `like` that no column took, where
/// exactly one remaining column has that clean name and `like` holds no other
/// name numbered from it (`sex_2` beside `sex`) that no column took. The
/// first two steps take the first such column in column order; the third
/// repeats until it matches no more columns, since a numbered name that a
/// column takes leaves its base to the next pass. Every other column keeps a
/// name already clean in `style` ([`is_clean()`]) that no name of `like`
/// holds, or is cleaned ([`clean_name()`]) and, where its clean name is taken,
/// numbered `_2`, `_3` in column order after the names of `like`. The result
/// holds the names and the facts that [`Cleaning::record()`] states.
///
/// spec: R8/io#cleaning-names
pub fn cleaning(names: &[&str], style: Style, like: &[Like<'_>]) -> Cleaning {
    let n = names.len();
    let mut out: Vec<Option<String>> = vec![None; n];
    let mut given: HashSet<&str> = HashSet::new();
    for (i, name) in names.iter().enumerate() {
        if let Some(l) = like.iter().find(|l| l.name == *name)
            && given.insert(l.name)
        {
            out[i] = Some(l.name.to_string());
        }
    }
    for (i, name) in names.iter().enumerate() {
        if out[i].is_none()
            && let Some(l) = like.iter().find(|l| l.source_name == Some(*name))
            && given.insert(l.name)
        {
            out[i] = Some(l.name.to_string());
        }
    }
    // The name of each column that a cleaning without `like` gives before its
    // number, and whether the cleaning loses a character.
    let own: Vec<(String, bool)> = names
        .iter()
        .enumerate()
        .map(|(i, name)| {
            if is_clean(name, style) {
                (name.to_string(), false)
            } else {
                cleaned(name, style, i + 1)
            }
        })
        .collect();
    let mut matched = Vec::new();
    // Whether each column's name derives from its own name: kept, cleaned, or
    // numbered.
    let mut from_own = vec![false; n];
    loop {
        let remaining = |c: &str, out: &[Option<String>]| {
            (0..n)
                .filter(|&k| out[k].is_none() && own[k].0 == c)
                .count()
        };
        let mut found = None;
        for i in (0..n).filter(|&i| out[i].is_none()) {
            let c = own[i].0.as_str();
            let Some(l) = like.iter().find(|l| l.name == c) else {
                continue;
            };
            let blocked = like
                .iter()
                .any(|o| !given.contains(o.name) && numbered_from(o.name, c));
            if !given.contains(l.name) && !blocked && remaining(c, &out) == 1 {
                found = Some((i, l));
                break;
            }
        }
        let Some((i, l)) = found else {
            break;
        };
        given.insert(l.name);
        out[i] = Some(l.name.to_string());
        from_own[i] = true;
        if let Some(h) = l.source_name {
            matched.push((
                i,
                Matched {
                    given: names[i].to_string(),
                    name: l.name.to_string(),
                    header: h.to_string(),
                },
            ));
        }
    }
    matched.sort_by_key(|(i, _)| *i);
    // A column of `like` that no column took, whose clean name a remaining
    // column has: the columns of that name are numbered.
    let held: Vec<usize> = (0..n)
        .filter(|&i| {
            out[i].is_none()
                && !given.contains(own[i].0.as_str())
                && like.iter().any(|l| l.name == own[i].0)
        })
        .collect();
    let mut taken: HashSet<String> = like.iter().map(|l| l.name.to_string()).collect();
    for (i, name) in names.iter().enumerate() {
        if out[i].is_none() && is_clean(name, style) && !taken.contains(*name) {
            taken.insert(name.to_string());
            out[i] = Some(name.to_string());
        }
    }
    for i in 0..n {
        if out[i].is_some() {
            continue;
        }
        from_own[i] = true;
        let base = &own[i].0;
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
    let names_out: Vec<String> = out.into_iter().map(Option::unwrap_or_default).collect();
    let lost: Vec<Lost> = (0..n)
        .filter(|&i| from_own[i] && own[i].1)
        .map(|i| Lost {
            given: names[i].to_string(),
            name: names_out[i].clone(),
        })
        .collect();
    let mut numbered: Vec<Numbered> = Vec::new();
    for i in held {
        let clean = &own[i].0;
        let column = (names[i].to_string(), names_out[i].clone());
        if let Some(g) = numbered.iter_mut().find(|g| g.clean == *clean) {
            g.columns.push(column);
            continue;
        }
        let of: Vec<&Like<'_>> = like
            .iter()
            .filter(|l| {
                l.name == clean.as_str()
                    || (!given.contains(l.name) && numbered_from(l.name, clean))
            })
            .collect();
        numbered.push(Numbered {
            clean: clean.clone(),
            columns: vec![column],
            numbered: of
                .iter()
                .filter(|l| l.name != clean.as_str())
                .map(|l| l.name.to_string())
                .collect(),
            headers: of.iter().any(|l| l.source_name.is_some()),
        });
    }
    Cleaning {
        names: names_out,
        lost,
        matched: matched.into_iter().map(|(_, m)| m).collect(),
        numbered,
    }
}

/// The most names that one part of the message lists; the others are
/// counted.
const LISTED: usize = 8;

/// The items `items`, at most [`LISTED`] of them, and the count of the others.
fn listed(items: Vec<String>) -> String {
    let total = items.len();
    if total <= LISTED {
        return and_list(&items);
    }
    let mut shown: Vec<String> = items.into_iter().take(LISTED).collect();
    shown.push(format!("{} more", total - LISTED));
    and_list(&shown)
}

impl Cleaning {
    /// Whether the cleaning holds a fact that its message states.
    pub fn is_stated(&self) -> bool {
        !(self.lost.is_empty() && self.matched.is_empty() && self.numbered.is_empty())
    }

    /// The message of the call `function` that cleaned the names, of the
    /// severity `info` and the kind `conversion` (`names_cleaned`): a line for
    /// each part that holds a fact, the names that lose characters, the
    /// columns that take a name of `like` by their clean name under another
    /// header, and the columns numbered because `like` holds their clean name,
    /// with the suggestions `keep_names = TRUE` and `r8rename()`. `None` where
    /// the cleaning states nothing ([`Cleaning::is_stated()`]).
    ///
    /// ```text
    /// 2 names lose characters in the cleaning. [names_cleaned]
    ///   lost: "日本" is `x_2`, "Ελλ GDP" is `gdp`
    ///   Suggestion: r8clean_names(keep_names = TRUE) keeps each name as given, as the fact `source_name` of its column
    /// ```
    ///
    /// spec: R8/io#cleaning-names
    pub fn record(&self, function: &str, s: &dyn Syntax) -> Option<Diagnostic> {
        if !self.is_stated() {
            return None;
        }
        let text = |t: &str| s.lit(&Lit::Str(t.to_string()));
        let mut parts = Vec::new();
        let mut lines = Vec::new();
        if !self.lost.is_empty() {
            let k = self.lost.len() as u64;
            parts.push(format!(
                "{} {} characters in the cleaning",
                pluralize(k, "name", "names"),
                if k == 1 { "loses" } else { "lose" }
            ));
            lines.push(format!(
                "  lost: {}",
                listed(
                    self.lost
                        .iter()
                        .map(|l| format!("{} is {}", text(&l.given), s.name(&l.name)))
                        .collect()
                )
            ));
        }
        if !self.matched.is_empty() {
            let k = self.matched.len() as u64;
            parts.push(format!(
                "{} {} a name of {} by {} clean name, under another header there",
                pluralize(k, "column", "columns"),
                if k == 1 { "takes" } else { "take" },
                s.name("like"),
                if k == 1 { "its" } else { "their" }
            ));
            lines.extend(self.matched.iter().take(LISTED).map(|m| {
                format!(
                    "  {} takes {}, whose header in {} is {}",
                    text(&m.given),
                    s.name(&m.name),
                    s.name("like"),
                    text(&m.header)
                )
            }));
            if self.matched.len() > LISTED {
                lines.push(format!("  and {} more", self.matched.len() - LISTED));
            }
        }
        if !self.numbered.is_empty() {
            let k: u64 = self.numbered.iter().map(|g| g.columns.len() as u64).sum();
            parts.push(format!(
                "{} {} numbered, since {} holds {} clean name",
                pluralize(k, "column", "columns"),
                if k == 1 { "is" } else { "are" },
                s.name("like"),
                if k == 1 { "its" } else { "their" }
            ));
            lines.extend(self.numbered.iter().take(LISTED).map(|g| {
                let one = g.columns.len() == 1;
                let given: Vec<String> = g.columns.iter().map(|(c, _)| text(c)).collect();
                let with = if g.numbered.is_empty() {
                    String::new()
                } else {
                    let ns: Vec<String> = g.numbered.iter().map(|x| s.name(x)).collect();
                    format!(" with {}", and_list(&ns))
                };
                let headers = match (g.headers, one) {
                    (false, true) => "records no header to tell which it is".to_string(),
                    (false, false) => "records no headers to tell them apart".to_string(),
                    (true, true) => "records no header that matches it".to_string(),
                    (true, false) => "records no header that matches them".to_string(),
                };
                let to: Vec<String> = g
                    .columns
                    .iter()
                    .map(|(c, to)| format!("{} is {}", text(c), s.name(to)))
                    .collect();
                format!(
                    "  {} {} to {}, which {} holds{with}, and {} {headers}: {}",
                    and_list(&given),
                    if one { "cleans" } else { "clean" },
                    s.name(&g.clean),
                    s.name("like"),
                    s.name("like"),
                    listed(to)
                )
            }));
            if self.numbered.len() > LISTED {
                lines.push(format!("  and {} more", self.numbered.len() - LISTED));
            }
        }
        let mut headline = parts.join("; ");
        if let Some(f) = headline.get_mut(0..1) {
            f.make_ascii_uppercase();
        }
        headline.push('.');
        let mut suggestions = vec![Suggestion::call(
            call(function, &[("keep_names", true.into())]),
            if self.numbered.is_empty() {
                "keeps each name as given, as the fact `source_name` of its column"
            } else {
                "keeps each name as given, as the fact `source_name` of its column, by which a later cleaning with `like` matches the column"
            },
        )];
        if !self.numbered.is_empty() {
            suggestions.push(Suggestion::call(
                call("R8::rename", &[]),
                "gives a numbered column its name in `like`",
            ));
        }
        Some(Diagnostic {
            code: "names_cleaned".to_string(),
            kind: Kind::Conversion,
            severity: Severity::Info,
            function: Some(function.to_string()),
            headline,
            detail: Some(lines.join("\n")),
            expected: None,
            received: None,
            suggestions,
            problems: Vec::new(),
            cause: None,
        })
    }
}

/// The message of the cleanings of names whose message a command counted
/// (`names_cleaned`), each function with its number of calls, in the order
/// of their first call: `None` where it counted none.
///
/// ```text
/// Names stated in 3 further calls of `r8clean_names()`. [names_cleaned_repeated]
/// ```
pub fn repeated(calls: &[(String, u64)], s: &dyn Syntax) -> Option<Diagnostic> {
    let total: u64 = calls.iter().map(|(_, n)| n).sum();
    let further = |n: u64| pluralize(n, "further call", "further calls");
    let (function_name, headline) = match calls {
        [] => return None,
        [(f, n)] => (
            Some(f.clone()),
            format!(
                "Names stated in {} of `{}`.",
                further(*n),
                s.call(&call(f, &[]))
            ),
        ),
        _ => (None, format!("Names stated in {}.", further(total))),
    };
    Some(Diagnostic {
        code: "names_cleaned_repeated".to_string(),
        kind: Kind::Conversion,
        severity: Severity::Info,
        function: function_name,
        headline,
        detail: None,
        expected: None,
        received: None,
        suggestions: Vec::new(),
        problems: Vec::new(),
        cause: None,
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::problem::RSyntax;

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

    fn like<'a>(items: &[(&'a str, Option<&'a str>)]) -> Vec<Like<'a>> {
        items
            .iter()
            .map(|&(name, source_name)| Like { name, source_name })
            .collect()
    }

    #[test]
    fn a_cleaning_states_each_name_that_loses_characters() {
        let c = cleaning(
            &[
                "日本",
                "Ελλ GDP",
                "Temp (°C)",
                "Age (years)",
                "Age <65",
                "???",
            ],
            Style::Snake,
            &[],
        );
        assert_eq!(
            c.names,
            ["x_1", "gdp", "temp_c", "age_years", "age_65", "x_6"]
        );
        let lost: Vec<(&str, &str)> = c
            .lost
            .iter()
            .map(|l| (l.given.as_str(), l.name.as_str()))
            .collect();
        assert_eq!(
            lost,
            [
                ("日本", "x_1"),
                ("Ελλ GDP", "gdp"),
                ("Temp (°C)", "temp_c"),
                ("Age <65", "age_65"),
                ("???", "x_6")
            ]
        );
        // A diacritic, a transliterated letter, and punctuation lose nothing.
        let c = cleaning(
            &["Größe", "café", "Patient\u{2019}s age"],
            Style::Snake,
            &[],
        );
        assert!(c.lost.is_empty(), "{:?}", c.lost);
        assert!(c.record("R8::clean_names", &RSyntax).is_none());
    }

    #[test]
    fn a_column_takes_a_name_of_like_by_its_clean_name_where_the_match_is_unambiguous() {
        // By the clean name, against a header that differs.
        let c = cleaning(
            &["AGE (years)"],
            Style::Snake,
            &like(&[("age_years", Some("Age (Years)"))]),
        );
        assert_eq!(c.names, ["age_years"]);
        assert_eq!(
            c.matched,
            [Matched {
                given: "AGE (years)".into(),
                name: "age_years".into(),
                header: "Age (Years)".into()
            }]
        );
        // Without a header: no statement.
        let c = cleaning(&["SBP"], Style::Snake, &like(&[("sbp", None)]));
        assert_eq!(c.names, ["sbp"]);
        assert!(!c.is_stated());
        // Two columns of one clean name, and a numbered name: both numbered.
        let c = cleaning(
            &["SEX", "Sex"],
            Style::Snake,
            &like(&[("sex", None), ("sex_2", None)]),
        );
        assert_eq!(c.names, ["sex_3", "sex_4"]);
        assert_eq!(
            c.numbered,
            [Numbered {
                clean: "sex".into(),
                columns: vec![
                    ("SEX".into(), "sex_3".into()),
                    ("Sex".into(), "sex_4".into())
                ],
                numbered: vec!["sex_2".into()],
                headers: false,
            }]
        );
        let d = c.record("R8::clean_names", &RSyntax).unwrap();
        assert_eq!(
            d.headline,
            "2 columns are numbered, since `like` holds their clean name."
        );
        assert_eq!(
            d.detail.as_deref(),
            Some(
                "  \"SEX\" and \"Sex\" clean to `sex`, which `like` holds with `sex_2`, and `like` records no headers to tell them apart: \"SEX\" is `sex_3` and \"Sex\" is `sex_4`"
            )
        );
        assert_eq!(
            d.suggestions[1].text(&RSyntax),
            "r8rename() gives a numbered column its name in `like`"
        );
        // A numbered name taken by its header leaves its base to the clean name.
        let c = cleaning(
            &["SEX", "Sex"],
            Style::Snake,
            &like(&[("sex", None), ("sex_2", Some("SEX"))]),
        );
        assert_eq!(c.names, ["sex_2", "sex"]);
        assert!(!c.is_stated());
        // A name of `like` goes to the column of that name before one of that
        // header, in any column order.
        let c = cleaning(
            &["Age (Years)", "age_years"],
            Style::Snake,
            &like(&[("age_years", Some("Age (Years)"))]),
        );
        assert_eq!(c.names, ["age_years_2", "age_years"]);
    }

    #[test]
    fn the_message_states_the_lost_names_with_the_suggestion_to_keep_them() {
        let c = cleaning(&["日本", "BMI"], Style::Snake, &[]);
        let d = c.record("R8::clean_names", &RSyntax).unwrap();
        assert_eq!(d.code, "names_cleaned");
        assert_eq!(d.headline, "1 name loses characters in the cleaning.");
        assert_eq!(d.detail.as_deref(), Some("  lost: \"日本\" is `x_1`"));
        assert_eq!(
            d.suggestions[0].text(&RSyntax),
            "r8clean_names(keep_names = TRUE) keeps each name as given, as the fact `source_name` of its column"
        );
        let r = repeated(&[("R8::clean_names".into(), 3)], &RSyntax).unwrap();
        assert_eq!(
            r.headline,
            "Names stated in 3 further calls of `r8clean_names()`."
        );
    }
}

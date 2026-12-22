//! Clean names: identifiers made from the names of a table's columns, in one of
//! six styles.
//!
//! A name is split into words and joined again in the style. With `ascii`, the
//! default, a clean name is ASCII, by tables that are the same in every host and
//! locale (`name::transliteration`): Latin letters after ICAO Doc 9303, table A,
//! for `ä`, `ö`, `ü`, `å`, `æ`, `ø`, `œ`, `ß`, `þ`, `ð`, `đ`, `ł`, `ı`, `ħ`, `ŀ`,
//! `ŋ`, and `ŧ`, every other diacritic stripped after the compatibility
//! decomposition; Cyrillic letters after table B of the same document; Greek
//! words by ELOT 743 (`name::greek`); and Hangul by the Revised Romanization
//! (`name::hangul`). A Greek word is three Greek letters side by side, or two
//! in a name without a Latin letter; in a name without a Greek word, a Greek
//! letter is a symbol: `μ` before a Latin letter is `u`, a capital Omega is
//! `ohm`, and another letter its English name. A letter of another script is dropped. Without
//! `ascii`, a name in NFKC keeps every identifier character of UAX #31
//! (XID_Continue) of every script. `%`, `#`, `&`, and `+` are the words
//! `percent`, `number`, `and`, and `plus`. Words split at any other character,
//! at a change from a lowercase letter to an uppercase one, and before the last
//! capital of an acronym that a word follows (`HTTPCode` is `HTTP` and `Code`);
//! a part that begins with one lowercase letter before an acronym is one word
//! (`eGFR`, `mL`), and so is a part that equals a unit symbol of the list that
//! the generator `tools/transliteration.py` writes (`mmHg`, `cmH2O`). A name
//! whose first word begins with a character that cannot begin an identifier
//! takes `x` before it, a name without words is `x` and the column's position,
//! and a reserved word of R, Rust, Python, or ECMAScript takes `_` after it, in
//! the style's case.
//!
//! [`clean_names()`] keeps every name that is already an identifier of the
//! style, and numbers the others that would repeat a name, `_2`, `_3`, in
//! column order, so that a second cleaning changes nothing. [`cleaning()`]
//! gives the same names with the facts that a host states in one message
//! ([`Cleaning::record()`]): each name that loses a letter or a digit of a
//! script without a table, or a symbol (Unicode's general category S) that the
//! cleaning holds no word for, or that becomes `x` and its position; each
//! column that takes a name of `like` by its clean name, where `like` records
//! another header; and each column numbered because `like` holds its clean
//! name.
//!
//! spec: R8/io#cleaning-names

use std::borrow::Cow;

use hashbrown::{HashMap, HashSet};
use unicode_normalization::UnicodeNormalization;

use super::transliteration::{SYMBOLS, TABLE, UNITS};
use super::{greek, hangul};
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

    /// The words, each in lowercase, joined in the style; a capital is the
    /// uppercase of Unicode's default case mapping.
    fn join(self, words: &[String]) -> String {
        let cap = |w: &str| {
            let mut c = w.chars();
            match c.next() {
                Some(f) => f.to_uppercase().collect::<String>() + c.as_str(),
                None => String::new(),
            }
        };
        match self {
            Style::Snake => words.join("_"),
            Style::UpperSnake => words.join("_").to_uppercase(),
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
        let mut words = s.split('_').map(str::as_bytes);
        let all = |w: &[u8], f: fn(&u8) -> bool| w.iter().all(f);
        let lower_or_digit = |c: &u8| c.is_ascii_lowercase() || c.is_ascii_digit();
        let upper_or_digit = |c: &u8| c.is_ascii_uppercase() || c.is_ascii_digit();
        if b.is_empty() || words.clone().any(<[u8]>::is_empty) {
            return false;
        }
        match self {
            Style::Snake => b[0].is_ascii_lowercase() && words.all(|w| all(w, lower_or_digit)),
            Style::UpperSnake => b[0].is_ascii_uppercase() && words.all(|w| all(w, upper_or_digit)),
            Style::Camel | Style::Pascal => {
                let first = if self == Style::Camel {
                    b[0].is_ascii_lowercase()
                } else {
                    b[0].is_ascii_uppercase()
                };
                first && !s.contains('_') && all(b, u8::is_ascii_alphanumeric)
            }
            Style::Sentence => {
                b[0].is_ascii_uppercase()
                    && words.next().is_some_and(|w| all(&w[1..], lower_or_digit))
                    && words.all(|w| all(w, lower_or_digit))
            }
            Style::Title => {
                b[0].is_ascii_uppercase()
                    && words.all(|w| upper_or_digit(&w[0]) && all(&w[1..], lower_or_digit))
            }
        }
    }
}

/// The reserved words of R, Rust, Python, and ECMAScript, in the order of their
/// bytes, each once: the union of [`super::R_RESERVED`],
/// [`super::RUST_UNESCAPABLE`], [`super::RUST_KEYWORDS`],
/// [`super::PYTHON_KEYWORDS`], and [`super::ECMASCRIPT_RESERVED`], which a test
/// checks.
#[rustfmt::skip]
const RESERVED: &[&str] = &[
    "FALSE", "False", "Inf", "NA", "NA_character_", "NA_complex_", "NA_integer_", "NA_real_",
    "NULL", "NaN", "None", "Self", "TRUE", "True", "abstract", "and", "as", "assert", "async",
    "await", "become", "box", "break", "case", "catch", "class", "const", "continue", "crate",
    "debugger", "def", "default", "del", "delete", "do", "dyn", "elif", "else", "enum",
    "except", "export", "extends", "extern", "false", "final", "finally", "fn", "for", "from",
    "function", "gen", "global", "if", "impl", "implements", "import", "in", "instanceof",
    "interface", "is", "lambda", "let", "loop", "macro", "match", "mod", "move", "mut", "new",
    "next", "nonlocal", "not", "null", "or", "override", "package", "pass", "priv", "private",
    "protected", "pub", "public", "raise", "ref", "repeat", "return", "self", "static",
    "struct", "super", "switch", "this", "throw", "trait", "true", "try", "type", "typeof",
    "unsafe", "unsized", "use", "var", "virtual", "void", "where", "while", "with", "yield",
];

/// Whether `s` is a reserved word of R, Rust, Python, or ECMAScript
/// ([`RESERVED`]).
fn is_reserved(s: &str) -> bool {
    RESERVED.binary_search(&s).is_ok()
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
/// these followed by a number, `_2`, `_3`. Without `ascii`, a name outside ASCII
/// is clean where its cleaning gives it back and loses nothing: a name in NFKC
/// of identifier characters, each word in the style's case.
pub fn is_clean(s: &str, style: Style, ascii: bool) -> bool {
    if !ascii && !s.is_ascii() {
        let plain = |t: &str| {
            let (c, loss) = cleaned(t, style, false, 1);
            !loss.any() && c == t
        };
        return plain(s) || matches!(split_number(s), (base, Some(_)) if plain(base));
    }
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

/// What a cleaning of one name loses.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
struct Loss {
    /// A letter or a digit that the cleaning drops: of another script, or,
    /// without `ascii`, one that is no identifier character.
    letters: bool,
    /// A symbol ([`is_symbol()`]), which is a break.
    symbols: bool,
}

impl Loss {
    fn any(self) -> bool {
        self.letters || self.symbols
    }
}

/// Whether `c` is a letter of the Latin script.
fn is_latin_letter(c: char) -> bool {
    c.is_ascii_alphabetic()
        || (c.is_alphabetic()
            && matches!(
                c as u32,
                0x00C0..=0x024F | 0x1E00..=0x1EFF | 0x2C60..=0x2C7F | 0xA720..=0xA7FF | 0xFF21..=0xFF5A
            ))
}

/// The Greek letters of `source` from `start`, with the marks after each, and
/// the position after them.
fn greek_run(source: &[char], start: usize) -> (Vec<greek::Letter>, usize) {
    let mut letters = Vec::new();
    let mut i = start;
    while i < source.len() {
        if let Some(l) = greek::letter(source[i]) {
            letters.push(l);
        } else if combining(source[i]) && !letters.is_empty() {
            if let (Some((accent, dialytika)), Some(last)) =
                (greek::mark(source[i]), letters.last_mut())
            {
                last.accent |= accent;
                last.dialytika |= dialytika;
            }
        } else {
            break;
        }
        i += 1;
    }
    (letters, i)
}

/// The syllables of Hangul of `source` from `start`, precomposed or in
/// conjoining letters, and the position after them.
fn hangul_run(source: &[char], start: usize) -> (Vec<hangul::Syllable>, usize) {
    let mut out = Vec::new();
    let mut i = start;
    while i < source.len() {
        if let Some(y) = hangul::syllable(source[i]) {
            out.push(y);
            i += 1;
        } else if let Some((y, k)) = hangul::conjoined(&source[i..]) {
            out.push(y);
            i += k;
        } else {
            break;
        }
    }
    (out, i)
}

/// The name `name` in ASCII letters and digits, with a space between two
/// parts, and what it loses: a letter or a digit outside ASCII that no table
/// writes, which is dropped, or a symbol ([`is_symbol()`]), which is a break.
fn ascii_text(name: &str) -> (String, Loss) {
    let source: Vec<char> = name.chars().collect();
    let mut loss = Loss::default();
    // A Greek word makes every Greek letter of the name a letter: three Greek
    // letters side by side, or two in a name without a Latin letter. Otherwise
    // each Greek letter is a symbol, so that `αβ T cells` is
    // `alpha_beta_t_cells`, `ΔΔCt` is `delta_delta_ct`, and `χ²` is `chi2`.
    // spec: R8/io#cleaning-names
    let greek_word = {
        let mut i = 0;
        let mut longest = 0;
        while i < source.len() {
            let (letters, end) = greek_run(&source, i);
            longest = longest.max(letters.len());
            i = end.max(i + 1);
        }
        longest >= 3 || (longest == 2 && !source.iter().copied().any(is_latin_letter))
    };
    let mut text = String::with_capacity(name.len());
    let mut i = 0;
    while i < source.len() {
        let mut c = source[i];
        if greek::letter(c).is_some() {
            let (letters, end) = greek_run(&source, i);
            let after = source.get(end).copied();
            let one = letters.len() == 1;
            // `μ`, alone before a Latin letter, is the micro prefix in every name.
            if one && letters[0].base == 'μ' && after.is_some_and(is_latin_letter) {
                text.push('u');
            } else if greek_word {
                text.push_str(&greek::transcribe(&letters));
            } else {
                // Each letter of the run is a symbol, a word of its own that a
                // digit after it joins.
                for (k, l) in letters.iter().enumerate() {
                    let next = if k + 1 < letters.len() { None } else { after };
                    text.push(' ');
                    text.push_str(if l.base == 'ω' && l.upper {
                        "ohm"
                    } else {
                        greek::name(l.base)
                    });
                    if !next.is_some_and(char::is_numeric) {
                        text.push(' ');
                    }
                }
            }
            i = end;
            continue;
        }
        if hangul::syllable(c).is_some() || hangul::conjoined(&source[i..]).is_some() {
            let (syllables, end) = hangul_run(&source, i);
            text.push_str(&hangul::romanize(&syllables));
            i = end;
            continue;
        }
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
            loss.letters = true;
        } else {
            loss.symbols |= is_symbol(c);
            text.push(' ');
        }
    }
    (text, loss)
}

/// The name `name` in NFKC, each identifier character of UAX #31 kept, with a
/// space between two parts, and what it loses: a letter or a digit that is no
/// identifier character, which is dropped, a symbol, which is a break, or a
/// combining mark at the start of a part, which has no letter to mark and is
/// dropped. A zero-width non-joiner is a break and a zero-width joiner is
/// dropped.
fn kept_text(name: &str) -> (String, Loss) {
    let mut loss = Loss::default();
    let mut text = String::with_capacity(name.len());
    for c in name.nfkc() {
        if c.is_ascii_alphanumeric() {
            text.push(c);
        } else if let Some(w) = symbol_word(c) {
            text.push(' ');
            text.push_str(w);
            text.push(' ');
        } else if c == '\u{200C}' {
            text.push(' ');
        } else if c == '\u{200D}' {
        } else if !c.is_ascii()
            && unicode_normalization::char::is_combining_mark(c)
            && (text.is_empty() || text.ends_with(' '))
        {
            loss.symbols = true;
        } else if !c.is_ascii() && unicode_ident::is_xid_continue(c) {
            text.push(c);
        } else if !c.is_ascii() && c.is_alphanumeric() {
            loss.letters = true;
        } else {
            loss.symbols |= is_symbol(c);
            text.push(' ');
        }
    }
    (text, loss)
}

/// The unit symbol of [`UNITS`] that `part` equals.
fn is_unit(part: &str) -> bool {
    UNITS.binary_search(&part).is_ok()
}

/// The words of `name`, each in lowercase, and what the name loses. A word of
/// a part splits before a capital that a lowercase letter precedes, and before
/// a capital that a capital or a digit precedes and a lowercase letter follows;
/// a part that begins with one lowercase letter before a capital that a
/// capital, a digit, or the part's end follows does not split there (`eGFR`,
/// `mL`, `pH`), and a part that equals a unit symbol of [`UNITS`] is one word.
fn words(name: &str, ascii: bool) -> (Vec<String>, Loss) {
    let (text, loss) = if ascii {
        ascii_text(name)
    } else {
        kept_text(name)
    };
    let mut out = Vec::new();
    for part in text.split(' ').filter(|p| !p.is_empty()) {
        if is_unit(part) {
            out.push(part.to_lowercase());
            continue;
        }
        let chars: Vec<(usize, char)> = part.char_indices().collect();
        let mut start = 0;
        for k in 1..chars.len() {
            let c = chars[k].1;
            if !c.is_uppercase() {
                continue;
            }
            let before = chars[k - 1].1;
            let after = chars.get(k + 1).map(|&(_, a)| a);
            let acronym = k == 1
                && before.is_lowercase()
                && after.is_none_or(|a| a.is_uppercase() || a.is_numeric());
            if acronym {
                continue;
            }
            let next_lower = after.is_some_and(char::is_lowercase);
            if before.is_lowercase()
                || ((before.is_uppercase() || before.is_numeric()) && next_lower)
            {
                out.push(part[start..chars[k].0].to_lowercase());
                start = chars[k].0;
            }
        }
        out.push(part[start..].to_lowercase());
    }
    (out, loss)
}

/// The name `name` cleaned in `style`, without regard to the other names; the
/// column's position, from 1, names a name without words. With `ascii`, the
/// name is ASCII; without it, it keeps the letters of every script.
pub fn clean_name(name: &str, style: Style, ascii: bool, position: usize) -> String {
    cleaned(name, style, ascii, position).0
}

/// The name `name` cleaned in `style`, as [`clean_name()`] gives it, and what
/// the cleaning loses; a name without words loses its characters.
fn cleaned(name: &str, style: Style, ascii: bool, position: usize) -> (String, Loss) {
    let (mut w, mut loss) = words(name, ascii);
    if w.is_empty() {
        w = vec!["x".to_string(), position.to_string()];
        loss.symbols |= !loss.letters;
    } else if !w[0].chars().next().is_some_and(unicode_ident::is_xid_start) {
        w[0].insert(0, 'x');
    }
    let out = style.join(&w);
    (if is_reserved(&out) { out + "_" } else { out }, loss)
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
pub fn clean_names(names: &[&str], style: Style, ascii: bool, like: &[Like<'_>]) -> Vec<String> {
    cleaning(names, style, ascii, like).names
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
    /// Whether the name loses a letter or a digit, which a cleaning without
    /// `ascii` keeps where it is an identifier character.
    pub letters: bool,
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
    /// Whether the names are ASCII.
    pub ascii: bool,
}

/// The bases that the name `name` is numbered from, so that `name` is a base
/// followed by `_2`, `_3`, or, after a base ending in `_`, by the number alone:
/// where `name` ends in a number without a leading zero after `_`, the part
/// before the number, and that part without its `_` where it then ends in no
/// `_`.
fn numbered_bases(name: &str) -> impl Iterator<Item = &str> {
    let head = name.trim_end_matches(|c: char| c.is_ascii_digit());
    let number = &name[head.len()..];
    let is = !number.is_empty() && !number.starts_with('0');
    let head = head
        .strip_suffix('_')
        .filter(|_| is)
        .map(|bare| (head, bare));
    head.into_iter().flat_map(|(head, bare)| {
        std::iter::once(head).chain((!bare.ends_with('_')).then_some(bare))
    })
}

/// The name `base` numbered `k`: `base_k`, or `basek` after a `base` that ends
/// in `_`.
fn numbered(base: &str, k: usize) -> String {
    if base.ends_with('_') {
        format!("{base}{k}")
    } else {
        format!("{base}_{k}")
    }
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
/// holds the names and the facts that [`Cleaning::record()`] states. With
/// `ascii`, the names are ASCII; without it, they keep the letters of every
/// script.
///
/// Each step reads `like` through maps of its names, its source names, and
/// the bases of its numbered names, and the third step takes a clean name
/// when the last name of `like` numbered from it is taken, so that the
/// cleaning is linear in the columns and the names of `like`. A name already
/// clean is borrowed until the result.
///
/// spec: R8/io#cleaning-names
pub fn cleaning<'a>(names: &[&'a str], style: Style, ascii: bool, like: &[Like<'a>]) -> Cleaning {
    let n = names.len();
    // The first column of `like` of each name, and of each source name.
    let mut like_of: HashMap<&'a str, usize> = HashMap::with_capacity(like.len());
    let mut source_of: HashMap<&'a str, usize> = HashMap::new();
    for (j, l) in like.iter().enumerate() {
        like_of.entry(l.name).or_insert(j);
        if let Some(s) = l.source_name {
            source_of.entry(s).or_insert(j);
        }
    }
    let mut out: Vec<Option<Cow<'a, str>>> = vec![None; n];
    let mut given: HashSet<&'a str> = HashSet::new();
    for (i, &name) in names.iter().enumerate() {
        if like_of.contains_key(name) && given.insert(name) {
            out[i] = Some(Cow::Borrowed(name));
        }
    }
    for (i, &name) in names.iter().enumerate() {
        if out[i].is_none()
            && let Some(&j) = source_of.get(name)
            && given.insert(like[j].name)
        {
            out[i] = Some(Cow::Borrowed(like[j].name));
        }
    }
    // The name of each column that a cleaning without `like` gives before its
    // number, and what the cleaning loses.
    let clean: Vec<bool> = names.iter().map(|s| is_clean(s, style, ascii)).collect();
    let own: Vec<(Cow<'a, str>, Loss)> = names
        .iter()
        .enumerate()
        .map(|(i, &name)| {
            if clean[i] {
                (Cow::Borrowed(name), Loss::default())
            } else {
                let (c, loss) = cleaned(name, style, ascii, i + 1);
                (Cow::Owned(c), loss)
            }
        })
        .collect();
    // The third step. The remaining columns of each clean name, and, of each
    // base, the names of `like` numbered from it that no column took.
    let mut left: HashMap<&str, Vec<usize>> = HashMap::new();
    for i in (0..n).filter(|&i| out[i].is_none()) {
        left.entry(&*own[i].0).or_default().push(i);
    }
    let mut blocking: HashMap<&str, usize> = HashMap::new();
    for &t in like_of.keys().filter(|t| !given.contains(*t)) {
        for b in numbered_bases(t) {
            *blocking.entry(b).or_default() += 1;
        }
    }
    let takes = |c: &str, given: &HashSet<&str>, blocking: &HashMap<&str, usize>| {
        like_of.contains_key(c)
            && !given.contains(c)
            && left.get(c).is_some_and(|v| v.len() == 1)
            && blocking.get(c).is_none_or(|&k| k == 0)
    };
    let mut ready: Vec<&str> = left
        .keys()
        .copied()
        .filter(|c| takes(c, &given, &blocking))
        .collect();
    let mut matched = Vec::new();
    // Whether each column's name derives from its own name: kept, cleaned, or
    // numbered.
    let mut from_own = vec![false; n];
    while let Some(c) = ready.pop() {
        if !takes(c, &given, &blocking) {
            continue;
        }
        let i = left[c][0];
        let l = &like[like_of[c]];
        given.insert(l.name);
        out[i] = Some(Cow::Borrowed(l.name));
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
        for b in numbered_bases(l.name) {
            if let Some(k) = blocking.get_mut(b) {
                *k -= 1;
                if *k == 0 {
                    ready.push(b);
                }
            }
        }
    }
    matched.sort_by_key(|(i, _)| *i);
    // A column of `like` that no column took, whose clean name a remaining
    // column has: the columns of that name are numbered.
    let held: Vec<usize> = (0..n)
        .filter(|&i| {
            let c = &*own[i].0;
            out[i].is_none() && !given.contains(c) && like_of.contains_key(c)
        })
        .collect();
    let mut taken: HashSet<Cow<'a, str>> = like.iter().map(|l| Cow::Borrowed(l.name)).collect();
    for (i, &name) in names.iter().enumerate() {
        if out[i].is_none() && clean[i] && !taken.contains(name) {
            taken.insert(Cow::Borrowed(name));
            out[i] = Some(Cow::Borrowed(name));
        }
    }
    // The next number to try after each base, every number below it taken.
    let mut next: HashMap<&str, usize> = HashMap::new();
    for i in 0..n {
        if out[i].is_some() {
            continue;
        }
        from_own[i] = true;
        let base = &*own[i].0;
        let name = if taken.contains(base) {
            let k = next.entry(base).or_insert(2);
            let mut name = numbered(base, *k);
            while taken.contains(name.as_str()) {
                *k += 1;
                name = numbered(base, *k);
            }
            *k += 1;
            Cow::Owned(name)
        } else {
            own[i].0.clone()
        };
        taken.insert(name.clone());
        out[i] = Some(name);
    }
    let names_out: Vec<String> = out
        .into_iter()
        .map(|o| o.map(Cow::into_owned).unwrap_or_default())
        .collect();
    let lost: Vec<Lost> = (0..n)
        .filter(|&i| from_own[i] && own[i].1.any())
        .map(|i| Lost {
            given: names[i].to_string(),
            name: names_out[i].clone(),
            letters: own[i].1.letters,
        })
        .collect();
    // The columns of `like` of each name and numbered from each base, in the
    // order of `like`.
    let mut of_name: HashMap<&str, Vec<usize>> = HashMap::new();
    let mut of_base: HashMap<&str, Vec<usize>> = HashMap::new();
    for (j, l) in like.iter().enumerate() {
        if held.is_empty() {
            break;
        }
        of_name.entry(l.name).or_default().push(j);
        for b in numbered_bases(l.name) {
            of_base.entry(b).or_default().push(j);
        }
    }
    let mut group: HashMap<&str, usize> = HashMap::new();
    let mut numbered: Vec<Numbered> = Vec::new();
    for i in held {
        let clean = &*own[i].0;
        let column = (names[i].to_string(), names_out[i].clone());
        if let Some(&g) = group.get(clean) {
            numbered[g].columns.push(column);
            continue;
        }
        let mut of: Vec<usize> = of_base
            .get(clean)
            .into_iter()
            .flatten()
            .copied()
            .filter(|&j| !given.contains(like[j].name))
            .chain(of_name.get(clean).into_iter().flatten().copied())
            .collect();
        of.sort_unstable();
        group.insert(clean, numbered.len());
        numbered.push(Numbered {
            clean: clean.to_string(),
            columns: vec![column],
            numbered: of
                .iter()
                .filter(|&&j| like[j].name != clean)
                .map(|&j| like[j].name.to_string())
                .collect(),
            headers: of.iter().any(|&j| like[j].source_name.is_some()),
        });
    }
    Cleaning {
        names: names_out,
        lost,
        matched: matched.into_iter().map(|(_, m)| m).collect(),
        numbered,
        ascii,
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
    /// with the suggestions `ascii = FALSE`, where a name in ASCII loses a
    /// letter or a digit, `keep_names = TRUE`, and `r8rename()`. `None` where
    /// the cleaning states nothing ([`Cleaning::is_stated()`]).
    ///
    /// ```text
    /// 2 names lose characters in the cleaning. [names_cleaned]
    ///   lost: "日本" is `x_2`, "°C" is `c`
    ///   Suggestion: r8clean_names(ascii = FALSE) keeps the letters of every script in the clean names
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
        let mut suggestions = Vec::new();
        if self.ascii && self.lost.iter().any(|l| l.letters) {
            suggestions.push(Suggestion::call(
                call(function, &[("ascii", false.into())]),
                "keeps the letters of every script in the clean names",
            ));
        }
        suggestions.push(Suggestion::call(
            call(function, &[("keep_names", true.into())]),
            if self.numbered.is_empty() {
                "keeps each name as given, as the fact `source_name` of its column"
            } else {
                "keeps each name as given, as the fact `source_name` of its column, by which a later cleaning with `like` matches the column"
            },
        ));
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
    let code = "names_cleaned_repeated";
    Diagnostic::summary(
        code,
        Kind::Conversion,
        calls,
        false,
        s,
        |f, further| match f {
            Some(f) => format!("Names stated in {further} of {f}."),
            None => format!("Names stated in {further}."),
        },
    )
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::problem::RSyntax;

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

    /// A direct implementation of the rules of cleaning, each step a scan of
    /// the columns and of `like`, the reference the seeded test compares with
    /// [`cleaning()`].
    fn cleaning_by_rules(names: &[&str], style: Style, ascii: bool, like: &[Like<'_>]) -> Cleaning {
        let n = names.len();
        let mut out: Vec<Option<String>> = vec![None; n];
        let mut given: std::collections::HashSet<&str> = std::collections::HashSet::new();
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
        // number, and what the cleaning loses.
        let own: Vec<(String, Loss)> = names
            .iter()
            .enumerate()
            .map(|(i, name)| {
                if is_clean(name, style, ascii) {
                    (name.to_string(), Loss::default())
                } else {
                    cleaned(name, style, ascii, i + 1)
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
        let mut taken: std::collections::HashSet<String> =
            like.iter().map(|l| l.name.to_string()).collect();
        for (i, name) in names.iter().enumerate() {
            if out[i].is_none() && is_clean(name, style, ascii) && !taken.contains(*name) {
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
            .filter(|&i| from_own[i] && own[i].1.any())
            .map(|i| Lost {
                given: names[i].to_string(),
                name: names_out[i].clone(),
                letters: own[i].1.letters,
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
            ascii,
        }
    }

    fn snake(s: &str) -> String {
        clean_name(s, Style::Snake, true, 1)
    }

    #[test]
    fn the_reserved_words_are_sorted_once_and_are_the_five_lists() {
        assert!(RESERVED.windows(2).all(|w| w[0] < w[1]));
        let lists = [
            super::super::R_RESERVED,
            super::super::RUST_UNESCAPABLE,
            super::super::RUST_KEYWORDS,
            super::super::PYTHON_KEYWORDS,
            super::super::ECMASCRIPT_RESERVED,
        ];
        let union: std::collections::BTreeSet<&str> =
            lists.into_iter().flatten().copied().collect();
        assert_eq!(RESERVED.to_vec(), union.into_iter().collect::<Vec<_>>());
    }

    #[test]
    fn numbered_bases_are_the_bases_a_name_is_numbered_from() {
        let parts = ["", "a", "a_", "a__", "_", "sex", "x1", "x_0", "1", "if_"];
        let numbers = ["", "2", "_2", "_02", "02", "_10", "__3", "_"];
        for p in parts {
            for k in numbers {
                let name = format!("{p}{k}");
                for base in parts.iter().chain(&["a_1", "a__", "sex_", "x"]) {
                    let found = numbered_bases(&name).any(|b| b == *base);
                    assert_eq!(found, numbered_from(&name, base), "{name:?} from {base:?}");
                }
            }
        }
    }

    /// The cleaning of seeded random tables against [`cleaning_by_rules()`],
    /// every field of [`Cleaning`]: names that repeat, that are numbered, that
    /// are reserved words in each case form, and that equal the names and the
    /// source names of `like`, whose source names repeat, in every style.
    #[test]
    fn cleaning_matches_the_rules_on_seeded_tables() {
        let given = [
            "sex",
            "Sex",
            "SEX",
            "age",
            "Age (years)",
            "x",
            "x_2",
            "x2",
            "sex_2",
            "sex_3",
            "sex_02",
            "age_",
            "age__2",
            "age_2_",
            "if",
            "If",
            "IF",
            "true",
            "True",
            "TRUE",
            "self",
            "Self",
            "SELF",
            "none",
            "None",
            "NONE",
            "null",
            "Null",
            "NULL",
            "na",
            "NA",
            "Na",
            "in",
            "\u{3b1} \u{3b2} \u{3b3}",
            "\u{3bc}g",
            "Gr\u{f6}\u{df}e",
            "???",
            "",
            " ",
            "x_1",
            "value",
            "value_10",
            "Value 10",
            "a_",
            "a_1",
            "a__1",
            "_5",
            "5",
            "%fat",
            "iPhone",
            "if_",
            "true_",
            "If_2",
        ];
        let suffixes = ["", "", "", "_2", "_3", "2", " 2", "_10", "_02", "_"];
        let named = [
            "sex", "sex_2", "sex_3", "age", "age_2", "x", "x_2", "x_3", "if_", "true_", "True_",
            "self_", "none", "none_", "na", "value", "value_10", "a_", "a_1", "a_2", "age_",
            "age__2", "Sex", "SEX", "If_", "x_1",
        ];
        let mut state: u64 = 0x5eed_2026_1219;
        let mut next = |m: usize| {
            state ^= state << 13;
            state ^= state >> 7;
            state ^= state << 17;
            (state % m as u64) as usize
        };
        let mut covered = [0; 3];
        for case in 0..3000 {
            let n = if case % 60 == 0 { 300 } else { 1 + next(40) };
            let names: Vec<String> = (0..n)
                .map(|_| {
                    format!(
                        "{}{}",
                        given[next(given.len())],
                        suffixes[next(suffixes.len())]
                    )
                })
                .collect();
            let like_names: Vec<String> = (0..next(n.min(24) + 1))
                .map(|_| match next(3) {
                    0 => names[next(n)].clone(),
                    _ => named[next(named.len())].to_string(),
                })
                .collect();
            let sources: Vec<Option<String>> = like_names
                .iter()
                .map(|_| match next(4) {
                    0 | 1 => None,
                    2 => Some(names[next(n)].clone()),
                    _ => Some(given[next(given.len())].to_string()),
                })
                .collect();
            let like: Vec<Like<'_>> = like_names
                .iter()
                .zip(&sources)
                .map(|(name, s)| Like {
                    name,
                    source_name: s.as_deref(),
                })
                .collect();
            let refs: Vec<&str> = names.iter().map(String::as_str).collect();
            let style = Style::ALL[next(6)].1;
            let ascii = next(3) > 0;
            let got = cleaning(&refs, style, ascii, &like);
            assert_eq!(
                got,
                cleaning_by_rules(&refs, style, ascii, &like),
                "case {case}: {refs:?}, like {like:?}, {style:?}, ascii {ascii}"
            );
            let held = [
                !got.lost.is_empty(),
                !got.matched.is_empty(),
                !got.numbered.is_empty(),
            ];
            for (c, h) in covered.iter_mut().zip(held) {
                *c += usize::from(h);
            }
        }
        // Each fact of a cleaning holds in many of the cases.
        assert!(covered.iter().all(|&c| c >= 50), "{covered:?}");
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
        assert_eq!(snake("Ελληνικά name"), "ellinika_name");
        assert_eq!(snake("café"), "cafe");
    }

    #[test]
    fn six_styles() {
        let of = |s: Style| clean_name("Age in Years", s, true, 1);
        assert_eq!(of(Style::Snake), "age_in_years");
        assert_eq!(of(Style::Camel), "ageInYears");
        assert_eq!(of(Style::Pascal), "AgeInYears");
        assert_eq!(of(Style::UpperSnake), "AGE_IN_YEARS");
        assert_eq!(of(Style::Sentence), "Age_in_years");
        assert_eq!(of(Style::Title), "Age_In_Years");
        assert_eq!(clean_name("true", Style::Pascal, true, 1), "True_");
    }

    #[test]
    fn collisions_numbered_and_clean_names_kept() {
        let got = clean_names(&["Age", "age", "AGE", "a b"], Style::Snake, true, &[]);
        assert_eq!(got, ["age_2", "age", "age_3", "a_b"]);
        for (_, st) in Style::ALL {
            let names = ["Age", "age", "AGE", "a b c", "if", "", "2nd"];
            let once = clean_names(&names, st, true, &[]);
            let refs: Vec<&str> = once.iter().map(String::as_str).collect();
            assert_eq!(clean_names(&refs, st, true, &[]), once, "{}", st.name());
            assert!(once.iter().all(|n| is_clean(n, st, true)), "{once:?}");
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
        let got = clean_names(&["Sex", "Age (y)", "sex", "BMI"], Style::Snake, true, &like);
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
            true,
            &[],
        );
        assert_eq!(
            c.names,
            ["x_1", "ell_gdp", "temp_c", "age_years", "age_65", "x_6"]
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
                ("Temp (°C)", "temp_c"),
                ("Age <65", "age_65"),
                ("???", "x_6")
            ]
        );
        // A diacritic, a transliterated letter, and punctuation lose nothing.
        let c = cleaning(
            &["Größe", "café", "Patient\u{2019}s age"],
            Style::Snake,
            true,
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
            true,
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
        let c = cleaning(&["SBP"], Style::Snake, true, &like(&[("sbp", None)]));
        assert_eq!(c.names, ["sbp"]);
        assert!(!c.is_stated());
        // Two columns of one clean name, and a numbered name: both numbered.
        let c = cleaning(
            &["SEX", "Sex"],
            Style::Snake,
            true,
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
            true,
            &like(&[("sex", None), ("sex_2", Some("SEX"))]),
        );
        assert_eq!(c.names, ["sex_2", "sex"]);
        assert!(!c.is_stated());
        // A name of `like` goes to the column of that name before one of that
        // header, in any column order.
        let c = cleaning(
            &["Age (Years)", "age_years"],
            Style::Snake,
            true,
            &like(&[("age_years", Some("Age (Years)"))]),
        );
        assert_eq!(c.names, ["age_years_2", "age_years"]);
    }

    #[test]
    fn the_message_states_the_lost_names_with_the_suggestion_to_keep_them() {
        let c = cleaning(&["日本", "BMI"], Style::Snake, true, &[]);
        let d = c.record("R8::clean_names", &RSyntax).unwrap();
        assert_eq!(d.code, "names_cleaned");
        assert_eq!(d.headline, "1 name loses characters in the cleaning.");
        assert_eq!(d.detail.as_deref(), Some("  lost: \"日本\" is `x_1`"));
        assert_eq!(
            d.suggestions[0].text(&RSyntax),
            "r8clean_names(ascii = FALSE) keeps the letters of every script in the clean names"
        );
        assert_eq!(
            d.suggestions[1].text(&RSyntax),
            "r8clean_names(keep_names = TRUE) keeps each name as given, as the fact `source_name` of its column"
        );
        // A name that loses a symbol alone is suggested `keep_names` alone.
        let c = cleaning(&["Temp (°C)"], Style::Snake, true, &[]);
        let d = c.record("R8::clean_names", &RSyntax).unwrap();
        assert_eq!(d.suggestions.len(), 1);
        let r = repeated(&[("R8::clean_names".into(), 3)], &RSyntax).unwrap();
        assert_eq!(
            r.headline,
            "Names stated in 3 further calls of `r8clean_names()`."
        );
    }

    #[test]
    fn greek_words_follow_elot_743() {
        assert_eq!(snake("Ελλ GDP"), "ell_gdp");
        assert_eq!(snake("Ηλικία (έτη)"), "ilikia_eti");
        assert_eq!(snake("ΗΛΙΚΙΑ"), "ilikia");
        assert_eq!(snake("Αρτηριακή πίεση"), "artiriaki_piesi");
        assert_eq!(snake("Αυτοκίνητο"), "aftokinito");
        assert_eq!(snake("Ευάγγελος"), "evangelos");
        assert_eq!(snake("ΘέσηΑσθενούς"), "thesi_asthenous");
        assert_eq!(snake("Ομάδα Α"), "omada_a");
        assert_eq!(snake("ἄνθρωπος"), "anthropos");
        assert_eq!(snake("Ηλικ\u{03b9}\u{0301}α"), "ilikia");
        assert_eq!(
            clean_name("Θέση ασθενούς", Style::Camel, true, 1),
            "thesiAsthenous"
        );
    }

    #[test]
    fn cyrillic_and_hangul_take_their_tables() {
        assert_eq!(snake("Возраст"), "vozrast");
        assert_eq!(snake("Щит"), "shchit");
        assert_eq!(snake("Хемоглобин"), "khemoglobin");
        assert_eq!(snake("Юлия"), "iuliia");
        assert_eq!(snake("Объём"), "obieem");
        assert_eq!(snake("Мальчик"), "malchik");
        assert_eq!(snake("Жизнь"), "zhizn");
        assert_eq!(snake("ЖИЗНЬ"), "zhizn");
        assert_eq!(snake("Вага"), "vaga");
        assert_eq!(snake("혈압"), "hyeorap");
        assert_eq!(snake("수축기 혈압"), "suchukgi_hyeorap");
        assert_eq!(snake("혈압BP"), "hyeorap_bp");
    }

    #[test]
    fn greek_letters_in_a_name_of_latin_letters_are_symbols() {
        assert_eq!(snake("Dose (\u{00b5}g)"), "dose_ug");
        assert_eq!(snake("Dose (\u{03bc}g)"), "dose_ug");
        assert_eq!(snake("Dose (mg)"), "dose_mg");
        assert_eq!(snake("\u{00b5}L"), "ul");
        assert_eq!(snake("\u{00b5}mol/L"), "umol_l");
        assert_eq!(snake("Δ weight"), "delta_weight");
        assert_eq!(snake("α-amylase"), "alpha_amylase");
        assert_eq!(snake("χ²"), "chi2");
        assert_eq!(snake("β2-microglobulin"), "beta2_microglobulin");
        assert_eq!(snake("IL-1β"), "il_1_beta");
        assert_eq!(snake("TNF-α"), "tnf_alpha");
        assert_eq!(snake("γGT"), "gamma_gt");
        assert_eq!(snake("17β-estradiol"), "x17_beta_estradiol");
        assert_eq!(snake("Resistance (Ω)"), "resistance_ohm");
        assert_eq!(snake("Resistance (\u{2126})"), "resistance_ohm");
        assert_eq!(snake("kΩ"), "k_ohm");
        assert_eq!(snake("ω"), "omega");
        assert_eq!(snake("λ"), "lambda_");
        // A Greek name keeps the micro prefix.
        assert_eq!(snake("Δόση (\u{00b5}g)"), "dosi_ug");
        // Two Greek letters side by side beside Latin letters are symbols; three
        // make a Greek word, and so do two in a name without a Latin letter.
        assert_eq!(snake("αβ T cells"), "alpha_beta_t_cells");
        assert_eq!(snake("γδ T cells"), "gamma_delta_t_cells");
        assert_eq!(snake("ΔΔCt"), "delta_delta_ct");
        assert_eq!(snake("Ελλ GDP"), "ell_gdp");
        assert_eq!(snake("Το"), "to");
        assert_eq!(snake("Ομάδα Α"), "omada_a");
    }

    #[test]
    fn a_leading_lowercase_letter_joins_the_acronym_after_it() {
        assert_eq!(snake("eGFR"), "egfr");
        assert_eq!(snake("mRNA"), "mrna");
        assert_eq!(snake("mRNASeq"), "mrna_seq");
        assert_eq!(snake("pO2"), "po2");
        assert_eq!(snake("pH"), "ph");
        assert_eq!(snake("mL"), "ml");
        assert_eq!(snake("Glucose mg/dL"), "glucose_mg_dl");
        for (tnm, to) in [
            ("cT", "ct"),
            ("pT", "pt"),
            ("cN", "cn"),
            ("pN", "pn"),
            ("cM", "cm"),
        ] {
            assert_eq!(snake(tnm), to);
        }
        assert_eq!(snake("pValue"), "p_value");
        assert_eq!(snake("nPatients"), "n_patients");
        assert_eq!(snake("userID"), "user_id");
        assert_eq!(snake("HbA1c"), "hb_a1c");
        assert_eq!(snake("SBP (mmHg)"), "sbp_mmhg");
        assert_eq!(snake("sbp-mmHg"), "sbp_mmhg");
        assert_eq!(snake("kPa"), "kpa");
        assert_eq!(snake("MeV"), "mev");
        assert_eq!(snake("\u{00b5}Sv"), "usv");
    }

    #[test]
    fn without_ascii_the_letters_of_every_script_stay() {
        let kept = |s: &str, st: Style| clean_name(s, st, false, 1);
        assert_eq!(kept("Ηλικία (έτη)", Style::Snake), "ηλικία_έτη");
        assert_eq!(kept("ΟΔΟΣ", Style::Snake), "οδος");
        assert_eq!(kept("患者の年齢 (歳)", Style::Snake), "患者の年齢_歳");
        assert_eq!(kept("患者の年齢 (歳)", Style::Camel), "患者の年齢歳");
        assert_eq!(kept("Größe", Style::Snake), "größe");
        assert_eq!(kept("Größe", Style::UpperSnake), "GRÖSSE");
        assert_eq!(kept("café", Style::Snake), "café");
        assert_eq!(kept("cafe\u{0301}", Style::Snake), "café");
        assert_eq!(kept("Dose (\u{00b5}g)", Style::Snake), "dose_\u{03bc}g");
        assert_eq!(kept("θέση ασθενούς", Style::Pascal), "ΘέσηΑσθενούς");
        assert_eq!(kept("% λίπος", Style::Snake), "percent_λίπος");
        assert_eq!(kept("２nd", Style::Snake), "x2nd");
        assert_eq!(kept("ｉｆ", Style::Snake), "if_");
        assert_eq!(kept("आयु", Style::Snake), "आयु");
        assert_eq!(kept("می\u{200C}خواهم", Style::Snake), "می_خواهم");
        // Every name is clean, and a second cleaning gives it back.
        for (_, st) in Style::ALL {
            let names = [
                "Ηλικία (έτη)",
                "患者の年齢 (歳)",
                "Größe",
                "ΟΔΟΣ",
                "Age",
                "आयु",
            ];
            let once = clean_names(&names, st, false, &[]);
            let refs: Vec<&str> = once.iter().map(String::as_str).collect();
            assert_eq!(clean_names(&refs, st, false, &[]), once, "{}", st.name());
            assert!(once.iter().all(|n| is_clean(n, st, false)), "{once:?}");
        }
        assert!(!is_clean("ηλικία", Style::Snake, true));
        assert!(!is_clean("Ηλικία", Style::Snake, false));
        let c = cleaning(&["日本"], Style::Snake, false, &[]);
        assert_eq!(c.names, ["日本"]);
        assert!(c.lost.is_empty());
    }
}

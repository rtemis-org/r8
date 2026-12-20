//! Greek letters in a clean name in ASCII: a word by ELOT 743, the
//! transcription of ISO 843 (Type 2), and a letter used as a symbol by its
//! English name.
//!
//! The values follow the UN's form of ELOT 743 (1987): `η` i, `υ` y, `ω` o,
//! `β` v, `θ` th, `χ` ch, `ψ` ps, `ξ` x; `ου` ou; `αυ`, `ευ`, `ηυ` as av, ev,
//! iv before a vowel or `β γ δ ζ λ μ ν ρ`, as af, ef, if before
//! `θ κ ξ π σ τ φ χ ψ` and at a word's end; `μπ` b at a word's start and end
//! and mp inside; `γ` n before `γ`, `ξ`, or `χ`. An accent on the vowel before
//! `υ`, or a dialytika on `υ`, keeps the two letters apart (`άυλος` aylos,
//! `αϋπνία` aypnia). Accents, breathings, and the iota subscript write
//! nothing.
//!
//! spec: R8/io#cleaning-names

use super::transliteration::{GREEK, GREEK_LETTERS};

/// A Greek letter of a word, with the marks that the transcription reads.
#[derive(Debug, Clone, Copy)]
pub(super) struct Letter {
    /// The base letter in lowercase, `σ` for `ς` and `ϲ`.
    pub base: char,
    /// Whether the letter is a capital.
    pub upper: bool,
    /// Whether the letter carries an accent.
    pub accent: bool,
    /// Whether the letter carries a dialytika.
    pub dialytika: bool,
}

/// The Greek letter `c` (the micro sign and the ohm sign among them), or
/// `None`.
pub(super) fn letter(c: char) -> Option<Letter> {
    if c.is_ascii() {
        return None;
    }
    let i = GREEK.binary_search_by(|(k, _, _)| k.cmp(&c)).ok()?;
    let (_, base, flags) = GREEK[i];
    Some(Letter {
        base,
        upper: flags & 1 != 0,
        accent: flags & 2 != 0,
        dialytika: flags & 4 != 0,
    })
}

/// The marks of a decomposed letter that the transcription reads: `Some(true)`
/// for an accent, `Some(false)` for a dialytika, and both for U+0344.
pub(super) fn mark(c: char) -> Option<(bool, bool)> {
    match c {
        '\u{0300}' | '\u{0301}' | '\u{0340}' | '\u{0341}' | '\u{0342}' => Some((true, false)),
        '\u{0308}' => Some((false, true)),
        '\u{0344}' => Some((true, true)),
        _ => None,
    }
}

/// The value of the base letter `base` in ELOT 743 and its English name.
fn values(base: char) -> (&'static str, &'static str) {
    GREEK_LETTERS
        .iter()
        .find(|(b, _, _)| *b == base)
        .map_or(("", ""), |&(_, v, n)| (v, n))
}

/// The English name of the Greek letter `base`, which a letter used as a
/// symbol takes (`delta`, `lambda`).
pub(super) fn name(base: char) -> &'static str {
    values(base).1
}

fn is_voiceless(b: char) -> bool {
    matches!(b, 'θ' | 'κ' | 'ξ' | 'π' | 'σ' | 'τ' | 'φ' | 'χ' | 'ψ')
}

/// The word `letters`, a run of Greek letters, written in ASCII by ELOT 743.
/// A part that a capital begins is in capitals, or capitalized where the letter
/// after its first is lowercase (`Θέση` Thesi, `ΘΕΣΗ` THESI, `Αυτό` Afto).
pub(super) fn transcribe(letters: &[Letter]) -> String {
    let n = letters.len();
    let mut out = String::with_capacity(n * 2);
    let mut i = 0;
    while i < n {
        let l = letters[i];
        let next = letters.get(i + 1);
        let (text, count): (String, usize) = match (l.base, next) {
            ('α' | 'ε' | 'η', Some(u)) if u.base == 'υ' && !l.accent && !u.dialytika => {
                let v = match letters.get(i + 2) {
                    Some(a) if is_voiceless(a.base) => "f",
                    Some(_) => "v",
                    None => "f",
                };
                (format!("{}{v}", values(l.base).0), 2)
            }
            ('ο', Some(u)) if u.base == 'υ' && !l.accent && !u.dialytika => ("ou".to_string(), 2),
            ('μ', Some(p)) if p.base == 'π' => {
                let edge = i == 0 || i + 2 == n;
                ((if edge { "b" } else { "mp" }).to_string(), 2)
            }
            ('γ', Some(g)) if matches!(g.base, 'γ' | 'ξ' | 'χ') => ("n".to_string(), 1),
            (b, _) => (values(b).0.to_string(), 1),
        };
        if l.upper {
            // The letter after the part's first: the pair's second, or the next.
            let after = letters.get(i + 1);
            if text.len() > 1 && after.is_some_and(|a| !a.upper) {
                let mut c = text.chars();
                out.extend(c.next().map(|f| f.to_ascii_uppercase()));
                out.push_str(c.as_str());
            } else {
                out.push_str(&text.to_ascii_uppercase());
            }
        } else {
            out.push_str(&text);
        }
        i += count;
    }
    out
}

#[cfg(test)]
mod tests {
    use super::*;

    fn word(s: &str) -> String {
        let mut letters: Vec<Letter> = Vec::new();
        for c in s.chars() {
            if let Some(l) = letter(c) {
                letters.push(l);
            } else if let (Some((a, d)), Some(last)) = (mark(c), letters.last_mut()) {
                last.accent |= a;
                last.dialytika |= d;
            }
        }
        transcribe(&letters)
    }

    #[test]
    fn elot_743_writes_the_pairs_by_the_letters_around_them() {
        assert_eq!(word("Αυτοκίνητο"), "Aftokinito");
        assert_eq!(word("αύριο"), "avrio");
        assert_eq!(word("Ευάγγελος"), "Evangelos");
        assert_eq!(word("ευχή"), "efchi");
        assert_eq!(word("άυλος"), "aylos");
        assert_eq!(word("αϋπνία"), "aypnia");
        assert_eq!(word("Λαμπρός"), "Lampros");
        assert_eq!(word("Μπάμπης"), "Bampis");
        assert_eq!(word("λόμπ"), "lob");
        assert_eq!(word("Άγγελος"), "Angelos");
        assert_eq!(word("Σφίγξ"), "Sfinx");
        assert_eq!(word("μελαγχολία"), "melancholia");
        assert_eq!(word("ντομάτα"), "ntomata");
        assert_eq!(word("γκρεμός"), "gkremos");
        assert_eq!(word("ουρά"), "oura");
        assert_eq!(word("ψυχή"), "psychi");
    }

    #[test]
    fn capitals_of_two_letters_follow_the_letter_after() {
        assert_eq!(word("ΘΕΣΗ"), "THESI");
        assert_eq!(word("Θέση"), "Thesi");
        assert_eq!(word("ΑΥΤΟ"), "AFTO");
        assert_eq!(word("Ουρά"), "Oura");
        assert_eq!(word("ΧΡΟΝΟΣ"), "CHRONOS");
        assert_eq!(word("ΜΠΑΜΠΗΣ"), "BAMPIS");
    }

    #[test]
    fn polytonic_and_decomposed_letters_write_their_base() {
        assert_eq!(word("ἄνθρωπος"), "anthropos");
        assert_eq!(word("ᾠδή"), "odi");
        assert_eq!(word("Ἑλλάς"), "Ellas");
        // α followed by a combining acute, then υ: the accent splits the pair.
        assert_eq!(word("α\u{0301}υλος"), "aylos");
        assert_eq!(word("αυ\u{0308}πνια"), "aypnia");
    }
}

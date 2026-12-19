//! Hangul in a clean name in ASCII, by the Revised Romanization of Korean
//! (2000) with the sound changes that the letters decide.
//!
//! A syllable is decomposed into its letters by Unicode's arithmetic (an
//! initial consonant, a vowel, and an optional final consonant), and a run of
//! conjoining letters (U+1100 to U+11FF, the decomposed form) is composed into
//! syllables first. Each letter takes its value from the tables of
//! `tools/transliteration.py`, and between two syllables of a word:
//!
//! - a final consonant carries to a syllable that begins with `ㅇ` with its own
//!   value, and of a pair of finals the second carries (`혈압` hyeorap, `닭이`
//!   dalgi); a final `ㅎ` there writes nothing (`좋아` joa);
//! - a final `ㅎ` (alone or after `ㄴ` or `ㄹ`) makes `ㄱ`, `ㄷ`, `ㅈ` after it
//!   `k`, `t`, `ch` (`좋고` joko), and before `ㄴ` is `n`;
//! - a final of the sound k, t, or p before `ㄴ` or `ㅁ` is ng, n, or m
//!   (`국물` gungmul);
//! - an initial `ㄹ` after a final other than `ㄹ` and `ㄴ` is `n`, the final of
//!   the sound k or p then ng or m (`종로` jongno, `독립` dongnip); `ㄹ` after
//!   `ㄹ` or `ㄴ`, and `ㄴ` after `ㄹ`, are `ll` (`신라` silla, `별내` byeollae).
//!
//! The changes that the word's grammar decides take the rules above:
//! palatalization (`같이` gati, where RR writes gachi), the `ㄴ` inserted in a
//! compound, `ㄴㄹ` as nn (`의견란` uigyeollan, where RR writes uigyeonnan), the
//! aspiration of `ㄱ`, `ㄷ`, `ㅂ` before `ㅎ` in a verb (written `k h`, as RR
//! writes a noun, `묵호` mukho), and a final before a word that begins with a
//! vowel in a compound (`옷안` osan, where RR writes odan).
//!
//! spec: R8/io#cleaning-names

use super::transliteration::{HANGUL_FINALS, HANGUL_INITIALS, HANGUL_VOWELS};

const BASE: u32 = 0xAC00;
const LAST: u32 = 0xD7A3;
/// The initial `ㅇ`, `ㄴ`, `ㄹ`, `ㅁ`, `ㄱ`, `ㄷ`, `ㅈ`, and `ㅅ`, by their index.
const IEUNG: usize = 11;
const NIEUN: usize = 2;
const RIEUL: usize = 5;
const MIEUM: usize = 6;
const KIYEOK: usize = 0;
const TIKEUT: usize = 3;
const CIEUC: usize = 12;
const SIOS: usize = 9;

/// A syllable by the indices of its letters: initial, vowel, and final (0 for
/// none).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) struct Syllable {
    pub initial: usize,
    pub vowel: usize,
    pub last: usize,
}

impl Syllable {
    /// The precomposed syllable of the letters.
    pub fn char(self) -> char {
        char::from_u32(BASE + ((self.initial * 21 + self.vowel) * 28 + self.last) as u32)
            .unwrap_or('\u{FFFD}')
    }
}

/// The syllable `c`, a precomposed syllable of Hangul, or `None`.
pub(super) fn syllable(c: char) -> Option<Syllable> {
    let s = (c as u32).checked_sub(BASE).filter(|_| c as u32 <= LAST)? as usize;
    Some(Syllable {
        initial: s / 588,
        vowel: (s % 588) / 28,
        last: s % 28,
    })
}

/// The syllable that the conjoining letters at the start of `chars` compose,
/// with the count of letters it takes: an initial (U+1100 to U+1112) and a
/// vowel (U+1161 to U+1175), and a final (U+11A8 to U+11C2) where one follows.
pub(super) fn conjoined(chars: &[char]) -> Option<(Syllable, usize)> {
    let l = (*chars.first()? as u32)
        .checked_sub(0x1100)
        .filter(|&l| l < 19)?;
    let v = (*chars.get(1)? as u32)
        .checked_sub(0x1161)
        .filter(|&v| v < 21)?;
    let t = chars.get(2).and_then(|&t| {
        (t as u32)
            .checked_sub(0x11A7)
            .filter(|&t| (1..28).contains(&t))
    });
    Some((
        Syllable {
            initial: l as usize,
            vowel: v as usize,
            last: t.unwrap_or(0) as usize,
        },
        if t.is_some() { 3 } else { 2 },
    ))
}

/// The sound of the final `t` at a word's end: `'k'`, `'t'`, `'p'`, `'n'`,
/// `'l'`, `'m'`, `'g'` (ng), or `' '` for none.
fn sound(t: usize) -> char {
    match HANGUL_FINALS[t] {
        "" => ' ',
        "ng" => 'g',
        s => s.chars().next().unwrap_or(' '),
    }
}

/// The final `t` of a syllable and the initial `l` of the next, as the
/// boundary between them writes them.
fn boundary(t: usize, l: usize) -> (&'static str, &'static str) {
    let initial = HANGUL_INITIALS[l];
    if t == 0 {
        return ("", initial);
    }
    if l == IEUNG {
        // The final carries to the syllable, the second of a pair.
        return match t {
            3 => ("k", "s"),
            5 => ("n", "j"),
            6 => ("", "n"),
            9 => ("l", "g"),
            10 => ("l", "m"),
            11 => ("l", "b"),
            12 => ("l", "s"),
            13 => ("l", "t"),
            14 => ("l", "p"),
            15 => ("", "r"),
            18 => ("p", "s"),
            21 => ("ng", ""),
            27 => ("", ""),
            1 => ("", "g"),
            2 => ("", "kk"),
            4 => ("", "n"),
            7 => ("", "d"),
            8 => ("", "r"),
            16 => ("", "m"),
            17 => ("", "b"),
            19 => ("", "s"),
            20 => ("", "ss"),
            22 => ("", "j"),
            23 => ("", "ch"),
            24 => ("", "k"),
            25 => ("", "t"),
            26 => ("", "p"),
            _ => (HANGUL_FINALS[t], initial),
        };
    }
    // A final `ㅎ`, alone or after `ㄴ` or `ㄹ`.
    let h = match t {
        27 => Some(""),
        6 => Some("n"),
        15 => Some("l"),
        _ => None,
    };
    if let Some(rest) = h {
        match l {
            KIYEOK => return (rest, "k"),
            TIKEUT => return (rest, "t"),
            CIEUC => return (rest, "ch"),
            SIOS => return (rest, "s"),
            NIEUN if t == 27 => return ("n", "n"),
            _ => {}
        }
    }
    let s = sound(t);
    match l {
        NIEUN | MIEUM => match s {
            'k' => ("ng", initial),
            't' => ("n", initial),
            'p' => ("m", initial),
            'l' if l == NIEUN => ("l", "l"),
            _ => (HANGUL_FINALS[t], initial),
        },
        RIEUL => match s {
            'l' | 'n' => ("l", "l"),
            'k' | 'g' => ("ng", "n"),
            'p' | 'm' => ("m", "n"),
            't' => ("n", "n"),
            _ => (HANGUL_FINALS[t], initial),
        },
        _ => (HANGUL_FINALS[t], initial),
    }
}

/// The word `syllables`, a run of Hangul, written in ASCII.
pub(super) fn romanize(syllables: &[Syllable]) -> String {
    let mut out = String::with_capacity(syllables.len() * 4);
    let mut initial = syllables.first().map_or("", |s| HANGUL_INITIALS[s.initial]);
    for (k, s) in syllables.iter().enumerate() {
        out.push_str(initial);
        out.push_str(HANGUL_VOWELS[s.vowel]);
        match syllables.get(k + 1) {
            Some(next) => {
                let (last, first) = boundary(s.last, next.initial);
                out.push_str(last);
                initial = first;
            }
            None => out.push_str(HANGUL_FINALS[s.last]),
        }
    }
    out
}

#[cfg(test)]
mod tests {
    use super::*;

    fn word(s: &str) -> String {
        let chars: Vec<char> = s.chars().collect();
        let mut out = Vec::new();
        let mut i = 0;
        while i < chars.len() {
            if let Some(y) = syllable(chars[i]) {
                out.push(y);
                i += 1;
            } else if let Some((y, k)) = conjoined(&chars[i..]) {
                out.push(y);
                i += k;
            } else {
                i += 1;
            }
        }
        romanize(&out)
    }

    #[test]
    fn letters_take_their_values_by_place() {
        assert_eq!(word("나이"), "nai");
        assert_eq!(word("성별"), "seongbyeol");
        assert_eq!(word("체중"), "chejung");
        assert_eq!(word("박"), "bak");
        assert_eq!(word("값"), "gap");
        assert_eq!(word("라면"), "ramyeon");
    }

    #[test]
    fn sound_changes_that_the_letters_decide() {
        assert_eq!(word("혈압"), "hyeorap");
        assert_eq!(word("닭이"), "dalgi");
        assert_eq!(word("좋아"), "joa");
        assert_eq!(word("좋고"), "joko");
        assert_eq!(word("국물"), "gungmul");
        assert_eq!(word("종로"), "jongno");
        assert_eq!(word("독립"), "dongnip");
        assert_eq!(word("신라"), "silla");
        assert_eq!(word("별내"), "byeollae");
        assert_eq!(word("입원일"), "ibwonil");
        assert_eq!(word("수축기혈압"), "suchukgihyeorap");
        assert_eq!(word("진단명"), "jindanmyeong");
    }

    #[test]
    fn decomposed_syllables_compose() {
        // 혈압 in conjoining letters: ᄒ ᅧ ᆯ ᄋ ᅡ ᆸ.
        assert_eq!(
            word("\u{1112}\u{1167}\u{11af}\u{110b}\u{1161}\u{11b8}"),
            "hyeorap"
        );
    }
}

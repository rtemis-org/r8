//! The strings that `trim()`, `to_lowercase()`, and `to_uppercase()` give, of one
//! string and of a block of rows.

use std::borrow::Cow;

use super::compile::{Expr, Op};
use crate::memory::{self, MemoryRefusal};

/// The part of the memory that the strings of a block take.
const STRINGS: &str = "the strings that a function writes";

/// The string that `op` gives for `text`: `Trim` without the white space at both
/// ends, by Unicode's property `White_Space`, the no-break space included;
/// `ToLowercase` and `ToUppercase` by Unicode's full case mapping, without a locale.
pub(super) fn changed(op: Op, text: &str) -> String {
    match op {
        Op::ToLowercase => text.to_lowercase(),
        Op::ToUppercase => text.to_uppercase(),
        _ => text.trim().to_string(),
    }
}

/// Writes [`changed()`] of `text` at the end of `out`, whose room is reserved
/// first. The lowercase of a text with a capital sigma is outside that room for one
/// word at a time: `str::to_lowercase()` allocates each word that it gives.
fn write(op: Op, text: &str, out: &mut String) -> Result<(), MemoryRefusal> {
    let text = if op == Op::Trim { text.trim() } else { text };
    if op == Op::Trim || text.is_ascii() {
        memory::try_reserve_text(out, text.len(), STRINGS)?;
        let at = out.len();
        out.push_str(text);
        match op {
            Op::ToLowercase => out[at..].make_ascii_lowercase(),
            Op::ToUppercase => out[at..].make_ascii_uppercase(),
            _ => {}
        }
        return Ok(());
    }
    // The case mapping of a character takes at most three times its bytes.
    memory::try_reserve_text(out, text.len().saturating_mul(3), STRINGS)?;
    if op == Op::ToUppercase {
        out.extend(text.chars().flat_map(char::to_uppercase));
    } else if text.contains('Σ') {
        // The one letter whose lowercase depends on its place, `ς` at the end of a
        // word. White space ends a word.
        for word in text.split_inclusive(char::is_whitespace) {
            out.push_str(&word.to_lowercase());
        }
    } else {
        out.extend(text.chars().flat_map(char::to_lowercase));
    }
    Ok(())
}

/// [`changed()`] of `text`, a part of it where `op` is `Trim` and it is borrowed.
pub(super) fn changed_cell<'a>(op: Op, text: Cow<'a, str>) -> Result<Cow<'a, str>, MemoryRefusal> {
    match text {
        Cow::Borrowed(text) if op == Op::Trim => Ok(Cow::Borrowed(text.trim())),
        text => {
            let mut out = String::new();
            write(op, &text, &mut out)?;
            Ok(Cow::Owned(out))
        }
    }
}

/// [`changed()`] of each of `texts`, the levels of a factor.
pub(super) fn changed_levels(
    op: Op,
    texts: &[Cow<'_, str>],
    part: &'static str,
) -> Result<Vec<Cow<'static, str>>, MemoryRefusal> {
    let mut out = memory::try_with_capacity(texts.len(), part)?;
    for text in texts {
        let mut to = String::new();
        write(op, text, &mut to)?;
        out.push(Cow::Owned(to));
    }
    Ok(out)
}

/// The strings of a block that a function wrote, in one buffer.
pub(super) struct Written {
    bytes: String,
    /// The end of the string of each row in `bytes`.
    ends: Vec<usize>,
}

impl Written {
    /// No string, with room for the ends of `rows`.
    pub fn with_capacity(rows: usize) -> Result<Written, MemoryRefusal> {
        Ok(Written {
            bytes: String::new(),
            ends: memory::try_with_capacity(rows, STRINGS)?,
        })
    }

    /// Adds [`changed()`] of `text`, the string of the next row.
    pub fn push(&mut self, op: Op, text: &str) -> Result<(), MemoryRefusal> {
        write(op, text, &mut self.bytes)?;
        self.push_empty()
    }

    /// Adds an empty string: a missing cell holds one, beside its state.
    pub fn push_empty(&mut self) -> Result<(), MemoryRefusal> {
        memory::try_push(&mut self.ends, self.bytes.len(), STRINGS)
    }

    /// The string of row `i` of the block.
    pub fn get(&self, i: usize) -> &str {
        let start = i.checked_sub(1).map_or(0, |i| self.ends[i]);
        &self.bytes[start..self.ends[i]]
    }
}

/// `(expression, constant) -> (the case function, the constant in its case)`:
/// the constant that `text` has to be to occur in a string of `e`, where a case
/// function gives `e`, also within `trim()`, and `text` is in another case; `None`
/// where `text` can occur. The function maps each character that it gives
/// to itself, so that a string of `e` holds no character that it changes.
pub(super) fn in_its_case(e: &Expr, text: &str) -> Option<(Op, String)> {
    match e {
        Expr::Op(Op::Trim, args) => in_its_case(args.first()?, text),
        Expr::Op(op @ (Op::ToLowercase | Op::ToUppercase), _) => {
            let mut fixed = String::with_capacity(text.len());
            // By character: `σ` and `ς` are both in lowercase, wherever they stand.
            for c in text.chars() {
                match op {
                    Op::ToLowercase => fixed.extend(c.to_lowercase()),
                    _ => fixed.extend(c.to_uppercase()),
                }
            }
            (fixed != text).then_some((*op, fixed))
        }
        _ => None,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    const OPS: [Op; 3] = [Op::Trim, Op::ToLowercase, Op::ToUppercase];

    /// The buffer of a block holds what one string gives, for letters whose case
    /// takes more bytes or characters, for the two forms of é, and for the final sigma.
    #[test]
    fn a_block_holds_the_string_of_each_row() {
        let texts = [
            "",
            "  ",
            "\u{a0} 5 mg\t\n",
            "Aspirin",
            "Straße",
            "ΟΔΟΣ ΣΑΣ, Σ",
            "ΑΣ\u{301} ΑΣ.Α",
            "İstanbul ı",
            "É e\u{301} ŉ ΐ ﬁ",
            "Ⱥ",
            "日本",
        ];
        for op in OPS {
            let mut block = Written::with_capacity(2).unwrap();
            for text in texts {
                block.push(op, text).unwrap();
                block.push_empty().unwrap();
            }
            let cells = texts.map(Cow::Borrowed);
            let levels = changed_levels(op, &cells, STRINGS).unwrap();
            for (i, text) in texts.iter().enumerate() {
                let want = changed(op, text);
                assert_eq!(block.get(2 * i), want, "{op:?} {text:?}");
                assert_eq!(block.get(2 * i + 1), "");
                assert_eq!(levels[i], want);
                assert_eq!(changed_cell(op, cells[i].clone()).unwrap(), want);
                let owned = Cow::Owned(text.to_string());
                assert_eq!(changed_cell(op, owned).unwrap(), want);
            }
        }
        assert_eq!(changed(Op::Trim, "\u{a0} 5 mg\t\n"), "5 mg");
        assert_eq!(changed(Op::ToLowercase, "ΟΔΟΣ ΣΑΣ, Σ"), "οδος σας, σ");
        assert_eq!(changed(Op::ToUppercase, "Straße"), "STRASSE");
    }

    /// The allocator's refusal of the ends of a block, of its strings, or of the
    /// levels is the refusal of the call.
    #[test]
    fn strings_that_the_allocator_refuses_are_refused() {
        use crate::peak::refusing;
        let long = "É mg".repeat(1_000);
        let levels = vec![Cow::Borrowed("a"); 1_000];
        for op in OPS {
            let block = |given| {
                refusing(4_096, given, || {
                    let mut block = Written::with_capacity(1_024)?;
                    block.push(op, &long)
                })
            };
            assert!(block(0).is_err() && block(1).is_err(), "{op:?}");
            assert!(block(usize::MAX).is_ok(), "{op:?}");
            let changed = |given| refusing(4_096, given, || changed_levels(op, &levels, STRINGS));
            assert!(changed(0).is_err() && changed(1).is_ok(), "{op:?}");
        }
    }

    /// Each character maps to at most three times its bytes, and to characters
    /// that map to themselves: the room that [`write()`] reserves, and what
    /// [`in_its_case()`] states.
    #[test]
    fn each_character_of_a_case_is_in_that_case() {
        for c in '\0'..=char::MAX {
            let (lower, upper) = (c.to_lowercase(), c.to_uppercase());
            assert!(lower.to_string().len() <= 3 * c.len_utf8(), "{c:?}");
            assert!(upper.to_string().len() <= 3 * c.len_utf8(), "{c:?}");
            assert!(lower.clone().all(|c| c.to_lowercase().eq([c])), "{c:?}");
            assert!(upper.clone().all(|c| c.to_uppercase().eq([c])), "{c:?}");
        }
    }

    /// A constant in another case than the function gives is corrected, through
    /// `trim()` too; a letter without the other case is not.
    #[test]
    fn a_constant_in_another_case_is_corrected() {
        let call = |op, x| Expr::Op(op, vec![x]);
        let x = || Expr::Lit(super::super::eval::Scalar::Str("x".into()));
        let lower = call(Op::Trim, call(Op::ToLowercase, x()));
        let fixed = |e: &Expr, t: &str| in_its_case(e, t).map(|(_, t)| t);
        assert_eq!(fixed(&lower, "Aspirin"), Some("aspirin".into()));
        for text in ["aspirin", "ß", "5 mg", "ς", "σ", ""] {
            assert_eq!(fixed(&lower, text), None, "{text}");
        }
        let upper = call(Op::ToUppercase, call(Op::ToLowercase, x()));
        assert_eq!(fixed(&upper, "aß"), Some("ASS".into()));
        assert_eq!(fixed(&call(Op::Trim, x()), "A"), None);
    }
}

//! The constants of `replace()`, `replace_matches()`, `extract_part()`, and
//! `extract_match()`, compiled once for each expression, and the strings that they
//! give.

use regex::{Captures, Regex};

use crate::memory::{self, MemoryRefusal};

/// The part of the memory that a function's strings take.
pub(super) const STRINGS: &str = "the strings that a function writes";

/// What a function that rewrites a string does to it.
#[derive(Debug, Clone)]
pub enum Rewrite {
    /// `replace(x, from, to)`: each `from`, a text as it is written, by `to`,
    /// `None` for the string of the row.
    Replace {
        from: Box<str>,
        to: Option<Box<str>>,
    },
    /// `replace_matches(x, pattern, to)`: each match of the expression.
    ReplaceMatches { pattern: Regex, to: Replacement },
    /// `extract_match(x, pattern, group = )`: the first match, group 0, or a group
    /// of it.
    ExtractMatch { pattern: Regex, group: usize },
    /// `extract_part(x, separator, position)`: one of the parts between the
    /// separators, from 0.
    ExtractPart { separator: Box<str>, at: usize },
}

/// The same function of the same constants.
impl PartialEq for Rewrite {
    fn eq(&self, other: &Self) -> bool {
        use Rewrite as R;
        match (self, other) {
            (R::Replace { from: a, to: b }, R::Replace { from: c, to: d }) => (a, b) == (c, d),
            (R::ReplaceMatches { pattern: a, to: b }, R::ReplaceMatches { pattern: c, to: d }) => {
                (a.as_str(), b) == (c.as_str(), d)
            }
            (
                R::ExtractMatch {
                    pattern: a,
                    group: b,
                },
                R::ExtractMatch {
                    pattern: c,
                    group: d,
                },
            ) => (a.as_str(), b) == (c.as_str(), d),
            (
                R::ExtractPart {
                    separator: a,
                    at: b,
                },
                R::ExtractPart {
                    separator: c,
                    at: d,
                },
            ) => (a, b) == (c, d),
            _ => false,
        }
    }
}

impl Rewrite {
    /// The part of `text` that a function which extracts gives, `None` inside where
    /// it has none; `None` for a function that replaces.
    pub fn part<'t>(&self, text: &'t str) -> Option<Option<&'t str>> {
        match self {
            Rewrite::ExtractMatch { pattern, group: 0 } => {
                Some(pattern.find(text).map(|m| m.as_str()))
            }
            Rewrite::ExtractMatch { pattern, group } => {
                let found = pattern.captures(text).and_then(|c| c.get(*group));
                Some(found.map(|m| m.as_str()))
            }
            Rewrite::ExtractPart { separator, at } => Some(text.split(&**separator).nth(*at)),
            Rewrite::Replace { .. } | Rewrite::ReplaceMatches { .. } => None,
        }
    }

    /// Writes at the end of `out` what the function gives for `text`, whose room is
    /// reserved first; `false`, with nothing written, where it gives none. `to` is the
    /// string of the row that a replacement takes.
    pub fn write(
        &self,
        text: &str,
        to: Option<&str>,
        out: &mut String,
    ) -> Result<bool, MemoryRefusal> {
        let mut last = 0;
        match self {
            Rewrite::Replace { from, to: constant } => {
                let to = constant.as_deref().or(to).unwrap_or_default();
                for (at, _) in text.match_indices(&**from) {
                    push(out, &text[last..at])?;
                    push(out, to)?;
                    last = at + from.len();
                }
            }
            Rewrite::ReplaceMatches { pattern, to } => match to.text() {
                Some(to) => {
                    for m in pattern.find_iter(text) {
                        push(out, &text[last..m.start()])?;
                        push(out, to)?;
                        last = m.end();
                    }
                }
                None => {
                    for found in pattern.captures_iter(text) {
                        let whole = found.get_match();
                        push(out, &text[last..whole.start()])?;
                        to.write(&found, out)?;
                        last = whole.end();
                    }
                }
            },
            _ => {
                return match self.part(text).flatten() {
                    Some(part) => push(out, part).map(|()| true),
                    None => Ok(false),
                };
            }
        }
        push(out, &text[last..]).map(|()| true)
    }
}

/// Adds `text` to `out`, whose room is reserved first.
pub(super) fn push(out: &mut String, text: &str) -> Result<(), MemoryRefusal> {
    memory::try_reserve_text(out, text.len(), STRINGS)?;
    out.push_str(text);
    Ok(())
}

/// What `replace_matches()` writes for a match: texts, and groups of the match.
#[derive(Debug, Clone, PartialEq)]
pub struct Replacement(Box<[Piece]>);

#[derive(Debug, Clone, PartialEq)]
enum Piece {
    Text(Box<str>),
    Group(usize),
}

/// What is wrong with a reference in the text of a replacement.
#[derive(Debug, Clone, PartialEq)]
pub enum ReferenceFault {
    /// `$` before no reference and no second `$`.
    Alone,
    /// `$name` or `$1a`: the reference in braces is `${name}`, or `${1}`.
    Unbraced(String),
    /// A group that the expression does not have.
    Unknown,
}

impl Replacement {
    /// The replacement that `text` writes for the matches of `pattern`: `$1` and
    /// `${1}` are a group by its number, 0 the whole match, `${name}` a group by its
    /// name, and `$$` a dollar sign.
    pub fn new(text: &str, pattern: &Regex) -> Result<Replacement, ReferenceFault> {
        let mut pieces = Vec::new();
        let mut held = String::new();
        let mut rest = text;
        while let Some(at) = rest.find('$') {
            held.push_str(&rest[..at]);
            let after = &rest[at + 1..];
            if let Some(more) = after.strip_prefix('$') {
                held.push('$');
                rest = more;
                continue;
            }
            let word = |c: char| c.is_alphanumeric() || c == '_';
            let (name, more) = match after.strip_prefix('{') {
                Some(braced) => braced.split_once('}').ok_or(ReferenceFault::Alone)?,
                None => {
                    let digits = after.find(|c: char| !c.is_ascii_digit());
                    let digits = digits.unwrap_or(after.len());
                    let end = after.find(|c| !word(c)).unwrap_or(after.len());
                    if end == 0 {
                        return Err(ReferenceFault::Alone);
                    }
                    if digits < end {
                        let name = if digits == 0 { end } else { digits };
                        return Err(ReferenceFault::Unbraced(after[..name].to_string()));
                    }
                    after.split_at(end)
                }
            };
            let group = group_of(pattern, name);
            let group = group.ok_or(ReferenceFault::Unknown)?;
            if !held.is_empty() {
                pieces.push(Piece::Text(std::mem::take(&mut held).into()));
            }
            pieces.push(Piece::Group(group));
            rest = more;
        }
        held.push_str(rest);
        if !held.is_empty() || pieces.is_empty() {
            pieces.push(Piece::Text(held.into()));
        }
        Ok(Replacement(pieces.into()))
    }

    /// The text, where the replacement reads no group.
    fn text(&self) -> Option<&str> {
        match &*self.0 {
            [Piece::Text(text)] => Some(text),
            _ => None,
        }
    }

    /// Writes the replacement of the match `found`. A group that took no part in it
    /// is empty.
    fn write(&self, found: &Captures<'_>, out: &mut String) -> Result<(), MemoryRefusal> {
        for piece in &self.0 {
            match piece {
                Piece::Text(text) => push(out, text)?,
                Piece::Group(group) => {
                    push(out, found.get(*group).map_or("", |m| m.as_str()))?;
                }
            }
        }
        Ok(())
    }
}

/// The number of the group of `pattern` that `name`, a number or a name, names;
/// `None` for no group of it.
pub(super) fn group_of(pattern: &Regex, name: &str) -> Option<usize> {
    match name.parse::<usize>() {
        Ok(k) => (k < pattern.captures_len()).then_some(k),
        Err(_) => pattern.capture_names().position(|n| n == Some(name)),
    }
}

/// Whether `pattern` matches an empty text, as `[0-9]*` and `\b` do: in an empty
/// string, or beside a letter or a space.
pub(super) fn matches_empty(pattern: &Regex) -> bool {
    let empty = |text| pattern.find_iter(text).any(|m| m.is_empty());
    ["", "a", " a "].into_iter().any(empty)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn of(rewrite: &Rewrite, text: &str) -> Option<String> {
        let mut out = String::from("|");
        let given = rewrite.write(text, Some("row"), &mut out).unwrap();
        assert_eq!(
            rewrite.part(text).map(|p| p.is_some()).unwrap_or(true),
            given
        );
        given.then(|| out[1..].to_string())
    }

    fn matches(pattern: &str, to: &str) -> Result<Rewrite, ReferenceFault> {
        let pattern = Regex::new(pattern).unwrap();
        let to = Replacement::new(to, &pattern)?;
        Ok(Rewrite::ReplaceMatches { pattern, to })
    }

    /// Every occurrence is replaced, from the left and without an overlap, by a
    /// constant or by the string of the row.
    #[test]
    fn a_text_is_replaced_wherever_it_stands() {
        let replace = |from: &str, to: Option<&str>| Rewrite::Replace {
            from: from.into(),
            to: to.map(Into::into),
        };
        assert_eq!(of(&replace("aa", Some("b")), "aaaé aa").unwrap(), "baé b");
        assert_eq!(of(&replace("$1", Some("$")), "a$1").unwrap(), "a$");
        assert_eq!(of(&replace("-", Some("")), "--").unwrap(), "");
        assert_eq!(of(&replace("x", None), "x y x").unwrap(), "row y row");
        assert_eq!(of(&replace("x", None), "").unwrap(), "");
    }

    /// The references of a replacement: by number, by name, and the dollar sign.
    #[test]
    fn a_replacement_reads_the_groups_of_its_match() {
        let dose = r"([0-9]+) ?(?<unit>mg|g)(!)?";
        for (to, want) in [
            ("$2:$1", "a mg:5, g:20"),
            ("${unit}${1}0", "a mg50, g200"),
            ("$$1", "a $1, $1"),
            ("<$0>", "a <5 mg>, <20g>"),
            ("$3", "a , "),
            ("", "a , "),
        ] {
            assert_eq!(
                of(&matches(dose, to).unwrap(), "a 5 mg, 20g").unwrap(),
                want
            );
        }
        for (to, want) in [
            ("$", ReferenceFault::Alone),
            ("a$ b", ReferenceFault::Alone),
            ("${1", ReferenceFault::Alone),
            ("$1a", ReferenceFault::Unbraced("1".into())),
            ("$unit", ReferenceFault::Unbraced("unit".into())),
            ("$4", ReferenceFault::Unknown),
            ("${dose}", ReferenceFault::Unknown),
        ] {
            assert_eq!(matches(dose, to).unwrap_err(), want, "{to}");
        }
    }

    /// An extraction gives a part of its string, or none.
    #[test]
    fn an_extraction_gives_a_part_or_none() {
        let part = |at| Rewrite::ExtractPart {
            separator: "--".into(),
            at,
        };
        assert_eq!(of(&part(0), "a----b"), Some("a".into()));
        assert_eq!(of(&part(1), "a----b"), Some("".into()));
        assert_eq!(of(&part(2), "a----b"), Some("b".into()));
        assert_eq!(of(&part(3), "a----b"), None);
        assert_eq!(of(&part(0), ""), Some("".into()));
        let found = |group| Rewrite::ExtractMatch {
            pattern: Regex::new("([0-9]+)(mg)?").unwrap(),
            group,
        };
        assert_eq!(of(&found(0), "a 5mg 6"), Some("5mg".into()));
        assert_eq!(of(&found(1), "a 5mg 6"), Some("5".into()));
        assert_eq!(of(&found(2), "a 5 6mg"), None);
        assert_eq!(of(&found(0), "a"), None);
    }

    #[test]
    fn an_expression_that_matches_an_empty_text_is_found() {
        let empty = |p: &str| matches_empty(&Regex::new(p).unwrap());
        assert!(
            ["[0-9]*", "", "^", "$", r"\b", "a|b?", r"\B"]
                .into_iter()
                .all(empty)
        );
        assert!(!["[0-9]+", "^a", " +$", "."].into_iter().any(empty));
    }

    /// The allocator's refusal of the string is the refusal of the call, and every
    /// byte that a function writes is reserved first.
    #[test]
    fn a_string_that_the_allocator_refuses_is_refused() {
        use crate::peak::refusing;
        let text = "ab".repeat(4_000);
        for rewrite in [
            Rewrite::Replace {
                from: "b".into(),
                to: Some("é".into()),
            },
            matches("(a)", "$1$1").unwrap(),
            matches("a", "").unwrap(),
            Rewrite::ExtractPart {
                separator: "-".into(),
                at: 0,
            },
        ] {
            let write = |given| {
                refusing(2_048, given, || {
                    rewrite.write(&text, None, &mut String::new())
                })
            };
            assert!(write(0).is_err(), "{rewrite:?}");
            assert!(write(usize::MAX).is_ok(), "{rewrite:?}");
        }
    }
}

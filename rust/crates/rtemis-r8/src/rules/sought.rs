//! The constants that `contains()`, `starts_with()`, `ends_with()`, and
//! `matches()` look for in a string, compiled once for each expression.

use regex::{Regex, RegexBuilder};

use crate::access::TextTest;
use crate::ir::Operator;

/// The texts or the regular expressions that one search looks for, of which one
/// is enough.
#[derive(Debug, Clone)]
pub struct Sought {
    op: Operator,
    texts: Box<[Box<str>]>,
    how: How,
}

/// How a string is searched.
#[derive(Debug, Clone)]
enum How {
    /// It begins with the text.
    Prefix,
    /// It ends with the text.
    Suffix,
    /// One of the expressions matches in it. The texts of a search for texts are
    /// one expression, so that a long list costs one pass over the string.
    Patterns(Box<[Regex]>),
}

/// The search of the same function for the same texts.
impl PartialEq for Sought {
    fn eq(&self, other: &Self) -> bool {
        self.op == other.op && self.texts == other.texts
    }
}

impl Sought {
    /// `(the function, its constants) -> the search`; the place of the first
    /// constant of `matches()` that is no regular expression otherwise.
    pub fn new(op: Operator, texts: Vec<Box<str>>) -> Result<Sought, usize> {
        let how = match (op, &texts[..]) {
            (Operator::StartsWith, [_]) => How::Prefix,
            (Operator::EndsWith, [_]) => How::Suffix,
            (Operator::Matches, _) => {
                let read = texts.iter().map(|t| Regex::new(t)).enumerate();
                let read = read.map(|(i, p)| p.map_err(|_| i));
                How::Patterns(read.collect::<Result<_, _>>()?)
            }
            _ => How::Patterns(Box::new([one_of(op, &texts)])),
        };
        Ok(Sought {
            op,
            texts: texts.into(),
            how,
        })
    }

    /// The search as a comparison with one constant, which a host makes over its own
    /// strings; `None` for an expression.
    pub fn test(&self) -> Option<TextTest<'_>> {
        match self.how {
            How::Prefix => Some(TextTest::StartsWith(&self.texts[0])),
            How::Suffix => Some(TextTest::EndsWith(&self.texts[0])),
            How::Patterns(_) => None,
        }
    }

    /// Whether `text` holds what the search looks for.
    pub fn is_in(&self, text: &str) -> bool {
        match &self.how {
            How::Prefix => text.starts_with(&*self.texts[0]),
            How::Suffix => text.ends_with(&*self.texts[0]),
            How::Patterns(patterns) => patterns.iter().any(|p| p.is_match(text)),
        }
    }
}

/// The expression that matches each of `texts` as it is written, at the place
/// that `op` states.
fn one_of(op: Operator, texts: &[Box<str>]) -> Regex {
    let texts: Vec<String> = texts.iter().map(|t| regex::escape(t)).collect();
    let texts = texts.join("|");
    let pattern = match op {
        Operator::StartsWith => format!(r"\A(?:{texts})"),
        Operator::EndsWith => format!(r"(?:{texts})\z"),
        _ => texts,
    };
    // The size of the expression follows the texts, which the caller holds.
    RegexBuilder::new(&pattern)
        .size_limit(usize::MAX)
        .build()
        .expect("escaped texts are a regular expression")
}

/// `(a function that searches, text, sought) -> whether the text holds the other
/// one` at the place that the function states: of two cells of one row.
/// Every text holds the empty text, at its start and at its end, so a cell of
/// `sought` that is empty gives true, where an empty constant is refused.
pub fn holds(op: Operator, text: &str, sought: &str) -> bool {
    match op {
        Operator::StartsWith => text.starts_with(sought),
        Operator::EndsWith => text.ends_with(sought),
        _ => text.contains(sought),
    }
}

/// The name of the second argument of a function that searches a string:
/// `part` of `contains()`; `None` for another function.
pub fn sought_name(op: Operator) -> Option<&'static str> {
    match op {
        Operator::Contains => Some("part"),
        Operator::StartsWith => Some("prefix"),
        Operator::EndsWith => Some("suffix"),
        Operator::Matches => Some("pattern"),
        _ => None,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn search(op: Operator, texts: &[&str]) -> Sought {
        Sought::new(op, texts.iter().map(|&t| t.into()).collect()).expect("a search")
    }

    /// A text is read as it is written, both alone and in a list; case, the two
    /// forms of é, and white space differ, and a line break is a character.
    #[test]
    fn a_text_is_found_as_it_is_written() {
        use Operator::{Contains, EndsWith, StartsWith};
        for (op, text, sought, want) in [
            (Contains, "CRP 1.5 mg", "1.5", true),
            (Contains, "CRP 105 mg", "1.5", false),
            (Contains, "Aspirin", "aspirin", false),
            (Contains, "", "a", false),
            (Contains, "a\nb|c", "\nb|", true),
            (Contains, "caf\u{e9}", "\u{e9}", true),
            (Contains, "cafe\u{301}", "\u{e9}", false),
            (Contains, "Stra\u{df}e", "ss", false),
            (Contains, "5\u{a0}mg", "5 mg", false),
            (StartsWith, "I21.4", "I21", true),
            (StartsWith, "xI21.4", "I21", false),
            (StartsWith, "I", "I21", false),
            (EndsWith, "S-1-B", "-B", true),
            (EndsWith, "S-1-B\n", "-B", false),
            (EndsWith, "\u{3bf}\u{3c2}", "\u{3c2}", true),
        ] {
            assert_eq!(search(op, &[sought]).is_in(text), want, "{op:?} {text:?}");
            let list = search(op, &["no such text", sought]);
            assert_eq!(list.is_in(text), want, "a list, {op:?} {text:?}");
            assert_eq!(holds(op, text, sought), want, "two cells, {op:?} {text:?}");
        }
    }

    #[test]
    fn a_pattern_matches_anywhere_and_a_wrong_one_is_named() {
        let id = search(Operator::Matches, &["^SITE-[0-9]{4}$", "^X"]);
        for (text, want) in [("SITE-0042", true), ("SITE-00421", false), ("X", true)] {
            assert_eq!(id.is_in(text), want, "{text}");
        }
        assert!(search(Operator::Matches, &["[0-9]"]).is_in("a1b"));
        assert!(search(Operator::Matches, &["^$"]).is_in(""));
        // A comment of one expression does not reach the next one.
        assert!(search(Operator::Matches, &["(?x)a # b", "c"]).is_in("c"));
        let wrong = Sought::new(Operator::Matches, vec!["a".into(), "(".into()]);
        assert_eq!(wrong.unwrap_err(), 1);
    }

    /// The texts of a list are not limited in number.
    #[test]
    fn a_list_of_many_texts_is_one_search() {
        let codes: Vec<Box<str>> = (0..20_000).map(|i| format!("C{i:05}").into()).collect();
        let search = Sought::new(Operator::StartsWith, codes).expect("a search");
        assert!(search.is_in("C19999.1"));
        assert!(!search.is_in("C20000.1"));
    }
}

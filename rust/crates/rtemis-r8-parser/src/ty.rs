//! The text of a type: `double(min = 0.0)`, `Array<double, 2>(dim = [_, 3])`,
//! `optional(Array<string>)`, `trial::Patient`. The parser gives its form, with
//! the place of each part; `rtemis-r8` reads the form into a field type, knows
//! the names and their limits, and refuses the others.

use crate::error::{Expected, ParseError, ParseErrorKind as K, TokenFound};
use crate::expr::ParsedExprKind;
use crate::lex::{Mode, Parse, SourceSpan, Token};
use crate::parse::{Tokens, number, refuse, unexpected};

/// The word whose parentheses hold a type: `optional(Array<double>)`.
const OPTIONAL: &str = "optional";

/// The word whose braces hold columns, `Table { day: integer }`, and the word before it that
/// admits other columns.
const TABLE: &str = "Table";
const OPEN: &str = "open";

/// A type as its text writes it, with its place.
#[derive(Debug, Clone, PartialEq)]
pub struct ParsedType {
    /// What the text states.
    pub kind: ParsedTypeKind,
    /// The place of the whole type.
    pub span: SourceSpan,
}

/// What the text of a type states.
#[derive(Debug, Clone, PartialEq)]
pub enum ParsedTypeKind {
    /// `optional(T)`.
    Optional(Box<ParsedType>),
    /// `Table { ... }` or `open Table { ... }`, a table whose columns stand in its braces. The
    /// grammar of declarations reads them, at their place.
    Table {
        /// Whether `open` stands before the word.
        is_open: bool,
        /// The place of the braces.
        braces: SourceSpan,
    },
    /// A name, with what it is made of and its limits.
    Named {
        /// The namespace before `::`.
        namespace: Option<Box<str>>,
        /// The name.
        name: Box<str>,
        /// The place of the name, with its namespace.
        name_span: SourceSpan,
        /// The types inside `<>`, in order.
        members: Vec<ParsedType>,
        /// The number of dimensions, the last member inside `<>`.
        n_dims: Option<(i32, SourceSpan)>,
        /// The limits inside `()`, in the order of the text.
        limits: Vec<ParsedLimit>,
    },
}

/// One limit of a type, `min = 0.0`.
#[derive(Debug, Clone, PartialEq)]
pub struct ParsedLimit {
    /// The limit's name.
    pub name: Box<str>,
    /// The place of the name.
    pub name_span: SourceSpan,
    /// The value.
    pub value: LimitValue,
    /// The place of the value.
    pub value_span: SourceSpan,
}

/// The value of a limit.
#[derive(Debug, Clone, PartialEq)]
pub enum LimitValue {
    /// `true` or `false`.
    Logical(bool),
    /// A whole number without a decimal point or an exponent.
    Integer(i32),
    /// A number with a decimal point or an exponent.
    Double(f64),
    /// A string.
    String(Box<str>),
    /// `_`, any size of a dimension.
    AnySize,
    /// Values in brackets, each with its place.
    List(Vec<(LimitValue, SourceSpan)>),
}

/// `text -> type`: the form of the one type that `text` holds, or its first
/// refusal.
pub fn parse_type(text: &str) -> Result<ParsedType, ParseError> {
    let mut tokens = Tokens::new(text, Mode::Expression)?;
    let ty = tokens.type_expression()?;
    match tokens.peek() {
        (Token::End, _) => Ok(ty),
        (tok, at) => Err(unexpected(at, Expected::EndOfType, tok)),
    }
}

impl Tokens {
    /// The type at the position, which moves past it, or its first refusal. A
    /// `>=` after the last member is `>` and the `=` of a default, as in
    /// `weights: Array<double>= [1.0]`.
    pub fn type_expression(&mut self) -> Result<ParsedType, ParseError> {
        self.recursion = 0;
        self.type_at()
    }

    fn type_at(&mut self) -> Parse<ParsedType> {
        let start = self.peek().1;
        self.recurse(start)?;
        let (mut name, mut name_span) = self.type_name()?;
        let mut namespace = None;
        if self.peek().0.is("::") {
            self.next();
            let (last, end) = self.type_name()?;
            namespace = Some(std::mem::replace(&mut name, last));
            name_span = name_span.to(end);
        }
        let kind = if namespace.is_none() && *name == *OPTIONAL && self.peek().0.is("(") {
            self.next();
            let inner = self.type_at()?;
            self.expect(")", Expected::ClosingParenthesis)?;
            ParsedTypeKind::Optional(Box::new(inner))
        } else if namespace.is_none() && self.opens_table(&name) {
            let is_open = *name == *OPEN;
            if is_open {
                self.next();
            }
            let braces = self.pass_braces();
            ParsedTypeKind::Table { is_open, braces }
        } else {
            let (members, n_dims) = self.members()?;
            let limits = self.limits(&name, name_span)?;
            ParsedTypeKind::Named {
                namespace,
                name,
                name_span,
                members,
                n_dims,
                limits,
            }
        };
        self.recursion -= 1;
        let span = start.to(self.previous_end());
        Ok(ParsedType { kind, span })
    }

    /// Whether the braces of a table follow the word `name`, before the position.
    fn opens_table(&self, name: &str) -> bool {
        let is_braces = |n| self.peek_nth(n).0.is("{");
        name == TABLE && is_braces(0) || name == OPEN && self.peek().0.is(TABLE) && is_braces(1)
    }

    /// Passes over the braces at the position with what they hold, up to the end of the text
    /// where nothing closes them.
    fn pass_braces(&mut self) -> SourceSpan {
        let start = self.peek().1;
        let mut open = 0_u32;
        loop {
            let (token, _) = self.next();
            if ["(", "[", "{", "#["].iter().any(|p| token.is(p)) {
                open += 1;
            } else if [")", "]", "}"].iter().any(|p| token.is(p)) {
                open -= 1;
            }
            if open == 0 || self.peek().0 == &Token::End {
                return start.to(self.previous_end());
            }
        }
    }

    fn type_name(&mut self) -> Parse<(Box<str>, SourceSpan)> {
        match self.next() {
            (Token::Name(n), at) if n != "_" => Ok((n.into(), at)),
            (tok, at) => Err(unexpected(at, Expected::Type, &tok)),
        }
    }

    /// The members inside `<>`: types, and the number of dimensions last.
    #[expect(clippy::type_complexity, reason = "the two parts of one list")]
    fn members(&mut self) -> Parse<(Vec<ParsedType>, Option<(i32, SourceSpan)>)> {
        let mut members = Vec::new();
        let mut n_dims = None;
        if !self.peek().0.is("<") {
            return Ok((members, n_dims));
        }
        self.next();
        loop {
            if let (Token::Number(text, false), at) = self.peek()
                && !members.is_empty()
            {
                let (text, at) = (text.clone(), at);
                self.next();
                n_dims = match number(&text, false, false, at)?.0.kind() {
                    ParsedExprKind::Integer(n) => Some((*n, at)),
                    _ => None,
                };
                break;
            }
            members.push(self.type_at()?);
            if !self.peek().0.is(",") {
                break;
            }
            self.next();
        }
        self.split_greater_or_equal();
        self.expect(">", Expected::CommaOrClosingAngle)?;
        Ok((members, n_dims))
    }

    /// The limits of the type `ty` at `ty_span` inside `()`.
    fn limits(&mut self, ty: &str, ty_span: SourceSpan) -> Parse<Vec<ParsedLimit>> {
        let mut limits = Vec::new();
        if !self.peek().0.is("(") {
            return Ok(limits);
        }
        self.next();
        while !self.peek().0.is(")") {
            let (tok, name_span) = self.next();
            let Token::Name(name) = tok else {
                let ty = ["categorical", "ordinal"].into_iter().find(|t| *t == ty);
                if let Some(ty) = ty.filter(|_| limits.is_empty()) {
                    let levels = self.levels_after(&tok);
                    if !levels.is_empty() && self.peek().0.is(")") {
                        let at = ty_span.to(self.next().1);
                        return Err(refuse(K::LevelsUnnamed { ty, levels }, at));
                    }
                }
                return Err(unexpected(name_span, Expected::LimitName, &tok));
            };
            self.expect("=", Expected::EqualsAfterLimit)?;
            let (value, value_span) = self.limit_value()?;
            limits.push(ParsedLimit {
                name: name.into(),
                name_span,
                value,
                value_span,
            });
            if !self.comma_before(")")? {
                break;
            }
        }
        self.expect(")", Expected::CommaOrClosingParenthesis)?;
        Ok(limits)
    }

    /// The strings from `first`, a string or the `[` of a list of strings, separated by
    /// commas.
    fn levels_after(&mut self, first: &Token) -> Vec<Box<str>> {
        let mut tok = match first.is("[") {
            true => self.next().0,
            false => first.clone(),
        };
        let mut levels = Vec::new();
        while let Token::String(s) = &tok {
            levels.push(s.as_str().into());
            if !self.peek().0.is(",") {
                break;
            }
            self.next();
            tok = self.next().0;
        }
        if first.is("[") && self.peek().0.is("]") {
            self.next();
        }
        levels
    }

    fn limit_value(&mut self) -> Parse<(LimitValue, SourceSpan)> {
        let (tok, at) = self.next();
        let value = match &tok {
            Token::Name(n) if n == "true" => LimitValue::Logical(true),
            Token::Name(n) if n == "false" => LimitValue::Logical(false),
            Token::Name(n) if n == "_" => LimitValue::AnySize,
            Token::Name(n) if n == "Inf" => LimitValue::Double(f64::INFINITY),
            Token::Name(n) if n == "NaN" => LimitValue::Double(f64::NAN),
            Token::String(s) => LimitValue::String(s.as_str().into()),
            Token::Number(text, double) => limit_number(text, *double, false, at)?,
            Token::Punctuation("-") => match self.next() {
                (Token::Number(text, double), end) => {
                    let at = at.to(end);
                    return Ok((limit_number(&text, double, true, at)?, at));
                }
                (Token::Name(n), end) if n == "Inf" => {
                    return Ok((LimitValue::Double(f64::NEG_INFINITY), at.to(end)));
                }
                (other, at) => return Err(unexpected(at, Expected::LimitValue, &other)),
            },
            Token::Punctuation("[") => {
                let mut items = Vec::new();
                while !self.peek().0.is("]") {
                    // An item is no list, so that the text of a type nests by
                    // its types alone.
                    if let (tok @ Token::Punctuation("["), at) = self.peek() {
                        return Err(unexpected(at, Expected::LimitValue, tok));
                    }
                    items.push(self.limit_value()?);
                    if !self.comma_before("]")? {
                        break;
                    }
                }
                self.expect("]", Expected::CommaOrClosingBracket)?;
                return Ok((LimitValue::List(items), at.to(self.previous_end())));
            }
            _ => return Err(unexpected(at, Expected::LimitValue, &tok)),
        };
        Ok((value, at))
    }

    /// Whether a comma stands at the position, which moves past it; a comma
    /// before `close` is refused.
    fn comma_before(&mut self, close: &'static str) -> Parse<bool> {
        if !self.peek().0.is(",") {
            return Ok(false);
        }
        let comma = self.next().1;
        if self.peek().0.is(close) {
            let found = TokenFound::Punctuation(close);
            let expected = Expected::ItemAfterComma;
            return Err(refuse(K::Unexpected { expected, found }, comma));
        }
        Ok(true)
    }
}

fn limit_number(text: &str, double: bool, negative: bool, at: SourceSpan) -> Parse<LimitValue> {
    Ok(match number(text, double, negative, at)?.0.kind() {
        ParsedExprKind::Integer(n) => LimitValue::Integer(*n),
        ParsedExprKind::Double(x) => LimitValue::Double(*x),
        _ => unreachable!("a number is an integer or a double"),
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    fn at(start: u32, end: u32) -> SourceSpan {
        SourceSpan { start, end }
    }

    /// Each part of a type has its place in the text.
    #[test]
    fn a_type_holds_its_members_and_limits_with_their_places() {
        let ty = parse_type("Array<double(min = -1), 2>(dim = [_, 3])").unwrap();
        assert_eq!(ty.span, at(0, 40));
        let ParsedTypeKind::Named {
            namespace: None,
            name,
            name_span,
            members,
            n_dims,
            limits,
        } = ty.kind
        else {
            panic!("a name");
        };
        assert_eq!((&*name, name_span), ("Array", at(0, 5)));
        assert_eq!(n_dims, Some((2, at(24, 25))));
        assert_eq!(limits[0].name_span, at(27, 30));
        assert_eq!(
            limits[0].value,
            LimitValue::List(vec![
                (LimitValue::AnySize, at(34, 35)),
                (LimitValue::Integer(3), at(37, 38)),
            ])
        );
        let ParsedTypeKind::Named { limits, .. } = &members[0].kind else {
            panic!("a name");
        };
        assert_eq!(limits[0].value, LimitValue::Integer(-1));
        assert_eq!(limits[0].value_span, at(19, 21));
    }

    #[test]
    fn a_type_has_a_namespace_and_optional_holds_a_type() {
        let ty = parse_type("optional(trial::Patient)").unwrap();
        let ParsedTypeKind::Optional(inner) = ty.kind else {
            panic!("optional");
        };
        let ParsedTypeKind::Named {
            namespace, name, ..
        } = inner.kind
        else {
            panic!("a name");
        };
        assert_eq!((namespace.as_deref(), &*name), (Some("trial"), "Patient"));
    }

    /// The braces of a table are passed over, with what they hold, and end with the text where
    /// nothing closes them.
    #[test]
    fn a_table_in_place_has_the_place_of_its_braces() {
        let read = |text: &str| {
            let mut tokens = Tokens::new(text, Mode::Statements).unwrap();
            let ty = tokens.type_expression().expect(text);
            let ParsedTypeKind::Table { is_open, braces } = ty.kind else {
                panic!("{text}");
            };
            (is_open, braces, tokens.next().0)
        };
        let comma = Token::Punctuation(",");
        assert_eq!(
            read("Table { a: B, rules { rule(a) } },"),
            (false, at(6, 33), comma.clone())
        );
        assert_eq!(read("open Table {},"), (true, at(11, 13), comma));
        assert_eq!(read("Table { a: B"), (false, at(6, 12), Token::End));
        let mut tokens = Tokens::new("Array<Table { a: B }>", Mode::Statements).unwrap();
        assert!(tokens.type_expression().is_ok());
        // Without braces, each word is a name.
        for text in ["Table", "open", "Table<Visit>"] {
            let ty = parse_type(text).expect(text);
            assert!(matches!(ty.kind, ParsedTypeKind::Named { .. }), "{text}");
        }
    }

    /// The type of a field ends before the field's default, also where `>` and
    /// `=` stand together.
    #[test]
    fn a_type_ends_before_a_default() {
        for text in ["Array<double> = 1", "Array<double>= 1"] {
            let mut tokens = Tokens::new(text, Mode::Statements).unwrap();
            let ty = tokens.type_expression().unwrap();
            assert_eq!(ty.span, at(0, 13), "{text}");
            assert!(tokens.next().0.is("="), "{text}");
            assert_eq!(tokens.next().0, Token::Number("1".into(), false), "{text}");
        }
    }

    #[test]
    fn a_wrong_form_is_refused_at_its_place() {
        use Expected as E;
        for (text, expected, place) in [
            ("", E::Type, at(0, 0)),
            ("_", E::Type, at(0, 1)),
            ("Array<", E::Type, at(6, 6)),
            ("Array<2>", E::Type, at(6, 7)),
            ("Array<double", E::CommaOrClosingAngle, at(12, 12)),
            ("Array<double, 2, 3>", E::CommaOrClosingAngle, at(15, 16)),
            ("double(0)", E::LimitName, at(7, 8)),
            ("double(min 0)", E::EqualsAfterLimit, at(11, 12)),
            ("double(min = x)", E::LimitValue, at(13, 14)),
            ("double(values = [[1]])", E::LimitValue, at(17, 18)),
            ("double(min = 0,)", E::ItemAfterComma, at(14, 15)),
            ("double(min = 0", E::CommaOrClosingParenthesis, at(14, 14)),
            ("optional(double", E::ClosingParenthesis, at(15, 15)),
            ("double double", E::EndOfType, at(7, 13)),
        ] {
            let e = parse_type(text).expect_err(text);
            assert_eq!(e.span(), place, "{text}");
            let K::Unexpected { expected: got, .. } = e.kind() else {
                panic!("{text}: {e}");
            };
            assert_eq!(*got, expected, "{text}");
        }
    }

    #[test]
    fn levels_without_their_name_are_refused_with_the_levels() {
        for (text, name, all) in [
            ("categorical(\"a\", \"b\")", "categorical", vec!["a", "b"]),
            ("ordinal([\"a\", \"b\"])", "ordinal", vec!["a", "b"]),
        ] {
            let e = parse_type(text).expect_err(text);
            let K::LevelsUnnamed { ty, levels } = e.kind() else {
                panic!("{text}: {e}");
            };
            assert_eq!(*ty, name);
            assert_eq!(e.span(), at(0, text.len() as u32), "{text}");
            assert_eq!(levels.iter().map(|l| &**l).collect::<Vec<_>>(), all);
        }
        for text in [
            "categorical([1])",
            "ordinal(\"a\", allow_missing = true)",
            "double(\"a\")",
        ] {
            let e = parse_type(text).expect_err(text);
            let expected = Expected::LimitName;
            assert!(matches!(e.kind(), K::Unexpected { expected: got, .. } if *got == expected));
        }
    }

    #[test]
    fn a_deep_type_is_refused() {
        let nested = |n: usize| format!("{}double{}", "Array<".repeat(n), ">".repeat(n));
        assert!(parse_type(&nested(100)).is_ok());
        let e = parse_type(&nested(100_000)).unwrap_err();
        assert_eq!(e.kind(), &K::RecursionLimitExceeded);
    }
}

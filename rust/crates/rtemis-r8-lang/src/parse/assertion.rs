//! The conditions that a run tests, `assert cohort { age >= 18 }`.

use rtemis_r8_parser::{MAX_EXPRESSION_DEPTH, SourceSpan, Token, TokenFound};

use super::{Parse, Parser, refuse};
use crate::error::{ExpectedPart, RationalePlace, SyntaxError, SyntaxErrorKind as K};
use crate::tree::{AssertedCondition, Assertion, Value, ValueKind};

/// The word that begins an assertion where a name or a brace follows it. Elsewhere it is a name.
pub(super) const ASSERT: &str = "assert";

/// The refusal `e` within the braces, which names a line of `///` in the middle of a condition.
fn misplaced_in_condition(e: SyntaxError) -> SyntaxError {
    let is_in_condition = matches!(e.found(), Some(TokenFound::Rationale))
        || *e.kind() == K::RationaleMisplaced(RationalePlace::InMember);
    match is_in_condition {
        true => refuse(K::RationaleMisplaced(RationalePlace::InCondition), e.span()),
        false => e,
    }
}

impl Parser {
    /// `"assert" [name] "{" condition { condition } "}"`, each condition to the end of its line,
    /// and the place of its last brace.
    pub(super) fn assertion(&mut self) -> Parse<(Assertion, SourceSpan)> {
        self.tokens.next();
        let mut table = None;
        if !self.tokens.peek().0.is("{") {
            table = Some(self.bound_name()?);
            let (after, at) = self.tokens.peek();
            if !matches!(after, Token::LineEnd | Token::End) && !after.is("{") {
                return Err(refuse(K::AssertionOfValue, at));
            }
        }
        let start = self.expect("{", ExpectedPart::ConditionsOfAssertion)?;
        self.depth += 1;
        if self.depth > MAX_EXPRESSION_DEPTH {
            return Err(refuse(K::TooDeep, start));
        }
        let read = self.conditions(start);
        self.depth -= 1;
        let (conditions, end) = read.map_err(misplaced_in_condition)?;
        let assertion = Assertion {
            table,
            opening: start.start,
            conditions,
        };
        Ok((assertion, end))
    }

    /// The conditions after the brace at `start`, and the place of the brace after them.
    fn conditions(&mut self, start: SourceSpan) -> Parse<(Box<[AssertedCondition]>, SourceSpan)> {
        let mut conditions = Vec::new();
        loop {
            while *self.tokens.peek().0 == Token::LineEnd {
                self.tokens.next();
            }
            if self.tokens.peek().0.is("}") {
                let end = self.tokens.next().1;
                return match conditions.is_empty() {
                    true => Err(refuse(K::AssertionEmpty, super::join(start, end))),
                    false => Ok((conditions.into(), end)),
                };
            }
            let rationale = self.rationale_of_member()?;
            conditions.push(AssertedCondition {
                value: self.condition()?,
                rationale,
            });
            let after = self.tokens.peek().0;
            if *after != Token::LineEnd && !after.is("}") {
                return Err(self.unexpected(ExpectedPart::EndOfCondition));
            }
        }
    }

    /// A value that can be true or false in a row.
    fn condition(&mut self) -> Parse<Value> {
        let (first, at) = self.tokens.peek();
        if let Token::Name(n) | Token::QuotedName(n) = first
            && self.tokens.peek_nth(1).0.is("=")
        {
            let name = n.as_str().into();
            return Err(refuse(K::AssertionBinding { name }, at));
        }
        let value = self.item()?;
        let is_rule = match &value.kind {
            ValueKind::Call(c) if c.namespace.is_none() && *c.name.name == *"rule" => true,
            ValueKind::List(_)
            | ValueKind::Record(_)
            | ValueKind::Nothing
            | ValueKind::Variant { .. } => false,
            _ => return Ok(value),
        };
        Err(refuse(K::AssertionForm { is_rule }, value.span))
    }
}

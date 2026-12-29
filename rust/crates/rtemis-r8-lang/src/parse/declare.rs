//! The declarations of types, and the attributes above each part of a declaration.

use rtemis_r8_parser::{ParsedExprKind, ParsedTypeKind, SourceSpan, Token, TokenFound};

use super::{Parse, Parser, join, refuse};
use crate::error::{ExpectedPart, RationalePlace, SyntaxErrorKind as K};
use crate::tree::{
    Attribute, AttributeValue, DeclaredRule, Field, Identifier, Parameter, Rationale, Rules,
    Struct, Value, ValueKind,
};

/// The word before the braces of the rules of a declaration.
const RULES: &str = "rules";

impl Parser {
    /// The attributes above the statement at the position, which passes over the ends of their
    /// lines. A declaration of a type alone takes them.
    pub(super) fn attributes_of_statement(&mut self) -> Parse<Box<[Attribute]>> {
        let at = self.tokens.peek().1;
        if !self.tokens.peek().0.is("#[") {
            return Ok([].into());
        }
        let (below, place) = self.below_attributes();
        match below {
            Token::End => {}
            Token::Rationale(_) => {
                return Err(refuse(
                    K::RationaleMisplaced(RationalePlace::InMember),
                    place,
                ));
            }
            t if t.is("struct") => {}
            _ => return Err(refuse(K::AttributeMisplaced, at)),
        }
        let mut attributes = Vec::new();
        while self.tokens.peek().0.is("#[") {
            attributes.extend(self.attributes(&Struct::ATTRIBUTES, &attributes)?);
            while *self.tokens.peek().0 == Token::LineEnd {
                self.tokens.next();
            }
        }
        match self.tokens.peek().0 {
            Token::End => Err(self.unexpected(ExpectedPart::Declaration)),
            _ => Ok(attributes.into()),
        }
    }

    /// The first token after the attributes at the position and the ends of their lines.
    fn below_attributes(&self) -> (&Token, SourceSpan) {
        let (mut n, mut open) = (0, 0_u32);
        loop {
            let (token, at) = self.tokens.peek_nth(n);
            if ["#[", "(", "[", "{"].iter().any(|p| token.is(p)) {
                open += 1;
            } else if *token == Token::End || open == 0 && *token != Token::LineEnd {
                return (token, at);
            } else if [")", "]", "}"].iter().any(|p| token.is(p)) {
                open -= 1;
            }
            n += 1;
        }
    }

    /// `name "{" [field { "," field } [","]] ["rules" "{" { rule } "}"] "}"`, the text after
    /// `struct`, below `attributes`. A comma stands between the last field and `rules`.
    pub(super) fn structure(&mut self, attributes: Box<[Attribute]>) -> Parse<Struct> {
        if self.tokens.peek().0.is("{") {
            return Err(self.unexpected(ExpectedPart::NameOfStruct));
        }
        let name = self.bound_name()?;
        let start = self.expect("{", ExpectedPart::FieldsOfStruct)?;
        self.members(name, attributes, start)
            .map_err(|e| match e.found() {
                Some(TokenFound::Rationale) => {
                    refuse(K::RationaleMisplaced(RationalePlace::InMember), e.span())
                }
                _ => e,
            })
    }

    /// The fields and the rules after the brace at `start`.
    fn members(
        &mut self,
        name: Identifier,
        attributes: Box<[Attribute]>,
        start: SourceSpan,
    ) -> Parse<Struct> {
        let mut fields = Vec::new();
        let mut rules = None;
        while !self.tokens.peek().0.is("}") {
            let rationale = self.rationale_of_member()?;
            if self.tokens.peek().0.is(RULES) && self.tokens.peek_nth(1).0.is("{") {
                if let Some(r) = rationale {
                    let place = RationalePlace::AboveUnnamed;
                    return Err(refuse(K::RationaleMisplaced(place), r.span));
                }
                rules = Some(self.rules()?);
                break;
            }
            self.field(rationale, &mut fields)?;
            if !self.tokens.peek().0.is(",") {
                break;
            }
            self.tokens.next();
        }
        let expected = match rules {
            Some(_) => ExpectedPart::ClosingBraceAfterRules,
            None => ExpectedPart::CommaOrClosingBrace,
        };
        let end = self.expect("}", expected)?;
        Ok(Struct {
            name,
            attributes,
            fields: fields.into(),
            rules,
            braces: join(start, end),
        })
    }

    /// `{ attribute } ["optional"] name ":" type ["=" value]` below `rationale`, added to the
    /// `fields` before it.
    fn field(&mut self, rationale: Option<Rationale>, fields: &mut Vec<Field>) -> Parse<()> {
        let attributes = self.attributes(&Field::ATTRIBUTES, &[])?;
        let is_name = |t: &Token| matches!(t, Token::Name(_) | Token::QuotedName(_));
        let is_optional = self.tokens.peek().0.is("optional") && is_name(self.tokens.peek_nth(1).0);
        if is_optional {
            self.tokens.next();
        }
        if !is_name(self.tokens.peek().0) {
            return Err(self.unexpected(ExpectedPart::FieldName));
        }
        let name = self.entry_name()?;
        if fields.iter().any(|f| f.name().name == name.name) {
            return Err(refuse(K::EntryRepeated { name: name.name }, name.span));
        }
        self.expect(":", ExpectedPart::TypeOfField)?;
        let ty = self.tokens.type_expression()?;
        let is_option = match &ty.kind {
            ParsedTypeKind::Optional(_) => true,
            ParsedTypeKind::Named {
                namespace, name, ..
            } => namespace.is_none() && **name == *"Option",
        };
        if is_option {
            return Err(refuse(K::FieldTypeOptional { name: name.name }, ty.span));
        }
        let mut default = None;
        if self.tokens.peek().0.is("=") {
            let at = self.tokens.next().1;
            if is_optional {
                return Err(refuse(K::FieldOptionalDefault { name: name.name }, at));
            }
            default = Some(self.value()?);
        }
        fields.push(Field {
            parameter: Parameter { name, ty, default },
            is_optional,
            attributes,
            rationale,
        });
        Ok(())
    }

    /// `"rules" "{" { rule } "}"`, each rule to the end of its line.
    fn rules(&mut self) -> Parse<Rules> {
        self.tokens.next();
        let start = self.tokens.next().1;
        let mut rules: Vec<DeclaredRule> = Vec::new();
        loop {
            while *self.tokens.peek().0 == Token::LineEnd {
                self.tokens.next();
            }
            if self.tokens.peek().0.is("}") {
                let braces = join(start, self.tokens.next().1);
                let rules = rules.into();
                return Ok(Rules { rules, braces });
            }
            let rule = self.rule()?;
            if let Some(name) = &rule.name
                && rules
                    .iter()
                    .any(|r| r.name().is_some_and(|n| n.name == name.name))
            {
                let kind = K::EntryRepeated {
                    name: name.name.clone(),
                };
                return Err(refuse(kind, name.span));
            }
            rules.push(rule);
            let after = self.tokens.peek().0;
            if *after != Token::LineEnd && !after.is("}") {
                return Err(self.unexpected(ExpectedPart::EndOfRule));
            }
        }
    }

    /// `[name "="] "rule" "(" ... ")"`, or `"@" name`.
    fn rule(&mut self) -> Parse<DeclaredRule> {
        let rationale = self.rationale_of_member()?;
        if *self.tokens.peek().0 == Token::End {
            return Err(self.unexpected(ExpectedPart::EndOfRule));
        }
        let mut name = None;
        if self.tokens.peek_nth(1).0.is("=") {
            name = Some(self.bound_name()?);
            self.tokens.next();
            self.next_line();
        }
        if let (Some(r), None) = (&rationale, &name) {
            let place = RationalePlace::AboveUnnamed;
            return Err(refuse(K::RationaleMisplaced(place), r.span));
        }
        let value = self.value()?;
        let of_session = match &value.kind {
            ValueKind::Call(c) if c.namespace.is_none() && *c.name.name == *"rule" => None,
            ValueKind::Expression(e) if name.is_none() => match e.kind() {
                ParsedExprKind::SessionValue(names) if names.len() == 1 => Some(&names[0]),
                _ => return Err(refuse(K::RuleForm, value.span)),
            },
            _ => return Err(refuse(K::RuleForm, value.span)),
        };
        if let Some((of, span)) = of_session {
            name = Some(Identifier {
                name: (&**of).into(),
                span: *span,
            });
        }
        Ok(DeclaredRule {
            name,
            value,
            rationale,
        })
    }

    /// The lines of `///` above the member at the position, each on a line of its own after the
    /// member before.
    pub(super) fn rationale_of_member(&mut self) -> Parse<Option<Rationale>> {
        // The brace, the comma, or the end of the line before the member.
        let position = self.tokens.position();
        self.tokens.set_position(position - 1);
        let start = self.tokens.next().1.start;
        let before = self.line(start);
        let Some(r) = self.rationale() else {
            return Ok(None);
        };
        let last = self.line(r.span.end - 1);
        let place = match self.tokens.peek().0 {
            _ if self.line(r.span.start) == before => RationalePlace::InMember,
            Token::End => RationalePlace::AboveEnd,
            t if t.is("}") => RationalePlace::AboveClosingBrace,
            _ if self.empty_lines.contains(&(last + 1)) => RationalePlace::AboveEmptyLine,
            _ => return Ok(Some(r).filter(|r| !r.text.trim().is_empty())),
        };
        Err(refuse(K::RationaleMisplaced(place), r.span))
    }

    /// The attributes at the position, on one line or on several within brackets, below those
    /// `before`. The declaration takes those of the words `known`.
    pub(super) fn attributes(
        &mut self,
        known: &'static [&'static str],
        before: &[Attribute],
    ) -> Parse<Box<[Attribute]>> {
        let mut attributes: Vec<Attribute> = Vec::new();
        while self.tokens.peek().0.is("#[") {
            let start = self.tokens.next().1;
            let Token::Name(word) = self.tokens.peek().0.clone() else {
                return Err(self.unexpected(ExpectedPart::AttributeWord));
            };
            let at = self.tokens.next().1;
            let word: Box<str> = word.into();
            if !known.contains(&&*word) {
                return Err(refuse(K::AttributeUnknown { word, known }, at));
            }
            let value = self.attribute_value(&word, at)?;
            let end = self.expect("]", ExpectedPart::ClosingBracketOfAttribute)?;
            let word = Identifier {
                name: word,
                span: at,
            };
            let span = join(start, end);
            let attribute = Attribute { word, value, span };
            let is_twice =
                |a: &Attribute| a.word.name == attribute.word.name && a.key() == attribute.key();
            if before.iter().chain(&attributes).any(is_twice) {
                let key = attribute.key().map(Into::into);
                let word = attribute.word.name;
                return Err(refuse(K::AttributeRepeated { word, key }, at));
            }
            attributes.push(attribute);
        }
        Ok(attributes.into())
    }

    /// What stands between the word `word` of an attribute, at `at`, and its closing bracket.
    fn attribute_value(&mut self, word: &str, at: SourceSpan) -> Parse<AttributeValue> {
        let wrong = || refuse(K::AttributeValue { word: word.into() }, at);
        let is_opened = self.tokens.peek().0.is("(");
        if word == "sensitive" {
            return match is_opened {
                true => Err(wrong()),
                false => Ok(AttributeValue::Flag),
            };
        }
        if !is_opened {
            return Err(wrong());
        }
        self.tokens.next();
        let first = self.tokens.next().0;
        let value = match (word, first) {
            ("description" | "unit", Token::String(s))
                if !s.trim().is_empty() && !s.contains(char::is_control) =>
            {
                AttributeValue::String(s.into())
            }
            ("version", Token::Number(n, false)) => match n.parse() {
                Ok(n) if n > 0 => AttributeValue::Version(n),
                _ => return Err(wrong()),
            },
            ("extension", Token::String(key)) if self.tokens.peek().0.is(",") => {
                self.tokens.next();
                let key = key.into();
                let value: Value = self.item()?;
                AttributeValue::Extension { key, value }
            }
            ("resolve", Token::Name(n)) if n == "context" => AttributeValue::Context,
            ("resolve", Token::Name(n)) if n == "compute" && self.tokens.peek().0.is("=") => {
                self.tokens.next();
                AttributeValue::Compute(self.tokens.expression()?)
            }
            _ => return Err(wrong()),
        };
        match self.tokens.next().0.is(")") {
            true => Ok(value),
            false => Err(wrong()),
        }
    }
}

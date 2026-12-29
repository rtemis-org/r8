//! The declarations of types, and the attributes above each part of a declaration.

use rtemis_r8_parser::{
    MAX_EXPRESSION_DEPTH, ParsedExprKind, ParsedType, ParsedTypeKind, SourceSpan, Token,
    TokenFound, is_infix,
};

use super::{Parse, Parser, join, refuse};
use crate::error::{ExpectedPart, MemberOf, RationalePlace, SyntaxErrorKind as K};
use crate::tree::{
    Attribute, AttributeValue, Columns, DeclaredRule, Field, Identifier, Members, OF_DECLARATION,
    Parameter, Rationale, Rules, Struct, Table, Value, ValueKind, braces_of,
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
            t if ["struct", "table", "open"].iter().any(|w| t.is(w)) => {}
            _ => return Err(refuse(K::AttributeMisplaced, at)),
        }
        let mut attributes = Vec::new();
        while self.tokens.peek().0.is("#[") {
            attributes.extend(self.attributes(&OF_DECLARATION, &attributes)?);
            while *self.tokens.peek().0 == Token::LineEnd {
                self.tokens.next();
            }
        }
        match self.tokens.peek().0 {
            Token::End => Err(self.unexpected(ExpectedPart::Declaration)),
            t if t.is("struct") || self.begins_table() => Ok(attributes.into()),
            // `table = 1` below an attribute.
            _ => Err(refuse(K::AttributeMisplaced, at)),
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
            return Err(self.unexpected(ExpectedPart::NameOf(MemberOf::Struct)));
        }
        let name = self.bound_name()?;
        let members = self.members(MemberOf::Struct)?;
        Ok(Struct {
            name,
            attributes,
            members,
        })
    }

    /// Whether `table name`, `table {`, or either after `open` stands at the position.
    pub(super) fn begins_table(&self) -> bool {
        let is_open = self.tokens.peek().0.is("open");
        let [word, name] = [0, 1].map(|n| self.tokens.peek_nth(n + usize::from(is_open)).0);
        let is_name = matches!(name, Token::Name(_) | Token::QuotedName(_)) && !is_infix(name);
        word.is("table") && (is_name || name.is("{"))
    }

    /// `["open"] "table" name "{" [column { "," column } [","]] ["rules" "{" { rule } "}"] "}"`,
    /// below `attributes`.
    pub(super) fn table(&mut self, attributes: Box<[Attribute]>) -> Parse<Table> {
        let is_open = self.tokens.next().0.is("open");
        if is_open {
            self.tokens.next();
        }
        if self.tokens.peek().0.is("{") {
            return Err(self.unexpected(ExpectedPart::NameOf(MemberOf::Table)));
        }
        let name = self.bound_name()?;
        let members = self.members(MemberOf::Table)?;
        Ok(Table {
            name,
            attributes,
            columns: Columns { is_open, members },
        })
    }

    /// The type at the position, with the columns of each table that it declares in place, in
    /// the text's order.
    pub(super) fn typed(&mut self) -> Parse<(ParsedType, Box<[Columns]>)> {
        let ty = self.tokens.type_expression()?;
        let mut places = Vec::new();
        braces_of(&ty, &mut |is_open, braces| places.push((is_open, braces)));
        if places.is_empty() {
            return Ok((ty, [].into()));
        }
        let after = self.tokens.peek().1.start;
        let mut tables = Vec::new();
        for (is_open, braces) in places {
            self.tokens.set_byte(braces.start);
            let members = self.members(MemberOf::Table)?;
            tables.push(Columns { is_open, members });
        }
        self.tokens.set_byte(after);
        Ok((ty, tables.into()))
    }

    /// `"{" ... "}"`: the fields of a struct, or the columns of a table, and then the rules.
    fn members(&mut self, of: MemberOf) -> Parse<Members> {
        let start = self.expect("{", ExpectedPart::MembersOf(of))?;
        self.depth += 1;
        if self.depth > MAX_EXPRESSION_DEPTH {
            return Err(refuse(K::TooDeep, start));
        }
        let read = self.members_after(of, start);
        self.depth -= 1;
        read.map_err(|e| match e.found() {
            Some(TokenFound::Rationale) => {
                refuse(K::RationaleMisplaced(RationalePlace::InMember), e.span())
            }
            _ => e,
        })
    }

    /// The members after the brace at `start`.
    fn members_after(&mut self, of: MemberOf, start: SourceSpan) -> Parse<Members> {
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
            self.field(of, rationale, &mut fields)?;
            if !self.tokens.peek().0.is(",") {
                break;
            }
            self.tokens.next();
        }
        let expected = match rules {
            Some(_) => ExpectedPart::ClosingBraceAfterRules(of),
            None => ExpectedPart::CommaOrClosingBrace,
        };
        let end = self.expect("}", expected)?;
        Ok(Members {
            fields: fields.into(),
            rules,
            braces: join(start, end),
        })
    }

    /// `{ attribute } ["optional"] name ":" type ["=" value]`, or, of a table,
    /// `{ attribute } ["optional"] ["unique"] name ":" type`, below `rationale`, added to the
    /// `fields` before it.
    fn field(
        &mut self,
        of: MemberOf,
        rationale: Option<Rationale>,
        fields: &mut Vec<Field>,
    ) -> Parse<()> {
        let attributes = match of {
            MemberOf::Struct => self.attributes(&Field::ATTRIBUTES, &[])?,
            MemberOf::Table => self.attributes(&Field::ATTRIBUTES_OF_COLUMN, &[])?,
        };
        let is_optional = self.passes_word("optional").is_some();
        let unique = self.passes_word("unique");
        if let Some(at) = unique {
            if of == MemberOf::Struct {
                return Err(refuse(K::FieldUnique, at));
            }
            if let Some(at) = self.passes_word("optional") {
                return Err(refuse(K::OptionalAfterUnique, at));
            }
        }
        if !matches!(self.tokens.peek().0, Token::Name(_) | Token::QuotedName(_)) {
            return Err(self.unexpected(ExpectedPart::MemberName(of)));
        }
        let name = self.entry_name()?;
        if fields.iter().any(|f| f.name().name == name.name) {
            return Err(refuse(K::EntryRepeated { name: name.name }, name.span));
        }
        if ![Token::End, Token::Punctuation(":")].contains(self.tokens.peek().0) {
            let kind = K::MemberWithoutType {
                name: name.name,
                of,
            };
            return Err(refuse(kind, name.span));
        }
        self.expect(":", ExpectedPart::TypeOfMember(of))?;
        let (ty, tables) = self.typed()?;
        let is_option = match &ty.kind {
            ParsedTypeKind::Optional(_) => true,
            ParsedTypeKind::Table { .. } => false,
            ParsedTypeKind::Named {
                namespace, name, ..
            } => namespace.is_none() && **name == *"Option",
        };
        if is_option {
            let name = name.name;
            return Err(refuse(K::FieldTypeOptional { name, of }, ty.span));
        }
        let mut default = None;
        if self.tokens.peek().0.is("=") {
            let at = self.tokens.next().1;
            if of == MemberOf::Table {
                return Err(refuse(K::ColumnDefault { name: name.name }, at));
            }
            if is_optional {
                return Err(refuse(K::FieldOptionalDefault { name: name.name }, at));
            }
            default = Some(self.value()?);
        }
        fields.push(Field {
            parameter: Parameter {
                name,
                ty,
                tables,
                default,
            },
            is_optional,
            is_unique: unique.is_some(),
            attributes,
            rationale,
        });
        Ok(())
    }

    /// The place of `word`, which stands at the position before a name, and which this passes
    /// over; `None` where it is the name.
    fn passes_word(&mut self, word: &str) -> Option<SourceSpan> {
        let is_name = matches!(
            self.tokens.peek_nth(1).0,
            Token::Name(_) | Token::QuotedName(_)
        );
        (is_name && self.tokens.peek().0.is(word)).then(|| self.tokens.next().1)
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

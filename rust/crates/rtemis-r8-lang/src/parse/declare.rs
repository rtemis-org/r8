//! The declarations of types, and the attributes above each part of a declaration.

use rtemis_r8_parser::{
    MAX_EXPRESSION_DEPTH, ParsedExprKind, ParsedType, ParsedTypeKind, SourceSpan, Token,
    TokenFound, is_infix,
};

use super::{Parse, Parser, join, refuse};
use crate::error::{ExpectedPart, MemberOf, RationalePlace, SyntaxError, SyntaxErrorKind as K};
use crate::tree::{
    Attribute, AttributeValue, Columns, DeclaredRule, Enum, Field, Identifier, Members, NamedType,
    OF_DECLARATION, Override, Parameter, Rationale, Rules, StatementKind, Struct, Table, TypeName,
    Value, ValueKind, Variant, VariantFields, VariantKind, braces_of,
};

/// The word before the braces of the rules of a declaration.
const RULES: &str = "rules";

/// The refusal `e` of a member of a declaration, which names a line of `///` in its middle.
pub(super) fn misplaced_in_member(e: SyntaxError) -> SyntaxError {
    match e.found() {
        Some(TokenFound::Rationale) => {
            refuse(K::RationaleMisplaced(RationalePlace::InMember), e.span())
        }
        _ => e,
    }
}

impl Parser {
    /// The attributes above the statement at the position, which passes over the ends of their
    /// lines. A declaration of a type alone takes them.
    pub(super) fn attributes_of_statement(&mut self) -> Parse<Box<[Attribute]>> {
        let at = self.tokens.peek().1;
        if !self.tokens.peek().0.is("#[") {
            return Ok([].into());
        }
        let (below, place) = self.tokens.peek_nth(self.below_attributes());
        match below {
            Token::End => {}
            Token::Rationale(_) => {
                return Err(refuse(
                    K::RationaleMisplaced(RationalePlace::InMember),
                    place,
                ));
            }
            t if ["struct", "table", "open", "enum"].iter().any(|w| t.is(w)) => {}
            _ => return Err(refuse(K::AttributeMisplaced, at)),
        }
        let known: &[&str] = match below.is("enum") {
            true => &Enum::ATTRIBUTES,
            false => &OF_DECLARATION,
        };
        let mut attributes = Vec::new();
        while self.tokens.peek().0.is("#[") {
            attributes.extend(self.attributes(known, &attributes)?);
            while *self.tokens.peek().0 == Token::LineEnd {
                self.tokens.next();
            }
        }
        match self.tokens.peek().0 {
            Token::End => Err(self.unexpected(ExpectedPart::Declaration)),
            _ if self.declares_type().is_some() => Ok(attributes.into()),
            // `table = 1` below an attribute.
            _ => Err(refuse(K::AttributeMisplaced, at)),
        }
    }

    /// The count of the tokens from the position to the first after the attributes there
    /// and the ends of their lines.
    fn below_attributes(&self) -> usize {
        let (mut n, mut open) = (0, 0_u32);
        loop {
            let token = self.tokens.peek_nth(n).0;
            if ["#[", "(", "[", "{"].iter().any(|p| token.is(p)) {
                open += 1;
            } else if *token == Token::End || open == 0 && *token != Token::LineEnd {
                return n;
            } else if [")", "]", "}"].iter().any(|p| token.is(p)) {
                open -= 1;
            }
            n += 1;
        }
    }

    /// The word that declares a type, where a declaration begins at the position.
    pub(super) fn declares_type(&self) -> Option<&'static str> {
        let [word, name] = [0, 1].map(|n| self.tokens.peek_nth(n).0);
        let is_name = matches!(name, Token::Name(_) | Token::QuotedName(_)) && !is_infix(name);
        if self.begins_table() {
            return Some("table");
        }
        // `type` alone is a name of many texts: `type {` begins no declaration.
        let words = ["struct", "enum", "type"].into_iter();
        let mut found = words.filter(|w| word.is(w) && (is_name || *w != "type" && name.is("{")));
        found.next()
    }

    /// The declaration by `word` at the position, below `attributes`, with the place of its
    /// end.
    pub(super) fn declaration(
        &mut self,
        word: &'static str,
        attributes: Box<[Attribute]>,
    ) -> Parse<(StatementKind, SourceSpan)> {
        Ok(match word {
            "struct" => {
                let of = self.structure(attributes)?;
                let end = of.members.braces;
                (StatementKind::Struct(of), end)
            }
            "enum" => {
                let of = self.enumeration(attributes)?;
                let end = of.braces;
                (StatementKind::Enum(of), end)
            }
            "type" => {
                let of = self.named_type()?;
                let end = of.ty.span;
                (StatementKind::Type(of), end)
            }
            _ => {
                let of = self.table(attributes)?;
                let end = of.columns.members.braces;
                (StatementKind::Table(of), end)
            }
        })
    }

    /// The name of a declaration after its word.
    fn name_of(&mut self, of: MemberOf) -> Parse<Identifier> {
        match self.tokens.peek().0.is("{") {
            true => Err(self.unexpected(ExpectedPart::NameOf(of))),
            false => self.bound_name(),
        }
    }

    /// `"struct" name ["extends" parent] "{" [member { "," member } [","]]
    /// ["rules" "{" { rule } "}"] "}"`, below `attributes`. A comma stands between the last
    /// member and `rules`.
    fn structure(&mut self, attributes: Box<[Attribute]>) -> Parse<Struct> {
        self.tokens.next();
        let name = self.name_of(MemberOf::Struct)?;
        let mut parent = None;
        if self.tokens.peek().0.is("extends") {
            self.tokens.next();
            if !matches!(self.tokens.peek().0, Token::Name(_)) {
                return Err(self.unexpected(ExpectedPart::NameOfParent));
            }
            parent = Some(self.type_name()?);
        }
        let members = self.members(MemberOf::Struct)?;
        if let (None, Some(first)) = (&parent, members.overrides.first()) {
            return Err(refuse(K::OverrideWithoutParent, first.name.span));
        }
        Ok(Struct {
            name,
            attributes,
            parent,
            members,
        })
    }

    /// `[namespace "::"] name`, at a name.
    fn type_name(&mut self) -> Parse<TypeName> {
        let name = self.bound_name()?;
        if !self.tokens.peek().0.is("::") {
            let namespace = None;
            return Ok(TypeName { namespace, name });
        }
        self.tokens.next();
        let namespace = Some(name);
        let name = self.bound_name()?;
        Ok(TypeName { namespace, name })
    }

    /// `"type" name "=" type`, whose type may begin the next line.
    fn named_type(&mut self) -> Parse<NamedType> {
        self.tokens.next();
        let name = self.bound_name()?;
        self.expect("=", ExpectedPart::TypeAfterName)?;
        self.next_line();
        let (ty, tables) = self.typed()?;
        Ok(NamedType { name, ty, tables })
    }

    /// `"enum" name "{" [variant { "," variant } [","]] "}"`, below `attributes`.
    fn enumeration(&mut self, attributes: Box<[Attribute]>) -> Parse<Enum> {
        self.tokens.next();
        let name = self.name_of(MemberOf::Enum)?;
        let start = self.expect("{", ExpectedPart::MembersOf(MemberOf::Enum))?;
        let read = self
            .items("}", start, Parser::variant)
            .and_then(|variants| {
                let end = self.expect("}", ExpectedPart::CommaOrClosingBrace)?;
                Ok((variants.into(), join(start, end)))
            });
        let (variants, braces) = read.map_err(misplaced_in_member)?;
        Ok(Enum {
            name,
            attributes,
            variants,
            braces,
        })
    }

    /// `{ attribute } name ["{" fields "}" | "(" struct ")"]`, added to the `variants` before
    /// it.
    fn variant(&mut self, variants: &mut Vec<Variant>) -> Parse<()> {
        let rationale = self.rationale_of_member()?;
        let attributes = self.attributes(&Variant::ATTRIBUTES, &[])?;
        if !matches!(self.tokens.peek().0, Token::Name(_) | Token::QuotedName(_)) {
            return Err(self.unexpected(ExpectedPart::MemberName(MemberOf::Enum)));
        }
        let name = self.entry_name()?;
        if variants.iter().any(|v| v.name.name == name.name) {
            return Err(refuse(K::EntryRepeated { name: name.name }, name.span));
        }
        let after = self.tokens.peek().0;
        let kind = if after.is("{") {
            let members = self.members(MemberOf::Variant)?;
            VariantKind::Fields(VariantFields { members })
        } else if after.is("(") {
            VariantKind::Struct(self.struct_of(&name)?)
        } else {
            VariantKind::Unit
        };
        variants.push(Variant {
            name,
            kind,
            attributes,
            rationale,
        });
        Ok(())
    }

    /// `"(" struct ")"` after the name of the variant `of`.
    fn struct_of(&mut self, of: &Identifier) -> Parse<TypeName> {
        self.tokens.next();
        let (first, at) = self.tokens.peek();
        if *first == Token::End {
            return Err(self.unexpected(ExpectedPart::NameOfParent));
        }
        let form = K::VariantForm {
            name: of.name.clone(),
        };
        if !matches!(first, Token::Name(_)) {
            return Err(refuse(form, at));
        }
        let name = self.type_name()?;
        match self.tokens.peek() {
            (Token::End, _) => Err(self.unexpected(ExpectedPart::CommaOrClosingParenthesis)),
            (t, _) if t.is(")") => {
                self.tokens.next();
                Ok(name)
            }
            (_, at) => Err(refuse(form, at)),
        }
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
        let name = self.name_of(MemberOf::Table)?;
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
        read.map_err(misplaced_in_member)
    }

    /// The members after the brace at `start`.
    fn members_after(&mut self, of: MemberOf, start: SourceSpan) -> Parse<Members> {
        let (mut fields, mut overrides) = (Vec::new(), Vec::new());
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
            self.field(of, rationale, &mut fields, &mut overrides)?;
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
            overrides: overrides.into(),
            rules,
            braces: join(start, end),
        })
    }

    /// `{ attribute } ["optional"] name ":" type ["=" value]`, or, of a table,
    /// `{ attribute } ["optional"] ["unique"] name ":" type`, below `rationale`, added to the
    /// `fields` before it; or a change to a field of the parent, added to the `overrides`.
    fn field(
        &mut self,
        of: MemberOf,
        rationale: Option<Rationale>,
        fields: &mut Vec<Field>,
        overrides: &mut Vec<Override>,
    ) -> Parse<()> {
        let is_known = |n: &str, overrides: &[Override], fields: &[Field]| {
            fields.iter().any(|f| *f.name().name == *n)
                || overrides.iter().any(|o| *o.name.name == *n)
        };
        let below = self.below_attributes();
        if self.is_word_of_name("override", below) {
            if of != MemberOf::Struct {
                return Err(refuse(
                    K::OverrideWithoutParent,
                    self.tokens.peek_nth(below + 1).1,
                ));
            }
            let change = self.change(rationale)?;
            if is_known(&change.name.name, overrides, fields) {
                let Identifier { name, span } = change.name;
                return Err(refuse(K::EntryRepeated { name }, span));
            }
            overrides.push(change);
            return Ok(());
        }
        let attributes = match of {
            MemberOf::Table => self.attributes(&Field::ATTRIBUTES_OF_COLUMN, &[])?,
            _ => self.attributes(&Field::ATTRIBUTES, &[])?,
        };
        let is_optional = self.passes_word("optional").is_some();
        let unique = self.passes_word("unique");
        if let Some(at) = unique {
            if of != MemberOf::Table {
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
        if is_known(&name.name, overrides, fields) {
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

    /// `{ attribute } "override" name ["=" value]`, below `rationale`. It states a default or
    /// an attribute.
    fn change(&mut self, rationale: Option<Rationale>) -> Parse<Override> {
        let attributes = self.attributes(&Override::ATTRIBUTES, &[])?;
        self.tokens.next();
        let name = self.entry_name()?;
        let (after, at) = self.tokens.peek();
        if after.is(":") {
            return Err(refuse(K::OverrideWithType { name: name.name }, at));
        }
        let mut default = None;
        if after.is("=") {
            self.tokens.next();
            default = Some(self.value()?);
        } else if *after == Token::End {
            return Err(self.unexpected(ExpectedPart::CommaOrClosingBrace));
        } else if attributes.is_empty() {
            let kind = K::OverrideWithoutChange { name: name.name };
            return Err(refuse(kind, name.span));
        }
        Ok(Override {
            name,
            default,
            attributes,
            rationale,
        })
    }

    /// Whether `word` stands before a name at the token `n` after the position.
    fn is_word_of_name(&self, word: &str, n: usize) -> bool {
        let [token, name] = [n, n + 1].map(|n| self.tokens.peek_nth(n).0);
        token.is(word) && matches!(name, Token::Name(_) | Token::QuotedName(_))
    }

    /// The place of `word`, which stands at the position before a name, and which this passes
    /// over; `None` where it is the name.
    fn passes_word(&mut self, word: &str) -> Option<SourceSpan> {
        self.is_word_of_name(word, 0).then(|| self.tokens.next().1)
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
            ("description" | "unit" | "tag", Token::String(s))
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

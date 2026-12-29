//! Declaration checks over one IR document.
//!
//! [`check_document`] reports every problem a document holds on its own:
//! names, duplicates, versions, the shape of each field type, and the rules.
//! Checks that need other documents (an impl's trait, the fields of
//! `type_table(of = S)`, the tag members of the traits a type implements) run
//! when the registry holds every declaration.

use std::collections::HashSet;

use crate::validate::MAX_NESTING;

use super::decl::{
    ColumnDef, FieldDef, FunctionDef, MethodDef, ParamDef, ReturnType, RuleDef, StructDef,
    TableDef, TraitDef, VariantKind,
};
use super::decl_error::{Bounds, DeclErrorKind, DeclErrorKind as K, Item, Owner};
use super::document::{IrDocument, TypeDef};
use super::files;
use super::types::{FieldType, Resolve};
use crate::name::{Name, QualifiedName, is_host_keyword, is_syntactic_r_name};
use crate::rules::{CompiledRule, NotKept, RowRule, TypeLookup, check_computed, kept_parts};

/// A problem in a declaration, located by a JSON Pointer into the document.
#[derive(Debug, Clone, PartialEq)]
pub struct DeclError {
    /// A stable code, such as `name_host_keyword`.
    pub code: &'static str,
    /// A JSON Pointer to the offending member.
    pub path: String,
    /// The fault of a rule's expression, which words the message in a host's
    /// syntax; `None` for another problem. Private to the crate with `kind`,
    /// so that code outside it cannot clear both.
    pub(crate) fault: Option<Box<crate::rules::Fault>>,
    /// The typed problem, whose code and sentence the problem holds; `None`
    /// for a rule's fault. Every constructor sets the fault or the kind, so
    /// [`DeclError::message_in`] words each problem from one of them.
    pub(crate) kind: Option<Box<DeclErrorKind>>,
    /// The names of the variant, the field, the column, or the parameter that
    /// `path` is in, outermost first, which the message in R's syntax states;
    /// empty where the problem's finder does not know them.
    pub(crate) names: Vec<String>,
}

/// What the names of a declaration's rules read.
#[derive(Clone, Copy)]
enum Scope<'a> {
    /// The fields of a struct or a variant.
    Fields,
    /// The columns of a table, whose rows the rules hold over.
    Rows,
    /// The typed parameters of a function or a trait method.
    TypedParameters,
    /// The typed parameters of a function or a trait method, and its value of
    /// this type as `.result`: the names of a guarantee.
    Guarantee(&'a FieldType),
}

impl DeclError {
    /// The fault of a rule's expression, `None` for another problem.
    pub fn fault(&self) -> Option<&crate::rules::Fault> {
        self.fault.as_deref()
    }

    /// The problem `kind` at `path`, with its code and its host-neutral
    /// sentence.
    pub(crate) fn of_kind(path: impl Into<String>, kind: DeclErrorKind) -> DeclError {
        DeclError {
            code: kind.code(),
            path: path.into(),
            fault: None,
            kind: Some(Box::new(kind)),
            names: Vec::new(),
        }
    }

    /// The problem of the rule error `e` at `path`, the place of its rule
    /// followed by its path into the rule.
    pub fn of_rule(e: crate::rules::RuleError, path: String) -> DeclError {
        DeclError {
            code: e.code,
            path,
            fault: Some(e.fault),
            kind: None,
            names: Vec::new(),
        }
    }

    /// `declaration_not_read`: a declaration whose structure is no form of the IR,
    /// at the declaration as a whole, as the reader states it in `why`, such
    /// as serde_json's error with its line and column in the text. A host's
    /// reader of its own objects gives the same code at the member that does
    /// not read ([`crate::semi_structured::host_extensions`]).
    pub fn not_read(why: impl std::fmt::Display) -> DeclError {
        DeclError::of_kind(
            String::new(),
            K::NotRead {
                why: why.to_string(),
            },
        )
    }

    /// The argument of a declaration function that does not build, `e`, at
    /// `path` of a declaration read from a host's objects, with the code of
    /// its place: `field_type`, `field_default`, `column_position`,
    /// `variant_declaration`, or `declaration_argument`, and its sentence in
    /// the host's syntax ([`DeclError::message_in`]).
    #[doc(hidden)]
    pub fn of_build(path: impl Into<String>, e: super::build::BuildError) -> DeclError {
        DeclError::of_kind(
            path,
            K::Build {
                error: e,
                given: None,
            },
        )
    }

    /// `field_default` at `path`: the default of `name`, of the R8 type `ty`,
    /// that is no value of an R8 type.
    #[doc(hidden)]
    pub fn default_not_value(path: &str, name: &str, ty: &QualifiedName) -> DeclError {
        let name = name.to_string();
        let ty = ty.to_string();
        let given = None;
        DeclError::of_kind(path, K::DefaultNotValue { name, ty, given })
    }

    /// The problem in the member `name` of a declaration, a variant, a field, a
    /// column, or a parameter, which holds the members that the problem names
    /// already.
    #[doc(hidden)]
    pub fn of_member(mut self, name: &str) -> DeclError {
        self.names.insert(0, name.to_string());
        self
    }

    /// A name at `path` of a declaration read from a host's objects that is
    /// outside the grammar of its names: `column_name` for a column,
    /// `name_reserved` for a reserved word, and `name_pattern` otherwise.
    #[doc(hidden)]
    pub fn of_name(path: impl Into<String>, e: crate::name::NameError) -> DeclError {
        DeclError::of_kind(path, K::Name { error: e })
    }

    /// `declaration_not_read` at `path`: a member of a declaration read
    /// from a host's objects that is no form of the IR, as the host's reader
    /// states it in `why`.
    #[doc(hidden)]
    pub fn not_read_at(path: impl Into<String>, why: impl std::fmt::Display) -> DeclError {
        DeclError::of_kind(
            path,
            K::MemberNotRead {
                why: why.to_string(),
            },
        )
    }

    /// `(path, name, error) -> DeclError`: `default_invalid` for the default at
    /// `path` of the field, the parameter, or the column `name`, which the check
    /// of a value refuses with `error`, at the place of the problem within it.
    #[doc(hidden)]
    pub fn default_refused(path: &str, name: &str, error: crate::validate::ValueError) -> Self {
        DeclError::of_kind(
            format!("{path}{}", error.path),
            K::DefaultInvalid {
                name: name.to_string(),
                error: Box::new(error),
            },
        )
    }

    /// [`DeclError::default_refused`] for a default that has no literal of its
    /// type.
    #[doc(hidden)]
    pub fn default_unwritten(path: &str, name: &str, error: super::LiteralError) -> Self {
        if let super::literal::Reason::NoLiteral(ty) = error.reason {
            let ty = ty.replace("()", "(...)");
            let at = format!("{path}{}", error.pointer());
            let mut e = DeclError::default_unheld(at, path, name, ty);
            if let Some(K::DefaultUnheld { whole, .. }) = e.kind.as_deref_mut() {
                *whole = error.path.is_empty();
            }
            return e;
        }
        DeclError::default_refused(path, name, error.into_value_error())
    }

    /// The refusal of a default of one value, whose message names no element.
    #[doc(hidden)]
    pub fn of_one_value(mut self) -> DeclError {
        if let Some(K::DefaultInvalid { error, .. }) = self.kind.as_deref_mut()
            && let [crate::problem::Segment::Element(..)] = error.segments[..]
        {
            error.segments.clear();
        }
        self
    }

    /// The refusal of the item `i`, from 0, of a default given as a list, whose
    /// path names the item already, with the item in its message.
    #[doc(hidden)]
    pub fn of_item(mut self, i: u64) -> DeclError {
        use crate::problem::{Held, Segment};
        match self.kind.as_deref_mut() {
            Some(K::DefaultInvalid { error, .. }) => {
                error.segments.insert(0, Segment::Element(i, Held::Boxed));
            }
            Some(K::DefaultUnheld { whole, .. }) => *whole = false,
            _ => {}
        }
        self
    }

    /// The refusal of a default of an option, by the refusal of the value at
    /// the option's type.
    #[doc(hidden)]
    pub fn of_option(mut self) -> DeclError {
        if let Some(K::DefaultUnheld { option, whole, .. }) = self.kind.as_deref_mut() {
            *option = *whole;
        }
        self
    }

    /// `default_invalid` at `at`: the default at `path` of `name`, or a part of
    /// it, is of the type `ty`, whose values no declaration holds.
    fn default_unheld(at: String, path: &str, name: &str, ty: String) -> DeclError {
        DeclError::of_kind(
            at,
            K::DefaultUnheld {
                name: name.to_string(),
                site: super::decl_error::DefaultSite::of(path),
                ty,
                option: false,
                whole: true,
            },
        )
    }

    /// `default_invalid` at `path`: the default of the parameter `name` is of
    /// the type `ty`, a table or a sparse matrix, whose values no declaration
    /// holds; `None` for another type.
    pub(super) fn default_of_type(path: &str, name: &str, ty: &FieldType) -> Option<DeclError> {
        let ty = super::decl_error::unheld_type(ty)?;
        Some(DeclError::default_unheld(path.to_string(), path, name, ty))
    }

    /// `default_invalid` at `path`: the default of the parameter `name` of the type `ty`, of
    /// a file or of a directory, is no call that makes its value.
    pub(crate) fn default_call(
        path: String,
        name: &str,
        ty: &FieldType,
        fault: super::CallFault,
    ) -> DeclError {
        DeclError::of_kind(
            path,
            K::DefaultCall {
                name: name.to_string(),
                is_directory: matches!(ty, FieldType::Directory { .. }),
                fault: Box::new(fault),
            },
        )
    }

    /// `default_invalid` at `path`: the default of the field or the
    /// parameter `name` is of a host's class, the type `ty`, whose objects no
    /// declaration holds.
    #[doc(hidden)]
    pub fn default_host_class(path: &str, name: &str, ty: &FieldType) -> DeclError {
        let ty = super::decl_error::host_class_text(ty);
        DeclError::default_unheld(path.to_string(), path, name, ty)
    }

    /// The record, worded in the syntax `s`, of the refusal of an argument of
    /// a call that declares, which a host raises under its own code
    /// ([`super::build::check_params`], [`super::build::function`]); `None`
    /// for a problem of a declaration, which `declaration_failed` lists.
    pub fn own_record(
        &self,
        s: &dyn crate::problem::Syntax,
    ) -> Option<crate::diagnostic::Diagnostic> {
        match self.kind.as_deref() {
            Some(K::Argument { refusal, received }) => Some(refusal.record(received.clone(), s)),
            _ => None,
        }
    }

    /// The refusal with the change `f` of an empty class name given as a type of
    /// an impl, at the path of the argument that holds it; another problem
    /// unchanged.
    pub(crate) fn of_empty_class(
        mut self,
        f: impl FnOnce(&mut crate::diagnostic::messages::declaration::PositionClassEmpty),
    ) -> DeclError {
        if let Some(K::Argument { refusal, .. }) = self.kind.as_deref_mut()
            && let super::build::ArgumentRefusal::PositionClassEmpty(c) = refusal
        {
            f(c);
            self.path = match (c.argument, &c.dispatched) {
                (Some("targets"), Some(d)) => format!("/targets/{d}"),
                (Some(a), _) => format!("/{a}"),
                (None, _) => self.path,
            };
        }
        self
    }

    /// The refusal of an argument with `received`, the host's description of
    /// the object at its path, which its record states with the position that
    /// the path gives an element, and the sentence of a member that does not
    /// build; another problem unchanged.
    pub fn with_received(mut self, received: crate::diagnostic::Received) -> DeclError {
        if let Some(K::Argument {
            refusal,
            received: r,
        }) = self.kind.as_deref_mut()
        {
            let i = self
                .path
                .rsplit('/')
                .next()
                .filter(|_| refusal.is_of_element());
            let at = i.and_then(|i| i.parse().ok()).or(received.at);
            *r = Some(crate::diagnostic::Received { at, ..received });
        } else if let Some(K::Build { given, .. } | K::DefaultNotValue { given, .. }) =
            self.kind.as_deref_mut()
        {
            *given = Some(received);
        }
        self
    }

    /// The message in the syntax `s`: the fault's sentence for a rule's
    /// expression, and the kind's sentence in `s` for a typed problem, such
    /// as R's `` `&&`(...) `` where the host-neutral text writes `and(...)`.
    /// R's message states the members that hold the problem, where it knows
    /// their names: `` field `a`: ... ``.
    pub fn message_in(&self, s: &dyn crate::problem::Syntax) -> String {
        let message = match (&self.fault, &self.kind) {
            (Some(f), _) => f.sentence(s),
            (None, Some(k)) => match &**k {
                K::Name { error } => {
                    let of = places(&self.path, &self.names).pop();
                    let what = match of {
                        Some((noun, ..)) => format!("{noun} name"),
                        None if self.path == "/tag" => "tag".to_string(),
                        None => "name".to_string(),
                    };
                    super::decl_error::name_sentence(error, &what)
                }
                K::Build { error, given } => {
                    let of = places(&self.path, &self.names).pop();
                    let of = of.and_then(|(noun, _, _, name)| Some(format!("{noun} `{}`", name?)));
                    super::decl_error::build_sentence(error, of.as_deref(), given.as_ref(), s)
                }
                k => k.sentence(s),
            },
            // A struct literal outside these constructors could hold
            // neither; the crate builds none, and `kind` is private to it.
            (None, None) => unreachable!("a DeclError holds a fault or a kind"),
        };
        if self.names.is_empty() || s.notation() != crate::problem::Notation::R {
            return message;
        }
        placed_message(&message, &self.path, &self.names)
    }
}

impl std::fmt::Display for DeclError {
    /// The problem as one line of a host-neutral report: the message, the
    /// code, and the path ([`problem_line`]).
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(&problem_line(
            &self.message_in(&crate::problem::Neutral),
            self.code,
            &self.path,
        ))
    }
}

/// `(message, code, path) -> line`: one problem of a declaration as a line of
/// a message, `message [code at path]`, or `message [code]` for an empty
/// path. The one writer of such a line: [`problem_lines`], the message of
/// `declaration_failed`, and [`DeclError`]'s `Display` write each problem
/// through it.
pub fn problem_line(message: &str, code: &str, path: &str) -> String {
    if path.is_empty() {
        format!("{message} [{code}]")
    } else {
        format!("{message} [{code} at {path}]")
    }
}

/// `(message, code, path, syntax) -> line`: [`problem_line`] in the syntax of
/// a host. R's gives the place before the message in words, counted from 1:
/// `rule 1: ` for `/rules/0`, and `field 2: ` for `/fields/1` where the
/// message names nothing in backticks or its rule by position. Another syntax
/// gives the pointer.
pub(crate) fn problem_line_in(
    message: &str,
    code: &str,
    path: &str,
    s: &dyn crate::problem::Syntax,
) -> String {
    if s.notation() != crate::problem::Notation::R {
        return problem_line(message, code, path);
    }
    problem_line(&placed_message(message, path, &[]), code, "")
}

/// `key -> (noun, named)`: what a member of the list `key` of a declaration is,
/// and whether it has a name; `None` for another key.
fn member_noun(key: &str) -> Option<(&'static str, bool)> {
    Some(match key {
        "rules" => ("rule", false),
        "ensures" => ("guarantee", false),
        "variants" => ("variant", true),
        "fields" | "required_fields" => ("field", true),
        "columns" => ("column", true),
        "params" => ("parameter", true),
        _ => return None,
    })
}

/// `(path, names) -> (noun, position from 0, named, name)`: the members of a
/// declaration that `path` is in, outermost first, with the names that
/// [`DeclError::names`] holds.
fn places<'a>(
    path: &str,
    names: &'a [String],
) -> Vec<(&'static str, u64, bool, Option<&'a String>)> {
    let tokens: Vec<&str> = path.split('/').skip(1).collect();
    let mut names = names.iter();
    let mut out = Vec::new();
    for pair in tokens.windows(2) {
        let (Some((noun, named)), Ok(at)) = (member_noun(pair[0]), pair[1].parse()) else {
            continue;
        };
        let name = if named { names.next() } else { None };
        out.push((noun, at, named, name.filter(|n| !n.is_empty())));
        // What an expression holds is no place of the declaration.
        if !named {
            break;
        }
    }
    out
}

/// A part of a declaration that holds members.
#[derive(Clone, Copy)]
pub(crate) enum Holder<'a> {
    /// A struct, an enum, or a table.
    Def(&'a TypeDef),
    Variant(&'a VariantKind),
    Trait(&'a TraitDef),
    Method(&'a MethodDef),
    Function(&'a FunctionDef),
    Type(&'a FieldType),
    /// A parameter without a type.
    Untyped,
}

impl<'a> Holder<'a> {
    /// `(key, position from 0) -> (name, member)`: a member of the list `key`,
    /// with the name `None` for a method, which is no place of a problem.
    fn member(self, key: &str, at: usize) -> Option<(Option<&'a str>, Holder<'a>)> {
        let field = |f: &'a FieldDef| (Some(f.name.as_str()), Holder::Type(&f.ty));
        match (self, key) {
            (Holder::Def(TypeDef::Struct(s)), "fields") => s.fields.get(at).map(field),
            (Holder::Def(TypeDef::Enum(e)), "variants") => {
                let v = e.variants.get(at)?;
                Some((Some(v.name.as_str()), Holder::Variant(&v.kind)))
            }
            (Holder::Def(TypeDef::Table(t)), "columns") => {
                t.columns.get(at).map(|c| field(&c.field))
            }
            (Holder::Type(FieldType::Table { columns, .. }), "columns") => {
                columns.get(at).map(|c| field(&c.field))
            }
            (Holder::Variant(VariantKind::Struct { fields, .. }), "fields") => {
                fields.get(at).map(field)
            }
            (Holder::Trait(t), "required_fields") => {
                let f = t.required_fields.get(at)?;
                Some((Some(f.name.as_str()), Holder::Type(&f.ty)))
            }
            (Holder::Trait(t), "methods") => Some((None, Holder::Method(t.methods.get(at)?))),
            (Holder::Method(MethodDef { params, .. }), "params")
            | (Holder::Function(FunctionDef { params, .. }), "params") => {
                let p = params.get(at)?;
                let ty = match p {
                    ParamDef::Full(p) => p.ty.as_ref(),
                    ParamDef::Name(_) => None,
                };
                Some((Some(p.name()), ty.map_or(Holder::Untyped, Holder::Type)))
            }
            _ => None,
        }
    }

    /// The type at `key` of a type that holds one, and of what returns one.
    fn inner(self, key: &str) -> Option<Holder<'a>> {
        match (self, key) {
            (Holder::Type(_), "type") => Some(self),
            (Holder::Type(FieldType::Vec { element: t, .. }), "element")
            | (Holder::Type(FieldType::Option { inner: t }), "inner")
            | (
                Holder::Type(
                    FieldType::BtreeMap { value: t, .. } | FieldType::IndexMap { value: t, .. },
                ),
                "value",
            ) => Some(Holder::Type(t)),
            (
                Holder::Method(MethodDef {
                    return_type: Some(ReturnType::Type(t)),
                    ..
                }),
                "return_type",
            )
            | (
                Holder::Function(FunctionDef {
                    return_type: Some(ReturnType::Type(t)),
                    ..
                }),
                "return_type",
            ) => Some(Holder::Type(t)),
            _ => None,
        }
    }
}

/// `(path, declaration) -> names`: the names of the members of the declaration
/// `holder` that `path` is in, outermost first ([`DeclError::names`]).
pub(crate) fn names_in(path: &str, mut holder: Holder<'_>) -> Vec<String> {
    let mut names = Vec::new();
    let mut tokens = path.split('/').skip(1);
    while let Some(key) = tokens.next() {
        if let Some(inner) = holder.inner(key) {
            holder = inner;
            continue;
        }
        let at = tokens.next().and_then(|t| t.parse().ok());
        let Some((name, member)) = at.and_then(|at| holder.member(key, at)) else {
            break;
        };
        names.extend(name.map(str::to_string));
        holder = member;
    }
    names
}

/// `(message, path, names) -> message`: the message of the problem at `path` of
/// a declaration with its place in R's words ([`problem_line_in`]): a member by
/// its name in `names`, which a message that states the name leaves out, and
/// by its position, counted from 1, otherwise.
fn placed_message(message: &str, path: &str, names: &[String]) -> String {
    let mut out: Vec<String> = Vec::new();
    for (noun, at, named, name) in places(path, names) {
        let at = name.map_or((at + 1).to_string(), |n| format!("`{n}`"));
        let place = format!("{noun} {at}");
        let states = match name {
            Some(_) => message.contains(&at),
            None if named => message.contains('`'),
            // A message that names its rule states the position itself.
            None => {
                let own = [" ", ",", ":"].map(|after| format!("{place}{after}"));
                noun == "rule" && own.iter().any(|p| message.contains(p))
            }
        };
        if !states {
            out.push(place);
        }
    }
    if out.is_empty() {
        message.to_string()
    } else {
        format!("{}: {message}", out.join(", "))
    }
}

/// The problems `errors` of a declaration as rows of a record, for a handler:
/// the code, the path, a JSON Pointer into the declaration, and the message in
/// the syntax `s`, with its place in R's words, and in the neutral syntax.
pub(crate) fn problem_rows(
    errors: &[DeclError],
    s: &dyn crate::problem::Syntax,
) -> Vec<crate::diagnostic::ProblemRow> {
    let message = |e: &DeclError| match s.notation() {
        crate::problem::Notation::R => placed_message(&e.message_in(s), &e.path, &[]),
        _ => e.message_in(s),
    };
    errors
        .iter()
        .map(|e| crate::diagnostic::ProblemRow {
            code: e.code.to_string(),
            path: e.path.clone(),
            rule: None,
            rule_index: None,
            message: message(e),
            neutral_message: e.message_in(&crate::problem::Neutral),
            expected: String::new(),
            place: Vec::new(),
            suggestion: None,
            hint: None,
            diagnosis: None,
            hidden: false,
        })
        .collect()
}

/// `errors -> text`: the problems `errors` of a declaration, one
/// [`problem_line`] each, every message in the syntax `s`
/// ([`DeclError::message_in`]). A host that raises the first problem's code
/// states every problem in its message through it, such as Python's refusal
/// of IR documents.
pub fn problem_lines(errors: &[DeclError], s: &dyn crate::problem::Syntax) -> String {
    errors
        .iter()
        .map(|e| problem_line(&e.message_in(s), e.code, &e.path))
        .collect::<Vec<_>>()
        .join("\n")
}

/// The problems of the rules `rules` as a set, each with the position of its
/// rule and at its place under `path`: an invariant or a condition that nests
/// deeper than [`crate::rules::MAX_EXPRESSION_DEPTH`], which ends the check; two rules of one ID; a
/// rule without an ID that repeats an earlier one; and a blank description. The
/// rules of a declaration and the rules of a table value share it.
pub fn rule_set(rules: &[RuleDef], path: &str) -> Vec<(usize, DeclError)> {
    let mut out = Vec::new();
    let mut report =
        |i: usize, at: String, kind: DeclErrorKind| out.push((i, DeclError::of_kind(at, kind)));
    for (i, r) in rules.iter().enumerate() {
        for (l, name) in [(Some(&r.invariant), "invariant"), (r.when.as_ref(), "when")] {
            if l.is_some_and(|l| !crate::rules::is_within_max_depth(l)) {
                report(i, format!("{path}/{i}/{name}"), K::ExpressionTooDeep);
                return out;
            }
        }
    }
    let mut seen = HashSet::new();
    for (i, r) in rules.iter().enumerate() {
        if let Some(id) = &r.id
            && !seen.insert(id.as_str())
        {
            report(
                i,
                format!("{path}/{i}/id"),
                K::DuplicateRuleId { id: id.to_string() },
            );
        }
    }
    // The same rule declared twice without an ID.
    for (i, r) in rules.iter().enumerate().filter(|(_, r)| r.id.is_none()) {
        if rules[..i]
            .iter()
            .any(|p| p.id.is_none() && p.same_condition(r))
        {
            report(i, format!("{path}/{i}"), K::RuleRepeated);
        }
    }
    for (i, r) in rules.iter().enumerate() {
        if r.description
            .as_deref()
            .is_some_and(|d| d.trim().is_empty())
        {
            report(
                i,
                format!("{path}/{i}/description"),
                K::RuleDescriptionEmpty,
            );
        }
    }
    out
}

/// `field_table_sensitive` or `field_matrix_sensitive` of the field `f` at
/// `path`: a field that is not sensitive, whose value holds a table as a data
/// frame of the host, or a matrix, which keeps no mark of a sensitive column.
fn field_table_problem(f: &FieldDef, path: &str, lookup: &dyn TypeLookup) -> Option<DeclError> {
    if f.sensitive {
        return None;
    }
    let found = f.ty.unmarked_sensitive_column(lookup)?;
    let kind = K::FieldTableSensitive {
        field: f.name.to_string(),
        column: found.column.to_string(),
        of: found.of.map(ToString::to_string),
        matrix: found.matrix,
    };
    Some(DeclError::of_kind(format!("{path}/type"), kind))
}

/// The problems [`field_table_problem`] of the fields of the type `def` at
/// `path`, over the structs of `lookup`: the check of a declaration reads
/// those of its own document alone.
pub(crate) fn field_table_problems(
    def: &TypeDef,
    path: &str,
    lookup: &dyn TypeLookup,
) -> Vec<DeclError> {
    let of = |fields: &[FieldDef], path: String| -> Vec<DeclError> {
        let at = |i: usize| format!("{path}/fields/{i}");
        let found = fields.iter().enumerate();
        found
            .filter_map(|(i, f)| field_table_problem(f, &at(i), lookup))
            .collect()
    };
    match def {
        TypeDef::Struct(s) => of(&s.fields, path.to_string()),
        TypeDef::Enum(e) => (e.variants.iter().enumerate())
            .flat_map(|(j, v)| match &v.kind {
                VariantKind::Struct { fields, .. } => of(fields, format!("{path}/variants/{j}")),
                _ => Vec::new(),
            })
            .collect(),
        TypeDef::Table(_) => Vec::new(),
    }
}

/// Where a list of fields stands, which decides the members a field takes.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum FieldsAt {
    /// The fields of a struct.
    Struct,
    /// The fields of an enum's struct variant.
    Variant,
    /// The columns of a table.
    Column,
}

struct Checker<'a> {
    doc: &'a IrDocument,
    errors: Vec<DeclError>,
    /// The document's types by name, for `check_defaults()`; `None` where
    /// the caller runs it with its own lookup, or not at all.
    defaults: Option<Indexed<'a>>,
    /// The parts of expressions that R's source refuses, each with its path,
    /// where the traversal is that of [`check_r_source`]; `None` for a
    /// declaration's check.
    r_source: Option<Vec<(String, RSourceFound)>>,
}

/// A part of an expression that R's source refuses, which
/// [`check_r_source`] finds.
enum RSourceFound {
    /// A constant that R's source cannot spell: its text in r8's notation and
    /// its cause.
    Constant(String, crate::problem::r::Unspellable),
    /// A part that R's rule text reads back to no rule.
    Unwritable(crate::rules::text::Unwritable),
}

/// A document's types indexed by name: the lookup of `check_defaults()` over
/// a whole document, so that each find takes constant time.
struct Indexed<'a> {
    doc: &'a IrDocument,
    types: std::collections::HashMap<&'a str, usize>,
}

impl<'a> Indexed<'a> {
    fn new(doc: &'a IrDocument) -> Indexed<'a> {
        Indexed {
            doc,
            types: doc
                .types
                .iter()
                .enumerate()
                .map(|(i, t)| (t.name().as_str(), i))
                .collect(),
        }
    }
}

impl crate::rules::TypeLookup for Indexed<'_> {
    fn find(&self, name: &QualifiedName) -> Option<&TypeDef> {
        if name.namespace != self.doc.namespace {
            return None;
        }
        self.types
            .get(name.name.as_str())
            .map(|&i| &self.doc.types[i])
    }

    fn implementor<'v>(
        &self,
        tr: &QualifiedName,
        member: &dyn Fn(&str) -> Option<&'v str>,
    ) -> Result<(QualifiedName, String), crate::rules::ImplementorError> {
        self.doc.implementor(tr, member)
    }

    fn type_member(&self, tr: &QualifiedName) -> &str {
        self.doc.type_member(tr)
    }

    fn impls_of(&self, tr: &QualifiedName) -> Vec<&super::decl::ImplDef> {
        self.doc.impls_of(tr)
    }

    fn trait_of(&self, tr: &QualifiedName) -> Option<&TraitDef> {
        self.doc.trait_of(tr)
    }
}

impl Checker<'_> {
    /// In the traversal of [`check_r_source`], records the first constant of
    /// the expression `e` at `path` that R's source cannot spell, and
    /// otherwise its first part that R's rule text reads back to no rule.
    fn r_source(&mut self, e: &crate::ir::Logic, path: &str) {
        let Some(found) = &mut self.r_source else {
            return;
        };
        if let Some((below, constant, cause)) = crate::problem::r::unspellable(e) {
            let text = crate::rules::text::text_in(constant, &crate::problem::Neutral);
            found.push((
                format!("{path}{below}"),
                RSourceFound::Constant(text, cause),
            ));
        } else if let Err(r) = crate::rules::text::source_in(e, &crate::problem::r::RSyntax) {
            found.push((format!("{path}{}", r.at), RSourceFound::Unwritable(r.cause)));
        }
    }

    fn report(&mut self, path: &str, kind: DeclErrorKind) {
        self.errors.push(DeclError::of_kind(path, kind));
    }

    fn class_name(&mut self, name: &Name, item: Item, path: &str) {
        if is_host_keyword(name.as_str()) {
            self.report(
                path,
                K::NameHostKeyword {
                    item,
                    name: name.to_string(),
                },
            );
        }
    }

    fn unique<'a>(&mut self, names: impl Iterator<Item = (&'a str, String)>, item: Item) {
        let mut seen = HashSet::new();
        for (name, path) in names {
            if !seen.insert(name) {
                self.report(
                    &path,
                    K::Duplicate {
                        item,
                        name: name.to_string(),
                    },
                );
            }
        }
    }

    fn version(&mut self, version: u32, path: &str) {
        if version == 0 {
            self.report(path, K::VersionZero);
        }
    }

    /// Reports a cycle among computed fields, which no order can resolve.
    fn report_computed_cycles(&mut self, fields: &[FieldDef], path: &str) {
        let computed: Vec<(usize, Vec<String>)> = fields
            .iter()
            .enumerate()
            .filter_map(|(i, f)| match &f.resolve {
                Some(Resolve::Computed { expr }) => Some((i, crate::rules::reads(expr))),
                _ => None,
            })
            .collect();
        let names: Vec<&str> = computed
            .iter()
            .map(|(i, _)| fields[*i].name.as_str())
            .collect();
        // Depth-first search for a computed field that reaches itself.
        fn reaches(
            start: &str,
            at: &str,
            deps: &[(usize, Vec<String>)],
            names: &[&str],
            seen: &mut Vec<String>,
        ) -> bool {
            let Some(k) = names.iter().position(|n| *n == at) else {
                return false;
            };
            for d in &deps[k].1 {
                if d == start {
                    return true;
                }
                if !seen.contains(d) {
                    seen.push(d.clone());
                    if reaches(start, d, deps, names, seen) {
                        return true;
                    }
                }
            }
            false
        }
        for (k, (i, _)) in computed.iter().enumerate() {
            if reaches(names[k], names[k], &computed, &names, &mut Vec::new()) {
                self.report(
                    &format!("{path}/{i}/resolve/expr"),
                    K::ComputedCycle {
                        field: names[k].to_string(),
                    },
                );
            }
        }
    }

    /// Checks fields at `at`: the fields of a struct or a struct variant admit
    /// a fill policy.
    fn fields(&mut self, fields: &[FieldDef], path: &str, at: FieldsAt) {
        self.report_computed_cycles(fields, path);
        self.unique(
            fields
                .iter()
                .enumerate()
                .map(|(i, f)| (f.name.as_str(), format!("{path}/{i}/name"))),
            Item::Field,
        );
        for (i, f) in fields.iter().enumerate() {
            let fpath = format!("{path}/{i}");
            if !type_fits(&f.ty, MAX_NESTING) {
                self.too_deep(&format!("{fpath}/type"));
                continue;
            }
            let before = self.errors.len();
            self.field_type(&f.ty, &format!("{fpath}/type"), true);
            // A column of a host's class is refused as a column
            // (`table_column`), whose types leave out `optional()` of it.
            if matches!(at, FieldsAt::Column) && !is_column_type(&f.ty) {
                let found = self.errors.split_off(before);
                self.errors.extend(
                    found.into_iter().filter(|e| {
                        !matches!(e.kind.as_deref(), Some(K::HostOutsideOption { .. }))
                    }),
                );
            }
            self.of_host_class(before, f.name.as_str());
            self.extensions(
                f.extensions.iter().flat_map(|m| m.keys()),
                &format!("{fpath}/extensions"),
            );
            if !matches!(at, FieldsAt::Column) {
                (self.errors).extend(field_table_problem(f, &fpath, self.doc));
            }
            if let Some(d) = &f.default
                && (matches!(at, FieldsAt::Column)
                    || !self.option_default(f.name.as_str(), &f.ty, d, &fpath))
            {
                // A default whose type lies outside this document is checked
                // by the registry.
                for e in crate::validate::validate_field_access(
                    crate::ir::LiteralRef::new(d),
                    &f.ty,
                    self.doc,
                    &mut crate::validate::RuleCache::new(),
                )
                .into_iter()
                .filter(|e| !e.is_unknown_type())
                {
                    let at = format!("{fpath}/default");
                    (self.errors).push(DeclError::default_refused(&at, f.name.as_str(), e));
                }
            }
            if let Some(r) = &f.resolve {
                if !matches!(at, FieldsAt::Struct | FieldsAt::Variant) {
                    self.report(
                        &format!("{fpath}/resolve"),
                        K::ResolvePosition {
                            field: f.name.to_string(),
                            column: false,
                        },
                    );
                } else if !matches!(f.ty, FieldType::Option { .. }) {
                    self.report(
                        &format!("{fpath}/resolve"),
                        K::ResolveOption {
                            field: f.name.to_string(),
                        },
                    );
                } else if let Resolve::Computed { expr } = r {
                    self.r_source(expr, &format!("{fpath}/resolve/expr"));
                    if matches!(&f.ty, FieldType::Option { inner } if matches!(**inner, FieldType::HostClass { .. }))
                    {
                        self.report(
                            &format!("{fpath}/resolve"),
                            K::HostResolve {
                                field: f.name.to_string(),
                            },
                        );
                    } else if !crate::rules::is_within_max_depth(expr) {
                        self.report(&format!("{fpath}/resolve/expr"), K::ExpressionTooDeep);
                    } else if let Err(errors) = check_computed(expr, fields, self.doc, f) {
                        for e in errors {
                            let path = format!("{fpath}/resolve/expr{}", e.path);
                            self.errors.push(DeclError::of_rule(e, path));
                        }
                    }
                }
            }
            if let Some(unit) = &f.unit
                && (unit.trim().is_empty() || unit.trim() != &**unit)
            {
                self.report(
                    &format!("{fpath}/unit"),
                    K::UnitBlank {
                        field: f.name.to_string(),
                    },
                );
            }
        }
    }

    fn extensions<'a>(&mut self, keys: impl Iterator<Item = &'a String>, path: &str) {
        for key in keys {
            let namespaced = key.split_once(':').is_some_and(|(ns, name)| {
                crate::name::Name::new(ns).is_ok()
                    && !name.is_empty()
                    && !name.contains(char::is_whitespace)
            });
            if !namespaced {
                self.report(
                    &format!("{path}/{}", key.replace('~', "~0").replace('/', "~1")),
                    K::ExtensionNamespace {
                        key: key.to_string(),
                    },
                );
            }
        }
    }

    /// Reports a field type or an expression that nests too deep.
    fn too_deep(&mut self, path: &str) {
        self.errors.push(too_deep_error(path));
    }

    /// Checks rules in the scope of `scope`: the rules as a set
    /// ([`rule_set`]), and an invariant and condition that compile against the
    /// scope, which `of` names.
    fn rules(&mut self, rules: &[RuleDef], scope: &[FieldDef], of: Scope<'_>, path: &str) {
        for (i, r) in rules.iter().enumerate() {
            self.r_source(&r.invariant, &format!("{path}/{i}/invariant"));
            if let Some(when) = &r.when {
                self.r_source(when, &format!("{path}/{i}/when"));
            }
        }
        let set = rule_set(rules, path);
        let deep = set.iter().any(|(_, e)| e.code == "too_deep");
        self.errors.extend(set.into_iter().map(|(_, e)| e));
        if deep {
            return;
        }
        for (i, r) in rules.iter().enumerate() {
            let errors = match of {
                Scope::Rows => RowRule::compile(r, &scope, self.doc).err(),
                Scope::Fields | Scope::TypedParameters => {
                    CompiledRule::compile(r, scope, self.doc).err()
                }
                Scope::Guarantee(result) => {
                    self.guarantee(r, scope, result, &format!("{path}/{i}"))
                }
            };
            if let Some(errors) = errors {
                for mut e in errors {
                    if matches!(of, Scope::TypedParameters | Scope::Guarantee(_))
                        && let crate::rules::Fault::Unknown { among, .. } = &mut *e.fault
                        && *among == crate::rules::Among::Fields
                    {
                        *among = crate::rules::Among::TypedParameters;
                    }
                    let at = format!("{path}/{i}{}", e.path);
                    self.errors.push(DeclError::of_rule(e, at));
                }
            }
        }
    }

    /// Checks a field type. `at_field` is `true` where the type is a field's
    /// own type, the one position that admits `option(host_class())`.
    fn field_type(&mut self, ty: &FieldType, path: &str, at_field: bool) {
        match ty {
            FieldType::Integer(c) => {
                if let (Some(lo), Some(hi)) = (c.min, c.max)
                    && lo > hi
                {
                    self.report(path, K::BoundsInverted(Bounds::Integer(lo, hi)));
                }
            }
            FieldType::Position => {}
            FieldType::Double(c) => {
                let sides = [
                    (c.lower, true, ["min", "exclusive_min"]),
                    (c.upper, false, ["max", "exclusive_max"]),
                ];
                for (b, lower, names) in sides {
                    if let Some(b) = b
                        && !super::types::DoubleType::is_bound(b, lower)
                    {
                        let bound = names[usize::from(b.exclusive)];
                        self.report(&format!("{path}/{bound}"), K::BoundNotFinite { bound });
                    }
                }
                let listed = c.values.iter().flatten().enumerate();
                for (index, _) in listed.filter(|(_, x)| !x.is_finite()) {
                    let at = format!("{path}/values/{index}");
                    self.report(&at, K::ValueNotFinite { index });
                }
                if let (Some(lo), Some(hi)) = (c.min(), c.max())
                    && lo > hi
                {
                    self.report(path, K::BoundsInverted(Bounds::Double(lo, hi)));
                }
            }
            FieldType::Character(c) => self.pattern(c.pattern_text(), path),
            // A factor has at least one level, each distinct: a type of no
            // levels admits no cell.
            FieldType::Factor { levels, .. } => {
                if levels.is_empty() {
                    self.report(path, K::FactorNoLevels);
                }
                self.unique(
                    levels
                        .iter()
                        .enumerate()
                        .map(|(i, l)| (&**l, format!("{path}/levels/{i}"))),
                    Item::FactorLevel,
                );
            }
            // A stated zone is a name of the bundled IANA database, spelled
            // as it spells it; an unset zone is the member absent.
            FieldType::Posixct { zone: Some(z), .. } => {
                if !crate::zone::is_known(z) {
                    self.report(
                        &format!("{path}/zone"),
                        K::ZoneUnknown {
                            zone: z.to_string(),
                            nearest: crate::zone::nearest(z).map(|n| n.to_string()),
                        },
                    );
                }
            }
            FieldType::File {
                format,
                secondary_files,
            } => {
                let format = format.as_deref().map(files::check_format);
                if let Some(Err(fault)) = format {
                    self.report(&format!("{path}/format"), K::FileType(fault));
                }
                self.file_list(files::SECONDARY_FILES, secondary_files, path);
            }
            FieldType::Directory { must_contain } => {
                self.file_list(files::MUST_CONTAIN, must_contain, path);
            }
            FieldType::Matrix { element, .. } | FieldType::Array { element, .. } => {
                let ok = element.is_scalar()
                    || matches!(element.as_ref(), FieldType::Option { inner, .. } if inner.is_scalar());
                if is_position(element) || !ok {
                    let ty = element.clone();
                    self.report(&format!("{path}/element"), K::MatrixElement { ty });
                }
            }
            FieldType::Table { columns, rules, .. } => self.columns(columns, rules, path),
            // Reached only outside `option()` at a field's own type: the
            // `Option` arm returns before descending into a host class there.
            FieldType::HostClass { .. } => {
                if !self.host_class_field_type(ty, path) {
                    let ty = super::decl_error::host_class_text(ty);
                    let name = String::new();
                    let nested = !at_field;
                    self.report(path, K::HostOutsideOption { name, ty, nested });
                }
            }
            FieldType::Vec {
                element,
                min_length,
                max_length,
                ..
            } => {
                if let (Some(lo), Some(hi)) = (min_length, max_length)
                    && lo > hi
                {
                    self.report(path, K::BoundsInverted(Bounds::Length(*lo, *hi)));
                }
                self.field_type(element, &format!("{path}/element"), false);
            }
            FieldType::Option { inner } => {
                match inner.as_ref() {
                    FieldType::Option { .. } => self.report(path, K::OptionOption),
                    FieldType::HostClass { .. } if at_field => {
                        self.host_class_field_type(inner, &format!("{path}/inner"));
                        return;
                    }
                    _ => {}
                }
                self.field_type(inner, &format!("{path}/inner"), false);
            }
            FieldType::SparseMatrix { element, .. } => {
                // An option admits a missing stored value; an entry that is not
                // stored is zero.
                let item = match element.as_ref() {
                    FieldType::Option { inner } => inner,
                    item => item,
                };
                if !matches!(item, FieldType::Double(_) | FieldType::Logical) {
                    let ty = element.clone();
                    self.report(&format!("{path}/element"), K::SparseElement { ty });
                }
            }
            FieldType::IndexMap { value, keys } => {
                self.pattern(keys.pattern_text(), &format!("{path}/keys"));
                self.field_type(value, &format!("{path}/value"), false);
            }
            FieldType::BtreeMap { value, keys } => {
                self.pattern(keys.pattern_text(), &format!("{path}/keys"));
                self.field_type(value, &format!("{path}/value"), false);
            }
            FieldType::Logical
            | FieldType::Raw
            | FieldType::Date
            | FieldType::Posixct { zone: None, .. }
            | FieldType::PosixctOpen { .. }
            | FieldType::CivilDatetime
            | FieldType::FactorOpen { .. }
            | FieldType::MatrixOf { .. }
            | FieldType::TableOf { .. }
            | FieldType::SemiStructured
            | FieldType::Named { .. }
            | FieldType::Subtype { .. } => {}
            FieldType::Dyn { r#trait } => {
                // A trait of another document is checked by the registry.
                if let Some(t) = crate::rules::TypeLookup::trait_of(self.doc, r#trait)
                    && t.dispatch_arity() > 1
                {
                    self.report(
                        path,
                        K::DynDispatch {
                            r#trait: r#trait.to_string(),
                            arity: t.dispatch_arity(),
                        },
                    );
                }
            }
        }
    }

    /// The faults of the list `items` of the type of a file or a directory
    /// at `path`, the argument `argument` of its constructor.
    fn file_list(&mut self, argument: &'static str, items: &[Box<str>], path: &str) {
        for (i, fault) in files::list_faults(argument, items) {
            self.report(&format!("{path}/{argument}/{i}"), K::FileType(fault));
        }
    }

    fn pattern(&mut self, pattern: Option<&str>, path: &str) {
        if let Some(p) = pattern
            && crate::validate::compiled_pattern(p).is_none()
            && let Err(e) = regex::Regex::new(p)
        {
            self.report(
                &format!("{path}/pattern"),
                K::PatternInvalid { why: e.to_string() },
            );
        }
    }

    /// The parameters' `columns_of` (`param_columns_of`): the parameter
    /// named is an earlier one, of `dyn(R8::Table)` or of a table type, a
    /// type of another namespace accepted as the registry holds it, or a
    /// dispatched one without a type, as `x` of `map`, which takes a table
    /// among other values; and the parameter is of a string, a vector of
    /// strings, or `option()` of either,
    /// or is a parameter without a type, which takes strings among other
    /// forms: a dispatched one, as `columns` of `r8select()`, whose methods
    /// take strings, and one that the body reads, as `columns` of
    /// `r8unpivot()`.
    fn columns_of(&mut self, params: &[ParamDef], dispatched: &[usize], path: &str) {
        for (i, p) in params.iter().enumerate() {
            let ParamDef::Full(q) = p else { continue };
            let Some(target) = q.columns_of.as_deref() else {
                continue;
            };
            let at = format!("{path}/params/{i}/columns_of");
            let strings = |t: &FieldType| match t {
                FieldType::Character(_) => true,
                FieldType::Vec { element, .. } => matches!(**element, FieldType::Character(_)),
                _ => false,
            };
            let own = match &q.ty {
                Some(FieldType::Option { inner }) => strings(inner),
                Some(t) => strings(t),
                None => true,
            };
            if !own {
                self.report(
                    &at,
                    K::ColumnsOfType {
                        param: q.name.to_string(),
                        target: target.to_string(),
                    },
                );
            }
            let at_target = params[..i].iter().position(|o| o.name() == target);
            let earlier = at_target.map(|j| &params[j]);
            let untyped = at_target.is_some_and(|j| dispatched.contains(&j))
                && earlier.is_some_and(|p| p.ty().is_none());
            let table = earlier.and_then(ParamDef::ty).is_some_and(|t| match t {
                FieldType::Dyn { r#trait } => {
                    r#trait.namespace.as_str() == "R8" && r#trait.name.as_str() == "Table"
                }
                FieldType::Named { name } if name.namespace == self.doc.namespace => self
                    .doc
                    .types
                    .iter()
                    .any(|d| d.name() == &name.name && matches!(d, TypeDef::Table(_))),
                FieldType::Named { .. } => true,
                _ => false,
            });
            if !table && !untyped {
                self.report(
                    &at,
                    K::ColumnsOfTarget {
                        param: q.name.to_string(),
                        target: target.to_string(),
                    },
                );
            }
        }
    }

    /// A parameter's name: a syntactic R name other than `.result`, the name
    /// of the function's value in `ensures`, or `...`.
    fn param_name(&mut self, name: &str, path: &str) {
        if name == super::logic::RESULT {
            self.report(path, K::ParamNameResult);
        } else if name != "..." && !is_syntactic_r_name(name) {
            let name = name.to_string();
            self.report(path, K::ParamName { name });
        }
    }

    /// Checks the method `m` of the trait `of`.
    fn method(&mut self, m: &MethodDef, path: &str) {
        let mut seen = HashSet::new();
        for (i, p) in m.params.iter().enumerate() {
            let ppath = format!("{path}/params/{i}");
            let name = p.name();
            self.param_name(name, &ppath);
            if !seen.insert(name) {
                self.report(
                    &ppath,
                    K::Duplicate {
                        item: Item::Parameter,
                        name: name.to_string(),
                    },
                );
            }
            if let ParamDef::Full(q) = p {
                self.param(q, &ppath, false);
            }
            if name == "verbosity" {
                self.verbosity(p, &ppath);
            }
        }
        self.columns_of(&m.params, &m.dispatch_positions(), path);
        self.positional(&m.params, m.positional, path);
        if let Some(k) = m.positional {
            for i in m.dispatch_positions().into_iter().filter(|&i| i >= k) {
                self.report(
                    &format!("{path}/params/{i}"),
                    K::DispatchKeyword {
                        method: m.name.to_string(),
                        param: m.params[i].name().to_string(),
                        positional: k,
                    },
                );
            }
        }
        let marked: Vec<usize> = (0..m.params.len())
            .filter(|&i| m.params[i].is_dispatch())
            .collect();
        if marked == [0] {
            self.report(
                &format!("{path}/params/0/dispatch"),
                K::DispatchImplicit {
                    method: m.name.to_string(),
                },
            );
        }
        if m.dispatch_positions().is_empty() {
            self.report(
                &format!("{path}/params"),
                K::DispatchNone {
                    method: m.name.to_string(),
                },
            );
        }
        for i in m.dispatch_positions() {
            if m.params[i].ty().is_some_and(|t| !is_nominal(t)) {
                self.report(
                    &format!("{path}/params/{i}/type"),
                    K::DispatchParamType {
                        param: m.params[i].name().to_string(),
                    },
                );
            }
        }
        if m.name.is_replacement() && m.params.last().map(ParamDef::name) != Some("value") {
            self.report(
                &format!("{path}/params"),
                K::ReplacementValue {
                    method: m.name.to_string(),
                },
            );
        }
        // R calls a replacement as `f<-`(x, value = v): it dispatches on its
        // first parameter alone.
        if m.name.is_replacement() && m.dispatch_positions() != [0] {
            self.report(
                &format!("{path}/params"),
                K::DispatchReplacement {
                    method: m.name.to_string(),
                },
            );
        }
        if m.name.is_replacement() && m.return_type.is_some() {
            self.report(
                &format!("{path}/return_type"),
                K::ReturnTypeReplacement {
                    method: m.name.to_string(),
                },
            );
        }
        if let Some(ReturnType::Type(t)) = &m.return_type {
            self.value_type(t, &format!("{path}/return_type"));
        }
        if !m.rules.is_empty() {
            let scope = m.rule_scope();
            self.rules(
                &m.rules,
                &scope,
                Scope::TypedParameters,
                &format!("{path}/rules"),
            );
        }
        // No call of a method checks a guarantee, so a method that states one is
        // refused.
        if !m.ensures.is_empty() {
            self.report(
                &format!("{path}/ensures"),
                K::EnsuresMethod {
                    method: m.name.to_string(),
                },
            );
        }
    }

    /// The place of `...`, last among a signature's parameters
    /// (`dots_last`), and the count of its positional parameters, below the
    /// count of its parameters other than `...` (`positional_count`), so that
    /// at least one parameter matches an argument by its name alone.
    fn positional(&mut self, params: &[ParamDef], positional: Option<usize>, path: &str) {
        let last = params.len().saturating_sub(1);
        for (i, p) in params.iter().enumerate() {
            if p.name() == "..." && i != last {
                self.report(&format!("{path}/params/{i}"), K::DotsLast);
            }
        }
        if let Some(k) = positional {
            let named = params.iter().filter(|p| p.name() != "...").count();
            if k >= named {
                self.report(
                    &format!("{path}/positional"),
                    K::PositionalCount {
                        positional: k,
                        named,
                    },
                );
            }
        }
    }

    /// Names `name`, the field or the parameter whose type was checked, in the
    /// problems from `before` on of a host's class outside `optional()`.
    fn of_host_class(&mut self, before: usize, name: &str) {
        for e in &mut self.errors[before..] {
            if let Some(K::HostOutsideOption { name: n, .. }) = e.kind.as_deref_mut() {
                *n = name.to_string();
            }
        }
    }

    /// The type of a parameter or a return value, which a call holds in the
    /// host: a field type, of which a host class is also admitted outside
    /// `option()`.
    fn value_type(&mut self, t: &FieldType, path: &str) {
        match t {
            FieldType::HostClass { .. } => {
                self.host_class_field_type(t, path);
            }
            FieldType::Option { inner } if matches!(**inner, FieldType::HostClass { .. }) => {
                self.host_class_field_type(inner, &format!("{path}/inner"));
            }
            _ => self.field_type(t, path, true),
        }
    }

    /// Refuses `host_class()` of a class without a package whose objects a
    /// field type of R8 states (`logical`, `numeric`, `matrix`, `factor`,
    /// `Date`, and the others of [`super::dispatch::FIELD_TYPE_CLASSES`]) in
    /// a field, a parameter, and a return type (`host_class_field_type`), with
    /// that field type as the suggestion, so that a declaration document of
    /// any writer is refused; whether it reported.
    fn host_class_field_type(&mut self, t: &FieldType, path: &str) -> bool {
        let FieldType::HostClass {
            host,
            package,
            class,
            ..
        } = t
        else {
            return false;
        };
        let Some(c) = (package.is_empty())
            .then(|| super::dispatch::field_type_class(host, class))
            .flatten()
        else {
            return false;
        };
        self.report(
            path,
            K::HostClassFieldType {
                class: class.to_string(),
                field_type: c.field_type,
            },
        );
        true
    }

    /// A parameter named `verbosity`, which governs R8's messages of its call
    /// (`param_verbosity`): of an integer type that admits whole doubles and
    /// whose smallest value is at least 0, `type_integer(min = 0L,
    /// whole_doubles = TRUE)`, so that a host reads its value as a count
    /// before any message of the call.
    fn verbosity(&mut self, p: &ParamDef, path: &str) {
        let counts = match p.ty() {
            Some(FieldType::Integer(t)) => t.whole_doubles && t.min.is_some_and(|m| m >= 0),
            _ => false,
        };
        if !counts {
            self.report(&format!("{path}/type"), K::ParamVerbosity);
        }
    }

    /// The object form of a parameter: a dispatch mark on a named argument,
    /// a type checked as a field type, and a default that satisfies it.
    /// A workflow's parameter of a file or of a directory has the call that makes the value
    /// as its default ([`super::FileCall`]), and that of a function has none.
    fn param(&mut self, q: &super::decl::Param, path: &str, of_workflow: bool) {
        if !q.dispatch
            && q.ty.is_none()
            && q.default.is_none()
            && q.host_default.is_none()
            && !q.decided_default
            && q.compute.is_none()
            && q.description.is_empty()
            && q.columns_of.is_none()
        {
            self.report(
                path,
                K::ParamForm {
                    param: q.name.to_string(),
                },
            );
        }
        if q.dispatch && q.name == "..." {
            self.report(&format!("{path}/dispatch"), K::DispatchDots);
        }
        if q.name == "..."
            && (q.ty.is_some()
                || q.default.is_some()
                || q.host_default.is_some()
                || q.decided_default)
        {
            self.report(path, K::ParamDots);
        }
        if let Some(t) = &q.ty {
            let before = self.errors.len();
            self.value_type(t, &format!("{path}/type"));
            self.of_host_class(before, &q.name);
        }
        if q.compute.is_some() {
            self.report(
                &format!("{path}/compute"),
                K::ParamCompute {
                    param: q.name.to_string(),
                },
            );
        }
        self.param_defaults(q, path);
        match (&q.ty, &q.default) {
            (None, Some(_)) => self
                .errors
                .push(param_default_error(&format!("{path}/default"), &q.name)),
            (Some(t), Some(d)) if super::FileCall::is_of(t) => {
                let at = format!("{path}/default");
                let fault = match super::FileCall::of(t, d) {
                    _ if !of_workflow => {
                        return (self.errors).extend(DeclError::default_of_type(&at, &q.name, t));
                    }
                    Some(call) => call.fault(t),
                    None => Some(super::CallFault::of_value(super::LiteralRef::new(d))),
                };
                let refused = fault.map(|f| DeclError::default_call(at, &q.name, t, f));
                self.errors.extend(refused);
            }
            (Some(t), Some(d)) => {
                for e in crate::validate::validate_field_access(
                    crate::ir::LiteralRef::new(d),
                    t,
                    self.doc,
                    &mut crate::validate::RuleCache::new(),
                )
                .into_iter()
                .filter(|e| !e.is_unknown_type())
                {
                    let at = format!("{path}/default");
                    (self.errors).push(DeclError::default_refused(&at, &q.name, e));
                }
            }
            _ => {}
        }
    }

    /// The kind of a parameter's default: one of a value (`default`), a
    /// default that the function decides (`decided_default`), with its rule in the
    /// description, at a type that is no option, and, for a parameter
    /// without a type, an expression of a host's language (`host_default`).
    /// An option of a type other than a scalar takes `null` alone.
    fn param_defaults(&mut self, q: &super::decl::Param, path: &str) {
        let kinds: Vec<&'static str> = [
            (q.default.is_some(), "default"),
            (q.host_default.is_some(), "host_default"),
            (q.decided_default, "decided_default"),
        ]
        .into_iter()
        .filter(|(given, _)| *given)
        .map(|(_, k)| k)
        .collect();
        if kinds.len() > 1 {
            self.report(
                path,
                K::ParamDefaults {
                    param: q.name.to_string(),
                    kinds,
                },
            );
        }
        if let (Some(ty), Some(h)) = (&q.ty, &q.host_default) {
            self.report(
                &format!("{path}/host_default"),
                K::ParamHostDefault {
                    param: q.name.to_string(),
                    host: h.host.to_string(),
                    text: h.text.to_string(),
                    ty: Box::new(ty.clone()),
                },
            );
        }
        if q.decided_default {
            match &q.ty {
                None => self.report(
                    &format!("{path}/decided_default"),
                    K::DecidedUntyped {
                        param: q.name.to_string(),
                    },
                ),
                Some(FieldType::Option { inner }) => self.report(
                    &format!("{path}/decided_default"),
                    K::DecidedOption {
                        param: q.name.to_string(),
                        scalar: inner.is_scalar(),
                    },
                ),
                Some(_) => {}
            }
            if q.description.trim().is_empty() {
                self.report(
                    &format!("{path}/description"),
                    K::DecidedDescription {
                        param: q.name.to_string(),
                    },
                );
            }
        }
        if let (Some(ty), Some(d)) = (&q.ty, &q.default) {
            self.option_default(&q.name, ty, d, path);
        }
    }

    /// An option of a type other than a scalar takes no default but `null`, at
    /// a field and at a parameter alike: `null` is a value of the option, which
    /// a document writes for the absent value, and one omitted takes the
    /// default. Gives whether the default is refused.
    fn option_default(
        &mut self,
        name: &str,
        ty: &FieldType,
        default: &crate::ir::Literal,
        path: &str,
    ) -> bool {
        let FieldType::Option { inner } = ty else {
            return false;
        };
        let refused = !inner.is_scalar() && !matches!(default, crate::ir::Literal::Null);
        if refused {
            self.report(
                &format!("{path}/default"),
                K::OptionDefault {
                    name: name.to_string(),
                    inner: inner.clone(),
                },
            );
        }
        refused
    }

    fn table_def(&mut self, t: &TableDef, path: &str) {
        self.class_name(&t.name, Item::Type, &format!("{path}/name"));
        self.version(t.version, &format!("{path}/version"));
        self.extensions(t.extensions.keys(), &format!("{path}/extensions"));
        self.columns(&t.columns, &t.rules, path);
        for (i, c) in t.columns.iter().enumerate() {
            if c.default.is_some() {
                self.report(
                    &format!("{path}/columns/{i}/default"),
                    K::ColumnDefault {
                        column: c.name.to_string(),
                    },
                );
            }
        }
    }

    /// The columns and the row rules of a table declared at `path`.
    fn columns(&mut self, columns: &[ColumnDef], rules: &[RuleDef], path: &str) {
        let fields: Vec<FieldDef> = columns.iter().map(|c| c.field.clone()).collect();
        self.fields(&fields, &format!("{path}/columns"), FieldsAt::Column);
        self.rules(rules, &fields, Scope::Rows, &format!("{path}/rules"));
        for (i, c) in columns.iter().enumerate() {
            if !is_column_type(&c.ty) {
                self.report(
                    &format!("{path}/columns/{i}/type"),
                    K::TableColumn {
                        column: c.name.to_string(),
                        ty: Box::new(c.ty.clone()),
                    },
                );
            }
        }
    }

    fn struct_def(&mut self, s: &StructDef, path: &str) {
        let before = self.errors.len();
        self.class_name(&s.name, Item::Type, &format!("{path}/name"));
        self.version(s.version, &format!("{path}/version"));
        self.fields(&s.fields, &format!("{path}/fields"), FieldsAt::Struct);
        self.extensions(s.extensions.keys(), &format!("{path}/extensions"));
        self.rules(&s.rules, &s.fields, Scope::Fields, &format!("{path}/rules"));
        self.errors.extend(super::lower::check_order(s, path));
        // A parent in another document is checked by the registry.
        if self.errors.len() == before
            && let Some(parent) = &s.extends
            && parent.namespace == self.doc.namespace
        {
            let q = QualifiedName {
                namespace: self.doc.namespace.clone(),
                name: s.name.clone(),
            };
            let found = super::lower::check_extends(s, &q, path, self.doc, false);
            self.errors.extend(found);
        }
        if self.errors.len() == before
            && let Some(lookup) = &self.defaults
        {
            let q = QualifiedName {
                namespace: self.doc.namespace.clone(),
                name: s.name.clone(),
            };
            let found = super::lower::check_defaults(s, &q, path, lookup);
            self.errors.extend(found);
        }
    }

    /// Checks a newtype variant: the enum wraps each struct at most once, and
    /// a struct declared in the same document is a struct with no field named
    /// as the enum's tag member. A struct in another document is checked when
    /// the registry holds both.
    fn newtype<'a>(
        &mut self,
        doc: &IrDocument,
        of: &'a QualifiedName,
        tag: &Name,
        path: &str,
        wrapped: &mut HashSet<&'a QualifiedName>,
    ) {
        if !wrapped.insert(of) {
            self.report(path, K::DuplicateNewtype { of: of.to_string() });
        }
        if of.namespace != doc.namespace {
            return;
        }
        match doc.types.iter().find(|t| t.name() == &of.name) {
            Some(TypeDef::Struct(s)) => {
                if s.fields.iter().any(|f| &f.name == tag) {
                    self.report(
                        path,
                        K::NewtypeFieldIsTag {
                            of: of.to_string(),
                            tag: tag.to_string(),
                        },
                    );
                }
            }
            Some(TypeDef::Enum(_)) => self.report(
                path,
                K::NewtypeNotStruct {
                    of: of.to_string(),
                    table: false,
                },
            ),
            Some(TypeDef::Table(_)) => self.report(
                path,
                K::NewtypeNotStruct {
                    of: of.to_string(),
                    table: true,
                },
            ),
            None => self.report(
                path,
                K::NewtypeUnknown {
                    of: of.to_string(),
                    namespace: doc.namespace.to_string(),
                },
            ),
        }
    }

    /// A function: its name, which no type, trait, or generic of the namespace
    /// holds; its parameters, of which none dispatches; its return type, which
    /// is a field type; its rules, over its typed parameters; and, for
    /// `typed: strict`, a type for every parameter.
    fn function_def(&mut self, index: usize) {
        let doc = self.doc;
        let f = &doc.functions[index];
        let path = format!("/functions/{index}");
        let held = doc.functions[..index].iter().any(|o| o.name == f.name)
            || doc.workflows.iter().any(|w| w.name == f.name);
        self.callable_name(&f.name, held, &path);
        self.signature(f, false, &path);
    }

    /// A workflow: its name, which no function, type, trait, or generic of the
    /// namespace holds, and its parameters, its return type, and its rules, as
    /// those of a strictly typed function. The steps are the registry's to
    /// check ([`check_workflow`]).
    fn workflow_def(&mut self, index: usize) {
        let doc = self.doc;
        let w = &doc.workflows[index];
        let path = format!("/workflows/{index}");
        let held = doc.workflows[..index].iter().any(|o| o.name == w.name)
            || doc.functions.iter().any(|f| f.name == w.name);
        self.callable_name(&w.name, held, &path);
        self.signature(&w.signature(), true, &path);
    }

    /// Reports the name of the function or the workflow at `path` that another
    /// declaration of the namespace holds: another function or workflow, as
    /// `held` states, a type, a trait, or a generic.
    fn callable_name(&mut self, name: &Name, held: bool, path: &str) {
        let doc = self.doc;
        let name = name.as_str();
        let generic = doc
            .traits
            .iter()
            .find(|t| t.methods.iter().any(|m| m.name.host_identifier() == name));
        if held
            || doc.types.iter().any(|t| t.name().as_str() == name)
            || doc.traits.iter().any(|t| t.name.as_str() == name)
            || generic.is_some()
        {
            self.report(
                &format!("{path}/name"),
                K::DuplicateFunction {
                    name: name.to_string(),
                    namespace: doc.namespace.to_string(),
                },
            );
        }
    }

    /// The parameters, the return type, the rules, and the guarantees of the
    /// function `f` at `path`, that of a workflow where `of_workflow`.
    fn signature(&mut self, f: &FunctionDef, of_workflow: bool, path: &str) {
        let name = f.name.as_str();
        self.version(f.version, &format!("{path}/version"));
        let mut seen = HashSet::new();
        for (i, p) in f.params.iter().enumerate() {
            let ppath = format!("{path}/params/{i}");
            let pname = p.name();
            self.param_name(pname, &ppath);
            if !seen.insert(pname) {
                self.report(
                    &ppath,
                    K::Duplicate {
                        item: Item::Parameter,
                        name: pname.to_string(),
                    },
                );
            }
            if p.is_dispatch() {
                self.report(
                    &format!("{ppath}/dispatch"),
                    K::FunctionDispatch {
                        function: name.to_string(),
                    },
                );
            }
            if let ParamDef::Full(q) = p {
                self.param(q, &ppath, of_workflow);
            }
            if pname == "verbosity" {
                self.verbosity(p, &ppath);
            }
            if of_workflow {
                self.errors.extend(super::build::untyped_param(p, &ppath));
            } else if f.typed == super::decl::Typed::Strict && (pname == "..." || p.ty().is_none())
            {
                self.report(
                    &ppath,
                    K::UntypedParam {
                        function: name.to_string(),
                        param: (pname != "...").then(|| pname.to_string()),
                    },
                );
            }
        }
        self.columns_of(&f.params, &[], path);
        self.positional(&f.params, f.positional, path);
        match &f.return_type {
            Some(ReturnType::SelfType(_)) => self.report(
                &format!("{path}/return_type"),
                K::ReturnTypeSelf {
                    function: name.to_string(),
                },
            ),
            Some(ReturnType::Type(t)) => self.value_type(t, &format!("{path}/return_type")),
            None => {}
        }
        if let Some(on) = &f.on {
            self.report(
                &format!("{path}/on"),
                K::FunctionOn {
                    function: name.to_string(),
                    on: on.to_string(),
                },
            );
        }
        if !f.rules.is_empty() {
            let scope = f.rule_scope();
            self.rules(
                &f.rules,
                &scope,
                Scope::TypedParameters,
                &format!("{path}/rules"),
            );
        }
        // A return type of `Self` has its own refusal, `ReturnTypeSelf`.
        let result = match &f.return_type {
            Some(ReturnType::SelfType(_)) => return,
            Some(ReturnType::Type(t)) => Some(&**t),
            None => None,
        };
        self.ensures(&f.ensures, &f.rule_scope(), result, name, path);
    }

    /// Checks the guarantees `ensures` of the function `name` at
    /// `path`, whose typed parameters are `scope` and whose value is of the type
    /// `result`, which it states where it has guarantees: a set of rules of its
    /// own, whose IDs may repeat those of `rules`.
    fn ensures(
        &mut self,
        ensures: &[RuleDef],
        scope: &[FieldDef],
        result: Option<&FieldType>,
        name: &str,
        path: &str,
    ) {
        if ensures.is_empty() {
            return;
        }
        let path = format!("{path}/ensures");
        match result {
            Some(t) => self.rules(ensures, scope, Scope::Guarantee(t), &path),
            None => self.report(
                &path,
                K::EnsuresReturnType {
                    of: name.to_string(),
                },
            ),
        }
    }

    /// The problems of the guarantee `r` at `path` beside those of its
    /// expressions, which are returned: an invariant that does not read
    /// `.result`, and a value of an argument that a call does not keep from its
    /// entry ([`crate::rules::KeptPart`]).
    fn guarantee(
        &mut self,
        r: &RuleDef,
        scope: &[FieldDef],
        result: &FieldType,
        path: &str,
    ) -> Option<Vec<crate::rules::RuleError>> {
        let id = || r.id.as_ref().map(ToString::to_string);
        let read = crate::rules::reads(&r.invariant);
        if !read.iter().any(|f| f == super::logic::RESULT) {
            self.report(&format!("{path}/invariant"), K::EnsuresResult { id: id() });
        }
        let kept = match kept_parts(r, scope, result, self.doc) {
            Ok(kept) => kept,
            Err(errors) => return Some(errors),
        };
        for part in kept {
            let Some(why) = part.not_kept(self.doc) else {
                continue;
            };
            let at = format!("{path}{}", part.path);
            let kind = match why {
                NotKept::Undeclared => K::EnsuresUndeclared {
                    id: id(),
                    param: crate::rules::reads(&part.expr).swap_remove(0),
                    part: Box::new(part.expr),
                },
                NotKept::Whole | NotKept::WholeOfFields => K::EnsuresArgument {
                    id: id(),
                    part: Box::new(part.expr),
                    ty: Box::new(part.ty),
                    fields: why == NotKept::WholeOfFields,
                },
            };
            self.report(&at, kind);
        }
        None
    }

    fn trait_def(&mut self, t: &TraitDef, path: &str) {
        self.class_name(&t.name, Item::Trait, &format!("{path}/name"));
        self.unique(
            t.methods
                .iter()
                .enumerate()
                .map(|(i, m)| (m.name.as_str(), format!("{path}/methods/{i}/name"))),
            Item::Method,
        );
        for (i, m) in t.methods.iter().enumerate() {
            let id = m.name.host_identifier();
            if let Some(other) = t.methods[..i]
                .iter()
                .find(|o| o.name != m.name && o.name.host_identifier() == id)
            {
                self.report(
                    &format!("{path}/methods/{i}/name"),
                    K::DuplicateMethodId {
                        first: other.name.to_string(),
                        second: m.name.to_string(),
                        id: id.to_string(),
                    },
                );
            }
        }
        let arity = t.dispatch_arity();
        for (i, m) in t.methods.iter().enumerate() {
            let n = m.dispatch_positions().len();
            if n != 0 && n != arity {
                self.report(
                    &format!("{path}/methods/{i}/params"),
                    K::DispatchArity {
                        method: m.name.to_string(),
                        arity: n,
                        first: t.methods[0].name.to_string(),
                        first_arity: arity,
                    },
                );
            }
        }
        if arity > 1 && t.tag.is_some() {
            self.report(
                &format!("{path}/tag"),
                K::DispatchTag {
                    r#trait: t.name.to_string(),
                    arity,
                },
            );
        }
        for (i, m) in t.methods.iter().enumerate() {
            self.method(m, &format!("{path}/methods/{i}"));
        }
        self.unique(
            t.required_fields
                .iter()
                .enumerate()
                .map(|(i, f)| (f.name.as_str(), format!("{path}/required_fields/{i}/name"))),
            Item::Field,
        );
        for (i, f) in t.required_fields.iter().enumerate() {
            let before = self.errors.len();
            self.field_type(&f.ty, &format!("{path}/required_fields/{i}/type"), true);
            self.of_host_class(before, f.name.as_str());
        }
        if let Some(tag) = &t.tag
            && let Some(i) = t.required_fields.iter().position(|f| &f.name == tag)
        {
            self.report(
                &format!("{path}/required_fields/{i}/name"),
                K::RequiredFieldIsTag {
                    tag: tag.to_string(),
                },
            );
        }
        if t.generic {
            self.generic_def(t, path);
        }
    }

    /// Checks the trait of a generic: exactly one method, named as the trait,
    /// or, for a replacement generic `f<-`, named `f<-` under the trait
    /// `with_f`, the method's host identifier; and no tag, required fields,
    /// or supertraits.
    fn generic_def(&mut self, t: &TraitDef, path: &str) {
        let fits = t.methods.len() == 1 && {
            let m = &t.methods[0].name;
            if m.is_replacement() {
                m.host_identifier() == t.name.as_str()
            } else {
                m.as_str() == t.name.as_str()
            }
        };
        if !fits {
            self.report(
                &format!("{path}/methods"),
                K::GenericMethods {
                    name: t.name.to_string(),
                },
            );
        }
        for (member, present) in [
            ("tag", t.tag.is_some()),
            ("required_fields", !t.required_fields.is_empty()),
            ("supertraits", !t.supertraits.is_empty()),
        ] {
            if present {
                self.report(
                    &format!("{path}/{member}"),
                    K::GenericMember {
                        name: t.name.to_string(),
                        member: member.to_string(),
                    },
                );
            }
        }
    }

    /// Reports every method whose name a method of another trait, a function,
    /// or a workflow in the document holds: a package namespace has one
    /// generic per name, and no function of that name.
    fn method_names(&mut self, traits: &[TraitDef]) {
        for i in 0..traits.len() {
            self.trait_method_names(i);
        }
    }
}

/// The variant name that names the enum's conversion, `Enum@from`, as `Type@from`
/// does for a struct. No variant takes it.
pub const RESERVED_VARIANT: &str = "from";

/// The name by which Python writes the type of an enum's values, `Kernel.Value`. No
/// variant takes it.
pub const VALUE_VARIANT: &str = "Value";

/// `true` for a type that names the types of its values, which a
/// dispatched parameter declares: an R8 type, `subtype()`, `dyn()`, or
/// `host_class()`.
pub fn is_nominal(t: &FieldType) -> bool {
    matches!(
        t,
        FieldType::Named { .. }
            | FieldType::Subtype { .. }
            | FieldType::Dyn { .. }
            | FieldType::HostClass { .. }
    )
}

/// The type that a column, a matrix, and an array refuse, and where positions
/// are held, after "must not have the type" or "must not have elements of the
/// type".
pub(crate) const POSITION_COLUMN: &str =
    "`type_position()`; hold positions in a struct field of `type_vec(type_position())`";

/// `true` for `type_position()` and `option()` of it.
pub(super) fn is_position(ty: &FieldType) -> bool {
    match ty {
        FieldType::Option { inner } => matches!(**inner, FieldType::Position),
        t => matches!(t, FieldType::Position),
    }
}

/// `true` for the types a table column holds: a scalar base type other than
/// a position, an option of one, or a factor (`type_factor()` of stated levels
/// or `type_factor_open()`), whose member `missing` admits a missing cell; a
/// position names an element of another sequence, and a table column holds
/// none. A column of `type_factor_open()` holds, in each value, the levels of
/// that value's vector, and a bind combines them. An option of a factor type,
/// `optional()`, is an absent factor, which no column holds.
pub fn is_column_type(ty: &FieldType) -> bool {
    let atomic = |t: &FieldType| t.is_scalar() && !matches!(t, FieldType::Position);
    match ty {
        FieldType::Option { inner } => atomic(inner),
        t => atomic(t) || t.is_factor(),
    }
}

/// The problems of a column type that a table's metadata stores
/// ([`crate::metadata::TableMetadata`]): a type of [`is_column_type`] that
/// passes the checks of a field's type, such as a factor's levels, at least
/// one and each distinct, and a zone's name; each path relative to the type.
pub fn check_column_type(ty: &FieldType) -> Vec<DeclError> {
    if is_position(ty) {
        return vec![DeclError::of_kind(
            String::new(),
            K::ColumnType { position: true },
        )];
    }
    if !is_column_type(ty) {
        return vec![DeclError::of_kind(
            String::new(),
            K::ColumnType { position: false },
        )];
    }
    checked_alone(|c| c.field_type(ty, "", false))
}

/// `(columns, rules) -> problems`: the problems of the rules of a table type without a name,
/// which a declaration of a table with these columns and rules has too, such as a rule that
/// reads a whole column (`rule_aggregate`); each path begins at `/rules`. A host checks the
/// type as it is made, since no declaration does.
pub fn check_table_rules(columns: &[ColumnDef], rules: &[RuleDef]) -> Vec<DeclError> {
    let fields: Vec<FieldDef> = columns.iter().map(|c| c.field.clone()).collect();
    checked_alone(|c| c.rules(rules, &fields, Scope::Rows, "/rules"))
}

/// The problems that `check` finds, in the scope of a document without declarations.
fn checked_alone(check: impl FnOnce(&mut Checker<'_>)) -> Vec<DeclError> {
    let doc = IrDocument {
        ir_version: super::document::IR_VERSION,
        namespace: Name::new("R8").expect("R8 is a name"),
        types: Vec::new(),
        traits: Vec::new(),
        impls: Vec::new(),
        functions: Vec::new(),
        workflows: Vec::new(),
    };
    let mut c = Checker {
        doc: &doc,
        errors: Vec::new(),
        defaults: None,
        r_source: None,
    };
    check(&mut c);
    c.errors
}

impl Checker<'_> {
    /// The uniqueness of the document's names: a type or trait that shares
    /// its name with an earlier type or trait, or a type and a trait of one
    /// name, each reported at its own path, so the check of either
    /// declaration reports the conflict.
    fn names(&mut self) {
        let doc = self.doc;
        for i in 0..doc.types.len() {
            self.type_name(i);
        }
        for i in 0..doc.traits.len() {
            self.trait_name(i);
        }
    }

    /// The name of the type at `index`: unique among the types before it,
    /// and among the traits.
    fn type_name(&mut self, index: usize) {
        let doc = self.doc;
        let name = doc.types[index].name().as_str();
        if doc.types[..index].iter().any(|t| t.name().as_str() == name)
            || doc.traits.iter().any(|t| t.name.as_str() == name)
            || doc.functions.iter().any(|f| f.name.as_str() == name)
            || doc.workflows.iter().any(|w| w.name.as_str() == name)
        {
            self.report(
                &format!("/types/{index}/name"),
                K::DuplicateType {
                    name: name.to_string(),
                    generic: None,
                },
            );
        }
    }

    /// The name of the trait at `index`: unique among the traits before it,
    /// and among the types.
    fn trait_name(&mut self, index: usize) {
        let doc = self.doc;
        let name = doc.traits[index].name.as_str();
        if doc.traits[..index].iter().any(|t| t.name.as_str() == name)
            || doc.types.iter().any(|t| t.name().as_str() == name)
            || doc.functions.iter().any(|f| f.name.as_str() == name)
            || doc.workflows.iter().any(|w| w.name.as_str() == name)
        {
            // The trait of a replacement generic is named by its method's
            // host identifier, which the message names.
            let setter = doc
                .traits
                .iter()
                .filter(|t| t.name.as_str() == name && t.generic)
                .filter_map(|t| t.methods.first())
                .find(|m| m.name.is_replacement());
            self.report(
                &format!("/traits/{index}/name"),
                K::DuplicateType {
                    name: name.to_string(),
                    generic: setter.map(|m| m.name.to_string()),
                },
            );
        }
    }

    /// The methods of the trait at `index` that another trait of the
    /// document also declares.
    fn trait_method_names(&mut self, index: usize) {
        let traits = &self.doc.traits;
        let t = &traits[index];
        for (j, m) in t.methods.iter().enumerate() {
            let id = m.name.host_identifier();
            // A trait of the identifier's name has the refusal of its own name
            // (`trait_name()`).
            let functions = self.doc.functions.iter().map(|f| &f.name);
            let mut callables = functions.chain(self.doc.workflows.iter().map(|w| &w.name));
            if t.name.as_str() != id && callables.any(|n| n.as_str() == id) {
                self.report(
                    &format!("/traits/{index}/methods/{j}/name"),
                    K::DuplicateFunction {
                        name: id.clone(),
                        namespace: self.doc.namespace.to_string(),
                    },
                );
            }
            if let Some((other, om)) = traits
                .iter()
                .enumerate()
                .filter(|(k, _)| *k != index)
                .find_map(|(_, o)| {
                    o.methods
                        .iter()
                        .find(|om| om.name.host_identifier() == id)
                        .map(|om| (o, om))
                })
            {
                // A generic is named by its method, which differs from its
                // trait's name for a replacement generic.
                let owner = |x: &TraitDef| {
                    if x.generic {
                        let shown = x
                            .methods
                            .first()
                            .map_or(x.name.as_str(), |m| m.name.as_str());
                        Owner::Generic(shown.to_string())
                    } else {
                        Owner::Trait(x.name.to_string())
                    }
                };
                self.report(
                    &format!("/traits/{index}/methods/{j}/name"),
                    K::DuplicateGeneric {
                        method: m.name.to_string(),
                        owner: owner(t),
                        other: owner(other),
                        shared: (om.name != m.name).then(|| (om.name.to_string(), id.to_string())),
                    },
                );
            }
        }
    }

    /// The checks of one type at `path`: its own declaration, with the
    /// document as the lookup of the types it names.
    fn type_def(&mut self, t: &TypeDef, path: &str) {
        let c = self;
        let doc = c.doc;
        match t {
            TypeDef::Struct(s) => c.struct_def(s, path),
            TypeDef::Table(t) => c.table_def(t, path),
            TypeDef::Enum(e) => {
                c.class_name(&e.name, Item::Type, &format!("{path}/name"));
                c.version(e.version, &format!("{path}/version"));
                c.unique(
                    e.variants
                        .iter()
                        .enumerate()
                        .map(|(j, v)| (v.name.as_str(), format!("{path}/variants/{j}/name"))),
                    Item::Variant,
                );
                if e.variants.is_empty() {
                    c.report(
                        &format!("{path}/variants"),
                        K::EnumEmpty {
                            name: e.name.to_string(),
                        },
                    );
                }
                let mut wrapped = HashSet::new();
                for (j, v) in e.variants.iter().enumerate() {
                    let vpath = format!("{path}/variants/{j}");
                    if [RESERVED_VARIANT, VALUE_VARIANT].contains(&v.name.as_str()) {
                        c.report(
                            &format!("{vpath}/name"),
                            K::NameReserved {
                                r#enum: e.name.to_string(),
                                variant: v.name.to_string(),
                            },
                        );
                    } else {
                        c.class_name(&v.name, Item::Variant, &format!("{vpath}/name"));
                    }
                    if let VariantKind::Newtype { of } = &v.kind {
                        c.newtype(doc, of, &e.tag, &format!("{vpath}/of"), &mut wrapped);
                    }
                    if let VariantKind::Struct { fields, rules } = &v.kind {
                        c.fields(fields, &format!("{vpath}/fields"), FieldsAt::Variant);
                        c.rules(rules, fields, Scope::Fields, &format!("{vpath}/rules"));
                        if let Some(k) = fields.iter().position(|f| f.name == e.tag) {
                            c.report(
                                &format!("{vpath}/fields/{k}/name"),
                                K::VariantFieldIsTag {
                                    tag: e.tag.to_string(),
                                    variant: v.name.to_string(),
                                },
                            );
                        }
                    }
                }
            }
        }
    }
}

/// `too_deep` at `path`: a field type that nests deeper than
/// [`MAX_NESTING`] levels.
pub(crate) fn too_deep_error(path: &str) -> DeclError {
    DeclError::of_kind(path, K::TooDeep)
}

/// `(type, path) -> refusal`: `too_deep_error()` at `path` for a type that nests
/// deeper than [`MAX_NESTING`] levels, whose copy, comparison, and drop recurse. A
/// host that builds types in steps checks each one.
pub fn check_nesting(ty: &FieldType, path: &str) -> Result<(), DeclError> {
    match type_fits(ty, MAX_NESTING) {
        true => Ok(()),
        false => Err(too_deep_error(path)),
    }
}

/// `param_default` at `path`: the default of the parameter `name`, which
/// has no type; a default is a value of its parameter's type.
pub(crate) fn param_default_error(path: &str, name: &str) -> DeclError {
    DeclError::of_kind(
        path,
        K::ParamDefault {
            param: name.to_string(),
        },
    )
}

/// `(path, key, error) -> DeclError`: `extension_value_invalid` for the value at
/// `path` of the extension `key`, which is no value of
/// `type_semi_structured()`, at the place of the problem `error` within it, such
/// as a document's number without a literal or a host's value of a class.
pub(crate) fn extension_value_invalid_error(
    path: &str,
    key: &str,
    error: crate::validate::ValueError,
) -> DeclError {
    DeclError::of_kind(
        format!("{path}{}", error.path),
        K::ExtensionValueInvalid {
            key: key.to_string(),
            error: Box::new(error),
        },
    )
}

/// `(path, param, error) -> DeclError`: `workflow_constant` for the constant at
/// `path` that a step of a workflow gives for the parameter `param`, which has
/// no value of its type, at the place of the problem `error` within it.
pub(crate) fn workflow_constant_error(
    path: &str,
    param: &str,
    error: crate::validate::ValueError,
) -> DeclError {
    DeclError::of_kind(
        format!("{path}{}", error.path),
        K::WorkflowConstant {
            param: param.to_string(),
            error: Box::new(error),
        },
    )
}

/// Whether a field type nests at most `levels` deep.
pub(crate) fn type_fits(ft: &FieldType, levels: u32) -> bool {
    let Some(inner) = levels.checked_sub(1) else {
        return false;
    };
    match ft {
        FieldType::Option { inner: t } => type_fits(t, inner),
        FieldType::Vec { element, .. }
        | FieldType::Matrix { element, .. }
        | FieldType::Array { element, .. }
        | FieldType::SparseMatrix { element, .. } => type_fits(element, inner),
        FieldType::BtreeMap { value, .. } | FieldType::IndexMap { value, .. } => {
            type_fits(value, inner)
        }
        FieldType::Table { columns, .. } => columns.iter().all(|c| type_fits(&c.field.ty, inner)),
        _ => true,
    }
}

/// The problems of the type at `index` of `doc`: those that
/// [`check_document`] reports at `/types/{index}` and below, from the
/// type's own checks and the uniqueness of its name, in time proportional
/// to the type and to the number of types and traits in the document. A
/// registry checks a type's declaration with it as the declaration enters a
/// namespace.
pub fn check_type(doc: &IrDocument, index: usize) -> Vec<DeclError> {
    let Some(t) = doc.types.get(index) else {
        return Vec::new();
    };
    let mut c = Checker {
        doc,
        errors: Vec::new(),
        defaults: None,
        r_source: None,
    };
    c.type_name(index);
    let path = format!("/types/{index}");
    c.type_def(t, &path);
    let q = QualifiedName {
        namespace: doc.namespace.clone(),
        name: t.name().clone(),
    };
    c.errors
        .extend(super::lower::check_default_cycles(&q, &path, doc));
    let prefix = format!("{path}/");
    c.errors
        .retain(|e| e.path == path || e.path.starts_with(&prefix));
    c.errors
}

/// The problems of the function at `index` of `doc`: those that
/// [`check_document`] reports at `/functions/{index}` and below.
pub fn check_function(doc: &IrDocument, index: usize) -> Vec<DeclError> {
    if index >= doc.functions.len() {
        return Vec::new();
    }
    let mut c = Checker {
        doc,
        errors: Vec::new(),
        defaults: None,
        r_source: None,
    };
    c.function_def(index);
    c.errors
}

/// The problems of the workflow at `index` of `doc`, against the declarations
/// of `lookup`, which holds `doc`: those that [`check_document`] reports at
/// `/workflows/{index}` and below, or else those of its rules over the constant
/// defaults, or else those of its steps. One function checks a workflow for
/// every caller, so that a workflow that a document or a record holds passes
/// the checks of one that a host declares.
pub fn check_workflow(
    doc: &IrDocument,
    index: usize,
    lookup: &dyn crate::rules::TypeLookup,
) -> Vec<DeclError> {
    let Some(w) = doc.workflows.get(index) else {
        return Vec::new();
    };
    let mut c = Checker {
        doc,
        errors: Vec::new(),
        defaults: None,
        r_source: None,
    };
    c.workflow_def(index);
    let mut found = c.errors;
    let path = format!("/workflows/{index}");
    if found.is_empty() {
        found = crate::call::check_param_defaults(&w.params, &w.rules, &path, lookup);
    }
    if found.is_empty() {
        found = super::build::check_steps(w, doc, lookup, &path);
    }
    found
}

/// The problems of the type `t` at `path` as a value of a call, with `doc` as
/// the document that declares the types of its namespace.
pub(crate) fn value_type_problems(doc: &IrDocument, t: &FieldType, path: &str) -> Vec<DeclError> {
    let mut c = Checker {
        doc,
        errors: Vec::new(),
        defaults: None,
        r_source: None,
    };
    c.value_type(t, path);
    c.errors
}

/// A refusal of R's source of a declaration ([`check_r_source`]).
#[derive(Debug, Clone, PartialEq)]
#[non_exhaustive]
pub enum RSourceRefusal {
    /// A constant that R's source cannot spell (`rule_constant_unspellable`).
    Constant(crate::diagnostic::messages::r_package::RuleConstantUnspellable),
    /// A part that R's rule text reads back to no rule (`rule_not_writable`).
    Unwritable(crate::diagnostic::messages::r_package::RuleNotWritable),
}

impl RSourceRefusal {
    /// `refusal -> message`: the typed message of the refusal.
    pub fn message(&self) -> &dyn crate::diagnostic::messages::Message {
        match self {
            RSourceRefusal::Constant(m) => m,
            RSourceRefusal::Unwritable(m) => m,
        }
    }
}

/// `document -> refusals`: the refusal of each expression of the rules and
/// the computed expressions of `doc`'s types that R's source refuses, at its
/// first refused part: `rule_constant_unspellable` for a constant that R's
/// source cannot spell (an array that holds an array or `null`, and a string
/// that holds U+0000), and `rule_not_writable` for a part that R's rule text
/// reads back to no rule ([`crate::rules::text::source_in`]). The traversal
/// is the declaration's check's, and its problems are left out.
/// `r8document_rust()` raises the first before it writes R's source; the
/// declaration reads from its record.
pub fn check_r_source(doc: &IrDocument) -> Vec<RSourceRefusal> {
    use crate::diagnostic::messages::r_package::{RuleConstantUnspellable, RuleNotWritable};
    let mut out = Vec::new();
    for (i, t) in doc.types.iter().enumerate() {
        let mut c = Checker {
            doc,
            errors: Vec::new(),
            defaults: None,
            r_source: Some(Vec::new()),
        };
        let path = format!("/types/{i}");
        c.type_def(t, &path);
        let q = format!("{}::{}", doc.namespace, t.name());
        for (at, found) in c.r_source.into_iter().flatten() {
            let at = at.strip_prefix(&path).unwrap_or(&at).to_string();
            out.push(match found {
                RSourceFound::Constant(constant, cause) => {
                    RSourceRefusal::Constant(RuleConstantUnspellable {
                        q: q.clone(),
                        at,
                        constant,
                        cause: cause.noun().to_string(),
                    })
                }
                RSourceFound::Unwritable(cause) => RSourceRefusal::Unwritable(RuleNotWritable {
                    q: Some(q.clone()),
                    at,
                    part: cause.noun(&crate::problem::r::RSyntax),
                }),
            });
        }
    }
    out
}

/// Checks one IR document and returns every problem found, in document
/// order; an empty vector means the document passes. `check_defaults()` runs
/// for each struct, with the document as its lookup.
pub fn check_document(doc: &IrDocument) -> Vec<DeclError> {
    check_whole(doc, true)
}

/// The checks of [`check_document`] without `check_defaults()`, for a
/// document whose declarations were registered from records, which were
/// checked whole when they were written.
pub fn check_document_records(doc: &IrDocument) -> Vec<DeclError> {
    check_whole(doc, false)
}

fn check_whole(doc: &IrDocument, defaults: bool) -> Vec<DeclError> {
    let mut c = Checker {
        doc,
        errors: Vec::new(),
        defaults: defaults.then(|| Indexed::new(doc)),
        r_source: None,
    };
    c.names();
    for (i, t) in doc.types.iter().enumerate() {
        c.type_def(t, &format!("/types/{i}"));
    }
    if defaults {
        for (i, t) in doc.types.iter().enumerate() {
            let q = QualifiedName {
                namespace: doc.namespace.clone(),
                name: t.name().clone(),
            };
            let path = format!("/types/{i}");
            c.errors
                .extend(super::lower::check_default_cycles(&q, &path, doc));
        }
    }
    for (i, t) in doc.traits.iter().enumerate() {
        c.trait_def(t, &format!("/traits/{i}"));
    }
    c.method_names(&doc.traits);
    for i in 0..doc.functions.len() {
        c.function_def(i);
    }
    for i in 0..doc.workflows.len() {
        c.workflow_def(i);
    }
    // The rules over constant defaults of each function and trait method
    // that passes its other checks.
    if let Some(lookup) = &c.defaults {
        let mut found = Vec::new();
        for (i, f) in doc.functions.iter().enumerate() {
            let path = format!("/functions/{i}");
            if !has_errors_at(&c.errors, &path) {
                found.extend(crate::call::check_param_defaults(
                    &f.params, &f.rules, &path, lookup,
                ));
            }
        }
        for (i, w) in doc.workflows.iter().enumerate() {
            let path = format!("/workflows/{i}");
            if !has_errors_at(&c.errors, &path) {
                found.extend(crate::call::check_param_defaults(
                    &w.params, &w.rules, &path, lookup,
                ));
            }
        }
        for (i, t) in doc.traits.iter().enumerate() {
            found.extend(trait_defaults(
                t,
                &format!("/traits/{i}"),
                &c.errors,
                lookup,
            ));
        }
        c.errors.extend(found);
    }
    // The tag values of the traits the document declares.
    for t in &doc.traits {
        let q = QualifiedName {
            namespace: doc.namespace.clone(),
            name: t.name.clone(),
        };
        let path_of = |imp: &super::decl::ImplDef| {
            doc.impls
                .iter()
                .position(|i| i == imp)
                .map_or_else(String::new, |i| format!("/impls/{i}"))
        };
        c.errors.extend(super::tags::check_tags(doc, &q, &path_of));
        let impls: Vec<&super::decl::ImplDef> =
            doc.impls.iter().filter(|i| i.r#trait == q).collect();
        let arity = t.dispatch_arity();
        for a in super::dispatch::ambiguities(doc, &impls, arity, &|_, _| true) {
            c.errors.push(ambiguity_error(&impls, &a, &path_of));
        }
    }
    for (i, imp) in doc.impls.iter().enumerate() {
        c.errors.extend(super::dispatch::check_impl(
            doc,
            &doc.namespace,
            imp,
            &format!("/impls/{i}"),
        ));
    }
    c.errors
}

/// Whether `errors` holds a problem at `path` or below it.
fn has_errors_at(errors: &[DeclError], path: &str) -> bool {
    let prefix = format!("{path}/");
    errors
        .iter()
        .any(|e| e.path == path || e.path.starts_with(&prefix))
}

/// The problems of the rules over constant defaults of the methods of `t`,
/// declared at `path` (`call::check_param_defaults()`), where `errors`
/// holds no problem of the trait. A method of an impl takes its trait's
/// defaults (`method_default`), so the trait's check covers each impl.
pub fn trait_defaults(
    t: &TraitDef,
    path: &str,
    errors: &[DeclError],
    lookup: &dyn crate::rules::TypeLookup,
) -> Vec<DeclError> {
    if has_errors_at(errors, path) {
        return Vec::new();
    }
    t.methods
        .iter()
        .enumerate()
        .flat_map(|(j, m)| {
            crate::call::check_param_defaults(
                &m.params,
                &m.rules,
                &format!("{path}/methods/{j}"),
                lookup,
            )
        })
        .collect()
}

/// The problem of an ambiguous pair of impls, at the path of the first.
pub fn ambiguity_error(
    impls: &[&super::decl::ImplDef],
    a: &super::dispatch::Ambiguity,
    path_of: &dyn Fn(&super::decl::ImplDef) -> String,
) -> DeclError {
    let (x, y) = (impls[a.first], impls[a.second]);
    let Some(meet) = &a.meet else {
        return super::dispatch::conflict_error(x, y, &path_of(x));
    };
    let arity = meet.len();
    let positions = |i| {
        super::dispatch::positions(i, arity)
            .into_iter()
            .cloned()
            .collect()
    };
    DeclError::of_kind(
        path_of(x),
        K::DispatchAmbiguous {
            r#trait: x.r#trait.to_string(),
            first: positions(x),
            second: positions(y),
            meet: meet.clone(),
        },
    )
}

/// The problems of the trait at `index` of `doc`: those that
/// [`check_document`] reports at `/traits/{index}` and below, from the
/// trait's own checks, the uniqueness of its name, and the uniqueness of
/// its methods' names among the document's traits, in time proportional to
/// the trait and to the number of types and trait methods in the document.
pub fn check_trait(doc: &IrDocument, index: usize) -> Vec<DeclError> {
    let Some(t) = doc.traits.get(index) else {
        return Vec::new();
    };
    let mut c = Checker {
        doc,
        errors: Vec::new(),
        defaults: None,
        r_source: None,
    };
    let path = format!("/traits/{index}");
    c.trait_name(index);
    c.trait_def(t, &path);
    c.trait_method_names(index);
    let prefix = format!("{path}/");
    c.errors
        .retain(|e| e.path == path || e.path.starts_with(&prefix));
    c.errors
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Each problem is one line: its message, then its code and its path in
    /// brackets, the path left out where empty; the lines follow the
    /// problems' order.
    #[test]
    fn a_line_in_rs_syntax_counts_places_from_1() {
        use crate::problem::r::RSyntax;
        let line = |m: &str, path: &str| problem_line_in(m, "code", path, &RSyntax);
        assert_eq!(
            line("`m` is no field", "/rules/0"),
            "rule 1: `m` is no field [code]"
        );
        assert_eq!(
            line("the defaults violate rule 1 at n = 0", "/methods/0/rules/0"),
            "the defaults violate rule 1 at n = 0 [code]"
        );
    }

    /// A problem states the members that hold it by the names that it holds,
    /// outermost first, and leaves out one that its sentence names.
    #[test]
    fn a_problem_in_rs_syntax_names_the_members_that_hold_it() {
        use crate::problem::r::RSyntax;
        let at = |m: &str, path: &str, names: &[&str]| {
            let names: Vec<String> = names.iter().map(|n| n.to_string()).collect();
            placed_message(m, path, &names)
        };
        let path = "/variants/0/fields/1/type";
        assert_eq!(at("`m`", path, &["A", "x"]), "variant `A`, field `x`: `m`");
        assert_eq!(at("no `x`", path, &["A", "x"]), "variant `A`: no `x`");
        assert_eq!(at("no", path, &["A"]), "variant `A`, field 2: no");
        assert_eq!(at("no", path, &["", "x"]), "variant 1, field `x`: no");
        let placed = at("no", "/variants/0/rules/1", &["A"]);
        assert_eq!(placed, "variant `A`, rule 2: no");
        // The line of a message that states its places adds none.
        let line = problem_line_in(&placed, "code", "/variants/0/rules/1", &RSyntax);
        assert_eq!(line, "variant `A`, rule 2: no [code]");
    }

    /// The names of a path are those of the typed declaration, through the
    /// types that hold a type, and end where the path leaves its members.
    #[test]
    fn the_names_of_a_path_are_those_of_its_members() {
        use crate::ir::{EnumDef, VariantDef};
        let name = |n: &str| Name::new(n).unwrap();
        let cell = FieldDef::new(name("c"), FieldType::Logical);
        let table = FieldType::Table {
            columns: Box::new([ColumnDef {
                field: cell,
                unique: false,
                required: true,
            }]),
            open: false,
            rules: Box::new([]),
        };
        let ty = FieldType::Option {
            inner: Box::new(table),
        };
        let def = TypeDef::Enum(EnumDef {
            name: name("E"),
            description: String::new(),
            tag: name("type"),
            version: 1,
            variants: vec![VariantDef {
                name: name("A"),
                description: String::new(),
                kind: VariantKind::Struct {
                    fields: vec![FieldDef::new(name("x"), ty)],
                    rules: Vec::new(),
                },
            }],
            extensions: Default::default(),
        });
        let at = |path| names_in(path, Holder::Def(&def));
        assert_eq!(at("/variants/0/fields/0/type"), ["A", "x"]);
        let cell = "/variants/0/fields/0/type/inner/columns/0/type";
        assert_eq!(at(cell), ["A", "x", "c"]);
        assert_eq!(at("/variants/0/rules/1"), ["A"]);
        assert!(at("/variants/4").is_empty() && at("/tag").is_empty());
    }

    #[test]
    fn each_problem_is_one_line_of_its_message_code_and_path() {
        let errors = [
            DeclError::of_kind(
                "/fields/1/name",
                K::Duplicate {
                    item: Item::Field,
                    name: "x".to_string(),
                },
            ),
            DeclError::not_read("at line 1"),
        ];
        let s = &crate::problem::Neutral;
        assert_eq!(
            problem_lines(&errors, s),
            "duplicate field `x` [duplicate_field at /fields/1/name]\n\
             the declaration does not read: at line 1 [declaration_not_read]"
        );
        assert_eq!(errors[0].to_string(), problem_lines(&errors[..1], s));
    }

    /// A fill policy on a column of a table, which only a table built through
    /// the Rust API carries, is `resolve_position` at the column's `resolve`.
    #[test]
    fn a_fill_policy_on_a_column_is_refused() {
        let text = r#"{"$ir": 1, "namespace": "ns", "types": [{"kind": "table",
            "name": "T", "version": 1, "columns": [{"name": "a",
            "type": {"kind": "option", "inner": {"kind": "logical"}}}]}]}"#;
        let mut doc = IrDocument::from_json(text, &crate::rules::NoLookup).expect("a document");
        let TypeDef::Table(t) = &mut doc.types[0] else {
            panic!("a table");
        };
        std::sync::Arc::make_mut(t).columns[0].field.resolve = Some(Resolve::Context);
        let errors = check_document(&doc);
        let got: Vec<(&str, &str)> = errors.iter().map(|e| (e.code, e.path.as_str())).collect();
        assert_eq!(got, [("resolve_position", "/types/0/columns/0/resolve")]);
    }

    /// `check_r_source()` refuses an expression that R's rule text reads back
    /// to no rule (`rule_not_writable`) at its first such part, in a struct's
    /// rule and a computed expression, and the message names the type and
    /// the place; without a type, it names the rule's expression alone.
    #[test]
    fn a_rule_that_r_reads_back_to_no_rule_is_refused() {
        use crate::diagnostic::Diagnostic;
        use crate::diagnostic::messages::r_package::RuleNotWritable;
        use crate::problem::r::RSyntax;
        let text = r#"{"$ir": 1, "namespace": "ns", "types": [
            {"kind": "struct", "name": "S", "version": 1, "fields": [
                {"name": "a", "type": {"kind": "double"}},
                {"name": "b", "type": {"kind": "option", "inner": {"kind": "logical"}},
                 "resolve": {"policy": "computed",
                   "expr": {"!": [{"<": [{"val": ["a"]}, 1, 2]}]}}}],
             "rules": [
                {"invariant": {"<": [{"val": ["a"]}, 10]}},
                {"invariant": {"abs": [{"na_rm": [{"val": ["a"]}]}]}}]}]}"#;
        let doc = IrDocument::from_json(text, &crate::rules::NoLookup).expect("a document");
        let got: Vec<RuleNotWritable> = check_r_source(&doc)
            .into_iter()
            .map(|r| match r {
                RSourceRefusal::Unwritable(m) => m,
                RSourceRefusal::Constant(m) => panic!("{m:?}"),
            })
            .collect();
        let row = |at: &str, part: &str| RuleNotWritable {
            q: Some("ns::S".to_string()),
            at: at.to_string(),
            part: part.to_string(),
        };
        assert_eq!(
            got,
            [
                row("/fields/1/resolve/expr/!/0", "`<` of 3 operands"),
                row(
                    "/rules/1/invariant/abs/0",
                    "`na_rm` other than the sole operand of an aggregate"
                ),
            ]
        );
        let d = Diagnostic::message(&got[0], &RSyntax);
        assert_eq!(
            (d.code.as_str(), d.headline.as_str()),
            (
                "rule_not_writable",
                "R code cannot write the expression of `ns::S` at `/fields/1/resolve/expr/!/0`, which holds `<` of 3 operands; R8 reads the declaration from its record."
            )
        );
        let alone = RuleNotWritable {
            q: None,
            ..got[0].clone()
        };
        assert_eq!(
            Diagnostic::message(&alone, &RSyntax).headline,
            "R code cannot write a rule's expression that holds `<` of 3 operands."
        );
    }

    /// `check_r_source()` refuses each constant that R's source cannot spell,
    /// in a computed expression, a struct's rule and its condition, a table's
    /// rule, and a variant's rule, at its place below its type, and accepts the constants
    /// beside them that R spells; the declaration's check accepts them all.
    #[test]
    fn the_constants_that_r_cannot_spell_are_refused_at_their_places() {
        let text = r#"{"$ir": 1, "namespace": "ns", "types": [
            {"kind": "struct", "name": "S", "version": 1, "fields": [
                {"name": "a", "type": {"kind": "character"}},
                {"name": "c", "type": {"kind": "vec", "element": {"kind": "character"}}},
                {"name": "b", "type": {"kind": "option", "inner": {"kind": "character"}},
                 "resolve": {"policy": "computed",
                   "expr": {"cat": [{"val": ["a"]}, "-", "x\u0000"]}}}],
             "rules": [
                {"invariant": {"in": [{"val": ["a"]}, ["x", "y"]]}},
                {"invariant": {"in": [{"val": ["c"]}, [["x"], ["y"]]]},
                 "when": {"in": [{"val": ["a"]}, ["x", null]]}}]},
            {"kind": "table", "name": "T", "version": 1,
             "columns": [{"name": "a", "type": {"kind": "integer"}}],
             "rules": [
                {"invariant": {"in": [{"val": ["a"]}, [{"$integer": 1}, null]]}},
                {"invariant": {"in": [{"val": ["a"]}, [{"$integer": 1}, {"$integer": 2}]]}}]},
            {"kind": "enum", "name": "E", "version": 1, "variants": [
                {"name": "V", "kind": "struct",
                 "fields": [{"name": "a", "type": {"kind": "character"}}],
                 "rules": [
                    {"invariant": {"===": [{"val": ["a"]}, "a"]}},
                    {"invariant": {"!==": [{"val": ["a"]}, "a\u0000b"]}}]}]}]}"#;
        let doc = IrDocument::from_json(text, &crate::rules::NoLookup).expect("a document");
        assert_eq!(check_document(&doc), []);
        let got: Vec<[String; 4]> = check_r_source(&doc)
            .into_iter()
            .map(|r| match r {
                RSourceRefusal::Constant(m) => [m.q, m.at, m.constant, m.cause],
                RSourceRefusal::Unwritable(m) => {
                    [m.q.unwrap_or_default(), m.at, m.part, String::new()]
                }
            })
            .collect();
        let row = |q: &str, at: &str, constant: &str, cause: &str| {
            [q, at, constant, cause].map(str::to_string)
        };
        assert_eq!(
            got,
            [
                row(
                    "ns::S",
                    "/fields/2/resolve/expr/cat/2",
                    r#""x\0""#,
                    "a string that holds U+0000"
                ),
                row(
                    "ns::S",
                    "/rules/1/invariant/in/1",
                    r#"[["x"], ["y"]]"#,
                    "an array that holds an array"
                ),
                row(
                    "ns::S",
                    "/rules/1/when/in/1",
                    r#"["x", missing]"#,
                    "an array that holds `missing`"
                ),
                row(
                    "ns::T",
                    "/rules/0/invariant/in/1",
                    "[1, missing]",
                    "an array that holds `missing`"
                ),
                row(
                    "ns::E",
                    "/variants/0/rules/1/invariant/!==/1",
                    r#""a\0b""#,
                    "a string that holds U+0000"
                ),
            ]
        );
    }
}

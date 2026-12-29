//! Static types of rule expressions, derived from field types.

use crate::ir::{FieldDef, FieldType, TypeDef, VariantKind};
use crate::name::QualifiedName;

/// Finds the declaration of a named type. A type that the lookup does not
/// hold compiles as [`Ty::Any`], and its checks wait for the registry.
pub trait TypeLookup {
    /// The declaration of the named type, if the lookup holds it.
    fn find(&self, name: &QualifiedName) -> Option<&TypeDef>;

    /// The concrete type of a `dyn(tr)` value, and the member of the value
    /// that names it, which `member` reads by its name: the member
    /// [`TypeLookup::type_member`] names. A written tag value `v` names, in
    /// the trait's namespace, or `ns::v` in the namespace `ns`, the type whose
    /// impl of `tr` gives `v` as its `tag_value`, or else the type named `v`
    /// there whose impl gives none or which inherits an impl through
    /// `extends`; `"$type"` holds a qualified name. The lookup reads this
    /// one member of the value, through `member`, and no other part of it.
    fn implementor<'v>(
        &self,
        tr: &QualifiedName,
        member: &dyn Fn(&str) -> Option<&'v str>,
    ) -> Result<(QualifiedName, String), ImplementorError> {
        implementor_of(self, tr, member)
    }

    /// The member that names a `dyn(tr)` value's type: the tag member of the
    /// trait that [`TypeLookup::trait_of`] gives, or `"$type"`, borrowed from
    /// the trait's declaration.
    fn type_member(&self, tr: &QualifiedName) -> &str {
        self.trait_of(tr)
            .and_then(|t| t.tag.as_ref())
            .map_or("$type", |n| n.as_str())
    }

    /// The impls of the trait `tr` that the lookup holds.
    fn impls_of(&self, _tr: &QualifiedName) -> Vec<&crate::ir::ImplDef> {
        Vec::new()
    }

    /// The declaration of the trait `tr`, if the lookup holds it.
    fn trait_of(&self, _tr: &QualifiedName) -> Option<&crate::ir::TraitDef> {
        None
    }

    /// The declaration of the function `f`, if the lookup holds it.
    fn function_of(&self, _f: &QualifiedName) -> Option<&crate::ir::FunctionDef> {
        None
    }

    /// The documents that the lookup holds, those that a search reads first
    /// before the others: what a search by another key than a declaration's
    /// name reads, such as that of the function whose name is nearest. Empty
    /// for a lookup that lists nothing.
    fn held_documents(&self) -> Vec<&crate::ir::IrDocument> {
        Vec::new()
    }

    /// The structs that descend from `ty` through `extends`, as far as the
    /// lookup holds them, every parent before its children.
    fn descendants_of(&self, _ty: &QualifiedName) -> Vec<QualifiedName> {
        Vec::new()
    }

    /// The impl of the trait `tr` for the type `ty` itself, with no other
    /// position: an impl of one dispatched position and no type parameter.
    fn impl_for(&self, tr: &QualifiedName, ty: &QualifiedName) -> Option<&crate::ir::ImplDef> {
        self.impls_of(tr).into_iter().find(|i| {
            i.type_args.is_empty()
                && matches!(&i.target, crate::ir::TypeRef::Named { name } if name == ty)
        })
    }

    /// The type whose impl of the trait `tr` applies to the type `ty`: `ty`,
    /// its nearest ancestor through `extends` with an impl, or, for a table
    /// type, `R8::Raven`, the open table of no declared column that every
    /// table is, in the order of the chain that dispatch follows; `None` when
    /// none has one.
    fn implements(&self, tr: &QualifiedName, ty: &QualifiedName) -> Option<QualifiedName> {
        if self.impl_for(tr, ty).is_some() {
            return Some(ty.clone());
        }
        if let Some(a) = self
            .ancestors(ty)
            .into_iter()
            .find(|a| self.impl_for(tr, a).is_some())
        {
            return Some(a);
        }
        let raven = QualifiedName::parse(crate::ir::dispatch::RAVEN).ok()?;
        (*ty != raven
            && matches!(self.find(ty), Some(TypeDef::Table(_)))
            && self.impl_for(tr, &raven).is_some())
        .then_some(raven)
    }

    /// The written tag value of the type `ty` for the trait `tr`, when the
    /// trait has a tag member: the `tag_value` of `ty`'s own impl, or else
    /// `ty`'s name, bare when `ty` is in the trait's namespace and prefixed
    /// with its namespace otherwise.
    fn tag_value(&self, tr: &QualifiedName, ty: &QualifiedName) -> Option<String> {
        if self.type_member(tr) == "$type" {
            return None;
        }
        let own = self.impl_for(tr, ty).and_then(|i| i.tag_value.clone());
        let value = own.unwrap_or_else(|| ty.name.to_string());
        Some(if ty.namespace == tr.namespace {
            value
        } else {
            format!("{}::{value}", ty.namespace)
        })
    }

    /// Whether the struct `ty` is stale: its inherited fields or rules
    /// disagree with its parent's, or its parent is stale.
    fn is_stale(&self, _ty: &QualifiedName) -> bool {
        false
    }

    /// The type `name` compiled once for the declarations the lookup holds
    /// ([`crate::compiled::Snapshot`]); `None` where the lookup keeps no
    /// compiled types, and a validation compiles what it reads.
    fn compiled(&self, _name: &QualifiedName) -> Option<&crate::compiled::CompiledType> {
        None
    }

    /// Whether the type `ty` is a subtype of the struct `base`: `base`, or a
    /// struct that extends a subtype of it, as far as the lookup holds the
    /// chain.
    fn is_subtype(&self, ty: &QualifiedName, base: &QualifiedName) -> bool {
        let mut cur = ty;
        // A chain longer than the lookup's types is a cycle.
        for _ in 0..MAX_DEPTH {
            if cur == base {
                return true;
            }
            match self.find(cur) {
                Some(TypeDef::Struct(s)) => match &s.extends {
                    Some(p) => cur = p,
                    None => return false,
                },
                _ => return false,
            }
        }
        false
    }

    /// The ancestors of the type `ty` through `extends`, the parent first,
    /// as far as the lookup holds the chain; a chain that returns to a type
    /// already listed ends before it.
    fn ancestors(&self, ty: &QualifiedName) -> Vec<QualifiedName> {
        let mut out: Vec<QualifiedName> = Vec::new();
        let mut cur = ty;
        while let Some(TypeDef::Struct(s)) = self.find(cur) {
            let Some(p) = &s.extends else { break };
            if p == ty || out.contains(p) {
                break;
            }
            out.push(p.clone());
            cur = p;
        }
        out
    }
}

/// The longest `extends` chain that [`TypeLookup::is_subtype`] follows.
const MAX_DEPTH: usize = 1024;

/// The most tag values that [`ImplementorError::TagUnknown`] lists.
const TAGS_LISTED: usize = 10;

/// Why a `dyn()` value names no implementor of its trait
/// ([`TypeLookup::implementor`]), and why a value names no type in `"$type"`.
#[derive(Debug, Clone, PartialEq, Eq)]
#[non_exhaustive]
pub enum ImplementorError {
    /// The value has no member `"$type"`.
    TypeMissing,
    /// The member `"$type"` holds no qualified name.
    TypeInvalid(crate::name::NameError),
    /// The value has no tag member `tag` of the trait `r#trait`.
    TagMissing {
        /// The trait.
        r#trait: QualifiedName,
        /// The trait's tag member.
        tag: String,
    },
    /// No implementor of the trait `r#trait` has the tag value `written`;
    /// `known` holds the tag values of the registered implementors.
    TagUnknown {
        /// The trait.
        r#trait: QualifiedName,
        /// The tag value as the value writes it.
        written: String,
        /// The written tag values of the registered implementors.
        known: Vec<String>,
    },
}

/// The text of the error, one sentence without its final period, which a
/// problem writes after its subject. It names the members of the document,
/// `$type` and the trait's tag, and no host's function, so that it reads the
/// same in every syntax.
impl std::fmt::Display for ImplementorError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            ImplementorError::TypeMissing => {
                f.write_str("a value of an implementor of a trait must name its type in `$type`")
            }
            ImplementorError::TypeInvalid(e) => write!(f, "{e}"),
            ImplementorError::TagMissing { r#trait, tag } => {
                write!(
                    f,
                    "a value of an implementor of `{trait}` must name its type in `{tag}`"
                )
            }
            ImplementorError::TagUnknown {
                r#trait,
                written,
                known,
            } => {
                if known.is_empty() {
                    return write!(
                        f,
                        "the tag of a value of `{trait}` is `{written}`, and no type that implements `{trait}` is registered"
                    );
                }
                write!(
                    f,
                    "the tag of a value of `{trait}` must be {}, not `{written}`",
                    tag_list(known)
                )
            }
        }
    }
}

/// `` `GLMNET` or `Cart` ``: the first [`TAGS_LISTED`] of the tag values `known`,
/// and the number of the others.
fn tag_list(known: &[String]) -> String {
    let quoted = known.iter().take(TAGS_LISTED).map(|v| format!("`{v}`"));
    let mut listed: Vec<String> = quoted.collect();
    if known.len() > TAGS_LISTED {
        listed.push(crate::problem::others(known.len() - TAGS_LISTED));
    }
    crate::problem::or_list(&listed)
}

impl ImplementorError {
    /// `(self, subject) -> sentence`: the problem of the member `subject`, a path
    /// as a host writes it, without a final period: `` `algorithm` must name
    /// `GLMNET` or `Cart`, not `Forest` ``.
    pub(crate) fn sentence_of(&self, subject: &str) -> String {
        match self {
            ImplementorError::TagUnknown { written, known, .. } if !known.is_empty() => {
                format!("{subject} must name {}, not `{written}`", tag_list(known))
            }
            _ => format!("{subject}: {self}"),
        }
    }
}

/// The type that a value names in its member `"$type"`, which `member`
/// reads, and the member's name.
pub(crate) fn dollar_type<'v>(
    member: &dyn Fn(&str) -> Option<&'v str>,
) -> Result<(QualifiedName, String), ImplementorError> {
    let s = member("$type").ok_or(ImplementorError::TypeMissing)?;
    QualifiedName::parse(s)
        .map(|q| (q, "$type".to_string()))
        .map_err(ImplementorError::TypeInvalid)
}

impl TypeLookup for crate::ir::IrDocument {
    fn find(&self, name: &QualifiedName) -> Option<&TypeDef> {
        if name.namespace != self.namespace {
            return None;
        }
        self.types.iter().find(|t| t.name() == &name.name)
    }

    fn impls_of(&self, tr: &QualifiedName) -> Vec<&crate::ir::ImplDef> {
        self.impls.iter().filter(|i| &i.r#trait == tr).collect()
    }

    fn trait_of(&self, tr: &QualifiedName) -> Option<&crate::ir::TraitDef> {
        (tr.namespace == self.namespace)
            .then(|| self.traits.iter().find(|t| t.name == tr.name))
            .flatten()
    }

    /// The document's structs that descend from `ty`.
    fn descendants_of(&self, ty: &QualifiedName) -> Vec<QualifiedName> {
        let mut out: Vec<QualifiedName> = Vec::new();
        let mut frontier = vec![ty.clone()];
        while let Some(p) = frontier.pop() {
            for t in &self.types {
                if let TypeDef::Struct(s) = t
                    && s.extends.as_ref() == Some(&p)
                {
                    let q = QualifiedName {
                        namespace: self.namespace.clone(),
                        name: s.name.clone(),
                    };
                    if &q != ty && !out.contains(&q) {
                        out.push(q.clone());
                        frontier.push(q);
                    }
                }
            }
        }
        out
    }
}

/// The implementor of the trait `tr` that a `dyn()` value names, as
/// [`TypeLookup::implementor`] states: through the trait's tag member when
/// the lookup holds the trait with one, and otherwise through `"$type"`.
fn implementor_of<'v, L: TypeLookup + ?Sized>(
    lookup: &L,
    tr: &QualifiedName,
    member: &dyn Fn(&str) -> Option<&'v str>,
) -> Result<(QualifiedName, String), ImplementorError> {
    let tag = lookup.type_member(tr);
    if tag == "$type" {
        return dollar_type(member);
    }
    let written = member(tag).ok_or_else(|| ImplementorError::TagMissing {
        r#trait: tr.clone(),
        tag: tag.to_string(),
    })?;
    implementor_of_tag(lookup, tr, written)
        .map(|q| (q, tag.to_string()))
        .ok_or_else(|| ImplementorError::TagUnknown {
            r#trait: tr.clone(),
            written: written.to_string(),
            known: tag_values(lookup, tr),
        })
}

/// The written tag values of the registered implementors of `tr`.
fn tag_values<L: TypeLookup + ?Sized>(lookup: &L, tr: &QualifiedName) -> Vec<String> {
    let mut out = Vec::new();
    for t in implementors(lookup, tr) {
        if let Some(v) = lookup.tag_value(tr, &t)
            && !out.contains(&v)
        {
            out.push(v);
        }
    }
    out
}

/// The implementors of `tr` that the lookup holds: the targets of its
/// impls, each followed by the descendants that inherit its impl.
pub fn implementors<L: TypeLookup + ?Sized>(lookup: &L, tr: &QualifiedName) -> Vec<QualifiedName> {
    let mut out: Vec<QualifiedName> = Vec::new();
    for imp in lookup.impls_of(tr) {
        let crate::ir::TypeRef::Named { name } = &imp.target else {
            continue;
        };
        for t in std::iter::once(name.clone()).chain(
            lookup
                .descendants_of(name)
                .into_iter()
                .filter(|d| lookup.implements(tr, d).as_ref() == Some(name)),
        ) {
            if !out.contains(&t) {
                out.push(t);
            }
        }
    }
    out
}

/// The implementor of `tr` whose written tag value is `written`.
fn implementor_of_tag<L: TypeLookup + ?Sized>(
    lookup: &L,
    tr: &QualifiedName,
    written: &str,
) -> Option<QualifiedName> {
    let (ns, v) = match written.split_once("::") {
        Some((ns, v)) => (ns, v),
        None => (tr.namespace.as_str(), written),
    };
    // A prefix names another namespace than the trait's.
    if written.contains("::") && ns == tr.namespace.as_str() {
        return None;
    }
    for imp in lookup.impls_of(tr) {
        if let crate::ir::TypeRef::Named { name } = &imp.target
            && name.namespace.as_str() == ns
            && imp.tag_value.as_deref() == Some(v)
        {
            return Some(name.clone());
        }
    }
    let candidate = QualifiedName::parse(&format!("{ns}::{v}")).ok()?;
    lookup.find(&candidate)?;
    lookup.implements(tr, &candidate)?;
    match lookup
        .impl_for(tr, &candidate)
        .and_then(|i| i.tag_value.as_deref())
    {
        Some(own) if own != v => None,
        _ => Some(candidate),
    }
}

/// The static type of an expression.
#[derive(Debug, Clone, PartialEq)]
pub enum Ty {
    /// A logical.
    Bool,
    /// A number, with its declared unit, if any. `None` is exempt from the
    /// unit check.
    Number {
        /// The declared unit.
        unit: Option<String>,
        /// The number is an integer: an integer field or literal, or a
        /// result of integers that rounding leaves exact. A double field or
        /// literal, and a quotient, are not.
        exact: bool,
        /// The number is of R's integer kind, by R's arithmetic: an integer
        /// field or literal, a count, and a sum, difference, product,
        /// remainder, absolute value, smallest, largest, or choice of
        /// integers. A double operand, a quotient, a power, and a rounding
        /// give a double. `int` implies `exact`.
        int: bool,
    },
    /// A position, held from 0 (`type_position()`), which a rule compares
    /// with a position alone and bounds with `in_bounds()`.
    Position,
    /// A string.
    String,
    /// A date.
    Date,
    /// A date-time.
    Posixct,
    /// A civil date-time.
    Civil,
    /// A factor; `levels` holds the declared levels.
    Factor {
        /// The declared levels.
        levels: Option<Box<[Box<str>]>>,
    },
    /// An array of the element type (`vec()`, and `levels()` and `dim()`
    /// results).
    Array(Box<Ty>),
    /// A table's columns, in declaration order.
    Table {
        /// The declared columns.
        columns: Box<[FieldDef]>,
        /// Other columns are admitted.
        open: bool,
    },
    /// A matrix, array, or sparse matrix of the element type.
    Matrix(Box<Ty>),
    /// A map; `ordered` for `index_map()`, whose JSON is an array of
    /// `{"name", "value"}` pairs.
    Map {
        /// The value type.
        value: Box<Ty>,
        /// An `index_map()`.
        ordered: bool,
    },
    /// A named struct or enum.
    Named(QualifiedName),
    /// A value of `type_semi_structured()`.
    SemiStructured,
    /// A file, whose presence alone a rule reads.
    File,
    /// A directory, whose presence alone a rule reads.
    Directory,
    /// A host-only R value, which rules cannot read.
    HostOnly,
    /// A value that implements the trait (`dyn()`): a struct, an enum, or a
    /// table, whose type the value states.
    Dyn(QualifiedName),
    /// A value of the struct or of a type that extends it (`subtype()`), whose
    /// type the value states.
    Subtype(QualifiedName),
    /// A raw vector, which a rule compares as a whole and whose bytes
    /// `length()` counts.
    Raw,
    /// The types of a table's columns (`column_types()`), which a rule compares
    /// by `==` alone.
    ColumnTypes,
    /// Unknown until run time: a member of a value that states its own type,
    /// and of a named type the lookup does not hold.
    Any,
}

impl Ty {
    /// The static type of a field type; `unit` is the field's declared unit.
    pub fn of(ft: &FieldType, unit: Option<&str>) -> Ty {
        match ft {
            FieldType::Logical => Ty::Bool,
            FieldType::Integer(_) => Ty::Number {
                unit: unit.map(str::to_string),
                exact: true,
                int: true,
            },
            FieldType::Double(_) => Ty::Number {
                unit: unit.map(str::to_string),
                exact: false,
                int: false,
            },
            FieldType::Position => Ty::Position,
            FieldType::Character(_) => Ty::String,
            FieldType::Raw => Ty::Raw,
            FieldType::Date => Ty::Date,
            FieldType::Posixct { .. } | FieldType::PosixctOpen { .. } => Ty::Posixct,
            FieldType::CivilDatetime => Ty::Civil,
            FieldType::Factor { levels, .. } => Ty::Factor {
                levels: Some(levels.clone()),
            },
            FieldType::FactorOpen { .. } => Ty::Factor { levels: None },
            FieldType::Matrix { element, .. }
            | FieldType::Array { element, .. }
            | FieldType::SparseMatrix { element, .. } => {
                Ty::Matrix(Box::new(Ty::of(element, unit)))
            }
            FieldType::MatrixOf { .. } => Ty::Matrix(Box::new(Ty::Any)),
            FieldType::Table { columns, open, .. } => Ty::Table {
                columns: columns.iter().map(|c| c.field.clone()).collect(),
                open: *open,
            },
            FieldType::TableOf { .. } => Ty::Table {
                columns: Box::default(),
                open: true,
            },
            FieldType::SemiStructured => Ty::SemiStructured,
            FieldType::File { .. } => Ty::File,
            FieldType::Directory { .. } => Ty::Directory,
            FieldType::HostClass { .. } => Ty::HostOnly,
            FieldType::Vec { element, .. } => Ty::Array(Box::new(Ty::of(element, unit))),
            FieldType::Option { inner, .. } | FieldType::AllowMissing { inner, .. } => {
                Ty::of(inner, unit)
            }
            FieldType::BtreeMap { value, .. } => Ty::Map {
                value: Box::new(Ty::of(value, unit)),
                ordered: false,
            },
            FieldType::IndexMap { value, .. } => Ty::Map {
                value: Box::new(Ty::of(value, unit)),
                ordered: true,
            },
            FieldType::Named { name } => Ty::Named(name.clone()),
            FieldType::Dyn { r#trait } => Ty::Dyn(r#trait.clone()),
            FieldType::Subtype { of } => Ty::Subtype(of.clone()),
        }
    }

    /// A short name for messages.
    pub fn describe(&self) -> String {
        self.describe_in(&crate::problem::Neutral)
    }

    /// A short description of the type in the syntax `s`, for messages: a
    /// value of the host alone is named by the host's language.
    pub fn describe_in(&self, s: &dyn crate::problem::Syntax) -> String {
        match self {
            Ty::Bool => "a logical".into(),
            Ty::Number { unit: Some(u), .. } => format!("a number in `{u}`"),
            Ty::Number { unit: None, .. } => "a number".into(),
            Ty::Position => "a position".into(),
            Ty::String => "a string".into(),
            Ty::Date => "a date".into(),
            Ty::Posixct => "a date-time".into(),
            Ty::Civil => "a civil date-time".into(),
            Ty::Factor { .. } => crate::metadata::factor_words(false, true, s).into(),
            Ty::Array(e) => {
                let items = match &**e {
                    Ty::Bool => "logicals",
                    Ty::Number { .. } => "numbers",
                    Ty::String => "strings",
                    Ty::Date => "dates",
                    Ty::Posixct => "date-times",
                    Ty::Civil => "civil date-times",
                    Ty::File => "files",
                    Ty::Directory => "directories",
                    _ => "values",
                };
                let array = s.vector_of(items);
                let article = if array.starts_with('a') { "an" } else { "a" };
                format!("{article} {array}")
            }
            Ty::Table { .. } => "a table".into(),
            Ty::Matrix(_) => "a matrix".into(),
            Ty::Map { .. } => "a map".into(),
            Ty::Named(q) => format!("a `{q}`"),
            Ty::SemiStructured => "a free-form value".into(),
            Ty::File => "a file".into(),
            Ty::Directory => "a directory".into(),
            Ty::HostOnly => format!("a value that only {} holds", s.host()),
            Ty::Dyn(q) => format!("a value that implements `{q}`"),
            Ty::Subtype(q) => format!("a value of `{q}` or of a type that extends it"),
            Ty::Raw => "a raw vector".into(),
            Ty::ColumnTypes => "the types of a table's columns".into(),
            Ty::Any => "a value of unknown type".into(),
        }
    }
}

/// The members of a named type that a path binds to: its fields, and for an
/// enum, how a value names its variant.
pub enum Members<'a> {
    Struct(&'a [FieldDef]),
    Enum {
        /// `None` for an enum of unit variants, whose values are strings.
        tag: Option<&'a str>,
        variants: Vec<(&'a str, VariantFields<'a>)>,
    },
}

/// The fields a variant holds.
pub enum VariantFields<'a> {
    None,
    Fields(&'a [FieldDef]),
    /// A newtype variant: the wrapped struct's fields, or `None` when the
    /// lookup does not hold it.
    Wrapped(Option<&'a [FieldDef]>),
}

/// The members of a named type, when the lookup holds it.
pub fn members<'a>(lookup: &'a dyn TypeLookup, name: &QualifiedName) -> Option<Members<'a>> {
    match lookup.find(name)? {
        TypeDef::Table(_) => None,
        TypeDef::Struct(s) => Some(Members::Struct(&s.fields)),
        TypeDef::Enum(e) => {
            let unit_only = e
                .variants
                .iter()
                .all(|v| matches!(v.kind, VariantKind::Unit));
            let variants = e
                .variants
                .iter()
                .map(|v| {
                    let fields = match &v.kind {
                        VariantKind::Unit => VariantFields::None,
                        VariantKind::Struct { fields, .. } => VariantFields::Fields(fields),
                        VariantKind::Newtype { of } => {
                            VariantFields::Wrapped(match lookup.find(of) {
                                Some(TypeDef::Struct(s)) => Some(&s.fields),
                                _ => None,
                            })
                        }
                    };
                    (v.name.as_str(), fields)
                })
                .collect();
            Some(Members::Enum {
                tag: (!unit_only).then_some(e.tag.as_str()),
                variants,
            })
        }
    }
}

/// A set of IR documents, each a namespace, read together: the lookup a
/// registry provides once every package's declarations are loaded.
///
/// The set indexes its types by qualified name, so [`TypeLookup::find`] takes
/// constant time in the number of types. The index holds positions only and
/// compares against the stored declarations, so it copies no name. Every
/// change to a document's types goes through the set's methods, which keep
/// the index current.
#[derive(Clone, Default)]
pub struct DocumentSet {
    docs: Vec<crate::ir::IrDocument>,
    /// `(document, type)` positions, hashed by namespace and name.
    index: hashbrown::HashTable<(u32, u32)>,
    hasher: hashbrown::DefaultHashBuilder,
    /// The structs that name each struct as their parent, by the parent.
    children: std::collections::HashMap<QualifiedName, Vec<QualifiedName>>,
    /// The structs whose inherited fields or rules disagree with their
    /// parent's, or whose parent is stale.
    stale: std::collections::HashSet<QualifiedName>,
}

impl std::fmt::Debug for DocumentSet {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_tuple("DocumentSet").field(&self.docs).finish()
    }
}

impl From<Vec<crate::ir::IrDocument>> for DocumentSet {
    fn from(docs: Vec<crate::ir::IrDocument>) -> Self {
        let mut set = DocumentSet {
            docs,
            ..DocumentSet::default()
        };
        set.reindex();
        set
    }
}

impl FromIterator<crate::ir::IrDocument> for DocumentSet {
    fn from_iter<I: IntoIterator<Item = crate::ir::IrDocument>>(iter: I) -> Self {
        DocumentSet::from(iter.into_iter().collect::<Vec<_>>())
    }
}

/// Where [`DocumentSet::put_workflow`] put a workflow, and what it replaced, for
/// [`DocumentSet::undo_put_workflow`].
#[derive(Debug)]
#[must_use = "a placed workflow stays or is undone"]
pub struct PlacedWorkflow {
    /// The position of the namespace's document.
    pub document: usize,
    /// The position of the workflow in the document.
    pub index: usize,
    /// The workflow of the same name that the put replaced.
    pub previous: Option<crate::ir::WorkflowDef>,
}

/// Where `DocumentSet::put_function()` put a function, and the function it
/// replaced; [`DocumentSet::undo_put_function`] takes it back.
#[derive(Debug)]
pub struct PlacedFunction {
    /// The position of the namespace's document.
    pub document: usize,
    /// The position of the function in the document.
    pub index: usize,
    /// The function of the same name that the put replaced.
    pub previous: Option<crate::ir::FunctionDef>,
}

/// Where `put_trait()` placed a trait, and the trait it replaced;
/// [`DocumentSet::undo_put_trait`] takes it back.
#[derive(Debug)]
pub struct PlacedTrait {
    /// The position of the namespace's document.
    pub document: usize,
    /// The position of the trait in the document.
    pub index: usize,
    /// The trait of the same name that the put replaced.
    pub previous: Option<crate::ir::TraitDef>,
}

/// Where [`DocumentSet::put_type`] placed a declaration, and the one it
/// replaced; [`DocumentSet::undo_put`] takes it back.
#[derive(Debug)]
pub struct Placed {
    /// The position of the namespace's document.
    pub document: usize,
    /// The position of the type in the document.
    pub index: usize,
    /// The declaration replaced, or `None` for a new type.
    pub previous: Option<TypeDef>,
    /// The document was created for this declaration.
    pub new_document: bool,
}

/// The hash of a qualified name, by its namespace and name.
fn hash_name(hasher: &hashbrown::DefaultHashBuilder, ns: &str, name: &str) -> u64 {
    use std::hash::{BuildHasher, Hash, Hasher};
    let mut h = hasher.build_hasher();
    ns.hash(&mut h);
    name.hash(&mut h);
    h.finish()
}

impl DocumentSet {
    fn hash(&self, ns: &str, name: &str) -> u64 {
        hash_name(&self.hasher, ns, name)
    }

    fn at(&self, (d, t): (u32, u32)) -> &TypeDef {
        &self.docs[d as usize].types[t as usize]
    }

    /// The place of the type `name`: its document and its position there.
    pub(crate) fn position(&self, name: &QualifiedName) -> Option<(u32, u32)> {
        self.slot(name.namespace.as_str(), name.name.as_str())
    }

    /// The type at `place`, a place that [`DocumentSet::position`] gave.
    pub(crate) fn type_at(&self, place: (u32, u32)) -> &TypeDef {
        self.at(place)
    }

    /// An empty slot for each type of each document, in the documents'
    /// order.
    pub(crate) fn slots<T>(&self) -> Box<[Box<[std::sync::OnceLock<T>]>]> {
        self.docs
            .iter()
            .map(|d| d.types.iter().map(|_| std::sync::OnceLock::new()).collect())
            .collect()
    }

    fn slot(&self, ns: &str, name: &str) -> Option<(u32, u32)> {
        let h = self.hash(ns, name);
        self.index
            .find(h, |&(d, t)| {
                self.docs[d as usize].namespace.as_str() == ns
                    && self.docs[d as usize].types[t as usize].name().as_str() == name
            })
            .copied()
    }

    fn insert_slot(&mut self, d: usize, t: usize) {
        let doc = &self.docs[d];
        let h = self.hash(doc.namespace.as_str(), doc.types[t].name().as_str());
        let (docs, hasher) = (&self.docs, &self.hasher);
        // Growing the table rehashes the slots from the declarations.
        let rehash = |&(d, t): &(u32, u32)| {
            let doc = &docs[d as usize];
            hash_name(
                hasher,
                doc.namespace.as_str(),
                doc.types[t as usize].name().as_str(),
            )
        };
        self.index.insert_unique(h, (d as u32, t as u32), rehash);
    }

    fn reindex(&mut self) {
        self.index.clear();
        self.children.clear();
        for d in 0..self.docs.len() {
            for t in 0..self.docs[d].types.len() {
                self.insert_slot(d, t);
            }
        }
        for doc in &self.docs {
            for t in &doc.types {
                if let TypeDef::Struct(s) = t
                    && let Some(parent) = &s.extends
                {
                    self.children
                        .entry(parent.clone())
                        .or_default()
                        .push(QualifiedName {
                            namespace: doc.namespace.clone(),
                            name: s.name.clone(),
                        });
                }
            }
        }
    }

    /// Adds or removes the entry of the struct `def` of the namespace `ns`
    /// in the index of children.
    fn link(&mut self, ns: &crate::name::Name, def: &TypeDef, add: bool) {
        let TypeDef::Struct(s) = def else { return };
        let Some(parent) = &s.extends else { return };
        let child = QualifiedName {
            namespace: ns.clone(),
            name: s.name.clone(),
        };
        let list = self.children.entry(parent.clone()).or_default();
        if add {
            if !list.contains(&child) {
                list.push(child);
            }
        } else {
            list.retain(|c| c != &child);
            if list.is_empty() {
                self.children.remove(parent);
            }
        }
    }

    /// The structs whose parent is `q`.
    pub fn children(&self, q: &QualifiedName) -> &[QualifiedName] {
        self.children.get(q).map_or(&[], Vec::as_slice)
    }

    /// The structs that descend from `q`, each once, every parent before its
    /// children.
    pub fn descendants(&self, q: &QualifiedName) -> Vec<QualifiedName> {
        let mut out: Vec<QualifiedName> = Vec::new();
        let mut i = 0;
        let mut next: Vec<QualifiedName> = self.children(q).to_vec();
        while i < next.len() {
            let c = next[i].clone();
            i += 1;
            if c == *q || out.contains(&c) {
                continue;
            }
            next.extend(self.children(&c).iter().cloned());
            out.push(c);
        }
        out
    }

    /// Marks the struct `q` stale, or clears its mark.
    pub fn set_stale(&mut self, q: &QualifiedName, stale: bool) {
        if stale {
            self.stale.insert(q.clone());
        } else {
            self.stale.remove(q);
        }
    }

    /// Whether any struct is stale.
    pub fn has_stale(&self) -> bool {
        !self.stale.is_empty()
    }

    /// The stale structs, sorted.
    pub fn stale_types(&self) -> Vec<QualifiedName> {
        let mut out: Vec<QualifiedName> = self.stale.iter().cloned().collect();
        out.sort_by_key(|q| q.to_string());
        out
    }

    /// The documents, one per namespace.
    pub fn documents(&self) -> &[crate::ir::IrDocument] {
        &self.docs
    }

    /// The documents, one per namespace, taken out of the set.
    pub fn into_documents(self) -> Vec<crate::ir::IrDocument> {
        self.docs
    }

    /// The document of the namespace `ns`.
    pub fn namespace(&self, ns: &crate::name::Name) -> Option<&crate::ir::IrDocument> {
        self.docs.iter().find(|d| &d.namespace == ns)
    }

    /// The position of the document of `ns`, and whether it was created
    /// empty for this call.
    fn document_of(&mut self, ns: &crate::name::Name) -> (usize, bool) {
        match self.docs.iter().position(|d| &d.namespace == ns) {
            Some(i) => (i, false),
            None => {
                self.docs.push(crate::ir::IrDocument {
                    ir_version: crate::ir::IR_VERSION,
                    namespace: ns.clone(),
                    types: Vec::new(),
                    traits: Vec::new(),
                    impls: Vec::new(),
                    functions: Vec::new(),
                    workflows: Vec::new(),
                });
                (self.docs.len() - 1, true)
            }
        }
    }

    /// Adds the declaration `def` to the namespace `ns`, or replaces the type
    /// of the same name.
    pub fn put_type(&mut self, ns: &crate::name::Name, def: TypeDef) -> Placed {
        let (d, new_document) = self.document_of(ns);
        self.link(ns, &def, true);
        match self.slot(ns.as_str(), def.name().as_str()) {
            Some((_, t)) => {
                let previous = std::mem::replace(&mut self.docs[d].types[t as usize], def);
                // Unlink the replaced declaration's parent, unless it is the
                // new one's.
                let same_parent = matches!(
                    (&previous, &self.docs[d].types[t as usize]),
                    (TypeDef::Struct(a), TypeDef::Struct(b)) if a.extends == b.extends
                );
                if !same_parent {
                    self.link(ns, &previous, false);
                }
                Placed {
                    document: d,
                    index: t as usize,
                    previous: Some(previous),
                    new_document,
                }
            }
            None => {
                self.docs[d].types.push(def);
                let t = self.docs[d].types.len() - 1;
                self.insert_slot(d, t);
                Placed {
                    document: d,
                    index: t,
                    previous: None,
                    new_document,
                }
            }
        }
    }

    /// Takes back the most recent [`put_type`](Self::put_type): restores the
    /// declaration it replaced, or removes the type it added, and the document
    /// it created; the declaration that the put placed.
    pub fn undo_put(&mut self, placed: Placed) -> TypeDef {
        let Placed {
            document: d,
            index: t,
            previous,
            new_document,
        } = placed;
        let ns = self.docs[d].namespace.clone();
        let current = self.docs[d].types[t].clone();
        self.link(&ns, &current, false);
        if let Some(p) = &previous {
            self.link(&ns, p, true);
        }
        match previous {
            Some(p) => self.docs[d].types[t] = p,
            None => {
                let h = {
                    let doc = &self.docs[d];
                    self.hash(doc.namespace.as_str(), doc.types[t].name().as_str())
                };
                if let Ok(e) = self
                    .index
                    .find_entry(h, |&slot| slot == (d as u32, t as u32))
                {
                    e.remove();
                }
                self.docs[d].types.remove(t);
                if t < self.docs[d].types.len() {
                    self.reindex();
                }
            }
        }
        if new_document && self.docs[d].types.is_empty() {
            self.remove_document_if_empty(d);
        }
        current
    }

    /// The position of the document of `ns`, created empty when the set has
    /// none; for traits and impls, which the type index does not cover.
    pub fn document_position(&mut self, ns: &crate::name::Name) -> usize {
        self.document_of(ns).0
    }

    /// The document at `d`.
    pub fn document(&self, d: usize) -> &crate::ir::IrDocument {
        &self.docs[d]
    }

    /// The traits of the document at `d`, to add or replace a trait.
    pub fn traits_mut(&mut self, d: usize) -> &mut Vec<crate::ir::TraitDef> {
        &mut self.docs[d].traits
    }

    /// Puts a function into the namespace's document, replacing a function
    /// of the same name; `undo_put_function()` with the result restores the
    /// set.
    pub fn put_function(
        &mut self,
        ns: &crate::name::Name,
        def: crate::ir::FunctionDef,
    ) -> PlacedFunction {
        let d = self.document_position(ns);
        let functions = &mut self.docs[d].functions;
        match functions.iter().position(|f| f.name == def.name) {
            Some(i) => PlacedFunction {
                document: d,
                index: i,
                previous: Some(std::mem::replace(&mut functions[i], def)),
            },
            None => {
                functions.push(def);
                PlacedFunction {
                    document: d,
                    index: functions.len() - 1,
                    previous: None,
                }
            }
        }
    }

    /// Undoes a `put_function()`; the function that the put placed.
    pub fn undo_put_function(&mut self, placed: PlacedFunction) -> crate::ir::FunctionDef {
        let PlacedFunction {
            document: d,
            index,
            previous,
        } = placed;
        let functions = &mut self.docs[d].functions;
        let placed = match previous {
            Some(p) => std::mem::replace(&mut functions[index], p),
            // The put pushed the function last, at `index`.
            None => functions.remove(index),
        };
        self.remove_document_if_empty(d);
        placed
    }

    /// Puts a workflow into the namespace's document, replacing a workflow of
    /// the same name; `undo_put_workflow()` with the result restores the set.
    pub fn put_workflow(
        &mut self,
        ns: &crate::name::Name,
        def: crate::ir::WorkflowDef,
    ) -> PlacedWorkflow {
        let document = self.document_position(ns);
        let workflows = &mut self.docs[document].workflows;
        let held = workflows.iter().position(|w| w.name == def.name);
        let index = held.unwrap_or(workflows.len());
        let previous = held.map(|i| workflows.remove(i));
        workflows.insert(index, def);
        PlacedWorkflow {
            document,
            index,
            previous,
        }
    }

    /// Undoes a `put_workflow()`; the workflow that the put placed.
    pub fn undo_put_workflow(&mut self, placed: PlacedWorkflow) -> crate::ir::WorkflowDef {
        let workflows = &mut self.docs[placed.document].workflows;
        let def = workflows.remove(placed.index);
        if let Some(p) = placed.previous {
            workflows.insert(placed.index, p);
        }
        self.remove_document_if_empty(placed.document);
        def
    }

    /// The impls of the document at `d`, to add or replace an impl.
    pub fn impls_mut(&mut self, d: usize) -> &mut Vec<crate::ir::ImplDef> {
        &mut self.docs[d].impls
    }

    /// Puts a trait into the namespace's document, replacing a trait of the
    /// same name; `undo_put_trait()` with the result restores the set.
    pub fn put_trait(&mut self, ns: &crate::name::Name, def: crate::ir::TraitDef) -> PlacedTrait {
        let d = self.document_position(ns);
        let traits = self.traits_mut(d);
        match traits.iter().position(|t| t.name == def.name) {
            Some(i) => PlacedTrait {
                document: d,
                index: i,
                previous: Some(std::mem::replace(&mut traits[i], def)),
            },
            None => {
                traits.push(def);
                PlacedTrait {
                    document: d,
                    index: traits.len() - 1,
                    previous: None,
                }
            }
        }
    }

    /// Undoes a `put_trait()`.
    pub fn undo_put_trait(&mut self, placed: PlacedTrait) {
        let PlacedTrait {
            document: d,
            index,
            previous,
        } = placed;
        let traits = self.traits_mut(d);
        match previous {
            Some(p) => traits[index] = p,
            None => {
                traits.pop();
            }
        }
        self.remove_document_if_empty(d);
    }

    /// The qualified names of `q` and of every named type it reaches
    /// through field types, newtype variants, and `extends`, each once, the
    /// reached types before the types that reach them.
    pub fn reachable_from(
        &self,
        q: &crate::name::QualifiedName,
    ) -> Vec<crate::name::QualifiedName> {
        let mut out = Vec::new();
        collect_reachable(self, q, &mut out);
        out
    }

    /// Takes the document of the namespace `ns` out of the set, with the
    /// marks of its stale structs.
    pub fn take_namespace(&mut self, ns: &crate::name::Name) -> Option<crate::ir::IrDocument> {
        let d = self.docs.iter().position(|d| &d.namespace == ns)?;
        let doc = self.docs.remove(d);
        self.stale.retain(|q| &q.namespace != ns);
        self.reindex();
        Some(doc)
    }

    /// Takes the traits, the functions, the workflows, and the impls of the
    /// namespace `ns` out of the set, as a document of these alone; the types stay.
    pub fn take_methods(&mut self, ns: &crate::name::Name) -> Option<crate::ir::IrDocument> {
        let d = self.docs.iter().position(|d| &d.namespace == ns)?;
        let doc = &mut self.docs[d];
        let types = std::mem::take(&mut doc.types);
        let taken = doc.clone();
        doc.types = types;
        doc.traits.clear();
        doc.functions.clear();
        doc.workflows.clear();
        doc.impls.clear();
        self.remove_document_if_empty(d);
        self.reindex();
        Some(taken)
    }

    /// Removes the document at `d` when it declares nothing.
    pub fn remove_document_if_empty(&mut self, d: usize) {
        let doc = &self.docs[d];
        if doc.types.is_empty()
            && doc.traits.is_empty()
            && doc.impls.is_empty()
            && doc.functions.is_empty()
            && doc.workflows.is_empty()
        {
            self.docs.remove(d);
            self.reindex();
        }
    }
}

impl TypeLookup for DocumentSet {
    fn find(&self, name: &QualifiedName) -> Option<&TypeDef> {
        self.slot(name.namespace.as_str(), name.name.as_str())
            .map(|s| self.at(s))
    }

    fn is_stale(&self, ty: &QualifiedName) -> bool {
        !self.stale.is_empty() && self.stale.contains(ty)
    }

    fn descendants_of(&self, ty: &QualifiedName) -> Vec<QualifiedName> {
        self.descendants(ty)
    }

    /// The impls of `tr` in every document: the trait's own document's
    /// first, then the others' in order.
    fn impls_of(&self, tr: &QualifiedName) -> Vec<&crate::ir::ImplDef> {
        let home = self.docs.iter().filter(|d| d.namespace == tr.namespace);
        let others = self.docs.iter().filter(|d| d.namespace != tr.namespace);
        home.chain(others)
            .flat_map(|d| d.impls.iter())
            .filter(|i| &i.r#trait == tr)
            .collect()
    }

    fn trait_of(&self, tr: &QualifiedName) -> Option<&crate::ir::TraitDef> {
        self.namespace(&tr.namespace)
            .and_then(|d| d.traits.iter().find(|t| t.name == tr.name))
    }

    fn held_documents(&self) -> Vec<&crate::ir::IrDocument> {
        self.docs.iter().collect()
    }

    fn function_of(&self, f: &QualifiedName) -> Option<&crate::ir::FunctionDef> {
        self.namespace(&f.namespace)
            .and_then(|d| d.functions.iter().find(|x| x.name == f.name))
    }
}

fn collect_reachable(
    reg: &DocumentSet,
    q: &crate::name::QualifiedName,
    out: &mut Vec<crate::name::QualifiedName>,
) {
    use crate::ir::{FieldDef, FieldType, VariantKind};
    fn of_type(reg: &DocumentSet, t: &FieldType, out: &mut Vec<crate::name::QualifiedName>) {
        let mut named = Vec::new();
        t.collect_named_types(true, &mut named);
        for name in named {
            collect_reachable(reg, name, out);
        }
    }
    fn of_fields(
        reg: &DocumentSet,
        fields: &[FieldDef],
        out: &mut Vec<crate::name::QualifiedName>,
    ) {
        for f in fields {
            of_type(reg, &f.ty, out);
        }
    }
    if out.contains(q) {
        return;
    }
    let Some(def) = TypeLookup::find(reg, q) else {
        return;
    };
    // Marked before its fields are walked, so a recursive type terminates.
    out.push(q.clone());
    let mark = out.len() - 1;
    match def {
        TypeDef::Struct(s) => {
            if let Some(p) = &s.extends {
                collect_reachable(reg, p, out);
            }
            of_fields(reg, &s.fields, out)
        }
        TypeDef::Enum(e) => {
            for v in &e.variants {
                match &v.kind {
                    VariantKind::Struct { fields, .. } => of_fields(reg, fields, out),
                    VariantKind::Newtype { of } => collect_reachable(reg, of, out),
                    VariantKind::Unit => {}
                }
            }
        }
        TypeDef::Table(_) => {}
    }
    // The type follows the types it reaches.
    let me = out.remove(mark);
    out.push(me);
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A value without `"$type"`, and one whose `"$type"` holds no qualified
    /// name, name no type, each with its text.
    #[test]
    fn a_value_without_a_qualified_type_names_none() {
        let none: &dyn Fn(&str) -> Option<&'static str> = &|_| None;
        let err = dollar_type(none).unwrap_err();
        assert_eq!(err, ImplementorError::TypeMissing);
        assert_eq!(
            err.to_string(),
            "a value of an implementor of a trait must name its type in `$type`"
        );
        let bare: &dyn Fn(&str) -> Option<&'static str> = &|_| Some("Point");
        let err = dollar_type(bare).unwrap_err();
        assert!(matches!(err, ImplementorError::TypeInvalid(_)), "{err:?}");
        assert_eq!(
            err.to_string(),
            QualifiedName::parse("Point").unwrap_err().to_string()
        );
    }

    /// A tag value that no implementor has names the member that holds it, and
    /// lists ten of the values that it may name.
    #[test]
    fn an_unknown_tag_value_lists_ten_values_at_most() {
        let e = |n: usize| ImplementorError::TagUnknown {
            r#trait: QualifiedName::parse("k::Kernel").unwrap(),
            written: "rbf".to_string(),
            known: (1..=n).map(|i| format!("k{i}")).collect(),
        };
        assert_eq!(
            e(2).sentence_of("`kernel`"),
            "`kernel` must name `k1` or `k2`, not `rbf`"
        );
        assert!((e(12).sentence_of("`kernel`")).ends_with("`k9`, `k10`, or 2 others, not `rbf`"),);
        assert_eq!(
            e(0).sentence_of("`kernel`"),
            "`kernel`: the tag of a value of `k::Kernel` is `rbf`, and no type that implements `k::Kernel` is registered"
        );
    }

    /// A tag value that no implementor has lists none where the lookup holds
    /// no implementor.
    #[test]
    fn an_unknown_tag_lists_none_without_implementors() {
        let e = ImplementorError::TagUnknown {
            r#trait: QualifiedName::parse("k::Kernel").unwrap(),
            written: "rbf".into(),
            known: Vec::new(),
        };
        assert_eq!(
            e.to_string(),
            "the tag of a value of `k::Kernel` is `rbf`, and no type that implements `k::Kernel` is registered"
        );
    }
}

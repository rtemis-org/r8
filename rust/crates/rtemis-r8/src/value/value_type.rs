//! The type of a value that the core holds.

use std::collections::HashMap;
use std::sync::{Arc, OnceLock};

use super::Cell;
use crate::compiled::{CompiledType, Snapshot};
use crate::identity::{Digest, declaration_hash};
use crate::ir::{FieldDef, LiteralRef, Reference, TypeDef, VariantKind};
use crate::marks::marked;
use crate::name::QualifiedName;
use crate::problem::Syntax;
use crate::rules::TypeLookup;
use crate::update::OtherDeclaration;

/// The type of a struct or an enum with its whole definition: its own, and that of
/// each type that it names, at any depth. The values of the type share it; a clone
/// copies nothing.
///
/// A value is read under the definition that it was checked against, also after its
/// type is declared again. The definition leaves out what it does not name: the
/// functions that a rule calls, and the types whose values a `type_dyn()` or a
/// `type_subtype()` field holds. Such a value has a `ValueType` of its own, and a check
/// reads the functions from the session's declarations ([`Within`]).
#[derive(Debug, Clone)]
pub struct ValueType(Arc<Held>);

/// The count of the values that share the type changes with each value made and
/// dropped, so it has a cache line to itself, apart from what every read takes.
#[derive(Debug)]
#[repr(align(128))]
struct Held {
    name: QualifiedName,
    own: Definition,
    /// The types that the definition reaches, itself left out, in one map, so that
    /// a type that names itself makes no cycle of counts.
    others: HashMap<QualifiedName, Definition>,
    /// Whether a value may hold one of a type that the definition does not name.
    unnamed: bool,
}

#[derive(Debug)]
struct Definition {
    def: TypeDef,
    /// Shared with the snapshot that the type comes from.
    compiled: Arc<CompiledType>,
    hash: OnceLock<Digest>,
    /// The cell of each default, by variant and field, made at the first construction.
    defaults: OnceLock<Box<[Defaults]>>,
}

/// The default of each field of a variant, `None` where a construction makes it.
type Defaults = Box<[Option<Cell>]>;

impl ValueType {
    /// `(name, declarations) -> type`: the type `name` of `docs`; `None` where `docs`
    /// holds no struct and no enum of that name.
    pub(crate) fn new(name: &QualifiedName, docs: &Snapshot) -> Option<ValueType> {
        Self::reached(name, docs, &|q| docs.compiled_shared(q))
    }

    /// The type `name` of `lookup`, whose types `compiled` gives compiled.
    fn reached(
        name: &QualifiedName,
        lookup: &dyn TypeLookup,
        compiled: &dyn Fn(&QualifiedName) -> Option<Arc<CompiledType>>,
    ) -> Option<ValueType> {
        let definition = |q: &QualifiedName| {
            Some(Definition {
                def: lookup.find(q)?.clone(),
                compiled: compiled(q)?,
                hash: OnceLock::new(),
                defaults: OnceLock::new(),
            })
        };
        let own = definition(name).filter(|d| !matches!(d.def, TypeDef::Table(_)))?;
        let mut others: HashMap<QualifiedName, Definition> = HashMap::new();
        let named = |def: &TypeDef| -> Vec<QualifiedName> {
            let names = def.references().into_iter().filter_map(|r| match r {
                Reference::Type(q) => Some(q.clone()),
                Reference::Trait(_) => None,
            });
            names.collect()
        };
        let mut next = named(&own.def);
        while let Some(q) = next.pop() {
            if q == *name || others.contains_key(&q) {
                continue;
            }
            // A name that `lookup` does not hold is the check's to report.
            if let Some(d) = definition(&q) {
                next.extend(named(&d.def));
                others.insert(q, d);
            }
        }
        let defs = others.values().chain([&own]);
        let unnamed = defs
            .flat_map(|d| fields_of(&d.def))
            .any(|f| f.ty.may_hold_unnamed());
        let name = name.clone();
        let held = Held {
            name,
            own,
            others,
            unnamed,
        };
        Some(ValueType(Arc::new(held)))
    }

    /// The type `name` that this one names, as this one defines it.
    fn part(&self, name: &QualifiedName) -> Option<ValueType> {
        if name == self.name() {
            return Some(self.clone());
        }
        let compiled = |q: &QualifiedName| Some(Arc::clone(&self.definition(q)?.compiled));
        Self::reached(name, self, &compiled)
    }

    fn definition(&self, name: &QualifiedName) -> Option<&Definition> {
        match name == self.name() {
            true => Some(&self.0.own),
            false => self.0.others.get(name),
        }
    }

    /// The qualified name.
    pub fn name(&self) -> &QualifiedName {
        &self.0.name
    }

    /// The definition, a struct's or an enum's.
    pub fn def(&self) -> &TypeDef {
        &self.0.own.def
    }

    /// The declaration hash ([`declaration_hash()`]), computed once.
    pub fn hash(&self) -> Digest {
        self.hash_of(self.name()).expect("its own name")
    }

    /// The declaration hash of `name`, this type or one that it names.
    pub(super) fn hash_of(&self, name: &QualifiedName) -> Option<Digest> {
        let hash = || declaration_hash(name, self);
        Some(*self.definition(name)?.hash.get_or_init(hash))
    }

    /// Whether both are one type, declared alike.
    pub fn is_same(&self, other: &ValueType) -> bool {
        Arc::ptr_eq(&self.0, &other.0)
            || (self.name() == other.name() && self.hash() == other.hash())
    }

    /// `(type, declarations, syntax) -> what differs`: what a value of this type was made
    /// under and `docs` declares otherwise, with the types in the notation of `s`; `None`
    /// where `docs` declares the type alike, where every difference is one that no value
    /// holds, as a default is, and where `docs` holds no such type
    /// ([`OtherDeclaration::of()`]).
    pub fn difference(&self, docs: &Snapshot, s: &dyn Syntax) -> Option<OtherDeclaration> {
        let registered = match docs.value_type(self.name()) {
            Some(now) if self.is_same(&now) => return None,
            Some(now) => now.hash(),
            None => {
                docs.find(self.name())?;
                declaration_hash(self.name(), docs)
            }
        };
        let ancestors: Vec<_> = self
            .ancestors(self.name())
            .iter()
            .map(ToString::to_string)
            .collect();
        let made = || Some(self);
        OtherDeclaration::of(
            self.name(),
            &ancestors,
            self.hash(),
            made,
            docs,
            registered,
            s,
        )
    }

    /// `(type, declarations) -> type`: the type with the marks of sensitive fields that
    /// `docs` adds to it and to the types that it names; `None` where it adds none.
    pub(super) fn marked(&self, docs: &Snapshot) -> Option<ValueType> {
        let marked = |q: &QualifiedName, d: &Definition| marked(&d.def, docs.find(q)?);
        let mut added = false;
        let mut definition = |q: &QualifiedName, d: &Definition| {
            let def = marked(q, d);
            added |= def.is_some();
            Definition {
                def: def.unwrap_or_else(|| d.def.clone()),
                compiled: Arc::clone(&d.compiled),
                hash: OnceLock::new(),
                defaults: OnceLock::new(),
            }
        };
        let own = definition(self.name(), &self.0.own);
        let others = self.0.others.iter();
        let others = others.map(|(q, d)| (q.clone(), definition(q, d))).collect();
        let held = Held {
            name: self.name().clone(),
            own,
            others,
            unnamed: self.0.unnamed,
        };
        added.then(|| ValueType(Arc::new(held)))
    }

    /// `(type, declarations) -> names`: the types, this one or those that it names, whose
    /// own definition `docs` holds otherwise, in the order of their names.
    pub fn changed_types(&self, docs: &Snapshot) -> Vec<QualifiedName> {
        let changed = |q: &&QualifiedName| {
            let now = docs.find(q);
            now.is_some_and(|now| Some(now) != self.find(q))
                && self.hash_of(q) != Some(declaration_hash(q, docs))
        };
        let names = self.0.others.keys().chain([self.name()]);
        let mut names: Vec<_> = names.filter(changed).cloned().collect();
        names.sort();
        names
    }

    /// `name -> variant`: the place of the variant `name` of an enum.
    pub fn variant(&self, name: &str) -> Option<usize> {
        match self.def() {
            TypeDef::Enum(e) => e.variants.iter().position(|v| v.name.as_str() == name),
            _ => None,
        }
    }

    /// The fields of a value of the variant at `variant`, 0 for a struct, in declared
    /// order.
    pub fn fields(&self, variant: usize) -> &[FieldDef] {
        match self.def() {
            TypeDef::Struct(s) => &s.fields,
            TypeDef::Enum(e) => {
                let content = e.variants.get(variant).map(|v| v.content(self));
                content.and_then(Result::ok).map_or(&[], |c| c.fields)
            }
            TypeDef::Table(_) => &[],
        }
    }

    /// The type of the struct that the newtype variant at `variant` holds; `None` for
    /// another variant and for a struct.
    pub fn newtype(&self, variant: usize) -> Option<ValueType> {
        match self.def() {
            TypeDef::Enum(e) => match &e.variants.get(variant)?.kind {
                VariantKind::Newtype { of } => self.part(of),
                _ => None,
            },
            _ => None,
        }
    }

    /// The number of variants, 1 for a struct.
    pub fn variants(&self) -> usize {
        match self.def() {
            TypeDef::Enum(e) => e.variants.len(),
            _ => 1,
        }
    }

    /// Whether a value may hold one of a type that the definition does not name.
    pub(super) fn holds_unnamed(&self) -> bool {
        self.0.unnamed
    }

    /// `(variant, field, declarations) -> cell`: the default of a field, which a
    /// construction copies; `None` for a field without one and for one whose default is
    /// invalid, which the check reports. The cell of a default that holds a value of a
    /// named type is made each time, since that value shares this type.
    pub fn default_of(&self, variant: usize, field: usize, docs: &Snapshot) -> Option<Cell> {
        let made = |f: &FieldDef| {
            let literal = LiteralRef::new(f.default.as_ref()?);
            Cell::of(literal, &f.ty, &Within::new(self, docs)).ok()
        };
        let constant = |f: &FieldDef| if f.ty.may_hold_value() { None } else { made(f) };
        let defaults = self.0.own.defaults.get_or_init(|| {
            let of = |v| self.fields(v).iter().map(constant).collect();
            (0..self.variants()).map(of).collect()
        });
        let held = defaults.get(variant)?.get(field)?;
        held.clone().or_else(|| {
            let f = &self.fields(variant)[field];
            if f.ty.may_hold_value() { made(f) } else { None }
        })
    }
}

/// The fields that a definition itself declares.
fn fields_of(def: &TypeDef) -> Vec<&FieldDef> {
    match def {
        TypeDef::Struct(s) => s.fields.iter().collect(),
        TypeDef::Enum(e) => {
            let fields = e.variants.iter().filter_map(|v| match &v.kind {
                VariantKind::Struct { fields, .. } => Some(fields),
                _ => None,
            });
            fields.flatten().collect()
        }
        TypeDef::Table(_) => Vec::new(),
    }
}

/// The definitions of the type and of each type that it names.
impl TypeLookup for ValueType {
    fn find(&self, name: &QualifiedName) -> Option<&TypeDef> {
        self.definition(name).map(|d| &d.def)
    }

    fn compiled(&self, name: &QualifiedName) -> Option<&CompiledType> {
        self.definition(name).map(|d| &*d.compiled)
    }
}

/// What a check of a value reads: the definition that the value's type holds, and
/// the declarations of the session for what that definition does not name, the functions
/// of its rules among them. A name that both hold is the type's own, so that a value is
/// read under the type that checked it.
#[derive(Clone, Copy)]
pub struct Within<'a> {
    own: Option<&'a ValueType>,
    docs: &'a Snapshot,
}

impl<'a> Within<'a> {
    /// The definitions of `own` before those of `docs`.
    pub fn new(own: &'a ValueType, docs: &'a Snapshot) -> Within<'a> {
        let own = Some(own);
        Within { own, docs }
    }

    /// The definitions of `docs` alone.
    pub fn session(docs: &'a Snapshot) -> Within<'a> {
        Within { own: None, docs }
    }

    /// Whether the session declares the type of `ty` as `ty` does.
    pub(super) fn holds(&self, ty: &ValueType) -> bool {
        self.docs
            .value_type(ty.name())
            .is_some_and(|t| t.is_same(ty))
    }

    /// The declarations of the session.
    pub(super) fn docs(&self) -> &'a Snapshot {
        self.docs
    }

    /// The type of a value of the struct or the enum `name`: that of the session where
    /// it is declared as here, so that the values of one type share it.
    pub(super) fn value_type(&self, name: &QualifiedName) -> Option<ValueType> {
        let session = self.docs.value_type(name);
        let Some(own) = self.own.filter(|o| o.definition(name).is_some()) else {
            return session;
        };
        if own.name() == name {
            return Some(own.clone());
        }
        let hash = own.hash_of(name);
        session
            .filter(|s| Some(s.hash()) == hash)
            .or_else(|| own.part(name))
    }
}

impl TypeLookup for Within<'_> {
    fn find(&self, name: &QualifiedName) -> Option<&TypeDef> {
        let own = self.own.and_then(|o| o.find(name));
        own.or_else(|| self.docs.find(name))
    }

    fn compiled(&self, name: &QualifiedName) -> Option<&CompiledType> {
        match self.own.filter(|o| o.definition(name).is_some()) {
            Some(own) => own.compiled(name),
            None => TypeLookup::compiled(self.docs, name),
        }
    }

    fn impls_of(&self, tr: &QualifiedName) -> Vec<&crate::ir::ImplDef> {
        self.docs.impls_of(tr)
    }

    fn trait_of(&self, tr: &QualifiedName) -> Option<&crate::ir::TraitDef> {
        self.docs.trait_of(tr)
    }

    fn function_of(&self, f: &QualifiedName) -> Option<&crate::ir::FunctionDef> {
        self.docs.function_of(f)
    }

    fn held_documents(&self) -> Vec<&crate::ir::IrDocument> {
        self.docs.held_documents()
    }

    fn descendants_of(&self, ty: &QualifiedName) -> Vec<QualifiedName> {
        self.docs.descendants_of(ty)
    }

    fn is_stale(&self, ty: &QualifiedName) -> bool {
        // A definition that the value's type holds was checked when it was declared.
        self.own.is_none_or(|o| o.definition(ty).is_none()) && self.docs.is_stale(ty)
    }
}

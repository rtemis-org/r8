//! The types of a state of declarations, compiled once: each struct type, and
//! each variant of an enum, with the text of its name, the positions of its
//! fields by name, and its rules compiled against its fields. A [`Snapshot`] holds the declarations and the set of
//! their compiled types, one slot for each type, each filled on its first use
//! and read without a lock after it. A change of the declarations makes a new
//! snapshot, whose set starts empty, so a compiled type never outlives the
//! declarations it was compiled from.
//! spec: R8/class-system#validation

use std::sync::{Arc, OnceLock};

use crate::ir::{FieldDef, ImplDef, RuleDef, TraitDef, TypeDef, VariantKind};
use crate::name::QualifiedName;
use crate::rules::{CompiledRule, DocumentSet, TypeLookup};

/// An object of a type compiled once: a struct, or a variant of an enum.
#[derive(Debug)]
pub struct CompiledObject {
    /// The owner that messages name: `ns::T`, or `ns::E@variant`.
    pub owner: Box<str>,
    /// Each rule of the object, in the order of its declaration, compiled in
    /// the scope of the object's fields; `None` for a rule that does not
    /// compile, which a validation reports as `rule_invalid`.
    pub rules: Box<[Option<Arc<CompiledRule>>]>,
    /// The name of each field with its position, ordered by name.
    positions: Box<[(Box<str>, u32)]>,
}

impl CompiledObject {
    fn new(owner: String, rules: &[RuleDef], fields: &[FieldDef], lookup: &dyn TypeLookup) -> Self {
        let mut positions: Vec<(Box<str>, u32)> = fields
            .iter()
            .enumerate()
            .map(|(i, f)| (Box::from(f.name.as_str()), i as u32))
            .collect();
        positions.sort_unstable();
        CompiledObject {
            owner: owner.into_boxed_str(),
            rules: rules
                .iter()
                .map(|r| CompiledRule::compile(r, fields, lookup).ok().map(Arc::new))
                .collect(),
            positions: positions.into_boxed_slice(),
        }
    }

    /// The position of the field `name` among the object's fields.
    pub fn position(&self, name: &str) -> Option<usize> {
        self.positions
            .binary_search_by(|(k, _)| (**k).cmp(name))
            .ok()
            .map(|i| self.positions[i].1 as usize)
    }
}

/// A type compiled once: the object of a struct, or one object for each
/// variant of an enum, in the order of the variants. A type of another kind
/// has no object.
#[derive(Debug)]
pub struct CompiledType {
    objects: Box<[CompiledObject]>,
}

impl CompiledType {
    /// The type `def`, named `name`, compiled over the declarations of
    /// `lookup`. A newtype variant whose struct `lookup` does not hold has no
    /// rules; a validation reports its unknown type.
    pub fn compile(name: &QualifiedName, def: &TypeDef, lookup: &dyn TypeLookup) -> Self {
        let objects = match def {
            TypeDef::Struct(s) => vec![CompiledObject::new(
                name.to_string(),
                &s.rules,
                &s.fields,
                lookup,
            )],
            TypeDef::Enum(e) => e
                .variants
                .iter()
                .map(|v| {
                    let owner = format!("{name}@{}", v.name);
                    match &v.kind {
                        VariantKind::Unit => CompiledObject::new(owner, &[], &[], lookup),
                        VariantKind::Struct { fields, rules } => {
                            CompiledObject::new(owner, rules, fields, lookup)
                        }
                        VariantKind::Newtype { of } => match lookup.find(of) {
                            Some(TypeDef::Struct(s)) => {
                                CompiledObject::new(owner, &s.rules, &s.fields, lookup)
                            }
                            _ => CompiledObject::new(owner, &[], &[], lookup),
                        },
                    }
                })
                .collect(),
            _ => Vec::new(),
        };
        CompiledType {
            objects: objects.into_boxed_slice(),
        }
    }

    /// The object of a struct type, or of the variant at `index` of an enum.
    pub fn object(&self, index: usize) -> Option<&CompiledObject> {
        self.objects.get(index)
    }
}

/// A slot for each type of each document, in the documents' order.
type Slots = Box<[Box<[OnceLock<CompiledType>]>]>;

/// The declarations of one state and their compiled types. It reads as the
/// [`DocumentSet`] it holds, and as a [`TypeLookup`] whose
/// [`TypeLookup::compiled`] gives each type compiled once.
#[derive(Debug, Default)]
pub struct Snapshot {
    documents: Arc<DocumentSet>,
    /// One slot for each type of each document, in the documents' order,
    /// made on the first use of any; a slot is filled on its type's first
    /// use.
    compiled: OnceLock<Slots>,
}

impl Clone for Snapshot {
    /// The same declarations, with a set of compiled types that starts empty.
    fn clone(&self) -> Self {
        Snapshot::new(Arc::clone(&self.documents))
    }
}

impl Snapshot {
    /// The declarations `documents`, with no type compiled yet.
    pub fn new(documents: Arc<DocumentSet>) -> Self {
        Snapshot {
            documents,
            compiled: OnceLock::new(),
        }
    }

    /// The declarations.
    pub fn document_set(&self) -> &Arc<DocumentSet> {
        &self.documents
    }

    /// The declarations, to change: the set of compiled types starts empty,
    /// and the declarations are copied first where another snapshot shares
    /// them.
    pub fn documents_mut(&mut self) -> &mut DocumentSet {
        self.compiled = OnceLock::new();
        Arc::make_mut(&mut self.documents)
    }
}

impl std::ops::Deref for Snapshot {
    type Target = DocumentSet;

    fn deref(&self) -> &DocumentSet {
        &self.documents
    }
}

impl TypeLookup for Snapshot {
    fn find(&self, name: &QualifiedName) -> Option<&TypeDef> {
        self.documents.find(name)
    }

    fn implementor(
        &self,
        tr: &QualifiedName,
        value: &serde_json::Value,
    ) -> Result<(QualifiedName, String), String> {
        self.documents.implementor(tr, value)
    }

    fn type_member(&self, tr: &QualifiedName) -> String {
        self.documents.type_member(tr)
    }

    fn impls_of(&self, tr: &QualifiedName) -> Vec<&ImplDef> {
        self.documents.impls_of(tr)
    }

    fn trait_of(&self, tr: &QualifiedName) -> Option<&TraitDef> {
        self.documents.trait_of(tr)
    }

    fn function_of(&self, f: &QualifiedName) -> Option<&crate::ir::FunctionDef> {
        self.documents.function_of(f)
    }

    fn descendants_of(&self, ty: &QualifiedName) -> Vec<QualifiedName> {
        self.documents.descendants_of(ty)
    }

    fn impl_for(&self, tr: &QualifiedName, ty: &QualifiedName) -> Option<&ImplDef> {
        self.documents.impl_for(tr, ty)
    }

    fn implements(&self, tr: &QualifiedName, ty: &QualifiedName) -> Option<QualifiedName> {
        self.documents.implements(tr, ty)
    }

    fn tag_value(&self, tr: &QualifiedName, ty: &QualifiedName) -> Option<String> {
        self.documents.tag_value(tr, ty)
    }

    fn is_stale(&self, ty: &QualifiedName) -> bool {
        self.documents.is_stale(ty)
    }

    fn is_subtype(&self, ty: &QualifiedName, base: &QualifiedName) -> bool {
        self.documents.is_subtype(ty, base)
    }

    fn compiled(&self, name: &QualifiedName) -> Option<&CompiledType> {
        let (d, t) = self.documents.position(name)?;
        let slots = self.compiled.get_or_init(|| self.documents.slots());
        let slot = &slots[d as usize][t as usize];
        Some(slot.get_or_init(|| CompiledType::compile(name, self.documents.type_at((d, t)), self)))
    }
}

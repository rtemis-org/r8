//! The types of a state of declarations, compiled once: each struct type, and
//! each variant of an enum, with the text of its name, the positions of its
//! fields by name, its rules compiled against its fields with the fields that
//! each reads, the faults of its defaults, and the outcome over the defaults
//! of each rule that reads only fields that a value can leave to their
//! defaults, and the rules of each field whose type is a table, compiled
//! against its columns; and each table type, with its rules compiled
//! against its declared columns. A [`Snapshot`] holds the declarations and the set of
//! their compiled types, one slot for each type, each filled on its first use
//! and read without a lock after it. A change of the declarations makes a new
//! snapshot, whose set starts empty, so a compiled type never outlives the
//! declarations it was compiled from.

use std::sync::{Arc, OnceLock};

use crate::ir::{FieldDef, FieldType, ImplDef, RuleDef, TraitDef, TypeDef};
use crate::name::{Name, QualifiedName};
use crate::name_index::NameIndex;
use crate::rules::{CompiledRule, DocumentSet, RowRule, TypeLookup};
use crate::table_type::TableType;
use crate::validate::ValueError;
use crate::value::ValueType;

/// The rules of a table, each compiled against its columns, in the order of
/// the declaration; `None` for a rule that does not compile.
type RowRules = Box<[Option<Arc<RowRule>>]>;

/// The rules of the table type `ty` compiled against its columns, one for
/// each rule in the order of the declaration; `None` for a type of another
/// kind and for a table without rules.
fn table_rules(ty: &FieldType, lookup: &dyn TypeLookup) -> Option<RowRules> {
    match ty {
        FieldType::Table { columns, rules, .. } if !rules.is_empty() => {
            let columns: &[crate::ir::ColumnDef] = columns;
            Some(
                rules
                    .iter()
                    .map(|r| RowRule::compile(r, &columns, lookup).ok().map(Arc::new))
                    .collect(),
            )
        }
        _ => None,
    }
}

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
    /// For each rule, the positions of the fields that it reads, in the
    /// order of the fields; empty for a rule that does not compile.
    reads: Box<[Box<[u32]>]>,
    /// For each field, the problems of its default, at its path within the
    /// object; empty for a field without a default and for a valid default.
    default_faults: Box<[Box<[ValueError]>]>,
    /// For each rule that reads only fields with a default or of
    /// an option, the problems that it finds over the defaults, within
    /// the object; `None` for another rule.
    over_defaults: Box<[Option<Box<[ValueError]>>]>,
    /// For each field whose type is a table with rules, or an option
    /// of one, the rules compiled against the table's columns, as
    /// [`CompiledType::row_rules`] gives a table type's; `None` for another
    /// field. Empty when no field is such a table.
    tables: Box<[Option<RowRules>]>,
}

impl CompiledObject {
    /// The object of `fields` and `rules`, named `owner`: its rules compiled
    /// over `lookup`, and its defaults checked over `plain`, which keeps no
    /// compiled type, so that a compile forces no other type's.
    fn new(
        owner: String,
        rules: &[RuleDef],
        fields: &[FieldDef],
        lookup: &dyn TypeLookup,
        plain: &dyn TypeLookup,
    ) -> Self {
        let mut positions: Vec<(Box<str>, u32)> = fields
            .iter()
            .enumerate()
            .map(|(i, f)| (Box::from(f.name.as_str()), i as u32))
            .collect();
        positions.sort_unstable();
        let compiled: Box<[Option<Arc<CompiledRule>>]> = rules
            .iter()
            .map(|r| CompiledRule::compile(r, fields, lookup).ok().map(Arc::new))
            .collect();
        // A rule that does not compile reads the fields that its
        // expressions name.
        let reads: Box<[Box<[u32]>]> = compiled
            .iter()
            .zip(rules)
            .map(|(c, r)| match c {
                Some(c) => fields
                    .iter()
                    .enumerate()
                    .filter(|(_, f)| c.reads_field(f.name.as_str()))
                    .map(|(i, _)| i as u32)
                    .collect(),
                None => {
                    let mut named = crate::rules::reads(&r.invariant);
                    if let Some(w) = &r.when {
                        named.extend(crate::rules::reads(w));
                    }
                    fields
                        .iter()
                        .enumerate()
                        .filter(|(_, f)| named.iter().any(|n| n == f.name.as_str()))
                        .map(|(i, _)| i as u32)
                        .collect()
                }
            })
            .collect();
        let found = crate::validate::defaults_found(fields, rules, &compiled, &reads, plain);
        let table_rules = |f: &FieldDef| match &f.ty {
            FieldType::Option { inner } | FieldType::AllowMissing { inner } => {
                table_rules(inner, lookup)
            }
            ty => table_rules(ty, lookup),
        };
        let tables = if fields.iter().any(|f| table_rules(f).is_some()) {
            fields.iter().map(table_rules).collect()
        } else {
            Box::default()
        };
        CompiledObject {
            owner: owner.into_boxed_str(),
            rules: compiled,
            positions: positions.into_boxed_slice(),
            reads,
            default_faults: found.faults,
            over_defaults: found.over,
            tables,
        }
    }

    /// The rules of the field at `field`, compiled against its columns, where
    /// its type is a table with rules or an option of one.
    pub fn table_rows(&self, field: usize) -> Option<&[Option<Arc<RowRule>>]> {
        self.tables.get(field)?.as_deref()
    }

    /// The positions of the fields that the rule at `rule` reads, in the
    /// order of the fields, and for a rule that does not compile, the fields
    /// that its expressions name: a host that checks a construction fills in
    /// the defaults of these before the check
    /// ([`crate::validate::check_construction`]), and a check of a change runs
    /// the rule when it reads a field changed
    /// ([`crate::validate::check_change`]).
    pub fn reads(&self, rule: usize) -> &[u32] {
        self.reads.get(rule).map_or(&[], |r| r)
    }

    /// The problems of the default of the field at `field`, found at the
    /// compile, at its path within the object.
    pub fn default_faults(&self, field: usize) -> &[ValueError] {
        self.default_faults.get(field).map_or(&[], |f| f)
    }

    /// The problems that the rule at `rule` finds over the defaults, found at
    /// the compile, where it reads only fields with a default or of
    /// an option.
    pub fn over_defaults(&self, rule: usize) -> Option<&[ValueError]> {
        self.over_defaults.get(rule)?.as_deref()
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
/// variant of an enum, in the order of the variants; or the row rules of a
/// table. A type of another kind has no object and no row rules.
#[derive(Debug)]
pub struct CompiledType {
    objects: Box<[CompiledObject]>,
    /// Each rule of a table type, in the order of its declaration, compiled
    /// against the table's declared columns; `None` for a rule that does not
    /// compile, which a validation reports as `rule_invalid`.
    rows: RowRules,
    /// The names of a table type's declared columns, by which every call finds one.
    declared: NameIndex,
    /// The type that the tables of a table type hold, made on its first use
    /// ([`Snapshot::table_type()`]).
    table_type: OnceLock<TableType>,
}

impl CompiledType {
    /// The type `def`, named `name`, compiled over the declarations of
    /// `lookup`, with its defaults checked over `plain`, the same
    /// declarations without compiled types. A newtype variant whose struct
    /// `lookup` does not hold has no rules; a validation reports its unknown
    /// type.
    pub fn compile(
        name: &QualifiedName,
        def: &TypeDef,
        lookup: &dyn TypeLookup,
        plain: &dyn TypeLookup,
    ) -> Self {
        let new = |owner: String, rules: &[RuleDef], fields: &[FieldDef]| {
            CompiledObject::new(owner, rules, fields, lookup, plain)
        };
        let objects = match def {
            TypeDef::Struct(s) => vec![new(name.to_string(), &s.rules, &s.fields)],
            TypeDef::Enum(e) => e
                .variants
                .iter()
                .map(|v| {
                    let owner = format!("{name}@{}", v.name);
                    match v.content(lookup) {
                        Ok(held) => new(owner, held.rules, held.fields),
                        Err(_) => new(owner, &[], &[]),
                    }
                })
                .collect(),
            _ => Vec::new(),
        };
        let rows = match def {
            TypeDef::Table(t) => t
                .rules
                .iter()
                .map(|r| {
                    RowRule::compile(r, &t.columns.as_slice(), lookup)
                        .ok()
                        .map(Arc::new)
                })
                .collect(),
            _ => Box::default(),
        };
        let declared = match def {
            TypeDef::Table(t) => t.columns.len(),
            _ => 0,
        };
        CompiledType {
            objects: objects.into_boxed_slice(),
            rows,
            declared: NameIndex::new(declared),
            table_type: OnceLock::new(),
        }
    }

    /// The rules of a table type compiled against its declared columns, one
    /// for each rule in the order of the declaration; empty for a type of
    /// another kind.
    pub fn row_rules(&self) -> &[Option<Arc<RowRule>>] {
        &self.rows
    }

    /// The index of the names of a table type's declared columns, in the order of
    /// the declaration: a wide type's names are hashed once, on the first lookups,
    /// and not again by each call. It is empty for a type of another kind.
    pub fn declared_names(&self) -> &NameIndex {
        &self.declared
    }

    /// The object of a struct type, or of the variant at `index` of an enum.
    pub fn object(&self, index: usize) -> Option<&CompiledObject> {
        self.objects.get(index)
    }
}

/// A slot for each type of each document, in the documents' order.
type Slots<T> = Box<[Box<[OnceLock<T>]>]>;

/// The compiled types of one set of declarations: a slot for each type of
/// each document, in the documents' order, made on the first use of any; a
/// slot is filled on its type's first use and read without a lock after it.
/// The owner of the declarations holds the set beside them and makes a new
/// set when they change. A copy starts empty.
#[derive(Debug, Default)]
pub struct CompiledTypes {
    slots: OnceLock<Slots<Arc<CompiledType>>>,
    /// The type that the values of a struct or an enum hold, beside the compiled
    /// type, which it shares ([`Snapshot::value_type()`]).
    value_types: OnceLock<Slots<ValueType>>,
}

impl Clone for CompiledTypes {
    fn clone(&self) -> Self {
        CompiledTypes::default()
    }
}

impl CompiledTypes {
    /// The type `name` of `documents`, compiled over `lookup` on its first
    /// use; `None` where `documents` holds no such type. `lookup` reads
    /// `documents`, with any relations of types that its owner states, and
    /// is the same lookup at every call.
    pub fn get<'s>(
        &'s self,
        name: &QualifiedName,
        documents: &'s DocumentSet,
        lookup: &dyn TypeLookup,
    ) -> Option<&'s Arc<CompiledType>> {
        let (d, t) = documents.position(name)?;
        let slots = self.slots.get_or_init(|| documents.slots());
        let slot = &slots[d as usize][t as usize];
        Some(slot.get_or_init(|| {
            let def = documents.type_at((d, t));
            Arc::new(CompiledType::compile(name, def, lookup, documents))
        }))
    }
}

/// For each trait, the positions of its impls, `(document, impl)`, in the
/// order of the documents.
type ImplIndex = std::collections::HashMap<QualifiedName, Vec<(u32, u32)>>;

/// The declarations of one state, their compiled types, and the index of
/// their impls by trait, made on its first use. It reads as the
/// [`DocumentSet`] it holds, and as a [`TypeLookup`] whose
/// [`TypeLookup::compiled`] gives each type compiled once.
#[derive(Debug, Default)]
pub struct Snapshot {
    documents: Arc<DocumentSet>,
    compiled: CompiledTypes,
    impls: OnceLock<ImplIndex>,
}

impl Clone for Snapshot {
    /// The same declarations, with no type compiled and no index of the
    /// impls yet.
    fn clone(&self) -> Self {
        Snapshot::new(Arc::clone(&self.documents))
    }
}

impl Snapshot {
    /// The declarations `documents`, with no type compiled yet.
    pub fn new(documents: Arc<DocumentSet>) -> Self {
        Snapshot {
            documents,
            compiled: CompiledTypes::default(),
            impls: OnceLock::new(),
        }
    }

    /// The declarations.
    pub fn document_set(&self) -> &Arc<DocumentSet> {
        &self.documents
    }

    /// The declarations, to change: the set of compiled types and the index
    /// of the impls start empty, and the declarations are copied first where another snapshot shares
    /// them.
    pub fn documents_mut(&mut self) -> &mut DocumentSet {
        self.compiled = CompiledTypes::default();
        self.impls = OnceLock::new();
        Arc::make_mut(&mut self.documents)
    }

    /// `name -> table type`: the table type `name` as the declarations hold it,
    /// made once; `None` where they hold no table type of that name.
    pub(crate) fn find_table_type(&self, name: &QualifiedName) -> Option<TableType> {
        let def = self.find(name).filter(|t| matches!(t, TypeDef::Table(_)))?;
        let ty = self.compiled(name)?;
        let made = || {
            let compiled = CompiledType {
                objects: Box::default(),
                rows: ty.rows.clone(),
                declared: NameIndex::new(ty.declared.len()),
                table_type: OnceLock::new(),
            };
            TableType::new(name, def, compiled)
        };
        Some(ty.table_type.get_or_init(made).clone())
    }

    /// `name -> value type`: the type that a value of the struct or the enum `name`
    /// holds, made once; `None` where the declarations hold no such type.
    pub fn value_type(&self, name: &QualifiedName) -> Option<ValueType> {
        let (d, t) = self.documents.position(name)?;
        if matches!(self.documents.type_at((d, t)), TypeDef::Table(_)) {
            return None;
        }
        let slots = (self.compiled.value_types).get_or_init(|| self.documents.slots());
        let slot = &slots[d as usize][t as usize];
        let made = || ValueType::new(name, self).expect("a struct or an enum");
        Some(slot.get_or_init(made).clone())
    }

    /// The type `name` compiled, shared with this snapshot.
    pub(crate) fn compiled_shared(&self, name: &QualifiedName) -> Option<Arc<CompiledType>> {
        self.compiled.get(name, &self.documents, self).cloned()
    }

    /// The impls of the trait `tr`, each with the namespace that declares
    /// it, in the order of the documents, as
    /// [`crate::ir::dispatch::impls_by_namespace`] gives them. The first
    /// call after a change of the declarations indexes the impls of every
    /// trait, and a later one reads the impls of `tr` alone.
    pub fn trait_impls(&self, tr: &QualifiedName) -> impl Iterator<Item = (&Name, &ImplDef)> {
        let index = self.impls.get_or_init(|| {
            let mut index = ImplIndex::new();
            for (d, doc) in (0u32..).zip(self.documents.documents()) {
                for (i, imp) in (0u32..).zip(&doc.impls) {
                    match index.get_mut(&imp.r#trait) {
                        Some(at) => at.push((d, i)),
                        None => {
                            index.insert(imp.r#trait.clone(), vec![(d, i)]);
                        }
                    }
                }
            }
            index
        });
        index
            .get(tr)
            .map_or(&[][..], Vec::as_slice)
            .iter()
            .map(|&(d, i)| {
                let doc = &self.documents.documents()[d as usize];
                (&doc.namespace, &doc.impls[i as usize])
            })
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

    fn implementor<'v>(
        &self,
        tr: &QualifiedName,
        member: &dyn Fn(&str) -> Option<&'v str>,
    ) -> Result<(QualifiedName, String), crate::rules::ImplementorError> {
        self.documents.implementor(tr, member)
    }

    fn type_member(&self, tr: &QualifiedName) -> &str {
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

    fn held_documents(&self) -> Vec<&crate::ir::IrDocument> {
        self.documents.held_documents()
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
        let compiled = self.compiled.get(name, &self.documents, self)?;
        Some(compiled)
    }
}

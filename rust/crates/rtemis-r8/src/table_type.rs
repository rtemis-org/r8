//! The type of a table that the core holds.

use std::sync::{Arc, LazyLock, OnceLock};

use crate::compiled::{CompiledType, Snapshot};
use crate::identity::{Digest, declaration_hash};
use crate::ir::dispatch::RAVEN;
use crate::ir::{TableDef, TypeDef};
use crate::name::QualifiedName;
use crate::problem::{Neutral, Syntax};
use crate::rules::TypeLookup;
use crate::update::{Change, Effect, OtherDeclaration, changes};

/// A table type with its whole definition, which every table of the type and the
/// declarations that hold it share; a clone copies no column.
///
/// The operations of a table read its own `TableType`, so a table prints,
/// compares, and computes under the definition that its cells were checked
/// against, also after its type is declared again. The columns of a table are of
/// scalar and factor types, which name no other declaration, so a definition is
/// whole by itself.
#[derive(Debug, Clone)]
pub struct TableType(Arc<Held>);

#[derive(Debug)]
struct Held {
    name: QualifiedName,
    /// A [`TypeDef::Table`].
    def: TypeDef,
    /// The rules of the definition, compiled against its columns.
    compiled: CompiledType,
    hash: OnceLock<Digest>,
}

impl TableType {
    /// The type of a table that no declaration describes, `R8::Raven`: open, and
    /// without a column or a rule.
    pub fn raven() -> &'static TableType {
        static TYPE: LazyLock<TableType> = LazyLock::new(|| {
            let name = QualifiedName::parse(RAVEN).expect("a qualified name");
            let own = crate::registry::own_declarations();
            own.table_type(&name).expect("the table type of a raven")
        });
        &TYPE
    }

    /// The type `name` of the definition `def`, a table's, with the rules that
    /// `compiled` holds.
    pub(crate) fn new(name: &QualifiedName, def: &TypeDef, compiled: CompiledType) -> TableType {
        debug_assert!(matches!(def, TypeDef::Table(_)));
        TableType(Arc::new(Held {
            name: name.clone(),
            def: def.clone(),
            compiled,
            hash: OnceLock::new(),
        }))
    }

    /// The qualified name.
    pub fn name(&self) -> &QualifiedName {
        &self.0.name
    }

    /// The definition: the columns, the rules, and whether the type is open.
    pub fn def(&self) -> &TableDef {
        self.shared()
    }

    /// Whether the type is that of a table that no declaration describes
    /// ([`TableType::raven()`]).
    pub fn is_raven(&self) -> bool {
        self.name() == TableType::raven().name()
    }

    /// The declaration hash ([`declaration_hash()`]), computed once.
    pub fn hash(&self) -> Digest {
        let hash = || declaration_hash(self.name(), self);
        *self.0.hash.get_or_init(hash)
    }

    fn shared(&self) -> &Arc<TableDef> {
        match &self.0.def {
            TypeDef::Table(def) => def,
            _ => unreachable!("the definition of a table type"),
        }
    }

    /// Whether the definition is `def`: the one that both share, or an equal one.
    fn is_defined_by(&self, def: &Arc<TableDef>) -> bool {
        Arc::ptr_eq(self.shared(), def) || self.shared() == def
    }

    /// The type under which the values of this one are used where `docs` holds the
    /// declarations: this type, where `docs` defines it alike or not at all, and
    /// for a raven; the type of `docs`, where it differs in nothing that a value
    /// holds, as in whether a column is `sensitive`; or else what differs.
    pub(crate) fn registered(&self, docs: &Snapshot) -> Result<TableType, Redeclared> {
        match docs.find(self.name()) {
            _ if self.is_raven() => return Ok(self.clone()),
            None => return Ok(self.clone()),
            Some(TypeDef::Table(def)) if self.is_defined_by(def) => return Ok(self.clone()),
            Some(_) => {}
        }
        let changes = changes(self.name(), self, docs, &Neutral);
        match docs.table_type(self.name()) {
            Some(now) if changes.iter().all(|c| c.effect == Effect::None) => Ok(now),
            now => Err(Redeclared {
                made: self.clone(),
                other: now,
            }),
        }
    }

    /// The refusal of a table of the type `other` beside one of this type, where
    /// both name one type and declare it otherwise. A `sensitive` column of one
    /// alone is a difference, so that the result of both hides it or is refused.
    pub(crate) fn same(&self, other: &TableType) -> Result<(), Redeclared> {
        let same = self.name() != other.name()
            || self.is_defined_by(other.shared())
            || changes(other.name(), other, self, &Neutral).is_empty();
        match same {
            true => Ok(()),
            false => Err(Redeclared {
                made: other.clone(),
                other: Some(self.clone()),
            }),
        }
    }
}

/// A lookup of the type and of `R8::Raven`, which is all that an operation over a
/// table of the type reads.
impl TypeLookup for TableType {
    fn find(&self, name: &QualifiedName) -> Option<&TypeDef> {
        if name == self.name() {
            return Some(&self.0.def);
        }
        let raven = TableType::raven();
        (name == raven.name()).then_some(&raven.0.def)
    }

    fn compiled(&self, name: &QualifiedName) -> Option<&CompiledType> {
        if name == self.name() {
            return Some(&self.0.compiled);
        }
        let raven = TableType::raven();
        (name == raven.name()).then_some(&raven.0.compiled)
    }
}

/// Two declarations of one table type that differ.
#[derive(Debug, Clone)]
pub struct Redeclared {
    /// The type of the table that is refused.
    made: TableType,
    /// The type that it was held to; `None` for a name that is no table type.
    other: Option<TableType>,
}

impl Redeclared {
    /// What differs, whose types are written in the notation of `s`.
    pub fn difference(&self, s: &dyn Syntax) -> OtherDeclaration {
        let name = self.made.name();
        let changes = match &self.other {
            Some(other) => changes(name, &self.made, other, s),
            None => vec![Change {
                code: "type_changed",
                type_name: name.to_string(),
                message: format!("`{name}` was a table"),
                typed: None,
                effect: Effect::Meaning,
            }],
        };
        OtherDeclaration {
            name: name.clone(),
            changes,
            read: true,
        }
    }
}

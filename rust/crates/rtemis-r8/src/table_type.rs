//! The type of a table that the core holds.

use std::sync::{Arc, LazyLock, OnceLock};

use crate::compiled::{CompiledType, Snapshot};
use crate::diagnostic::call::{call, reference};
use crate::diagnostic::{Diagnostic, Kind, Severity, Suggestion};
use crate::identity::{Digest, declaration_hash};
use crate::ir::dispatch::RAVEN;
use crate::ir::{FieldType, IR_VERSION, IrDocument, TableDef, TypeDef};
use crate::marks::marked;
use crate::message::group_digits;
use crate::name::{Name, QualifiedName};
use crate::name_index::NameIndex;
use crate::problem::{Neutral, Syntax};
use crate::rules::{DocumentSet, TypeLookup};
use crate::update::{Change, Effect, IN_SESSION, OtherDeclaration, changes, changes_to};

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

/// The name of the types that [`TableType::unnamed()`] makes, that of the function by
/// which a host states one.
const UNNAMED: &str = "R8::type_table";

/// The declarations that hold `def` of the namespace `namespace` alone.
fn alone(namespace: &Name, def: TypeDef) -> Snapshot {
    let document = IrDocument {
        ir_version: IR_VERSION,
        namespace: namespace.clone(),
        types: vec![def],
        traits: Vec::new(),
        impls: Vec::new(),
        functions: Vec::new(),
        workflows: Vec::new(),
    };
    Snapshot::new(Arc::new(DocumentSet::from(vec![document])))
}

impl TableType {
    /// The type of a table that no declaration describes, `R8::Raven`: open, and
    /// without a column or a rule.
    pub fn raven() -> &'static TableType {
        static TYPE: LazyLock<TableType> = LazyLock::new(|| {
            let name = QualifiedName::parse(RAVEN).expect("a qualified name");
            let own = crate::registry::own_declarations();
            own.find_table_type(&name)
                .expect("the table type of a raven")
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

    /// `field type -> table type`: the type of a table that satisfies `ty`, the columns and
    /// the rules that a call states without a name; `None` where `ty` states no columns. A
    /// read by it ([`TableType::is_unnamed()`]) gives a raven with these types and rules.
    pub fn unnamed(ty: &FieldType) -> Option<TableType> {
        let FieldType::Table {
            columns,
            open,
            rules,
        } = ty
        else {
            return None;
        };
        let q = QualifiedName::parse(UNNAMED).expect("a qualified name");
        let def = TableDef {
            open: *open,
            rules: rules.to_vec(),
            ..TableDef::new(q.name.clone(), columns.to_vec())
        };
        alone(&q.namespace, def.into()).find_table_type(&q)
    }

    /// Whether the type is one that a call states without a name
    /// ([`TableType::unnamed()`]).
    pub fn is_unnamed(&self) -> bool {
        self.name().to_string() == UNNAMED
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

    /// `type -> declarations`: the type alone, by which a host makes a table of it after
    /// a session declares its name otherwise, or of a type that a file alone declares.
    pub fn snapshot(&self) -> Snapshot {
        alone(&self.name().namespace, self.0.def.clone())
    }

    /// The index of the names of the declared columns, which every table of the type
    /// shares.
    pub(crate) fn declared_names(&self) -> &NameIndex {
        self.0.compiled.declared_names()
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
        match docs.find_table_type(self.name()) {
            Some(now) if changes.iter().all(|c| c.effect == Effect::None) => Ok(now),
            now => Err(Redeclared {
                made: self.clone(),
                other: now,
                beside: Beside::Registered,
            }),
        }
    }

    /// `(type, declarations) -> type`: the type with the marks of sensitive columns that
    /// `docs` adds; `None` where it adds none, and for a raven.
    pub(crate) fn marked(&self, docs: &Snapshot) -> Option<TableType> {
        let def = marked(&self.0.def, docs.find(self.name())?)?;
        let own = alone(&self.name().namespace, def);
        // `None` would show the columns.
        Some(own.find_table_type(self.name()).expect("the same name"))
    }

    /// The refusal of a table of the type `other` beside one of this type, where
    /// both name one type and declare it otherwise. A `sensitive` column of one
    /// alone is a difference, so that the result of both hides it or is refused.
    /// `beside` says what the two types are of.
    pub(crate) fn same(&self, other: &TableType, beside: Beside) -> Result<(), Redeclared> {
        let same = self.name() != other.name()
            || self.is_defined_by(other.shared())
            || changes(other.name(), other, self, &Neutral).is_empty();
        match same {
            true => Ok(()),
            false => Err(Redeclared {
                made: other.clone(),
                other: Some(self.clone()),
                beside,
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

fn declaration_changed(headline: String) -> Diagnostic {
    let code = "declaration_changed";
    Diagnostic::new(code, Kind::OtherDeclaration, Severity::Error, headline)
}

/// The two declarations of one type that a call meets.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum Beside {
    /// That of a table, and the registered one.
    Registered,
    /// Those of the first of several tables and of the table at this place, from 1.
    First(usize),
    /// Those of the tables `x` and `y`.
    XAndY,
    /// That of a table, and that of the type to convert it to.
    To,
}

/// Two declarations of one table type that differ.
#[derive(Debug, Clone)]
pub struct Redeclared {
    /// The type of the table that is refused.
    made: TableType,
    /// The type that it was held to; `None` for a name that is no table type.
    other: Option<TableType>,
    beside: Beside,
}

impl Redeclared {
    /// The declaration `made` of a table's type, and `to`, to which the table is
    /// updated.
    pub(crate) fn of_update(made: &TableType, to: &TableType) -> Redeclared {
        Redeclared {
            made: made.clone(),
            other: Some(to.clone()),
            beside: Beside::To,
        }
    }

    /// The record of the refusal, worded in the syntax `s`.
    pub(crate) fn record(&self, s: &dyn Syntax) -> Diagnostic {
        let found = self.difference(s);
        let q = self.made.name();
        let (table, other) = match self.beside {
            Beside::Registered => {
                return declaration_changed(format!("The table was {}.", found.message(s)));
            }
            Beside::First(k) => (
                format!("Table {}", group_digits(k as u64)),
                "table 1".into(),
            ),
            Beside::XAndY => (s.name("y"), s.name("x")),
            Beside::To => ("The table".into(), "the type to convert it to".into()),
        };
        let differences = found.differences(Effect::None);
        let update = Suggestion::call(
            call("R8::update", &[("x", reference("x"))]),
            "gives each table the registered declaration of its type",
        );
        Diagnostic {
            suggestions: vec![update],
            ..declaration_changed(format!(
                "{table} was made under another declaration of `{q}` than {other}: {differences}."
            ))
        }
        .checked()
    }

    /// What differs, whose types are written in the notation of `s`.
    pub fn difference(&self, s: &dyn Syntax) -> OtherDeclaration {
        let name = self.made.name();
        let changes = match &self.other {
            Some(other) => {
                let other_name = match self.beside {
                    Beside::Registered => IN_SESSION.to_string(),
                    Beside::First(_) => "the declaration of table 1".to_string(),
                    Beside::XAndY => format!("the declaration of {}", s.name("x")),
                    Beside::To => "the declaration to convert it to".to_string(),
                };
                changes_to(name, &self.made, other, &other_name, s)
            }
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

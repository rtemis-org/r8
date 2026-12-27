//! The declared columns of a read and of a report, which
//! `rtemis_r8::declared` derives from a table type or from a table's
//! descriptor, and the columns of a table type as R lists them.

use std::collections::HashMap;
use std::sync::Arc;

use extendr_api::Result;
use extendr_api::prelude::*;
use rtemis_r8::compiled::Snapshot;
use rtemis_r8::declared::{DeclaredColumn, of_columns};
use rtemis_r8::ir::{ColumnDef, FieldType, TypeDef};
use rtemis_r8::name::QualifiedName;
use rtemis_r8::r8d::Descriptor;
use rtemis_r8::rules::TypeLookup;

/// What declares the columns of a table.
pub(super) enum Declaring {
    /// Nothing: every column is read by the arguments of the call.
    Nothing,
    /// A registered table type.
    Registered(Arc<Snapshot>, QualifiedName),
    /// A `type_table()`.
    Stated(FieldType),
    /// A table's descriptor.
    Descriptor(ExternalPtr<Descriptor>),
}

impl Declaring {
    /// What declares the columns in `x`, which R's `declared_columns()` or
    /// `.descriptor_type()` gives: its member `descriptor` or its member
    /// `type`; `NULL` declares nothing.
    pub(super) fn of(x: &Robj) -> Declaring {
        let descriptor = crate::rview::element(x, "descriptor");
        match ExternalPtr::try_from(&descriptor) {
            Ok(d) => Declaring::Descriptor(d),
            Err(_) => Declaring::of_type(&crate::rview::element(x, "type")),
        }
    }

    /// The table type `x`, a type object or a field type.
    fn of_type(x: &Robj) -> Declaring {
        match crate::fieldtype::field_type(unsafe { x.get() }) {
            Ok(FieldType::Named { name: q }) => {
                Declaring::Registered(crate::declare::registry().snapshot(), q)
            }
            Ok(t) => Declaring::Stated(t),
            Err(_) => Declaring::Nothing,
        }
    }

    /// The columns of a table type and whether a table has others; none for a
    /// descriptor.
    fn table(&self) -> (&[ColumnDef], bool) {
        match self {
            Declaring::Registered(types, q) => match types.find(q) {
                Some(TypeDef::Table(t)) => (&t.columns, t.open),
                _ => (&[], false),
            },
            Declaring::Stated(FieldType::Table { columns, open, .. }) => (columns, *open),
            _ => (&[], false),
        }
    }

    /// The declared columns, in their order.
    pub(super) fn columns(&self) -> Vec<DeclaredColumn<'_>> {
        match self {
            Declaring::Descriptor(d) => d.declared_columns(),
            _ => of_columns(self.table().0).collect(),
        }
    }

    /// The declared columns by name.
    pub(super) fn by_name(&self) -> HashMap<&str, DeclaredColumn<'_>> {
        self.columns().into_iter().map(|c| (c.name, c)).collect()
    }
}

/// The columns as R lists them, a vector for each variable: `name`, `kind`
/// ([`DeclaredColumn::kind_name()`]), `optional`, `required`, the list
/// `levels`, `ordered`, `zone`, `""` for none, `sensitive`, and `unique`.
pub(crate) fn columns_to_r(columns: &[DeclaredColumn<'_>]) -> List {
    let texts = |f: &dyn Fn(&DeclaredColumn<'_>) -> String| -> Vec<String> {
        columns.iter().map(f).collect()
    };
    let flags =
        |f: &dyn Fn(&DeclaredColumn<'_>) -> bool| -> Vec<bool> { columns.iter().map(f).collect() };
    let levels = columns
        .iter()
        .map(|c| Robj::from(Strings::from_values(c.levels.iter())));
    list!(
        name = texts(&|c| c.name.to_string()),
        kind = texts(&|c| c.kind_name().to_string()),
        optional = flags(&|c| c.optional),
        required = flags(&|c| c.required),
        levels = List::from_values(levels),
        ordered = flags(&|c| c.ordered()),
        zone = texts(&|c| c.zone.unwrap_or_default().to_string()),
        sensitive = flags(&|c| c.sensitive),
        unique = flags(&|c| c.unique)
    )
}

/// The columns of a table type as `.table_type()` gives them.
///
/// @param type A registered R8 table type, or a `type_table()`.
/// @return `list(columns, types, facts, open)`: `columns` a list of vectors of
///   one length, `types` the field types by name, and `facts` the `unit`, the
///   `description`, and `sensitive`, `TRUE`, of each column that states one, by name.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_table_type_columns(r#type: Robj) -> Result<List> {
    let declaring = Declaring::of_type(&r#type);
    let columns = declaring.columns();
    let types = columns
        .iter()
        .map(|c| (c.name, crate::fieldtype::field_type_list(c.ty)));
    let facts: Vec<(&str, Robj)> = columns
        .iter()
        .filter_map(|c| {
            let stated = [
                ("unit", c.unit.map(Robj::from)),
                ("description", c.description.map(Robj::from)),
                ("sensitive", c.sensitive.then(|| Robj::from(true))),
            ];
            let stated: Vec<(&str, Robj)> = (stated.into_iter())
                .filter_map(|(k, v)| Some((k, v?)))
                .collect();
            (!stated.is_empty()).then(|| (c.name, Robj::from(List::from_pairs(stated))))
        })
        .collect();
    Ok(list!(
        columns = columns_to_r(&columns),
        types = List::from_pairs(types),
        facts = List::from_pairs(facts),
        open = declaring.table().1
    ))
}

extendr_module! {
    mod declared;
    fn r8_table_type_columns;
}

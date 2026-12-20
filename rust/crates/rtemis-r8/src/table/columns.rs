//! The columns of a table as `r8columns()` gives them: one row of the table
//! type `R8::Columns` for each column, with its base type, its type, its
//! facts, and whether the table's type declares it.
//!
//! spec: R8/raven#values

use std::borrow::Cow;

use crate::access::{Access, ColumnFacts, Form, column_type};
use crate::ir::{CharacterType, ColumnDef, FieldDef, FieldType, TableDef};
use crate::metadata::{ColumnKind, TableMetadata};
use crate::name::Name;
use crate::name_index::NameIndex;
use crate::rules::TableNotRead;

/// The names of the columns of `R8::Columns`, in their order.
pub const COLUMN_NAMES: [&str; 8] = [
    "name",
    "base_type",
    "type",
    "unit",
    "description",
    "of",
    "source_name",
    "declared",
];

/// The description of each column of `R8::Columns`, in the order of
/// [`COLUMN_NAMES`].
const COLUMN_DESCRIPTIONS: [&str; 8] = [
    "The column's name.",
    "The column's base type: its type without type_option() and without its constraints.",
    "The text of the column's type.",
    "The column's unit.",
    "The column's description.",
    "The column whose original texts the column holds.",
    "The column's name before a cleaning of names.",
    "Whether the table's type declares the column.",
];

/// The description of `R8::Columns`.
pub const DESCRIPTION: &str = "The columns of a table, one row for each.";

/// The columns of `R8::Columns`, in their order, as a closed table type
/// without rules, which a host declares under the name `Columns`: each column
/// may be absent from a value; `base_type` admits the base types alone; and
/// the columns of a unit, a description, `of`, and `source_name` may be missing
/// in a row.
pub fn columns_type() -> FieldType {
    let text = || FieldType::Character(CharacterType::default());
    let columns = std::array::from_fn::<_, 8, _>(|i| {
        let ty = match i {
            1 => FieldType::Character(CharacterType {
                values: Some(ColumnKind::BASE_TYPES.map(Box::<str>::from).into()),
                ..CharacterType::default()
            }),
            3..=6 => FieldType::Option {
                inner: Box::new(text()),
            },
            7 => FieldType::Logical,
            _ => text(),
        };
        let name = Name::column(COLUMN_NAMES[i]).expect("a column name");
        let field = FieldDef {
            description: COLUMN_DESCRIPTIONS[i].into(),
            ..FieldDef::new(name, ty)
        };
        ColumnDef {
            required: false,
            ..ColumnDef::new(field)
        }
    });
    FieldType::Table {
        columns: columns.into(),
        open: false,
        rules: Box::default(),
    }
}

/// A column of a table as a row of `R8::Columns`, after its name. The row
/// borrows its declaration and its facts, so a row copies no text.
#[derive(Debug, Clone, PartialEq)]
pub struct ColumnRow<'a> {
    /// The base type ([`ColumnKind::base_type()`]).
    pub base_type: &'static str,
    /// The declared type of a column that the table's type declares, and the
    /// effective type ([`column_type()`]) of any other.
    pub ty: Cow<'a, FieldType>,
    /// The declaration of a column that the table's type declares.
    pub declared: Option<&'a ColumnDef>,
    /// The facts that the table's metadata holds of any other column.
    pub facts: Option<&'a ColumnFacts>,
}

impl ColumnRow<'_> {
    /// The column's unit, description, `of`, and `source_name`, in the order
    /// of `COLUMN_NAMES[3..7]`: the unit and the non-empty description of its
    /// declaration, or else the facts of the table's metadata.
    pub fn facts(&self) -> [Option<&str>; 4] {
        facts_of(self.declared, self.facts)
    }
}

/// The unit, description, `of`, and `source_name` of a column, in the order of
/// `COLUMN_NAMES[3..7]`: the unit and the description, where it is not empty,
/// of its declaration `declared`, which states no `of` and no `source_name`; or
/// else the facts that the table's metadata holds of it.
fn facts_of<'a>(
    declared: Option<&'a ColumnDef>,
    facts: Option<&'a ColumnFacts>,
) -> [Option<&'a str>; 4] {
    match (declared, facts) {
        (Some(c), _) => {
            let description = Some(&*c.description).filter(|d| !d.is_empty());
            [c.unit.as_deref(), description, None, None]
        }
        (None, Some(f)) => [&f.unit, &f.description, &f.of, &f.source_name].map(|s| s.as_deref()),
        (None, None) => [None; 4],
    }
}

/// Each column `names` of a table of the type `def`, whose metadata is `meta`,
/// that has facts, in their order, after its position: each fact that the
/// column has, after its name in `COLUMN_NAMES`, in the order of
/// [`ColumnRow::facts()`], read without the column's type; a declared column is
/// found by `NameIndex`.
/// spec: R8/raven#values
pub fn column_facts<'m, 'n>(
    def: &'m TableDef,
    names: impl IntoIterator<Item = &'n str>,
    meta: &'m TableMetadata,
) -> impl Iterator<Item = (usize, Vec<(&'static str, &'m str)>)> {
    let index = NameIndex::new(def.columns.len());
    let facts = names.into_iter().enumerate().map(move |(i, name)| {
        let found = index.find(name, |j| def.columns[j].name.as_str()).first();
        let declared = found.map(|j| &def.columns[j]);
        let facts = facts_of(
            declared,
            declared.is_none().then(|| meta.facts(i)).flatten(),
        );
        let names = COLUMN_NAMES[3..7].iter();
        (
            i,
            names
                .zip(facts)
                .filter_map(|(k, v)| Some((*k, v?)))
                .collect(),
        )
    });
    facts.filter(|(_, f): &(usize, Vec<_>)| !f.is_empty())
}

/// The columns `names` of a table of the type `def`, whose metadata is `meta`,
/// as the rows of `R8::Columns`, in their order, each made as it is read
/// ([`column_types()`]). An error is a column whose type does not read, or is
/// of no column type, which a table that R8 has checked never holds.
/// spec: R8/raven#values
pub fn columns<'m, 'n, 'a, A: Access<'a> + Copy>(
    def: &'m TableDef,
    names: impl IntoIterator<Item = &'n str>,
    meta: &'m TableMetadata,
    v: A,
    cells: impl Fn(usize) -> A,
) -> impl Iterator<Item = Result<ColumnRow<'m>, TableNotRead>> {
    column_types(def, names, meta, v, cells)
        .enumerate()
        .map(|(i, t)| {
            let (name, declared, ty) = t?;
            let base_type = ColumnKind::of(&ty)
                .map(ColumnKind::base_type)
                .ok_or_else(|| TableNotRead::NoColumnType(name.to_string()))?;
            let facts = declared.is_none().then(|| meta.facts(i)).flatten();
            Ok(ColumnRow {
                base_type,
                ty,
                declared,
                facts,
            })
        })
}

/// The type of each column `names` of a table of the type `def`, whose
/// metadata is `meta`, in their order, each after its name and its declaration
/// where `def` declares it: the declared type, found by `NameIndex`, or else the effective
/// type ([`column_type()`]), read from `cells(i)`, the column `i` of the table
/// `v`. An error is a column whose type does not read.
/// spec: R8/raven#values
pub fn column_types<'m, 'n, 'a, A: Access<'a> + Copy>(
    def: &'m TableDef,
    names: impl IntoIterator<Item = &'n str>,
    meta: &'m TableMetadata,
    v: A,
    cells: impl Fn(usize) -> A,
) -> impl Iterator<Item = Result<(&'n str, Option<&'m ColumnDef>, Cow<'m, FieldType>), Form>> {
    let index = NameIndex::new(def.columns.len());
    names.into_iter().enumerate().map(move |(i, name)| {
        let found = index.find(name, |j| def.columns[j].name.as_str()).first();
        Ok(match found.map(|j| &def.columns[j]) {
            Some(c) => (name, Some(c), Cow::Borrowed(&c.ty)),
            None => (name, None, column_type(meta, i, name, None, v, cells(i))?),
        })
    })
}

/// The schema of a table of the type `def`, whose metadata is `meta`, of the
/// columns `names` in their order, as `r8schema()` gives it: a closed table
/// type with the rules of `def`, of each column's declaration where `def`
/// declares it, and else of its effective type ([`column_types()`]) with the
/// unit and the description of the metadata's facts. An error is a column
/// whose type does not read, or whose name is no name of a column, which a
/// table that R8 has checked never holds.
/// spec: R8/raven#values
pub fn schema<'n, 'a, A: Access<'a> + Copy>(
    def: &TableDef,
    names: impl IntoIterator<Item = &'n str>,
    meta: &TableMetadata,
    v: A,
    cells: impl Fn(usize) -> A,
) -> Result<FieldType, TableNotRead> {
    let columns = column_types(def, names, meta, v, cells)
        .enumerate()
        .map(|(i, t)| {
            let (name, declared, ty) = t?;
            if let Some(c) = declared {
                return Ok(c.clone());
            }
            let column = Name::column(name)
                .map_err(|_| Form::new("column_name", crate::name::column_name_text(name)))?;
            let facts = meta.facts(i);
            let text = |f: fn(&ColumnFacts) -> &Option<String>| facts.and_then(|x| f(x).clone());
            Ok(ColumnDef::new(FieldDef {
                description: text(|f| &f.description).unwrap_or_default().into(),
                unit: text(|f| &f.unit).map(String::into_boxed_str),
                ..FieldDef::new(column, ty.into_owned())
            }))
        })
        .collect::<Result<Box<[ColumnDef]>, Form>>()?;
    Ok(FieldType::Table {
        columns,
        open: false,
        rules: def.rules.clone().into(),
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn columns_type_lists_the_columns_in_order_each_optional() {
        let FieldType::Table {
            columns,
            open,
            rules,
        } = columns_type()
        else {
            panic!("a table type");
        };
        assert!(!open && rules.is_empty());
        let names: Vec<&str> = columns.iter().map(|c| c.name.as_str()).collect();
        assert_eq!(names, COLUMN_NAMES);
        assert!(
            columns
                .iter()
                .all(|c| !c.required && !c.description.is_empty())
        );
        assert!(matches!(columns[3].ty, FieldType::Option { .. }));
        assert_eq!(columns[7].ty, FieldType::Logical);
        let FieldType::Character(t) = &columns[1].ty else {
            panic!("a character type");
        };
        assert_eq!(t.values.as_ref().map(|v| v.len()), Some(8));
    }

    #[test]
    fn a_declared_column_reads_its_declaration_and_an_extra_one_its_metadata() {
        use crate::ir::literal::LiteralRef;
        let double = || FieldType::Double(Default::default());
        let id = ColumnDef::new(FieldDef {
            description: "The visit.".into(),
            unit: Some("1".into()),
            ..FieldDef::new(Name::column("id").expect("a name"), double())
        });
        let def = TableDef {
            name: Name::new("T").expect("a name"),
            description: String::new(),
            version: 1,
            columns: vec![id],
            open: true,
            rules: Vec::new(),
            extensions: Default::default(),
        };
        let kg = ColumnFacts {
            unit: Some("kg".into()),
            ..ColumnFacts::default()
        };
        let mut b = TableMetadata::builder(3);
        b.push(None, ColumnFacts::default());
        b.push(Some(FieldType::Logical), kg);
        b.push(None, ColumnFacts::default());
        let meta = b.finish();
        let (v, cells) = (LiteralRef::Omitted, |_| LiteralRef::Omitted);
        let rows: Vec<ColumnRow> = columns(&def, ["id", "w"], &meta, v, cells)
            .collect::<Result<_, _>>()
            .expect("rows");
        assert_eq!(
            (rows[0].base_type, &*rows[0].ty, rows[0].declared.is_some()),
            ("double", &double(), true)
        );
        assert_eq!(rows[0].facts(), [Some("1"), Some("The visit."), None, None]);
        assert_eq!(
            (rows[1].base_type, &*rows[1].ty, rows[1].declared.is_some()),
            ("logical", &FieldType::Logical, false)
        );
        assert_eq!(rows[1].facts(), [Some("kg"), None, None, None]);
        // The facts alone read no cells, so the column `x` gives none.
        let facts: Vec<_> = column_facts(&def, ["id", "w", "x"], &meta).collect();
        let id = vec![("unit", "1"), ("description", "The visit.")];
        assert_eq!(facts, [(0, id), (1, vec![("unit", "kg")])]);
        // An extra column whose type the metadata does not store reads its
        // cells, which a literal does not hold.
        let unread: Result<Vec<_>, _> = columns(&def, ["id", "w", "x"], &meta, v, cells).collect();
        assert!(matches!(unread, Err(TableNotRead::Form(_))));
        // The schema: the declaration of `id`, and `w` of its stored type with
        // its unit, closed, with the rules of the type.
        let FieldType::Table {
            columns: got,
            open,
            rules,
        } = schema(&def, ["id", "w"], &meta, v, cells).expect("a schema")
        else {
            panic!("a table type");
        };
        assert!(!open && rules.is_empty());
        assert_eq!(got[0], def.columns[0]);
        let w = ColumnDef::new(FieldDef {
            unit: Some("kg".into()),
            ..FieldDef::new(Name::column("w").expect("a name"), FieldType::Logical)
        });
        assert_eq!(got[1], w);
        let unread = schema(&def, ["id", "w", "x"], &meta, v, cells);
        assert!(matches!(unread, Err(TableNotRead::Form(_))));
        let mut b = TableMetadata::builder(1);
        b.push(Some(FieldType::Logical), ColumnFacts::default());
        let named = schema(&def, ["$w"], &b.finish(), v, cells);
        assert!(matches!(named, Err(TableNotRead::Form(f)) if f.code == "column_name"));
    }
}

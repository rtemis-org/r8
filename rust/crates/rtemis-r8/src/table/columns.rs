//! The columns of a table as `r8columns()` gives them: one row of the table
//! type `R8::Columns` for each column, with its base type, its type, its
//! facts, and whether the table's type declares it.

use std::borrow::Cow;

use crate::access::{Access, ColumnFacts, Form, column_type};
use crate::ir::{ColumnDef, FieldDef, FieldType, TableDef};
use crate::metadata::{ColumnKind, TableMetadata};
use crate::name::Name;
use crate::name_index::NameIndex;
use crate::rules::TableNotRead;
use crate::table::facts::{Fact, MARKED};

/// The names of the columns of `R8::Columns`, in their order.
pub const COLUMN_NAMES: [&str; 10] = [
    "name",
    "base_type",
    "type",
    "unit",
    "description",
    "of",
    "source_name",
    "sensitive",
    "unique",
    "declared",
];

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
    /// Whether the column is unique, by its declaration, or else by the mark of the
    /// table's metadata.
    pub unique: bool,
}

impl ColumnRow<'_> {
    /// The column's unit, description, `of`, and `source_name`, in the order
    /// of `COLUMN_NAMES[3..7]`: the unit and the non-empty description of its
    /// declaration, or else the facts of the table's metadata.
    pub fn facts(&self) -> [Option<&str>; 4] {
        facts_of(self.declared, self.facts)
    }

    /// Whether the column is sensitive, by its declaration, or else by the table's
    /// metadata.
    pub fn is_sensitive(&self) -> bool {
        is_sensitive(self.declared, self.facts)
    }
}

/// Whether a column is sensitive, by its declaration `declared`, or else by the facts
/// that the table's metadata holds of it.
fn is_sensitive(declared: Option<&ColumnDef>, facts: Option<&ColumnFacts>) -> bool {
    match declared {
        Some(c) => c.sensitive,
        None => facts.is_some_and(|f| f.sensitive),
    }
}

/// Whether the column at `i` is unique, by its declaration `declared`, or else by the
/// mark of the table's metadata `meta`.
fn is_unique(declared: Option<&ColumnDef>, meta: &TableMetadata, i: usize) -> bool {
    declared.map_or_else(|| meta.is_unique(i), |c| c.unique)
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
/// column has, before its text ([`Fact::of()`]), in the order of [`Fact::ALL`],
/// read without the column's type; a declared column is found by `NameIndex`. The
/// mark `unique` is left out, since it holds of the rows of the table and not of a
/// table made with these facts.
pub fn column_facts<'m, 'n>(
    def: &'m TableDef,
    names: impl IntoIterator<Item = &'n str>,
    meta: &'m TableMetadata,
) -> impl Iterator<Item = (usize, Vec<(Fact, &'m str)>)> {
    let index = NameIndex::new(def.columns.len());
    let facts = names.into_iter().enumerate().map(move |(i, name)| {
        let found = index.find(name, |j| def.columns[j].name.as_str()).first();
        let declared = found.map(|j| &def.columns[j]);
        let held = declared.is_none().then(|| meta.facts(i)).flatten();
        let [unit, description, of, source_name] = facts_of(declared, held);
        let mark = is_sensitive(declared, held).then_some(MARKED);
        let texts = [unit, description, of, source_name, mark];
        let facts = Fact::ALL.into_iter().zip(texts);
        (i, facts.filter_map(|(k, v)| Some((k, v?))).collect())
    });
    facts.filter(|(_, f): &(usize, Vec<_>)| !f.is_empty())
}

/// The columns `names` of a table of the type `def`, whose metadata is `meta`,
/// as the rows of `R8::Columns`, in their order, each made as it is read
/// ([`column_types()`]). An error is a column whose type does not read, or is
/// of no column type, which a table that R8 has checked never holds.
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
                unique: is_unique(declared, meta, i),
            })
        })
}

/// The type of each column `names` of a table of the type `def`, whose
/// metadata is `meta`, in their order, each after its name and its declaration
/// where `def` declares it: the declared type, found by `NameIndex`, or else the effective
/// type ([`column_type()`]), read from `cells(i)`, the column `i` of the table
/// `v`. An error is a column whose type does not read.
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
/// unit, the description, and the marks of the metadata. An error is
/// a column whose type does not read, or whose name is no name of a column,
/// which a table that R8 has checked never holds.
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
            Ok(ColumnDef {
                unique: meta.is_unique(i),
                ..ColumnDef::new(FieldDef {
                    description: text(|f| &f.description).unwrap_or_default().into(),
                    unit: text(|f| &f.unit).map(String::into_boxed_str),
                    sensitive: meta.is_sensitive(i),
                    ..FieldDef::new(column, ty.into_owned())
                })
            })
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
        let id = vec![(Fact::Unit, "1"), (Fact::Description, "The visit.")];
        assert_eq!(facts, [(0, id), (1, vec![(Fact::Unit, "kg")])]);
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
        // A column that the metadata marks as sensitive is sensitive in the schema.
        let marked = ColumnFacts {
            sensitive: true,
            ..ColumnFacts::default()
        };
        let mut b = TableMetadata::builder(2);
        b.push(None, ColumnFacts::default());
        b.push(Some(FieldType::Logical), marked);
        let marked = b.finish().with_unique(|i| i == 1);
        let facts = column_facts(&def, ["id", "w"], &marked).nth(1);
        assert_eq!(facts, Some((1, vec![(Fact::Sensitive, MARKED)])));
        let unique = columns(&def, ["id", "w"], &marked, v, cells).map(|r| r.unwrap().unique);
        assert_eq!(unique.collect::<Vec<_>>(), [false, true]);
        let of_marked = schema(&def, ["id", "w"], &marked, v, cells).expect("a schema");
        let FieldType::Table { columns: got, .. } = of_marked else {
            panic!("a table type");
        };
        assert_eq!([got[0].sensitive, got[1].sensitive], [false, true]);
        assert_eq!([got[0].unique, got[1].unique], [false, true]);
        let unread = schema(&def, ["id", "w", "x"], &meta, v, cells);
        assert!(matches!(unread, Err(TableNotRead::Form(_))));
        let mut b = TableMetadata::builder(1);
        b.push(Some(FieldType::Logical), ColumnFacts::default());
        let named = schema(&def, ["$w"], &b.finish(), v, cells);
        assert!(matches!(named, Err(TableNotRead::Form(f)) if f.code == "column_name"));
    }
}

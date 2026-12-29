//! A table of a text column, or of integers in its place, and a column of
//! doubles, as the core's operations read it ([`Access`]), and the core's
//! operations over it.

use std::borrow::Cow;

use rtemis_r8::access::{Access, Dense, Factor, Form, Read, SemiNode, Sparse, Table, Unnamed};
use rtemis_r8::hash::{HashOptions, content_hash};
use rtemis_r8::ir::{Column, EnumDef, FieldType, IrDocument, Logic, TableDef, TypeDef};
use rtemis_r8::memory::MemoryLimit;
use rtemis_r8::metadata::ColumnKind;
use rtemis_r8::name::QualifiedName;
use rtemis_r8::rules::calc::{Data, NoFunctions, compute};
use rtemis_r8::rules::key_cells::key_columns;
use rtemis_r8::rules::{DocumentSet, NoLookup, RowRule, TypeLookup};
use rtemis_r8::table::join::{How, Join, join};
use rtemis_r8::table::sort::order_rows;
use serde_json::{Value, json};

use crate::layouts::{Layout, MISSING};

/// The key column of a table.
pub enum Key<'a, L> {
    /// Texts in a layout.
    Texts(&'a L),
    /// Integers that stand for the texts: their ranks or their codes.
    Integers(&'a [i32]),
}

impl<L> Clone for Key<'_, L> {
    fn clone(&self) -> Self {
        *self
    }
}
impl<L> Copy for Key<'_, L> {}

/// The table, one of its columns, a cell, or a member it does not hold.
pub enum Node<'a, L> {
    /// The table: its key `k` and its doubles `v`.
    Table(Key<'a, L>, &'a [f64]),
    Texts(&'a L),
    Integers(&'a [i32]),
    Doubles(&'a [f64]),
    Text(&'a str),
    Integer(i32),
    Double(f64),
    Absent,
}

impl<L> Clone for Node<'_, L> {
    fn clone(&self) -> Self {
        *self
    }
}
impl<L> Copy for Node<'_, L> {}

fn refused<T>() -> Read<T> {
    Err(Form::new(
        "bench_unread",
        "the table holds texts and numbers",
    ))
}

impl<'a, L: Layout> Access<'a> for Node<'a, L> {
    const POSITION_BASE: i64 = 0;

    fn is_absent(self) -> bool {
        matches!(self, Node::Absent)
    }
    fn is_omitted(self) -> bool {
        matches!(self, Node::Absent)
    }
    fn logical(self) -> Read<bool> {
        refused()
    }
    fn integer(self) -> Read<i64> {
        match self {
            Node::Integer(x) => Ok(i64::from(x)),
            _ => refused(),
        }
    }
    fn double(self) -> Read<f64> {
        match self {
            Node::Double(x) => Ok(x),
            _ => refused(),
        }
    }
    fn character(self) -> Read<Cow<'a, str>> {
        match self {
            Node::Text(t) => Ok(Cow::Borrowed(t)),
            _ => refused(),
        }
    }
    fn date(self) -> Read<i64> {
        refused()
    }
    fn datetime(self) -> Read<i64> {
        refused()
    }
    fn civil_datetime(self) -> Read<i64> {
        refused()
    }
    fn raw(self) -> Read<()> {
        refused()
    }
    fn bytes(self) -> Read<Cow<'a, [u8]>> {
        refused()
    }
    fn semi_structured(self) -> Read<SemiNode<'a, Self>> {
        refused()
    }
    fn host_class(self, _: &str, _: &str, _: Option<&str>) -> Read<()> {
        refused()
    }
    fn vec(self, _: &FieldType) -> Read<usize> {
        match self {
            Node::Texts(x) => Ok(x.len()),
            Node::Integers(x) => Ok(x.len()),
            Node::Doubles(x) => Ok(x.len()),
            _ => refused(),
        }
    }
    fn item(self, i: usize) -> Self {
        match self {
            Node::Texts(x) => x.get(i).map_or(Node::Absent, Node::Text),
            Node::Integers(x) if x[i] != MISSING => Node::Integer(x[i]),
            Node::Doubles(x) => Node::Double(x[i]),
            _ => Node::Absent,
        }
    }
    fn f64_slice(self) -> Option<&'a [f64]> {
        match self {
            Node::Doubles(x) => Some(x),
            _ => None,
        }
    }
    fn i32_slice(self) -> Option<&'a [i32]> {
        match self {
            Node::Integers(x) => Some(x),
            _ => None,
        }
    }
    fn text_keys(self, start: usize, out: &mut [usize]) -> bool {
        matches!(self, Node::Texts(x) if x.keys(start, out))
    }
    fn shared_text_keys(self, start: usize, out: &mut [usize]) -> bool {
        matches!(self, Node::Texts(x) if x.shared_keys(start, out))
    }
    fn each_character_in(
        self,
        start: usize,
        end: usize,
        mut f: impl FnMut(usize, Read<Option<Cow<'a, str>>>),
    ) {
        if let Node::Texts(x) = self {
            (start..end).for_each(|i| f(i, Ok(x.get(i).map(Cow::Borrowed))));
        }
    }
    fn map(self, _: &FieldType, _: bool) -> Read<usize> {
        refused()
    }
    fn each_entry(
        self,
        _: &FieldType,
        _: bool,
        _: impl FnMut(usize, Read<(Cow<'a, str>, Self)>),
    ) {
    }
    fn factor(self, _: Option<&[Box<str>]>, _: bool) -> Read<Factor<'a, Self>> {
        refused()
    }
    fn dense(self, _: &FieldType) -> Read<Dense<Self>> {
        refused()
    }
    fn sparse(self, _: &FieldType) -> Read<Sparse<Self>> {
        refused()
    }
    fn table<C: Column>(self, _: &[C], _: bool) -> Read<Table<'a, Self>> {
        let Node::Table(_, v) = self else {
            return refused();
        };
        let columns = ["k", "v"].map(|n| (Cow::Borrowed(n), self.member(n)));
        Ok(Table::new(v.len() as u64, columns.into(), Vec::new()))
    }
    fn column_kind(self, _: &str, cells: Self) -> Read<ColumnKind> {
        match cells {
            Node::Texts(_) => Ok(ColumnKind::Character),
            Node::Integers(_) => Ok(ColumnKind::Integer),
            Node::Doubles(_) => Ok(ColumnKind::Double),
            _ => refused(),
        }
    }
    fn row(self, _: usize) -> Self {
        Node::Absent
    }
    fn record(self, _: &QualifiedName) -> Read<()> {
        refused()
    }
    fn member(self, name: &str) -> Self {
        match (self, name) {
            (Node::Table(Key::Texts(k), _), "k") => Node::Texts(k),
            (Node::Table(Key::Integers(k), _), "k") => Node::Integers(k),
            (Node::Table(_, v), "v") => Node::Doubles(v),
            _ => Node::Absent,
        }
    }
    fn members(self) -> Vec<Cow<'a, str>> {
        vec!["k".into(), "v".into()]
    }
    fn variant(self, _: &QualifiedName, _: &EnumDef) -> Read<Cow<'a, str>> {
        refused()
    }
    fn value_type_name(self) -> Result<(QualifiedName, Option<String>), Unnamed> {
        Err(Unnamed::NotValue("a table of the benchmark".into()))
    }
    fn implementor(
        self,
        _: &QualifiedName,
        _: &dyn TypeLookup,
    ) -> Result<(QualifiedName, Option<String>), Unnamed> {
        Err(Unnamed::NotValue("a table of the benchmark".into()))
    }
}

/// The types of the two tables, and the core's operations over them.
pub struct Core {
    docs: DocumentSet,
    texts: TableDef,
    integers: TableDef,
    summary: [Logic; 2],
}

fn logic(v: Value) -> Logic {
    Logic::from_value(&v).expect("an expression")
}

impl Core {
    pub fn new() -> Core {
        let table = |name: &str, kind: &str| {
            json!({
                "kind": "table", "name": name, "description": "", "version": 1,
                "columns": [
                    {"name": "k", "description": "",
                     "type": {"kind": kind, "allow_missing": true}},
                    {"name": "v", "description": "", "type": {"kind": "double"}}
                ]
            })
        };
        let ir = json!({
            "$ir": 1, "namespace": "bench",
            "types": [table("Texts", "character"), table("Integers", "integer")]
        });
        let doc = IrDocument::from_json(&ir.to_string(), &NoLookup).expect("the types");
        let docs = DocumentSet::from(vec![doc]);
        let def = |name: &str| match docs.find(&QualifiedName::parse(name).expect("a name")) {
            Some(TypeDef::Table(t)) => (**t).clone(),
            _ => panic!("a table"),
        };
        Core {
            texts: def("bench::Texts"),
            integers: def("bench::Integers"),
            summary: [json!({"sum": [{"val": ["v"]}]}), json!({"n": []})].map(logic),
            docs,
        }
    }

    fn def<L>(&self, k: Key<'_, L>) -> &TableDef {
        match k {
            Key::Texts(_) => &self.texts,
            Key::Integers(_) => &self.integers,
        }
    }

    /// The condition `condition` over the texts.
    pub fn condition(&self, condition: Value) -> RowRule {
        let l = logic(condition);
        RowRule::filter(&l, &self.texts.columns.as_slice(), &NoLookup).expect("a condition")
    }

    /// The rows where the condition holds.
    pub fn choose<L: Layout>(&self, x: &L, v: &[f64], rule: &RowRule) -> Vec<u32> {
        let rows = rule.choose(Node::Table(Key::Texts(x), v), v.len(), false);
        rows.expect("the rows evaluate").expect("no row errs").rows
    }

    /// The rows in the order of the key.
    pub fn sort<L: Layout>(&self, k: Key<'_, L>, v: &[f64], threads: usize) -> Vec<u32> {
        let keys = key_columns(Node::Table(k, v), self.def(k), &["k"]).expect("the key");
        order_rows(&keys, &[false], threads).expect("the memory of the order")
    }

    /// The rows of `x` and of `y` of their inner join by the key.
    pub fn join<L: Layout>(
        &self,
        x: (Key<'_, L>, &[f64]),
        y: (Key<'_, L>, &[f64]),
        threads: usize,
    ) -> (Vec<u32>, Vec<u32>) {
        let call = Join::default()
            .by(&["k"])
            .how(How::Inner)
            .suffix_y("_y")
            .memory_limit(MemoryLimit::Unlimited)
            .threads(threads);
        let (dx, dy) = (self.def(x.0), self.def(y.0));
        let j = join(Node::Table(x.0, x.1), dx, Node::Table(y.0, y.1), dy, &call);
        let j = j.expect("the tables join");
        let x_rows = j.x_rows.expect("rows of `x` match none");
        (x_rows, j.y_rows.expect("an inner join takes `y`"))
    }

    /// The first row, the sum, and the count of each group of the key.
    pub fn summarize<L: Layout>(
        &self,
        k: Key<'_, L>,
        v: &[f64],
        threads: usize,
    ) -> (Vec<u32>, Vec<Data>) {
        let out = compute(
            Node::Table(k, v),
            self.def(k),
            &["k"],
            &self.summary.each_ref(),
            &[],
            &self.docs,
            &NoFunctions,
            true,
            threads,
        )
        .expect("the summary computes");
        let columns = out
            .columns
            .into_iter()
            .map(|c| c.data.expect("the core holds it"));
        (
            out.groups.expect("the groups").first.clone(),
            columns.collect(),
        )
    }

    /// The content hash of the table.
    pub fn hash<L: Layout>(&self, k: &L, v: &[f64], threads: usize) -> String {
        let options = HashOptions {
            threads,
            ..HashOptions::default()
        };
        let q = QualifiedName::parse("bench::Texts").expect("a name");
        content_hash(Node::Table(Key::Texts(k), v), &q, &self.docs, &options)
            .expect("a hash of no sensitive content")
    }

    /// The bytes of the table as a `.r8d` file.
    pub fn file<L: Layout>(&self, k: &L, v: &[f64]) -> Vec<u8> {
        let q = QualifiedName::parse("bench::Texts").expect("a name");
        let table = Node::Table(Key::Texts(k), v);
        rtemis_r8::r8d::write(Vec::new(), table, &q, &self.docs).expect("the file writes")
    }
}

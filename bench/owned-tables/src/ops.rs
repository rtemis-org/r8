//! The operations of the tier `quick` of `bench/tables/scenarios.R` over the
//! table of the core, each a function of the inputs that gives the table that
//! the call of R8 in R gives.

use std::borrow::Cow;

use rtemis_r8::access::{Access, column_type};
use rtemis_r8::ir::{FieldType, Logic};
use rtemis_r8::memory::{Budget, MemoryLimit};
use rtemis_r8::problem::RSyntax;
use rtemis_r8::rules::calc::{self, Data, NoFunctions, Outcome, Output, compute_into};
use rtemis_r8::rules::choose_rows;
use rtemis_r8::rules::key_cells::key_columns;
use rtemis_r8::table::assign::{AssignCall, GivenColumn, assign};
use rtemis_r8::table::extract::{ExtractCall, Rows, extract};
use rtemis_r8::table::owned::{OwnedColumn, OwnedTable, OwnedView, TypedTable};
use rtemis_r8::table::rename::rename;
use rtemis_r8::table::sort::order_rows;
use rtemis_r8::table::summary::{Computed, Summary};
use serde_json::{Value, json};

use crate::read::Typed;

/// The inputs of the operations: the table, the tables that a bind takes, the
/// rows of an index, the doubles that a write takes, and the number of threads.
pub struct Inputs {
    pub t: Typed,
    pub parts: Vec<(usize, Vec<OwnedTable>)>,
    pub rows: Vec<u32>,
    pub z: OwnedColumn,
    pub threads: usize,
}

fn logic(v: Value) -> Logic {
    Logic::from_value(&v).expect("an expression")
}

fn budget(call: &'static str) -> Budget<'static> {
    Budget::new(call, MemoryLimit::default())
}

/// The buffers of the computed columns of doubles, which the core writes
/// straight, as it writes R's vectors: a column without one is evaluated by
/// blocks and copied.
struct Buffers(Vec<Option<Vec<f64>>>);

impl Output for Buffers {
    fn doubles(&mut self, at: usize, n: usize) -> Option<&mut [f64]> {
        Some(self.0[at].insert(vec![0.0; n]))
    }
}

/// The columns that `exprs` compute, of every row or of each group of `by`.
fn computed(t: &Typed, by: &[&str], exprs: &[&Logic], summary: bool, threads: usize) -> Outcome {
    let mut out = Buffers(vec![None; exprs.len()]);
    let (v, types) = (OwnedView::new(&t.x), vec![None; exprs.len()]);
    let functions = &NoFunctions;
    let made = compute_into(
        v, &t.def, by, exprs, &types, &t.docs, functions, summary, threads, &mut out, None,
    );
    let mut made = made.expect("the columns compute");
    for (c, cells) in made.columns.iter_mut().zip(out.0) {
        c.data = cells.map(Data::Double).or(c.data.take());
    }
    made
}

impl Inputs {
    /// The columns `at` and the rows `rows` of the table, as `call` gives them.
    fn extracted(&self, at: &[usize], rows: Rows<'_>, call: ExtractCall) -> OwnedTable {
        let Typed { x, ty, def, docs } = &self.t;
        let e = extract(
            def,
            ty,
            docs,
            x.metadata(),
            &|name| x.names().find(name).first(),
            &|i| Cow::Borrowed(x.names().get(i)),
            at,
            rows,
            call,
        )
        .expect("the columns are the table's");
        let budget = budget(call.function());
        OwnedTable::from_extract(&self.t.typed(), e, rows, &budget, self.threads)
            .expect("its memory")
    }

    fn every(&self) -> Vec<usize> {
        (0..self.t.x.names().len()).collect()
    }

    /// The rows where `d1 < q`: `r8filter(x, rule(d1 < q))`.
    pub fn filter(&self, q: f64) -> OwnedTable {
        let Typed { x, def, docs, .. } = &self.t;
        let rule = logic(json!({"<": [{"val": ["d1"]}, q]}));
        let chosen = choose_rows(OwnedView::new(x), def, &rule, docs).expect("the rule evaluates");
        self.extracted(&self.every(), Rows::Once(&chosen.rows), ExtractCall::Filter)
    }

    /// The rows of the index: `x[p, ]`.
    pub fn index(&self) -> OwnedTable {
        self.extracted(&self.every(), Rows::At(&self.rows), ExtractCall::Index)
    }

    /// Every second column: `r8select(x, columns)`.
    pub fn select(&self) -> OwnedTable {
        let at: Vec<usize> = self.every().into_iter().step_by(2).collect();
        self.extracted(&at, Rows::Every, ExtractCall::Select)
    }

    /// The descending order of the keys `by`: `r8sort(x, by, descending = by)`.
    pub fn sort(&self, by: &[&str]) -> OwnedTable {
        let keys = key_columns(OwnedView::new(&self.t.x), &self.t.def, by).expect("the keys");
        let rows = order_rows(&keys, &vec![true; by.len()], self.threads);
        self.extracted(&self.every(), Rows::Once(&rows), ExtractCall::Sort)
    }

    /// The bind of the table's rows in `k` tables: `do.call(rbind, tables)`.
    pub fn bind(&self, k: usize) -> OwnedTable {
        let (_, parts) = self.parts.iter().find(|p| p.0 == k).expect("the parts");
        let docs = &self.t.docs;
        let parts = parts.iter().map(|p| TypedTable::new(p, docs, &RSyntax));
        let parts: Vec<_> = parts
            .collect::<Result<_, _>>()
            .expect("the registered type");
        let budget = budget("R8::bind");
        OwnedTable::from_bind(&parts, &budget, self.threads, &RSyntax).expect("tables that bind")
    }

    /// The table with the column `name` written as `given` describes it.
    fn assigned(&self, given: GivenColumn<'_>, cells: OwnedColumn, call: AssignCall) -> OwnedTable {
        let Typed { x, ty, def, .. } = &self.t;
        let (meta, name) = (x.metadata(), given.name);
        let a = assign(
            def,
            ty,
            meta,
            &|n| x.names().find(n).first(),
            &|i| Cow::Borrowed(x.names().get(i)),
            &|i| self.held(i),
            &[given],
            true,
            true,
            call,
        )
        .expect("a column that the table takes");
        let budget = budget("R8::set");
        let made = OwnedTable::from_assign(&self.t.typed(), a, &[(name, cells)], &budget);
        made.expect("cells that the column takes").0
    }

    /// The type of the column `i`.
    fn held(&self, i: usize) -> Option<FieldType> {
        let Typed { x, def, .. } = &self.t;
        let v = OwnedView::new(x);
        let name = x.names().get(i);
        let cells = v.table(&def.columns, def.open).ok()?.columns[i].1;
        let declared = def.columns.iter().find(|c| c.name.as_str() == name);
        let held = column_type(x.metadata(), i, name, declared.map(|c| &c.ty), v, cells);
        held.ok().map(Cow::into_owned)
    }

    /// `d1 * d1 + 1` as the column `z`: `r8set(x, calcs(z = d1 * d1 + 1))`.
    pub fn calc(&self) -> OwnedTable {
        let d1 = json!({"val": ["d1"]});
        let expr = logic(json!({"+": [{"*": [d1, d1]}, 1.0]}));
        let mut out = computed(&self.t, &[], &[&expr], false, self.threads);
        let c = out.columns.remove(0);
        let given = GivenColumn {
            name: "z",
            computed_type: Some(c.column_type(None)),
            ..GivenColumn::default()
        };
        let cells = OwnedColumn::from_computed(c, "z", None, false).expect("a column");
        self.assigned(
            given,
            cells,
            AssignCall::Set {
                facts: None,
                statements: &[],
            },
        )
    }

    /// The rows and the mean of `d1` by `s1`:
    /// `r8summarize(x, calcs(n = n(), m = mean(d1, na.rm = TRUE)), by = "s1")`.
    pub fn summarize(&self) -> OwnedTable {
        let Typed { x, def, .. } = &self.t;
        let mean = json!({"mean": [{"na_rm": [{"val": ["d1"]}]}]});
        let exprs = [json!({"n": []}), mean].map(logic);
        let v = OwnedView::new(x);
        let by = ["s1"];
        let out = computed(&self.t, &by, &exprs.each_ref(), true, self.threads);
        let names = ["n", "m"];
        let described = |(name, c): (&'static str, &calc::Computed)| Computed {
            name,
            from: None,
            ty: c.column_type(None),
            stated: false,
            unit: c.unit.clone(),
        };
        let computed = names.into_iter().zip(&out.columns).map(described);
        let at = |keys: &[&str]| keys.iter().map(|k| x.names().find(k).first()).collect();
        let summary = Summary::of(v, def, x.metadata(), &at, &by, computed);
        let columns = names.into_iter().zip(out.columns);
        let columns = columns.map(|(n, c)| OwnedColumn::from_computed(c, n, None, false));
        let columns = columns.collect::<Result<_, _>>().expect("columns");
        let first = &out.groups.expect("the groups").first;
        let budget = budget("R8::summarize");
        OwnedTable::from_summary(x, summary, first, columns, &budget, self.threads)
            .expect("its memory")
    }

    /// The doubles `z` as the column `d1`: `x$d1 <- z`. No rule is checked.
    pub fn write_column(&self) -> OwnedTable {
        let given = GivenColumn {
            name: "d1",
            ..GivenColumn::default()
        };
        self.assigned(given, self.z.clone(), AssignCall::Write)
    }

    /// `value` as the first cell of `d1`: `x[1, "d1"] <- value`. No rule is
    /// checked.
    pub fn write_cell(&self, value: f64) -> OwnedTable {
        let i = self.t.x.names().find("d1").first().expect("the column d1");
        let ty = self.held(i).expect("its type");
        let (rows, budget) = ([0], budget("R8::set"));
        let (cells, _) = self.t.x.columns()[i]
            .with_cells(
                &rows,
                &OwnedColumn::Double(vec![value].into()),
                "d1",
                &ty,
                false,
                &budget,
            )
            .expect("a double");
        let given = GivenColumn {
            name: "d1",
            ..GivenColumn::default()
        };
        self.assigned(given, cells, AssignCall::WriteCells { rows: &rows })
    }

    /// The column `d1` under another name: `r8rename(x, "d1", "d1_new")`. No
    /// rule is checked.
    pub fn rename(&self) -> OwnedTable {
        let Typed { x, ty, def, .. } = &self.t;
        let from = [x.names().find("d1").first().expect("the column d1") as u32];
        let renamed = rename(
            def,
            ty,
            x.metadata(),
            &|n| x.names().find(n).first(),
            &|i| Cow::Borrowed(x.names().get(i)),
            &from,
            &[Some("d1_new")],
            |_, _| Vec::new(),
        )
        .expect("a name that is free");
        let budget = budget("R8::rename");
        let made = OwnedTable::from_rename(&self.t.typed(), renamed, &from, &["d1_new"], &budget);
        made.expect("columns that keep their storage").0
    }
}

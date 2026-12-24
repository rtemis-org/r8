//! The operations of the tier `quick` of `bench/tables/scenarios.R` over the
//! table of the core, each a function of the inputs that gives the table that
//! the call of R8 in R gives.


use rtemis_r8::ir::Logic;
use rtemis_r8::memory::{Budget, MemoryLimit};
use rtemis_r8::problem::RSyntax;
use rtemis_r8::rules::calc::{self, Data, NoFunctions, Outcome, Output, compute_into};
use rtemis_r8::table::owned::{
    Assignment, OwnedColumn, OwnedTable, OwnedView, Settings, TypedTable, Values,
};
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
    /// The settings of the calls: the built-in limit, and the run's threads.
    fn settings(&self) -> Settings {
        Settings {
            threads: self.threads,
            ..Settings::default()
        }
    }

    /// The rows where `d1 < q`: `r8filter(x, rule(d1 < q))`.
    pub fn filter(&self, q: f64) -> OwnedTable {
        let rule = logic(json!({"<": [{"val": ["d1"]}, q]}));
        let made = self.t.typed().filter(&rule, &self.settings());
        made.expect("the rule evaluates").0
    }

    /// The rows of the index: `x[p, ]`.
    pub fn index(&self) -> OwnedTable {
        let made = self.t.typed().take(&self.rows, &self.settings());
        made.expect("rows of the table").0
    }

    /// Every second column: `r8select(x, columns)`.
    pub fn select(&self) -> OwnedTable {
        let names: Vec<&str> = self.t.x.names().iter().step_by(2).collect();
        let made = self.t.typed().select(&names);
        made.expect("columns of the table").0
    }

    /// The descending order of the keys `by`: `r8sort(x, by, descending = by)`.
    pub fn sort(&self, by: &[&str]) -> OwnedTable {
        let made = self.t.typed().sort(by, by, &self.settings());
        made.expect("the keys").0
    }

    /// The bind of the table's rows in `k` tables: `do.call(rbind, tables)`.
    pub fn bind(&self, k: usize) -> OwnedTable {
        let (_, parts) = self.parts.iter().find(|p| p.0 == k).expect("the parts");
        let docs = &self.t.docs;
        let parts = parts.iter().map(|p| TypedTable::new(p, docs, &RSyntax));
        let parts: Vec<_> = parts
            .collect::<Result<_, _>>()
            .expect("the registered type");
        let made = TypedTable::bind(&parts, &self.settings(), &RSyntax);
        made.expect("tables that bind").0
    }

    /// `d1 * d1 + 1` as the column `z`: `r8set(x, calcs(z = d1 * d1 + 1))`.
    pub fn calc(&self) -> OwnedTable {
        let d1 = json!({"val": ["d1"]});
        let expr = logic(json!({"+": [{"*": [d1, d1]}, 1.0]}));
        let z = Assignment {
            column: "z",
            values: Values::Expr(&expr),
            ty: None,
        };
        let settings = Settings {
            threads: self.threads,
            ..Settings::default()
        };
        let made = self.t.typed().assign(&[z], &[], &settings);
        made.expect("the column computes").0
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

    /// The doubles `z` as the column `d1`: `x$d1 <- z`.
    pub fn write_column(&self) -> OwnedTable {
        let z = Assignment {
            column: "d1",
            values: Values::Cells(&self.z),
            ty: None,
        };
        let made = self.t.typed().assign(&[z], &[], &Settings::default());
        made.expect("cells that the column takes").0
    }

    /// `value` as the first cell of `d1`: `x[1, "d1"] <- value`.
    pub fn write_cell(&self, value: f64) -> OwnedTable {
        let cell = OwnedColumn::Double(vec![value].into());
        let made = self.t.typed().write_cells(&[0], &[("d1", &cell)]);
        made.expect("a cell that the column takes").0
    }

    /// The column `d1` under another name: `r8rename(x, "d1", "d1_new")`.
    pub fn rename(&self) -> OwnedTable {
        let made = self.t.typed().rename(&["d1"], &["d1_new"]);
        made.expect("a name that is free").0
    }
}

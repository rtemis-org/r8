//! The operations of the tier `quick` of `bench/tables/scenarios.R` over the
//! table of the core, each a function of the inputs that gives the table that
//! the call of R8 in R gives.

use rtemis_r8::ir::Logic;
use rtemis_r8::problem::RSyntax;
use rtemis_r8::table::owned::{Assignment, OwnedColumn, OwnedTable, Settings, TypedTable, Values};
use rtemis_r8::table::reshape::Aggregate;
use serde_json::{Value, json};

use crate::read::Typed;

/// The inputs of the operations: the table, the table with a rule that reads `d1`,
/// the tables that a bind takes, the rows of an index, the doubles that a write
/// takes, and the number of threads.
pub struct Inputs {
    pub t: Typed,
    pub ruled: Typed,
    pub parts: Vec<(usize, Vec<OwnedTable>)>,
    /// Tables of the same rows, each read from a file of its own, whose texts share
    /// no storage.
    pub apart: Vec<(usize, Vec<OwnedTable>)>,
    pub rows: Vec<u32>,
    pub z: OwnedColumn,
    pub threads: usize,
}

fn logic(v: Value) -> Logic {
    Logic::from_value(&v).expect("an expression")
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

    /// The rows where `s1` is its first text, `q`: `r8filter(x, rule(s1 == q))`.
    pub fn filter_text(&self) -> OwnedTable {
        let rule = logic(json!({"===": [{"val": ["s1"]}, self.first_text()]}));
        let made = self.t.typed().filter(&rule, &self.settings());
        made.expect("the rule evaluates").0
    }

    /// The first text of `s1`.
    pub fn first_text(&self) -> &str {
        let at = self.t.x.names().find("s1").first().expect("the column s1");
        let OwnedColumn::Character(x) = &self.t.x.columns()[at] else {
            panic!("s1 holds texts");
        };
        x.iter().flatten().next().expect("a text")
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

    /// The bind of the table's rows in `k` tables, those of `parts`: `do.call(rbind, tables)`.
    pub fn bind(&self, parts: &[(usize, Vec<OwnedTable>)], k: usize) -> OwnedTable {
        let (_, parts) = parts.iter().find(|p| p.0 == k).expect("the parts");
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
        let made = self.t.typed().assign(&[z], &[], &self.settings());
        made.expect("the column computes").0
    }

    /// `d1` less its mean by `s1`, as the column `z`:
    /// `r8set(x, calcs(z = d1 - mean(d1, na.rm = TRUE)), by = "s1")`.
    pub fn calc_grouped(&self) -> OwnedTable {
        let d1 = json!({"val": ["d1"]});
        let expr = logic(json!({"-": [d1, {"mean": [{"na_rm": [d1]}]}]}));
        let z = Assignment {
            column: "z",
            values: Values::Expr(&expr),
            ty: None,
        };
        let made = self.t.typed().assign(&[z], &["s1"], &self.settings());
        made.expect("the column computes").0
    }

    /// The rows and the mean of `d1` by `s1`:
    /// `r8summarize(x, calcs(n = n(), m = mean(d1, na.rm = TRUE)), by = "s1")`.
    pub fn summarize(&self) -> OwnedTable {
        let mean = json!({"mean": [{"na_rm": [{"val": ["d1"]}]}]});
        let (n, mean) = (logic(json!({"n": []})), logic(mean));
        let entry = |(name, expr)| Aggregate {
            name,
            expr,
            ty: None,
        };
        let entries = [("n", &n), ("m", &mean)].map(entry);
        let made = self
            .t
            .typed()
            .summarize(&entries, &["s1"], &self.settings());
        made.expect("the groups").0
    }

    /// The doubles `z` as the column `d1` of `t`: `x$d1 <- z`.
    pub fn write_column(&self, t: &Typed) -> OwnedTable {
        let z = Assignment {
            column: "d1",
            values: Values::Cells(&self.z),
            ty: None,
        };
        let made = t.typed().assign(&[z], &[], &Settings::default());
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

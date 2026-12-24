//! The same operations in polars, over the same cells, as a user of polars
//! writes them. A missing cell is null, and a factor is an `Enum`.
//!
//! polars does other work than R8: a mean is a sum of doubles in the order of
//! the threads, where R8's is exact; the groups of a summary have no order,
//! where R8 sorts them; and no operation checks a rule or carries the
//! metadata of a table. A bind ends with `rechunk`, so that both systems give
//! one storage for each column.

use polars::prelude::*;
use rtemis_r8::access::is_na_real;
use rtemis_r8::table::owned::{OwnedColumn, OwnedTable};

use crate::ops::Inputs;

/// The inputs of [`Inputs`] in polars.
pub struct Frames {
    x: DataFrame,
    parts: Vec<(usize, Vec<DataFrame>)>,
    rows: IdxCa,
    z: Column,
    text: Option<String>,
}

fn frame(x: &OwnedTable) -> DataFrame {
    let column = |(name, c): (&str, &OwnedColumn)| {
        let name = PlSmallStr::from_str(name);
        let present = |v: i32| (v != i32::MIN).then_some(v);
        let series = match c {
            OwnedColumn::Double(x) => {
                let cells = x.iter().map(|&v| (!is_na_real(v)).then_some(v));
                Float64Chunked::from_iter_options(name, cells).into_series()
            }
            OwnedColumn::Integer(x) => {
                let cells = x.iter().map(|&v| present(v));
                Int32Chunked::from_iter_options(name, cells).into_series()
            }
            OwnedColumn::Logical(x) => {
                let cells = x.cells().iter().map(|&v| present(v).map(|v| v == 1));
                BooleanChunked::from_iter_options(name, cells).into_series()
            }
            OwnedColumn::Character(x) => {
                StringChunked::from_iter_options(name, x.iter()).into_series()
            }
            OwnedColumn::Factor(x) => {
                let label = |&c: &i32| present(c).map(|c| &*x.levels()[c as usize - 1]);
                let texts = StringChunked::from_iter_options(name, x.codes().iter().map(label));
                let levels = FrozenCategories::new(x.levels().iter().map(|l| &**l));
                let of = DataType::from_frozen_categories(levels.expect("distinct levels"));
                texts.into_series().cast(&of).expect("texts of the levels")
            }
            other => panic!("no column of {:?}", other.kind()),
        };
        series.into_column()
    };
    let columns = x.names().iter().zip(x.columns()).map(column).collect();
    DataFrame::new(x.rows(), columns).expect("columns of one length")
}

impl Frames {
    pub fn new(x: &Inputs) -> Frames {
        let OwnedColumn::Double(z) = &x.z else {
            panic!("the doubles that a write takes");
        };
        let of = |(k, parts): &(usize, Vec<OwnedTable>)| (*k, parts.iter().map(frame).collect());
        Frames {
            x: frame(&x.t.x),
            parts: x.parts.iter().map(of).collect(),
            rows: IdxCa::from_vec("rows".into(), x.rows.clone()),
            z: Float64Chunked::from_slice("d1".into(), z).into_column(),
            text: (x.t.x.columns().len() > 1).then(|| x.first_text().to_string()),
        }
    }

    /// The operation of the scenario `id`, with its value (`operation()`).
    pub fn run(&self, id: &str, value: Option<f64>) -> PolarsResult<DataFrame> {
        let x = &self.x;
        let sort = |by: &[&str]| {
            let options = SortMultipleOptions::new()
                .with_order_descending(true)
                .with_nulls_last(true)
                .with_maintain_order(true);
            x.sort(by.iter().copied(), options)
        };
        let bind = |k: usize| {
            let (_, parts) = self.parts.iter().find(|p| p.0 == k).expect("the parts");
            let mut out = parts[0].clone();
            for part in &parts[1..] {
                out.vstack_mut(part)?;
            }
            out.rechunk_mut_par();
            Ok(out)
        };
        let value = || value.expect("the value of the operation");
        match id {
            "filter_index" => x.take(&self.rows),
            "select_columns" => x.select(x.get_column_names().into_iter().step_by(2)),
            "sort_number_1" => sort(&["d1"]),
            "sort_text_1" => sort(&["s1"]),
            "sort_number_3" => sort(&["i1", "i2", "d1"]),
            "sort_text_3" => sort(&["s1", "s2", "s3"]),
            "bind_2" => bind(2),
            "bind_100" => bind(100),
            "calc_element" => {
                let z = col("d1") * col("d1") + lit(1.0);
                x.clone().lazy().with_column(z.alias("z")).collect()
            }
            "summarize_grouped" => {
                let entries = [len().alias("n"), col("d1").mean().alias("m")];
                x.clone()
                    .lazy()
                    .group_by([col("s1")])
                    .agg(entries)
                    .collect()
            }
            "calc_grouped" => {
                let z = col("d1") - col("d1").mean().over([col("s1")])?;
                x.clone().lazy().with_column(z.alias("z")).collect()
            }
            "write_column" | "write_column_rule" => {
                let mut out = x.clone();
                out.with_column(self.z.clone())?;
                Ok(out)
            }
            "write_cells" => {
                let mut out = x.clone();
                let written = out
                    .column("d1")?
                    .f64()?
                    .scatter_single([0], Some(value()))?;
                out.with_column(written.into_column())?;
                Ok(out)
            }
            "rename" => {
                let mut out = x.clone();
                out.rename("d1", "d1_new".into())?;
                Ok(out)
            }
            "filter_text" => {
                let q = self.text.clone().expect("a text of `s1`");
                x.clone().lazy().filter(col("s1").eq(lit(q))).collect()
            }
            id if id.starts_with("filter_rule_") => x
                .clone()
                .lazy()
                .filter(col("d1").lt(lit(value())))
                .collect(),
            other => panic!("no operation `{other}`"),
        }
    }
}

/// What differs between the result `got` of polars and the table `want` of the
/// core. A summary is compared in the order of its key. The means, and the
/// differences from a mean, are compared within 10^-9 of the larger of 1 and their
/// magnitude; every other cell is equal.
pub fn differs(id: &str, got: DataFrame, want: &OwnedTable) -> PolarsResult<Option<String>> {
    let mut want = frame(want);
    let mut got = got;
    if id == "summarize_grouped" {
        let options = SortMultipleOptions::new().with_nulls_last(true);
        got = got.sort(["s1"], options)?;
        let n = got.column("n")?.cast(&DataType::Int32)?;
        got.with_column(n)?;
    }
    let inexact = match id {
        "summarize_grouped" => Some("m"),
        "calc_grouped" => Some("z"),
        _ => None,
    };
    if let Some(name) = inexact {
        let (a, b) = (got.column(name)?.f64()?, want.column(name)?.f64()?);
        let near = |(a, b): (Option<f64>, Option<f64>)| match (a, b) {
            (Some(a), Some(b)) => (a - b).abs() <= 1e-9 * b.abs().max(1.0),
            (a, b) => a.is_none() && b.is_none(),
        };
        if a.len() != b.len() || !a.iter().zip(b.iter()).all(near) {
            return Ok(Some(format!("the column `{name}`")));
        }
        (got, want) = (got.drop(name)?, want.drop(name)?);
    }
    if got.shape() != want.shape() || got.get_column_names() != want.get_column_names() {
        return Ok(Some(format!("{:?}, and {:?}", got.schema(), want.schema())));
    }
    let columns = got.columns().iter().zip(want.columns());
    let differ = columns.filter(|(a, b)| !a.equals_missing(b));
    let names: Vec<&str> = differ.map(|(a, _)| a.name().as_str()).collect();
    Ok((!names.is_empty()).then(|| format!("the columns {names:?}")))
}

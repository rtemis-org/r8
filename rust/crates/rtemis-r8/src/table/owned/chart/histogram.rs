//! The histogram of a column of numbers.

use std::sync::Arc;

use super::{Call, complete, text_of};
use crate::ir::Literal;
use crate::table::chart::{Chart, Data, Parts, Sample, grouped};
use crate::table::distribution::{counts, drawn_edges};
use crate::table::owned::extract::taken;
use crate::table::owned::{Notes, OwnedColumn, Table, TableError};

impl Table {
    /// The histogram that `call` states: the counts of the finite values of `x` in the bins
    /// that `distribution()` gives them, or in at most `bins` of them, for each group of rows. Every group has the edges
    /// of the values of all of them.
    pub(super) fn histogram(&self, call: &Call) -> Result<(Chart, Notes), TableError> {
        let (x, group) = (call.bound("x")?, call.bound("group")?);
        let &[x] = &x[..] else {
            let why = format!("`{}()` needs a column for `x`", call.kind.function());
            return Err(TableError::Parts(why));
        };
        call.numbers("x", &[x], false)?;

        let mut is_complete = vec![true; self.rows()];
        let mut is_infinite = false;
        let mut lacking = Vec::new();
        for &i in [x].iter().chain(&group) {
            let is_lacking = complete(&self.columns()[i], &mut is_complete, &mut is_infinite);
            if is_lacking && !lacking.contains(&call.name(i)) {
                lacking.push(call.name(i));
            }
        }
        let rows = (0..).zip(&is_complete).filter(|(_, is)| **is);
        let rows: Vec<u32> = rows.map(|(i, _)| i).collect();
        if rows.is_empty() {
            return Err(call.without_points([x].iter().chain(&group)));
        }
        call.check_groups("group", &group, &is_complete)?;

        let cells = |i: &u32| *i as usize;
        let (values, is_whole): (Vec<f64>, bool) = match &self.columns()[x] {
            OwnedColumn::Integer(x) => (rows.iter().map(|i| x[cells(i)].into()).collect(), true),
            OwnedColumn::Double(x) => (rows.iter().map(|i| x[cells(i)]).collect(), false),
            _ => unreachable!("a column of numbers"),
        };
        let most = match call.given("bins") {
            Some(Literal::Integer(n)) => usize::try_from(*n).ok(),
            _ => None,
        };
        let edges = drawn_edges(&values, is_whole, most);
        let samples = match group.first() {
            Some(&i) => {
                let kept = taken([&self.columns()[i]].into_iter(), &rows, 1)?;
                let (names, of_row) = grouped(&kept[0]);
                let mut of_group = vec![Vec::new(); names.len()];
                for (at, value) in of_row.into_iter().zip(&values) {
                    of_group[at].push(*value);
                }
                let sample = |(name, values): (String, Vec<f64>)| Sample {
                    name: Some(name),
                    counts: counts(&edges, &values),
                };
                names.into_iter().zip(of_group).map(sample).collect()
            }
            None => vec![Sample {
                name: None,
                counts: counts(&edges, &values),
            }],
        };

        let by: Vec<String> = group.iter().map(|&i| call.name(i)).collect();
        let mut config = vec![("x", text_of(call.name(x)))];
        config.extend(by.iter().map(|name| ("group", text_of(name.as_str()))));
        if call.given("xlab").is_none() {
            config.push(("xlab", text_of(self.label(x))));
        }
        if call.given("ylab").is_none() {
            config.push(("ylab", text_of(height(call.given("normalization")))));
        }
        call.add_options(&mut config, &[]);
        let points = rows.len() as u64;
        let of = self.rows() as u64;
        let chart = Chart(Arc::new(Parts {
            kind: call.kind,
            of: vec![call.name(x)],
            by,
            data: Data::Bins { edges, samples },
            config,
            points,
        }));
        Ok((chart, call.left_out(of - points, of, lacking, is_infinite)))
    }
}

/// The label of the vertical axis of bars whose height `normalization` states.
fn height(normalization: Option<&Literal>) -> &'static str {
    match normalization {
        Some(Literal::Character(n)) => match &**n {
            "probability" => "Probability",
            "percent" => "Percent",
            "density" => "Density",
            _ => "Count",
        },
        _ => "Count",
    }
}

#[cfg(test)]
mod tests;

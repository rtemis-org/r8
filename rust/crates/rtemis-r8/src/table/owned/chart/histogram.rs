//! The histogram of a column of numbers or times.

use std::sync::Arc;

use super::{Call, complete, text_of};
use crate::ir::Literal;
use crate::table::chart::refusal::Why;
use crate::table::chart::{Chart, Data, Parts, Sample, grouped, is_time, milliseconds, reading};
use crate::table::distribution::{DAY, counts, drawn_edges, drawn_times};
use crate::table::owned::extract::taken;
use crate::table::owned::{Notes, OwnedColumn, Table, TableError};

impl Table {
    /// The histogram that `call` states: the counts of the finite values of `x` in the bins
    /// that `distribution()` gives them, or in at most `bins` of them, for each group of rows.
    /// Every group has the edges of the values of all of them. Dates and date-times, each read
    /// in the zone of its column, have the bins of the calendar, whose widths differ, so that
    /// `density` has no unit there and is refused.
    pub(super) fn histogram(&self, call: &Call) -> Result<(Chart, Notes), TableError> {
        let (x, group) = (call.bound("x")?, call.bound("group")?);
        let &[x] = &x[..] else {
            let why = format!("`{}()` needs a column for `x`", call.kind.function());
            return Err(TableError::Parts(why));
        };
        call.numbers("x", &[x], true)?;
        let column = &self.columns()[x];
        let is_time = is_time(column);
        let is_density = |l: &Literal| *l == text_of("density");
        if is_time && call.given("normalization").is_some_and(is_density) {
            return Err(call.refused("normalization", Why::DensityOfTimes));
        }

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

        let rows_of = rows.iter().map(|&i| i as usize);
        // Times as microseconds.
        let values: Vec<f64> = match column {
            OwnedColumn::Integer(x) => rows_of.map(|i| x[i].into()).collect(),
            OwnedColumn::Double(x) => rows_of.map(|i| x[i]).collect(),
            OwnedColumn::Date(x) => rows_of.map(|i| (i64::from(x[i]) * DAY) as f64).collect(),
            OwnedColumn::DateTime(x) => {
                let read = reading(x.zone());
                rows_of.map(|i| read(x.cells()[i]) as f64).collect()
            }
            OwnedColumn::CivilDatetime(x) => rows_of.map(|i| x[i] as f64).collect(),
            _ => unreachable!("a column of numbers or times"),
        };
        let most = match call.given("bins") {
            Some(Literal::Integer(n)) => usize::try_from(*n).ok(),
            _ => None,
        };
        let mut edges = match column {
            OwnedColumn::Integer(_) => drawn_edges(&values, true, most),
            OwnedColumn::Double(_) => drawn_edges(&values, false, most),
            OwnedColumn::Date(_) => drawn_times(&values, true, most),
            _ => drawn_times(&values, false, most),
        };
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

        if is_time {
            edges.iter_mut().for_each(|e| *e = milliseconds(*e as i64));
        }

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
            data: Data::Bins {
                edges,
                samples,
                time: is_time.then(|| call.name(x)),
            },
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

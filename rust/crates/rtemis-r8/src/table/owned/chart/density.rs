//! The densities of a column of numbers, one curve for each group.

use std::sync::Arc;

use super::placed::{Groups, Lacking};
use super::{Call, text_of};
use crate::ir::Literal;
use crate::rules::Statistics;
use crate::table::chart::density::{bandwidth, density, past_the_ends};
use crate::table::chart::fit::NoFit;
use crate::table::chart::refusal::{Curveless, FitRefused, Why};
use crate::table::chart::{Chart, Data, DensityCurve, Parts};
use crate::table::owned::{Notes, OwnedColumn, Table, TableError, Worded};

/// The label of the axis that states the height of the curves.
const HEIGHT: &str = "Density";

impl Table {
    /// The densities that `call` states, one for each group of rows, each with its own
    /// bandwidth: `bandwidth`, or that of [`bandwidth()`] by the statistics of
    /// `distribution()`, times `adjust`. A group whose values are all equal has no bandwidth of
    /// its own and no curve, which a note states.
    pub(super) fn density(&self, call: &Call) -> Result<(Chart, Notes), TableError> {
        let (x, group) = (call.bound("x")?, call.bound("group")?);
        let &[x] = &x[..] else {
            let why = format!("`{}()` needs a column for `x`", call.kind.function());
            return Err(TableError::Parts(why));
        };
        call.numbers("x", &[x], false)?;

        let mut is_complete = vec![true; self.rows()];
        let mut lacking = Lacking::default();
        for &i in [x].iter().chain(&group) {
            lacking.check(call, i, &mut is_complete);
        }
        let placed = call.placed(&[], &group, &is_complete)?;
        let points = placed.rows.len() as u64;
        if points == 0 {
            return Err(call.without_points([x].iter().chain(&group)));
        }
        let (names, of_row) = match placed.groups {
            Some(Groups { texts, of_row }) => (texts, of_row),
            None => (vec![call.name(x)], vec![0; placed.rows.len()]),
        };
        let mut samples = vec![Vec::new(); names.len()];
        for (&row, at) in placed.rows.iter().zip(of_row) {
            samples[at].push(match &self.columns()[x] {
                OwnedColumn::Integer(x) => f64::from(x[row as usize]),
                OwnedColumn::Double(x) => x[row as usize],
                _ => unreachable!("a column of numbers"),
            });
        }

        let mut curves = Vec::new();
        let mut without: Vec<&String> = Vec::new();
        for at in call.ordered(names.len(), |at| samples[at].clone()) {
            let values = &mut samples[at];
            let Some(width) = call.bandwidth(values) else {
                without.push(&names[at]);
                continue;
            };
            values.sort_unstable_by(f64::total_cmp);
            let ends = past_the_ends(values, width);
            let (x, y) = density(values, width, ends);
            curves.push(DensityCurve {
                name: names[at].clone(),
                n: values.len() as u64,
                x,
                y,
            });
        }
        let alike = || FitRefused {
            why: NoFit::Alike {
                in_groups: !group.is_empty(),
            },
            x: call.name(x),
            y: call.name(x),
        };
        if curves.is_empty() {
            return Err(call.refused("x", Why::Fit { of: alike() }));
        }

        let by: Vec<String> = group.iter().map(|&i| call.name(i)).collect();
        let mut config = vec![("x", text_of(call.name(x)))];
        config.extend(by.iter().map(|name| ("group", text_of(name.as_str()))));
        for (label, left_out) in [("xlab", &*self.label(x)), ("ylab", HEIGHT)] {
            if call.given(label).is_none() {
                config.push((label, text_of(left_out)));
            }
        }
        call.add_options(&mut config, &[]);
        let of = self.rows() as u64;
        let mut notes = call.left_out(of - points, of, lacking.columns, lacking.is_infinite);
        if let Some(first) = without.first() {
            let curveless = Curveless {
                kind: call.kind,
                missing: without.len() as u64,
                of: names.len() as u64,
                group: Some(first.to_string()),
                first: alike(),
            };
            notes.worded.push(Worded::new(move |s| curveless.record(s)));
        }
        let points = curves.iter().map(|c| c.n).sum();
        let chart = Chart(Arc::new(Parts {
            kind: call.kind,
            of: vec![call.name(x)],
            by,
            data: Data::Densities(curves),
            config,
            points,
        }));
        Ok((chart, notes))
    }
}

impl Call<'_> {
    /// The bandwidth of `values`, which it may reorder: `bandwidth`, or their own, times
    /// `adjust`; `None` where the call gives none and the values are all equal.
    pub(super) fn bandwidth(&self, values: &mut [f64]) -> Option<f64> {
        let number = |name: &str| match self.given(name) {
            Some(Literal::Double(x)) => Some(x.get()),
            Some(Literal::Integer(i)) => Some(f64::from(*i)),
            _ => None,
        };
        let own = || Statistics::of(values).as_ref().and_then(bandwidth);
        let width = number("bandwidth").or_else(own)?;
        Some(width * number("adjust").unwrap_or(1.0))
    }
}

#[cfg(test)]
mod tests;

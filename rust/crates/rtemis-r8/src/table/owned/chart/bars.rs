//! The bars of a column of categories.

use std::collections::HashMap;
use std::sync::Arc;

use super::placed::{BY_ROLE, Lacking};
use super::{Call, text_of};
use crate::ir::Literal;
use crate::table::chart::refusal::{At, Why};
use crate::table::chart::{Chart, ChartColumn, Data, Parts, Role, is_number};
use crate::table::owned::{Notes, OwnedColumn, Table, TableError};

impl Table {
    /// The bars that `call` states: the value of each row, which has a category, and a
    /// group where the call names one, of its own; or, without a column of values, the
    /// number of rows of each category and group. Bars of values stand in the order of the
    /// rows, and counts in that of `summarize({n: n()}, by = )`.
    pub(super) fn bars(&self, call: &Call) -> Result<(Chart, Notes), TableError> {
        let (category, value) = (call.bound("category")?, call.bound("value")?);
        let group = call.bound("group")?;
        let &[of] = &category[..] else {
            let why = format!("`{}()` needs a column for `category`", call.kind.function());
            return Err(TableError::Parts(why));
        };
        call.numbers("value", &value, false)?;
        let limits = call.value_limits()?;

        // The rows that have a category and a group, and then those that have a value.
        let mut is_named = vec![true; self.rows()];
        let mut lacking = Lacking::default();
        for &i in [of].iter().chain(&group) {
            lacking.check(call, i, &mut is_named);
        }
        let mut is_drawn = is_named.clone();
        for &i in &value {
            lacking.check(call, i, &mut is_drawn);
        }
        let drawn = is_drawn.iter().filter(|d| **d).count() as u64;
        if drawn == 0 {
            return Err(call.without_points([of].iter().chain(&group).chain(&value)));
        }
        let placed = call.placed(&[of], &group, &is_named)?;
        let (rows, groups) = (placed.rows, placed.groups);
        let categories = placed.categories.expect("a chart of a category");
        // The category and the group of each row, and the number of rows of each bar.
        let bar = |row: usize| {
            let group = groups.as_ref().map_or(0, |g| g.of_row[row]);
            (categories.of_row[row], group)
        };
        let mut count: HashMap<(usize, usize), u64> = HashMap::new();
        for row in 0..rows.len() {
            *count.entry(bar(row)).or_default() += 1;
        }

        let (bars, lengths): (Vec<_>, Vec<f64>) = match value.first() {
            Some(&i) => {
                if let Some(at) = (0..rows.len()).map(bar).find(|at| count[at] > 1) {
                    let cell = |i: usize, text: &String| At {
                        column: call.name(i),
                        text: text.clone(),
                        is_number: is_number(&self.columns()[i]),
                    };
                    let mut by = vec![cell(of, &categories.texts[at.0])];
                    if let (Some(&i), Some(g)) = (group.first(), &groups) {
                        by.push(cell(i, &g.texts[at.1]));
                    }
                    let (rows, values) = (count[&at], vec![call.name(i)]);
                    return Err(call.refused("data", Why::Rows { rows, by, values }));
                }
                let number = |row: usize| match &self.columns()[i] {
                    OwnedColumn::Integer(x) => f64::from(x[row]),
                    OwnedColumn::Double(x) => x[row],
                    _ => unreachable!("a column of numbers"),
                };
                let kept = (0..rows.len()).filter(|&k| is_drawn[rows[k] as usize]);
                kept.map(|k| (bar(k), number(rows[k] as usize))).unzip()
            }
            None => {
                let mut counted: Vec<_> = count.into_iter().collect();
                counted.sort_unstable();
                counted.into_iter().map(|(at, n)| (at, n as f64)).unzip()
            }
        };

        let mut columns: Vec<ChartColumn> = Vec::new();
        let mut add = |name: String, cells: OwnedColumn, role: Role| {
            text_of(ChartColumn::add(&mut columns, name, cells, role))
        };
        let points = bars.len() as u64;
        // The order of the rows is that of the categories, which a label states no other of.
        let cells = categories.factor(bars.iter().map(|at| at.0));
        let mut config = vec![("x", add(call.name(of), cells, Role::Label))];
        let of_value = value.first().map_or("n".to_string(), |&i| call.name(i));
        let cells = OwnedColumn::Double(lengths.into());
        config.push((
            "y",
            Literal::List([add(of_value, cells, Role::Values)].into()),
        ));
        if let (Some(&i), Some(g)) = (group.first(), &groups) {
            let cells = g.factor(bars.iter().map(|at| at.1));
            config.push(("group", add(call.name(i), cells, Role::Group)));
        }

        let of_value = value.first().map_or("Count".into(), |&i| self.label(i));
        config.extend(call.labels_by_side(Some(self.label(of)), Some(of_value)));
        config.extend(limits);
        call.add_options(&mut config, &BY_ROLE);
        let by = [of].iter().chain(&group).map(|&i| call.name(i)).collect();
        let chart = Chart(Arc::new(Parts {
            kind: call.kind,
            of: value.iter().map(|&i| call.name(i)).collect(),
            by,
            data: Data::Columns {
                columns,
                fits: Vec::new(),
            },
            config,
            points,
        }));
        let rows = self.rows() as u64;
        Ok((
            chart,
            call.left_out(rows - drawn, rows, lacking.columns, lacking.is_infinite),
        ))
    }
}

#[cfg(test)]
mod tests;

//! The bars of a column of categories.

use std::collections::HashMap;
use std::sync::Arc;

use super::{Call, complete, limits_of, text_of, written};
use crate::ir::Literal;
use crate::table::chart::refusal::Why;
use crate::table::chart::{Chart, ChartColumn, Data, Parts, Role, grouped};
use crate::table::owned::extract::taken;
use crate::table::owned::{FactorColumn, Notes, OwnedColumn, Table, TableError};

/// The options that stand in a document under the name of a side of the chart.
const BY_ROLE: [&str; 5] = [
    "category",
    "value",
    "category_label",
    "value_label",
    "value_limits",
];

/// The rows of a table by a column: the texts of its groups in their order, and the
/// position among them of the group of each row.
struct Groups {
    texts: Vec<String>,
    of_row: Vec<usize>,
}

impl Groups {
    /// The factor of `codes`, positions among the groups, from 0.
    fn factor(&self, codes: impl Iterator<Item = usize>) -> OwnedColumn {
        let codes: Vec<i32> = codes.map(|c| c as i32 + 1).collect();
        let levels = self.texts.iter().map(|t| Box::from(t.as_str())).collect();
        let made = FactorColumn::new(codes.into(), levels, false);
        OwnedColumn::Factor(made.expect("distinct texts, and a code of one for each row"))
    }
}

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
        let limits = match call.given("value_limits") {
            Some(l) => Some(limits_of(l, false).ok_or_else(|| {
                let (given, is_time) = (written(l), false);
                call.refused("value_limits", Why::Limits { given, is_time })
            })?),
            None => None,
        };

        // The rows that have a category and a group, and then those that have a value.
        let mut is_named = vec![true; self.rows()];
        let mut is_infinite = false;
        let mut lacking: Vec<String> = Vec::new();
        let mut check = |i: usize, is_complete: &mut [bool]| {
            let is_lacking = complete(&self.columns()[i], is_complete, &mut is_infinite);
            if is_lacking && !lacking.contains(&call.name(i)) {
                lacking.push(call.name(i));
            }
        };
        for &i in [of].iter().chain(&group) {
            check(i, &mut is_named);
        }
        let mut is_drawn = is_named.clone();
        for &i in &value {
            check(i, &mut is_drawn);
        }
        let drawn = is_drawn.iter().filter(|d| **d).count() as u64;
        if drawn == 0 {
            return Err(call.without_points([of].iter().chain(&group).chain(&value)));
        }
        call.check_groups("category", &[of], &is_named)?;
        call.check_groups("group", &group, &is_named)?;

        let rows = (0..).zip(&is_named).filter(|(_, is)| **is);
        let rows: Vec<u32> = rows.map(|(i, _)| i).collect();
        let groups_of = |i: usize| -> Result<Groups, TableError> {
            let kept = taken([&self.columns()[i]].into_iter(), &rows, 1)?;
            let (texts, of_row) = grouped(&kept[0]);
            Ok(Groups { texts, of_row })
        };
        let categories = groups_of(of)?;
        let groups = group.first().map(|&i| groups_of(i)).transpose()?;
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
                    let mut by = vec![(call.name(of), categories.texts[at.0].clone())];
                    if let (Some(&i), Some(g)) = (group.first(), &groups) {
                        by.push((call.name(i), g.texts[at.1].clone()));
                    }
                    let (rows, value) = (count[&at], call.name(i));
                    return Err(call.refused("data", Why::Rows { rows, by, value }));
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
            let mut own = name;
            while columns.iter().any(|c| c.name == own) {
                own.push_str(" (label)");
            }
            let named = text_of(own.as_str());
            let name = own;
            columns.push(ChartColumn { name, cells, role });
            named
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

        let label = |option: &str, left_out: String| match call.given(option) {
            Some(l) => l.clone(),
            None => text_of(left_out),
        };
        let of_category = label("category_label", self.label(of));
        let of_value = value
            .first()
            .map_or("Count".to_string(), |&i| self.label(i));
        let of_value = label("value_label", of_value);
        // The document names the labels by the side at which each stands.
        let (across, up) = match call.given("horizontal") {
            Some(Literal::Logical(true)) => (of_value, of_category),
            _ => (of_category, of_value),
        };
        config.extend([("xlab", across), ("ylab", up)]);
        config.extend(limits.map(|l| ("ylim", l)));
        call.add_options(&mut config, &BY_ROLE);
        let by = [of].iter().chain(&group).map(|&i| call.name(i)).collect();
        let chart = Chart(Arc::new(Parts {
            kind: call.kind,
            of: value.iter().map(|&i| call.name(i)).collect(),
            by,
            data: Data::Columns(columns),
            config,
            points,
        }));
        let rows = self.rows() as u64;
        Ok((
            chart,
            call.left_out(rows - drawn, rows, lacking, is_infinite),
        ))
    }
}

#[cfg(test)]
mod tests;

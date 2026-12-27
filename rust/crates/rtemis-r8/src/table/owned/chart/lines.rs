//! The lines of columns of numbers along a column of numbers, times, or categories.

use std::collections::{HashMap, HashSet};
use std::sync::Arc;

use super::placed::Lacking;
use super::{Call, complete, text_of};
use crate::ir::Literal;
use crate::table::chart::refusal::{At, Excluded, GapsMissing, Why};
use crate::table::chart::{
    Chart, ChartColumn, Data, MOST_POINTS, Parts, Role, cell_text, each_number, is_number, is_time,
    reading, text,
};
use crate::table::owned::extract::taken;
use crate::table::owned::{Notes, OwnedColumn, Table, TableError, Worded};

impl Table {
    /// The lines that `call` states, one for each group and each column of values. A line
    /// joins its rows in the ascending order of the axis: categories stand in the order of
    /// the levels of a factor, or else of their first rows. A row without a value breaks its
    /// line, and one without a place on the axis or a group is left out.
    ///
    /// Two rows of a line at one place are refused. Date-times are ordered and compared by
    /// their instants, so that the hour that a clock set back shows twice is two hours, each
    /// drawn at its reading.
    pub(super) fn lines(&self, call: &Call) -> Result<(Chart, Notes), TableError> {
        let (x, y) = (call.bound("x")?, call.bound("y")?);
        let group = call.bound("group")?;
        let (&[x], [_, ..]) = (&x[..], &y[..]) else {
            let function = call.kind.function();
            let why = format!("`{function}()` needs a column for `x` and one for `y`");
            return Err(TableError::Parts(why));
        };
        call.numbers("y", &y, false)?;
        let cells = |i: usize| &self.columns()[i];
        let is_axis_time = is_time(cells(x));
        let is_category = !is_axis_time && !is_number(cells(x));
        let is_set = |name| matches!(call.given(name), Some(Literal::Logical(true)));
        let exclusions = [
            (
                "xlim",
                is_category && call.given("xlim").is_some(),
                Excluded::Categories,
            ),
            (
                "stack",
                is_set("stack") && !is_set("area"),
                Excluded::NoArea,
            ),
        ];
        if let Some(&(argument, _, by)) = exclusions.iter().find(|e| e.1) {
            return Err(call.refused(argument, Why::Excluded { by }));
        }
        let limited = call.axis_limits(is_axis_time)?;

        let mut is_placed = vec![true; self.rows()];
        let mut lacking = Lacking::default();
        for &i in [x].iter().chain(&group) {
            lacking.check(call, i, &mut is_placed);
        }
        if is_category {
            call.check_groups("x", &[x], &is_placed)?;
        }
        let placed = call.placed(&[], &group, &is_placed)?;
        let (rows, groups) = (placed.rows, placed.groups);

        // The points of each column of values, and the columns that break a line.
        let (mut points, mut broken, mut is_infinite) = (0, Vec::new(), false);
        for &i in &y {
            let mut has_value = is_placed.clone();
            if complete(cells(i), &mut has_value, &mut is_infinite) {
                broken.push(call.name(i));
            }
            points += has_value.iter().filter(|has| **has).count() as u64;
        }
        if points > MOST_POINTS {
            let of_rows = y.len() == 1 && points == self.rows() as u64;
            return Err(call.refused("data", Why::Points { points, of_rows }));
        }
        if points == 0 {
            return Err(call.without_points([x].iter().chain(&group).chain(&y)));
        }

        // Each row by its place on the axis, then by its line.
        let places = places(cells(x));
        let line = |k: usize| groups.as_ref().map_or(0, |g| g.of_row[k]);
        let mut order: Vec<(f64, usize, u32)> = (rows.iter().enumerate())
            .map(|(k, &row)| (places[row as usize], line(k), row))
            .collect();
        order.sort_unstable_by(|a, b| a.0.total_cmp(&b.0).then((a.1, a.2).cmp(&(b.1, b.2))));
        let is_one = |a: &(f64, usize, u32), b: &(f64, usize, u32)| (a.0, a.1) == (b.0, b.1);
        if let Some(several) = order.chunk_by(is_one).find(|of| of.len() > 1) {
            let at = |&i: &usize| At {
                column: call.name(i),
                text: cell_text(cells(i), several[0].2 as usize).unwrap_or_default(),
                is_number: is_number(cells(i)),
            };
            let why = Why::Rows {
                rows: several.len() as u64,
                by: group.iter().chain(&[x]).map(at).collect(),
                values: y.iter().map(|&i| call.name(i)).collect(),
            };
            return Err(call.refused("data", why));
        }

        let along = match is_category {
            true => Role::Label,
            false => Role::Values,
        };
        let mut bound = vec![(x, along)];
        for &i in &y {
            if !bound.contains(&(i, Role::Values)) {
                bound.push((i, Role::Values));
            }
        }
        bound.extend(group.iter().map(|&i| (i, Role::Group)));
        let rows: Vec<u32> = order.iter().map(|at| at.2).collect();
        let mut kept = taken(bound.iter().map(|&(i, _)| cells(i)), &rows, 1)?;
        if let Some(apart) = readings_apart(&kept[0]) {
            kept[0] = apart;
        }
        let mut columns: Vec<ChartColumn> = Vec::new();
        let mut names = Vec::new();
        for (&(i, role), cells) in bound.iter().zip(kept) {
            names.push(ChartColumn::add(&mut columns, call.name(i), cells, role));
        }
        let of_values = y.iter().map(|&i| text_of(call.name(i))).collect();
        let mut config = vec![
            ("x", text_of(names[0].as_str())),
            ("y", Literal::List(of_values)),
        ];
        config.extend(
            group
                .iter()
                .zip(names.last())
                .map(|(_, n)| ("group", text_of(n.as_str()))),
        );
        for (side, i) in [("xlab", Some(x)), ("ylab", (y.len() == 1).then_some(y[0]))] {
            if let (None, Some(i)) = (call.given(side), i) {
                config.push((side, text_of(self.label(i))));
            }
        }
        config.extend(limited);
        call.add_options(&mut config, &[]);
        let chart = Chart(Arc::new(Parts {
            kind: call.kind,
            of: y.iter().map(|&i| call.name(i)).collect(),
            by: [x].iter().chain(&group).map(|&i| call.name(i)).collect(),
            data: Data::Columns {
                columns,
                fits: Vec::new(),
            },
            config,
            points,
        }));
        let (all, kept) = (self.rows() as u64, rows.len() as u64);
        let mut notes = call.left_out(all - kept, all, lacking.columns, lacking.is_infinite);
        let of = kept * y.len() as u64;
        if points < of {
            let missing = GapsMissing {
                kind: call.kind,
                gaps: of - points,
                of,
                columns: broken,
                is_infinite,
            };
            notes.worded.push(Worded::new(move |s| missing.record(s)));
        }
        Ok((chart, notes))
    }
}

/// `column -> column`: the readings of the ascending instants of `column`, where a clock set
/// back shows one reading at two of them; `None` where each instant has a reading of its own.
///
/// A line of the page has one point for each reading, so the later instant stands one
/// microsecond after the reading, or after the last reading that is taken.
fn readings_apart(column: &OwnedColumn) -> Option<OwnedColumn> {
    let OwnedColumn::DateTime(x) = column else {
        return None;
    };
    let read = reading(x.zone());
    let mut shown: Vec<i64> = x.cells().iter().map(|&c| read(c)).collect();
    if shown.is_sorted()
        && shown
            .windows(2)
            .zip(x.cells().windows(2))
            .all(|(r, c)| (r[0] == r[1]) == (c[0] == c[1]))
    {
        return None;
    }
    let mut taken = HashSet::new();
    let mut last = None;
    for (at, &instant) in shown.iter_mut().zip(x.cells().iter()) {
        // The rows of several lines at one instant stand at one place.
        *at = match last {
            Some((earlier, place)) if earlier == instant => place,
            _ => {
                while !taken.insert(*at) {
                    *at += 1;
                }
                *at
            }
        };
        last = Some((instant, *at));
    }
    Some(OwnedColumn::CivilDatetime(shown.into()))
}

/// `column -> numbers`: the place of each row along the axis of `column`: its number, its
/// instant in microseconds, or the position of its category. A missing cell has a place that
/// no chart reads.
fn places(column: &OwnedColumn) -> Vec<f64> {
    let mut of: Vec<f64> = Vec::with_capacity(column.len());
    if let OwnedColumn::DateTime(x) = column {
        return x.cells().iter().map(|&instant| instant as f64).collect();
    }
    // Zero and negative zero are one place.
    if each_number(column, |x| of.push(x.map_or(f64::NAN, |x| x + 0.0))) {
        return of;
    }
    if let OwnedColumn::Factor(x) = column {
        return x.codes().iter().map(|&code| f64::from(code)).collect();
    }
    let mut seen: HashMap<&str, usize> = HashMap::new();
    let place = |i| {
        text(column, i).map_or(f64::NAN, |t| {
            let next = seen.len();
            *seen.entry(t).or_insert(next) as f64
        })
    };
    (0..column.len()).map(place).collect()
}

#[cfg(test)]
mod tests;

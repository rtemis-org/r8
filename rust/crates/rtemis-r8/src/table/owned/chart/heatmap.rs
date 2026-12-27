//! The cells of a heatmap: a number for each pair of two columns.

use std::collections::HashMap;
use std::sync::Arc;

use super::fits::numbers;
use super::placed::{Groups, Lacking};
use super::{Call, text_of};
use crate::ir::Literal;
use crate::table::chart::refusal::{At, GapsMissing, Pair, Why};
use crate::table::chart::{Chart, Data, MOST_SIDE, Parts, each_number, grouped, is_number, text};
use crate::table::owned::extract::taken;
use crate::table::owned::{Notes, OwnedColumn, Table, TableError, Worded};

impl Table {
    /// The heatmap that `call` states: a column for each value of `x`, a row for each value of
    /// `y`, and in each cell the number of the one row that has both. A pair without a row and
    /// one whose number is missing are empty cells.
    ///
    /// With `symmetric`, both sides have the values of both columns in one order, and the cell of
    /// (b, a) takes the number of (a, b) where it has none of its own. A cell of the diagonal
    /// without a row stays empty.
    pub(super) fn heatmap(&self, call: &Call) -> Result<(Chart, Notes), TableError> {
        let (x, y, value) = (call.bound("x")?, call.bound("y")?, call.bound("value")?);
        let (&[x], &[y], &[value]) = (&x[..], &y[..], &value[..]) else {
            let function = call.kind.function();
            let why = format!("`{function}()` needs a column for `x`, `y`, and `value` each");
            return Err(TableError::Parts(why));
        };
        call.numbers("value", &[value], false)?;
        let limits = call.value_limits()?;

        let mut is_placed = vec![true; self.rows()];
        let mut lacking = Lacking::default();
        for i in [x, y] {
            lacking.check(call, i, &mut is_placed);
        }
        call.check_groups("x", &[x], &is_placed)?;
        call.check_groups("y", &[y], &is_placed)?;
        let rows = (0..).zip(&is_placed).filter(|(_, is)| **is);
        let rows: Vec<u32> = rows.map(|(i, _)| i).collect();
        let kept = taken([x, y].iter().map(|&i| &self.columns()[i]), &rows, 1)?;
        let (mut across, mut down) = (side(&kept[0]), side(&kept[1]));
        let is_symmetric = matches!(call.given("symmetric"), Some(Literal::Logical(true)));
        if is_symmetric {
            join(&mut across, &mut down, &kept);
            if across.texts.len() > MOST_SIDE {
                let why = Why::Groups {
                    column: call.name(x),
                    is_number: is_number(&kept[0]),
                    most: MOST_SIDE,
                };
                return Err(call.refused("x", why));
            }
        }

        // The position in `rows` of the row of each cell.
        let width = across.texts.len();
        let mut row_of: Vec<Option<usize>> = vec![None; width * down.texts.len()];
        let at = |k: usize| down.of_row[k] * width + across.of_row[k];
        for k in 0..rows.len() {
            if row_of[at(k)].replace(k).is_some() {
                let of = at(k);
                let several = (0..rows.len()).filter(|&other| at(other) == of).count();
                let cell = |i: usize, text: &String| At {
                    column: call.name(i),
                    text: text.clone(),
                    is_number: is_number(&self.columns()[i]),
                };
                let why = Why::Rows {
                    rows: several as u64,
                    by: vec![
                        cell(x, &across.texts[across.of_row[k]]),
                        cell(y, &down.texts[down.of_row[k]]),
                    ],
                    values: vec![call.name(value)],
                };
                return Err(call.refused("data", why));
            }
        }
        let numbers = numbers(&self.columns()[value]);
        let number = |k: usize| Some(numbers[rows[k] as usize]).filter(|x| x.is_finite());
        let mut cells: Vec<Option<f64>> = row_of.iter().map(|row| row.and_then(number)).collect();
        let filled = cells.iter().flatten().count();
        if filled == 0 {
            return Err(call.without_points([x, y, value].iter()));
        }
        if is_symmetric {
            let pairs_of = |i: usize| (0..i).map(move |j| (i, j));
            for (i, j) in (0..width).flat_map(pairs_of) {
                let (below, above) = (i * width + j, j * width + i);
                if let (Some(a), Some(b)) = (cells[below], cells[above])
                    && a != b
                {
                    let pair = |row: usize, column: usize, value| Pair {
                        names: (across.texts[column].clone(), down.texts[row].clone()),
                        value,
                    };
                    let why = Why::Asymmetric {
                        pairs: [pair(i, j, a), pair(j, i, b)],
                    };
                    return Err(call.refused("symmetric", why));
                }
                let shared = cells[below].or(cells[above]);
                (cells[below], cells[above]) = (shared, shared);
            }
        }

        let points = cells.iter().flatten().count() as u64;
        let mut config = vec![
            ("xlab", text_of(self.label(x))),
            ("ylab", text_of(self.label(y))),
            ("legend_title", text_of(self.label(value))),
        ];
        config.extend(limits.map(|(_, l)| ("zlim", l)));
        // Whole numbers on a scale of whole limits have no decimals to write.
        let is_whole = |x: f64| x.fract() == 0.0;
        let has_whole_limits = match config.iter().find(|(name, _)| *name == "zlim") {
            Some((_, Literal::List(l))) => l
                .iter()
                .all(|l| matches!(l, Literal::Double(x) if is_whole(x.get()))),
            _ => true,
        };
        let has_whole_cells = cells.iter().flatten().all(|&x| is_whole(x));
        if has_whole_limits && has_whole_cells && call.given("value_digits").is_none() {
            config.push(("value_digits", Literal::Integer(0)));
        }
        call.add_options(
            &mut config,
            &["x", "y", "value", "symmetric", "value_limits"],
        );
        let chart = Chart(Arc::new(Parts {
            kind: call.kind,
            of: vec![call.name(value)],
            by: vec![call.name(x), call.name(y)],
            data: Data::Cells {
                columns: across.texts,
                rows: down.texts,
                values: cells,
            },
            config,
            points,
        }));
        let (all, placed) = (self.rows() as u64, rows.len() as u64);
        let mut notes = call.left_out(all - placed, all, lacking.columns, lacking.is_infinite);
        let gaps = placed - filled as u64;
        if gaps > 0 {
            let missing = GapsMissing {
                kind: call.kind,
                gaps,
                of: placed,
                columns: vec![call.name(value)],
                is_infinite: rows.iter().any(|&r| numbers[r as usize].is_infinite()),
            };
            notes.worded.push(Worded::new(move |s| missing.record(s)));
        }
        Ok((chart, notes))
    }
}

/// `column -> (names, positions)`: the names along a side of a heatmap, and the position of each
/// row among them. Texts stand in the order of their first rows, and the values of any other
/// column in their own order. No cell is missing.
fn side(column: &OwnedColumn) -> Groups {
    if !matches!(column, OwnedColumn::Character(_)) {
        let (texts, of_row) = grouped(column);
        return Groups { texts, of_row };
    }
    let mut at: HashMap<&str, usize> = HashMap::new();
    let mut texts = Vec::new();
    let place = |i| {
        let name = text(column, i).expect("a text");
        *at.entry(name).or_insert_with(|| {
            texts.push(name.to_string());
            texts.len() - 1
        })
    };
    let of_row = (0..column.len()).map(place).collect();
    Groups { texts, of_row }
}

/// Gives both sides the names of both, in one order: that of the levels of two factors that
/// have the same ones, that of numbers or times, or else that of the first appearance over both
/// columns, row by row.
fn join(x: &mut Groups, y: &mut Groups, columns: &[OwnedColumn]) {
    let mut places: [Vec<f64>; 2] = Default::default();
    let is_ordered = match columns {
        [OwnedColumn::Factor(a), OwnedColumn::Factor(b)] => {
            places = [a, b].map(|c| c.codes().iter().map(|&code| f64::from(code)).collect());
            a.levels()[..] == b.levels()[..]
        }
        _ => (columns.iter().zip(&mut places))
            .all(|(c, of)| each_number(c, |x| of.push(x.unwrap_or(f64::NAN)))),
    };
    let mut at: HashMap<&str, f64> = HashMap::new();
    for k in 0..x.of_row.len() {
        for (side, of) in [&*x, &*y].into_iter().zip(&places) {
            let next = at.len() as f64;
            let name = side.texts[side.of_row[k]].as_str();
            at.entry(name)
                .or_insert_with(|| if is_ordered { of[k] } else { next });
        }
    }
    let mut texts: Vec<(&str, f64)> = at.into_iter().collect();
    texts.sort_unstable_by(|a, b| a.1.total_cmp(&b.1));
    let texts: Vec<String> = texts.into_iter().map(|(t, _)| t.to_string()).collect();
    let at: HashMap<&str, usize> = texts.iter().enumerate().map(|(i, t)| (&**t, i)).collect();
    for side in [x, y] {
        let place = |i: &usize| at[side.texts[*i].as_str()];
        side.of_row = side.of_row.iter().map(place).collect();
        side.texts.clone_from(&texts);
    }
}

#[cfg(test)]
mod tests;

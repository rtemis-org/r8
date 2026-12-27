//! The boxes of columns of numbers, by category.

use std::cmp::Reverse;
use std::sync::Arc;

use super::placed::{BY_ROLE, Groups, Lacking};
use super::{Call, as_text};
use crate::rules::Statistics;
use crate::table::chart::refusal::{Excluded, OutliersMissing, Why};
use crate::table::chart::{BoxCell, Chart, Data, MOST_BOX_POINTS, Parts};
use crate::table::owned::{Notes, OwnedColumn, Table, TableError, Worded};

/// The options that stand in a document under another name, beside those of [`BY_ROLE`].
const RENAMED: [(&str, &str); 2] = [("points", "boxpoints"), ("show_mean", "mean_marker")];

/// The most interquartile ranges between a box and the end of its whisker.
const WHISKER: f64 = 1.5;

/// The values of a box, each with the position of its row in the table, in their order.
type Values = Vec<(u32, f64)>;

impl Table {
    /// The boxes that `call` states, one for each category and group, or for each column of
    /// values: the quartiles are those of `distribution()`, by [`Statistics`], and a whisker
    /// ends at the last value within [`WHISKER`] interquartile ranges of its box.
    pub(super) fn boxes(&self, call: &Call) -> Result<(Chart, Notes), TableError> {
        let (value, mut category) = (call.bound("value")?, call.bound("category")?);
        let mut group = call.bound("group")?;
        if value.is_empty() {
            let why = format!("`{}()` needs a column for `value`", call.kind.function());
            return Err(TableError::Parts(why));
        }
        call.numbers("value", &value, false)?;
        if value.len() > 1 && !category.is_empty() {
            let by = Excluded::SeveralValues;
            return Err(call.refused("category", Why::Excluded { by }));
        }
        let limits = call.value_limits()?;
        // The groups of one column of values stand along the axis, which names them.
        if category.is_empty() && value.len() == 1 {
            std::mem::swap(&mut category, &mut group);
        }

        let mut is_named = vec![true; self.rows()];
        let mut lacking = Lacking::default();
        for &i in category.iter().chain(&group) {
            lacking.check(call, i, &mut is_named);
        }
        let placed = call.placed(&category, &group, &is_named)?;
        let levels = placed.groups.as_ref().map(|g| &g.texts);
        let several = levels.map_or(1, Vec::len);
        let mut names = match &placed.categories {
            Some(c) => c.texts.clone(),
            None => value.iter().map(|&i| call.name(i)).collect(),
        };
        // The values of the box of each name and level, by name first.
        let mut samples: Vec<Values> = vec![Vec::new(); names.len() * several];
        for (k, &i) in value.iter().enumerate() {
            let mut is_drawn = is_named.clone();
            lacking.check(call, i, &mut is_drawn);
            let place = |g: &Option<Groups>, at: usize| g.as_ref().map(|g| g.of_row[at]);
            for (at, &row) in placed.rows.iter().enumerate() {
                if is_drawn[row as usize] {
                    let name = place(&placed.categories, at).unwrap_or(k);
                    let level = place(&placed.groups, at).unwrap_or(0);
                    let x = match &self.columns()[i] {
                        OwnedColumn::Integer(x) => f64::from(x[row as usize]),
                        OwnedColumn::Double(x) => x[row as usize],
                        _ => unreachable!("a column of numbers"),
                    };
                    samples[name * several + level].push((row, x));
                }
            }
        }
        let points = samples.iter().map(|x| x.len() as u64).sum();
        if points == 0 {
            return Err(call.without_points(category.iter().chain(&group).chain(&value)));
        }

        let mut order: Vec<usize> = (0..names.len()).collect();
        if let Some(by @ ("mean" | "median")) = call.given("order").and_then(as_text) {
            // Of every value of a name; a name without one stands last.
            let of = |name: usize| {
                let of_name = &samples[name * several..][..several];
                let mut x: Vec<f64> = of_name.iter().flatten().map(|x| x.1).collect();
                Statistics::of(&mut x).map(|s| if by == "mean" { s.mean } else { s.median })
            };
            let of: Vec<Option<f64>> = order.iter().map(|&name| of(name)).collect();
            order.sort_by(|&a, &b| {
                let [a, b] = [a, b].map(|i| Reverse(of[i].unwrap_or(f64::NEG_INFINITY)));
                a.partial_cmp(&b).expect("finite numbers")
            });
        }
        let shown = call.given("points").and_then(as_text).unwrap_or("outliers");
        if shown == "all" && points > MOST_BOX_POINTS {
            return Err(call.refused("points", Why::EveryValue { values: points }));
        }
        let mut cells: Vec<BoxCell> = Vec::new();
        for (variable, &name) in order.iter().enumerate() {
            for level in 0..several {
                let values = &samples[name * several + level];
                cells.extend(cell((variable, level), values, shown));
            }
        }
        let outliers = cells.iter().map(|c| c.points.len() as u64).sum();
        let is_over = outliers > MOST_BOX_POINTS;
        if is_over {
            cells.iter_mut().for_each(|c| c.points = Vec::new());
        }

        names = order
            .iter()
            .map(|&i| std::mem::take(&mut names[i]))
            .collect();
        let along = category.first().map(|&i| self.label(i));
        let up = match value[..] {
            [one] => Some(self.label(one)),
            _ => None,
        };
        let mut config: Vec<_> = call.labels_by_side(along, up).chain(limits).collect();
        let boxpoints = if is_over { "none" } else { shown };
        config.push(("boxpoints", super::text_of(boxpoints)));
        config.extend(call.given("show_mean").map(|l| ("mean_marker", l.clone())));
        let others: Vec<&str> = BY_ROLE.into_iter().chain(RENAMED.map(|r| r.0)).collect();
        call.add_options(&mut config, &[&others[..], &["group"]].concat());
        let chart = Chart(Arc::new(Parts {
            kind: call.kind,
            of: value.iter().map(|&i| call.name(i)).collect(),
            by: (category.iter().chain(&group))
                .map(|&i| call.name(i))
                .collect(),
            data: Data::Boxes {
                names,
                levels: levels.cloned(),
                cells,
            },
            config,
            points,
        }));
        let of = self.rows() as u64 * value.len() as u64;
        let mut notes = call.left_out(of - points, of, lacking.columns, lacking.is_infinite);
        if is_over {
            let missing = OutliersMissing { outliers };
            notes.worded.push(Worded::new(move |s| missing.record(s)));
        }
        Ok((chart, notes))
    }
}

/// The box of `values` at a name and a level, with the points that `shown` states; `None`
/// without a value.
fn cell((name, level): (usize, usize), values: &Values, shown: &str) -> Option<BoxCell> {
    let mut x: Vec<f64> = values.iter().map(|x| x.1).collect();
    let of = Statistics::of(&mut x)?;
    let (q1, q3) = (of.lower_quartile, of.upper_quartile);
    let reach = WHISKER * (q3 - q1);
    // A range past the largest double reaches every value.
    let is_inside = |x: f64| !(x < q1 - reach || x > q3 + reach);
    // A quartile lies between two values, of which the outer one may be outside.
    let ends = (x.iter().copied().filter(|&x| is_inside(x)))
        .fold((q1, q3), |(lo, hi), x| (lo.min(x), hi.max(x)));
    let is_shown = |x: f64| match shown {
        "all" => true,
        "outliers" => !is_inside(x),
        _ => false,
    };
    Some(BoxCell {
        name,
        level,
        stats: [ends.0, q1, of.median, q3, ends.1],
        n: of.n,
        range: x
            .iter()
            .fold((q1, q3), |(lo, hi), &x| (lo.min(x), hi.max(x))),
        mean: of.mean,
        points: values.iter().copied().filter(|x| is_shown(x.1)).collect(),
    })
}

#[cfg(test)]
mod tests;

//! The boxes and the violins of columns of numbers, by category.

use std::sync::Arc;

use super::placed::{BY_ROLE, Groups, Lacking};
use super::{Call, as_text};
use crate::ir::Literal;
use crate::rules::Statistics;
use crate::table::chart::density::density;
use crate::table::chart::refusal::{Excluded, OutliersMissing, Why};
use crate::table::chart::{BoxCell, Chart, ChartKind, Data, MOST_BOX_POINTS, Parts};
use crate::table::owned::{Notes, OwnedColumn, Table, TableError, Worded};

/// The options that stand in a document under another name, beside those of [`BY_ROLE`].
const RENAMED: [&str; 3] = ["points", "show_mean", "show_box"];

/// The most interquartile ranges between a box and the end of its whisker.
const WHISKER: f64 = 1.5;

/// The values of a box, each with the position of its row in the table, in their order.
type Values = Vec<(u32, f64)>;

impl Table {
    /// The boxes that `call` states, one for each category and group, or for each column of
    /// values: the quartiles are those of `distribution()`, by [`Statistics`], and a whisker
    /// ends at the last value within [`WHISKER`] interquartile ranges of its box. A violin is the
    /// density of the same values, from the least to the greatest, by the bandwidth of
    /// `draw_density()`; it stands alone, or behind its box with `show_box`.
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
        let is_on = |name| matches!(call.given(name), Some(Literal::Logical(true)));
        let geometry = (call.kind == ChartKind::Violins).then(|| match is_on("show_box") {
            true => "both",
            false => "violin",
        });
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

        let order = call.ordered(names.len(), |name| {
            let of_name = &samples[name * several..][..several];
            of_name.iter().flatten().map(|x| x.1).collect()
        });
        let shown = call
            .given("points")
            .and_then(as_text)
            .unwrap_or(match geometry {
                Some("violin") => "none",
                _ => "outliers",
            });
        if shown == "all" && points > MOST_BOX_POINTS {
            return Err(call.refused("points", Why::EveryValue { values: points }));
        }
        let mut cells: Vec<BoxCell> = Vec::new();
        for (variable, &name) in order.iter().enumerate() {
            for level in 0..several {
                let values = &samples[name * several + level];
                let made = cell((variable, level), values, shown);
                cells.extend(made.map(|c| BoxCell {
                    profile: geometry.map(|_| profile(call, values)),
                    ..c
                }));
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
        config.extend(geometry.map(|g| ("geometry", super::text_of(g))));
        config.push(("boxpoints", super::text_of(boxpoints)));
        config.extend(call.given("show_mean").map(|l| ("mean_marker", l.clone())));
        let others: Vec<&str> = BY_ROLE.into_iter().chain(RENAMED).collect();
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
            let kind = call.kind;
            let missing = OutliersMissing { kind, outliers };
            notes.worded.push(Worded::new(move |s| missing.record(s)));
        }
        Ok((chart, notes))
    }
}

/// The outline of the violin of `values`, one or more: their density in parts of its highest
/// point. Values that are all equal have one place, which the page draws as a line across.
fn profile(call: &Call, values: &Values) -> (Vec<f64>, Vec<f64>) {
    let mut x: Vec<f64> = values.iter().map(|x| x.1).collect();
    x.sort_unstable_by(f64::total_cmp);
    let ends = (x[0], x[x.len() - 1]);
    let width = call.bandwidth(&mut x.clone()).filter(|_| ends.0 < ends.1);
    let Some(width) = width else {
        return (vec![ends.0], vec![1.0]);
    };
    let (places, mut heights) = density(&x, width, ends);
    let highest = heights.iter().copied().fold(0.0, f64::max);
    heights.iter_mut().for_each(|h| *h /= highest);
    (places, heights)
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
        profile: None,
        points: values.iter().copied().filter(|x| is_shown(x.1)).collect(),
    })
}

#[cfg(test)]
mod tests;

//! The distribution of a column as lines: a heading, then for each bin or level its
//! label, its bar, its count, and its percentage.

use super::{Classes, Distribution, Group};
use crate::access::Access;
use crate::ir::FieldType;
use crate::layout::{
    CUT_FLOOR, LayoutOptions, Words, column_label, cut, display_width, escaped_line, number,
    qualifier, type_role, zone_name,
};
use crate::message::group_digits;
use crate::text::{Line, Role, Span};

/// The most levels that have a line of their own.
const MOST_LEVELS: usize = 20;
/// The most distinct texts of which any has a line.
const MOST_TEXTS: usize = 1_000;
/// The widest print, in which a bar still stands near its count.
const WIDEST: usize = 100;
/// The least width of the bars.
const LEAST_BAR: usize = 10;
/// The spaces between the parts of a line.
const GAP: usize = 2;
/// The blocks of 1 to 7 eighths of a character, from the left.
const EIGHTHS: [char; 7] = ['▏', '▎', '▍', '▌', '▋', '▊', '▉'];

struct Row {
    label: String,
    count: u64,
    /// The missing cells have no bar, and the bars of the other lines keep their scale
    /// in a column that is mostly missing.
    has_bar: bool,
    /// The role of the bar, and of a label that is no value of the column.
    role: Role,
    is_value: bool,
}

/// The lines of the distribution `d` of the column `name` of the type `ty`, whose
/// cells are `cells`, in the unit `unit`.
pub(crate) fn distribution_lines<'a, A: Access<'a>>(
    name: &str,
    ty: &FieldType,
    unit: Option<&str>,
    cells: A,
    d: &Distribution,
    options: &LayoutOptions,
) -> Vec<Line> {
    let words = Words::of(options.syntax);
    // The layout of several groups is not decided, and no call names any.
    let [group] = &d.groups[..] else {
        unreachable!("a distribution without groups of rows has one")
    };
    let mut lines = vec![heading(name, ty, unit, cells, group, words)];
    let rows = match &d.classes {
        Classes::Bins(bins) => rows(
            bins.iter()
                .map(|b| b.label.clone())
                .zip(group.counts.iter().copied()),
            None,
            ty,
            group,
            words,
        ),
        Classes::Levels(levels) if is_number_alone(ty, group) => {
            let texts =
                crate::message::pluralize(levels.len() as u64, "distinct text", "distinct texts");
            lines.push(Line::new(0, vec![Span::new(texts, Role::Muted)]));
            return lines;
        }
        Classes::Levels(levels) => {
            let label = |i: usize| match type_role(ty) {
                Role::TypeBoolean => words.logical(i == 1).to_string(),
                _ => words.cell(escaped_line(&levels[i])),
            };
            let (kept, others) = kept(&group.counts);
            let kept = kept.into_iter().map(|i| (label(i), group.counts[i]));
            rows(kept, others, ty, group, words)
        }
    };
    lines.extend(row_lines(&rows, group.denominator(), options));
    lines
}

/// Whether the levels of a column print as their number alone: those of a column of
/// texts that are all distinct, that are more than [`MOST_TEXTS`], or that are too
/// many for a line each and whose most frequent ones, which would have a line, hold
/// less than a tenth of the cells, as nearly distinct identifiers do.
fn is_number_alone(ty: &FieldType, group: &Group) -> bool {
    // The counts of texts fall.
    let counts = &group.counts;
    if type_role(ty) != Role::TypeString || counts.is_empty() {
        return false;
    }
    let shown: u64 = counts.iter().take(MOST_LEVELS - 1).sum();
    counts[0] == 1
        || counts.len() > MOST_TEXTS
        || (counts.len() > MOST_LEVELS && 10 * shown < counts.iter().sum())
}

/// The positions of the levels that have a line, in their order, and the number and
/// the cells of the others: above [`MOST_LEVELS`], the most frequent ones have a
/// line, the first of a tie before the later.
fn kept(counts: &[u64]) -> (Vec<usize>, Option<(u64, u64)>) {
    if counts.len() <= MOST_LEVELS {
        return ((0..counts.len()).collect(), None);
    }
    let mut at: Vec<usize> = (0..counts.len()).collect();
    at.sort_by_key(|&i| std::cmp::Reverse(counts[i]));
    let others = at.split_off(MOST_LEVELS - 1);
    at.sort_unstable();
    let cells = others.iter().map(|&i| counts[i]).sum();
    (at, Some((others.len() as u64, cells)))
}

/// `crp [mg/L]  double, 1,240 rows, 57 missing`.
fn heading<'a, A: Access<'a>>(
    name: &str,
    ty: &FieldType,
    unit: Option<&str>,
    cells: A,
    d: &Group,
    words: Words,
) -> Line {
    let inner = match ty {
        FieldType::Option { inner, .. } => inner,
        ty => ty,
    };
    let of = match inner {
        FieldType::PosixctOpen { .. } => {
            Some(zone_name(inner, cells).unwrap_or_else(|| "zone unset".to_string()))
        }
        ty => qualifier(None, ty),
    };
    let mut spans = vec![Span::new(escaped_line(name), Role::ColumnName)];
    if let Some(unit) = unit {
        spans.push(Span::new(format!(" [{unit}]"), Role::Summary));
    }
    spans.push(Span::new("  ", Role::Plain));
    let label = match inner.factor_parts() {
        Some((_, true)) => "ordered".to_string(),
        _ => column_label(inner, words.notation),
    };
    spans.push(Span::new(label, type_role(inner)));
    let mut rest = of.map_or(String::new(), |of| format!(" ({of})"));
    let rows = crate::message::pluralize(d.rows, "row", "rows");
    rest.push_str(&format!(", {rows}"));
    if d.missing > 0 {
        rest.push_str(&format!(", {} {}", group_digits(d.missing), words.missing));
    }
    spans.push(Span::new(rest, Role::Summary));
    Line::new(0, spans)
}

/// The labels and the counts of the lines: the bins or the levels `values`, the merged
/// levels, the cells that are no finite number, and the missing cells.
fn rows(
    values: impl Iterator<Item = (String, u64)>,
    others: Option<(u64, u64)>,
    ty: &FieldType,
    d: &Group,
    words: Words,
) -> Vec<Row> {
    let value = |(label, count)| Row {
        label,
        count,
        has_bar: true,
        role: type_role(ty),
        is_value: true,
    };
    let mut rows: Vec<Row> = values.map(value).collect();
    let mut other = |label: String, count, role| {
        rows.push(Row {
            label,
            count,
            has_bar: role != Role::Missing,
            role,
            is_value: false,
        });
    };
    if let Some((levels, count)) = others {
        let levels = crate::message::pluralize(levels, "level", "levels");
        other(format!("others ({levels})"), count, Role::Muted);
    }
    let not_finite = [
        (f64::NAN, d.nan),
        (f64::NEG_INFINITY, d.negative_infinite),
        (f64::INFINITY, d.positive_infinite),
    ];
    for (x, count) in not_finite {
        if count > 0 {
            other(number(x), count, Role::Muted);
        }
    }
    if d.missing > 0 {
        other(words.missing.to_string(), d.missing, Role::Missing);
    }
    rows
}

/// The lines of `rows` within the width of `options`: a percentage of `of` where a
/// bar keeps [`LEAST_BAR`] characters beside it, and labels cut where a bar does not
/// keep them without it.
fn row_lines(rows: &[Row], of: u64, options: &LayoutOptions) -> Vec<Line> {
    let widest = |text: &dyn Fn(&Row) -> usize| rows.iter().map(text).max().unwrap_or(0);
    let count_width = widest(&|r| group_digits(r.count).len());
    let label_width = widest(&|r| display_width(&r.label));
    const PERCENT: usize = "100.0%".len() + GAP;
    let beside = GAP + GAP + count_width;
    let room = options.width.min(WIDEST).saturating_sub(beside);
    let is_percent_shown = of > 0 && room >= label_width + PERCENT + LEAST_BAR;
    let room = if is_percent_shown {
        room - PERCENT
    } else {
        room
    };
    let label_width = label_width.min(room.saturating_sub(LEAST_BAR).max(CUT_FLOOR));
    let bar_width = room.saturating_sub(label_width).max(1);
    let with_bar = rows.iter().filter(|r| r.has_bar);
    let most = with_bar.map(|r| r.count).max().unwrap_or(0);
    let line = |r: &Row| {
        let label = cut(&r.label, label_width, options.unicode);
        let pad = " ".repeat(label_width - display_width(&label).min(label_width));
        let bar = match r.has_bar {
            true => bar(r.count, most, bar_width, options.unicode),
            false => String::new(),
        };
        let rest = " ".repeat(bar_width - display_width(&bar) + GAP);
        let mut numbers = format!("{rest}{:>count_width$}", group_digits(r.count));
        if is_percent_shown {
            let percent = 100.0 * r.count as f64 / of as f64;
            numbers.push_str(&format!("{:>PERCENT$}", format!("{percent:.1}%")));
        }
        let label_role = if r.is_value { Role::Plain } else { r.role };
        let spans = vec![
            Span::new(pad, Role::Plain),
            Span::new(label, label_role),
            Span::new("  ", Role::Plain),
            Span::new(bar, r.role),
            Span::new(numbers, Role::Plain),
        ];
        Line::new(0, spans)
    };
    rows.iter().map(line).collect()
}

/// The bar of `count` on a scale where `most` takes `width` characters: blocks in
/// eighths of a character, or `#` where `unicode` is false. A count above zero has at
/// least the smallest mark.
fn bar(count: u64, most: u64, width: usize, unicode: bool) -> String {
    if count == 0 {
        return String::new();
    }
    let parts = if unicode { 8 } else { 1 };
    let (count, most) = (u128::from(count), u128::from(most));
    let full = (width * parts) as u128;
    // To the nearest part.
    let at = ((2 * count * full + most) / (2 * most)).max(1) as usize;
    let mut bar = if unicode { "█" } else { "#" }.repeat(at / parts);
    if let Some(eighth) = (at % parts).checked_sub(1) {
        bar.push(EIGHTHS[eighth]);
    }
    bar
}

#[cfg(test)]
mod tests;

//! The distributions of columns as lines: of a few, for each a heading, then for each bin
//! or level its label, its bar, its count, and its percentage; of many, one line for each.
//! A column of numbers has its statistics above the bars, or its mean and its standard
//! deviation at the end of its line.

use super::{
    Bin, Classes, ColumnDistribution, Distribution, Distributions, Group, MOST_CHARTS, MOST_LINES,
    NoDistribution,
};
use crate::diagnostic::call::{call, reference};
use crate::ir::FieldType;
use crate::layout::{
    CUT_FLOOR, LayoutOptions, Words, column_label, cut, display_width, escaped_line, is_plain,
    number, type_role,
};
use crate::message::group_digits;
use crate::rules::Statistics;
use crate::text::{Line, Role, Span, Text};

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
/// The name of the counts.
const ROWS: &str = "rows";
/// The width of a percentage and of the spaces before it.
const PERCENT: usize = "100.0".len() + GAP;
/// The most levels that the one line of a column names.
const MOST_SHARES: usize = 3;
/// The function of every host that gives [`Distributions`].
const FUNCTION: &str = "R8::distribution";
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

impl Distributions {
    /// `(distributions, options) -> text`: a chart of each column, or a line for each,
    /// in the width that `options` states. The last line of a list gives the call that
    /// draws one column of the table that the caller writes as `table`.
    pub fn layout(&self, table: &str, options: &LayoutOptions) -> Text {
        let is_list = self.is_whole || self.asked > MOST_CHARTS;
        let lines = match is_list {
            true => list(self, table, options),
            false => {
                let charts = self.columns.iter().map(|c| chart(c, options));
                charts.collect::<Vec<_>>().join(&Line::new(0, vec![]))
            }
        };
        Text { lines }
    }
}

/// The chart of the column `c`: its heading, then a line for each bin or level.
fn chart(c: &ColumnDistribution, options: &LayoutOptions) -> Vec<Line> {
    let words = Words::of(options.syntax);
    let mut lines = vec![heading(c, words)];
    let note = |text: String, role| Line::new(0, vec![Span::new(text, role)]);
    let d = match &c.counts {
        Ok(d) => d,
        Err(why) => {
            lines.push(note(not_counted(*why).to_string(), Role::Muted));
            return lines;
        }
    };
    let group = only_group(d);
    if let Some(number) = distinct(&c.ty, d) {
        lines.push(note(number, Role::Muted));
        return lines;
    }
    if let Some(statistics) = &group.statistics {
        let parts = statistic_parts(statistics, group, words);
        lines.extend((wrapped(&parts, ", ", options.width)).map(|l| note(l, Role::Summary)));
    }
    let rows = match &d.classes {
        Classes::Bins(bins) => {
            let labels = bins.iter().map(|b| b.label.clone());
            let bins = labels.zip(group.counts.iter().copied());
            rows(bins, None, &c.ty, group, words)
        }
        Classes::Levels(levels) => {
            let (kept, others) = kept(&group.counts);
            let kept =
                (kept.into_iter()).map(|i| (level(&c.ty, levels, i, words), group.counts[i]));
            rows(kept, others, &c.ty, group, words)
        }
    };
    if !rows.is_empty() {
        lines.extend(row_lines(&rows, group, words, options));
    }
    lines
}

/// The statistics above the bars of a column of numbers, and how many numbers they are of
/// where a cell is `NaN` or infinite.
fn statistic_parts(x: &Statistics, group: &Group, words: Words) -> Vec<String> {
    let text = |v: f64| statistic(v, x);
    let sd = x.sd.map_or(words.missing.to_string(), text);
    let mut parts = vec![
        format!("mean {}", text(x.mean)),
        format!("sd {sd}"),
        format!("median {}", text(x.median)),
        format!(
            "quartiles {} and {}",
            text(x.lower_quartile),
            text(x.upper_quartile)
        ),
    ];
    if group.not_finite().next().is_some() {
        let of = crate::message::pluralize(x.n, "finite value", "finite values");
        parts.push(format!("of {of}"));
    }
    parts
}

/// `43.92 (5.46)`: the mean and the standard deviation.
fn mean_and_sd(x: &Statistics, words: Words) -> String {
    let sd = (x.sd).map_or(words.missing.to_string(), |sd| statistic(sd, x));
    format!("{} ({sd})", statistic(x.mean, x))
}

/// The text of `v`, one of the statistics `x`: with the decimals of three significant digits
/// of the standard deviation, or of the mean where that is 0 or missing, and two at least;
/// by its own digits where a table would write the deviation so.
fn statistic(v: f64, x: &Statistics) -> String {
    let scale = x.sd.filter(|sd| *sd > 0.0).unwrap_or(x.mean);
    if !is_plain(scale) || v.abs() >= 1e9 {
        return number(v);
    }
    let first = match scale {
        0.0 => 0,
        _ => scale.abs().log10().floor() as i32,
    };
    let decimals = (2 - first).max(2) as usize;
    let text = format!("{v:.decimals$}");
    match text.trim_start_matches(['-', '0', '.']) {
        "" => text.trim_start_matches('-').to_string(),
        _ => text,
    }
}

/// `parts` joined by `between`, on as many lines as the width takes.
fn wrapped(parts: &[String], between: &str, width: usize) -> impl Iterator<Item = String> {
    let mut lines: Vec<String> = Vec::new();
    for part in parts {
        match lines.last_mut() {
            Some(l) if display_width(l) + between.len() + display_width(part) < width => {
                l.push_str(between);
                l.push_str(part);
            }
            _ => lines.push(part.clone()),
        }
    }
    let last = lines.len().saturating_sub(1);
    let end = between.trim_end().to_string();
    (lines.into_iter().enumerate()).map(move |(k, l)| if k < last { l + &end } else { l })
}

/// The counts of every row.
fn only_group(d: &Distribution) -> &Group {
    // The layout of several groups is not decided, and no call names any.
    let [group] = &d.groups[..] else {
        unreachable!("a distribution without groups of rows has one")
    };
    group
}

/// What a print shows in place of the counts of a column.
fn not_counted(why: NoDistribution) -> &'static str {
    match why {
        NoDistribution::Sensitive => "<sensitive>",
        NoDistribution::Type => "a type without a distribution",
        NoDistribution::Unread => "no distribution: a value does not match the column's type",
    }
}

/// The level `i` of `levels` as a cell of the column shows it.
fn level(ty: &FieldType, levels: &[String], i: usize, words: Words) -> String {
    match type_role(ty) {
        Role::TypeBoolean => words.logical(i == 1).to_string(),
        _ => words.cell(escaped_line(&levels[i])),
    }
}

/// The number of the distinct values of a column that prints it alone.
fn distinct(ty: &FieldType, d: &Distribution) -> Option<String> {
    let Classes::Levels(levels) = &d.classes else {
        return None;
    };
    let count = levels.len() as u64;
    let text = || crate::message::pluralize(count, "distinct value", "distinct values");
    is_number_alone(ty, only_group(d)).then(text)
}

/// The percentage of `count` cells in `of`: a whole number where `of` is 200 or fewer, and
/// one decimal above, a half rounded up. A count above 0 is no 0.
fn percentage(count: u64, of: u64) -> String {
    let (is_whole, scale) = (of <= 200, if of <= 200 { 100 } else { 1000 });
    let (count, of) = (u128::from(count), u128::from(of));
    let x = (2 * count * scale + of) / (2 * of);
    match (x, is_whole) {
        (0, true) if count > 0 => "<1".to_string(),
        (0, false) if count > 0 => "<0.1".to_string(),
        (x, true) => x.to_string(),
        (x, false) => format!("{}.{}", x / 10, x % 10),
    }
}

/// A line for each column: its name, its type, its missing cells, and its distribution.
fn list(d: &Distributions, table: &str, options: &LayoutOptions) -> Vec<Line> {
    let words = Words::of(options.syntax);
    let width = options.width;
    let columns = crate::message::pluralize(d.asked as u64, "column", "columns");
    let rows = crate::message::pluralize(d.rows, "row", "rows");
    let muted = |text: String| Line::new(0, vec![Span::new(text, Role::Muted)]);
    let mut lines = vec![muted(format!("{columns}, {rows}"))];
    if d.columns.is_empty() {
        return lines;
    }
    let name = |c: &ColumnDistribution| {
        let unit = (c.unit.as_ref()).map_or(String::new(), |u| format!(" [{u}]"));
        cut(
            &format!("{}{unit}", escaped_line(&c.name)),
            (width / 3).max(CUT_FLOOR),
            options.unicode,
        )
    };
    let cells: Vec<[String; 3]> = (d.columns.iter())
        .map(|c| [name(c), type_label(&c.ty, words), group_digits(c.missing)])
        .collect();
    let heads = ["column", "type", words.missing];
    let widths = [0, 1, 2].map(|k| {
        let cells = cells.iter().map(|c| display_width(&c[k]));
        cells.max().unwrap_or(0).max(heads[k].len())
    });
    let room = width
        .saturating_sub(widths.iter().sum::<usize>() + 3 * GAP)
        .max(LEAST_BAR);
    let line = |cells: [&str; 3], roles: [Role; 3], rest: Vec<Span>| {
        let pad = |k: usize| " ".repeat(widths[k] - display_width(cells[k]));
        let [name, ty, missing] = cells;
        let mut spans = vec![
            Span::new(name, roles[0]),
            Span::new(format!("{}  ", pad(0)), Role::Plain),
            Span::new(ty, roles[1]),
            Span::new(format!("{}  {}", pad(1), pad(2)), Role::Plain),
            Span::new(missing, roles[2]),
            Span::new("  ", Role::Plain),
        ];
        spans.extend(rest);
        Line::new(0, spans)
    };
    let head = vec![Span::new(
        cut("distribution", room, options.unicode),
        Role::Muted,
    )];
    lines.push(line(heads, [Role::Muted; 3], head));
    let plots = Plots::of(&d.columns, room, words, options);
    for (c, [name, ty, missing]) in d.columns.iter().zip(&cells) {
        let roles = [Role::ColumnName, type_role(&c.ty), Role::Plain];
        lines.push(line(
            [name, ty, missing],
            roles,
            in_one_line(c, &plots, words, options),
        ));
    }
    lines.extend(wrapped(&legend(&d.columns, &plots), "; ", width).map(muted));
    if let more @ 1.. = d.asked - d.columns.len() {
        let more = crate::message::pluralize(more as u64, "more column", "more columns");
        let columns = options.syntax.name("columns");
        lines.push(muted(format!(
            "{more} not shown. Name up to {MOST_LINES} in {columns} to choose which."
        )));
    }
    let is_drawn = |c: &&ColumnDistribution| match &c.counts {
        Ok(d) => distinct(&c.ty, d).is_none(),
        Err(_) => false,
    };
    if let Some(c) = d.columns.iter().find(is_drawn) {
        let call = call(FUNCTION, &[("", reference(table)), ("", (&c.name).into())]);
        lines.push(muted(format!(
            "{} draws one column.",
            options.syntax.call(&call)
        )));
    }
    lines
}

/// What the line below the table names of the numbers in it.
fn legend(columns: &[ColumnDistribution], plots: &Plots) -> Vec<String> {
    let counted = |c: &ColumnDistribution, is_bins: bool| match &c.counts {
        Ok(d) => {
            let is_shown = only_group(d).denominator() > 0 && distinct(&c.ty, d).is_none();
            is_shown && matches!(d.classes, Classes::Bins(_)) == is_bins
        }
        Err(_) => false,
    };
    let has_plot = plots.has_ends && columns.iter().any(|c| counted(c, true));
    let bins = match (has_plot, plots.has_means) {
        (true, true) => "first bin's start, plot, last bin's end, mean (sd)",
        (true, false) => "first bin's start, plot, last bin's end",
        (false, _) => "",
    };
    let levels = match columns.iter().any(|c| counted(c, false)) {
        true => "% of the rows not missing",
        false => "",
    };
    let parts = [bins, levels].into_iter().filter(|p| !p.is_empty());
    parts.map(str::to_string).collect()
}

/// The plot of a column of bins: the ends of its bins around its bars, then the counts of its
/// cells that are no finite number; and its mean and its standard deviation.
struct Plot {
    start: String,
    bars: String,
    end: String,
    mean: Option<String>,
}

impl Plot {
    /// `None` where no cell has a bin.
    fn of(c: &ColumnDistribution, words: Words, options: &LayoutOptions) -> Option<Plot> {
        let group = only_group(c.counts.as_ref().ok()?);
        let Classes::Bins(bins) = &c.counts.as_ref().ok()?.classes else {
            return None;
        };
        let (first, last) = (bins.first()?, bins.last()?);
        let (start, mut end) = match bins.len() {
            1 => (first.label.clone(), String::new()),
            _ => (first.start().to_string(), last.end().to_string()),
        };
        end.push_str(&not_finite(group));
        Some(Plot {
            start,
            bars: crate::layout::bar_line(&group.counts, options.unicode),
            end: end.trim_start_matches(", ").to_string(),
            mean: (group.statistics.as_ref()).map(|x| mean_and_sd(x, words)),
        })
    }

    /// The width of the plot between the ends of its bins.
    fn long(&self) -> usize {
        let parts = [&self.start, &self.bars, &self.end];
        parts.map(|p| display_width(p)).iter().sum::<usize>() + 2
    }
}

/// The parts of the plots of a list, which stand in columns.
struct Plots {
    /// The width of the column.
    width: usize,
    /// The widths to which the parts [`Plot::start`], [`Plot::bars`], and [`Plot::end`] are
    /// padded: 0 in a list so narrow that the plots do not align. A plot that fits then
    /// stands between the ends of its bins, and another one is its bars alone.
    widths: [usize; 3],
    /// Whether a plot stands between the ends of its bins.
    has_ends: bool,
    /// Whether the means stand in the list, which leaves them out of every line where one
    /// has no room.
    has_means: bool,
}

impl Plots {
    /// The plots start in one column. Where the means then have no room, the plots of numbers
    /// alone do, since those of dates, whose ends are longer, have no mean; and where they
    /// still have none, the list has no means.
    fn of(
        columns: &[ColumnDistribution],
        width: usize,
        words: Words,
        options: &LayoutOptions,
    ) -> Plots {
        let plots = columns.iter().filter_map(|c| Plot::of(c, words, options));
        let plots: Vec<Plot> = plots.collect();
        let widest = |part: fn(&Plot) -> &str, with_mean: bool| {
            let of = plots.iter().filter(|p| !with_mean || p.mean.is_some());
            of.map(|p| display_width(part(p))).max().unwrap_or(0)
        };
        let bars = widest(|p| &p.bars, false);
        let end = widest(|p| &p.end, true);
        let mean = widest(|p| p.mean.as_deref().unwrap_or(""), true);
        // The last character of each plot, and of the means where they stand.
        let fits = |start: usize, has_means: bool| {
            let at = |p: &Plot| start.max(display_width(&p.start)) + bars + 2;
            let ends = plots.iter().map(|p| match (has_means, &p.mean) {
                (true, Some(_)) => at(p) + end + GAP + mean,
                _ => at(p) + display_width(&p.end),
            });
            ends.max().unwrap_or(0) <= width
        };
        let starts = [false, true].map(|with_mean| widest(|p| &p.start, with_mean));
        let has_means = mean > 0;
        let (start, has_means) = match starts.into_iter().find(|&s| has_means && fits(s, true)) {
            Some(start) => (Some(start), true),
            None => (Some(starts[0]).filter(|&s| fits(s, false)), false),
        };
        Plots {
            width,
            widths: start.map_or([0; 3], |start| [start, bars, end]),
            has_ends: plots.iter().any(|p| p.long() <= width),
            has_means,
        }
    }

    /// The line of `plot`, whose bars have the role `role`.
    fn line(&self, plot: Plot, role: Role, unicode: bool) -> Vec<Span> {
        if plot.long() > self.width {
            return vec![Span::new(cut(&plot.bars, self.width, unicode), role)];
        }
        let [start, bars, end] = self.widths;
        let pad = |to: usize, text: &str| " ".repeat(to.saturating_sub(display_width(text)));
        let before = format!("{}{} ", pad(start, &plot.start), plot.start);
        let mut after = String::new();
        let mean = plot.mean.filter(|_| self.has_means);
        if !plot.end.is_empty() || mean.is_some() {
            after = format!("{} {}", pad(bars, &plot.bars), plot.end);
        }
        if let Some(mean) = mean {
            after.push_str(&format!("{}  {mean}", pad(end, &plot.end)));
        }
        vec![
            Span::new(before, Role::Plain),
            Span::new(plot.bars, role),
            Span::new(after, Role::Plain),
        ]
    }
}

/// `, 2 NaN, 1 Inf`: the counts of the cells that are no finite number.
fn not_finite(group: &Group) -> String {
    (group.not_finite())
        .map(|(x, n)| format!(", {} {}", group_digits(n), number(x)))
        .collect()
}

/// The distribution of the column `c` in the column of `plots`: the ends of its bins with a
/// bar for each between them, its most frequent levels, or the number of its values.
fn in_one_line(
    c: &ColumnDistribution,
    plots: &Plots,
    words: Words,
    options: &LayoutOptions,
) -> Vec<Span> {
    let width = plots.width;
    let one = |text: &str, role| vec![Span::new(cut(text, width, options.unicode), role)];
    let d = match &c.counts {
        Ok(d) => d,
        Err(why) => return one(not_counted(*why), Role::Muted),
    };
    let group = only_group(d);
    if let Some(number) = distinct(&c.ty, d) {
        return one(&number, Role::Plain);
    }
    if group.denominator() == 0 {
        return one("no values", Role::Muted);
    }
    match &d.classes {
        Classes::Bins(_) => match Plot::of(c, words, options) {
            Some(plot) => plots.line(plot, type_role(&c.ty), options.unicode),
            None => one(not_finite(group).trim_start_matches(", "), Role::Plain),
        },
        Classes::Levels(levels) => {
            let mut at: Vec<usize> = (0..levels.len()).filter(|&i| group.counts[i] > 0).collect();
            at.sort_by_key(|&i| std::cmp::Reverse(group.counts[i]));
            let text = |shown: usize| {
                let share = |&i: &usize| {
                    let percent = percentage(group.counts[i], group.denominator());
                    format!("{} {percent}%", level(&c.ty, levels, i, words))
                };
                let mut parts: Vec<String> = at.iter().take(shown).map(share).collect();
                if let more @ 1.. = levels.len() - parts.len() {
                    parts.push(format!("{} more", group_digits(more as u64)));
                }
                parts.join(", ")
            };
            let fits = |shown: &usize| display_width(&text(*shown)) <= width;
            let shown = (1..=MOST_SHARES).rev().find(fits).unwrap_or(1);
            one(&text(shown), Role::Plain)
        }
    }
}

impl Group {
    /// The numbers that are not finite, each with its count above 0.
    fn not_finite(&self) -> impl Iterator<Item = (f64, u64)> {
        let counts = [
            (f64::NAN, self.nan),
            (f64::NEG_INFINITY, self.negative_infinite),
            (f64::INFINITY, self.positive_infinite),
        ];
        counts.into_iter().filter(|(_, n)| *n > 0)
    }
}

impl Bin {
    /// The least value of the bin, as its label states it: `20` of `20 to 24`.
    fn start(&self) -> &str {
        match self.label.contains(" to ") {
            true => &self.lower.text,
            false => &self.label,
        }
    }

    /// The end of the bin, as its label states it: `24` of `20 to 24`, and `25` of
    /// `20 to <25`.
    fn end(&self) -> &str {
        match self.label.split_once(" to ") {
            Some((_, end)) if end.starts_with('<') => &self.upper.text,
            Some((_, end)) => end,
            None => &self.label,
        }
    }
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

/// `crp [mg/L]  double, 1,240 rows, 57 missing (4.6% of all rows)`.
fn heading(c: &ColumnDistribution, words: Words) -> Line {
    let mut spans = vec![Span::new(escaped_line(&c.name), Role::ColumnName)];
    if let Some(unit) = &c.unit {
        spans.push(Span::new(format!(" [{unit}]"), Role::Summary));
    }
    spans.push(Span::new("  ", Role::Plain));
    spans.push(Span::new(type_label(&c.ty, words), type_role(&c.ty)));
    let mut rest = (c.qualifier.as_ref()).map_or(String::new(), |of| format!(" ({of})"));
    let rows = crate::message::pluralize(c.rows, "row", "rows");
    rest.push_str(&format!(", {rows}"));
    if let missing @ 1.. = c.missing {
        let share = percentage(missing, c.rows);
        let missing = format!("{} {}", group_digits(missing), words.missing);
        rest.push_str(&format!(", {missing} ({share}% of all rows)"));
    }
    spans.push(Span::new(rest, Role::Summary));
    Line::new(0, spans)
}

fn type_label(ty: &FieldType, words: Words) -> String {
    match ty.factor_parts() {
        Some((_, true)) => "ordered".to_string(),
        _ => column_label(ty, words.notation),
    }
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
    for (x, count) in d.not_finite() {
        other(number(x), count, Role::Muted);
    }
    if d.missing > 0 {
        other(words.missing.to_string(), d.missing, Role::Missing);
    }
    rows
}

/// The lines of `rows` within the width of `options`, below a line that names their
/// numbers: a percentage of the cells of `group` that are not missing where a bar keeps
/// [`LEAST_BAR`] characters beside it, and labels cut where a bar does not keep them
/// without it.
fn row_lines(rows: &[Row], group: &Group, words: Words, options: &LayoutOptions) -> Vec<Line> {
    let of = group.denominator();
    let head = match group.missing {
        0 => "% of all rows".to_string(),
        _ => format!("% of {} not {}", group_digits(of), words.missing),
    };
    let widest = |text: &dyn Fn(&Row) -> usize| rows.iter().map(text).max().unwrap_or(0);
    let count_width = widest(&|r| group_digits(r.count).len()).max(ROWS.len());
    let label_width = widest(&|r| display_width(&r.label));
    let percent_width = head.len() + GAP;
    let beside = GAP + GAP + count_width;
    let room = options.width.min(WIDEST).saturating_sub(beside);
    let is_percent_shown = of > 0 && room >= label_width + percent_width + LEAST_BAR;
    let room = if is_percent_shown {
        room - percent_width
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
        // The missing cells are none of those that the percentages are of.
        if is_percent_shown && r.has_bar {
            numbers.push_str(&format!("{:>PERCENT$}", percentage(r.count, of)));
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
    let mut heads = format!(
        "{}{ROWS:>count_width$}",
        " ".repeat(label_width + GAP + bar_width + GAP)
    );
    if is_percent_shown {
        heads.push_str(&format!("  {head}"));
    }
    let heads = Line::new(0, vec![Span::new(heads, Role::Muted)]);
    std::iter::once(heads)
        .chain(rows.iter().map(line))
        .collect()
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

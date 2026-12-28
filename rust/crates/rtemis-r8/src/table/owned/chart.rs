//! The charts of the columns of a table.

use std::collections::HashSet;
use std::sync::Arc;

use super::error::Swap;
use super::extract::{columns_at, taken};
use super::{Error, Notes, OwnedColumn, Table, TableError, Worded};
use crate::access::{is_sensitive, valid_date};
use crate::canonical::date_days;
use crate::civil;
use crate::ir::{Double, FieldDef, Literal, LiteralRef, ParamDef};
use crate::layout::unit_beside;
use crate::name_index::{NameIndex, find_at};
use crate::problem::Neutral;
use crate::table::chart::refusal::{
    COLUMN_TYPE, ChartRefusal, Excluded, NO_POINTS, PointsMissing, Why,
};
use crate::table::chart::{
    Chart, ChartColumn, ChartKind, Data, MOST_CATEGORIES, MOST_GROUPS, MOST_POINTS, MOST_SIDE,
    Parts, Role, is_number, is_time, milliseconds, text,
};
use crate::validate::{Options, RuleCache, check_argument_access};

mod bars;
mod boxes;
mod density;
mod fits;
mod heatmap;
mod histogram;
mod lines;
mod placed;
mod survival;

use fits::{OF_A_FIT, numbers};

/// The most characters of a description that labels an axis. A longer one leaves the label
/// to the column's name.
const LONGEST_LABEL: usize = 60;

impl Table {
    /// `(table, kind, arguments) -> (chart, notes)`: the chart of the kind `kind` that
    /// `arguments` states, each a name of [`ChartKind::parameters()`] but `data` with its
    /// value. An argument whose value is [`Literal::Null`] counts as left out.
    ///
    /// A point is drawn where every column that places, sizes, or colors it has a finite
    /// value. The notes state how many points are left out.
    ///
    /// The refusals: a name that is no parameter, or a value of another type; a name that no
    /// column has; a sensitive column; a column of another kind than its parameter takes;
    /// two arguments that exclude each other; more points than [`MOST_POINTS`] or more
    /// groups than [`MOST_GROUPS`]; more categories than [`MOST_CATEGORIES`], or than [`MOST_SIDE`] on a side of a heatmap; several rows
    /// for one bar, or for one point of a line; every value beside its box, above [`MOST_BOX_POINTS`]; a column of events
    /// that are not logical; and a table that gives no point.
    ///
    /// [`MOST_BOX_POINTS`]: crate::table::chart::MOST_BOX_POINTS
    pub fn draw(
        &self,
        kind: ChartKind,
        arguments: &[(&str, Literal)],
    ) -> Result<(Chart, Notes), Error> {
        self.drawn(kind, arguments).map_err(|why| {
            let swap = self.swap(kind, arguments, &why);
            why.of_call(kind.qualified(), self).with_swap(swap)
        })
    }

    /// The chart that [`Table::draw()`] gives, or why there is none.
    fn drawn(
        &self,
        kind: ChartKind,
        arguments: &[(&str, Literal)],
    ) -> Result<(Chart, Notes), TableError> {
        self.check_options(kind, arguments)?;
        let call = Call {
            table: self,
            kind,
            arguments,
        };
        match kind {
            ChartKind::Scatter => self.scatter(&call),
            ChartKind::Lines => self.lines(&call),
            ChartKind::Histogram => self.histogram(&call),
            ChartKind::Density => self.density(&call),
            ChartKind::Bars => self.bars(&call),
            ChartKind::Boxes | ChartKind::Violins => self.boxes(&call),
            ChartKind::Heatmap => self.heatmap(&call),
            ChartKind::Survival => self.survival(&call),
        }
    }

    /// The two arguments that give the chart where each takes the column of the other, for
    /// a call that `why` refuses for the kind of a column. `None` where no two do, or
    /// several.
    ///
    /// A table without rows has no point to draw, and its columns decide alone.
    fn swap(
        &self,
        kind: ChartKind,
        arguments: &[(&str, Literal)],
        why: &TableError,
    ) -> Option<Swap> {
        let TableError::Worded(why) = why else {
            return None;
        };
        let why = why.diagnostic(&Neutral);
        if why.code != COLUMN_TYPE {
            return None;
        }
        let refused = why.argument?;
        let of = arguments.iter().position(|(n, _)| **n == *refused)?;
        let column = one_name(&arguments[of].1)?;
        let is_logical = || {
            let i = self.names().iter().position(|n| n == column);
            i.is_some_and(|i| matches!(self.columns()[i], OwnedColumn::Logical(_)))
        };
        // `group` takes the place of `color`, and `fit` draws logical values.
        if kind == ChartKind::Scatter && (refused == "color" || refused == "y" && is_logical()) {
            return None;
        }
        let takes_column = |name: &str| {
            kind.parameters().iter().any(|p| {
                matches!(p, ParamDef::Full(p) if p.columns_of.is_some()) && p.name() == name
            })
        };
        let mut found = None;
        for (at, (name, value)) in arguments.iter().enumerate() {
            let Some(other) = one_name(value).filter(|o| at != of && *o != column) else {
                continue;
            };
            if !takes_column(name) {
                continue;
            }
            let mut swapped = arguments.to_vec();
            swapped[of].1 = named_as(&arguments[of].1, other);
            swapped[at].1 = named_as(value, column);
            let is_drawn = match self.drawn(kind, &swapped) {
                Ok(_) => true,
                Err(TableError::Worded(why)) => {
                    self.rows() == 0 && why.diagnostic(&Neutral).code == NO_POINTS
                }
                Err(_) => false,
            };
            if is_drawn {
                let swap = Swap {
                    arguments: [refused.to_string(), name.to_string()],
                    columns: [other.to_string(), column.to_string()],
                };
                if found.replace(swap).is_some() {
                    return None;
                }
            }
        }
        found
    }

    /// The chart of points that `call` states.
    fn scatter(&self, call: &Call) -> Result<(Chart, Notes), TableError> {
        let kind = call.kind;
        let given = |name: &str| call.given(name);
        let refused = |argument, why| call.refused(argument, why);
        let bound = |name| call.bound(name);
        let name = |i: usize| self.names().get(i).to_string();
        let cells = |i: usize| &self.columns()[i];
        let (x, y) = (bound("x")?, bound("y")?);
        let (size, group) = (bound("size")?, bound("group")?);
        let (color, hover) = (bound("color")?, bound("hover")?);
        let (&[x], [_, ..]) = (&x[..], &y[..]) else {
            let why = format!(
                "`{}()` needs a column for `x` and one for `y`",
                kind.function()
            );
            return Err(TableError::Parts(why));
        };
        call.numbers("x", &[x], true)?;
        let asked = call.asked_fit(x)?;
        // A fit takes logical values too, as 0 and 1.
        let is_event = |i: usize| asked.is_some() && matches!(cells(i), OwnedColumn::Logical(_));
        let of_numbers: Vec<usize> = y.iter().copied().filter(|&i| !is_event(i)).collect();
        call.numbers("y", &of_numbers, false)?;
        call.numbers("size", &size, false)?;
        call.numbers("color", &color, false)?;
        let exclusions = [
            ("color", !group.is_empty(), Excluded::Group),
            ("color", y.len() > 1, Excluded::SeveralY),
            ("equal_axes", is_time(cells(x)), Excluded::Times),
        ];
        for (argument, is_excluded, by) in exclusions {
            let is_given = given(argument).is_some_and(|l| *l != Literal::Logical(false));
            if is_excluded && is_given {
                return Err(refused(argument, Why::Excluded { by }));
            }
        }
        let limited = call.axis_limits(is_time(cells(x)))?;
        if let [i] = size[..]
            && is_negative(cells(i))
        {
            return Err(refused("size", Why::Negative { column: name(i) }));
        }

        // The rows that have what every series reads, then the points of each series.
        let shared: Vec<usize> = [&[x][..], &size, &group, &color].concat();
        let mut is_complete = vec![true; self.rows()];
        let mut lacking: Vec<usize> = Vec::new();
        let mut is_infinite = false;
        for &i in &shared {
            let is_lacking = complete(cells(i), &mut is_complete, &mut is_infinite);
            if is_lacking && !lacking.contains(&i) {
                lacking.push(i);
            }
        }
        let mut points = 0;
        // The rows that give a point of some series, which alone the chart holds.
        let mut is_drawn = vec![false; self.rows()];
        for &i in &y {
            let mut of = is_complete.clone();
            if complete(cells(i), &mut of, &mut is_infinite) && !lacking.contains(&i) {
                lacking.push(i);
            }
            for (drawn, is_point) in is_drawn.iter_mut().zip(of) {
                *drawn |= is_point;
                points += u64::from(is_point);
            }
        }
        if points > MOST_POINTS {
            let of_rows = y.len() == 1 && points == self.rows() as u64;
            return Err(refused("data", Why::Points { points, of_rows }));
        }
        if points == 0 {
            return Err(call.without_points(shared.iter().chain(&y)));
        }
        call.check_groups("group", &group, &is_complete)?;
        let fitted = asked
            .as_ref()
            .map(|asked| call.fitted(asked, x, &y, &group, &is_complete))
            .transpose()?;

        let names = |at: &[usize]| at.iter().map(|&i| name(i)).collect::<Vec<_>>();
        let mut columns: Vec<ChartColumn> = Vec::new();
        for &i in [x].iter().chain(&size).chain(&color).chain(&y) {
            if !columns.iter().any(|c| c.name == name(i)) {
                columns.push(ChartColumn {
                    name: name(i),
                    cells: match is_event(i) {
                        true => OwnedColumn::Double(numbers(cells(i)).into()),
                        false => cells(i).clone(),
                    },
                    role: Role::Values,
                });
            }
        }
        let mut config = vec![
            ("x", text_of(name(x))),
            (
                "y",
                Literal::List(names(&y).into_iter().map(text_of).collect()),
            ),
        ];
        for (argument, at) in [("size", &size), ("color", &color)] {
            config.extend(at.iter().map(|&i| (argument, text_of(name(i)))));
        }
        let texts = [
            ("group", &group, Role::Group),
            ("hover", &hover, Role::Label),
        ];
        for (argument, at, role) in texts {
            let [i] = at[..] else { continue };
            // The texts are a column of their own, beside one that places the points.
            let label = ChartColumn::add(&mut columns, name(i), cells(i).clone(), role);
            config.push((argument, text_of(label)));
        }
        let labeled = [
            ("xlab", Some(x)),
            ("ylab", (y.len() == 1).then_some(y[0])),
            ("size_title", size.first().copied()),
            ("color_title", color.first().copied()),
        ];
        for (option, at) in labeled {
            if let (None, Some(i)) = (given(option), at) {
                config.push((option, text_of(self.label(i))));
            }
        }
        config.extend(limited);
        if let Some(asked) = &asked {
            asked.add_options(call, &mut config);
        }
        let (mut curves, mut curveless) = (Vec::new(), None);
        if let Some(of) = fitted {
            (curves, curveless) = (of.curves, of.curveless);
            config.extend(of.caption.map(|c| ("caption", text_of(c))));
        }
        call.add_options(&mut config, &[&["fit"][..], &OF_A_FIT].concat());
        if is_drawn.contains(&false) {
            let rows = (0..).zip(&is_drawn).filter(|(_, d)| **d);
            let rows: Vec<u32> = rows.map(|(i, _)| i).collect();
            let kept = taken(columns.iter().map(|c| &c.cells), &rows, 1)?;
            for (column, cells) in columns.iter_mut().zip(kept) {
                column.cells = cells;
            }
        }
        let chart = Chart(Arc::new(Parts {
            kind,
            of: names(&y),
            by: vec![name(x)],
            data: Data::Columns {
                columns,
                fits: curves,
            },
            config,
            points,
        }));
        let of = self.rows() as u64 * y.len() as u64;
        let mut notes = call.left_out(of - points, of, names(&lacking), is_infinite);
        if let Some(of) = curveless {
            notes.worded.push(Worded::new(move |s| of.record(s)));
        }
        Ok((chart, notes))
    }

    /// Checks each argument against the type of its parameter.
    fn check_options(
        &self,
        kind: ChartKind,
        arguments: &[(&str, Literal)],
    ) -> Result<(), TableError> {
        let mut cache = RuleCache::default();
        for (name, value) in arguments {
            let mut parameters = kind.parameters().iter().filter(|p| p.name() != "data");
            let Some(p) = parameters.find(|p| p.name() == *name) else {
                let function = kind.function();
                let why = format!("`{function}()` has no option `{name}`");
                return Err(TableError::Parts(why));
            };
            if let Some(ty) = p.ty().filter(|_| *value != Literal::Null) {
                let value = LiteralRef::new(value);
                let options = Options::default();
                let lookup = self.table_type();
                let checked = check_argument_access(value, name, ty, lookup, &mut cache, options);
                if !checked.errors.is_empty() {
                    return Err(TableError::Invalid(checked.errors));
                }
            }
        }
        Ok(())
    }

    /// The declaration of the column `i`, where the table's type declares it.
    fn field_of(&self, i: usize) -> Option<&FieldDef> {
        let columns = &self.def().columns;
        let index = NameIndex::new(columns.len());
        let at = find_at(&index, i, self.names().get(i), |j| columns[j].name.as_str());
        at.map(|j| &columns[j].field)
    }

    /// Whether the column `i` is sensitive.
    fn hides(&self, i: usize) -> bool {
        is_sensitive(self.field_of(i), self.metadata(), i)
    }

    /// The label of an axis of the column `i`: its description, or its name where it has
    /// none or a long one, with its unit, or the zone of its date-times, in parentheses.
    fn label(&self, i: usize) -> String {
        let facts = self.metadata().facts(i);
        let (description, unit) = match self.field_of(i) {
            Some(c) => (Some(&*c.description), c.unit.as_deref()),
            None => (
                facts.and_then(|f| f.description.as_deref()),
                facts.and_then(|f| f.unit.as_deref()),
            ),
        };
        let is_label = |d: &&str| !d.is_empty() && d.chars().count() <= LONGEST_LABEL;
        let label = description
            .map(|d| d.trim_end_matches('.'))
            .filter(is_label);
        let label = label.unwrap_or(self.names().get(i));
        let zone = match &self.columns()[i] {
            OwnedColumn::DateTime(c) => Some(c.zone().unwrap_or("UTC")),
            _ => None,
        };
        match unit.or(zone) {
            Some(of) => format!("{label} {}", unit_beside(of)),
            None => label.to_string(),
        }
    }
}

/// The one column that the value of an argument names.
fn one_name(value: &Literal) -> Option<&str> {
    match value {
        Literal::Character(one) => Some(one),
        Literal::List(items) if items.len() == 1 => as_text(&items[0]),
        _ => None,
    }
}

/// The name `column` in the form of `value`, a text or a list of one.
fn named_as(value: &Literal, column: &str) -> Literal {
    let name = text_of(column.to_string());
    match value {
        Literal::List(_) => Literal::List([name].into_iter().collect()),
        _ => name,
    }
}

/// A call that draws a chart of a table.
struct Call<'a> {
    table: &'a Table,
    kind: ChartKind,
    arguments: &'a [(&'a str, Literal)],
}

impl Call<'_> {
    /// The value that the call gives for `name`.
    fn given(&self, name: &str) -> Option<&Literal> {
        let of = self.arguments.iter().find(|(n, _)| *n == name);
        of.map(|(_, l)| l).filter(|l| **l != Literal::Null)
    }

    fn refused(&self, argument: &'static str, why: Why) -> TableError {
        TableError::Worded(Worded::refusal(ChartRefusal {
            kind: self.kind,
            argument,
            why,
        }))
    }

    fn name(&self, i: usize) -> String {
        self.table.names().get(i).to_string()
    }

    /// The columns that `name` names, by their positions, none of which is sensitive.
    fn bound(&self, name: &'static str) -> Result<Vec<usize>, TableError> {
        let names: Vec<&str> = match self.given(name) {
            Some(Literal::Character(one)) => vec![one],
            Some(Literal::List(items)) => items.iter().filter_map(as_text).collect(),
            _ => return Ok(Vec::new()),
        };
        let at = columns_at(self.table.names(), &names, name).map_err(|mut why| {
            // One name has no position among others.
            if let (TableError::Index(why), [_]) = (&mut why, &names[..]) {
                why.one = true;
            }
            why
        })?;
        match at.iter().find(|&&i| self.table.hides(i)) {
            Some(&i) => {
                let column = self.name(i);
                Err(self.refused(name, Why::Sensitive { column }))
            }
            None => Ok(at),
        }
    }

    /// Refuses a column at `at` that holds no numbers, nor times where `takes_times`.
    fn numbers(
        &self,
        argument: &'static str,
        at: &[usize],
        takes_times: bool,
    ) -> Result<(), TableError> {
        let cells = |i: usize| &self.table.columns()[i];
        let is_taken = |i: &&usize| is_number(cells(**i)) || takes_times && is_time(cells(**i));
        match at.iter().find(|i| !is_taken(i)) {
            Some(&i) => {
                let why = Why::Kind {
                    column: self.name(i),
                    held: cells(i).kind(),
                    takes_times,
                };
                Err(self.refused(argument, why))
            }
            None => Ok(()),
        }
    }

    /// The limits of the two axes that the call gives, those of the horizontal one as
    /// milliseconds where it holds times.
    fn axis_limits(&self, is_time: bool) -> Result<Vec<(&'static str, Literal)>, TableError> {
        let mut limited = Vec::new();
        for (argument, is_time) in [("xlim", is_time), ("ylim", false)] {
            let Some(l) = self.given(argument) else {
                continue;
            };
            match limits_of(l, is_time) {
                Some(l) => limited.push((argument, l)),
                None => {
                    let given = written(l);
                    return Err(self.refused(argument, Why::Limits { given, is_time }));
                }
            }
        }
        Ok(limited)
    }

    /// The refusal of a table without a row that has a value in each column at `at`.
    fn without_points<'i>(&self, at: impl Iterator<Item = &'i usize>) -> TableError {
        let mut columns = Vec::new();
        for &i in at {
            if !columns.contains(&self.name(i)) {
                columns.push(self.name(i));
            }
        }
        let rows = self.table.rows() as u64;
        self.refused("data", Why::NoPoints { rows, columns })
    }

    /// Refuses more groups, or more categories, in the rows of `is_complete` than a chart
    /// has.
    fn check_groups(
        &self,
        argument: &'static str,
        at: &[usize],
        is_complete: &[bool],
    ) -> Result<(), TableError> {
        let Some(&i) = at.first() else {
            return Ok(());
        };
        let most = match argument {
            "group" => MOST_GROUPS,
            "x" | "y" if self.kind == ChartKind::Heatmap => MOST_SIDE,
            _ => MOST_CATEGORIES,
        };
        let cells = &self.table.columns()[i];
        if !has_many_groups(cells, is_complete, most) {
            return Ok(());
        }
        let why = Why::Groups {
            column: self.name(i),
            is_number: is_number(cells),
            most,
        };
        Err(self.refused(argument, why))
    }

    /// Adds each option that the call gives and `config` does not hold, but those of
    /// `others`, which stand there under another name.
    fn add_options(&self, config: &mut Vec<(&'static str, Literal)>, others: &[&str]) {
        for p in self.kind.parameters() {
            let is_set = others.contains(&p.name()) || config.iter().any(|(c, _)| *c == p.name());
            if let Some(l) = self.given(p.name()).filter(|_| !is_set) {
                config.push((p.name(), l.clone()));
            }
        }
    }

    /// The note of the `left_out` points or rows of `of`, which lack a value in one of
    /// `columns`; none where the chart leaves out none.
    fn left_out(&self, left_out: u64, of: u64, columns: Vec<String>, is_infinite: bool) -> Notes {
        let mut notes = Notes::default();
        if left_out > 0 {
            let missing = PointsMissing {
                kind: self.kind,
                left_out,
                of,
                of_values: matches!(self.given("value"), Some(Literal::List(l)) if l.len() > 1),
                columns,
                is_infinite,
            };
            notes.worded.push(Worded::new(move |s| missing.record(s)));
        }
        notes
    }
}

fn text_of(s: impl Into<Box<str>>) -> Literal {
    Literal::Character(s.into())
}

fn as_text(l: &Literal) -> Option<&str> {
    match l {
        Literal::Character(s) => Some(s),
        _ => None,
    }
}

/// The two limits of an axis as its numbers; `None` for another value, or for limits of
/// which the first is not the lower.
fn limits_of(l: &Literal, is_time: bool) -> Option<Literal> {
    let Literal::List(items) = l else { return None };
    let number = |l: &Literal| match l {
        Literal::Integer(i) if !is_time => Some(f64::from(*i)),
        Literal::Double(x) if !is_time => Some(x.get()),
        Literal::Character(t) if is_time => match valid_date(t) {
            true => Some(milliseconds(date_days(t) * 86_400_000_000)),
            false => civil::parse(t).map(milliseconds),
        },
        _ => None,
    };
    let [low, high] = &items[..] else { return None };
    let limits = [number(low)?, number(high)?];
    let is_ordered = limits.iter().all(|x| x.is_finite()) && limits[0] < limits[1];
    is_ordered.then(|| Literal::List(limits.map(|x| Literal::Double(Double::value(x))).into()))
}

/// The value `l` as the refusal of an option writes it.
fn written(l: &Literal) -> String {
    match l {
        Literal::List(items) => {
            let items: Vec<String> = items.iter().map(written).collect();
            format!("[{}]", items.join(", "))
        }
        Literal::Integer(i) => i.to_string(),
        Literal::Double(x) => crate::emit::number_text(x.get()),
        Literal::Character(s) => crate::emit::string_text(s),
        Literal::Logical(b) => b.to_string(),
        _ => "missing".to_string(),
    }
}

/// Whether a cell of a column of numbers is below zero.
fn is_negative(column: &OwnedColumn) -> bool {
    match column {
        OwnedColumn::Integer(x) => x.iter().any(|&c| c < 0 && c != i32::MIN),
        OwnedColumn::Double(x) => x.iter().any(|&c| c < 0.0),
        _ => false,
    }
}

/// Clears `is_complete` at each row in which `column` has no finite value, and gives whether
/// it cleared any. Sets `is_infinite` where an infinite value clears one.
fn complete(column: &OwnedColumn, is_complete: &mut [bool], is_infinite: &mut bool) -> bool {
    let mut is_lacking = false;
    let mut keep = |i: usize, has: bool| {
        if !has && is_complete[i] {
            is_complete[i] = false;
            is_lacking = true;
            return true;
        }
        false
    };
    match column {
        OwnedColumn::Integer(x) | OwnedColumn::Date(x) => {
            for (i, &c) in x.iter().enumerate() {
                keep(i, c != i32::MIN);
            }
        }
        OwnedColumn::Double(x) => {
            for (i, c) in x.iter().enumerate() {
                *is_infinite |= keep(i, c.is_finite()) && c.is_infinite();
            }
        }
        OwnedColumn::DateTime(x) => {
            for (i, &c) in x.cells().iter().enumerate() {
                keep(i, c != i64::MIN);
            }
        }
        OwnedColumn::CivilDatetime(x) => {
            for (i, &c) in x.iter().enumerate() {
                keep(i, c != i64::MIN);
            }
        }
        _ => {
            for i in 0..column.len() {
                keep(i, text(column, i).is_some());
            }
        }
    }
    is_lacking
}

/// Whether the rows of `is_complete` have more than `most` distinct values in `column`.
/// The search ends at the first value above them.
fn has_many_groups(column: &OwnedColumn, is_complete: &[bool], most: usize) -> bool {
    let rows = || (0..is_complete.len()).filter(|&i| is_complete[i]);
    fn over<T: std::hash::Hash + Eq>(mut values: impl Iterator<Item = T>, most: usize) -> bool {
        let mut seen = HashSet::new();
        values.any(|v| seen.insert(v) && seen.len() > most)
    }
    match column {
        OwnedColumn::Integer(x) | OwnedColumn::Date(x) => over(rows().map(|i| x[i]), most),
        // Zero and negative zero are one group.
        OwnedColumn::Double(x) => over(rows().map(|i| (x[i] + 0.0).to_bits()), most),
        OwnedColumn::DateTime(x) => over(rows().map(|i| x.cells()[i]), most),
        OwnedColumn::CivilDatetime(x) => over(rows().map(|i| x[i]), most),
        OwnedColumn::Factor(x) => over(rows().map(|i| x.codes()[i]), most),
        _ => over(rows().map(|i| text(column, i)), most),
    }
}

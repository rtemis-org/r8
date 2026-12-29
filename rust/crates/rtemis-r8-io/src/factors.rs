//! The factors that a file marks, and what a read states of them.

use rtemis_r8::diagnostic::Diagnostic;
use rtemis_r8::diagnostic::call::{CallExpr, call, reference};
use rtemis_r8::diagnostic::progress::Progress;
use rtemis_r8::message::group_digits;
use rtemis_r8::problem::{Syntax, and_list, hides_content, listed_names};

use crate::message::{of_file, quote};
use crate::{ColumnSpec, Kind};

/// The most levels that a line lists, and the most ordered factors that have a line each.
const LISTED: usize = 8;

/// The levels that a file states of a column.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct StatedLevels {
    /// The levels, in order, those that no cell has included.
    pub levels: Vec<String>,
    /// Whether they are ordered.
    pub is_ordered: bool,
    /// Whether parts of the file list them differently, so that they are in the order in
    /// which the file first holds them.
    pub differ: bool,
}

impl StatedLevels {
    /// What a read of the column as `spec` states of the levels; `None` for an unordered
    /// factor of one list.
    #[cfg_attr(not(feature = "parquet"), expect(dead_code))]
    pub(crate) fn note(&self, spec: &ColumnSpec) -> Option<FactorNote> {
        let is_ordered = match spec.kind {
            Kind::FactorOpen { ordered } => ordered,
            _ => self.is_ordered,
        };
        match (is_ordered, self.differ) {
            (true, _) => Some(FactorNote::Ordered {
                order: (!spec.sensitive).then(|| levels_in_order(&self.levels)),
                levels: self.levels.len() as u64,
            }),
            (false, true) => Some(FactorNote::ListsDiffer),
            (false, false) => None,
        }
    }
}

/// What a read states of a column that the file marks as a factor.
#[derive(Debug, Clone, PartialEq, Eq)]
#[non_exhaustive]
pub enum FactorNote {
    /// An ordered factor.
    Ordered {
        /// Its levels in order, `"low" < "mid" < "high"`, of more than eight the first six
        /// and the last; `None` for a sensitive column.
        order: Option<String>,
        /// The number of them.
        levels: u64,
    },
    /// An unordered factor whose levels parts of the file list differently.
    ListsDiffer,
    /// A text: an ordered factor of which parts of the file list the levels differently.
    OrdersDiffer {
        /// Two of the lists, each written as `order` of [`FactorNote::Ordered`].
        lists: [String; 2],
    },
    /// A text: the file does not list its levels, or not all of them.
    NoLevels {
        /// Whether the file has no row.
        is_empty: bool,
    },
}

/// `levels -> text`: the levels of an ordered factor, `"low" < "mid" < "high"`, of more than
/// eight the first six and the last.
pub(crate) fn levels_in_order<T: AsRef<str>>(levels: &[T]) -> String {
    let quoted = |of: &[T]| -> Vec<String> { of.iter().map(|l| quote(l.as_ref())).collect() };
    let mut shown = quoted(match levels.len() > LISTED {
        true => &levels[..LISTED - 2],
        false => levels,
    });
    if levels.len() > LISTED {
        shown.push("...".to_string());
        shown.extend(quoted(&levels[levels.len() - 1..]));
    }
    shown.join(" < ")
}

/// `(is_ordered, is_one, s) -> words`: what `s` calls the columns with levels, a factor or, as
/// the types of r8's text, a categorical or an ordinal column.
fn type_words(is_ordered: bool, is_one: bool, s: &dyn Syntax) -> &'static str {
    match (s.has_type_text(), is_ordered, is_one) {
        (false, false, true) => "a factor",
        (false, false, false) => "factors",
        (false, true, true) => "an ordered factor",
        (false, true, false) => "ordered factors",
        (true, false, true) => "a categorical column",
        (true, false, false) => "categorical columns",
        (true, true, true) => "an ordinal column",
        (true, true, false) => "ordinal columns",
    }
}

/// `(header, notes, s) -> lines`: the sentences that a read states of the columns that the
/// file marks as factors, each with its record's code: the order of each ordered factor, and
/// the columns read as text, by the reason. No level of a sensitive column is stated, and none
/// at all by a syntax that hides values.
///
/// ```text
/// `stage` is an ordered factor: "low" < "mid" < "high".
/// `site` was read as text. It was written as a factor, but the file does not hold its list of levels. [...]
/// ```
fn lines(
    header: &[String],
    notes: &[(usize, FactorNote)],
    s: &dyn Syntax,
) -> Vec<(Progress, String)> {
    let hidden = hides_content(s);
    let mut out = Vec::new();
    let mut ordered: Vec<String> = Vec::new();
    for (k, note) in notes {
        let name = s.name(&header[*k]);
        match note {
            FactorNote::Ordered { order, levels } => {
                ordered.push(header[*k].clone());
                if ordered.len() > LISTED {
                    continue;
                }
                let order = order.as_ref().filter(|_| !hidden);
                let of = match order.is_none() || *levels > LISTED as u64 {
                    true => format!(" of {} levels", group_digits(*levels)),
                    false => String::new(),
                };
                let order = order.map(|o| format!(": {o}")).unwrap_or_default();
                let line = format!("{name} is {}{of}{order}.", type_words(true, true, s));
                out.push((Progress::LevelsOfFile, line));
            }
            FactorNote::OrdersDiffer { lists: [a, b] } => {
                let lists = match hidden {
                    true => String::new(),
                    false => format!(": {a} and {b}"),
                };
                let line = format!(
                    "{name} was read as text. It was written as {}, but parts of the file list its levels differently{lists}, so the file states no one order.{}",
                    type_words(true, true, s),
                    conversion(&header[*k], true, "it", s)
                );
                out.push((Progress::ReadAsText, line));
            }
            FactorNote::ListsDiffer | FactorNote::NoLevels { .. } => {}
        }
    }
    if let Some(more @ [_, ..]) = ordered.get(LISTED..) {
        let is_one = more.len() == 1;
        let (are, their) = if is_one {
            ("is", "its")
        } else {
            ("are", "their")
        };
        let line = format!(
            "{} {are} {} too, by the order of {their} levels.",
            and_list(&listed_names(more, s)),
            type_words(true, is_one, s)
        );
        out.push((Progress::LevelsOfFile, line));
    }
    let named = |of: &FactorNote| -> Vec<String> {
        let of = notes.iter().filter(|(_, note)| note == of);
        of.map(|(k, _)| header[*k].clone()).collect()
    };
    let differ = named(&FactorNote::ListsDiffer);
    if !differ.is_empty() {
        let line = format!(
            "The levels of {} are in the order in which they first appear in the file, since parts of the file list them in different orders or list other levels. No cell is changed.{}",
            and_list(&listed_names(&differ, s)),
            order_call(&differ[0], s)
        );
        out.push((Progress::LevelsOfFile, line));
    }
    for is_empty in [false, true] {
        let columns = named(&FactorNote::NoLevels { is_empty });
        let Some(first) = columns.first() else {
            continue;
        };
        let names = and_list(&listed_names(&columns, s));
        let (was, written, lists, them) = match columns.len() {
            1 => ("was", "It was written as", "list", "it"),
            _ => ("were", "They were written as", "lists", ""),
        };
        let written = format!("{written} {}", type_words(false, columns.len() == 1, s));
        let its = if columns.len() == 1 { "its" } else { "their" };
        let line = match is_empty {
            true => format!(
                "{names} {was} read as text. {written}, but the file has no rows and does not hold {its} levels."
            ),
            false => {
                let first_name = s.name(first);
                let of = if them.is_empty() { &first_name } else { them };
                format!(
                    "{names} {was} read as text. {written}, but the file does not hold {its} {lists} of levels.{}",
                    conversion(first, false, of, s)
                )
            }
        };
        out.push((Progress::ReadAsText, line));
    }
    out
}

/// The sentence of the call that makes the text column `column`, which the sentence names
/// `it`, a factor of given levels; empty where the host has no such call.
fn conversion(column: &str, is_ordered: bool, it: &str, s: &dyn Syntax) -> String {
    let to = type_words(is_ordered, true, s);
    let in_order = if is_ordered { ", in the order" } else { "" };
    let set = match is_ordered {
        true => {
            let ordered = ("ordered", CallExpr::Logical(true));
            let factor = call("R8::factor", &[("", reference("levels")), ordered]);
            let types = call("list", &[(column, factor)]);
            call("R8::set_types", &[("x", reference("x")), ("types", types)])
        }
        false => set_levels(column),
    };
    said_with(&set, s, |set| {
        format!(" `{set}` makes {it} {to}{in_order} of the levels that you give in `levels`.")
    })
}

/// The sentence of the call that gives the factor `column` another order of its levels.
fn order_call(column: &str, s: &dyn Syntax) -> String {
    said_with(&set_levels(column), s, |set| {
        let column = s.name(column);
        format!(" To choose another order, call `{set}` with the levels of {column} in that order.")
    })
}

fn set_levels(column: &str) -> CallExpr {
    let column = ("column", CallExpr::from(column));
    let levels = ("levels", reference("levels"));
    call("R8::set_levels", &[("x", reference("x")), column, levels])
}

/// `sentence` of `set` as the host writes it; empty where the host does not have or run it.
fn said_with(set: &CallExpr, s: &dyn Syntax, sentence: impl Fn(String) -> String) -> String {
    let CallExpr::Call { function, .. } = set else {
        return String::new();
    };
    match s.has(function) && s.runs(set) {
        true => sentence(s.call(set)),
        false => String::new(),
    }
}

/// The lines of [`factor_records()`], for a host that states them in one message.
pub fn factor_sentences(
    header: &[String],
    notes: &[(usize, FactorNote)],
    s: &dyn Syntax,
) -> Vec<String> {
    lines(header, notes, s)
        .into_iter()
        .map(|(_, l)| l)
        .collect()
}

/// `(file, header, notes, s) -> records`: the messages of a read of the file `label` about
/// the columns that it marks as factors ([`crate::ColumnsRead::factors`]).
pub fn factor_records(
    label: &str,
    header: &[String],
    notes: &[(usize, FactorNote)],
    s: &dyn Syntax,
) -> Vec<Diagnostic> {
    let of = |(progress, line): (Progress, String)| progress.record(of_file(label, &line), None);
    lines(header, notes, s).into_iter().map(of).collect()
}

#[cfg(all(test, feature = "parquet"))]
mod tests;

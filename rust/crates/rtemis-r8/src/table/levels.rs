//! The calls that set or rename the levels of a categorical column by name:
//! `r8set_levels()` and `r8rename_levels()`.
//!
//! [`relevel()`] reads the cells of one column as its host holds them: texts, or codes
//! of levels, and gives the levels of the result with the code of each cell, or refuses the
//! call ([`LevelsRefusal`]). The cells keep their labels, but for those that a call
//! renames: a level that cells hold and that the call leaves out is refused, with the
//! number of its cells. The host stores the column as it stores one that a conversion
//! gives, so that the column keeps its facts and the rules that read it are checked
//! ([`crate::table::assign::GivenColumn::converts`]).

use std::collections::BTreeMap;

use hashbrown::{HashMap, HashSet};

use crate::diagnostic::call::{CallExpr, call, reference};
use crate::diagnostic::{Diagnostic, Kind, Severity, Suggestion};
use crate::ir::FieldType;
use crate::memory::{MemoryRefusal, try_collect, try_with_capacity};
use crate::message::pluralize;
use crate::metadata::ColumnKind;
use crate::name::nearest;
use crate::problem::{Syntax, and_list, hides_content};
use crate::table::part::without_option;

/// The part of a call's memory that holds the codes of the result.
const CODES: &str = "the levels of the cells";

/// The most levels that a message lists.
const SHOWN: usize = 12;

/// What a call does to the levels of a column.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum LevelsCall<'a> {
    /// `r8set_levels(x, column, levels)`: the column has the levels `levels`, in their
    /// order; `None` for a call that states none, which is refused with the levels or the
    /// texts of the column.
    Set(Option<&'a [&'a str]>),
    /// `r8rename_levels(x, column, from, to)`: each level of `from` takes the name at its
    /// place in `to`. Levels of one new name are one level, at the place of the first of
    /// them.
    Rename {
        /// The levels, each once.
        from: &'a [&'a str],
        /// Their new names.
        to: &'a [&'a str],
    },
}

impl LevelsCall<'_> {
    /// The qualified name of the function.
    pub fn function(&self) -> &'static str {
        match self {
            LevelsCall::Set(_) => "R8::set_levels",
            LevelsCall::Rename { .. } => "R8::rename_levels",
        }
    }
}

/// The cells of a column as its host holds them.
#[derive(Clone, Copy)]
pub enum HeldCells<'a> {
    /// The codes of a categorical column, each the place of its level from 1, or
    /// `i32::MIN`, a missing one.
    Codes {
        /// The levels, in order.
        levels: &'a [&'a str],
        /// The code of each cell.
        codes: &'a [i32],
    },
    /// Texts: their number, and the text of the cell at a place, `None` for a missing one.
    Texts(usize, &'a dyn Fn(usize) -> Option<&'a str>),
    /// Cells of another kind.
    Other(ColumnKind),
}

/// A column of a call, by its name.
#[derive(Clone, Copy)]
pub struct HeldColumn<'a> {
    /// The name.
    pub name: &'a str,
    /// Its cells.
    pub cells: HeldCells<'a>,
    /// Whether the column is sensitive, so that no message shows a level or a text.
    pub sensitive: bool,
    /// The table type that declares the column with its levels, or as a column of texts.
    pub declared_by: Option<&'a str>,
}

/// The levels and the cells that a call gives a column.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Releveled {
    /// The levels, in order.
    pub levels: Vec<Box<str>>,
    /// The code of each cell; `None` where the cells keep their codes.
    pub codes: Option<Vec<i32>>,
    /// The levels that the result lacks and no cell held.
    pub removed: Option<LevelsRemoved>,
    /// Whether each level of the column is one level of the result, so that distinct cells
    /// stay distinct.
    pub keeps_distinct: bool,
}

impl Releveled {
    /// `(type, ordered) -> type`: the type that the column stores after the call, where the
    /// table's type does not declare it. It admits missing cells, or any levels, as `held`
    /// does, the type that the column stored before; `None` is the default of its kind,
    /// which admits missing cells.
    pub fn stored_type(&self, held: Option<&FieldType>, ordered: bool) -> FieldType {
        match held {
            Some(ty) if matches!(without_option(ty), FieldType::FactorOpen { .. }) => ty.clone(),
            _ => crate::ir::build::with_missing(
                FieldType::Factor {
                    levels: self.levels.clone().into(),
                    ordered,
                },
                held.is_none_or(FieldType::admits_missing),
            ),
        }
    }
}

/// Whether `ty`, which a type declares of a column, leaves no levels to the table: every
/// type but that of a categorical column of any levels.
pub fn states_levels(ty: &FieldType) -> bool {
    !matches!(without_option(ty), FieldType::FactorOpen { .. })
}

/// The levels that a call removes from a column, for the message `levels_removed`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct LevelsRemoved {
    /// The column.
    pub column: String,
    /// The levels.
    pub levels: Vec<String>,
    /// Whether the column is sensitive, so that the message states their number alone.
    pub sensitive: bool,
}

impl LevelsRemoved {
    /// The message.
    pub fn record(&self, s: &dyn Syntax) -> Diagnostic {
        let column = s.name(&self.column);
        let one = self.levels.len() == 1;
        let (were, them) = if one { ("was", "it") } else { ("were", "them") };
        let levels = match self.sensitive || hides_content(s) {
            true => pluralize(self.levels.len() as u64, "level", "levels"),
            false => {
                let noun = if one { "Level" } else { "Levels" };
                format!("{noun} {}", listed(&self.levels, s))
            }
        };
        let headline =
            format!("{levels} of column {column} {were} removed, since no cell holds {them}.");
        Diagnostic {
            function: Some("R8::set_levels".to_string()),
            ..Diagnostic::new("levels_removed", Kind::Types, Severity::Info, headline)
        }
        .checked()
    }
}

/// Why a call gives a column no levels.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct LevelsRefusal {
    /// The call.
    function: &'static str,
    /// The column.
    column: String,
    /// Whether the column is sensitive.
    sensitive: bool,
    why: Why,
}

/// The reason of a [`LevelsRefusal`].
#[derive(Debug, Clone, PartialEq, Eq)]
enum Why {
    /// A column that the table's type declares, whose levels are part of the type.
    Declared(String),
    /// A column of another kind than the call takes; for a column of texts, its texts.
    Kind(ColumnKind, Option<Vec<String>>),
    /// No levels for a column that has these, or for one of these texts.
    NotStated { held: Vec<String>, is_text: bool },
    /// No level in `levels`.
    Empty,
    /// A name that `levels`, or `from`, holds twice.
    Repeated(&'static str, String),
    /// Another number of new names than of levels.
    Count { from: usize, to: usize },
    /// Names in `from` that are no level, among the levels of the column.
    Unknown {
        names: Vec<String>,
        levels: Vec<String>,
    },
    /// A new name that a level which keeps its name has, with the two lists that merge the
    /// two levels.
    Taken {
        name: String,
        from: Vec<String>,
        to: Vec<String>,
    },
    /// Levels, or texts, that cells hold and `levels` lacks, each with the number of its
    /// cells.
    Held {
        absent: Vec<(String, u64)>,
        levels: Vec<String>,
        is_text: bool,
    },
}

/// Why [`relevel()`] gives no column.
#[derive(Debug, Clone, PartialEq)]
pub enum NotReleveled {
    /// The call is refused.
    Refused(Box<LevelsRefusal>),
    /// The memory of the codes is refused.
    Memory(MemoryRefusal),
}

impl From<MemoryRefusal> for NotReleveled {
    fn from(refused: MemoryRefusal) -> NotReleveled {
        NotReleveled::Memory(refused)
    }
}

/// `names` as strings of the host, joined by "and", or the first ones and the number of the
/// others.
fn listed(names: &[impl AsRef<str>], s: &dyn Syntax) -> String {
    let few = if names.len() > SHOWN {
        SHOWN - 2
    } else {
        SHOWN
    };
    let mut out: Vec<String> = names
        .iter()
        .take(few)
        .map(|n| s.string(n.as_ref()))
        .collect();
    if names.len() > few {
        out.push(format!("{} others", names.len() - few));
    }
    and_list(&out)
}

fn strings(names: &[&str]) -> Vec<String> {
    names.iter().map(ToString::to_string).collect()
}

impl LevelsRefusal {
    /// The code of the record.
    pub fn code(&self) -> &'static str {
        match &self.why {
            Why::Declared(_) => "levels_declared",
            Why::Kind(..) => "levels_column_type",
            Why::NotStated { .. } => "levels_not_stated",
            Why::Empty => "levels_none",
            Why::Repeated(..) => "levels_repeated",
            Why::Count { .. } => "levels_count",
            Why::Unknown { .. } => "levels_unknown",
            Why::Taken { .. } => "levels_taken",
            Why::Held { .. } => "levels_held",
        }
    }

    /// The record of the refusal in the syntax `s`.
    pub fn record(&self, s: &dyn Syntax) -> Diagnostic {
        let column = s.name(&self.column);
        let hidden = self.sensitive || hides_content(s);
        // The complete call that gives the column the levels `levels`.
        let set = |levels: &[String]| {
            let levels: Vec<&str> = levels.iter().map(String::as_str).collect();
            call(
                "R8::set_levels",
                &[
                    ("x", reference("x")),
                    ("column", CallExpr::from(&*self.column)),
                    ("levels", CallExpr::from(levels)),
                ],
            )
        };
        let is_listed = |levels: &[String]| !hidden && !levels.is_empty() && levels.len() <= SHOWN;
        let (argument, headline, suggestions) = match &self.why {
            Why::Declared(of) => (
                "column",
                format!(
                    "Column {column} is declared by `{of}`, so its levels are part of the type."
                ),
                vec![
                    Suggestion::call(
                        call("R8::to_raven", &[("x", reference("x"))]),
                        "gives a raven, a table without a declared type, whose levels can change",
                    ),
                    Suggestion::words(format!(
                        "declare a type with the levels that you want and convert to it with {}",
                        s.call(&call("R8::convert", &[]))
                    )),
                ],
            ),
            Why::Kind(kind, texts) => {
                let (takes, first) = match (self.function, texts) {
                    ("R8::rename_levels", Some(texts)) if is_listed(texts) => (
                        "be categorical",
                        vec![Suggestion::call(
                            set(texts),
                            "makes the column categorical first",
                        )],
                    ),
                    ("R8::rename_levels", _) => ("be categorical", Vec::new()),
                    _ => ("hold strings or be categorical", Vec::new()),
                };
                let held = match kind {
                    ColumnKind::Factor { .. } => "levels",
                    kind => kind.plural(),
                };
                (
                    "column",
                    format!("Column {column} must {takes}, but it holds {held}."),
                    first,
                )
            }
            Why::NotStated { held, is_text } => {
                let of = if *is_text { "texts" } else { "levels" };
                let mut out = Vec::new();
                if is_listed(held) {
                    out.push(Suggestion::call(
                        set(held),
                        match is_text {
                            true => "makes each string a level, in the order that you write",
                            false => "states the levels that the column has",
                        },
                    ));
                } else if !hidden && !held.is_empty() {
                    out.push(Suggestion::words(format!(
                        "state each of the {} {of} of the column, {}",
                        held.len(),
                        listed(held, s)
                    )));
                }
                (
                    "levels",
                    format!(
                        "{} must list the levels of column {column}, in their order.",
                        s.name("levels")
                    ),
                    out,
                )
            }
            Why::Empty => (
                "levels",
                format!("{} must hold at least one level.", s.name("levels")),
                Vec::new(),
            ),
            Why::Repeated(argument, name) => (
                *argument,
                format!(
                    "{} must name each level once, but it names {} twice.",
                    s.name(argument),
                    s.string(name)
                ),
                Vec::new(),
            ),
            Why::Count { from, to } => (
                "to",
                format!(
                    "{} must hold {}, one for each level in {}, not {to}.",
                    s.name("to"),
                    pluralize(*from as u64, "name", "names"),
                    s.name("from")
                ),
                Vec::new(),
            ),
            Why::Unknown { names, levels } => {
                let mut out = Vec::new();
                if !hidden {
                    let near = match &names[..] {
                        [one] => nearest(one, levels.iter().map(String::as_str)),
                        _ => None,
                    };
                    out.push(Suggestion::words(match near {
                        Some(near) => format!("use the level {}", s.string(near)),
                        None => format!("use the levels of the column, {}", listed(levels, s)),
                    }));
                }
                (
                    "from",
                    format!(
                        "{} must name levels of column {column}, which has no level {}.",
                        s.name("from"),
                        listed(names, s).replace(" and ", " or ")
                    ),
                    out,
                )
            }
            Why::Taken { name, from, to } => {
                let texts = |x: &[String]| {
                    CallExpr::from(x.iter().map(String::as_str).collect::<Vec<&str>>())
                };
                let merge = call(
                    "R8::rename_levels",
                    &[
                        ("x", reference("x")),
                        ("column", CallExpr::from(&*self.column)),
                        ("from", texts(from)),
                        ("to", texts(to)),
                    ],
                );
                (
                    "to",
                    format!(
                        "{} must give a new name, but column {column} already has the level {}.",
                        s.name("to"),
                        s.string(name)
                    ),
                    vec![Suggestion::call(merge, "merges the two levels")],
                )
            }
            Why::Held {
                absent,
                levels,
                is_text,
            } => {
                let cells = |n: u64| pluralize(n, "cell", "cells");
                let of = if *is_text { "text" } else { "level" };
                let lacks = match hidden {
                    true => {
                        let n = absent.len() as u64;
                        let sum: u64 = absent.iter().map(|a| a.1).sum();
                        let of = pluralize(n, of, &format!("{of}s"));
                        let hold = if sum == 1 { "holds" } else { "hold" };
                        format!("it lacks {of}, which {} {hold}", cells(sum))
                    }
                    false => {
                        let few = if absent.len() > SHOWN {
                            SHOWN - 2
                        } else {
                            SHOWN
                        };
                        let shown = absent.iter().take(few);
                        let shown = shown.map(|(l, n)| format!("{} ({})", s.string(l), cells(*n)));
                        let mut shown: Vec<String> = shown.collect();
                        if absent.len() > few {
                            shown.push(format!("{} others", absent.len() - few));
                        }
                        format!("it lacks {}", and_list(&shown))
                    }
                };
                let mut out = Vec::new();
                let mut all = levels.clone();
                all.extend(absent.iter().map(|a| a.0.clone()));
                if is_listed(&all) {
                    out.push(Suggestion::call(set(&all), format!("keeps every {of}")));
                }
                if !is_text {
                    out.push(Suggestion::words(format!(
                        "merge a level into another one first with {}",
                        s.function("R8::rename_levels")
                    )));
                }
                (
                    "levels",
                    format!(
                        "{} must hold every {of} in the cells of column {column}, but {lacks}.",
                        s.name("levels")
                    ),
                    out,
                )
            }
        };
        Diagnostic {
            function: Some(self.function.to_string()),
            argument: Some(argument.to_string()),
            suggestions,
            ..Diagnostic::new(self.code(), Kind::Argument, Severity::Error, headline)
        }
        .checked()
    }
}

/// The first name that `names` holds a second time.
fn repeated<'a>(names: &[&'a str]) -> Option<&'a str> {
    let mut seen = HashSet::with_capacity(names.len());
    names.iter().find(|n| !seen.insert(**n)).copied()
}

/// The distinct texts of the cells, in the order of their code points, each with the number
/// of its cells.
fn texts_of<'a>(n: usize, text: &dyn Fn(usize) -> Option<&'a str>) -> BTreeMap<&'a str, u64> {
    let mut out = BTreeMap::new();
    for t in (0..n).filter_map(text) {
        *out.entry(t).or_default() += 1;
    }
    out
}

/// `(column, call) -> levels and codes`: what `call` makes of the cells of `x`.
///
/// The refusals, in order: a column that a type declares with its levels
/// (`levels_declared`); a column of another kind (`levels_column_type`); a call without
/// levels (`levels_not_stated`, `levels_none`); a level named twice (`levels_repeated`);
/// lists of two lengths (`levels_count`); a level that the column lacks
/// (`levels_unknown`); a new name that another level has (`levels_taken`); and levels, or
/// texts, that cells hold and the call leaves out (`levels_held`).
pub fn relevel(x: &HeldColumn<'_>, call: &LevelsCall<'_>) -> Result<Releveled, NotReleveled> {
    let refused = |why| {
        Err(NotReleveled::Refused(Box::new(LevelsRefusal {
            function: call.function(),
            column: x.name.to_string(),
            sensitive: x.sensitive,
            why,
        })))
    };
    if let Some(of) = x.declared_by {
        return refused(Why::Declared(of.to_string()));
    }
    match (x.cells, *call) {
        (HeldCells::Other(kind), _) => refused(Why::Kind(kind, None)),
        (HeldCells::Texts(n, text), LevelsCall::Rename { .. }) => {
            let texts = texts_of(n, text).into_keys().map(String::from).collect();
            refused(Why::Kind(ColumnKind::Character, Some(texts)))
        }
        (HeldCells::Texts(n, text), LevelsCall::Set(None)) => refused(Why::NotStated {
            held: texts_of(n, text).into_keys().map(String::from).collect(),
            is_text: true,
        }),
        (HeldCells::Codes { levels, .. }, LevelsCall::Set(None)) => refused(Why::NotStated {
            held: strings(levels),
            is_text: false,
        }),
        (_, LevelsCall::Set(Some([]))) => refused(Why::Empty),
        (cells, LevelsCall::Set(Some(levels))) => {
            if let Some(name) = repeated(levels) {
                return refused(Why::Repeated("levels", name.to_string()));
            }
            let place: HashMap<&str, i32> = levels.iter().copied().zip(1..).collect();
            let own = levels.iter().map(|l| Box::from(*l)).collect();
            match cells {
                HeldCells::Texts(n, text) => {
                    let mut codes = try_with_capacity(n, CODES)?;
                    for t in (0..n).map(text) {
                        match t.map(|t| place.get(t)) {
                            None => codes.push(i32::MIN),
                            Some(Some(&k)) => codes.push(k),
                            Some(None) => {
                                let texts = texts_of(n, text).into_iter();
                                let absent = texts.filter(|(t, _)| !place.contains_key(t));
                                return refused(Why::Held {
                                    absent: absent.map(|(t, n)| (t.to_string(), n)).collect(),
                                    levels: strings(levels),
                                    is_text: true,
                                });
                            }
                        }
                    }
                    Ok(Releveled {
                        levels: own,
                        codes: Some(codes),
                        removed: None,
                        keeps_distinct: true,
                    })
                }
                HeldCells::Codes {
                    levels: old,
                    codes: cells,
                } => {
                    let map: Vec<Option<i32>> = old.iter().map(|l| place.get(l).copied()).collect();
                    let mut removed = None;
                    if map.contains(&None) {
                        let mut counts = vec![0_u64; old.len()];
                        for &c in cells.iter().filter(|&&c| c != i32::MIN) {
                            counts[c as usize - 1] += 1;
                        }
                        let left_out = || (0..old.len()).filter(|&k| map[k].is_none());
                        let absent: Vec<_> = left_out()
                            .filter(|&k| counts[k] > 0)
                            .map(|k| (old[k].to_string(), counts[k]))
                            .collect();
                        if !absent.is_empty() {
                            return refused(Why::Held {
                                absent,
                                levels: strings(levels),
                                is_text: false,
                            });
                        }
                        removed = Some(LevelsRemoved {
                            column: x.name.to_string(),
                            levels: left_out().map(|k| old[k].to_string()).collect(),
                            sensitive: x.sensitive,
                        });
                    }
                    Ok(Releveled {
                        levels: own,
                        codes: recoded(cells, &map)?,
                        removed,
                        keeps_distinct: true,
                    })
                }
                HeldCells::Other(_) => unreachable!("a column of another kind is refused"),
            }
        }
        (
            HeldCells::Codes {
                levels: old,
                codes: cells,
            },
            LevelsCall::Rename { from, to },
        ) => {
            if from.len() != to.len() {
                return refused(Why::Count {
                    from: from.len(),
                    to: to.len(),
                });
            }
            if let Some(name) = repeated(from) {
                return refused(Why::Repeated("from", name.to_string()));
            }
            let held: HashSet<&str> = old.iter().copied().collect();
            let names: Vec<&str> = from.iter().copied().filter(|n| !held.contains(n)).collect();
            if !names.is_empty() {
                return refused(Why::Unknown {
                    names: strings(&names),
                    levels: strings(old),
                });
            }
            let new: HashMap<&str, &str> = from.iter().copied().zip(to.iter().copied()).collect();
            let taken = |n: &&str| held.contains(n) && !new.contains_key(n);
            if let Some(name) = to.iter().copied().find(taken) {
                let (mut from, mut to) = (strings(from), strings(to));
                from.push(name.to_string());
                to.push(name.to_string());
                return refused(Why::Taken {
                    name: name.to_string(),
                    from,
                    to,
                });
            }
            let mut levels: Vec<Box<str>> = Vec::with_capacity(old.len());
            let mut place: HashMap<&str, i32> = HashMap::with_capacity(old.len());
            let mut map = Vec::with_capacity(old.len());
            for l in old {
                let name = new.get(l).copied().unwrap_or(l);
                map.push(Some(*place.entry(name).or_insert_with(|| {
                    levels.push(name.into());
                    levels.len() as i32
                })));
            }
            Ok(Releveled {
                keeps_distinct: levels.len() == old.len(),
                levels,
                codes: recoded(cells, &map)?,
                removed: None,
            })
        }
    }
}

/// The code of each cell of `codes`, whose level at the place `k` has the place `map[k]`
/// in the result; `None` where every level keeps its place.
fn recoded(codes: &[i32], map: &[Option<i32>]) -> Result<Option<Vec<i32>>, MemoryRefusal> {
    if map
        .iter()
        .zip(1..)
        .all(|(to, k)| to.is_none_or(|to| to == k))
    {
        return Ok(None);
    }
    let code = |&c: &i32| match c {
        i32::MIN => i32::MIN,
        c => map[c as usize - 1].expect("a level that the result has"),
    };
    try_collect(codes.iter().map(code), CODES).map(Some)
}

#[cfg(test)]
mod tests;

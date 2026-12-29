//! The columns that `each()` selects, the expansion of an expression that
//! holds `each()` into one expression for each selected column, and the names
//! of the columns that a call computes.
//!
//! A call over a table's columns, such as `r8summarize()`, takes entries, each
//! an expression with an optional name and optional exact names of its
//! columns. An `each()` in an expression selects columns of the table by its
//! arguments: `names`, `base_type`, `starts_with`, `ends_with`, `matches`, and
//! `exclude`, which combine by AND, while the values of one argument combine by
//! OR. Without arguments it selects every column; in a grouped call, the keys
//! are left out. A column given by name exists, is no key of a grouped call,
//! and satisfies every other argument, or the selection is refused. The
//! columns given by name keep the order given, and the others the table's.
//!
//! Identical `each()` calls in one expression denote the same column. An
//! expression expands over its selection: the one `each()` that selects
//! several columns, or else the first `each()` written. Every other `each()`
//! selects one column, which every expansion reads. A selection of no column
//! is refused, naming the base types of the columns that it could select.
//!
//! An entry's columns are named, in selection order, by `names` where it is
//! given; else, for an entry with `each()`, `<column>_<name>` after the entry's
//! name, or `<column>_<function>` after the outermost function of an unnamed
//! entry; else the entry's name, or `<column>_<function>` where the expression
//! reads one column and `<function>` where it reads none. A map names each
//! column after the column it reads. A name that repeats, or that is a key's,
//! is refused.

use std::collections::HashSet;

use regex::Regex;

use super::calc::Kind;
use super::fault::{
    Example, Part, Phrase, base_type, count, expr, name, names, phrase, series, strings,
};
use super::read::{PathFound, ReadFault};
use super::{Among, Fault, RuleError, Shape};
use crate::diagnostic::Received;
use crate::diagnostic::relations::{MapNeed, Relation};
use crate::index::IndexFault;
use crate::ir::{Closure, FieldPath, FieldType, FunctionDef, Logic, Operator, ReturnType};
use crate::metadata::ColumnKind;
use crate::name_index::NameIndex;

/// The arguments of `each()`, in the order that its text writes them.
pub const ARGUMENTS: [&str; 6] = [
    "names",
    "base_type",
    "starts_with",
    "ends_with",
    "matches",
    "exclude",
];

/// What an argument of `each()` takes, one text or several.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[non_exhaustive]
pub enum ArgumentTakes {
    /// Names of columns.
    Columns,
    /// Base types, of [`ColumnKind::BASE_TYPES`].
    BaseTypes,
    /// Parts of names.
    Texts,
}

impl ArgumentTakes {
    /// What `argument`, one of [`ARGUMENTS`], takes; `None` for another name.
    pub fn of(argument: &str) -> Option<ArgumentTakes> {
        Some(match argument {
            "names" | "exclude" => ArgumentTakes::Columns,
            "base_type" => ArgumentTakes::BaseTypes,
            "starts_with" | "ends_with" | "matches" => ArgumentTakes::Texts,
            _ => return None,
        })
    }
}

/// An entry of a call over a table's columns.
#[derive(Debug, Clone, Copy)]
pub struct Entry<'e> {
    /// The entry's name, `None` for an unnamed entry.
    pub name: Option<&'e str>,
    /// The expression.
    pub expr: &'e Logic,
    /// The exact names of the entry's columns, one for each column of its
    /// selection, in selection order: `calc(names = )`.
    pub names: Option<&'e [String]>,
}

/// How a call names the columns of its entries.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Naming {
    /// After each entry's name, or its outermost function, and the columns of
    /// its selection: `r8summarize()` and `r8set()`.
    Entries,
    /// After the column that each expansion reads: the map of one expression
    /// over the columns of a table, `r8map()`, whose expression holds `each()`.
    Columns,
}

/// A column of the table that a selection considers.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Column {
    /// The column's name.
    pub name: String,
    /// Its base type ([`ColumnKind::base_type`]), `None` for a column of no
    /// column type.
    pub base_type: Option<&'static str>,
}

/// A column that a call computes.
#[derive(Debug, Clone, PartialEq)]
pub struct Expanded {
    /// The column's name.
    pub name: String,
    /// The position of its entry.
    pub entry: usize,
    /// The column of the selection that the expression expands over, which
    /// stands for its `each()`; `None` for an entry without `each()`.
    pub from: Option<String>,
    /// The entry's expression with each `each()` in it replaced by a column.
    pub expr: Logic,
}

/// Why a selection leaves out a column.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum LeftOut {
    /// A key of a grouped call.
    Key,
    /// A column of another base type.
    BaseType,
    /// A column whose name starts with none of the prefixes.
    StartsWith,
    /// A column whose name ends with none of the suffixes.
    EndsWith,
    /// A column whose name matches none of the patterns.
    Matches,
    /// A column that the selection excludes.
    Exclude,
}

impl LeftOut {
    /// The reason as a word: `key`, or the argument of `each()` that leaves
    /// the column out.
    pub fn as_str(self) -> &'static str {
        match self {
            LeftOut::Key => "key",
            LeftOut::BaseType => "base_type",
            LeftOut::StartsWith => "starts_with",
            LeftOut::EndsWith => "ends_with",
            LeftOut::Matches => "matches",
            LeftOut::Exclude => "exclude",
        }
    }
}

/// A column that a selection considers: selected, or left out and why.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Considered {
    /// The column's name.
    pub column: String,
    /// Why the selection leaves it out; `None` where it selects it.
    pub left_out: Option<LeftOut>,
}

/// What one `each()` of an entry selects.
#[derive(Debug, Clone, PartialEq)]
pub struct Selection {
    /// The position of the entry.
    pub entry: usize,
    /// The `each()` call, as the expression writes it.
    pub each: Logic,
    /// Each column that it considers, in selection order: the columns given
    /// by name, or every column of the table.
    pub columns: Vec<Considered>,
}

/// The columns that a call computes, and what each `each()` selects.
#[derive(Debug, Clone, PartialEq, Default)]
pub struct Expansion {
    /// The columns, the columns of each entry in order, each entry's in
    /// selection order.
    pub columns: Vec<Expanded>,
    /// The selections, by entry, in the order that each expression writes
    /// its `each()` calls.
    pub selections: Vec<Selection>,
}

/// Whether `e` holds `each()`.
pub fn holds_each(e: &Logic) -> bool {
    match e {
        Logic::Call {
            op: Operator::Each, ..
        } => true,
        e => {
            e.body().operands().iter().any(holds_each)
                || matches!(e, Logic::Closure(c) if holds_each(c.body()))
        }
    }
}

/// The columns that one `each()` call names.
#[derive(Debug, Clone, PartialEq, Eq, Default)]
pub struct EachColumns {
    /// Those of `names`, where the call has it.
    pub names: Option<Vec<String>>,
    /// Those of `exclude`, where the call has it.
    pub exclude: Option<Vec<String>>,
    /// Whether another argument, such as `base_type`, selects columns too.
    pub has_condition: bool,
}

/// `expression -> columns`: what each `each()` call of `e` names, in the order written,
/// whether or not a table has the columns.
pub fn each_columns(e: &Logic) -> Vec<EachColumns> {
    let mut calls = Vec::new();
    each_calls(e, String::new(), &mut calls);
    let of = |(call, _): (&Logic, String)| {
        let mut of = EachColumns::default();
        for [name, values] in call.operands().as_chunks::<2>().0 {
            let strings = match values {
                Logic::Array(items) => items.iter().filter_map(Logic::as_str),
                _ => continue,
            };
            let strings = strings.map(str::to_string).collect();
            match name.as_str() {
                Some("names") => of.names = Some(strings),
                Some("exclude") => of.exclude = Some(strings),
                _ => of.has_condition = true,
            }
        }
        of
    };
    calls.into_iter().map(of).collect()
}

/// The columns that the `each()` calls of `entries` name, by `names` and by
/// `exclude`, each once, where every call selects by `names`; `None` where a
/// call selects otherwise or does not read. Such a selection considers its
/// named columns alone, so that [`expand`] over these columns gives what it
/// gives over every column of the table, or refuses where that does.
pub fn named_columns(entries: &[Entry<'_>]) -> Option<Vec<String>> {
    let mut calls = Vec::new();
    for e in entries {
        each_calls(e.expr, String::new(), &mut calls);
    }
    let mut out: Vec<String> = Vec::new();
    for (call, path) in calls {
        let s = selector(call, &path).ok()?;
        let (names, _) = s.names?;
        out.extend(names);
        out.extend(s.exclude.into_iter().flat_map(|(x, _)| x));
    }
    let earlier = crate::name_index::earlier(out.len(), |i| out[i].as_str());
    let mut once = earlier.iter().map(Option::is_none);
    out.retain(|_| once.next().unwrap_or(false));
    Some(out)
}

/// What a map over a table's columns needs of a typed function that it cannot
/// call ([`map_entry`]), which the refusal `not_mappable_function` states.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct NotMappable {
    /// What the function lacks.
    pub need: MapNeed,
    /// For [`MapNeed::ScalarReturn`], the declared return type, as the
    /// notation writes it, or "its own type" for `Self`.
    pub returns: Option<String>,
}

impl NotMappable {
    /// The refusal `not_mappable_function` of the typed function `function`,
    /// received as `received`.
    pub fn relation(self, function: String, received: Received) -> Relation {
        Relation::NotMappable {
            function,
            need: self.need,
            item: None,
            returns: self.returns,
            received,
        }
    }
}

/// The signature of a typed function that a map calls on each item of a
/// list, a vector, or a table's columns ([`map_signature`]), borrowed from its
/// declaration.
#[derive(Debug, Clone, PartialEq)]
pub struct MapSignature<'d> {
    /// The first parameter, which takes each item.
    pub item: &'d str,
    /// The other parameters, in declared order, which a map over items takes
    /// from `args`.
    pub others: Vec<&'d str>,
    /// The declared return type.
    pub returns: &'d ReturnType,
}

impl MapSignature<'_> {
    /// The kind of the vector that collects the results of a map over items,
    /// by the declared return type through `option()`: a scalar's kind; or
    /// `None`, a list of the values, for any other type, `Self` included. A
    /// date-time of any zone is one of them: each call gives a zone of its own,
    /// which its value keeps in a list, and a vector has one zone.
    pub fn kind(&self) -> Option<Kind> {
        kind_of_type(self.returned()?)
    }

    /// The zone of the date-times that the function returns
    /// ([`Kind::DateTime`]), which their vector has also for no item; `None`
    /// for an unset zone and for another kind.
    pub fn zone(&self) -> Option<&str> {
        match self.returned()? {
            FieldType::Posixct { zone, .. } => zone.as_deref(),
            _ => None,
        }
    }

    /// The type of the cells of a column that the function returns whole: the element of a
    /// vector of values of a column, or a factor. `None` for a function that returns one
    /// value or a value of another type.
    ///
    /// The declaration decides between one value and a column, and the length of a
    /// returned vector does not.
    pub fn column(&self) -> Option<&FieldType> {
        let ReturnType::Type(t) = self.returns else {
            return None;
        };
        match t.as_ref() {
            FieldType::Vec { element, .. } => kind_of_type(element).map(|_| &**element),
            t @ (FieldType::Factor { .. } | FieldType::FactorOpen { .. }) => Some(t),
            _ => None,
        }
    }

    /// The declared return type through `option()`, or `None` for `Self`.
    fn returned(&self) -> Option<&FieldType> {
        let ReturnType::Type(t) = self.returns else {
            return None;
        };
        Some(match t.as_ref() {
            FieldType::Option { inner } => inner,
            t => t,
        })
    }
}

/// The kind of a column whose cells are of the scalar type `t`; `None` for another type.
fn kind_of_type(t: &FieldType) -> Option<Kind> {
    Some(match t {
        FieldType::Logical => Kind::Logical,
        FieldType::Integer(_) => Kind::Integer,
        FieldType::Double(_) => Kind::Double,
        FieldType::Character(_) => Kind::Character,
        FieldType::Date => Kind::Date,
        FieldType::Posixct { .. } => Kind::DateTime,
        FieldType::CivilDatetime => Kind::Civil,
        _ => return None,
    })
}

/// `(function, lengths by column) -> rows`: the rows of the table of the columns that the
/// typed function `function` returned, one for each column of `lengths`, with the number of
/// its values; 0 for no column. Refuses two columns of different lengths.
pub fn mapped_rows<'n>(
    function: &str,
    lengths: impl IntoIterator<Item = (&'n str, u64)>,
) -> Result<u64, Box<Relation>> {
    let mut lengths = lengths.into_iter();
    let Some((first, rows)) = lengths.next() else {
        return Ok(0);
    };
    match lengths.find(|(_, n)| *n != rows) {
        Some((other, n)) => Err(Box::new(Relation::MapLengths {
            function: function.to_string(),
            first: (first.to_string(), rows),
            other: (other.to_string(), n),
        })),
        None => Ok(rows),
    }
}

/// The signature of the typed function whose declaration is `def` for a map;
/// refuses, in this order, a function without a declaration or whose first
/// parameter declares no type ([`MapNeed::ItemType`]), and one without a
/// return type ([`MapNeed::ReturnType`]).
pub fn map_signature(def: Option<&FunctionDef>) -> Result<MapSignature<'_>, NotMappable> {
    let refuse = |need| NotMappable {
        need,
        returns: None,
    };
    let def = def.ok_or(refuse(MapNeed::ItemType))?;
    let item = def
        .params
        .first()
        .filter(|p| p.ty().is_some())
        .ok_or(refuse(MapNeed::ItemType))?;
    let returns = def
        .return_type
        .as_ref()
        .ok_or(refuse(MapNeed::ReturnType))?;
    Ok(MapSignature {
        item: item.name(),
        others: def.params[1..].iter().map(|p| p.name()).collect(),
        returns,
    })
}

/// What a map over items refuses in the names of its constant arguments
/// `args` ([`items_arguments`]).
#[derive(Debug, Clone, PartialEq, Eq)]
#[non_exhaustive]
pub enum ArgumentsRefusal {
    /// A name given twice (`name_repeated`).
    Repeated(String),
    /// The parameter that takes each item (`not_mappable_function`,
    /// [`MapNeed::ItemNotInArgs`]).
    Item,
    /// A name of no parameter after the first (`unknown_parameter`).
    Unknown(String),
}

/// Checks the names `keys` of the constant arguments of a map over items of
/// the function of `sig`; refuses, in this order, the first name given twice,
/// the parameter that takes each item, and the first name of no other
/// parameter.
pub fn items_arguments(sig: &MapSignature<'_>, keys: &[&str]) -> Result<(), ArgumentsRefusal> {
    let earlier = crate::name_index::earlier(keys.len(), |i| keys[i]);
    if let Some(i) = earlier.iter().position(Option::is_some) {
        return Err(ArgumentsRefusal::Repeated(keys[i].to_string()));
    }
    if keys.contains(&sig.item) {
        return Err(ArgumentsRefusal::Item);
    }
    match keys.iter().find(|k| !sig.others.contains(k)) {
        Some(k) => Err(ArgumentsRefusal::Unknown(k.to_string())),
        None => Ok(()),
    }
}

impl ArgumentsRefusal {
    /// The refusal of the map of the typed function `function`, whose
    /// signature is `sig`: `name_received` describes a refused name as the
    /// host received it, and `function_received` the function.
    pub fn relation(
        self,
        function: String,
        sig: &MapSignature<'_>,
        name_received: impl FnOnce(&str) -> Received,
        function_received: impl FnOnce() -> Received,
    ) -> Relation {
        match self {
            ArgumentsRefusal::Repeated(name) => Relation::NameRepeated {
                argument: "args".to_string(),
                received: name_received(&name),
                name,
            },
            ArgumentsRefusal::Item => Relation::NotMappable {
                function,
                need: MapNeed::ItemNotInArgs,
                item: Some(sig.item.to_string()),
                returns: None,
                received: function_received(),
            },
            ArgumentsRefusal::Unknown(name) => Relation::UnknownParameter {
                function,
                parameters: sig.others.iter().map(|p| p.to_string()).collect(),
                received: name_received(&name),
                name,
            },
        }
    }
}

/// The entry of the map of the typed function `name`, whose declaration is
/// `def`, over a table's columns (`r8map(x, f)`): the call `name(item =
/// each())`, whose first parameter, `item`, takes each selected column. The
/// map refuses what [`map_signature`] refuses, then a function whose return
/// type is `Self` or no scalar of a column, of `option()` or not
/// ([`MapNeed::ScalarReturn`]), which the refusal writes in the syntax `s`.
pub fn map_entry(
    name: &str,
    def: Option<&FunctionDef>,
    s: &dyn crate::problem::Syntax,
) -> Result<Logic, NotMappable> {
    let sig = map_signature(def)?;
    let scalar = |returns| NotMappable {
        need: MapNeed::ScalarReturn,
        returns: Some(returns),
    };
    let ReturnType::Type(returns) = sig.returns else {
        return Err(scalar("its own type".to_string()));
    };
    if sig.kind().is_none() {
        return Err(scalar(crate::ir::notation::notation(returns, s)));
    }
    let item = sig.item;
    Ok(Logic::Call {
        op: Operator::Call,
        args: vec![
            Logic::String(name.into()),
            Logic::String(item.into()),
            Logic::Call {
                op: Operator::Each,
                args: Vec::new().into(),
            },
        ]
        .into(),
    })
}

/// The columns of `entries` over a table of the columns `columns`, keyed by
/// `by`: each entry's selections resolved, its expression expanded, and its
/// columns named by `naming`; or the position of the first entry that is
/// refused, with its errors.
pub fn expand(
    entries: &[Entry<'_>],
    columns: &[Column],
    by: &[&str],
    naming: Naming,
) -> Result<Expansion, (usize, Vec<RuleError>)> {
    let mut out = Expansion::default();
    for (at, entry) in entries.iter().enumerate() {
        expand_entry(at, entry, columns, by, naming, &mut out).map_err(|e| (at, e))?;
    }
    // Every name once, and no key's name.
    let earlier = crate::name_index::earlier(out.columns.len(), |i| &out.columns[i].name);
    for (c, earlier) in out.columns.iter().zip(&earlier) {
        if by.contains(&c.name.as_str()) {
            let error = RuleError::new(
                "calc_name_key",
                "",
                Fault::wrong(
                    Shape::Form,
                    "an entry",
                    "must have",
                    phrase!["a name that no column of ", name("by"), " has"],
                )
                .found(phrase![name(&c.name)])
                .hint("give the entry another name"),
            );
            return Err((c.entry, vec![error]));
        }
        if let Some(first) = earlier.map(|j| out.columns[j].entry) {
            let error = repeated(
                &c.name,
                entries[first].expr,
                entries[c.entry].expr,
                first == c.entry,
                naming,
            );
            return Err((c.entry, vec![error]));
        }
    }
    Ok(out)
}

/// The first of the named calculations `entries` whose name one before it has, by its place,
/// with the refusal that [`expand()`] gives both over a table.
pub fn repeated_entry(entries: &[(Option<Box<str>>, Logic)]) -> Option<(usize, RuleError)> {
    let names = |i: usize| entries[i].0.as_deref();
    let named: Vec<usize> = (0..entries.len()).filter(|i| names(*i).is_some()).collect();
    let earlier = crate::name_index::earlier(named.len(), |k| names(named[k]).unwrap_or_default());
    let k = earlier.iter().position(Option::is_some)?;
    let (first, second) = (named[earlier[k]?], named[k]);
    let (name, of) = (names(second)?, |i: usize| &entries[i].1);
    let error = repeated(name, of(first), of(second), false, Naming::Entries);
    Some((second, error))
}

/// The refusal of the name `of`, which a column of the entry `first` has and one of the entry
/// `second`, the same entry where `is_one`.
fn repeated(of: &str, first: &Logic, second: &Logic, is_one: bool, naming: Naming) -> RuleError {
    let found = match is_one {
        true => phrase!["two columns of ", expr(first)],
        false => phrase![expr(first), " and ", expr(second)],
    };
    let hint = match naming {
        Naming::Entries if !holds_each(first) && !holds_each(second) => {
            "give one of the entries another name".into()
        }
        Naming::Entries => phrase![
            "name the entries apart, or give ",
            name("names"),
            "; ",
            Part::Function("R8::map"),
            " keeps the columns' names",
        ],
        Naming::Columns => phrase!["give ", name("names")],
    };
    RuleError::new(
        "calc_name_repeated",
        "",
        Fault::wrong(
            Shape::Form,
            phrase!["the name ", name(of)],
            "must name",
            "one column of the result",
        )
        .found(found)
        .hint(hint),
    )
}

/// The columns that the `each()` call `call` selects among `columns`, keyed
/// by `by`, in selection order, and each column that it considers; or its
/// errors. `r8select()` and `r8drop()` take a selection alone.
pub fn select(
    call: &Logic,
    columns: &[Column],
    by: &[&str],
) -> Result<(Vec<String>, Vec<Considered>), Vec<RuleError>> {
    resolve(call, "", columns, by)
}

/// An item of a selection of several: the name of a column, or an `each()`.
#[derive(Debug, Clone, Copy)]
pub enum SelectItem<'i> {
    /// The column of this name.
    Name(&'i str),
    /// The columns that this `each()` call selects.
    Each(&'i Logic),
}

/// The columns that the items of a selection give.
#[derive(Debug, Clone, PartialEq, Default)]
pub struct SelectedColumns {
    /// The columns, each once, in the order of the items.
    pub columns: Vec<String>,
    /// What each `each()` selects, with the position of its item from 0 as
    /// its entry, a column that an earlier item gives included.
    pub selections: Vec<Selection>,
}

/// Why the items of a selection do not fit a table's columns.
#[derive(Debug, Clone, PartialEq)]
pub enum SelectItemsFault {
    /// A name that is no column, or that an earlier item writes.
    Name(IndexFault),
    /// The `each()` of the item at `at`, from 0, with its errors.
    Each {
        /// The item's position.
        at: usize,
        /// Its errors, of paths into the call.
        errors: Vec<RuleError>,
    },
}

/// The columns that `items` give among `columns`, in the order of the items,
/// and what each `each()` selects; or the first item that does not fit. A
/// column that several items give keeps its first place, where one name at
/// most is written for it: a name written twice is refused. No item gives no
/// column.
pub fn select_items(
    items: &[SelectItem<'_>],
    columns: &[Column],
) -> Result<SelectedColumns, SelectItemsFault> {
    /// How an earlier item gives a column.
    #[derive(Clone, Copy, PartialEq)]
    enum Given {
        No,
        Selected,
        Named,
    }
    let index = NameIndex::new(columns.len());
    let position = |name: &str| index.find(name, |i| columns[i].name.as_str()).first();
    let mut given = vec![Given::No; columns.len()];
    let mut out = SelectedColumns::default();
    for (at, item) in items.iter().enumerate() {
        match *item {
            SelectItem::Name(name) => {
                let fault = |repeated: bool| {
                    let (name, at) = (name.to_string(), at as u64);
                    SelectItemsFault::Name(if repeated {
                        IndexFault::Repeated { name, at }
                    } else {
                        IndexFault::Unknown { name, at }
                    })
                };
                let i = position(name).ok_or_else(|| fault(false))?;
                match std::mem::replace(&mut given[i], Given::Named) {
                    Given::No => out.columns.push(name.to_string()),
                    Given::Selected => {}
                    Given::Named => return Err(fault(true)),
                }
            }
            SelectItem::Each(call) => {
                let (selected, considered) = select(call, columns, &[])
                    .map_err(|errors| SelectItemsFault::Each { at, errors })?;
                for name in selected {
                    let i = position(&name).expect("a selected name is a column");
                    if given[i] == Given::No {
                        given[i] = Given::Selected;
                        out.columns.push(name);
                    }
                }
                out.selections.push(Selection {
                    entry: at,
                    each: call.clone(),
                    columns: considered,
                });
            }
        }
    }
    Ok(out)
}

/// An `each()` call of an expression, its path, and what it selects.
struct Each<'l> {
    call: &'l Logic,
    path: String,
    selected: Vec<String>,
}

/// Adds the columns and the selections of the entry at `at` to `out`.
fn expand_entry(
    at: usize,
    entry: &Entry<'_>,
    columns: &[Column],
    by: &[&str],
    naming: Naming,
    out: &mut Expansion,
) -> Result<(), Vec<RuleError>> {
    if let Some(refused) = map_of_columns(at, entry, columns, by, naming) {
        return Err(vec![refused]);
    }
    let mut calls: Vec<(&Logic, String)> = Vec::new();
    each_calls(entry.expr, String::new(), &mut calls);
    // The distinct calls, in the order written.
    let mut distinct: Vec<Each<'_>> = Vec::new();
    let mut errors = Vec::new();
    for (call, path) in calls {
        if distinct.iter().any(|d| d.call == call) {
            continue;
        }
        match resolve(call, &path, columns, by) {
            Ok((selected, considered)) => {
                out.selections.push(Selection {
                    entry: at,
                    each: call.clone(),
                    columns: considered,
                });
                distinct.push(Each {
                    call,
                    path,
                    selected,
                });
            }
            Err(mut e) => errors.append(&mut e),
        }
    }
    if !errors.is_empty() {
        return Err(errors);
    }
    let several: Vec<usize> = (0..distinct.len())
        .filter(|&i| distinct[i].selected.len() > 1)
        .collect();
    if let [a, b, ..] = several[..] {
        return Err(vec![RuleError::new(
            "each_two",
            distinct[b].path.clone(),
            Fault::wrong(
                Shape::Form,
                "an expression",
                "must expand over",
                "one selection of several columns",
            )
            .found(phrase![
                expr(distinct[a].call),
                " and ",
                expr(distinct[b].call),
            ])
            .hint("write each selection in an entry of its own"),
        )]);
    }
    // Of two selections of one column each, the first written would name the
    // result, until the other selects several: the name would depend on the
    // data.
    if several.is_empty()
        && entry.names.is_none()
        && let [a, b, ..] = &distinct[..]
    {
        let named = match entry.name {
            None => phrase![
                "state the column's name with ",
                name("names"),
                " of ",
                Part::Function("R8::calc"),
            ],
            // An entry takes its name or `names`, not both (`calc_names`).
            Some(n) => phrase![
                "give ",
                name(n),
                " as ",
                name("names"),
                " of ",
                Part::Function("R8::calc"),
                ", in an entry without a name",
            ],
        };
        let one_each = phrase!["write one expression for each pair of columns"];
        return Err(vec![RuleError::new(
            "each_two",
            b.path.clone(),
            Fault::wrong(
                Shape::Form,
                "an expression",
                "must name its columns by",
                "one selection",
            )
            .found(phrase![
                expr(a.call),
                " and ",
                expr(b.call),
                ", of one column each",
            ])
            .hint(Part::Where("R8::calc", Box::new([named, one_each]))),
        )]);
    }
    // The selection that the expression expands over.
    let over = several
        .first()
        .copied()
        .or((!distinct.is_empty()).then_some(0));
    let columns_of: Vec<&str> = match over {
        Some(i) => distinct[i].selected.iter().map(String::as_str).collect(),
        None => Vec::new(),
    };
    // Each column that stands for an `each()` call is read by its path, so
    // its name is a column name.
    for d in &distinct {
        let named = match over {
            Some(i) if d.call == distinct[i].call => &d.selected[..],
            _ => &d.selected[..1],
        };
        if let Some(c) = named.iter().find(|c| !crate::name::is_column_name(c)) {
            return Err(vec![RuleError::new(
                "rule_path",
                d.path.clone(),
                Fault::Read(ReadFault::Path(PathFound::Name(c.to_string()))),
            )]);
        }
    }
    let path = |c: &str| FieldPath::new(&[c]).ok().map(Logic::Path);
    let exprs: Vec<Logic> = match over {
        Some(i) => columns_of
            .iter()
            .map(|c| {
                replace_each(entry.expr, &|call| {
                    let d = distinct.iter().position(|d| d.call == call)?;
                    if d == i {
                        path(c)
                    } else {
                        path(&distinct[d].selected[0])
                    }
                })
            })
            .collect(),
        None => vec![entry.expr.clone()],
    };
    let names = names_of(entry, over.is_some(), &columns_of, &exprs, naming)?;
    let from = columns_of
        .iter()
        .map(|c| Some(c.to_string()))
        .chain(std::iter::repeat(None));
    out.columns.extend(
        names
            .into_iter()
            .zip(exprs)
            .zip(from)
            .map(|((name, expr), from)| Expanded {
                name,
                entry: at,
                from,
                expr,
            }),
    );
    Ok(())
}

/// The `each()` of the columns over which `e` maps, and its function: `each(crp, age)` and
/// `.x * 2` of `map(each(crp, age), .x * 2)` and of `map([crp, age], .x * 2)`. `None` for
/// another expression.
fn mapped_columns(e: &Logic) -> Option<(Logic, &Closure)> {
    let Logic::Call {
        op: Operator::Map,
        args,
    } = e
    else {
        return None;
    };
    let [of, Logic::Closure(f)] = &args[..] else {
        return None;
    };
    let each = match of {
        Logic::Call {
            op: Operator::Each, ..
        } => of.clone(),
        Logic::Array(items) if !items.is_empty() => {
            let column = |x: &Logic| match x {
                Logic::Path(p) if p.names().len() == 1 => Some(Logic::String(p.names()[0].clone())),
                _ => None,
            };
            let names = items.iter().map(column).collect::<Option<Box<[_]>>>()?;
            let names = vec![Logic::String("names".into()), Logic::Array(names)];
            crate::ir::build::call(Operator::Each, names)
        }
        _ => return None,
    };
    Some((each, f))
}

/// Whether the entry `e` maps over columns, which [`expand`] refuses with a suggestion
/// that needs the table's columns.
pub(super) fn maps_columns(e: &Logic) -> bool {
    mapped_columns(e).is_some()
}

/// The refusal of the entry `map(each(crp, age), |v| v - mean(v))` or
/// `map([crp, age], .x * 2)`, a function of several columns, whose hint is the same
/// calculation of `each()`: `each(crp, age) - mean(each(crp, age))`. `None` for another
/// expression, and where that calculation computes no columns.
fn map_of_columns(
    at: usize,
    entry: &Entry<'_>,
    columns: &[Column],
    by: &[&str],
    naming: Naming,
) -> Option<RuleError> {
    let (each, f) = mapped_columns(entry.expr)?;
    let e = f.body().with_element(&each).filter(holds_each)?;
    let expands = |name: Option<&str>| {
        let entry = Entry {
            expr: &e,
            name,
            ..*entry
        };
        expand_entry(at, &entry, columns, by, naming, &mut Expansion::default()).is_ok()
    };
    let mut hint = phrase!["to calculate for each column, write ", expr(&e)];
    if !expands(entry.name) {
        if !expands(Some("new_name")) {
            return None;
        }
        hint.0.push(Part::Words(", with a name for the entry"));
    }
    let what = phrase![Operator::Map, " over an array"];
    let place = "in a column of a table";
    let fault = Fault::Unavailable { what, place, hint };
    Some(RuleError::new("rule_operator", "", fault))
}

/// The names of the columns of an entry: `selected` holds the columns of its
/// selection, where `each` states that it holds `each()`, and `exprs` the
/// expression of each column.
fn names_of(
    entry: &Entry<'_>,
    each: bool,
    selected: &[&str],
    exprs: &[Logic],
    naming: Naming,
) -> Result<Vec<String>, Vec<RuleError>> {
    let wanted = if each { selected.len() } else { 1 };
    let fail = |code: &'static str, fault: Fault| Err(vec![RuleError::new(code, "", fault)]);
    // A map reads its columns by `each()`, whatever names its entry gives.
    if naming == Naming::Columns && !each {
        return fail(
            "map_each",
            Fault::wrong(
                Shape::Place,
                "the expression of a map",
                "must read",
                phrase!["the columns it maps as ", Operator::Each],
            )
            .hint(phrase![
                "as in ",
                Example::MedianEach,
                "; ",
                Part::Function("R8::summarize"),
                " computes an expression without ",
                Operator::Each,
            ]),
        );
    }
    if let Some(given) = entry.names {
        if let Some(entry_name) = entry.name {
            return fail(
                "calc_names",
                Fault::wrong(
                    Shape::Form,
                    name("names"),
                    "must name",
                    "the columns of an entry without a name",
                )
                .found(phrase!["the entry ", name(entry_name)])
                .hint(phrase!["give the entry's name or ", name("names")]),
            );
        }
        if given.len() != wanted {
            let mut expected = phrase![count(wanted, "name", "names")];
            if each {
                expected
                    .0
                    .push(Part::Words(", one for each selected column: "));
                expected.0.push(names(selected.iter().copied(), "and"));
            }
            return fail(
                "calc_names",
                Fault::wrong(Shape::Operand, name("names"), "must give", expected).found(count(
                    given.len(),
                    "name",
                    "names",
                )),
            );
        }
        if given.iter().any(String::is_empty) {
            return fail(
                "calc_names",
                Fault::wrong(
                    Shape::Operand,
                    name("names"),
                    "must hold",
                    "non-empty names",
                )
                .found("an empty name"),
            );
        }
        return Ok(given.to_vec());
    }
    if naming == Naming::Columns {
        if let Some(entry_name) = entry.name {
            return fail(
                "calc_name",
                Fault::wrong(
                    Shape::Form,
                    "a map",
                    "must name",
                    "each column after the column it reads",
                )
                .found(phrase!["the name ", name(entry_name)]),
            );
        }
        return Ok(selected.iter().map(|c| c.to_string()).collect());
    }
    if let Some(name) = entry.name {
        return Ok(if each {
            selected.iter().map(|c| format!("{c}_{name}")).collect()
        } else {
            vec![name.to_string()]
        });
    }
    let Some(f) = outer_function(entry.expr) else {
        return fail(
            "calc_name",
            Fault::wrong(
                Shape::Form,
                "an entry without a name",
                "must be",
                "a call of one function",
            )
            .found(expr(entry.expr))
            .hint(phrase!["name the entry, as in ", Example::Ratio]),
        );
    };
    if each {
        // `before_mean` is the mean of `before`: an expression that reads
        // another column as well computes something else, which its entry
        // names.
        let other = exprs.iter().zip(selected).find_map(|(e, c)| {
            super::reads(e)
                .into_iter()
                .find(|r| r != c)
                .map(|r| [c.to_string(), r])
        });
        if let Some(read) = other {
            let named: Vec<String> = selected.iter().map(|c| format!("{c}_change")).collect();
            return fail(
                "calc_name",
                Fault::wrong(
                    Shape::Form,
                    "an entry without a name",
                    "must read",
                    phrase!["the columns of ", Operator::Each, " alone"],
                )
                .found(names(read.iter().map(String::as_str), "and"))
                .hint(phrase![
                    "name the entry; the name ",
                    name("change"),
                    " gives ",
                    names(named.iter().map(String::as_str), "and"),
                ]),
            );
        }
        return Ok(selected.iter().map(|c| format!("{c}_{f}")).collect());
    }
    match super::reads(entry.expr).as_slice() {
        [] => Ok(vec![f]),
        [c] => Ok(vec![format!("{c}_{f}")]),
        several => fail(
            "calc_name",
            Fault::wrong(
                Shape::Form,
                "an entry without a name",
                "must read",
                phrase!["one column, or the columns of ", Operator::Each],
            )
            .found(names(several.iter().map(String::as_str), "and"))
            .hint("name the entry"),
        ),
    }
}

/// The name of the outermost function of `e`, as a column's name writes it:
/// r8's word for a function of the dialect, in every host, so that one
/// calculation gives one name: `n_missing` for R's `na_count()`, `variance` for
/// `var()`, and `is_missing` for `is.na()`; or a typed function's name without
/// its namespace. R's `%/%` is `floor_div`, a function in r8's text. `None`
/// where the outermost operation is an operator in r8's text, a condition, or
/// no call.
pub(crate) fn outer_function(e: &Logic) -> Option<String> {
    let Logic::Call { op, args, .. } = e else {
        return None;
    };
    match op {
        Operator::Call => {
            let q = args.first()?.as_str()?;
            Some(q.rsplit("::").next().unwrap_or(q).to_string())
        }
        Operator::Each => None,
        op => {
            use super::spelling::{Form, is_variadic};
            let word = rtemis_r8_parser::r8_spelling(*op, Form::Function)?;
            (!is_variadic(*op)).then(|| word.to_string())
        }
    }
}

/// Each `each()` call of `e` and its path, in the order written.
fn each_calls<'l>(e: &'l Logic, path: String, out: &mut Vec<(&'l Logic, String)>) {
    match e {
        Logic::Call { op, args, .. } => {
            let p = format!("{path}/{}", crate::problem::pointer_token(op.as_str()));
            if *op == Operator::Each {
                out.push((e, p));
                return;
            }
            for (i, a) in args.iter().enumerate() {
                each_calls(a, format!("{p}/{i}"), out);
            }
        }
        Logic::Array(items) => {
            for (i, a) in items.iter().enumerate() {
                each_calls(a, format!("{path}/{i}"), out);
            }
        }
        Logic::Closure(c) => {
            each_calls(c.body(), format!("{path}{}", crate::ir::CLOSURE_BODY), out);
        }
        _ => {}
    }
}

/// `e` with each `each()` call replaced by the path of the column that
/// `column` gives it.
fn replace_each(e: &Logic, column: &dyn Fn(&Logic) -> Option<Logic>) -> Logic {
    match e {
        Logic::Call {
            op: Operator::Each, ..
        } => column(e).unwrap_or_else(|| e.clone()),
        e => e.map_operands(&mut |x| replace_each(x, column)),
    }
}

/// The arguments of an `each()` call.
#[derive(Default)]
struct Selector {
    names: Option<(Vec<String>, String)>,
    base_type: Option<Vec<&'static str>>,
    starts_with: Option<Vec<String>>,
    ends_with: Option<Vec<String>>,
    matches: Option<Vec<Regex>>,
    exclude: Option<(Vec<String>, String)>,
}

/// The arguments of the `each()` call `call` at `path`, or its errors.
fn selector(call: &Logic, path: &str) -> Result<Selector, Vec<RuleError>> {
    let Logic::Call { args, .. } = call else {
        unreachable!("an `each()` call")
    };
    let form = |found: Phrase| {
        vec![RuleError::new(
            "each_argument",
            path,
            Fault::wrong(
                Shape::Form,
                Operator::Each,
                "must take",
                phrase![
                    "pairs of an argument, one of ",
                    names(ARGUMENTS, "or"),
                    ", and its strings",
                ],
            )
            .found(found),
        )]
    };
    if args.len() % 2 != 0 {
        return Err(form(phrase![count(args.len(), "operand", "operands")]));
    }
    let mut s = Selector::default();
    let mut seen: HashSet<&str> = HashSet::new();
    let mut errors = Vec::new();
    for (i, pair) in args.chunks(2).enumerate() {
        let Some(key) = pair[0].as_str() else {
            return Err(form(phrase![expr(&pair[0])]));
        };
        if !ARGUMENTS.contains(&key) {
            return Err(form(phrase![name(key)]));
        }
        if !seen.insert(key) {
            return Err(form(phrase![name(key), " twice"]));
        }
        let at = format!("{path}/{}", 2 * i + 1);
        let values: Option<Vec<String>> = match &pair[1] {
            Logic::Array(items) => items
                .iter()
                .map(|v| v.as_str().map(str::to_string))
                .collect(),
            _ => None,
        };
        let Some(values) = values else {
            return Err(form(phrase![name(key), " of ", expr(&pair[1])]));
        };
        // Each name holds the empty text, so it would select every column.
        if matches!(key, "starts_with" | "ends_with" | "matches")
            && let Some(j) = values.iter().position(String::is_empty)
        {
            errors.push(RuleError::new(
                "each_pattern",
                format!("{at}/{j}"),
                Fault::wrong(
                    Shape::Operand,
                    name(key),
                    "must hold",
                    "at least one character",
                )
                .found(Part::Str(String::new()))
                .hint(phrase![
                    "to select columns whatever their names, leave out ",
                    name(key)
                ]),
            ));
            continue;
        }
        match key {
            "names" => {
                let mut once: HashSet<&str> = HashSet::new();
                for (j, v) in values.iter().enumerate() {
                    if !once.insert(v) {
                        errors.push(RuleError::new(
                            "each_column",
                            format!("{at}/{j}"),
                            Fault::wrong(
                                Shape::Operand,
                                Operator::Each,
                                "must name",
                                "each column once",
                            )
                            .found(phrase![name(v), " twice"]),
                        ));
                    }
                }
                s.names = Some((values, at));
            }
            "base_type" => {
                let mut kinds = Vec::with_capacity(values.len());
                for (j, v) in values.iter().enumerate() {
                    match ColumnKind::BASE_TYPES.iter().find(|b| **b == v) {
                        Some(b) => kinds.push(*b),
                        None => {
                            let base = base_type;
                            let hint = match v.as_str() {
                                "numeric" => Some(phrase![
                                    base("double"),
                                    " and ",
                                    base("integer"),
                                    " are the base types of numbers",
                                ]),
                                "string" | "text" => {
                                    Some(phrase![base("character"), " is the base type of texts"])
                                }
                                "datetime" | "POSIXct" => Some(phrase![
                                    base("posixct"),
                                    " is the base type of date-times",
                                ]),
                                _ => None,
                            };
                            errors.push(RuleError::new(
                                "each_base_type",
                                format!("{at}/{j}"),
                                Fault::wrong(
                                    Shape::Operand,
                                    name("base_type"),
                                    "must be",
                                    phrase![
                                        "one of ",
                                        series(ColumnKind::BASE_TYPES, "or", base_type)
                                    ],
                                )
                                .found(Part::Str(v.clone()))
                                .hint_of(hint),
                            ));
                        }
                    }
                }
                s.base_type = Some(kinds);
            }
            "starts_with" => s.starts_with = Some(values),
            "ends_with" => s.ends_with = Some(values),
            "matches" => {
                let mut res = Vec::with_capacity(values.len());
                for (j, v) in values.iter().enumerate() {
                    match Regex::new(v) {
                        Ok(r) => res.push(r),
                        Err(_) => errors.push(RuleError::new(
                            "each_pattern",
                            format!("{at}/{j}"),
                            Fault::wrong(
                                Shape::Operand,
                                name("matches"),
                                "must take",
                                "a regular expression of the syntax of the Rust crate regex",
                            )
                            .found(Part::Str(v.clone())),
                        )),
                    }
                }
                s.matches = Some(res);
            }
            _ => s.exclude = Some((values, at)),
        }
    }
    if errors.is_empty() {
        Ok(s)
    } else {
        Err(errors)
    }
}

/// The columns that the `each()` call `call` at `path` selects among
/// `columns`, in selection order, and each column it considers.
fn resolve(
    call: &Logic,
    path: &str,
    columns: &[Column],
    by: &[&str],
) -> Result<(Vec<String>, Vec<Considered>), Vec<RuleError>> {
    let s = selector(call, path)?;
    let all = || columns.iter().map(|c| c.name.as_str());
    // A name is found by one lookup, so that `k` names among `n` columns take
    // time in `n + k`.
    let index = NameIndex::new(columns.len());
    let column = |name: &str| {
        index
            .find(name, |i| columns[i].name.as_str())
            .first()
            .map(|i| &columns[i])
    };
    let mut errors = Vec::new();
    // An excluded name is a column of the table.
    if let Some((excluded, at)) = &s.exclude {
        for (j, name) in excluded.iter().enumerate() {
            if column(name).is_none() {
                errors.push(RuleError::new(
                    "each_column",
                    format!("{at}/{j}"),
                    Fault::unknown_near(name, Among::NamedColumns, all(), errors.len() < 10),
                ));
            }
        }
    }
    // The first argument that leaves out the column `c`.
    let left_out = |c: &Column| -> Option<LeftOut> {
        if by.contains(&c.name.as_str()) {
            return Some(LeftOut::Key);
        }
        if let Some(b) = &s.base_type
            && !c.base_type.is_some_and(|t| b.contains(&t))
        {
            return Some(LeftOut::BaseType);
        }
        if let Some(p) = &s.starts_with
            && !p.iter().any(|p| c.name.starts_with(p.as_str()))
        {
            return Some(LeftOut::StartsWith);
        }
        if let Some(p) = &s.ends_with
            && !p.iter().any(|p| c.name.ends_with(p.as_str()))
        {
            return Some(LeftOut::EndsWith);
        }
        if let Some(r) = &s.matches
            && !r.iter().any(|r| r.is_match(&c.name))
        {
            return Some(LeftOut::Matches);
        }
        if let Some((x, _)) = &s.exclude
            && x.contains(&c.name)
        {
            return Some(LeftOut::Exclude);
        }
        None
    };
    let mut considered = Vec::new();
    match &s.names {
        Some((names, at)) => {
            for (j, name) in names.iter().enumerate() {
                let Some(c) = column(name) else {
                    errors.push(RuleError::new(
                        "each_column",
                        format!("{at}/{j}"),
                        Fault::unknown_near(name, Among::NamedColumns, all(), errors.len() < 10),
                    ));
                    continue;
                };
                match left_out(c) {
                    None => considered.push(Considered {
                        column: name.clone(),
                        left_out: None,
                    }),
                    Some(LeftOut::Key) => errors.push(RuleError::new(
                        "each_key",
                        format!("{at}/{j}"),
                        Fault::wrong(
                            Shape::Operand,
                            Operator::Each,
                            "must select",
                            "columns other than the keys of a grouped call",
                        )
                        .found(phrase!["the key ", super::fault::name(name)]),
                    )),
                    Some(why) => errors.push(RuleError::new(
                        "each_column",
                        format!("{at}/{j}"),
                        Fault::wrong(
                            Shape::Operand,
                            Operator::Each,
                            "must select",
                            satisfying(&s, why),
                        )
                        .found(match why {
                            LeftOut::BaseType => match c.base_type {
                                Some(b) => phrase![
                                    super::fault::name(name),
                                    ", of the base type ",
                                    base_type(b),
                                ],
                                None => phrase![super::fault::name(name), ", of no base type"],
                            },
                            LeftOut::Exclude => {
                                phrase![super::fault::name(name), ", which it names and excludes"]
                            }
                            _ => phrase![super::fault::name(name)],
                        }),
                    )),
                }
            }
        }
        None => {
            considered = columns
                .iter()
                .map(|c| Considered {
                    column: c.name.clone(),
                    left_out: left_out(c),
                })
                .collect();
        }
    }
    if !errors.is_empty() {
        return Err(errors);
    }
    let selected: Vec<String> = considered
        .iter()
        .filter(|c| c.left_out.is_none())
        .map(|c| c.column.clone())
        .collect();
    if selected.is_empty() {
        return Err(vec![RuleError::new(
            "each_none",
            path,
            Fault::wrong(Shape::Operand, expr(call), "must select", sought(&s))
                .found(none_among(&s, columns, by)),
        )]);
    }
    Ok((selected, considered))
}

/// What a selection that takes no column looked for: the columns that its one
/// condition describes, or one column or more where it has several or none.
fn sought(s: &Selector) -> Phrase {
    let given: Vec<LeftOut> = [
        (s.base_type.is_some(), LeftOut::BaseType),
        (s.starts_with.is_some(), LeftOut::StartsWith),
        (s.ends_with.is_some(), LeftOut::EndsWith),
        (s.matches.is_some(), LeftOut::Matches),
    ]
    .into_iter()
    .filter_map(|(given, why)| given.then_some(why))
    .collect();
    match given.as_slice() {
        &[why] => {
            let mut p = phrase!["one or more "];
            p.0.extend(satisfying(s, why).0);
            p
        }
        _ => phrase!["one column or more"],
    }
}

/// What the table holds for a selection that takes no column, the keys `by`
/// left out: its base types where `base_type` leaves out every column, and
/// otherwise the first names of the columns that the conditions on names read.
fn none_among(s: &Selector, columns: &[Column], by: &[&str]) -> Phrase {
    let free = || columns.iter().filter(|c| !by.contains(&c.name.as_str()));
    let of_type = |c: &&Column| {
        (s.base_type.as_ref()).is_none_or(|b| c.base_type.is_some_and(|t| b.contains(&t)))
    };
    let read: Vec<&str> = free().filter(of_type).map(|c| c.name.as_str()).collect();
    if !read.is_empty() {
        let n = read.len();
        let mut p = phrase!["none, among the "];
        p.0.extend(match &s.base_type {
            Some(_) => satisfying(s, LeftOut::BaseType).0,
            None => phrase![plural(n, "column", "columns")].0,
        });
        let before = if s.base_type.is_some() { ": " } else { " " };
        p.0.extend(phrase![before, names(read, "and")].0);
        return p;
    }
    let mut present: Vec<&str> = Vec::new();
    for t in free().filter_map(|c| c.base_type) {
        if !present.contains(&t) {
            present.push(t);
        }
    }
    if present.is_empty() {
        return phrase!["none, in a table without columns to select"];
    }
    phrase![
        "none, among columns of the base ",
        plural(present.len(), "type", "types"),
        " ",
        series(present, "and", base_type),
    ]
}

/// The columns that the selection `s` takes, by what they satisfy, for the
/// argument `why` that leaves one out: columns of the base type `"double"`.
fn satisfying(s: &Selector, why: LeftOut) -> Phrase {
    let given =
        |v: Option<&[String]>| strings(v.unwrap_or_default().iter().map(String::as_str), "or");
    match why {
        LeftOut::BaseType => {
            let b = s.base_type.as_deref().unwrap_or_default();
            phrase![
                "columns of the base ",
                plural(b.len(), "type", "types"),
                " ",
                series(b.iter().copied(), "or", base_type),
            ]
        }
        LeftOut::StartsWith => {
            phrase![
                "columns whose names start with ",
                given(s.starts_with.as_deref())
            ]
        }
        LeftOut::EndsWith => {
            phrase![
                "columns whose names end with ",
                given(s.ends_with.as_deref())
            ]
        }
        LeftOut::Matches => {
            let r = s
                .matches
                .as_deref()
                .unwrap_or_default()
                .iter()
                .map(Regex::as_str);
            phrase!["columns whose names match ", strings(r, "or")]
        }
        LeftOut::Exclude => phrase!["columns other than those it excludes"],
        LeftOut::Key => phrase!["columns other than the keys of a grouped call"],
    }
}

fn plural(n: usize, one: &'static str, many: &'static str) -> &'static str {
    if n == 1 { one } else { many }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::rules::{ExprPlace, NoSession};
    use serde_json::json;

    fn logic(v: serde_json::Value) -> Logic {
        Logic::from_value(&v).unwrap()
    }

    fn table() -> Vec<Column> {
        [
            ("g", Some("factor")),
            ("alpha", Some("double")),
            ("beta", Some("double")),
            ("n_obs", Some("integer")),
        ]
        .into_iter()
        .map(|(name, base_type)| Column {
            name: name.to_string(),
            base_type,
        })
        .collect()
    }

    fn names(x: &Expansion) -> Vec<&str> {
        x.columns.iter().map(|c| c.name.as_str()).collect()
    }

    fn entry(expr: &Logic) -> Entry<'_> {
        Entry {
            name: None,
            expr,
            names: None,
        }
    }

    /// A map over columns suggests the calculation of `each()`, where that computes a
    /// column for each of them.
    #[test]
    fn a_map_over_columns_suggests_the_calculation_of_each() {
        let hint = |text: &str| {
            let e = crate::rules::parse(text, ExprPlace::Calculation, &NoSession).unwrap();
            let expanded = expand(&[entry(&e)], &table(), &["g"], Naming::Entries);
            expanded.map_or_else(
                |(_, errors)| format!("{:?}", errors[0].fault),
                |_| "".into(),
            )
        };
        for text in [
            "map([alpha, beta], sqrt)",
            "map(each(alpha, beta), |v| v - mean(v))",
        ] {
            assert!(
                hint(text).contains("to calculate for each column"),
                "{text}"
            );
        }
        for text in ["map([alpha, gamma], sqrt)", "map([1, 4], .x + 1)"] {
            assert!(
                !hint(text).contains("to calculate for each column"),
                "{text}"
            );
        }
    }

    /// Each column of an expansion is read by its path, whose names are
    /// column names: a column `""` that a selection takes is `rule_path` at
    /// the `each()` call.
    #[test]
    fn a_selected_column_is_read_by_its_path() {
        let e = logic(json!({"mean": [{"each": ["base_type", ["double"]]}]}));
        let x = expand(&[entry(&e)], &table(), &[], Naming::Entries).unwrap();
        assert_eq!(
            x.columns[1].expr,
            logic(json!({"mean": [{"val": ["beta"]}]}))
        );
        let mut columns = table();
        columns[2].name = String::new();
        let (_, errors) = expand(&[entry(&e)], &columns, &[], Naming::Entries).unwrap_err();
        assert_eq!(
            (errors[0].code, errors[0].path.as_str()),
            ("rule_path", "/mean/0/each")
        );
    }

    #[test]
    fn items_give_each_column_once_in_their_order() {
        use SelectItem::{Each, Name};
        let doubles = logic(json!({"each": ["base_type", ["double"]]}));
        let b = logic(json!({"each": ["starts_with", ["b", "n"]]}));
        let of = |items: &[SelectItem<'_>]| select_items(items, &table());
        let x = of(&[Name("n_obs"), Each(&doubles), Each(&b), Name("g")]).unwrap();
        assert_eq!(x.columns, ["n_obs", "alpha", "beta", "g"]);
        let entries: Vec<usize> = x.selections.iter().map(|s| s.entry).collect();
        assert_eq!(entries, [1, 2]);
        // An `each()` states a column that an earlier item gives as selected.
        let selected = x.selections[1].columns.iter();
        let selected: Vec<&str> = selected
            .filter(|c| c.left_out.is_none())
            .map(|c| c.column.as_str())
            .collect();
        assert_eq!(selected, ["beta", "n_obs"]);
        // A name after an `each()` that selects it keeps the first place.
        let x = of(&[Each(&doubles), Name("beta"), Name("g")]).unwrap();
        assert_eq!(x.columns, ["alpha", "beta", "g"]);
        assert_eq!(of(&[]).unwrap(), SelectedColumns::default());
    }

    #[test]
    fn an_empty_text_selects_no_column() {
        for key in ["starts_with", "ends_with", "matches"] {
            let e = logic(json!({"each": [key, ["a", ""]]}));
            let errors = resolve(&e, "", &table(), &[]).unwrap_err();
            assert_eq!(errors.len(), 1, "{key}");
            assert_eq!(
                (errors[0].code, errors[0].path.as_str()),
                ("each_pattern", "/1/1")
            );
            assert_eq!(
                errors[0].message(&crate::problem::Neutral),
                format!(
                    "`{key}` must hold at least one character, not \"\"; to select columns whatever their names, leave out `{key}`"
                )
            );
        }
    }

    #[test]
    fn the_first_item_that_does_not_fit_is_refused() {
        use SelectItem::{Each, Name};
        let doubles = logic(json!({"each": ["base_type", ["double"]]}));
        let none = logic(json!({"each": ["starts_with", ["z"]]}));
        let of = |items: &[SelectItem<'_>]| select_items(items, &table()).unwrap_err();
        let (name, at) = ("beta".to_string(), 2);
        assert_eq!(
            of(&[Name("beta"), Each(&doubles), Name("beta")]),
            SelectItemsFault::Name(IndexFault::Repeated {
                name: name.clone(),
                at
            })
        );
        // An `each()` between them changes nothing in the count of names.
        assert_eq!(
            of(&[Each(&doubles), Name("beta"), Name("beta")]),
            SelectItemsFault::Name(IndexFault::Repeated { name, at })
        );
        assert_eq!(
            of(&[Name("g"), Name("zz"), Each(&none)]),
            SelectItemsFault::Name(IndexFault::Unknown {
                name: "zz".to_string(),
                at: 1
            })
        );
        let SelectItemsFault::Each { at, errors } = of(&[Name("g"), Each(&none)]) else {
            panic!("the refusal is of the each()");
        };
        assert_eq!((at, errors[0].code), (1, "each_none"));
    }

    #[test]
    fn a_selection_alone_gives_its_columns_and_leaves_no_key_out() {
        let e = logic(json!({"each": ["base_type", ["double", "integer"]]}));
        let (selected, considered) = select(&e, &table(), &[]).unwrap();
        assert_eq!(selected, ["alpha", "beta", "n_obs"]);
        assert_eq!(considered.len(), 4);
        assert_eq!(considered[0].left_out, Some(LeftOut::BaseType));
        let all = logic(json!({"each": []}));
        let (selected, _) = select(&all, &table(), &[]).unwrap();
        assert_eq!(selected, ["g", "alpha", "beta", "n_obs"]);
        let none = logic(json!({"each": ["starts_with", ["z"]]}));
        let errors = select(&none, &table(), &[]).unwrap_err();
        assert_eq!(errors[0].code, "each_none");
        let fault = |call: serde_json::Value| {
            let e = select(&logic(call), &table(), &["beta"]).unwrap_err();
            let r = &crate::problem::RSyntax;
            format!(
                "Expected: {}; {}",
                e[0].fault.expected(r),
                e[0].fault.received(r)
            )
        };
        let named = fault(json!({"each": ["starts_with", ["z"]]}));
        assert!(
            named.contains("one or more columns whose names start with \"z\""),
            "{named}"
        );
        assert!(
            named.contains("none, among the columns `g`, `alpha`, and `n_obs`"),
            "{named}"
        );
        let typed = fault(json!({"each": ["base_type", ["date"]]}));
        assert!(
            typed.contains(
                "none, among columns of the base types \"factor\", \"double\", and \"integer\""
            ),
            "{typed}"
        );
        let both = fault(json!({"each": ["base_type", ["double"], "starts_with", ["z"]]}));
        assert!(both.contains("Expected: one column or more"), "{both}");
        assert!(
            both.contains("none, among the columns of the base type \"double\": `alpha`"),
            "{both}"
        );
    }

    #[test]
    fn the_outermost_function_names_a_column() {
        let f = |v| outer_function(&logic(v));
        assert_eq!(
            f(json!({"variance": [{"val": ["x"]}]})).as_deref(),
            Some("variance")
        );
        assert_eq!(
            f(json!({"is_na": [{"val": ["x"]}]})).as_deref(),
            Some("is_missing")
        );
        assert_eq!(
            f(json!({"is_finite": [{"val": ["x"]}]})).as_deref(),
            Some("is_finite")
        );
        assert_eq!(
            f(json!({"call": ["pkg::trimmed_mean", "x", {"val": ["x"]}]})).as_deref(),
            Some("trimmed_mean")
        );
        assert_eq!(
            f(json!({"floor_div": [{"val": ["x"]}, 2]})).as_deref(),
            Some("floor_div")
        );
        assert_eq!(f(json!({"/": [{"val": ["x"]}, 2]})), None);
        assert_eq!(f(json!({"+": [{"val": ["x"]}, 1, 2]})), None);
        assert_eq!(f(json!({"each": []})), None);
        assert_eq!(f(json!({"val": ["x"]})), None);
    }

    /// A column's name takes R's word for every function but six, whose words
    /// differ between R and r8.
    #[test]
    fn a_column_s_name_takes_r8_s_word() {
        use super::super::spelling::{Form, r_spelling};
        let differ: Vec<(String, String)> = Operator::ALL
            .iter()
            .filter_map(|op| {
                let r = r_spelling(*op, Form::Function)?.replace('.', "_");
                let name = outer_function(&crate::ir::build::call(*op, vec![])).unwrap();
                (r != name).then_some((r, name))
            })
            .collect();
        let differ: Vec<(&str, &str)> = differ
            .iter()
            .map(|(r, name)| (r.as_str(), name.as_str()))
            .collect();
        assert_eq!(
            differ,
            [
                ("paste0", "concat"),
                ("is_null", "is_nothing"),
                ("nchar", "n_chars"),
                ("is_na", "is_missing"),
                ("var", "variance"),
                ("na_count", "n_missing"),
            ]
        );
    }

    #[test]
    fn a_typed_function_names_the_columns_of_its_selection() {
        let e =
            logic(json!({"call": ["pkg::trimmed_mean", "x", {"each": ["base_type", ["double"]]}]}));
        let x = expand(&[entry(&e)], &table(), &["g"], Naming::Entries).unwrap();
        assert_eq!(names(&x), ["alpha_trimmed_mean", "beta_trimmed_mean"]);
        assert_eq!(
            x.columns[1].expr,
            logic(json!({"call": ["pkg::trimmed_mean", "x", {"val": ["beta"]}]}))
        );
    }

    #[test]
    fn every_column_but_the_keys() {
        let e = logic(json!({"n_distinct": [{"each": []}]}));
        let x = expand(&[entry(&e)], &table(), &["g"], Naming::Entries).unwrap();
        assert_eq!(
            names(&x),
            ["alpha_n_distinct", "beta_n_distinct", "n_obs_n_distinct"]
        );
        assert_eq!(
            x.selections[0].columns[0],
            Considered {
                column: "g".into(),
                left_out: Some(LeftOut::Key)
            }
        );
        // Without keys, every column.
        let x = expand(&[entry(&e)], &table(), &[], Naming::Entries).unwrap();
        assert_eq!(x.columns.len(), 4);
    }

    #[test]
    fn a_map_names_columns_after_their_own() {
        let e = logic(json!({"median": [{"each": ["names", ["beta", "alpha"]]}]}));
        let x = expand(&[entry(&e)], &table(), &[], Naming::Columns).unwrap();
        assert_eq!(names(&x), ["beta", "alpha"]);
        // Each column records the column that its `each()` stands for, whatever
        // its name.
        let given = ["b".to_string(), "a".to_string()];
        let renamed = Entry {
            names: Some(&given),
            ..entry(&e)
        };
        let x = expand(&[renamed], &table(), &[], Naming::Columns).unwrap();
        let from: Vec<Option<&str>> = x.columns.iter().map(|c| c.from.as_deref()).collect();
        assert_eq!(from, [Some("beta"), Some("alpha")]);
        let plain = logic(json!({"n": []}));
        let x = expand(&[entry(&plain)], &table(), &[], Naming::Entries).unwrap();
        assert_eq!(x.columns[0].from, None);
        let named = Entry {
            name: Some("m"),
            ..entry(&e)
        };
        let (_, errors) = expand(&[named], &table(), &[], Naming::Columns).unwrap_err();
        assert_eq!(errors[0].code, "calc_name");
        // An expression without `each()` is refused, whatever names it gives.
        let plain = logic(json!({"median": [{"val": ["alpha"]}]}));
        let given = ["m".to_string()];
        let with_names = Entry {
            names: Some(&given),
            ..entry(&plain)
        };
        let (_, errors) = expand(&[with_names], &table(), &[], Naming::Columns).unwrap_err();
        assert_eq!(errors[0].code, "map_each");
    }

    #[test]
    fn a_name_of_two_entries_is_refused_with_and_without_a_table() {
        let mean = logic(json!({"mean": [{"val": ["alpha"]}]}));
        let max = logic(json!({"max": [{"val": ["alpha"]}]}));
        let named = |n: Option<&str>, e: &Logic| (n.map(Into::into), e.clone());
        let entries = [
            named(Some("a"), &mean),
            named(None, &mean),
            named(Some("a"), &max),
        ];
        let (at, alone) = repeated_entry(&entries).unwrap();
        assert_eq!(at, 2);
        let given = |e| Entry {
            name: Some("a"),
            ..entry(e)
        };
        let over = expand(&[given(&mean), given(&max)], &table(), &[], Naming::Entries);
        let sentence = |e: &RuleError| e.message(&crate::problem::Neutral);
        assert_eq!(sentence(&over.unwrap_err().1[0]), sentence(&alone));
        assert!(repeated_entry(&entries[..2]).is_none());
    }

    #[test]
    fn names_repeated_within_an_entry_or_empty_are_refused() {
        let e = logic(json!({"mean": [{"each": ["names", ["alpha", "beta"]]}]}));
        let given = ["a".to_string(), "a".to_string()];
        let one = Entry {
            names: Some(&given),
            ..entry(&e)
        };
        let (at, errors) = expand(&[one], &table(), &[], Naming::Entries).unwrap_err();
        assert_eq!((at, errors[0].code), (0, "calc_name_repeated"));
        assert!(
            errors[0]
                .message(&crate::problem::Neutral)
                .contains("two columns of `mean(each(alpha, beta))`")
        );
        let given = ["a".to_string(), String::new()];
        let empty = Entry {
            names: Some(&given),
            ..entry(&e)
        };
        let (_, errors) = expand(&[empty], &table(), &[], Naming::Entries).unwrap_err();
        assert_eq!(errors[0].code, "calc_names");
    }

    #[test]
    fn every_argument_states_what_it_takes() {
        assert!(ARGUMENTS.iter().all(|a| ArgumentTakes::of(a).is_some()));
        assert_eq!(ArgumentTakes::of("numeric"), None);
    }

    #[test]
    fn a_selection_of_no_column_names_the_base_types_present() {
        let e = logic(json!({"mean": [{"each": ["base_type", ["date"]]}]}));
        let (_, errors) = expand(&[entry(&e)], &table(), &["g"], Naming::Entries).unwrap_err();
        assert_eq!(
            errors[0].message(&crate::problem::Neutral),
            "`each(base_type = \"date\")` must select one or more columns of the base type \"date\", not none, among columns \
             of the base types \"double\" and \"integer\""
        );
    }

    #[test]
    fn an_alias_of_a_base_type_states_the_base_types() {
        let e = logic(json!({"mean": [{"each": ["base_type", ["numeric"]]}]}));
        let (_, errors) = expand(&[entry(&e)], &table(), &[], Naming::Entries).unwrap_err();
        assert_eq!(errors[0].code, "each_base_type");
        let message = errors[0].message(&crate::problem::Neutral);
        assert!(
            message.ends_with("; \"double\" and \"integer\" are the base types of numbers"),
            "{message}"
        );
    }

    /// A map calls a typed function whose first parameter declares its type
    /// and whose return type is a scalar of a column; it refuses the others in
    /// the order that the declaration is read.
    #[test]
    fn a_map_calls_a_function_of_a_typed_item_and_a_scalar_result() {
        let need = |def: Option<&FunctionDef>| {
            map_entry("demo::f", def, &crate::problem::Neutral).map_err(|e| e.need)
        };
        let scalar = function(json!({
            "name": "f",
            "params": [{"name": "x", "type": {"kind": "double"}}, "k"],
            "return_type": {"kind": "option", "inner": {"kind": "double"}},
        }));
        assert_eq!(
            map_entry("demo::f", Some(&scalar), &crate::problem::Neutral),
            Ok(logic(json!({"call": ["demo::f", "x", {"each": []}]})))
        );
        assert_eq!(need(None), Err(MapNeed::ItemType));
        let untyped =
            function(json!({"name": "f", "params": ["x"], "return_type": {"kind": "double"}}));
        assert_eq!(need(Some(&untyped)), Err(MapNeed::ItemType));
        let no_return =
            function(json!({"name": "f", "params": [{"name": "x", "type": {"kind": "double"}}]}));
        assert_eq!(need(Some(&no_return)), Err(MapNeed::ReturnType));
        let vector = function(json!({
            "name": "f",
            "params": [{"name": "x", "type": {"kind": "double"}}],
            "return_type": {"kind": "vec", "element": {"kind": "double"}},
        }));
        let refused = map_entry("demo::f", Some(&vector), &crate::problem::Neutral).unwrap_err();
        assert_eq!(refused.need, MapNeed::ScalarReturn);
        assert!(refused.returns.is_some_and(|r| r.contains("vec")));
        let own = function(json!({
            "name": "f",
            "params": [{"name": "x", "type": {"kind": "double"}}],
            "return_type": "Self",
        }));
        let refused = map_entry("demo::f", Some(&own), &crate::problem::Neutral).unwrap_err();
        assert_eq!(refused.need, MapNeed::ScalarReturn);
        assert_eq!(refused.returns.as_deref(), Some("its own type"));
    }

    /// The declared return type decides whether a function gives a column, and the columns
    /// of one table have one length.
    #[test]
    fn a_function_that_returns_a_vector_gives_a_column() {
        let column = |t: serde_json::Value| {
            let def = function(json!({
                "name": "f",
                "params": [{"name": "x", "type": {"kind": "double"}}],
                "return_type": t,
            }));
            let sig = map_signature(Some(&def)).unwrap();
            sig.column().map(|t| format!("{t:?}"))
        };
        let vec = |t: &str| json!({"kind": "vec", "element": {"kind": t}});
        assert_eq!(column(vec("date")), Some(format!("{:?}", FieldType::Date)));
        assert!(column(json!({"kind": "factor", "levels": ["a"]})).is_some());
        assert_eq!(column(json!({"kind": "double"})), None);
        assert_eq!(
            column(json!({"kind": "option", "inner": vec("double")})),
            None
        );
        assert_eq!(
            column(json!({"kind": "vec", "element": vec("double")})),
            None
        );
        assert_eq!(column(json!("Self")), None);

        assert_eq!(mapped_rows("f", []).ok(), Some(0));
        assert_eq!(mapped_rows("f", [("a", 1), ("b", 1)]).ok(), Some(1));
        let refused = mapped_rows("f", [("a", 1500), ("b", 1500), ("c", 2), ("d", 3)]);
        use crate::diagnostic::Refusal;
        let refused = refused.unwrap_err();
        assert_eq!(refused.code(), "map_lengths");
        assert_eq!(
            refused.headline(&crate::problem::Neutral),
            "`f()` must return as many values for each column, not 1,500 for `a` and 2 for `c`."
        );
    }

    fn function(v: serde_json::Value) -> FunctionDef {
        crate::ir::json::test_support::from_value(v, &crate::rules::NoLookup).unwrap()
    }

    /// A map over items takes the function's item, its other parameters, and
    /// the container of its results by the return type through `option()`;
    /// any other return type, `Self` included, collects into a list.
    #[test]
    fn a_map_signature_names_the_item_the_others_and_the_kind_of_its_results() {
        let returning = |t: serde_json::Value| {
            function(json!({
                "name": "f",
                "params": [{"name": "x", "type": {"kind": "double"}}, "k", "w"],
                "return_type": t,
            }))
        };
        let def = returning(json!({"kind": "option", "inner": {"kind": "date"}}));
        let sig = map_signature(Some(&def)).unwrap();
        assert_eq!(
            (sig.item, sig.others.as_slice()),
            ("x", ["k", "w"].as_slice())
        );
        assert_eq!(sig.kind(), Some(Kind::Date));
        for (t, kind) in [
            (json!({"kind": "logical"}), Some(Kind::Logical)),
            (json!({"kind": "integer"}), Some(Kind::Integer)),
            (json!({"kind": "double"}), Some(Kind::Double)),
            (json!({"kind": "character"}), Some(Kind::Character)),
            (json!({"kind": "posixct"}), Some(Kind::DateTime)),
            (json!({"kind": "civil_datetime"}), Some(Kind::Civil)),
            (json!({"kind": "posixct_open"}), None),
            (json!({"kind": "vec", "element": {"kind": "double"}}), None),
            (json!("Self"), None),
        ] {
            let def = returning(t);
            assert_eq!(map_signature(Some(&def)).unwrap().kind(), kind);
        }
        for (t, zone) in [
            (
                json!({"kind": "option", "inner": {"kind": "posixct", "zone": "Asia/Tokyo"}}),
                Some("Asia/Tokyo"),
            ),
            (json!({"kind": "posixct"}), None),
            (json!({"kind": "date"}), None),
        ] {
            let def = returning(t);
            assert_eq!(map_signature(Some(&def)).unwrap().zone(), zone);
        }
        let need = |def: Option<&FunctionDef>| map_signature(def).map(|_| ()).map_err(|e| e.need);
        assert_eq!(need(None), Err(MapNeed::ItemType));
        let untyped =
            function(json!({"name": "f", "params": ["x"], "return_type": {"kind": "double"}}));
        assert_eq!(need(Some(&untyped)), Err(MapNeed::ItemType));
        let none = function(json!({"name": "f", "params": [], "return_type": {"kind": "double"}}));
        assert_eq!(need(Some(&none)), Err(MapNeed::ItemType));
        let no_return =
            function(json!({"name": "f", "params": [{"name": "x", "type": {"kind": "double"}}]}));
        assert_eq!(need(Some(&no_return)), Err(MapNeed::ReturnType));
    }

    /// The names of a map's constant arguments are refused in order: a name
    /// given twice, the item's parameter, then a name of no other parameter.
    #[test]
    fn the_arguments_of_a_map_over_items_are_checked_in_order() {
        let def = function(json!({
            "name": "f",
            "params": [{"name": "x", "type": {"kind": "double"}}, "k", "w"],
            "return_type": {"kind": "double"},
        }));
        let sig = map_signature(Some(&def)).unwrap();
        assert_eq!(items_arguments(&sig, &[]), Ok(()));
        assert_eq!(items_arguments(&sig, &["w", "k"]), Ok(()));
        assert_eq!(
            items_arguments(&sig, &["z", "k", "x", "k"]),
            Err(ArgumentsRefusal::Repeated("k".to_string()))
        );
        assert_eq!(
            items_arguments(&sig, &["z", "x"]),
            Err(ArgumentsRefusal::Item)
        );
        assert_eq!(
            items_arguments(&sig, &["k", "z", "y"]),
            Err(ArgumentsRefusal::Unknown("z".to_string()))
        );
        use crate::diagnostic::{Object, Refusal};
        let relation = |keys: &[&str]| {
            let e = items_arguments(&sig, keys).unwrap_err();
            let received = || Received::of(Object::Value);
            e.relation("f".to_string(), &sig, |_| received(), received)
        };
        assert_eq!(relation(&["k", "k"]).code(), "name_repeated");
        assert!(matches!(
            relation(&["x"]),
            Relation::NotMappable { need: MapNeed::ItemNotInArgs, item: Some(i), .. } if i == "x"
        ));
        assert!(matches!(
            relation(&["z"]),
            Relation::UnknownParameter { name, parameters, .. } if name == "z" && parameters == ["k", "w"]
        ));
    }
}

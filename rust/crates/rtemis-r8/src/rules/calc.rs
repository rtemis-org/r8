//! Columns computed by an expression of the rule dialect, and summaries of
//! the groups of a table's rows.
//!
//! [`compute`] evaluates expressions over the rows of a table: a column of
//! every row, in which an aggregate is over all rows or over the row's group,
//! or, for a summary, a column of one value for each group. Groups are the
//! distinct values of key columns, numbered in the order of [`r8sort()`]'s
//! keys: ascending, missing last, strings by code point, factors by level.
//! [`expand`] expands each expression that holds `each()` into one
//! expression for each column of its selection, and names the columns.
//!
//! An expression calls a typed function through the host's [`Functions`]:
//! once over all rows, or once for each group, with the cells of the group
//! for each parameter of `vec(T)` and a constant for each scalar parameter.
//!
//! [`r8sort()`]: crate::rules

use std::collections::HashMap;
use std::sync::Arc;
use std::time::Instant;

use super::compile::{ArgValue, Calc, Cell, Expr, Op, RowScope, Rows, RuleError, compile_calc};
pub use super::each::{
    Column, Considered, Entry, Expanded, Expansion, LeftOut, Naming, Selection, holds_each,
};
use super::eval::Scalar;
use super::kernel::Kernel;
use super::rows::{Block, Eval, Failed, Groups, Held, MISSING, NA_NUMBER, Placed, RowError};
use super::sums::SumBatch;
use super::{Ty, TypeLookup};
use crate::access::{Access, is_na_real};
use crate::ir::{ColumnDef, FieldType, Logic, TableDef};
use crate::metadata::ColumnKind;
use crate::name::QualifiedName;
use crate::table::keys::{self, KeyMap, MISSING_KEY, NAN_KEY, double_key, integer_key};
use crate::tree::Tree;

/// The rows of a block: 4,096 doubles, 32 KiB, an operand that stays in the
/// cache.
const BLOCK: usize = 4096;

/// The kind of a computed column.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Kind {
    /// A logical.
    Logical,
    /// An integer: `n()`, `count()`, and a choice among integers.
    Integer,
    /// A double.
    Double,
    /// A string.
    Character,
    /// A date.
    Date,
    /// A date-time.
    DateTime,
    /// A civil date-time.
    Civil,
}

impl Kind {
    /// The type of a computed column of the kind: the default type of the
    /// kind as a column of a table ([`ColumnKind::default_type`]).
    pub fn column_type(self) -> FieldType {
        let kind = match self {
            Kind::Logical => ColumnKind::Logical,
            Kind::Integer => ColumnKind::Integer,
            Kind::Double => ColumnKind::Double,
            Kind::Character => ColumnKind::Character,
            Kind::Date => ColumnKind::Date,
            Kind::DateTime => ColumnKind::DateTime,
            Kind::Civil => ColumnKind::CivilDatetime,
        };
        kind.default_type().expect(
            "every kind but a factor has a default type, and no computed column is a factor",
        )
    }

    /// The kind with its article, for a message: "a civil date-time".
    pub fn noun(self) -> &'static str {
        match self {
            Kind::Logical => "a logical",
            Kind::Integer => "an integer",
            Kind::Double => "a double",
            Kind::Character => "a text",
            Kind::Date => "a date",
            Kind::DateTime => "a date-time",
            Kind::Civil => "a civil date-time",
        }
    }
}

/// The cells of a computed column; `None`, or `NA_NUMBER` for a double, is
/// missing.
#[derive(Debug, Clone, PartialEq)]
pub enum Data {
    /// Logicals.
    Logical(Vec<Option<bool>>),
    /// Integers.
    Integer(Vec<Option<i32>>),
    /// Doubles, `NA_NUMBER` where missing.
    Double(Vec<f64>),
    /// Strings.
    Character(Vec<Option<String>>),
    /// Days since 1970-01-01.
    Date(Vec<Option<i64>>),
    /// Microseconds since 1970-01-01T00:00:00Z.
    DateTime(Vec<Option<i64>>),
    /// Microseconds since the civil reading 1970-01-01T00:00:00.
    Civil(Vec<Option<i64>>),
}

/// A column that an expression computes.
#[derive(Debug, Clone, PartialEq)]
pub struct Computed {
    /// The column's kind.
    pub kind: Kind,
    /// The unit that the compiler infers.
    pub unit: Option<String>,
    /// The cells, or `None` where they are in the host's buffer
    /// ([`Output::doubles`]).
    pub data: Option<Data>,
    /// For a column of date-times, their zone, fixed before any row is
    /// evaluated (`rules::zones`): a name of the IANA database bundled in the
    /// crate, or `None` where it is unset; `None` for a column of another
    /// kind. spec: R8/raven#summaries
    pub zone: Option<Box<str>>,
    /// For a column of doubles in the host's buffer, the values other than
    /// numbers and missing cells that it holds, found in the loops that write
    /// each block; a cell that its state then makes missing may count, so the
    /// finding errs toward a check. `None` for another column.
    pub non_finite: Option<NonFinite>,
}

/// The values of a column of doubles other than finite numbers and missing
/// cells.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct NonFinite {
    /// An infinity.
    pub infinite: bool,
    /// A NaN other than R's missing value.
    pub nan: bool,
}

/// The argument of one parameter in a call of a typed function, for one
/// group of rows or for all rows.
#[derive(Debug, Clone, Copy)]
pub enum Argument<'c> {
    /// The cells of the table's column `name` in the rows `rows`, in order.
    Column {
        /// The column.
        name: &'c str,
        /// The rows, from 0.
        rows: &'c [u32],
    },
    /// The cells that an expression computes, in the rows `rows`.
    Cells {
        /// The cells of every row.
        data: &'c Data,
        /// The rows, from 0.
        rows: &'c [u32],
        /// For cells of date-times, their zone, fixed when the expression
        /// compiled (`rules::zones`): a name of the bundled database, or
        /// `None` where it is unset; `None` for cells of another kind.
        zone: Option<&'c str>,
    },
    /// A constant, as the expression writes it.
    Constant(&'c Logic),
    /// The parameter's default, which the expression omits.
    Default(&'c Tree),
    /// The parameter's default that the function decides, which the
    /// expression omits: the function receives the host's null.
    Decided,
}

/// The value of a call of a typed function: one value of its return type.
#[derive(Debug, Clone, PartialEq)]
pub enum CallValue {
    /// A missing value, of a return type of `option()`.
    Missing,
    /// A logical.
    Logical(bool),
    /// An integer or a double.
    Number(f64),
    /// A string.
    Text(String),
    /// Days since 1970-01-01.
    Date(i64),
    /// Microseconds since 1970-01-01T00:00:00Z.
    DateTime(i64),
    /// Microseconds since the civil reading 1970-01-01T00:00:00.
    Civil(i64),
}

impl CallValue {
    /// The value's kind with its article, for a message: "a number".
    pub fn noun(&self) -> &'static str {
        match self {
            CallValue::Missing => "a missing value",
            CallValue::Logical(_) => "a logical",
            CallValue::Number(_) => "a number",
            CallValue::Text(_) => "a text",
            CallValue::Date(_) => "a date",
            CallValue::DateTime(_) => "a date-time",
            CallValue::Civil(_) => "a civil date-time",
        }
    }
}

/// The arguments of one call of a typed function, each by its parameter's
/// name, in the order of the parameters.
pub type Call<'c> = Vec<(&'c str, Argument<'c>)>;

/// A call of a typed function that is an error.
#[derive(Debug, Clone, PartialEq)]
pub struct CallFailed {
    /// The call, by its place among the calls.
    pub at: usize,
    /// The call's message.
    pub message: String,
}

/// The host's calls of typed functions.
pub trait Functions {
    /// The values of `function` for each of `calls`, in order, one for each
    /// group; the first call that is an error stops the others.
    fn call(
        &self,
        function: &QualifiedName,
        calls: &[Call<'_>],
    ) -> Result<Vec<CallValue>, CallFailed>;

    /// Called before the calls of the expression at the place `at` of the
    /// expressions computed, so that a host can name the column of a call.
    fn expression(&self, _at: usize) {}
}

/// A host that calls no typed function.
pub struct NoFunctions;

impl Functions for NoFunctions {
    fn call(&self, function: &QualifiedName, _: &[Call<'_>]) -> Result<Vec<CallValue>, CallFailed> {
        Err(CallFailed {
            at: 0,
            message: format!("`{function}()` is called where the host calls no typed function"),
        })
    }
}

/// Why expressions compute no columns.
#[derive(Debug, Clone, PartialEq)]
pub enum NotComputed {
    /// Entry `at` of [`expand`] is refused: a selection of its `each()`, or
    /// the names of its columns; paths are into its expression.
    Entry {
        /// The entry's place.
        at: usize,
        /// Its errors.
        errors: Vec<RuleError>,
    },
    /// Expression `at` does not fit the columns; paths are into it.
    Rule {
        /// The expression's place.
        at: usize,
        /// Its errors.
        errors: Vec<RuleError>,
    },
    /// Expression `at` is an error in a row, or, for a summary, a group.
    Row {
        /// The expression's place.
        at: usize,
        /// The first row, or group, with an error.
        error: RowError,
        /// For a summary with keys, the first row of the group, from 0.
        first_row: Option<usize>,
    },
    /// A call of a typed function in expression `at` is an error.
    Call {
        /// The expression's place.
        at: usize,
        /// The function's qualified name.
        function: String,
        /// The group of the call, from 0, or 0 for all rows.
        group: usize,
        /// The first row of the group, when there are groups.
        first_row: Option<usize>,
        /// The call's message.
        message: String,
    },
    /// A key column does not group rows.
    Key(KeyError),
    /// The table does not read.
    Table(String),
}

/// Why a key column does not group rows.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum KeyError {
    /// A name that the keys hold twice; `at` is its second place, from 0.
    Repeated {
        /// The name.
        name: String,
        /// Its second place among the keys, from 0.
        at: usize,
    },
    /// A name that is no column of the table.
    Unknown {
        /// The name.
        name: String,
        /// The columns of the table.
        columns: Vec<String>,
    },
    /// A column whose cells do not read.
    Unread {
        /// The column.
        name: String,
        /// Why its cells do not read.
        why: String,
    },
}

impl KeyError {
    /// The error in words, as a plan states it.
    pub fn text(&self) -> String {
        match self {
            KeyError::Repeated { name, .. } => format!("`{name}` is a key once"),
            KeyError::Unknown { name, columns } => {
                let near = crate::name::nearest(name, columns.iter().map(String::as_str))
                    .map(|n| format!("; the nearest column is `{n}`"))
                    .unwrap_or_default();
                format!("`{name}` is not a column of the table{near}")
            }
            KeyError::Unread { why, .. } => why.clone(),
        }
    }
}

/// What [`compute`] gives: the groups of the rows, by the keys, and the
/// columns.
#[derive(Debug, Clone)]
pub struct Outcome {
    /// The groups, when keys are given.
    pub groups: Option<Groups>,
    /// The rows of the table.
    pub rows: usize,
    /// The computed columns, in the order of the expressions.
    pub columns: Vec<Computed>,
}

/// The rows whose numbers among the key columns are a negative zero, which
/// shares a group with `0`; `None` where no row is. Only a column of doubles
/// holds such a number, so the others are not read.
fn odd_keys<'a, A: Access<'a>>(eval: &Eval<'a, A>, keys: usize, rows: usize) -> Option<Vec<bool>> {
    let mut odd: Option<Vec<bool>> = None;
    for k in (0..keys).filter(|&k| eval.is_double(k)) {
        for lo in (0..rows).step_by(BLOCK) {
            let hi = (lo + BLOCK).min(rows);
            if let Block::Number(x, s) = eval.cells(k, lo, hi) {
                for (i, &v) in x.all().iter().enumerate() {
                    let missing =
                        s.as_ref().is_some_and(|s| s[i] != 0) || crate::access::is_na_real(v);
                    if !missing && v == 0.0 && v.is_sign_negative() {
                        odd.get_or_insert_with(|| vec![false; rows])[lo + i] = true;
                    }
                }
            }
        }
    }
    odd
}

/// The keys of the rows of the column `k`, which order as `r8sort()` orders
/// the column.
fn column_keys<'a, A: Access<'a>>(eval: &Eval<'a, A>, k: usize, rows: usize) -> Vec<u64> {
    if let Some(x) = eval.integers(k) {
        return x[..rows]
            .iter()
            .map(|&v| {
                if v == i32::MIN {
                    MISSING_KEY
                } else {
                    integer_key(i64::from(v))
                }
            })
            .collect();
    }
    if let Some(ranked) = text_ranks(eval, k, rows) {
        return ranked;
    }
    let mut out = Vec::with_capacity(rows);
    // Texts, by the text.
    let mut ranks_of_keys: KeyMap<usize, u32> = KeyMap::default();
    let mut texts: Vec<String> = Vec::new();
    let mut ranks_of_texts: HashMap<String, u32> = HashMap::new();
    let mut is_text = false;
    // Numbers, which become keys once their kind is known.
    let mut numbers: Vec<f64> = Vec::new();
    for lo in (0..rows).step_by(BLOCK) {
        crate::progress::tick_block();
        let hi = (lo + BLOCK).min(rows);
        let state = |s: &Option<Vec<u8>>, i: usize| s.as_ref().map_or(0, |s| s[i]);
        match eval.cells(k, lo, hi) {
            Block::Number(x, s) => numbers.extend(
                x.all().iter().enumerate().map(
                    |(i, &v)| {
                        if state(&s, i) != 0 { NA_NUMBER } else { v }
                    },
                ),
            ),
            Block::Bool(x) => out.extend(
                x.iter()
                    .map(|&v| keys::logical_key((v < 2).then_some(v == 1))),
            ),
            Block::Time(x, s, _) => out.extend(x.iter().enumerate().map(|(i, &t)| {
                if state(&s, i) != 0 || t == i64::MIN {
                    MISSING_KEY
                } else {
                    integer_key(t)
                }
            })),
            Block::Label(codes, levels) => {
                out.extend(codes.iter().map(|&c| keys::level_key(c, levels.len())))
            }
            Block::Text(x, s) => {
                is_text = true;
                let mut host = vec![0usize; hi - lo];
                let by_host = eval.text_keys(k, lo, &mut host);
                for (i, t) in x.iter().enumerate() {
                    if state(&s, i) != 0 {
                        out.push(MISSING_KEY);
                        continue;
                    }
                    let rank = if by_host {
                        *ranks_of_keys.entry(host[i]).or_insert_with(|| {
                            *ranks_of_texts.entry(t.to_string()).or_insert_with(|| {
                                texts.push(t.to_string());
                                (texts.len() - 1) as u32
                            })
                        })
                    } else {
                        *ranks_of_texts.entry(t.to_string()).or_insert_with(|| {
                            texts.push(t.to_string());
                            (texts.len() - 1) as u32
                        })
                    };
                    out.push(u64::from(rank));
                }
            }
            Block::One(_) | Block::Nothing(_) => {
                out.extend(std::iter::repeat_n(MISSING_KEY, hi - lo))
            }
        }
    }
    if !numbers.is_empty() {
        // Whole numbers as integers, whose keys are dense; others as doubles;
        // `NaN` and a missing cell by their own keys.
        let whole = numbers
            .iter()
            .all(|v| v.is_nan() || (v.fract() == 0.0 && v.abs() < 9.0e15));
        out = numbers
            .iter()
            .map(|&v| match v {
                v if v.is_nan() => double_key(v),
                v if whole => integer_key(v as i64),
                v => double_key(v),
            })
            .collect();
    }
    if is_text {
        let (rank, _) = keys::text_ranks(&texts);
        for k in out.iter_mut().filter(|k| **k != MISSING_KEY) {
            *k = u64::from(rank[*k as usize]);
        }
    }
    out
}

/// The groups of one key column of integers, `i32::MIN` missing, numbered in
/// the order of the integers, the missing last; `None` where their range is
/// too wide for a direct index.
fn integer_groups(x: &[i32], threads: usize) -> Option<Groups> {
    let rows = x.len();
    let threads = super::parallel::threads_for(rows, threads);
    // The least and the greatest integer; a missing key, the least `i32`,
    // counts as the greatest for the least, which keeps the loop free of
    // branches.
    let bounds = super::parallel::over_rows(rows, threads, |lo, hi, _| {
        x[lo..hi].iter().fold((i32::MAX, i32::MIN), |(lo, hi), &v| {
            let least = if v == i32::MIN { i32::MAX } else { v };
            (lo.min(least), hi.max(v))
        })
    });
    let (lo, hi) = bounds
        .into_iter()
        .fold((i32::MAX, i32::MIN), |(a, b), (c, d)| (a.min(c), b.max(d)));
    // The range in 64 bits, so that a target of 32 bits takes the hash where
    // it does not fit.
    let width = if lo > hi {
        1
    } else {
        usize::try_from(i64::from(hi) - i64::from(lo) + 2).ok()?
    };
    if width > DIRECT.max(2 * rows) {
        return None;
    }
    let place = |v: i32| {
        if v == i32::MIN {
            width - 1
        } else {
            (i64::from(v) - i64::from(lo)) as usize
        }
    };
    // A count of each place for each range of rows, on threads where each
    // range holds `ROWS_PER_PLACE` rows for each place at least.
    let threads = threads
        .min(rows / width.saturating_mul(ROWS_PER_PLACE))
        .max(1);
    if threads == 1 {
        return Some(places_numbered(x, width, place));
    }
    let ranges = |f: &RangeWork<'_>| {
        super::parallel::over_rows(rows, threads, |lo, hi, _| f(&x[lo..hi], lo))
    };
    let mut at = vec![0u32; width];
    for part in ranges(&|xs, _| {
        let mut n = vec![0u32; width];
        xs.iter().for_each(|&v| n[place(v)] += 1);
        (n, Vec::new())
    }) {
        at.iter_mut().zip(&part.0).for_each(|(a, &n)| *a += n);
    }
    // Each place in use takes its rank, which orders as the integers.
    let mut sizes = Vec::new();
    for a in at.iter_mut() {
        if *a > 0 {
            sizes.push(*a);
            *a = (sizes.len() - 1) as u32;
        } else {
            *a = u32::MAX;
        }
    }
    let count = sizes.len();
    // Each range numbers its rows and finds the first row of each group in
    // it; the first range that holds a group holds its first row.
    let parts = ranges(&|xs, lo| {
        let mut first = vec![u32::MAX; count];
        let mut ids = Vec::with_capacity(xs.len());
        for (r, &v) in xs.iter().enumerate() {
            let g = at[place(v)];
            ids.push(g);
            if first[g as usize] == u32::MAX {
                first[g as usize] = (lo + r) as u32;
            }
        }
        (ids, first)
    });
    let mut ids = Vec::with_capacity(rows);
    let mut first = vec![u32::MAX; count];
    for (part, firsts) in &parts {
        ids.extend_from_slice(part);
        for (f, &p) in first.iter_mut().zip(firsts) {
            if *f == u32::MAX {
                *f = p;
            }
        }
    }
    Some(Groups::from_parts(ids, sizes, first))
}

/// The groups of the keys `x` on one thread, `width` places of a direct
/// index, `place` the place of a key: one pass gives the place of each row,
/// the count of each place, and the first row of each, and each place in use
/// takes its rank, which orders as the integers. Where the places in use are
/// the first ones, as for keys that fill their range without a missing key,
/// each rank is its place, and the rows keep their places; otherwise a second
/// pass gives each row its rank.
fn places_numbered(x: &[i32], width: usize, place: impl Fn(i32) -> usize) -> Groups {
    let mut ids = vec![0u32; x.len()];
    let mut at = vec![0u32; width];
    let mut first_at = vec![u32::MAX; width];
    for (r, (&v, id)) in x.iter().zip(ids.iter_mut()).enumerate() {
        let p = place(v);
        *id = p as u32;
        at[p] += 1;
        if first_at[p] == u32::MAX {
            first_at[p] = r as u32;
        }
    }
    let mut sizes = Vec::new();
    let mut first = Vec::new();
    for (a, &f) in at.iter_mut().zip(&first_at) {
        if *a > 0 {
            sizes.push(*a);
            first.push(f);
            *a = (sizes.len() - 1) as u32;
        } else {
            *a = u32::MAX;
        }
    }
    let count = sizes.len();
    if !at[..count]
        .iter()
        .enumerate()
        .all(|(p, &a)| a as usize == p)
    {
        for id in &mut ids {
            *id = at[*id as usize];
        }
    }
    Groups::from_parts(ids, sizes, first)
}

/// The work of [`integer_groups`] on one range of keys, which starts at a row:
/// two vectors of its own.
type RangeWork<'a> = dyn Fn(&[i32], usize) -> (Vec<u32>, Vec<u32>) + Sync + 'a;

/// The rows of a range for each place of a direct index of integer keys, below
/// which the count of each place for each range of rows costs more than the
/// range saves: the ranges of the keys are at most the rows over this count
/// for each place.
const ROWS_PER_PLACE: usize = 4;

/// The places of a direct index of groups: above them, a hash.
const DIRECT: usize = 1 << 22;

/// The keys of the strings of the column `k`, the ranks of their texts by
/// code point, where the host has keys of its strings: each text is read
/// once.
fn text_ranks<'a, A: Access<'a>>(eval: &Eval<'a, A>, k: usize, rows: usize) -> Option<Vec<u64>> {
    let (ranks, _) = dense_text_ranks(eval, k, rows)?;
    Some(
        ranks
            .into_iter()
            .map(|r| {
                if r == u32::MAX {
                    MISSING_KEY
                } else {
                    u64::from(r)
                }
            })
            .collect(),
    )
}

/// [`text_ranks`] as ranks of 32 bits, `u32::MAX` for a missing cell, with the
/// number of distinct texts: the ranks are `0..` that number.
fn dense_text_ranks<'a, A: Access<'a>>(
    eval: &Eval<'a, A>,
    k: usize,
    rows: usize,
) -> Option<(Vec<u32>, usize)> {
    if rows == 0 || !eval.text_keys(k, 0, &mut [0usize]) {
        return None;
    }
    let mut out: Vec<u32> = Vec::with_capacity(rows);
    let mut of_key: KeyMap<usize, u32> = KeyMap::default();
    let mut texts: Vec<String> = Vec::new();
    let mut host = vec![0usize; BLOCK];
    // The key of the cell before and its place: runs of one text skip the map.
    let (mut last, mut last_at) = (usize::MAX, 0u32);
    for lo in (0..rows).step_by(BLOCK) {
        crate::progress::tick_block();
        let hi = (lo + BLOCK).min(rows);
        let host = &mut host[..hi - lo];
        if !eval.text_keys(k, lo, host) {
            return None;
        }
        for (i, &h) in host.iter().enumerate() {
            if h == last {
                out.push(last_at);
                continue;
            }
            let at = match of_key.get(&h) {
                Some(&at) => at,
                None => {
                    let at = match eval.text_at(k, lo + i) {
                        Some(t) => {
                            texts.push(t);
                            (texts.len() - 1) as u32
                        }
                        None => u32::MAX,
                    };
                    of_key.insert(h, at);
                    at
                }
            };
            (last, last_at) = (h, at);
            out.push(at);
        }
    }
    // One text may have two keys, in two encodings: equal texts take one
    // rank.
    let (rank, distinct) = keys::text_ranks(&texts);
    for x in out.iter_mut().filter(|x| **x != u32::MAX) {
        *x = rank[*x as usize];
    }
    Some((out, distinct))
}

/// [`dense_text_ranks`] of the key column 0 over `threads` threads: the host's
/// keys are read on the calling thread, each range of rows numbers its keys on
/// a thread of its own, and the texts of the distinct keys are read and ranked
/// on the calling thread.
fn parallel_text_ranks<'a, A: Access<'a>>(
    eval: &Eval<'a, A>,
    rows: usize,
    threads: usize,
) -> Option<(Vec<u32>, usize)> {
    let mut keys = vec![0usize; rows];
    for lo in (0..rows).step_by(BLOCK) {
        crate::progress::tick_block();
        let hi = (lo + BLOCK).min(rows);
        if !eval.text_keys(0, lo, &mut keys[lo..hi]) {
            return None;
        }
    }
    // Each range: the local number of each row's key, and the distinct keys
    // with the first row of each.
    let parts = super::parallel::over_rows(rows, threads, |lo, hi, _| {
        let mut of_key: KeyMap<usize, u32> = KeyMap::default();
        let mut firsts: Vec<u32> = Vec::new();
        let mut local: Vec<u32> = Vec::with_capacity(hi - lo);
        let (mut last, mut last_at) = (usize::MAX, 0u32);
        for (r, &h) in keys[lo..hi].iter().enumerate() {
            if h != last {
                last_at = *of_key.entry(h).or_insert_with(|| {
                    firsts.push((lo + r) as u32);
                    (firsts.len() - 1) as u32
                });
                last = h;
            }
            local.push(last_at);
        }
        (local, firsts)
    });
    // The texts of the distinct keys, each key once.
    let mut of_key: KeyMap<usize, u32> = KeyMap::default();
    let mut texts: Vec<String> = Vec::new();
    let globals: Vec<Vec<u32>> = parts
        .iter()
        .map(|(_, firsts)| {
            firsts
                .iter()
                .map(|&r| {
                    *of_key.entry(keys[r as usize]).or_insert_with(|| {
                        match eval.text_at(0, r as usize) {
                            Some(t) => {
                                texts.push(t);
                                (texts.len() - 1) as u32
                            }
                            None => u32::MAX,
                        }
                    })
                })
                .collect()
        })
        .collect();
    // One text may have two keys, in two encodings: equal texts take one
    // rank.
    let (rank, distinct) = keys::text_ranks(&texts);
    let mut out: Vec<u32> = Vec::with_capacity(rows);
    for ((local, _), global) in parts.iter().zip(&globals) {
        let ranked: Vec<u32> = global
            .iter()
            .map(|&g| {
                if g == u32::MAX {
                    u32::MAX
                } else {
                    rank[g as usize]
                }
            })
            .collect();
        out.extend(local.iter().map(|&l| ranked[l as usize]));
    }
    Some((out, distinct))
}

/// The groups of one key column of texts whose host gives a key of each cell,
/// numbered in the order of the texts by code point, the missing last.
fn text_groups<'a, A: Access<'a>>(
    eval: &Eval<'a, A>,
    rows: usize,
    threads: usize,
) -> Option<Groups> {
    let (mut ids, distinct) = if super::parallel::threads_for(rows, threads) > 1 {
        parallel_text_ranks(eval, rows, threads)?
    } else {
        dense_text_ranks(eval, 0, rows)?
    };
    let mut missing = false;
    for x in ids.iter_mut().filter(|x| **x == u32::MAX) {
        *x = distinct as u32;
        missing = true;
    }
    Some(Groups::new(ids, distinct + usize::from(missing)))
}

/// The groups of the rows by the keys of their columns, numbered in the
/// order of the keys. Each key refines the groups of the keys before it: by a
/// direct index where the groups so far times the range of the key are few,
/// and by a hash otherwise.
fn group_ids(keys: &[Vec<u64>], rows: usize) -> Groups {
    let mut ids = vec![0u32; rows];
    let mut count = usize::from(rows > 0);
    // Groups numbered by direct places are in the order of their keys.
    let mut sorted = true;
    for key in keys {
        let (lo, hi) = key
            .iter()
            .filter(|&&k| k < NAN_KEY)
            .fold((u64::MAX, 0u64), |(lo, hi), &k| (lo.min(k), hi.max(k)));
        // The places of the key's values, then one for `NaN` and one for a
        // missing cell; the range in 64 bits, so that a target of 32 bits takes
        // the hash where it does not fit.
        let width = if lo > hi {
            Some(2)
        } else {
            usize::try_from(hi - lo).ok().and_then(|w| w.checked_add(3))
        };
        let direct = width.filter(|&w| {
            sorted
                && count
                    .checked_mul(w)
                    .is_some_and(|n| n <= DIRECT.max(2 * rows))
        });
        if let Some(width) = direct {
            let place = |k: u64| match k {
                MISSING_KEY => width - 1,
                NAN_KEY => width - 2,
                k => (k - lo) as usize,
            };
            // Each place in use, by the group so far and the key's value,
            // takes its rank among those in use, which orders as the keys.
            let mut at = vec![u32::MAX; count * width];
            for (r, &k) in key.iter().enumerate() {
                at[ids[r] as usize * width + place(k)] = 0;
            }
            let mut next = 0u32;
            for a in at.iter_mut().filter(|a| **a == 0) {
                *a = next;
                next += 1;
            }
            for (r, &k) in key.iter().enumerate() {
                ids[r] = at[ids[r] as usize * width + place(k)];
            }
            count = next as usize;
        } else {
            sorted = false;
            let mut at: KeyMap<(u32, u64), u32> = KeyMap::default();
            for (r, &k) in key.iter().enumerate() {
                let next = at.len() as u32;
                ids[r] = *at.entry((ids[r], k)).or_insert(next);
            }
            count = at.len();
        }
    }
    if sorted {
        return Groups::new(ids, count);
    }
    // The groups in the order of their keys.
    let mut first = vec![u32::MAX; count];
    for (r, &g) in ids.iter().enumerate() {
        if first[g as usize] == u32::MAX {
            first[g as usize] = r as u32;
        }
    }
    let mut order: Vec<u32> = (0..count as u32).collect();
    order.sort_unstable_by(|&a, &b| {
        let (ra, rb) = (first[a as usize] as usize, first[b as usize] as usize);
        keys.iter()
            .map(|k| k[ra].cmp(&k[rb]))
            .find(|o| o.is_ne())
            .unwrap_or(std::cmp::Ordering::Equal)
    });
    let mut place = vec![0u32; count];
    for (p, &g) in order.iter().enumerate() {
        place[g as usize] = p as u32;
    }
    for g in ids.iter_mut() {
        *g = place[*g as usize];
    }
    Groups::new(ids, count)
}

/// Whether an expression gives an integer whatever its values: a cell of an
/// integer column, `n()`, `count()`, `n_unique()`, `na_count()`, and a
/// choice among integers.
pub(super) fn integer(e: &Expr, cells: &[Cell]) -> bool {
    match e {
        Expr::Cell(k) => matches!(
            super::eval::unwrap_option(&cells[*k].ty),
            FieldType::Integer(_)
        ),
        Expr::Aggregate {
            op: Op::N | Op::Count | Op::NUnique | Op::NaCount,
            ..
        } => true,
        Expr::Aggregate {
            op: Op::Min | Op::Max | Op::First | Op::Last,
            operands,
            ..
        }
        | Expr::Op(Op::Min | Op::Max, operands) => operands.iter().all(|x| integer(x, cells)),
        Expr::Call { kind, .. } => *kind == Kind::Integer,
        Expr::If(parts) => parts.iter().enumerate().all(|(i, p)| {
            (i % 2 == 0 && i + 1 < parts.len())
                || matches!(p, Expr::Lit(Scalar::Null))
                || integer(p, cells)
        }),
        _ => false,
    }
}

/// The kind of a computed column of type `ty`.
pub(super) fn kind_of(ty: &Ty, int: bool) -> Kind {
    match ty {
        Ty::Bool | Ty::Any => Kind::Logical,
        Ty::Number { .. } if int => Kind::Integer,
        Ty::Number { .. } => Kind::Double,
        Ty::Date => Kind::Date,
        Ty::Posixct => Kind::DateTime,
        Ty::Civil => Kind::Civil,
        _ => Kind::Character,
    }
}

/// Empty cells of a kind.
pub(super) fn empty(kind: Kind, n: usize) -> Data {
    match kind {
        Kind::Logical => Data::Logical(Vec::with_capacity(n)),
        Kind::Integer => Data::Integer(Vec::with_capacity(n)),
        Kind::Double => Data::Double(Vec::with_capacity(n)),
        Kind::Character => Data::Character(Vec::with_capacity(n)),
        Kind::Date => Data::Date(Vec::with_capacity(n)),
        Kind::DateTime => Data::DateTime(Vec::with_capacity(n)),
        Kind::Civil => Data::Civil(Vec::with_capacity(n)),
    }
}

/// The state of cell `i` of a block: 0 with a value, `MISSING`, or an error.
pub(super) fn cell_state(b: &Block<'_, '_>, i: usize) -> u8 {
    match b {
        Block::Bool(x) => match x[i] {
            0 | 1 => 0,
            v => v - 1,
        },
        Block::Number(x, s) => match s.as_ref().map_or(0, |s| s[i]) {
            0 if x.all()[i].is_nan() => MISSING,
            s => s,
        },
        Block::Time(x, s, _) => match s.as_ref().map_or(0, |s| s[i]) {
            0 if x[i] == i64::MIN => MISSING,
            s => s,
        },
        Block::Text(_, s) => s.as_ref().map_or(0, |s| s[i]),
        Block::Label(..) => u8::from(b.text(i).is_err()) * MISSING,
        Block::One(Scalar::Null) => MISSING,
        Block::One(Scalar::Num(x)) if x.is_nan() => MISSING,
        Block::One(_) => 0,
        Block::Nothing(s) => *s,
    }
}

/// Records the error of state `s` at row `row`: the first error, at its row,
/// and the number of rows with one.
fn note_error(error: &mut Option<RowError>, row: usize, s: u8) {
    match error {
        Some(e) => e.count += 1,
        None => {
            *error = Some(RowError {
                row,
                count: 1,
                cause: super::rows::Undefined::of_state(s),
            })
        }
    }
}

/// Writes the cells of a block of `buf.len()` rows from `lo` into `buf`,
/// `NA_NUMBER` where a cell is missing, and a `NaN` other than R's missing
/// double as a number; the first error, at its row, and the number of rows
/// with one, go to `error`. spec: R8/raven#summaries
pub(super) fn write_doubles(
    buf: &mut [f64],
    b: &Block<'_, '_>,
    lo: usize,
    error: &mut Option<RowError>,
) -> NonFinite {
    // Numbers of a block without states: R's missing double is missing, and
    // an infinity and another `NaN` are found in the loop that writes.
    if let Block::Number(x, None) = b {
        let n = buf.len();
        let mut infinite = 0u64;
        let mut nan = 0u64;
        for (o, &v) in buf.iter_mut().zip(&x.all()[..n]) {
            let na = is_na_real(v);
            *o = if na { NA_NUMBER } else { v };
            infinite |= u64::from(v.is_infinite());
            nan |= u64::from(v.is_nan() & !na);
        }
        return NonFinite {
            infinite: infinite != 0,
            nan: nan != 0,
        };
    }
    let mut seen = NonFinite::default();
    for (i, o) in buf.iter_mut().enumerate() {
        let (w, s) = double_of(b, i);
        if s > MISSING {
            note_error(error, lo + i, s);
        }
        *o = w;
        seen.infinite |= w.is_infinite();
        seen.nan |= w.is_nan() && !is_na_real(w);
    }
    seen
}

/// The double of cell `i` of a block, with its state: a number where the
/// block marks no state, R's missing double being missing and another `NaN` a
/// number; `NA_NUMBER` where the state marks the cell missing or in error.
fn double_of(b: &Block<'_, '_>, i: usize) -> (f64, u8) {
    let number_of = |v: f64| {
        if is_na_real(v) {
            (NA_NUMBER, MISSING)
        } else {
            (v, 0)
        }
    };
    match b {
        Block::Number(x, s) => match s.as_ref().map_or(0, |s| s[i]) {
            0 => number_of(x.all()[i]),
            s => (NA_NUMBER, s),
        },
        Block::One(Scalar::Num(v)) => number_of(*v),
        _ => match cell_state(b, i) {
            0 => (number(b, i), 0),
            s => (NA_NUMBER, s),
        },
    }
}

/// Evaluates `e` into `buf`, the cells of the rows from `lo`, a block at a
/// time: whether a cell is an infinity or a `NaN` other than R's missing
/// value, and the first error, at its row, with the number of rows with one.
/// `kernel`, the kernel of `e`, writes each block without a zero divisor,
/// and the evaluation by blocks writes the others ([`super::kernel`]). A range of another thread than the caller's stops at
/// a block where `cancel` is set.
fn doubles_in<'a, A: Access<'a>>(
    eval: &Eval<'a, A>,
    e: &Expr,
    kernel: Option<&Kernel<'a>>,
    lo: usize,
    buf: &mut [f64],
    cancel: Option<&std::sync::atomic::AtomicBool>,
) -> Result<(NonFinite, Option<RowError>), String> {
    let mut seen = NonFinite::default();
    let mut error = None;
    let end = lo + buf.len();
    let mut scratch = kernel.map(|k| k.scratch(BLOCK.min(buf.len())));
    for at in (lo..end).step_by(BLOCK) {
        if cancel.is_some_and(|c| c.load(std::sync::atomic::Ordering::Relaxed)) {
            break;
        }
        crate::progress::tick_block();
        let hi = (at + BLOCK).min(end);
        let cells = &mut buf[at - lo..hi - lo];
        if let (Some(k), Some(s)) = (kernel, scratch.as_mut())
            && let Some(found) = k.write(at, cells, s)
        {
            seen.infinite |= found.infinite;
            seen.nan |= found.nan;
            continue;
        }
        match eval.numbers_into(e, at, hi, cells)? {
            Placed::Written(states, found) => {
                finish_doubles(cells, states.as_deref(), at, &mut error);
                seen.infinite |= found.infinite;
                seen.nan |= found.nan;
            }
            Placed::Block(b) => {
                let found = write_doubles(cells, &b, at, &mut error);
                seen.infinite |= found.infinite;
                seen.nan |= found.nan;
            }
        }
    }
    Ok((seen, error))
}

/// [`doubles_in`] of the rows `0..n` by ranges on at most `threads` threads
/// ([`super::parallel::over_rows`]), the calling thread with the first range
/// and the host's hook; the first error of the rows, and the number of rows
/// with one, as one thread finds them.
fn doubles_on_threads<'a, A: Access<'a>>(
    shared: &super::rows::Shared<'_, 'a, A>,
    e: &Expr,
    kernel: Option<&Kernel<'a>>,
    n: usize,
    threads: usize,
    buf: &mut [f64],
) -> Result<(NonFinite, Option<RowError>), String> {
    debug_assert_eq!(buf.len(), n);
    let parts = super::parallel::over_parts(buf, threads, |lo, cells, cancel| {
        doubles_in(shared.eval(), e, kernel, lo, cells, Some(cancel))
    });
    let mut seen = NonFinite::default();
    let mut error: Option<RowError> = None;
    for part in parts {
        let (s, found) = part?;
        seen.infinite |= s.infinite;
        seen.nan |= s.nan;
        match (&mut error, found) {
            (Some(first), Some(later)) => first.count += later.count,
            (None, found) => error = found,
            (Some(_), None) => {}
        }
    }
    Ok((seen, error))
}

/// Sets the cells of `buf`, rows from `lo`, to `NA_NUMBER` where their state
/// is not 0; the first error, at its row, and the number of rows with one, go
/// to `error`.
fn finish_doubles(buf: &mut [f64], states: Option<&[u8]>, lo: usize, error: &mut Option<RowError>) {
    let Some(states) = states else {
        return;
    };
    for (i, (o, &s)) in buf.iter_mut().zip(states).enumerate() {
        if s > MISSING {
            note_error(error, lo + i, s);
        }
        if s != 0 {
            *o = NA_NUMBER;
        }
    }
}

/// Appends the cells of a block of `n` rows from `lo` to `out`; the first
/// error, at its row, and the number of rows with one, go to `error`.
pub(super) fn append(
    out: &mut Data,
    b: &Block<'_, '_>,
    lo: usize,
    n: usize,
    error: &mut Option<RowError>,
) {
    if let Data::Double(v) = out {
        let at = v.len();
        v.resize(at + n, 0.0);
        let _ = write_doubles(&mut v[at..], b, lo, error);
        return;
    }
    for i in 0..n {
        let s = cell_state(b, i);
        if s > MISSING {
            note_error(error, lo + i, s);
        }
        let present = s == 0;
        match out {
            Data::Logical(v) => v.push(present.then(|| match b {
                Block::Bool(x) => x[i] == 1,
                Block::One(Scalar::Bool(t)) => *t,
                _ => false,
            })),
            Data::Integer(v) => v.push(present.then(|| number(b, i) as i32)),
            Data::Double(_) => unreachable!("written above"),
            Data::Character(v) => v.push(if present {
                b.text(i).ok().map(str::to_string).or_else(|| match b {
                    Block::One(Scalar::Num(x)) => Some(crate::emit::number_text(*x)),
                    _ => None,
                })
            } else {
                None
            }),
            Data::Date(v) | Data::DateTime(v) | Data::Civil(v) => {
                v.push(if present { b.time(i).ok() } else { None })
            }
        }
    }
}

/// The number of cell `i` of a block of numbers.
pub(super) fn number(b: &Block<'_, '_>, i: usize) -> f64 {
    match b {
        Block::Number(x, _) => x.all()[i],
        Block::One(Scalar::Num(x)) => *x,
        _ => NA_NUMBER,
    }
}

/// The columns that `entries` compute over a valid value of the table `def`,
/// keyed by `by`: each `each()` resolved against the table's columns and their
/// base types, each expression expanded into one for each column of its
/// selection, and each column named by `naming` ([`super::each`]). The table's
/// columns are read, without their cells, only where an entry holds `each()`.
/// The host passes the expressions of the expansion to [`compute`],
/// [`compute_into`], [`plan`], or [`kinds`], each with the stated type of
/// its entry. spec: R8/raven#selections
pub fn expand<'a, A: Access<'a>>(
    table: A,
    def: &TableDef,
    by: &[&str],
    entries: &[Entry<'_>],
    naming: Naming,
) -> Result<Expansion, NotComputed> {
    let columns = if entries.iter().any(|e| holds_each(e.expr)) {
        selectable(table, def)?
    } else {
        Vec::new()
    };
    super::each::expand(entries, &columns, by, naming)
        .map_err(|(at, errors)| NotComputed::Entry { at, errors })
}

/// The columns that the `each()` call `each` selects in a valid value of the
/// table `def`, in selection order, and each column that it considers, for
/// `r8select()` and `r8drop()` ([`super::each::select`]); a refused selection
/// is `NotComputed::Entry` at 0. A selection outside a grouped call leaves no
/// key out. spec: R8/raven#selections
pub fn selection<'a, A: Access<'a>>(
    table: A,
    def: &TableDef,
    each: &Logic,
) -> Result<(Vec<String>, Vec<Considered>), NotComputed> {
    let columns = selectable(table, def)?;
    super::each::select(each, &columns, &[]).map_err(|errors| NotComputed::Entry { at: 0, errors })
}

/// The columns of a valid value of the table `def`, each with its base type,
/// as `each()` selects among them; their cells are not read.
fn selectable<'a, A: Access<'a>>(table: A, def: &TableDef) -> Result<Vec<Column>, NotComputed> {
    Ok(column_types(table, def)?
        .into_iter()
        .map(|(name, ty)| Column {
            base_type: ty
                .as_ref()
                .and_then(ColumnKind::of)
                .map(ColumnKind::base_type),
            name,
        })
        .collect())
}

/// The columns of a valid value of the table `def`, in order, each with its
/// type: a declared column's type, and an extra column's type from the value's
/// metadata or its host form; `None` for a column that an expression does not
/// read. Their cells are not read.
pub fn column_types<'a, A: Access<'a>>(
    table: A,
    def: &TableDef,
) -> Result<Vec<(String, Option<FieldType>)>, NotComputed> {
    let t = table
        .table(&def.columns, def.open)
        .map_err(|f| NotComputed::Table(f.message))?;
    let meta = table
        .table_metadata(&def.columns, &t)
        .map_err(|f| NotComputed::Table(f.message))?;
    let held = Held::new(&def.columns, table, &t, &meta);
    let mut columns = Vec::with_capacity(t.columns.len());
    for (i, (name, _)) in t.columns.iter().enumerate() {
        let ty = match held.column_at(i) {
            Ok((cell, _)) => Some(cell.ty),
            Err(why) => return Err(NotComputed::Table(why)),
        };
        columns.push((name.to_string(), ty));
    }
    Ok(columns)
}

/// Reads the table, checks the keys, and numbers the groups of the rows, then
/// gives the columns that expressions read, the rows, and the groups to
/// `then`: the groups by the keys of [`Grouping::By`], the groups of
/// [`Grouping::Given`], or no row and no group for [`Grouping::NoRows`].
fn with_row_scope<'a, A: Access<'a>, R>(
    table: A,
    def: &TableDef,
    grouping: Grouping<'_>,
    threads: usize,
    then: impl FnOnce(
        &Held<'_, 'a, A, ColumnDef>,
        usize,
        Option<Arc<Groups>>,
        Instant,
    ) -> Result<R, NotComputed>,
) -> Result<R, NotComputed> {
    let begun = Instant::now();
    let t = table
        .table(&def.columns, def.open)
        .map_err(|f| NotComputed::Table(f.message))?;
    let rows = t.rows as usize;
    if u32::try_from(rows).is_err() {
        return Err(NotComputed::Table(format!(
            "rows are grouped in a table of at most 4,294,967,295; this one has {rows}"
        )));
    }
    let meta = table
        .table_metadata(&def.columns, &t)
        .map_err(|f| NotComputed::Table(f.message))?;
    let held = Held::new(&def.columns, table, &t, &meta);
    let by = match grouping {
        Grouping::By(by) => by,
        Grouping::Given(groups) => return then(&held, rows, Some(groups), begun),
        Grouping::NoRows => return then(&held, 0, None, begun),
    };
    let scope: &dyn RowScope = &held;
    // The keys.
    let mut cells = Vec::with_capacity(by.len());
    for (i, name) in by.iter().enumerate() {
        if by[..i].contains(name) {
            return Err(NotComputed::Key(KeyError::Repeated {
                name: name.to_string(),
                at: i,
            }));
        }
        match scope.column(name) {
            Some(Ok((c, _))) => cells.push(c),
            Some(Err(why)) => {
                return Err(NotComputed::Key(KeyError::Unread {
                    name: name.to_string(),
                    why,
                }));
            }
            None => {
                return Err(NotComputed::Key(KeyError::Unknown {
                    name: name.to_string(),
                    columns: scope.names(),
                }));
            }
        }
    }
    let groups = if by.is_empty() {
        None
    } else {
        let keys_of = Rows {
            invariant: Expr::Lit(Scalar::Null),
            when: None,
            cells,
            aggregates: 0,
        };
        let eval =
            Eval::new(&keys_of, &|n| held.cells(n), rows, None, 1).map_err(NotComputed::Table)?;
        let one = (by.len() == 1)
            .then(|| eval.integers(0))
            .flatten()
            .and_then(|x| integer_groups(&x[..rows], threads))
            .or_else(|| {
                (by.len() == 1)
                    .then(|| text_groups(&eval, rows, threads))
                    .flatten()
            });
        let groups = match one {
            Some(g) => g,
            None => {
                let keys: Vec<Vec<u64>> =
                    (0..by.len()).map(|k| column_keys(&eval, k, rows)).collect();
                group_ids(&keys, rows)
            }
        };
        Some(Arc::new(match odd_keys(&eval, by.len(), rows) {
            Some(odd) => groups.showing(&odd),
            None => groups,
        }))
    };
    then(&held, rows, groups, begun)
}

/// Every expression of a call compiled, before any is evaluated, and what
/// each computes; `types` holds the column type that the call states for
/// each expression, by position.
fn compile_exprs(
    exprs: &[&Logic],
    types: &[Option<FieldType>],
    scope: &dyn RowScope,
    lookup: &dyn TypeLookup,
    summary: bool,
) -> Result<Vec<(Calc, ExprWork)>, NotComputed> {
    let mut out = Vec::with_capacity(exprs.len());
    for (at, e) in exprs.iter().enumerate() {
        let stated = types.get(at).and_then(Option::as_ref);
        let calc: Calc = compile_calc(e, scope, lookup, summary, stated)
            .map_err(|errors| NotComputed::Rule { at, errors })?;
        let mut w = ExprWork::default();
        work(&calc.rows.invariant, &mut w);
        w.rows = !summary;
        out.push((calc, w));
    }
    Ok(out)
}

/// A host's buffers for computed columns of doubles, which the core fills in
/// place of columns of its own, so that a column is written once, where the
/// host keeps it.
pub trait Output {
    /// A buffer of `n` doubles for the column of the expression at `at`, or
    /// `None` for a column that the core holds.
    fn doubles(&mut self, at: usize, n: usize) -> Option<&mut [f64]>;
}

/// A host that takes every column as the core holds it.
pub struct OwnColumns;

impl Output for OwnColumns {
    fn doubles(&mut self, _: usize, _: usize) -> Option<&mut [f64]> {
        None
    }
}

/// The columns that `exprs` compute over a valid value of the table `def`: of
/// every row, or, where `summary`, of each group of the rows by the columns
/// `by`, or of the table without them. In a column of every row, an
/// aggregate is over the row's group.
/// `types` holds the column type that the call states for each expression,
/// `calc(type = )` in R, by position, shorter than `exprs` or empty where none
/// states one; a stated type decides the zone of a column of date-times
/// (`rules::zones`).
#[allow(clippy::too_many_arguments)]
pub fn compute<'a, A: Access<'a>>(
    table: A,
    def: &TableDef,
    by: &[&str],
    exprs: &[&Logic],
    types: &[Option<FieldType>],
    lookup: &dyn TypeLookup,
    functions: &dyn Functions,
    summary: bool,
    threads: usize,
) -> Result<Outcome, NotComputed> {
    compute_into(
        table,
        def,
        by,
        exprs,
        types,
        lookup,
        functions,
        summary,
        threads,
        &mut OwnColumns,
        None,
    )
}

/// The plan of a run, filled as the run goes, for a collector: each stage's
/// status, the first time it started and the last time it ended, in seconds
/// from the call's start, and the seconds it was busy; a failed stage holds
/// its group, its first row, and its message, and the stages after it stay
/// `pending`.
pub struct Trace<'a> {
    /// The call, as its plan names it.
    pub call: crate::plan::TableCall<'a>,
    /// Whether a package registered a typed function's body in compiled code.
    pub in_rust: &'a dyn Fn(&QualifiedName) -> bool,
    /// The seconds from the call's start to the core's: the host's checks,
    /// which the host stamps on `check`.
    pub before: f64,
    /// The plan, once [`compute_into`] has returned.
    pub plan: Option<crate::plan::Plan>,
}

/// The stamps of a run's stages into its plan.
struct Timer {
    plan: crate::plan::Plan,
    index: crate::plan::StageIndex,
    entered: Instant,
    before: f64,
}

impl Timer {
    /// The seconds from the call's start to `t`.
    fn at(&self, t: Instant) -> f64 {
        self.before + t.saturating_duration_since(self.entered).as_secs_f64()
    }

    /// Records the work of stage `i` from `a` to `b` in its first start, its
    /// last end, and its busy seconds.
    fn time(&mut self, i: usize, a: Instant, b: Instant) {
        let (s, e) = (self.at(a), self.at(b));
        let n = &mut self.plan.nodes[i];
        n.t_start = Some(n.t_start.map_or(s, |t| t.min(s)));
        n.t_end = Some(n.t_end.map_or(e, |t| t.max(e)));
        n.meta.busy = Some(n.meta.busy.unwrap_or(0.0) + (e - s));
    }

    /// Records the work of stage `i` from `a` to `b`, and marks it completed.
    fn stamp(&mut self, i: usize, a: Instant, b: Instant) {
        self.time(i, a, b);
        self.plan.nodes[i].status = crate::plan::Status::Completed;
    }

    /// Marks stage `i` failed, or the call where `i` is `None`, with its
    /// message and, for a call of a typed function, its group and first row.
    fn fail(
        &mut self,
        i: Option<usize>,
        message: String,
        group: Option<usize>,
        row: Option<usize>,
    ) {
        self.plan.nodes[0].status = crate::plan::Status::Failed;
        let n = &mut self.plan.nodes[i.unwrap_or(0)];
        n.status = crate::plan::Status::Failed;
        n.meta.message = Some(message);
        n.meta.group = group.map(|g| g as u64 + 1);
        n.meta.row = row.map(|r| r as u64 + 1);
    }

    /// The first `call` stage of expression `at` that has not run, of the
    /// function `function` where it is given.
    fn pending_call(&self, at: usize, function: Option<&str>) -> Option<usize> {
        self.index.calls.get(at)?.iter().copied().find(|&i| {
            let n = &self.plan.nodes[i];
            n.status == crate::plan::Status::Pending
                && function.is_none_or(|f| n.meta.function.as_deref() == Some(f))
        })
    }
}

/// The columns of [`compute`], each column of doubles written into the
/// buffer that `out` gives for it, where it gives one; that column's `data` is
/// `None`. With `trace`, the run builds its plan by
/// [`table_plan`](crate::plan::table_plan) from its own compiled expressions,
/// before it evaluates any, stamps the times of its stages, and leaves the
/// plan in `trace`, whether the run completes or fails.
#[allow(clippy::too_many_arguments)]
pub fn compute_into<'a, A: Access<'a>>(
    table: A,
    def: &TableDef,
    by: &[&str],
    exprs: &[&Logic],
    types: &[Option<FieldType>],
    lookup: &dyn TypeLookup,
    functions: &dyn Functions,
    summary: bool,
    threads: usize,
    out: &mut dyn Output,
    trace: Option<&mut Trace<'_>>,
) -> Result<Outcome, NotComputed> {
    compute_grouped_into(
        table,
        def,
        Grouping::By(by),
        exprs,
        types,
        lookup,
        functions,
        summary,
        threads,
        out,
        trace,
    )
}

/// The grouping of the rows of a computation.
#[derive(Debug, Clone)]
pub enum Grouping<'g> {
    /// The groups of the rows by the values of these key columns, numbered in
    /// the order of `r8sort()`'s keys; none for no keys.
    By(&'g [&'g str]),
    /// These groups of the rows, each with a row: the cells of a pivot
    /// ([`mod@crate::table::reshape::pivot`]).
    Given(Arc<Groups>),
    /// No row: a summary gives each aggregate of no rows, as `r8summarize()`
    /// of a table of no rows gives it.
    NoRows,
}

/// [`compute_into`] over the groups of `grouping`.
#[allow(clippy::too_many_arguments)]
pub fn compute_grouped_into<'a, A: Access<'a>>(
    table: A,
    def: &TableDef,
    grouping: Grouping<'_>,
    exprs: &[&Logic],
    types: &[Option<FieldType>],
    lookup: &dyn TypeLookup,
    functions: &dyn Functions,
    summary: bool,
    threads: usize,
    out: &mut dyn Output,
    trace: Option<&mut Trace<'_>>,
) -> Result<Outcome, NotComputed> {
    let entered = Instant::now();
    let mut timer: Option<Timer> = None;
    let result = with_row_scope(
        table,
        def,
        grouping,
        threads,
        |held, rows, groups, begun| {
            let scope: &dyn RowScope = held;
            let grouped = Instant::now();
            let compiled_exprs = compile_exprs(exprs, types, scope, lookup, summary)?;
            let done_compiling = Instant::now();
            if let Some(t) = trace.as_deref() {
                let planned = Planned {
                    rows,
                    groups: groups.as_ref().map(|g| g.count),
                    exprs: compiled_exprs.iter().map(|(_, w)| w.clone()).collect(),
                    kernel_threads: super::parallel::kernel_threads(
                        rows,
                        groups.as_ref().map_or(1, |g| g.count),
                        threads.max(1),
                    ),
                };
                let (mut plan, index) =
                    crate::plan::table_plan_and_index(&t.call, &planned, lookup, t.in_rust);
                plan.nodes[0].status = crate::plan::Status::Running;
                let mut tm = Timer {
                    plan,
                    index,
                    entered,
                    before: t.before,
                };
                if let Some(g) = tm.index.group {
                    tm.stamp(g, begun, grouped);
                }
                tm.stamp(tm.index.compile, grouped, done_compiling);
                timer = Some(tm);
            }
            // The sums and means of one column of every expression, whose
            // kernel adds several columns in one pass over the rows.
            let batch = SumBatch::new(
                compiled_exprs.iter().map(|(calc, _)| &calc.rows),
                |c| Eval::array_of(c, held.cells(&c.name), rows),
                groups.clone(),
                rows,
                threads,
            );
            let mut columns = Vec::with_capacity(exprs.len());
            for (at, (calc, work)) in compiled_exprs.iter().enumerate() {
                let unit = match &calc.ty {
                    Ty::Number { unit, .. } => unit.clone(),
                    _ => None,
                };
                let kind = kind_of(&calc.ty, integer(&calc.rows.invariant, &calc.rows.cells));
                functions.expression(at);
                let stage_of = |slot: usize, tm: &Timer| -> Option<usize> {
                    if let Some(k) = work.call_slots.iter().position(|&s| s == slot) {
                        return tm.index.calls.get(at).and_then(|c| c.get(k)).copied();
                    }
                    work.aggregate_slots
                        .contains(&slot)
                        .then_some(tm.index.aggregate)
                        .flatten()
                };
                let evaluated = {
                    // A slot that fails keeps its stage's status for `fail()`.
                    let mut done = |slot: usize, started: Instant, ok: bool| {
                        if let Some(tm) = timer.as_mut()
                            && let Some(i) = stage_of(slot, tm)
                        {
                            if ok {
                                tm.stamp(i, started, Instant::now());
                            } else {
                                tm.time(i, started, Instant::now());
                            }
                        }
                    };
                    Eval::with_functions(
                        &calc.rows,
                        &|n| held.cells(n),
                        rows,
                        groups.clone(),
                        threads,
                        functions,
                        Some(&batch),
                        &mut done,
                    )
                };
                let eval = evaluated.map_err(|f| match f {
                    Failed::Table(m) => NotComputed::Table(m),
                    Failed::Row(error) => {
                        if let Some(tm) = timer.as_mut() {
                            let i = tm.pending_call(at, None);
                            tm.fail(i, error.cause.text().to_string(), None, Some(error.row));
                        }
                        let first_row = groups
                            .as_ref()
                            .filter(|_| summary)
                            .and_then(|g| g.first.get(error.row))
                            .map(|&r| r as usize);
                        NotComputed::Row {
                            at,
                            error,
                            first_row,
                        }
                    }
                    Failed::Call {
                        function,
                        group,
                        message,
                    } => {
                        let first_row = groups.as_ref().map(|g| g.first[group] as usize);
                        if let Some(tm) = timer.as_mut() {
                            let i = tm.pending_call(at, Some(&function));
                            tm.fail(i, message.clone(), Some(group), first_row);
                        }
                        NotComputed::Call {
                            at,
                            function,
                            group,
                            first_row,
                            message,
                        }
                    }
                })?;
                let n = if summary { eval.group_count() } else { rows };
                // A summary of a table of no rows, without keys, is one row.
                let n = if summary && groups.as_ref().is_some_and(|g| g.count == 0) {
                    0
                } else {
                    n
                };
                eval.set_over_groups(summary);
                let mut error: Option<RowError> = None;
                let buffer = if kind == Kind::Double {
                    out.doubles(at, n)
                } else {
                    None
                };
                let started = Instant::now();
                let mut non_finite = None;
                let data = match buffer {
                    Some(buf) => {
                        let e = &calc.rows.invariant;
                        // By ranges of rows on the call's threads, where the
                        // blocks read only numbers that the host holds as arrays.
                        let shared = (!summary && super::parallel::threads_for(n, threads) > 1)
                            .then(|| eval.as_shared(e))
                            .flatten();
                        let kernel = if summary {
                            None
                        } else {
                            Kernel::compile(&eval, e)
                        };
                        let kernel = kernel.as_ref();
                        let (seen, found) = match shared {
                            Some(shared) => doubles_on_threads(&shared, e, kernel, n, threads, buf),
                            None => doubles_in(&eval, e, kernel, 0, buf, None),
                        }
                        .map_err(NotComputed::Table)?;
                        error = found;
                        non_finite = Some(seen);
                        None
                    }
                    None => {
                        let mut data = empty(kind, n);
                        for lo in (0..n).step_by(BLOCK) {
                            crate::progress::tick_block();
                            let hi = (lo + BLOCK).min(n);
                            let b = eval
                                .block(&calc.rows.invariant, lo, hi)
                                .map_err(NotComputed::Table)?;
                            append(&mut data, &b, lo, hi - lo, &mut error);
                        }
                        Some(data)
                    }
                };
                eval.set_over_groups(false);
                if let Some(tm) = timer.as_mut()
                    && work.rows
                    && let Some(i) = tm.index.evaluate
                {
                    let ended = Instant::now();
                    if let Some(e) = &error {
                        tm.time(i, started, ended);
                        tm.fail(Some(i), e.cause.text().to_string(), None, Some(e.row));
                    } else {
                        tm.stamp(i, started, ended);
                    }
                }
                if let Some(error) = error {
                    let first_row = groups
                        .as_ref()
                        .filter(|_| summary)
                        .and_then(|g| g.first.get(error.row))
                        .map(|&r| r as usize);
                    return Err(NotComputed::Row {
                        at,
                        error,
                        first_row,
                    });
                }
                columns.push(Computed {
                    kind,
                    unit,
                    data,
                    zone: calc.zone.clone(),
                    non_finite,
                });
            }
            Ok(Outcome {
                groups: groups.map(|g| Arc::try_unwrap(g).unwrap_or_else(|g| (*g).clone())),
                rows,
                columns,
            })
        },
    );
    if let Some(t) = trace {
        t.plan = Some(match timer {
            Some(mut tm) => {
                if let Err(e) = &result
                    && tm.plan.nodes[0].status != crate::plan::Status::Failed
                {
                    tm.fail(None, not_computed_text(e), None, None);
                }
                tm.plan
            }
            None => {
                let (stage, message) = match &result {
                    Err(NotComputed::Key(k)) => (Some("group"), k.text()),
                    Err(NotComputed::Rule { errors, .. }) => (
                        Some("compile"),
                        errors
                            .first()
                            .map(|e| e.message.clone())
                            .unwrap_or_default(),
                    ),
                    Err(e) => (None, not_computed_text(e)),
                    Ok(_) => (None, String::new()),
                };
                crate::plan::failed_plan(&t.call, stage, &message)
            }
        });
    }
    result
}

/// The message of a run that computes no columns, for its plan.
fn not_computed_text(e: &NotComputed) -> String {
    match e {
        NotComputed::Rule { errors, .. } | NotComputed::Entry { errors, .. } => errors
            .first()
            .map(|e| e.message.clone())
            .unwrap_or_default(),
        NotComputed::Row { error, .. } => error.cause.text().to_string(),
        NotComputed::Call { message, .. } => message.clone(),
        NotComputed::Key(k) => k.text(),
        NotComputed::Table(m) => m.clone(),
    }
}

/// What one expression of a call computes, before any row is evaluated.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct ExprWork {
    /// The typed functions that it calls, in the order of their calls.
    pub calls: Vec<QualifiedName>,
    /// For each call, whether its arguments read an aggregate.
    pub call_reads_aggregate: Vec<bool>,
    /// For each call, its place among the expression's aggregates and calls.
    pub call_slots: Vec<usize>,
    /// The places of its aggregates among its aggregates and calls.
    pub aggregate_slots: Vec<usize>,
    /// Its aggregates of the dialect.
    pub aggregates: usize,
    /// Its aggregates that run as a kernel over one column, which may take
    /// several threads: `sum()`, `mean()`, `min()`, or `max()` of a column.
    pub kernels: usize,
    /// It is evaluated for each row: an expression of a column of every row,
    /// whose aggregates and calls are over the row's group.
    pub rows: bool,
}

/// The expressions of a call compiled against a table and the groups of its
/// rows, before any row is evaluated.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Planned {
    /// The rows of the table.
    pub rows: usize,
    /// The number of groups, when keys are given.
    pub groups: Option<usize>,
    /// What each expression computes, in order.
    pub exprs: Vec<ExprWork>,
    /// The threads that an aggregate's kernel over the rows takes
    /// ([`super::parallel::kernel_threads`]).
    pub kernel_threads: usize,
}

/// The work of `exprs` over a valid value of the table `def`, as
/// [`compute`] does it, without evaluating a row or calling a typed
/// function: the table is read, the keys are checked, the groups are
/// numbered, and each expression is compiled, with the errors of
/// [`compute`] and its `types`.
#[allow(clippy::too_many_arguments)]
pub fn plan<'a, A: Access<'a>>(
    table: A,
    def: &TableDef,
    by: &[&str],
    exprs: &[&Logic],
    types: &[Option<FieldType>],
    lookup: &dyn TypeLookup,
    summary: bool,
    threads: usize,
) -> Result<Planned, NotComputed> {
    with_row_scope(
        table,
        def,
        Grouping::By(by),
        threads,
        |held, rows, groups, _| {
            let scope: &dyn RowScope = held;
            let exprs = compile_exprs(exprs, types, scope, lookup, summary)?;
            let groups = groups.map(|g| g.count);
            Ok(Planned {
                rows,
                groups,
                exprs: exprs.into_iter().map(|(_, w)| w).collect(),
                kernel_threads: super::parallel::kernel_threads(
                    rows,
                    groups.unwrap_or(1),
                    threads.max(1),
                ),
            })
        },
    )
}

/// The column type and the unit of the column that each expression of
/// `exprs` computes over a value of the table `def`, or, where `summary`, for
/// each group of its rows: the expressions are compiled against the types of
/// the table's columns, and no cell is read. The type is the one that `types`
/// states for the expression, or else the default type of its kind
/// ([`Kind::column_type`]), of a column of date-times in their zone.
pub fn kinds<'a, A: Access<'a>>(
    table: A,
    def: &TableDef,
    exprs: &[&Logic],
    types: &[Option<FieldType>],
    lookup: &dyn TypeLookup,
    summary: bool,
) -> Result<Vec<(FieldType, Option<String>)>, NotComputed> {
    with_row_scope(table, def, Grouping::By(&[]), 1, |held, _, _, _| {
        let scope: &dyn RowScope = held;
        Ok(compile_exprs(exprs, types, scope, lookup, summary)?
            .iter()
            .enumerate()
            .map(|(at, (calc, _))| {
                let unit = match &calc.ty {
                    Ty::Number { unit, .. } => unit.clone(),
                    _ => None,
                };
                let kind = kind_of(&calc.ty, integer(&calc.rows.invariant, &calc.rows.cells));
                let ty = match types.get(at).and_then(Option::as_ref) {
                    Some(t) => t.clone(),
                    None => in_zone(kind.column_type(), &calc.zone),
                };
                (ty, unit)
            })
            .collect())
    })
}

/// The groups of the rows of a valid value of the table `def` by the key
/// columns `by`, numbered in the order of `r8sort()`'s keys, as [`compute`]
/// groups them; `None` for no keys. A key that `by` names twice, that is no
/// column, or whose cells do not read is [`NotComputed::Key`].
pub fn groups_of<'a, A: Access<'a>>(
    table: A,
    def: &TableDef,
    by: &[&str],
    threads: usize,
) -> Result<Option<Groups>, NotComputed> {
    with_row_scope(table, def, Grouping::By(by), threads, |_, _, groups, _| {
        Ok(groups.map(|g| Arc::try_unwrap(g).unwrap_or_else(|g| (*g).clone())))
    })
}

/// The column type `ty` with the zone `zone` where it is a date-time, as an
/// option or not.
fn in_zone(ty: FieldType, zone: &Option<Box<str>>) -> FieldType {
    match ty {
        FieldType::Posixct {
            round_to_microsecond,
            ..
        } => FieldType::Posixct {
            zone: zone.clone(),
            round_to_microsecond,
        },
        FieldType::Option { inner } => FieldType::Option {
            inner: Box::new(in_zone(*inner, zone)),
        },
        t => t,
    }
}

/// Adds the calls and the aggregates of `e` to `w`.
fn work(e: &Expr, w: &mut ExprWork) {
    match e {
        Expr::Call {
            function,
            args,
            at: slot,
            ..
        } => {
            let at = w.calls.len();
            w.calls.push(function.clone());
            w.call_reads_aggregate.push(false);
            w.call_slots.push(*slot);
            let before = w.aggregates;
            for a in args {
                if let ArgValue::Cells { expr, .. } = &a.value {
                    work(expr, w);
                }
            }
            w.call_reads_aggregate[at] = w.aggregates > before;
        }
        Expr::Aggregate {
            op,
            operands,
            at: slot,
            ..
        } => {
            w.aggregates += 1;
            w.aggregate_slots.push(*slot);
            if matches!(op, Op::Sum | Op::Mean | Op::Min | Op::Max)
                && matches!(operands.as_slice(), [Expr::Cell(_)])
            {
                w.kernels += 1;
            }
            operands.iter().for_each(|o| work(o, w));
        }
        Expr::If(xs) | Expr::And(xs) | Expr::Or(xs) | Expr::Op(_, xs) => {
            xs.iter().for_each(|x| work(x, w));
        }
        Expr::IsNa(x) | Expr::IsNull(x) => work(x, w),
        _ => {}
    }
}

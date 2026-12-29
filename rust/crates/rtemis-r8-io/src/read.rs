//! The cells of a delimited text as the kinds of their columns.

use std::cell::RefCell;
use std::collections::{HashMap, HashSet};
use std::fmt;

use rtemis_r8::abi::NA_DOUBLE_BITS;
use rtemis_r8::declared::DeclaredColumn;
use rtemis_r8::ir::FieldType;
use rtemis_r8::memory::{MemoryRefusal, Need, try_with_capacity};
use rtemis_r8::metadata::ColumnKind;
use rtemis_r8::progress;
use rtemis_r8::rules::Shown;
use rtemis_r8::table::owned::{
    ColumnBuilder, FactorColumn, OwnedColumn, TableError, TextBuilder, TextColumn,
};
use rtemis_r8::zone;

use crate::csv::{Cell, Csv, Malformed};
use crate::factors::{FactorNote, StatedLevels};
use crate::kept::RowsKept;
use crate::memory::{self as need, Layout, MemoryRefused, ReadMemory};
use crate::smart::{self, Decider, Places};
use crate::stored::Stored;
use crate::text::{self, Side};
use rtemis_r8::civil::Zone;

mod one_pass;

/// A missing integer, date, logical, or factor code.
pub const MISSING_INTEGER: i32 = i32::MIN;

/// A missing date-time or civil date-time.
pub const MISSING_DATETIME: i64 = i64::MIN;

/// A missing double, which is apart from `NaN`.
pub fn missing_double() -> f64 {
    f64::from_bits(NA_DOUBLE_BITS)
}

/// The most texts that do not read that a column lists, each once.
const UNREAD_TEXTS: usize = 1000;

/// The first rows that a text that does not read lists.
const UNREAD_ROWS: usize = 10;

/// The most rows of another width that are listed.
const WIDTHS: usize = 100;

/// The greatest whole number below which a double holds every one, 2^53.
const WHOLE: i64 = 9_007_199_254_740_992;

/// The name of the column of the original texts of the column `column`
/// ([`ColumnsRead::texts`]): `crp.text` of `crp`.
pub fn text_column_name(column: &str) -> String {
    format!("{column}.text")
}

/// Whether the text `t` is a limit of a negative number, such as `<-5`, which a
/// column of numbers does not read under any factor.
pub(crate) fn negative_limit(t: &str) -> bool {
    text::limit(text::trim(t)).is_some_and(|(_, v)| v < 0.0)
}

/// The bytes of `count` elements of `width` bytes, saturating.
fn core_bytes(count: u64, width: u64) -> u64 {
    rtemis_r8::memory::bytes(count, width)
}

/// The domain of R8's integers, -2147483647 to 2147483647.
fn in_domain(v: i64) -> bool {
    v.unsigned_abs() <= i32::MAX as u64
}

/// How the cells of a file are read. A host builds it from `default()` and its
/// setters.
#[derive(Debug, Clone)]
#[non_exhaustive]
pub struct ReadOptions {
    /// The most cells that do not read that each column lists, with their rows.
    pub limit: usize,
    /// The zone of the date-times without an offset, which read as the
    /// instants at which the zone's clocks show them; `None` reads them as
    /// civil date-times ([`Kind::Civil`]). A reading that the zone skips or
    /// shows twice does not read.
    pub zone: Option<Zone>,
    /// Whether [`Kind::Smart`] decides on every cell, as for a table in memory,
    /// in place of samples.
    pub every_cell: bool,
    /// The inferred columns that are read as categorical.
    pub categoricals: Categoricals,
    /// Whether the read describes each column in [`ColumnsRead::profiles`].
    pub profile: bool,
    /// Whether a missing code makes a quoted cell missing, as it does an unquoted
    /// one; where it does not, a quoted cell is a text in a column of text or of a factor,
    /// unless [`ColumnSpec::missing_here`] names it.
    pub missing_if_quoted: bool,
    /// Whether the file has nulls of its own, as a Parquet file has: without
    /// `missing_if_quoted`, `""` and `"NA"` are then texts, and the other missing codes, which
    /// the call gives, make a cell missing.
    pub(crate) has_nulls: bool,
}

impl ReadOptions {
    /// With `limit`.
    pub fn limit(mut self, limit: usize) -> Self {
        self.limit = limit;
        self
    }

    /// With `zone`.
    pub fn zone(mut self, zone: Option<Zone>) -> Self {
        self.zone = zone;
        self
    }

    /// With `every_cell`.
    pub fn every_cell(mut self, every_cell: bool) -> Self {
        self.every_cell = every_cell;
        self
    }

    /// With `categoricals`.
    pub fn categoricals(mut self, categoricals: Categoricals) -> Self {
        self.categoricals = categoricals;
        self
    }

    /// With `profile`.
    pub fn profile(mut self, profile: bool) -> Self {
        self.profile = profile;
        self
    }

    /// With `missing_if_quoted`.
    pub fn missing_if_quoted(mut self, missing_if_quoted: bool) -> Self {
        self.missing_if_quoted = missing_if_quoted;
        self
    }
}

/// The most distinct values of an inferred column that is read as categorical: a
/// column of text, other than one of identifiers, and one of integer codes, whose
/// values are exactly `0..k` or `1..k`; 0 reads none. Every cell counts, and a
/// column has at least 5 cells for each value.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
#[non_exhaustive]
pub struct Categoricals {
    /// The most values of a column of text.
    pub text: usize,
    /// The most values of a column of integer codes.
    pub integer: usize,
}

impl Categoricals {
    /// The most values of a column of text and of a column of integer codes.
    pub fn new(text: usize, integer: usize) -> Categoricals {
        Categoricals { text, integer }
    }
}

impl Default for ReadOptions {
    fn default() -> Self {
        ReadOptions {
            limit: 1000,
            zone: None,
            every_cell: false,
            categoricals: Categoricals::default(),
            profile: false,
            missing_if_quoted: true,
            has_nulls: false,
        }
    }
}

/// What a column is read as.
#[derive(Debug, Clone, PartialEq)]
pub enum Kind {
    /// The kind that all its cells have, or text.
    Infer,
    /// The kind that 90% of the sampled cells fit, or text, which `"smart"` reads.
    Smart,
    /// A logical.
    Logical,
    /// An integer.
    Integer,
    /// A double.
    Double,
    /// A text.
    Text,
    /// A date.
    Date,
    /// A date-time: a text with an offset or `Z`, and a text without one in
    /// the zone of [`ReadOptions::zone`].
    DateTime,
    /// A civil date-time: a text without an offset, where
    /// [`ReadOptions::zone`] is `None` or the kind is declared.
    Civil,
    /// One of the levels, in order; `ordered` where the factor is ordered.
    Factor {
        /// The levels.
        levels: Vec<String>,
        /// Whether the factor is ordered.
        ordered: bool,
    },
    /// A factor whose levels are the distinct texts of its cells, in code-point
    /// order, of `type_factor_open()`; `ordered` where the
    /// factor is ordered.
    FactorOpen {
        /// Whether the factor is ordered.
        ordered: bool,
    },
}

impl Kind {
    /// An unordered factor of `levels`, in order.
    pub fn factor<T: Into<String>>(levels: impl IntoIterator<Item = T>) -> Kind {
        Kind::Factor {
            levels: levels.into_iter().map(Into::into).collect(),
            ordered: false,
        }
    }

    /// The kind of a declared column: a factor with its levels and its ordered
    /// flag, and one of `type_factor_open()` with the levels of its cells.
    pub fn of_declared(column: &DeclaredColumn<'_>) -> Kind {
        match column.kind {
            ColumnKind::Logical => Kind::Logical,
            ColumnKind::Integer => Kind::Integer,
            ColumnKind::Double => Kind::Double,
            ColumnKind::Character => Kind::Text,
            ColumnKind::Date => Kind::Date,
            ColumnKind::DateTime => Kind::DateTime,
            ColumnKind::CivilDatetime => Kind::Civil,
            ColumnKind::Factor { ordered } if column.open => Kind::FactorOpen { ordered },
            ColumnKind::Factor { ordered } => Kind::Factor {
                levels: column.levels.iter().map(|l| l.to_string()).collect(),
                ordered,
            },
        }
    }

    /// The kind of the cells of `column`; a factor with its levels and its
    /// ordered flag.
    pub(crate) fn of_column(column: &OwnedColumn) -> Kind {
        match (column, column.kind()) {
            (OwnedColumn::Factor(x), _) => Kind::Factor {
                levels: x.levels().iter().map(|l| l.to_string()).collect(),
                ordered: x.is_ordered(),
            },
            (_, ColumnKind::Logical) => Kind::Logical,
            (_, ColumnKind::Integer) => Kind::Integer,
            (_, ColumnKind::Double) => Kind::Double,
            (_, ColumnKind::Date) => Kind::Date,
            (_, ColumnKind::DateTime) => Kind::DateTime,
            (_, ColumnKind::CivilDatetime) => Kind::Civil,
            (_, ColumnKind::Character | ColumnKind::Factor { .. }) => Kind::Text,
        }
    }

    /// Whether a column of the kind holds numbers, or one that `"smart"` decides
    /// may.
    pub fn holds_numbers(&self) -> bool {
        matches!(self, Kind::Integer | Kind::Double | Kind::Smart)
    }
}

/// The value that a text is read as.
#[derive(Debug, Clone, PartialEq)]
pub enum Scalar {
    /// A logical.
    Logical(bool),
    /// An integer.
    Integer(i32),
    /// A double.
    Double(f64),
    /// A text, or the label of a factor.
    Text(String),
    /// The days since 1970-01-01.
    Date(i32),
    /// The microseconds since 1970-01-01T00:00:00Z.
    DateTime(i64),
    /// The microseconds since the civil reading 1970-01-01 00:00:00.
    Civil(i64),
}

/// How a column is read. A host builds it from [`ColumnSpec::new()`] and its
/// setters.
#[derive(Debug, Clone)]
#[non_exhaustive]
pub struct ColumnSpec {
    /// What its cells are.
    pub kind: Kind,
    /// The texts of a missing cell of any column. In a column of text or of a
    /// factor, a quoted cell is a text where [`ReadOptions::missing_if_quoted`] is false.
    pub missing: Vec<String>,
    /// The texts of a missing cell of this column, where it is quoted too.
    pub missing_here: Vec<String>,
    /// The values that texts are read as.
    pub recode: Vec<(String, Scalar)>,
    /// The factors of the limits of every column of numbers.
    pub limits: Limits,
    /// The factors of the limits of this column, each side in place of that of
    /// `limits`; a column that holds no numbers refuses them.
    pub limits_here: Limits,
    /// Whether a type declares the kind; a column of text that `"none"` reads is
    /// not declared.
    pub declared: bool,
    /// Whether the read keeps the original text of each cell that did not read as
    /// written, in [`ColumnsRead::texts`].
    pub keep_text: bool,
    /// Whether a column of stored texts whose kind is inferred reads them by the
    /// grammar of a file's cells, as a CSV column's are: a host sets it for its
    /// columns of text in memory. A column of stored texts without it, such as a
    /// Parquet STRING column, keeps the kind of text under [`Kind::Infer`].
    pub infer_texts: bool,
    /// The zone that a column of date-times states ([`ColumnsRead::column_type`]): the
    /// zone of its declared type, `None` for an unset or an open zone; for a
    /// column whose type is not declared, the zone of the host's stored values,
    /// or else the zone of [`ReadOptions::zone`] where the column reads a text
    /// without an offset, and unset otherwise. The zone of a text without an
    /// offset is [`ReadOptions::zone`].
    pub zone: Option<String>,
    /// The zone in which the column's stored instants show the midnight that a
    /// column of dates reads as a date: `UTC` by default, the zone of a file's
    /// instants, and for a host's date-times the zone that they state. A
    /// date-time whose zone is unset (`None`) shows no midnight and reads as no
    /// date.
    pub date_zone: Option<String>,
    /// Whether the column is declared `sensitive`, whose texts
    /// [`ColumnsRead::withhold()`] removes.
    pub sensitive: bool,
}

impl ColumnSpec {
    /// A column of `kind`, whose empty cells are missing, declared where the kind is
    /// neither [`Kind::Infer`] nor [`Kind::Smart`].
    pub fn new(kind: Kind) -> ColumnSpec {
        let declared = !matches!(kind, Kind::Infer | Kind::Smart);
        ColumnSpec {
            kind,
            missing: vec![String::new()],
            missing_here: Vec::new(),
            recode: Vec::new(),
            limits: Limits::default(),
            limits_here: Limits::default(),
            declared,
            keep_text: false,
            infer_texts: false,
            zone: None,
            date_zone: Some("UTC".to_string()),
            sensitive: false,
        }
    }

    /// A column that a table type or a descriptor declares: its kind, its zone,
    /// and whether it is `sensitive`.
    pub fn of_declared(column: &DeclaredColumn<'_>) -> ColumnSpec {
        ColumnSpec::new(Kind::of_declared(column))
            .declared(true)
            .zone(column.zone.map(str::to_string))
            .sensitive(column.sensitive)
    }

    /// With the zone that a column of date-times states.
    pub fn zone(mut self, zone: Option<String>) -> Self {
        self.zone = zone;
        self
    }

    /// With the zone in which a stored instant reads as a date.
    pub fn date_zone(mut self, zone: Option<String>) -> Self {
        self.date_zone = zone;
        self
    }

    /// With the texts of a missing cell of any column.
    pub fn missing<T: Into<String>>(mut self, texts: impl IntoIterator<Item = T>) -> Self {
        self.missing = texts.into_iter().map(Into::into).collect();
        self
    }

    /// With the texts of a missing cell of this column.
    pub fn missing_here<T: Into<String>>(mut self, texts: impl IntoIterator<Item = T>) -> Self {
        self.missing_here = texts.into_iter().map(Into::into).collect();
        self
    }

    /// With the values that texts are read as.
    pub fn recode<T: Into<String>>(
        mut self,
        recode: impl IntoIterator<Item = (T, Scalar)>,
    ) -> Self {
        self.recode = recode.into_iter().map(|(t, v)| (t.into(), v)).collect();
        self
    }

    /// With the factors of the limits of every column.
    pub fn limits(mut self, limits: Limits) -> Self {
        self.limits = limits;
        self
    }

    /// With the factors of the limits of this column.
    pub fn limits_here(mut self, limits: Limits) -> Self {
        self.limits_here = limits;
        self
    }

    /// With whether a type declares the kind.
    pub fn declared(mut self, declared: bool) -> Self {
        self.declared = declared;
        self
    }

    /// With whether the column is declared `sensitive`.
    pub fn sensitive(mut self, sensitive: bool) -> Self {
        self.sensitive = sensitive;
        self
    }

    /// With whether the read keeps the original texts.
    pub fn keep_text(mut self, keep_text: bool) -> Self {
        self.keep_text = keep_text;
        self
    }

    /// With whether the column's stored texts are read by the grammar of a
    /// file's cells.
    pub fn infer_texts(mut self, infer_texts: bool) -> Self {
        self.infer_texts = infer_texts;
        self
    }

    /// Whether a read of the column can build the texts of its cells.
    fn holds_text(&self) -> bool {
        self.keep_text
            || matches!(
                self.kind,
                Kind::Text | Kind::FactorOpen { .. } | Kind::Infer | Kind::Smart
            )
    }

    /// Whether the cell `t` leaves a column whose kind the read infers without texts: it is
    /// missing, or a number that inference reads. A quoted cell that is missing can make a
    /// column text.
    fn stays_number(&self, t: &str, quoted: bool) -> bool {
        let is_missing = || {
            self.missing
                .iter()
                .chain(&self.missing_here)
                .any(|m| m == t)
        };
        text::is_double(text::trim(t), false) || (!quoted && is_missing())
    }

    /// The bytes of the longest text that the cell `t` gives: its own, or one of `recode`.
    fn longest_text(&self, t: &str) -> u64 {
        let recoded = self.recode.iter().filter_map(|(from, v)| match v {
            Scalar::Text(v) if from == t => Some(v.len()),
            _ => None,
        });
        recoded.fold(t.len(), usize::max) as u64
    }

    /// Whether the column takes the levels that a file states: its type is inferred, or an
    /// open factor. One whose texts are read as numbers, by their limits or by `recode`,
    /// does not.
    #[cfg(feature = "parquet")]
    pub(crate) fn takes_levels(&self) -> bool {
        let is_open = matches!(
            self.kind,
            Kind::Infer | Kind::Smart | Kind::FactorOpen { .. }
        );
        let is_text = |(_, v): &(String, Scalar)| matches!(v, Scalar::Text(_));
        is_open && self.limits_here.is_empty() && self.recode.iter().all(is_text)
    }

    /// The column as a factor of the levels `stated`, in their order, each that `recode` names
    /// as the text that it is read as. An open factor that a type declares keeps its own
    /// ordered flag.
    fn with_levels(&self, stated: &StatedLevels) -> ColumnSpec {
        let read_as = |level: &String| {
            let recoded = self.recode.iter().find(|(from, _)| from == level);
            match recoded {
                Some((_, Scalar::Text(to))) => to.clone(),
                _ => level.clone(),
            }
        };
        let mut levels = stated.levels.clone();
        if !self.recode.is_empty() {
            let mut seen = HashSet::new();
            levels = levels.iter().map(read_as).collect();
            levels.retain(|l| seen.insert(l.clone()));
        }
        let ordered = match self.kind {
            Kind::FactorOpen { ordered } => ordered,
            _ => stated.is_ordered,
        };
        ColumnSpec {
            kind: Kind::Factor { levels, ordered },
            ..self.clone()
        }
    }

    /// The factors of the limits that the column reads: each side of
    /// `limits_here`, or that of `limits`.
    pub fn effective_limits(&self) -> Limits {
        Limits {
            below: self.limits_here.below.or(self.limits.below),
            above: self.limits_here.above.or(self.limits.above),
        }
    }
}

/// The factors of the limits of a column of numbers: `<0.3` reads as 0.3 times
/// `below`, and `>1000` as 1000 times `above`. A limit whose side has no factor
/// does not read.
///
/// `below` is in [0, 1] and `above` in [1, Inf), so that a limit reads as a
/// value on its side: `<5` as 0, 2.5, or 5, and `>1000` as 1000 or more.
/// [`Limits::new()`] refuses a factor outside its bounds, and the fields are
/// private, so that every value of `Limits` holds factors within them; the
/// struct `R8::Limits` of the R package declares the same bounds (`LIMITS_BELOW`,
/// `LIMITS_ABOVE_MIN`).
#[derive(Debug, Clone, Copy, Default, PartialEq)]
pub struct Limits {
    below: Option<f64>,
    above: Option<f64>,
}

/// The bounds of the factor `below` of [`Limits`], both included.
pub(crate) const LIMITS_BELOW: (f64, f64) = (0.0, 1.0);

/// The least factor `above` of [`Limits`]; every finite factor from it up is in
/// its bounds.
pub(crate) const LIMITS_ABOVE_MIN: f64 = 1.0;

impl Limits {
    /// The factors of the two sides, `None` for a side without a factor; the
    /// refusal `limits_factor` of the first side whose factor is outside its
    /// bounds: `below` in [0, 1], `above` in [1, Inf).
    pub fn new(
        below: Option<f64>,
        above: Option<f64>,
    ) -> Result<Limits, Box<crate::records::IoRefusal>> {
        let (low, high) = LIMITS_BELOW;
        if let Some(f) = below.filter(|f| !(low..=high).contains(f)) {
            return Err(Box::new(crate::records::IoRefusal::LimitsFactor {
                side: Side::Below,
                received: crate::records::number(f),
            }));
        }
        if let Some(f) = above.filter(|f| !(f.is_finite() && *f >= LIMITS_ABOVE_MIN)) {
            return Err(Box::new(crate::records::IoRefusal::LimitsFactor {
                side: Side::Above,
                received: crate::records::number(f),
            }));
        }
        Ok(Limits { below, above })
    }

    /// The factor of a limit below its number.
    pub fn below(&self) -> Option<f64> {
        self.below
    }

    /// The factor of a limit above its number.
    pub fn above(&self) -> Option<f64> {
        self.above
    }

    /// Whether neither side has a factor.
    pub fn is_empty(&self) -> bool {
        self.below.is_none() && self.above.is_none()
    }
}

/// Why an argument of a read does not apply to a column.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[non_exhaustive]
pub enum Refused {
    /// The text of `recode` at this place is of a column whose kind is inferred.
    Inferred(usize),
    /// The text of `recode` at this place has two values.
    Twice(usize),
    /// The text of `recode` at this place is one of a missing cell.
    Missing(usize),
    /// The text of `recode` at this place reads as the kind of the column.
    Reads(usize),
    /// The value of `recode` at this place is not of the kind of the column.
    Kind(usize),
    /// `limits_here` gives factors to a column that holds no numbers.
    Limits,
    /// `limits` gives factors, and no column holds numbers.
    LimitsNowhere,
    /// [`ColumnSpec::zone`] of a column that may hold date-times is a name that
    /// the IANA database does not hold.
    Zone,
    /// The level of [`Kind::Factor`] at this place repeats an earlier one.
    Level(usize),
}

/// What the samples of `"smart"` decided for a column.
#[derive(Debug, Clone, PartialEq)]
#[non_exhaustive]
pub enum Decision {
    /// The kind that 90% of the sampled cells fit, or text.
    Kind(Kind),
    /// Fewer than 10 sampled cells, so the column is read as [`Kind::Infer`] reads
    /// it.
    FewCells,
    /// The column keeps the kind that the file or the table stores.
    Kept,
}

/// An argument of a read that does not apply, which a host reports as an error of
/// its arguments ([`crate::message::refusal`]). A read that refuses an argument
/// reads no cell.
#[derive(Debug, Clone, PartialEq)]
#[non_exhaustive]
pub struct Refusal {
    /// The place of the column, from 0; `None` for an argument of every column.
    pub column: Option<usize>,
    /// Why the argument does not apply.
    pub why: Refused,
    /// What the samples of `"smart"` decided, where the refusal follows from it.
    pub decision: Option<Decision>,
}

impl ColumnSpec {
    /// What of the column's arguments does not apply: a zone that the IANA
    /// database does not name, a level that repeats, the first text of `recode`
    /// whose text or value does not apply, or `limits_here` of a column that holds no
    /// numbers. A column of [`Kind::Smart`] is checked again against the kind that
    /// its samples decide.
    pub fn refused_argument(&self) -> Option<Refused> {
        if matches!(self.kind, Kind::DateTime | Kind::Infer | Kind::Smart)
            && self.zone.as_ref().is_some_and(|z| !zone::is_known(z))
        {
            return Some(Refused::Zone);
        }
        let levels: HashMap<&str, i32> = match &self.kind {
            Kind::Factor { levels, .. } => levels
                .iter()
                .zip(1..)
                .map(|(l, k)| (l.as_str(), k))
                .collect(),
            _ => HashMap::new(),
        };
        if let Kind::Factor { levels: given, .. } = &self.kind
            && levels.len() < given.len()
        {
            // The map holds the last place of each level.
            let mut seen = HashSet::new();
            return given
                .iter()
                .position(|l| !seen.insert(l))
                .map(Refused::Level);
        }
        let recode = self.recode.iter().enumerate().find_map(|(k, (t, v))| {
            // A column of no row allocates nothing.
            let Ok(mut cells) = ColumnBuilder::with_rows(&self.kind, 0) else {
                return None;
            };
            if self.kind == Kind::Infer {
                Some(Refused::Inferred(k))
            } else if self.recode[..k].iter().any(|(u, _)| u == t) {
                Some(Refused::Twice(k))
            } else if self.missing.contains(t) || self.missing_here.contains(t) {
                Some(Refused::Missing(k))
            } else if self.kind == Kind::Smart {
                None
            } else if self.kind != Kind::Text && cells.push(t, true, &levels, None, &mut false) {
                Some(Refused::Reads(k))
            } else if !cells.push_scalar(v, &levels) {
                Some(Refused::Kind(k))
            } else {
                None
            }
        });
        recode.or_else(|| {
            (!self.limits_here.is_empty() && !self.kind.holds_numbers()).then_some(Refused::Limits)
        })
    }
}

/// The first argument of a read of `specs` that does not apply: an argument of a
/// column ([`ColumnSpec::refused_argument()`]), or limits of every column where no column
/// holds numbers.
pub fn first_refusal(specs: &[ColumnSpec]) -> Option<Refusal> {
    let of_column = specs.iter().enumerate().find_map(|(k, s)| {
        s.refused_argument().map(|why| Refusal {
            column: Some(k),
            why,
            decision: None,
        })
    });
    of_column.or_else(|| {
        let nowhere = specs.first().is_some_and(|s| !s.limits.is_empty())
            && !specs.iter().any(|s| s.kind.holds_numbers());
        nowhere.then_some(Refusal {
            column: None,
            why: Refused::LimitsNowhere,
            decision: None,
        })
    })
}

/// The first argument of a column of `"smart"` that does not apply to what its
/// samples decided.
fn decision_refusal(
    decided: &[ColumnSpec],
    decisions: &[Option<(Kind, u64, u64, bool)>],
    kept: impl Fn(usize) -> bool,
) -> Option<Refusal> {
    decisions.iter().enumerate().find_map(|(k, d)| {
        let (kind, sampled, _, _) = d.as_ref()?;
        let why = decided[k].refused_argument()?;
        let decision = if kept(k) {
            Decision::Kept
        } else if *kind == Kind::Infer && *sampled < 10 {
            Decision::FewCells
        } else {
            Decision::Kind(kind.clone())
        };
        Some(Refusal {
            column: Some(k),
            why,
            decision: Some(decision),
        })
    })
}

/// The bytes of the host's strings of the texts that are not missing, in the
/// layout `layout`.
fn string_bytes(texts: &TextColumn, layout: Layout) -> u64 {
    texts
        .byte_lens()
        .flatten()
        .fold(0u64, |t, n| t.saturating_add(layout.string(n)))
}

/// Adds the text `t` of a cell to `texts`, or a missing cell where the cell
/// read as written.
#[inline(never)]
fn keep_text(texts: &mut TextBuilder, written: bool, t: &str) {
    if written {
        texts.push_missing();
    } else {
        texts.push(t);
    }
}

/// The cells of a column that a read fills, in the core's storage
/// ([`ColumnBuilder`]): the parsers of a file's texts and of stored values.
trait ReadCells: Sized {
    /// No cell of the kind `kind`, with `rows` cells reserved by
    /// `try_reserve_exact()`, so that a read of at most `rows` rows copies no
    /// cell to grow it, except the bytes of texts, which grow as they are read.
    fn with_rows(kind: &Kind, rows: usize) -> Result<Self, MemoryRefusal>;
    fn push(
        &mut self,
        t: &str,
        declared: bool,
        levels: &HashMap<&str, i32>,
        zone: Option<&Zone>,
        clocked: &mut bool,
    ) -> bool;
    fn push_scalar(&mut self, v: &Scalar, levels: &HashMap<&str, i32>) -> bool;
    fn push_stored(
        &mut self,
        s: &Stored<'_>,
        levels: &HashMap<&str, i32>,
        zone: Option<&Zone>,
        date_zone: Option<&Zone>,
        clocked: &mut bool,
    ) -> bool;
    fn wider(&self, civil: bool) -> Option<Kind>;
    /// Removes the last cell, of a column of another kind than text.
    fn drop_last(&mut self);
}

impl ReadCells for ColumnBuilder {
    fn with_rows(kind: &Kind, rows: usize) -> Result<ColumnBuilder, MemoryRefusal> {
        let cells = match kind {
            Kind::Infer | Kind::Smart | Kind::Logical => ColumnKind::Logical,
            Kind::Integer => ColumnKind::Integer,
            Kind::Double => ColumnKind::Double,
            Kind::Text | Kind::FactorOpen { .. } => ColumnKind::Character,
            Kind::Date => ColumnKind::Date,
            Kind::DateTime => ColumnKind::DateTime,
            Kind::Civil => ColumnKind::CivilDatetime,
            Kind::Factor { ordered, .. } => ColumnKind::Factor { ordered: *ordered },
        };
        let mut out = ColumnBuilder::with_capacity(cells, rows, need::COLUMNS)?;
        if let (ColumnBuilder::Factor { levels, .. }, Kind::Factor { levels: given, .. }) =
            (&mut out, kind)
        {
            *levels = given.iter().map(|l| l.as_str().into()).collect();
        }
        Ok(out)
    }

    /// Reads the text of a cell; `false` where it does not read. A date-time
    /// without an offset reads as the instant at which the clocks of `zone`
    /// show it, and not without a zone; a civil date-time reads a text without
    /// an offset alone.
    /// `clocked` is set where a text without an offset reads as an instant.
    #[inline]
    fn push(
        &mut self,
        t: &str,
        declared: bool,
        levels: &HashMap<&str, i32>,
        zone: Option<&Zone>,
        clocked: &mut bool,
    ) -> bool {
        match self {
            ColumnBuilder::Character(x) => x.push(t),
            ColumnBuilder::Logical(x) => match text::logical(text::trim(t)) {
                Some(v) => x.push(i32::from(v)),
                None => return false,
            },
            ColumnBuilder::Integer(x) => match text::integer(text::trim(t), declared) {
                Some(v) => x.push(v),
                None => return false,
            },
            ColumnBuilder::Double(x) => match text::double(text::trim(t), declared) {
                Some(v) => x.push(v),
                None => return false,
            },
            ColumnBuilder::Date(x) => match text::date(text::trim(t)) {
                Some(v) => x.push(v),
                None => return false,
            },
            ColumnBuilder::DateTime { cells: x, .. } => {
                let t = text::trim(t);
                let clock = || {
                    let v = zone?.instant(text::clock(t)?).ok()?;
                    *clocked = true;
                    Some(v)
                };
                match text::datetime(t).or_else(clock) {
                    Some(v) => x.push(v),
                    None => return false,
                }
            }
            ColumnBuilder::CivilDatetime(x) => match text::clock(text::trim(t)) {
                Some(v) => x.push(v),
                None => return false,
            },
            ColumnBuilder::Factor { codes: x, .. } => match levels.get(t) {
                Some(&v) => x.push(v),
                None => return false,
            },
        }
        true
    }

    /// Adds a value that a text is read as; one of another kind does not read.
    fn push_scalar(&mut self, v: &Scalar, levels: &HashMap<&str, i32>) -> bool {
        match (self, v) {
            (ColumnBuilder::Logical(x), Scalar::Logical(v)) => x.push(i32::from(*v)),
            (ColumnBuilder::Integer(x), Scalar::Integer(v))
            | (ColumnBuilder::Date(x), Scalar::Date(v)) => {
                x.push(*v);
            }
            (ColumnBuilder::Double(x), Scalar::Double(v)) => x.push(*v),
            (ColumnBuilder::Double(x), Scalar::Integer(v)) => x.push(f64::from(*v)),
            (ColumnBuilder::Character(x), Scalar::Text(v)) => x.push(v),
            (ColumnBuilder::DateTime { cells: x, .. }, Scalar::DateTime(v))
            | (ColumnBuilder::CivilDatetime(x), Scalar::Civil(v)) => {
                x.push(*v);
            }
            (ColumnBuilder::Factor { codes: x, .. }, Scalar::Text(v)) => {
                match levels.get(v.as_str()) {
                    Some(&k) => x.push(k),
                    None => return false,
                }
            }
            _ => return false,
        }
        true
    }

    /// Adds a typed value where it is one of the column's kind exactly: a whole
    /// double as an integer, an integer that a double holds exactly as a double, a
    /// date-time at midnight in `date_zone` as a date, a clock reading at midnight
    /// as a date, a clock reading as a civil date-time, or as the instant at
    /// which the clocks of `zone` show it, any value as its text; `false`
    /// otherwise. `clocked` is set where a clock reading reads as an instant.
    #[inline]
    fn push_stored(
        &mut self,
        s: &Stored<'_>,
        levels: &HashMap<&str, i32>,
        zone: Option<&Zone>,
        date_zone: Option<&Zone>,
        clocked: &mut bool,
    ) -> bool {
        const DAY: i64 = 86_400_000_000;
        match (self, s) {
            (ColumnBuilder::Logical(x), Stored::Logical(b)) => x.push(i32::from(*b)),
            (ColumnBuilder::Integer(x), Stored::Integer(v)) if in_domain(*v) => x.push(*v as i32),
            (ColumnBuilder::Integer(x), Stored::Double(v))
                if v.fract() == 0.0 && v.abs() <= f64::from(i32::MAX) =>
            {
                x.push(*v as i32);
            }
            (ColumnBuilder::Double(x), Stored::Double(v)) => x.push(*v),
            // A whole number reads where a double holds it exactly.
            (ColumnBuilder::Double(x), Stored::Integer(v))
                if (*v as f64) as i128 == i128::from(*v) =>
            {
                x.push(*v as f64);
            }
            (ColumnBuilder::Date(x), Stored::Date(d)) => x.push(*d),
            (ColumnBuilder::Date(x), Stored::DateTime(_) | Stored::Clock(_)) => {
                let reading = match s {
                    Stored::DateTime(m) => date_zone.and_then(|z| z.civil(*m).ok()),
                    Stored::Clock(m) => Some(*m),
                    _ => None,
                };
                let day = reading
                    .filter(|m| m % DAY == 0)
                    .and_then(|m| i32::try_from(m / DAY).ok());
                match day {
                    Some(d) if d != MISSING_INTEGER => x.push(d),
                    _ => return false,
                }
            }
            (ColumnBuilder::DateTime { cells: x, .. }, Stored::DateTime(m))
                if text::in_range(*m) =>
            {
                x.push(*m)
            }
            (ColumnBuilder::DateTime { cells: x, .. }, Stored::Clock(m)) => {
                match zone.map(|z| z.instant(*m)) {
                    Some(Ok(v)) if v != MISSING_DATETIME => {
                        x.push(v);
                        *clocked = true;
                    }
                    _ => return false,
                }
            }
            (ColumnBuilder::CivilDatetime(x), Stored::Clock(m)) if text::in_range(*m) => x.push(*m),
            (ColumnBuilder::Character(x), s) => match s.text() {
                Some(t) => x.push(&t),
                None => return false,
            },
            (ColumnBuilder::Factor { codes: x, .. }, s) => {
                match s.text().and_then(|t| levels.get(t.as_ref()).copied()) {
                    Some(k) => x.push(k),
                    None => return false,
                }
            }
            _ => return false,
        }
        true
    }

    fn drop_last(&mut self) {
        match self {
            ColumnBuilder::Logical(x)
            | ColumnBuilder::Integer(x)
            | ColumnBuilder::Date(x)
            | ColumnBuilder::Factor { codes: x, .. } => {
                x.pop();
            }
            ColumnBuilder::Double(x) => {
                x.pop();
            }
            ColumnBuilder::DateTime { cells: x, .. } | ColumnBuilder::CivilDatetime(x) => {
                x.pop();
            }
            ColumnBuilder::Character(_) => unreachable!("a column of text stores every cell"),
        }
    }

    /// The kinds that an inferred column tries in order, after this one's: a
    /// civil date-time after a date-time where `civil`, that is, where the
    /// read has no zone of texts without an offset ([`ReadOptions::zone`]).
    fn wider(&self, civil: bool) -> Option<Kind> {
        Some(match self {
            ColumnBuilder::Logical(_) => Kind::Integer,
            ColumnBuilder::Integer(_) => Kind::Double,
            ColumnBuilder::Double(_) => Kind::Date,
            ColumnBuilder::Date(_) => Kind::DateTime,
            ColumnBuilder::DateTime { .. } if civil => Kind::Civil,
            ColumnBuilder::DateTime { .. } | ColumnBuilder::CivilDatetime(_) => Kind::Text,
            ColumnBuilder::Character(_) | ColumnBuilder::Factor { .. } => return None,
        })
    }
}

/// A text that does not read as its column, with its cells.
#[derive(Debug, Clone, PartialEq, Eq)]
#[non_exhaustive]
pub struct Unread {
    /// The place of the column, from 0.
    pub column: usize,
    /// The text; `None` for those past the most that a column lists, and for
    /// all those of a column whose texts [`ColumnsRead::withhold()`] removes.
    pub text: Option<String>,
    /// The number of its cells.
    pub cells: u64,
    /// Its first rows, from 0.
    pub rows: Vec<u64>,
}

/// A cell that does not read as its column.
#[derive(Debug, Clone, PartialEq, Eq)]
#[non_exhaustive]
pub struct UnreadCell {
    /// The place of the column, from 0.
    pub column: usize,
    /// The row, from 0.
    pub row: u64,
    /// The text; `None` where [`ColumnsRead::withhold()`] removes it.
    pub text: Option<String>,
}

/// A text that was read as a given value.
#[derive(Debug, Clone, PartialEq, Eq)]
#[non_exhaustive]
pub struct Recoded {
    /// The place of the column, from 0.
    pub column: usize,
    /// The place in [`ColumnSpec::recode`], from 0.
    pub text: usize,
    /// The number of its cells.
    pub cells: u64,
}

/// The reason a text is replaced.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Replacement {
    /// A text of a missing cell, of [`ColumnSpec::missing`] or
    /// [`ColumnSpec::missing_here`], other than the empty one.
    Missing,
    /// A text without a digit that does not fit a column whose kind `"smart"`
    /// decided.
    Residue,
    /// A limit, read as its number times its side's factor.
    Limit,
    /// A text of [`ColumnSpec::recode`].
    Recoded,
}

/// A text that was read as a missing cell or as another value.
#[derive(Debug, Clone, PartialEq)]
#[non_exhaustive]
pub struct Replaced {
    /// The place of the column, from 0.
    pub column: usize,
    /// The text; `None` for those of the reason `why` that
    /// [`ColumnsRead::withhold()`] removes.
    pub text: Option<String>,
    /// The value; `None` for a missing cell, and for a limit whose text is
    /// removed ([`ColumnsRead::withheld_value()`]).
    pub value: Option<Scalar>,
    /// The number of its cells.
    pub cells: u64,
    /// Its first row, from 0.
    pub first_row: u64,
    /// The reason it is replaced.
    pub why: Replacement,
}

/// The kind that `"smart"` decided for a column, and the cells it rests on.
#[derive(Debug, Clone, PartialEq)]
#[non_exhaustive]
pub struct Decided {
    /// The place of the column, from 0.
    pub column: usize,
    /// The kind the column was read as.
    pub kind: Kind,
    /// The sampled cells that are not missing.
    pub sampled: u64,
    /// The sampled cells that fit the kind that the samples decided.
    pub sample_fits: u64,
    /// The cells of the read that are not missing, where the samples decided a
    /// kind other than text.
    pub cells: u64,
    /// Those of them that fit.
    pub fits: u64,
    /// Whether the column was read again as text: fewer than 90% of its cells fit,
    /// or one marks identifiers.
    pub again: bool,
    /// Whether a sampled cell or a cell of the read is a number of the declared
    /// grammar alone, which marks a column of identifiers.
    pub identifiers: bool,
}

/// The basis of the kind of a column.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[non_exhaustive]
pub enum TypeBasis {
    /// A type declares it.
    Declared,
    /// `"strict"` inferred it, or the samples of `"smart"` decided it.
    Inferred,
    /// The column keeps the kind that the file or the table stores.
    Kept,
    /// Fewer than 10 sampled cells, which `"strict"` reads.
    FewCells,
    /// Read again as text: fewer than 90% of its cells fit.
    TextAgain,
    /// A number of the declared grammar alone marks identifiers, which are text.
    Identifiers,
    /// An inferred column of few values, read as categorical.
    FewValues,
}

impl TypeBasis {
    /// The word of a report.
    pub fn name(self) -> &'static str {
        match self {
            TypeBasis::Declared => "declared",
            TypeBasis::Inferred => "inferred",
            TypeBasis::Kept => "kept",
            TypeBasis::FewCells => "few cells",
            TypeBasis::TextAgain => "text again",
            TypeBasis::Identifiers => "identifiers",
            TypeBasis::FewValues => "few values",
        }
    }
}

/// What a report states of a column.
#[derive(Debug, Clone, PartialEq)]
#[non_exhaustive]
pub struct Profile {
    /// The basis of its kind.
    pub type_basis: TypeBasis,
    /// Its missing cells.
    pub missing: u64,
    /// Its distinct values other than missing ones ([`rtemis_r8::table::sets`]).
    pub distinct: u64,
    /// The share of its cells that fit, where the samples of `"smart"` decided
    /// its kind.
    pub fits: Option<f64>,
}

/// A line that has another number of cells than the header.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[non_exhaustive]
pub struct Width {
    /// The line, from 1.
    pub line: u64,
    /// Its cells.
    pub cells: usize,
}

/// What was read.
#[derive(Debug, Clone, Default)]
#[non_exhaustive]
pub struct ColumnsRead {
    /// The number of rows, without those of another width.
    pub rows: u64,
    /// The columns, in the order of the header.
    pub columns: Vec<OwnedColumn>,
    /// The texts that do not read, by column, and by their first rows.
    pub unread: Vec<Unread>,
    /// The first cells that do not read of each column, by column and row.
    pub unread_cells: Vec<UnreadCell>,
    /// The texts that were read as given values, those without a cell included.
    pub recoded: Vec<Recoded>,
    /// The lines of another width, the first of them.
    pub widths: Vec<Width>,
    /// The number of lines of another width.
    pub other_widths: u64,
    /// The texts that were read as missing cells or as other values, by column and
    /// first row.
    pub replaced: Vec<Replaced>,
    /// The kinds that `"smart"` decided, by column.
    pub decided: Vec<Decided>,
    /// The columns of stored texts that [`ColumnSpec::infer_texts`] marks and
    /// that [`Kind::Infer`] read by the grammar of a file's cells.
    pub inferred_texts: Vec<usize>,
    /// The places of a CSV file that `"smart"` sampled; `None` where it sampled
    /// every row.
    pub places: Option<Places>,
    /// The inferred columns read as categorical, whose levels the columns hold.
    pub categoricals: Vec<usize>,
    /// What a report states of each column, where [`ReadOptions::profile`] asks.
    pub profiles: Vec<Profile>,
    /// The original texts of each column whose spec keeps them
    /// ([`ColumnSpec::keep_text`]), by column: the text of each cell that did not
    /// read as written, and a missing cell where the cell read as written. A cell
    /// reads as written where its text is of the column's kind, is a text of a
    /// column of text, or is empty and missing. A missing code that is not empty, a
    /// text of `recode`, a limit, a text that `"smart"` makes missing, and a text
    /// that does not read are kept.
    pub texts: Vec<(usize, TextColumn)>,
    /// The columns declared `sensitive` whose texts [`ColumnsRead::withhold()`]
    /// removed.
    pub sensitive: Vec<usize>,
    /// What the read states of the columns that the file marks as factors, by column.
    pub factors: Vec<(usize, FactorNote)>,
}

/// Why [`Csv::read()`], `Parquet::read()`, or [`read_stored()`] gives no columns.
#[derive(Debug, Clone)]
#[non_exhaustive]
pub enum ReadError {
    /// The text does not split into cells.
    Malformed(Malformed),
    /// The Parquet file, or a column of it, does not read, or its memory was
    /// refused.
    #[cfg(feature = "parquet")]
    Parquet(crate::parquet::ParquetError),
    /// An argument that does not apply to its column, which ends the read before
    /// its first cell ([`crate::records::read_refusal()`] words it).
    Argument(Refusal),
    /// An allocation of a column that the allocator refused, which a host raises
    /// as the refusal `read_memory` ([`crate::memory::ReadMemory::refused()`]).
    Memory(MemoryRefusal),
    /// A cell or a line did not read.
    Incomplete(Incomplete),
}

impl ReadError {
    /// `(error) -> columns`: what an incomplete read holds
    /// ([`Incomplete::into_columns()`]), for a host that reports what did not
    /// read; the error itself where it is another one.
    pub fn into_columns(self) -> Result<ColumnsRead, ReadError> {
        match self {
            ReadError::Incomplete(e) => Ok(e.into_columns()),
            e => Err(e),
        }
    }
}

impl fmt::Display for ReadError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            ReadError::Malformed(e) => e.fmt(f),
            #[cfg(feature = "parquet")]
            ReadError::Parquet(e) => e.fmt(f),
            ReadError::Argument(_) => f.write_str("an argument of a column does not apply to it"),
            ReadError::Memory(_) => f.write_str("the memory for the columns was refused"),
            ReadError::Incomplete(e) => e.fmt(f),
        }
    }
}

impl std::error::Error for ReadError {}

impl From<Malformed> for ReadError {
    fn from(e: Malformed) -> Self {
        ReadError::Malformed(e)
    }
}

impl From<MemoryRefusal> for ReadError {
    fn from(e: MemoryRefusal) -> Self {
        ReadError::Memory(e)
    }
}

/// A read that lacks a cell or a line: what did not read, and the columns with a
/// missing cell in place of each cell that did not read, and without the lines of
/// another width, which [`Incomplete::into_columns()`] gives.
#[derive(Debug, Clone)]
pub struct Incomplete(Box<ColumnsRead>);

impl Incomplete {
    /// `(incomplete read) -> texts`: the texts that did not read, by column, and by
    /// their first rows.
    pub fn unread(&self) -> &[Unread] {
        &self.0.unread
    }

    /// `(incomplete read) -> cells`: the first cells that did not read of each
    /// column, by column and row.
    pub fn unread_cells(&self) -> &[UnreadCell] {
        &self.0.unread_cells
    }

    /// `(incomplete read) -> (lines, count)`: the first lines of another number of
    /// cells than the header, and the number of all of them.
    pub fn other_widths(&self) -> (&[Width], u64) {
        (&self.0.widths, self.0.other_widths)
    }

    /// `(incomplete read) -> columns`: what was read, beside what was not, for a
    /// caller that accepts the loss or reports it.
    pub fn into_columns(self) -> ColumnsRead {
        *self.0
    }
}

/// What the read lacks, which quotes no text of the data.
impl fmt::Display for Incomplete {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        use rtemis_r8::message::pluralize;
        let (_, lines) = self.other_widths();
        if lines > 0 {
            let lines = pluralize(lines, "line", "lines");
            return write!(f, "{lines} of another number of cells than the header");
        }
        let cells = self.unread().iter().map(|u| u.cells).sum();
        write!(f, "{} did not read", pluralize(cells, "cell", "cells"))
    }
}

impl std::error::Error for Incomplete {}

/// A column of the table that a read gives.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[non_exhaustive]
pub enum Placed {
    /// The column of the header at this place.
    Column(usize),
    /// The original texts of the column of the header at this place
    /// ([`ColumnsRead::texts`]).
    Texts(usize),
}

impl ColumnsRead {
    /// Whether every line and every cell read: no line has another width, and no
    /// text did not read. The columns of a read that is no error are complete.
    pub fn is_complete(&self) -> bool {
        self.other_widths == 0 && self.unread.is_empty()
    }

    /// The read, where it is complete, and otherwise the error that holds it.
    pub(crate) fn whole(self) -> Result<ColumnsRead, ReadError> {
        if self.is_complete() {
            Ok(self)
        } else {
            Err(ReadError::Incomplete(Incomplete(Box::new(self))))
        }
    }

    /// `(&mut self, specs, hidden)`: removes the texts of the data from what
    /// the read states of a column that `specs` marks `sensitive`, and of every
    /// column where `hidden`, as `options(r8.show_values = FALSE)` asks, so
    /// that each message, error, and report worded from the read holds none.
    /// The texts of such a column that do not read become one entry of
    /// `unread`, and those that `"smart"` read as missing, or as limits, one
    /// entry of `replaced` for each reason: without its text, with the sum of
    /// the cells and the first rows. A text that the caller gave, a missing
    /// code or a text of [`ColumnSpec::recode`], stays.
    pub fn withhold(&mut self, specs: &[ColumnSpec], hidden: bool) {
        self.sensitive = (0..specs.len()).filter(|&k| specs[k].sensitive).collect();
        if !hidden && self.sensitive.is_empty() {
            return;
        }
        let withheld = |k: usize| hidden || specs[k].sensitive;
        // The entries of a column follow one another.
        let mut unread: Vec<Unread> = Vec::new();
        for mut u in std::mem::take(&mut self.unread) {
            if !withheld(u.column) {
                unread.push(u);
                continue;
            }
            match unread.last_mut().filter(|of| of.column == u.column) {
                Some(of) => {
                    of.cells += u.cells;
                    of.rows.extend(u.rows);
                    of.rows.sort_unstable();
                    of.rows.truncate(UNREAD_ROWS);
                }
                None => {
                    u.text = None;
                    unread.push(u);
                }
            }
        }
        self.unread = unread;
        for c in &mut self.unread_cells {
            if withheld(c.column) {
                c.text = None;
            }
        }
        let mut replaced: Vec<Replaced> = Vec::new();
        for mut r in std::mem::take(&mut self.replaced) {
            if withheld(r.column) && matches!(r.why, Replacement::Residue | Replacement::Limit) {
                // The first entry of a reason has its first row.
                if let Some(of) = replaced
                    .iter_mut()
                    .find(|of| of.text.is_none() && of.column == r.column && of.why == r.why)
                {
                    of.cells += r.cells;
                    continue;
                }
                r.text = None;
                r.value = None;
            }
            replaced.push(r);
        }
        self.replaced = replaced;
    }

    /// `&Replaced -> Option<Shown>`: what stands in the place of the value of a
    /// limit whose text is removed: the mark of a `sensitive` column, or the
    /// kind of the value; `None` for every other entry.
    pub fn withheld_value(&self, r: &Replaced) -> Option<Shown> {
        (r.why == Replacement::Limit && r.text.is_none()).then(|| {
            if self.sensitive.contains(&r.column) {
                Shown::Sensitive
            } else {
                Shown::Kind("a number".to_string())
            }
        })
    }

    /// The need of the host's vectors of the result in the layout `layout`,
    /// checked before they are built, with the file's text freed: a host
    /// builds them in the order of [`ColumnsRead::table_columns()`] and frees each
    /// column of the read once its vector is built, so that the need is the
    /// largest, over the columns in order, of the columns of the read not yet
    /// freed and the vectors and strings built so far. A column of text counts
    /// a string for each cell that is not missing, and a factor a string for
    /// each level ([`Layout::string()`]).
    pub fn result_need(&self, layout: Layout) -> Need {
        let rows = self.rows;
        let strings = |kind: &Kind| match kind {
            Kind::Factor { levels, .. } => levels.iter().fold(0u64, |t, l| {
                t.saturating_add(8)
                    .saturating_add(layout.string(l.len() as u64))
            }),
            _ => 0,
        };
        // Each placed column: the bytes that the read holds, and those of its
        // vector and its strings.
        let mut placed: Vec<(u64, u64, u64)> = Vec::new();
        for (k, c) in self.columns.iter().enumerate() {
            let kind = self.kind_of(k);
            let text = match c {
                OwnedColumn::Character(x) => string_bytes(x, layout),
                _ => 0,
            };
            placed.push((
                c.held_bytes(),
                core_bytes(rows, layout.cell(&kind)),
                text.saturating_add(strings(&kind)),
            ));
            if let Some(t) = self.texts_of(k) {
                placed.push((
                    t.held_bytes(),
                    core_bytes(rows, layout.cell(&Kind::Text)),
                    string_bytes(t, layout),
                ));
            }
        }
        let mut held: u64 = placed.iter().fold(0u64, |t, p| t.saturating_add(p.0));
        let (mut vectors, mut texts) = (0u64, 0u64);
        let mut peak = (held, 0u64, 0u64);
        for (read, vector, strings) in placed {
            vectors = vectors.saturating_add(vector);
            texts = texts.saturating_add(strings);
            let now = (held, vectors, texts);
            if now.0.saturating_add(now.1).saturating_add(now.2)
                > peak.0.saturating_add(peak.1).saturating_add(peak.2)
            {
                peak = now;
            }
            held = held.saturating_sub(read);
        }
        Need::default()
            .part(need::COLUMNS, peak.0)
            .part(need::VECTORS, peak.1)
            .part(need::STRINGS, peak.2)
    }

    /// The columns of the table that the read gives, in order, with their names:
    /// each column of the header, followed by the column of its original texts,
    /// named by [`text_column_name()`], where the read keeps them.
    pub fn table_columns(&self, header: &[String]) -> Vec<(String, Placed)> {
        let mut out = Vec::with_capacity(header.len() + self.texts.len());
        for (k, h) in header.iter().enumerate() {
            out.push((h.clone(), Placed::Column(k)));
            if self.texts.iter().any(|(c, _)| *c == k) {
                out.push((text_column_name(h), Placed::Texts(k)));
            }
        }
        out
    }

    /// The original texts of the column at place `k` of the header, where the read
    /// keeps them.
    pub fn texts_of(&self, k: usize) -> Option<&TextColumn> {
        self.texts.iter().find(|(c, _)| *c == k).map(|(_, t)| t)
    }

    /// The kind of the cells of the column at place `k`: a declared factor with
    /// its levels and its ordered flag; one of [`Kind::FactorOpen`] with the
    /// levels of its cells; an inferred column read as categorical, an unordered
    /// factor; and the kind of the cells otherwise.
    pub fn kind_of(&self, k: usize) -> Kind {
        Kind::of_column(&self.columns[k])
    }

    /// The place of the first column that reads as a factor of no levels
    /// ([`ColumnsRead::kind_of`]): a column of [`Kind::FactorOpen`] whose cells are
    /// all missing, or a factor that a host's vector gives without levels. A
    /// factor of no levels admits no value, and a read refuses it
    /// ([`crate::records::IoRefusal::FactorNoLevels`]).
    pub fn factor_without_levels(&self, specs: &[ColumnSpec]) -> Option<usize> {
        (0..self.columns.len()).find(|&k| {
            matches!(
                &specs[k].kind,
                Kind::Factor { .. } | Kind::FactorOpen { .. }
            ) && matches!(self.kind_of(k), Kind::Factor { levels, .. } if levels.is_empty())
        })
    }

    /// The zone that the column at place `k` states, a column of date-times: that
    /// of its spec ([`ColumnSpec::zone`]), or, for a column whose type is not
    /// declared, the zone of [`ReadOptions::zone`] where a text without an offset
    /// or a clock reading was read as an instant; `None` for an unset zone, and
    /// for a column of another kind.
    pub fn zone_of(&self, k: usize) -> Option<&str> {
        match &self.columns[k] {
            OwnedColumn::DateTime(x) => x.zone(),
            _ => None,
        }
    }

    /// The R8 type of the column at place `k`, the narrowest type
    /// of R8 that holds every cell, as a report states it. A logical, an integer,
    /// a double, a text, or a date; a date-time of the zone of
    /// [`ColumnsRead::zone_of`]; a civil date-time; a factor of its levels, in
    /// order, with its ordered flag, or the open factor where it has no level;
    /// each within an option where a cell is missing.
    pub fn column_type(&self, k: usize) -> FieldType {
        let cells = &self.columns[k];
        let base = match self.kind_of(k) {
            Kind::Logical => FieldType::Logical,
            Kind::Integer => FieldType::Integer(Default::default()),
            Kind::Double => FieldType::Double(Default::default()),
            Kind::Date => FieldType::Date,
            Kind::DateTime => FieldType::Posixct {
                zone: self.zone_of(k).map(Into::into),
                round_to_microsecond: false,
            },
            Kind::Civil => FieldType::CivilDatetime,
            Kind::Factor { levels, ordered } => rtemis_r8::ir::build::factor_of(
                levels.into_iter().map(String::into_boxed_str).collect(),
                ordered,
                false,
            )
            .unwrap_or(FieldType::FactorOpen {
                ordered,
                missing: false,
            }),
            Kind::FactorOpen { ordered } => FieldType::FactorOpen {
                ordered,
                missing: false,
            },
            Kind::Text | Kind::Infer | Kind::Smart => FieldType::Character(Default::default()),
        };
        rtemis_r8::ir::build::with_missing(base, any_missing(cells))
    }
}

/// The typed values that a missing code reads as, parsed once at the start
/// of a read by the grammar of inference ([`crate::text`]), so that a typed
/// cell of a Parquet file is compared by value: the code `-99` and the code
/// `-99.0` each make the whole number -99 and the double -99 missing, and
/// `false` the logical false. A code that reads as no typed value, such as
/// `NA` or `.`, matches no typed cell, and costs the read of a typed cell
/// nothing.
#[derive(Debug, Clone, Copy, PartialEq)]
struct TypedCode {
    logical: Option<bool>,
    /// The number, for a double: `NaN` and the infinite values included.
    number: Option<f64>,
    /// The number, for a whole number: digits within `i64`, or a double that
    /// is whole and within 2^53.
    whole: Option<i64>,
    /// The days since 1970-01-01.
    date: Option<i32>,
    /// The microseconds since 1970-01-01T00:00:00Z, of a date-time with an
    /// offset.
    instant: Option<i64>,
    /// The microseconds of a civil date-time, without an offset.
    clock: Option<i64>,
}

impl TypedCode {
    /// The typed values that the code `c` reads as, or `None` for a code that
    /// reads as none.
    fn of(c: &str) -> Option<TypedCode> {
        let number = text::double(c, false);
        let digits = c.strip_prefix('-').unwrap_or(c);
        let whole = if !digits.is_empty() && digits.bytes().all(|b| b.is_ascii_digit()) {
            c.parse::<i64>().ok()
        } else {
            number
                .filter(|v| v.fract() == 0.0 && v.abs() <= 9_007_199_254_740_992.0)
                .map(|v| v as i64)
        };
        let t = TypedCode {
            logical: text::logical(c),
            number,
            whole,
            date: text::date(c),
            instant: text::instant(c),
            clock: text::reading(c),
        };
        (t != TypedCode {
            logical: None,
            number: None,
            whole: None,
            date: None,
            instant: None,
            clock: None,
        })
        .then_some(t)
    }

    /// Whether the typed cell `s` is a value that the code reads as; a `NaN`
    /// cell is the code `NaN`.
    fn matches(&self, s: &Stored<'_>) -> bool {
        match s {
            Stored::Logical(b) => self.logical == Some(*b),
            Stored::Integer(i) => self.whole == Some(*i),
            Stored::Double(d) => self
                .number
                .is_some_and(|v| v == *d || (v.is_nan() && d.is_nan())),
            Stored::Date(d) => self.date == Some(*d),
            Stored::DateTime(m) => self.instant == Some(*m),
            Stored::Clock(m) => self.clock == Some(*m),
            Stored::Missing | Stored::Text { .. } => false,
        }
    }
}

/// A column while it is read.
struct Reading<'s> {
    spec: &'s ColumnSpec,
    /// The zone of the date-times without an offset ([`ReadOptions::zone`]).
    zone: Option<&'s Zone>,
    /// The zone in which a stored instant reads as a date
    /// ([`ColumnSpec::date_zone`]), resolved for a column of dates.
    date_zone: Option<Zone>,
    /// Whether a text without an offset or a clock reading was read as an
    /// instant.
    clocked: bool,
    /// The factors of the limits that the column reads.
    limits_read: Limits,
    /// Whether a missing code makes a quoted cell missing ([`ReadOptions::missing_if_quoted`]).
    missing_if_quoted: bool,
    /// Whether the file has nulls of its own ([`ReadOptions::has_nulls`]).
    has_nulls: bool,
    cells: ColumnBuilder,
    levels: HashMap<&'s str, i32>,
    /// The length of the longest text of a missing cell.
    longest_missing: usize,
    /// The missing codes that read as a typed value, each with its place in
    /// the order of `missing` and then `missing_here`, those of `missing_here`
    /// first ([`TypedCode`]).
    typed_codes: Vec<(usize, TypedCode)>,
    /// Whether the kind of the column is that of its stored cells.
    typed: bool,
    /// Whether a cell was read that is not missing.
    seen: bool,
    /// Whether a missing cell was a quoted one that is a text in a column of text
    /// ([`Reading::stays_text()`]).
    quoted: bool,
    /// Whether the column is read again as text.
    again: bool,
    /// Whether the column is read in this pass.
    active: bool,
    unread: HashMap<String, (u64, Vec<u64>)>,
    unread_cells: Vec<(u64, String)>,
    more: (u64, Vec<u64>),
    recoded: Vec<u64>,
    /// The first row of each text of `recode` that was read.
    recoded_first: Vec<u64>,
    /// The cells and the first row of each missing code that is not empty, in the
    /// order of `missing` and then `missing_here`.
    codes: Vec<(u64, u64)>,
    /// The texts without a digit that `"smart"` read as missing, with their cells
    /// and first row.
    residues: HashMap<String, (u64, u64)>,
    /// The limits read, with their values, cells, and first row.
    limits: HashMap<String, (Scalar, u64, u64)>,
    /// Whether the samples decided the kind, so that the rules of `"smart"` read
    /// the cells that do not fit.
    smart: bool,
    /// The sampled cells that are not missing, and those that fit, where the
    /// samples decided the kind, and whether a sampled cell marks identifiers.
    decided: Option<(u64, u64, bool)>,
    /// The cells that are not missing, and those that fit, under `"smart"`.
    considered: u64,
    fits: u64,
    /// Whether a cell marks a column of identifiers.
    marked: bool,
    /// Whether the rules of `"smart"` read the column again as text.
    smart_again: bool,
    /// Whether the column keeps the kind of its stored cells.
    kept: bool,
    /// The original texts of the cells that did not read as written, where the
    /// spec keeps them.
    texts: Option<TextBuilder>,
    /// The bound of the rows, from which each column is reserved.
    rows: usize,
    /// The rows that the read keeps, where the column reads others too, on which its
    /// kind depends. What the read states of its cells leaves the others out, and so
    /// does the column once it has its kind.
    of_rows: Option<&'s RowsKept>,
    /// Whether the cell that is read is of a row that the read leaves out, where the
    /// column holds the rows kept alone ([`one_pass`]).
    leaves_out: bool,
    /// Whether the column stores every cell in the read of [`one_pass`], and gives the rows
    /// kept once it has its kind.
    takes_every: bool,
    /// An allocation that the allocator refused, which ends the read.
    failed: Option<MemoryRefusal>,
}

/// What the stored cells of a column are, as far as they are read.
#[derive(Clone, Copy, PartialEq)]
enum Seen {
    Logical,
    /// Whole numbers, and whether all are integers and all within 2^53.
    Integer(bool, bool),
    Double,
    Date,
    DateTime,
    /// Clock readings, and whether the read has no zone or its zone shows
    /// each once.
    Clock(bool),
    Text,
}

impl<'s> Reading<'s> {
    /// The column of `spec`, its cells reserved for `rows` rows; the refusal of
    /// an allocation that the allocator refuses.
    fn new(
        spec: &'s ColumnSpec,
        options: &'s ReadOptions,
        rows: usize,
    ) -> Result<Reading<'s>, MemoryRefusal> {
        let zone = options.zone.as_ref();
        let levels = match &spec.kind {
            Kind::Factor { levels, .. } => levels
                .iter()
                .zip(1..)
                .map(|(l, k)| (l.as_str(), k))
                .collect(),
            _ => HashMap::new(),
        };
        let codes = || spec.missing.iter().chain(&spec.missing_here);
        Ok(Reading {
            spec,
            zone,
            date_zone: match &spec.kind {
                Kind::Date => (spec.date_zone.as_deref()).and_then(|z| Zone::from_name(z).ok()),
                _ => None,
            },
            clocked: false,
            limits_read: spec.effective_limits(),
            missing_if_quoted: options.missing_if_quoted,
            has_nulls: options.has_nulls,
            cells: ColumnBuilder::with_rows(&spec.kind, rows)?,
            levels,
            longest_missing: codes().map(String::len).max().unwrap_or(0),
            typed_codes: {
                let here = spec.missing.len();
                let own = spec
                    .missing_here
                    .iter()
                    .enumerate()
                    .map(|(k, c)| (here + k, c));
                own.chain(spec.missing.iter().enumerate())
                    .filter_map(|(k, c)| TypedCode::of(c).map(|t| (k, t)))
                    .collect()
            },
            typed: false,
            seen: false,
            quoted: false,
            again: false,
            active: true,
            unread: HashMap::new(),
            unread_cells: Vec::new(),
            more: (0, Vec::new()),
            recoded: vec![0; spec.recode.len()],
            recoded_first: vec![u64::MAX; spec.recode.len()],
            codes: vec![(0, u64::MAX); spec.missing.len() + spec.missing_here.len()],
            residues: HashMap::new(),
            limits: HashMap::new(),
            smart: false,
            decided: None,
            considered: 0,
            fits: 0,
            marked: false,
            smart_again: false,
            kept: false,
            texts: match spec.keep_text {
                true => Some(TextBuilder::with_capacity(rows, need::COLUMNS)?),
                false => None,
            },
            rows,
            of_rows: None,
            leaves_out: false,
            takes_every: false,
            failed: None,
        })
    }

    /// [`Reading::new()`] of a column whose spec has the kind of `decision`, where samples
    /// decided it.
    fn decided(
        spec: &'s ColumnSpec,
        decision: &Option<(Kind, u64, u64, bool)>,
        options: &'s ReadOptions,
        rows: usize,
    ) -> Result<Reading<'s>, MemoryRefusal> {
        let mut c = Reading::new(spec, options, rows)?;
        if let Some((_, sampled, fits, marked)) = decision {
            c.set_decided(*sampled, *fits, *marked);
        }
        Ok(c)
    }

    /// Ends the read of the column at an allocation that the allocator
    /// refused.
    fn fail(&mut self, e: MemoryRefusal) {
        self.failed.get_or_insert(e);
        self.active = false;
    }

    /// Whether the read keeps the row `row`, whose cell it then states.
    #[inline]
    fn is_kept(&self, row: u64) -> bool {
        !self.leaves_out && self.of_rows.is_none_or(|kept| kept.holds(row))
    }

    /// The zone that a column of instants states: its own, or, where no type declares it,
    /// the one in which it read a text without an offset.
    fn stated_zone(&self) -> Option<&'s str> {
        let clock = self.zone.filter(|_| self.clocked && !self.spec.declared);
        self.spec.zone.as_deref().or(clock.map(Zone::name))
    }

    /// The column whose kind the samples decided: `sampled` cells, of which `fits`
    /// fit it.
    fn set_decided(&mut self, sampled: u64, fits: u64, identifiers: bool) {
        self.decided = Some((sampled, fits, identifiers));
        self.smart = !matches!(self.spec.kind, Kind::Infer | Kind::Text);
    }

    /// Whether the cell `t`, a string of [`ColumnSpec::missing`], is a text in a column of
    /// text: it is quoted, and [`ReadOptions::missing_if_quoted`] is false.
    fn stays_text(&self, t: &str, quoted: bool) -> bool {
        !self.missing_if_quoted && quoted && (!self.has_nulls || t.is_empty() || t == "NA")
    }

    /// The place of the missing code that `t` is, in the order of `missing` and
    /// then `missing_here`.
    fn missing_code(&self, t: &str, quoted: bool) -> Option<usize> {
        if t.len() > self.longest_missing {
            return None;
        }
        if let Some(k) = self.spec.missing_here.iter().position(|m| m == t) {
            return Some(self.spec.missing.len() + k);
        }
        let text = matches!(
            self.cells,
            ColumnBuilder::Character(_) | ColumnBuilder::Factor { .. }
        );
        if text && self.stays_text(t, quoted) {
            return None;
        }
        self.spec.missing.iter().position(|m| m == t)
    }

    fn missing(&self, t: &str, quoted: bool) -> bool {
        self.missing_code(t, quoted).is_some()
    }

    /// Reads the column again as text, from its first cell.
    fn restart_as_text(&mut self) {
        self.cells = ColumnBuilder::Character(TextBuilder::default());
        match TextBuilder::with_capacity(self.rows, need::COLUMNS) {
            Ok(t) => self.cells = ColumnBuilder::Character(t),
            Err(e) => self.fail(e),
        }
        self.clocked = false;
        self.smart = false;
        self.unread.clear();
        self.unread_cells.clear();
        self.more = (0, Vec::new());
        self.recoded.fill(0);
        self.recoded_first.fill(u64::MAX);
        self.codes.fill((0, u64::MAX));
        self.residues.clear();
        self.limits.clear();
        if self.texts.is_some() {
            self.texts = Some(TextBuilder::default());
            match TextBuilder::with_capacity(self.rows, need::COLUMNS) {
                Ok(t) => self.texts = Some(t),
                Err(e) => self.fail(e),
            }
        }
    }

    /// Keeps the text `t` of a cell that did not read as written, and a missing
    /// cell for one that did, where the spec keeps the texts. Every cell of a
    /// read passes the test, so that the writes stand in a function of their own.
    #[inline]
    fn keep(&mut self, written: bool, t: &str) {
        if let Some(texts) = &mut self.texts {
            keep_text(texts, written, t);
        }
    }

    /// Whether the rules of `"smart"` read the column again as text: a cell marks
    /// identifiers, or fewer than 90% of its cells fit.
    fn smart_fails(&self) -> bool {
        self.smart && (self.marked || self.fits * 10 < self.considered * 9)
    }

    /// Whether a stored cell is missing: a null, the text of a missing code,
    /// or a typed value that a missing code reads as ([`TypedCode`]).
    fn is_stored_missing(&self, s: &Stored<'_>) -> bool {
        match s {
            Stored::Missing => true,
            Stored::Text { text, quoted } => self.missing(text, *quoted),
            _ => self.typed_code(s).is_some(),
        }
    }

    /// The place of the missing code that reads as the typed value `s`, in
    /// the order of `missing` and then `missing_here`, a code of
    /// `missing_here` first.
    fn typed_code(&self, s: &Stored<'_>) -> Option<usize> {
        self.typed_codes
            .iter()
            .find(|(_, t)| t.matches(s))
            .map(|(k, _)| *k)
    }

    #[inline]
    fn cell(&mut self, c: &Cell<'_>, row: u64, limit: usize) {
        self.text_cell(&c.text(), c.quoted, row, limit);
    }

    fn text_cell(&mut self, t: &str, quoted: bool, row: u64, limit: usize) {
        let written = self.read_text(t, quoted, row, limit);
        self.keep(written, t);
    }

    /// Reads the text of a cell; `true` where it reads as written. Each cell of a read
    /// passes here, so that the caller holds the code.
    #[inline(always)]
    fn read_text(&mut self, t: &str, quoted: bool, row: u64, limit: usize) -> bool {
        if let Some(code) = self.missing_code(t, quoted) {
            self.quoted |=
                self.stays_text(t, quoted) && !self.spec.missing_here.iter().any(|m| m == t);
            if !t.is_empty() {
                self.count_code(code, row);
            }
            self.cells.push_missing();
            return t.is_empty();
        }
        if let Some(k) = self.spec.recode.iter().position(|(from, _)| *from == *t) {
            let v = &self.spec.recode[k].1;
            if self.smart && matches!(v, Scalar::Double(_)) {
                self.widen_to_double();
            }
            if self.cells.push_scalar(v, &self.levels) {
                self.count_recoded(k, row);
                self.considered += 1;
                self.fits += 1;
                return false;
            }
        }
        if self.smart {
            return self.smart_cell(t, row, limit);
        }
        if self.typed
            || self.spec.kind != Kind::Infer
            || matches!(self.cells, ColumnBuilder::Character(_))
        {
            if self
                .cells
                .push(t, true, &self.levels, self.zone, &mut self.clocked)
            {
                return true;
            }
            if !self.limit_cell(t, row) {
                self.cells.push_missing();
                self.unreadable(t, row, limit);
            }
            return false;
        }
        self.inferred_cell(t);
        true
    }

    /// Reads a cell of a column whose kind the samples decided: one that fits; an
    /// integer that meets a fraction, which makes the column double; a limit; a
    /// number that marks identifiers, which makes the column text; a text without a
    /// digit, which is missing; and a text with a digit, which does not read.
    /// `true` where the cell reads as written.
    fn smart_cell(&mut self, t: &str, row: u64, limit: usize) -> bool {
        self.considered += 1;
        if self
            .cells
            .push(t, false, &self.levels, self.zone, &mut self.clocked)
        {
            self.fits += 1;
            return true;
        }
        let s = text::trim(t);
        if matches!(self.cells, ColumnBuilder::Integer(_)) && text::double(s, false).is_some() {
            self.widen_to_double();
            self.cells
                .push(t, false, &self.levels, self.zone, &mut self.clocked);
            self.fits += 1;
            return true;
        }
        let numbers = matches!(
            self.cells,
            ColumnBuilder::Integer(_) | ColumnBuilder::Double(_)
        );
        if numbers && text::limit(s).is_some() {
            self.fits += 1;
            if self.limit_cell(t, row) {
                return false;
            }
        } else if numbers && text::marks_identifier(s) {
            self.marked = true;
            self.cells.push_missing();
            return false;
        } else if !text::has_digit(t) {
            if self.is_kept(row) {
                let e = self.residues.entry(t.to_string()).or_insert((0, row));
                e.0 += 1;
            }
            self.cells.push_missing();
            return false;
        }
        self.cells.push_missing();
        self.unreadable(t, row, limit);
        false
    }

    /// Reads a limit in a column of numbers as its number times its side's factor;
    /// `false` where the text is no limit, its number is negative, its side has no
    /// factor, or its value is no integer of a declared integer column. A factor
    /// other than 1 moves a negative number to the other side of its limit (`<-5`
    /// times 0.5 is -2.5), so such a limit does not read
    /// ([`negative_limit()`]).
    fn limit_cell(&mut self, t: &str, row: u64) -> bool {
        if !matches!(
            self.cells,
            ColumnBuilder::Integer(_) | ColumnBuilder::Double(_)
        ) {
            return false;
        }
        let Some((side, v)) = text::limit(text::trim(t)).filter(|(_, v)| *v >= 0.0) else {
            return false;
        };
        let factor = match side {
            Side::Below => self.limits_read.below,
            Side::Above => self.limits_read.above,
        };
        let Some(f) = factor else {
            return false;
        };
        let value = v * f;
        let whole = value.fract() == 0.0 && value.abs() <= f64::from(i32::MAX);
        if matches!(self.cells, ColumnBuilder::Integer(_)) && !whole {
            if !self.smart {
                return false;
            }
            self.widen_to_double();
        }
        let scalar = match &mut self.cells {
            ColumnBuilder::Integer(x) => {
                x.push(value as i32);
                Scalar::Integer(value as i32)
            }
            ColumnBuilder::Double(x) => {
                x.push(value);
                Scalar::Double(value)
            }
            _ => return false,
        };
        if self.is_kept(row) {
            let e = self.limits.entry(t.to_string()).or_insert((scalar, 0, row));
            e.1 += 1;
        }
        true
    }

    /// Makes a column of integers one of doubles, with the cells read so far,
    /// reserved for the bound of the rows.
    fn widen_to_double(&mut self) {
        if let ColumnBuilder::Integer(x) = &self.cells {
            let mut d: Vec<f64> = match try_with_capacity(self.rows.max(x.len()), need::COLUMNS) {
                Ok(d) => d,
                Err(e) => return self.fail(e),
            };
            d.extend(x.iter().map(|&v| match v {
                MISSING_INTEGER => missing_double(),
                v => f64::from(v),
            }));
            self.cells = ColumnBuilder::Double(d);
        }
    }

    /// Counts the cell at `row`, which holds the missing code at `code`.
    fn count_code(&mut self, code: usize, row: u64) {
        if self.is_kept(row) {
            let c = &mut self.codes[code];
            c.0 += 1;
            c.1 = c.1.min(row);
        }
    }

    /// Counts the cell at `row`, which holds the text at `k` of `recode`.
    fn count_recoded(&mut self, k: usize, row: u64) {
        if self.is_kept(row) {
            self.recoded[k] += 1;
            self.recoded_first[k] = self.recoded_first[k].min(row);
        }
    }

    /// Reads a stored cell. A typed value that is not of the column's kind exactly is
    /// read by its text, as `recode` names it, or does not read.
    fn stored_cell(&mut self, s: &Stored<'_>, row: u64, limit: usize) {
        match s {
            Stored::Missing => {
                self.cells.push_missing();
                return self.keep(true, "");
            }
            Stored::Text { text, quoted } => return self.text_cell(text, *quoted, row, limit),
            _ => {}
        }
        if let Some(code) = self.typed_code(s) {
            self.count_code(code, row);
            self.cells.push_missing();
            return self.keep(false, &s.text().unwrap_or_default());
        }
        if self.cells.push_stored(
            s,
            &self.levels,
            self.zone,
            self.date_zone.as_ref(),
            &mut self.clocked,
        ) {
            return self.keep(true, "");
        }
        let t = s.text().unwrap_or_default();
        if let Some(k) = self.spec.recode.iter().position(|(from, _)| *from == *t)
            && self.cells.push_scalar(&self.spec.recode[k].1, &self.levels)
        {
            self.count_recoded(k, row);
            return self.keep(false, &t);
        }
        self.cells.push_missing();
        self.unreadable(&t, row, limit);
        self.keep(false, &t);
    }

    /// Gives an inferred column the kind of its stored cells: logical, integer,
    /// double, date, or date-time where every cell that is not missing has it, an
    /// integer within 2^53 a double, and a date-time or a clock reading in the
    /// range of its type, and text otherwise. Clock readings are civil
    /// date-times where the read has no zone ([`ReadOptions::zone`]), and
    /// date-times where the zone shows each once. A column without such a cell
    /// has the kind `empty`, a civil date-time read as a date-time where the read
    /// has a zone. A column of stored texts that reads them by the grammar of a
    /// file's cells does not call it, since it reads a column of text as its
    /// stored kind ([`read_stored()`]).
    fn infer<'c>(&mut self, cells: impl Iterator<Item = Stored<'c>>, empty: &Kind) {
        if self.spec.kind != Kind::Infer {
            return;
        }
        self.typed = true;
        let mut seen: Option<Seen> = None;
        for s in cells {
            if self.is_stored_missing(&s) {
                continue;
            }
            let now = match &s {
                Stored::Missing => continue,
                Stored::Text { .. } => Seen::Text,
                Stored::Logical(_) => Seen::Logical,
                Stored::Integer(v) => {
                    Seen::Integer(in_domain(*v), v.unsigned_abs() <= WHOLE as u64)
                }
                Stored::Double(_) => Seen::Double,
                Stored::Date(_) => Seen::Date,
                // A date-time outside the range of its type makes the column
                // text, as it does in a delimited file.
                Stored::DateTime(m) if text::in_range(*m) => Seen::DateTime,
                Stored::DateTime(_) => Seen::Text,
                Stored::Clock(m) if !text::in_range(*m) => Seen::Text,
                Stored::Clock(m) => Seen::Clock(self.zone.is_none_or(|z| z.instant(*m).is_ok())),
            };
            seen = Some(match (seen, now) {
                (None, now) => now,
                (Some(Seen::Integer(a, b)), Seen::Integer(c, d)) => Seen::Integer(a && c, b && d),
                (Some(Seen::Clock(a)), Seen::Clock(b)) => Seen::Clock(a && b),
                (Some(was), now) if was == now => now,
                _ => Seen::Text,
            });
            if seen == Some(Seen::Text) {
                break;
            }
        }
        let civil = self.zone.is_none();
        let kind = match seen {
            None if *empty == Kind::Civil && !civil => Kind::DateTime,
            None => empty.clone(),
            Some(Seen::Logical) => Kind::Logical,
            Some(Seen::Integer(true, _)) => Kind::Integer,
            Some(Seen::Integer(false, true) | Seen::Double) => Kind::Double,
            Some(Seen::Date) => Kind::Date,
            Some(Seen::Clock(true)) if civil => Kind::Civil,
            Some(Seen::DateTime | Seen::Clock(true)) => Kind::DateTime,
            Some(Seen::Integer(false, false) | Seen::Clock(false) | Seen::Text) => Kind::Text,
        };
        self.cells = ColumnBuilder::Logical(Vec::new());
        match ColumnBuilder::with_rows(&kind, self.rows) {
            Ok(c) => self.cells = c,
            Err(e) => self.fail(e),
        }
    }

    /// Reads a cell of a column whose kind is inferred: the first kind of those in
    /// order that the cells read so far have, too.
    fn inferred_cell(&mut self, t: &str) {
        while !self
            .cells
            .push(t, false, &self.levels, self.zone, &mut self.clocked)
        {
            let Some(kind) = self.cells.wider(self.zone.is_none()) else {
                return;
            };
            // The doubles are the integers that were read; the texts of other
            // cells that were read are read again.
            let doubles = matches!(self.cells, ColumnBuilder::Integer(_))
                && text::double(text::trim(t), false).is_some();
            if (self.seen && !doubles) || (!self.seen && self.quoted && kind == Kind::Text) {
                self.again = true;
                self.active = false;
                return;
            }
            let rows = self.rows.max(self.cells.len());
            let mut wider = match ColumnBuilder::with_rows(&kind, rows) {
                Ok(c) => c,
                Err(e) => return self.fail(e),
            };
            match (&self.cells, &mut wider) {
                (ColumnBuilder::Integer(x), ColumnBuilder::Double(d)) if self.seen => {
                    d.extend(x.iter().map(|&v| match v {
                        MISSING_INTEGER => missing_double(),
                        v => f64::from(v),
                    }));
                }
                _ => {
                    for _ in 0..self.cells.len() {
                        wider.push_missing();
                    }
                }
            }
            self.cells = wider;
            // A column of text takes no cell of a row left out.
            if self.leaves_out && !self.takes_every && kind == Kind::Text {
                break;
            }
        }
        self.seen = true;
    }

    fn unreadable(&mut self, t: &str, row: u64, limit: usize) {
        if !self.is_kept(row) {
            return;
        }
        if self.unread_cells.len() < limit {
            self.unread_cells.push((row, t.to_string()));
        }
        let full = self.unread.len() == UNREAD_TEXTS;
        let of = match self.unread.get_mut(t) {
            Some(of) => of,
            None if full => &mut self.more,
            None => self.unread.entry(t.to_string()).or_default(),
        };
        of.0 += 1;
        if of.1.len() < UNREAD_ROWS {
            of.1.push(row);
        }
    }
}

/// The column of `cells`, whose date-times state the zone `zone`.
fn finished(mut cells: ColumnBuilder, zone: Option<&str>) -> Result<OwnedColumn, MemoryRefusal> {
    if let ColumnBuilder::DateTime { zone: stated, .. } = &mut cells {
        *stated = zone.map(Into::into);
    }
    // `ColumnSpec::refused_argument()` holds the zone and the levels to
    // what the column takes.
    cells.finish().map_err(|e| match e.into() {
        TableError::Memory(e) => e,
        e => panic!("a zone and levels checked before the read: {e:?}"),
    })
}

/// Adds the columns that were read to `out`, as [`finish_column()`] does each.
fn finish(
    columns: Vec<Reading<'_>>,
    options: &ReadOptions,
    out: &mut ColumnsRead,
) -> Result<(), MemoryRefusal> {
    let mut columns = columns.into_iter().enumerate();
    columns.try_for_each(|(k, c)| finish_column(k, c, options, out))
}

/// Adds the column `k` that was read to `out`, with its texts that do not read and
/// those that were recoded.
fn finish_column(
    k: usize,
    c: Reading<'_>,
    options: &ReadOptions,
    out: &mut ColumnsRead,
) -> Result<(), MemoryRefusal> {
    let categoricals = options.categoricals;
    let zone = c.stated_zone();
    let mut of: Vec<Unread> = c
        .unread
        .into_iter()
        .map(|(t, (cells, rows))| Unread {
            column: k,
            text: Some(t),
            cells,
            rows,
        })
        .collect();
    of.sort_by(|a, b| (&a.rows, &a.text).cmp(&(&b.rows, &b.text)));
    out.unread.extend(of);
    if c.more.0 > 0 {
        out.unread.push(Unread {
            column: k,
            text: None,
            cells: c.more.0,
            rows: c.more.1,
        });
    }
    out.unread_cells
        .extend(c.unread_cells.into_iter().map(|(row, text)| UnreadCell {
            column: k,
            row,
            text: Some(text),
        }));
    out.recoded.extend(
        c.recoded
            .iter()
            .copied()
            .enumerate()
            .map(|(text, cells)| Recoded {
                column: k,
                text,
                cells,
            }),
    );
    let mut replaced: Vec<Replaced> = Vec::new();
    let codes = c.spec.missing.iter().chain(&c.spec.missing_here);
    for (t, &(cells, first_row)) in codes.zip(&c.codes) {
        if cells > 0 && !replaced.iter().any(|r| r.text.as_ref() == Some(t)) {
            replaced.push(Replaced {
                column: k,
                text: Some(t.clone()),
                value: None,
                cells,
                first_row,
                why: Replacement::Missing,
            });
        }
    }
    for (t, (cells, first_row)) in c.residues {
        replaced.push(Replaced {
            column: k,
            text: Some(t),
            value: None,
            cells,
            first_row,
            why: Replacement::Residue,
        });
    }
    for (t, (value, cells, first_row)) in c.limits {
        replaced.push(Replaced {
            column: k,
            text: Some(t),
            value: Some(value),
            cells,
            first_row,
            why: Replacement::Limit,
        });
    }
    for (((t, v), &cells), &first_row) in c.spec.recode.iter().zip(&c.recoded).zip(&c.recoded_first)
    {
        if cells > 0 {
            replaced.push(Replaced {
                column: k,
                text: Some(t.clone()),
                value: Some(v.clone()),
                cells,
                first_row,
                why: Replacement::Recoded,
            });
        }
    }
    replaced.sort_by(|a, b| (a.first_row, &a.text).cmp(&(b.first_row, &b.text)));
    out.replaced.extend(replaced);
    let mut cells = finished(c.cells, zone)?;
    let mut factor = false;
    if (c.spec.kind == Kind::Infer || c.decided.is_some())
        && !c.kept
        && let Some(categories) = categorical(&cells, categoricals)
    {
        cells = categories;
        out.categoricals.push(k);
        factor = true;
    }
    // A column of an open factor takes the distinct texts of its cells as
    // its levels, in code-point order.
    if let Kind::FactorOpen { ordered } = c.spec.kind
        && let OwnedColumn::Character(x) = &cells
    {
        cells = factor_of_texts(x, ordered);
    }
    // The column has its kind and its levels from every cell, and gives the rows kept.
    let taken = c.of_rows.map(RowsKept::places);
    if let Some(rows) = taken {
        cells = cells_of_rows(&cells, rows)?;
    }
    if options.profile {
        let how = if c.spec.declared {
            TypeBasis::Declared
        } else if c.kept {
            TypeBasis::Kept
        } else {
            let how = match c.decided {
                Some(_) if c.smart_again => TypeBasis::TextAgain,
                Some((_, _, identifiers)) if identifiers || c.marked => TypeBasis::Identifiers,
                Some((sampled, _, _)) if sampled < 10 => TypeBasis::FewCells,
                _ => TypeBasis::Inferred,
            };
            if factor && matches!(how, TypeBasis::Inferred | TypeBasis::FewCells) {
                TypeBasis::FewValues
            } else {
                how
            }
        };
        let (missing, distinct) = counts(&cells);
        out.profiles.push(Profile {
            type_basis: how,
            missing,
            distinct,
            fits: (c.decided.is_some() && c.considered > 0)
                .then(|| c.fits as f64 / c.considered as f64),
        });
    }
    if let Some((sampled, sample_fits, identifiers)) = c.decided {
        out.decided.push(Decided {
            column: k,
            kind: Kind::of_column(&cells),
            sampled,
            sample_fits,
            cells: c.considered,
            fits: c.fits,
            again: c.smart_again,
            identifiers: identifiers || c.marked,
        });
    }
    if let Some(texts) = c.texts {
        let texts = match taken {
            None => texts.finish()?,
            Some(rows) => match cells_of_rows(&OwnedColumn::Character(texts.finish()?), rows)? {
                OwnedColumn::Character(texts) => texts,
                _ => unreachable!("the rows of a column of text"),
            },
        };
        out.texts.push((k, texts));
    }
    out.columns.push(cells);
    Ok(())
}

/// The cells of `cells` at `rows`.
fn cells_of_rows(cells: &OwnedColumn, rows: &[u32]) -> Result<OwnedColumn, MemoryRefusal> {
    cells.take(rows).map_err(|e| match e.into() {
        TableError::Memory(e) => e,
        e => panic!("the rows of a column: {e:?}"),
    })
}

/// The cells of a column that the core stores as `i32`: logicals, integers,
/// dates, and the codes of a factor.
fn as_i32(cells: &OwnedColumn) -> Option<&[i32]> {
    match cells {
        OwnedColumn::Logical(x) => Some(x.cells()),
        OwnedColumn::Integer(x) | OwnedColumn::Date(x) => Some(x),
        OwnedColumn::Factor(x) => Some(x.codes()),
        _ => None,
    }
}

/// The cells of a column that the core stores as `i64`: date-times and civil
/// date-times.
fn as_i64(cells: &OwnedColumn) -> Option<&[i64]> {
    match cells {
        OwnedColumn::DateTime(x) => Some(x.cells()),
        OwnedColumn::CivilDatetime(x) => Some(x),
        _ => None,
    }
}

/// Whether a cell of a column is missing.
fn any_missing(cells: &OwnedColumn) -> bool {
    match cells {
        OwnedColumn::Double(x) => x.iter().any(|v| v.is_nan()),
        OwnedColumn::Character(x) => x.iter().any(|t| t.is_none()),
        c => {
            as_i32(c).is_some_and(|x| x.contains(&MISSING_INTEGER))
                || as_i64(c).is_some_and(|x| x.contains(&MISSING_DATETIME))
        }
    }
}

/// The missing cells of a column, and its distinct values other than missing ones.
fn counts(cells: &OwnedColumn) -> (u64, u64) {
    use rtemis_r8::table::sets;
    let (missing, distinct) = match cells {
        OwnedColumn::Double(x) => (
            x.iter().filter(|v| v.is_nan()).count(),
            sets::distinct_doubles(x),
        ),
        OwnedColumn::Character(x) => (
            x.iter().filter(Option::is_none).count(),
            sets::distinct_texts(x.iter()),
        ),
        c => {
            if let Some(x) = as_i32(c) {
                let missing = x.iter().filter(|&&v| v == MISSING_INTEGER).count();
                (missing, sets::distinct_integers(x, MISSING_INTEGER))
            } else {
                let x = as_i64(c).unwrap_or_default();
                let missing = x.iter().filter(|&&v| v == MISSING_DATETIME).count();
                (missing, sets::distinct_times(x, MISSING_DATETIME))
            }
        }
    };
    (missing as u64, distinct)
}

/// The factor of the codes `codes` into `levels`, which are distinct and hold
/// each code, ordered where `ordered`.
fn factor(codes: Vec<i32>, levels: impl Iterator<Item = Box<str>>, ordered: bool) -> OwnedColumn {
    let factor = FactorColumn::new(codes.into(), levels.collect(), ordered);
    OwnedColumn::Factor(factor.expect("the codes of distinct levels"))
}

/// The factor of texts: its levels the distinct texts in code-point order, the
/// order of their UTF-8 bytes, and each code the place of a cell among them,
/// from 1, or [`MISSING_INTEGER`].
fn factor_of_texts(x: &TextColumn, ordered: bool) -> OwnedColumn {
    let distinct: std::collections::HashSet<&str> = x.iter().flatten().collect();
    let mut levels: Vec<&str> = distinct.into_iter().collect();
    levels.sort_unstable();
    let place: HashMap<&str, i32> = levels.iter().zip(1..).map(|(l, k)| (*l, k)).collect();
    let codes = x.iter().map(|t| t.map_or(MISSING_INTEGER, |t| place[t]));
    factor(codes.collect(), levels.into_iter().map(Into::into), ordered)
}

/// The factor of an inferred column read as categorical: a column of text, other than one of identifiers, of at
/// most `limits.text` distinct texts in code-point order; or one of integer codes
/// `0..k` or `1..k`, of at most `limits.integer` values in numeric order. A column
/// has at least 5 cells that are not missing for each value.
fn categorical(cells: &OwnedColumn, limits: Categoricals) -> Option<OwnedColumn> {
    const CELLS_PER_LEVEL: usize = 5;
    match cells {
        OwnedColumn::Character(x) if limits.text > 0 => {
            let mut seen: HashMap<&str, ()> = HashMap::new();
            let mut n = 0;
            for t in x.iter().flatten() {
                n += 1;
                if seen.len() > limits.text || text::marks_identifier(text::trim(t)) {
                    return None;
                }
                seen.entry(t).or_insert(());
            }
            if seen.is_empty() || seen.len() > limits.text || n < CELLS_PER_LEVEL * seen.len() {
                return None;
            }
            Some(factor_of_texts(x, false))
        }
        OwnedColumn::Integer(x) if limits.integer > 0 => {
            let values: Vec<i32> = x
                .iter()
                .copied()
                .filter(|&v| v != MISSING_INTEGER)
                .collect();
            let (Some(&low), Some(&high)) = (values.iter().min(), values.iter().max()) else {
                return None;
            };
            let span = i64::from(high) - i64::from(low) + 1;
            if !(low == 0 || low == 1) || span > limits.integer as i64 {
                return None;
            }
            let mut present = vec![false; span as usize];
            for &v in &values {
                present[(v - low) as usize] = true;
            }
            if !present.iter().all(|p| *p) || values.len() < CELLS_PER_LEVEL * present.len() {
                return None;
            }
            let codes = x
                .iter()
                .map(|&v| match v {
                    MISSING_INTEGER => MISSING_INTEGER,
                    v => v - low + 1,
                })
                .collect();
            let levels = (low..=high).map(|v| v.to_string().into());
            Some(factor(codes, levels, false))
        }
        _ => None,
    }
}

/// Reads columns of stored cells as the columns of `specs`, with at most
/// `options.limit` cells that do not read of each column. `cells(k)` gives the cells
/// of column `k`, the same each time it is called. A column whose kind is inferred
/// has the kind of its stored cells, and `empty` without a cell, read from
/// `cells(k)` twice. A column of stored texts that [`ColumnSpec::infer_texts`]
/// marks, or whose kind `"smart"` leaves to [`Kind::Infer`] for fewer than 10
/// sampled cells, reads its texts by the grammar of a file's cells instead: the
/// first of logical, integer, double, date, date-time, and civil date-time that
/// every cell that is not missing has, and text where a mixture appears or no
/// cell is other than missing, read again from its first cell. Every column has
/// `rows` cells.
pub fn read_stored<'c, I>(
    specs: &[ColumnSpec],
    rows: u64,
    cells: impl FnMut(usize) -> I,
    empty: impl Fn(usize) -> Kind,
    options: &ReadOptions,
) -> Result<ColumnsRead, ReadError>
where
    I: Iterator<Item = Stored<'c>>,
{
    let cells = &RefCell::new(cells);
    let given = |column| {
        Ok(GivenColumn {
            column,
            kind: empty(column),
            cells,
        })
    };
    read_stored_columns(specs, rows, None, given, options)
}

/// The stored cells of a column, as [`read_stored_columns()`] reads them.
pub(crate) trait StoredColumn {
    /// The kind of the column, which it has without a cell.
    fn kind(&self) -> Kind;
    /// The cells that it holds, the same each time.
    fn cells(&self) -> impl Iterator<Item = Stored<'_>>;
    /// The row of each cell of [`StoredColumn::cells()`], and whether these are every row
    /// of the column. A column that holds some of its rows has the kind
    /// [`StoredColumn::kind()`] whatever its other cells are.
    fn rows(&self) -> (impl Iterator<Item = u64>, bool) {
        (0.., true)
    }
    /// The levels that the file states of the column, by which a column whose type leaves
    /// them open is read ([`ColumnSpec::takes_levels()`]).
    fn levels(&self) -> Option<&StatedLevels> {
        None
    }
}

/// A column of the caller of [`read_stored()`].
struct GivenColumn<'f, F> {
    column: usize,
    kind: Kind,
    cells: &'f RefCell<F>,
}

impl<'f, 'c: 'f, I, F> StoredColumn for GivenColumn<'f, F>
where
    I: Iterator<Item = Stored<'c>>,
    F: FnMut(usize) -> I,
{
    fn kind(&self) -> Kind {
        self.kind.clone()
    }

    fn cells(&self) -> impl Iterator<Item = Stored<'_>> {
        /// The cell for the time of a borrow of its column.
        fn shorter<'s, 'c: 's>(cell: Stored<'c>) -> Stored<'s> {
            cell
        }
        (self.cells.borrow_mut())(self.column).map(shorter)
    }
}

/// [`read_stored()`] over the columns that `column` gives in order, with the rows `kept`
/// alone where it is given: the result is the read of the `rows` rows of the file, cut to
/// those rows, each column with the kind, the levels, and the zone that every cell gives
/// it. A cell of another row that does not read, or that is replaced, is left out of what
/// the read states, and the rows that it states are those of the file. A column is asked
/// for once, and freed once its cells are read, before the next one is asked for.
pub(crate) fn read_stored_columns<C: StoredColumn>(
    specs: &[ColumnSpec],
    rows: u64,
    kept: Option<&RowsKept>,
    mut column: impl FnMut(usize) -> Result<C, ReadError>,
    options: &ReadOptions,
) -> Result<ColumnsRead, ReadError> {
    if let Some(r) = first_refusal(specs) {
        return Err(ReadError::Argument(r));
    }
    let places = smart::sample_places(rows, options.every_cell);
    let mut out = ColumnsRead {
        rows: kept.map_or(rows, RowsKept::count),
        ..ColumnsRead::default()
    };
    for (k, spec) in specs.iter().enumerate() {
        read_stored_column(spec, k, &column(k)?, rows, kept, &places, options, &mut out)?;
    }
    out.whole()
}

/// Adds the column `k` of `stored`, of a file of `rows` rows, read as `spec` states, to
/// `out`, with the rows `kept` alone where it is given. A column that holds every row
/// reads every cell, which its kind may depend on, and then gives those rows; one that
/// holds some of its rows reads the cells of the rows kept.
#[expect(clippy::too_many_arguments)]
fn read_stored_column(
    spec: &ColumnSpec,
    k: usize,
    stored: &impl StoredColumn,
    rows: u64,
    kept: Option<&RowsKept>,
    places: &Option<Vec<(u64, u64)>>,
    options: &ReadOptions,
    out: &mut ColumnsRead,
) -> Result<(), ReadError> {
    let kind = stored.kind();
    let stated = stored.levels().map(|levels| spec.with_levels(levels));
    let is_stated = stated.is_some();
    let spec = stated.as_ref().unwrap_or(spec);
    // A column of `"smart"` whose stored cells are texts has the kind that samples
    // of them decide; one of another stored type keeps its kind.
    let decision = match spec.kind {
        Kind::Smart if kind != Kind::Text => Some((Kind::Infer, 0, 0, false)),
        Kind::Smart => {
            let mut d = Decider::default();
            for (row, s) in stored.cells().enumerate() {
                if let Stored::Text { text, .. } = &s
                    && smart::in_places(places, row as u64)
                {
                    d.add(spec, text, options.zone.as_ref());
                }
            }
            let (kind, fits) = d.decision();
            Some((kind, d.sampled, fits, d.marked))
        }
        _ => None,
    };
    let (spec, decision) = (std::slice::from_ref(spec), [decision]);
    let specs = decided_specs(spec, &decision);
    if let Some(r) = decision_refusal(&specs, &decision, |_| kind != Kind::Text) {
        return Err(ReadError::Argument(Refusal {
            column: Some(k),
            ..r
        }));
    }
    let (spec, [decision]) = (&specs[0], decision);
    let is_every_row = stored.rows().1;
    // The column reserved once for the rows that it reads.
    let reads = if is_every_row { rows } else { out.rows };
    let mut c = Reading::new(spec, options, usize::try_from(reads).unwrap_or(usize::MAX))?;
    c.of_rows = kept.filter(|_| is_every_row);
    if let Some((_, sampled, fits, marked)) = decision {
        c.set_decided(sampled, fits, marked);
    }
    // A column that no type declares keeps a stored kind other than text.
    c.kept = !spec.declared && (is_stated || kind != Kind::Text);
    let pass = |c: &mut Reading<'_>, stops: bool| {
        let is_read = |row: u64| is_every_row || kept.is_none_or(|kept| kept.holds(row));
        for (row, s) in stored.rows().0.zip(stored.cells()) {
            progress::tick();
            if !is_read(row) {
                continue;
            }
            c.stored_cell(&s, row, options.limit);
            if stops && !c.active {
                break;
            }
        }
    };
    if spec.kind == Kind::Infer && kind == Kind::Text && (spec.infer_texts || decision.is_some()) {
        if decision.is_none() {
            out.inferred_texts.push(k);
        }
        pass(&mut c, true);
        // The stored kind, text, is the evidence of a column without a cell
        // that is not missing.
        if (c.again || !c.seen) && c.failed.is_none() {
            c.restart_as_text();
            c.active = c.failed.is_none();
            pass(&mut c, true);
        }
    } else {
        match is_every_row {
            true => c.infer(stored.cells(), &kind),
            // The kind follows from the column's type and its statistics.
            false => c.infer(std::iter::empty(), &kind),
        }
        if c.failed.is_none() {
            pass(&mut c, false);
        }
        if c.smart_fails() && c.failed.is_none() {
            c.restart_as_text();
            c.smart_again = true;
            pass(&mut c, false);
        }
    }
    if let Some(e) = c.failed.take() {
        return Err(e.into());
    }
    finish_column(k, c, options, out)?;
    Ok(())
}

/// The specs with each kind that the samples decided in place of [`Kind::Smart`].
fn decided_specs<'s>(
    specs: &'s [ColumnSpec],
    decisions: &[Option<(Kind, u64, u64, bool)>],
) -> std::borrow::Cow<'s, [ColumnSpec]> {
    if decisions.iter().all(Option::is_none) {
        return std::borrow::Cow::Borrowed(specs);
    }
    std::borrow::Cow::Owned(
        specs
            .iter()
            .zip(decisions)
            .map(|(s, d)| match d {
                // A value of `recode` with a fraction makes a column of integers
                // double, also where its text does not occur.
                Some((Kind::Integer, _, _, _))
                    if s.recode.iter().any(|(_, v)| matches!(v, Scalar::Double(_))) =>
                {
                    ColumnSpec {
                        kind: Kind::Double,
                        ..s.clone()
                    }
                }
                Some((kind, _, _, _)) => ColumnSpec {
                    kind: kind.clone(),
                    ..s.clone()
                },
                None => s.clone(),
            })
            .collect(),
    )
}

/// The kind that samples decided of each column of `"smart"`, with its sampled cells, those
/// that fit, and whether one marks identifiers; `None` for another column.
type Decisions = Vec<Option<(Kind, u64, u64, bool)>>;

/// The columns that read again as text what they read in the first pass.
fn mark_again(columns: &mut [Reading<'_>]) {
    for c in columns {
        // An inferred column whose cells are missing but for quoted ones is text, which
        // holds those cells as texts.
        if c.spec.kind == Kind::Infer && !c.seen && c.quoted {
            c.again = true;
        }
        if c.smart_fails() {
            c.again = true;
            c.smart_again = true;
        }
    }
}

/// The first allocation that the allocator refused to a column.
fn any_failed(columns: &mut [Reading<'_>]) -> Result<(), MemoryRefusal> {
    let failed = columns.iter_mut().find_map(|c| c.failed.take());
    failed.map_or(Ok(()), Err)
}

impl Csv<'_> {
    /// The need of a read of the cells as the columns of `specs`, checked
    /// before the columns are built: `held`, the bytes that the host holds of
    /// the file, its bytes and its text decoded ([`crate::memory::text_need()`]);
    /// the columns, each of [`Csv::rows_bound()`] rows at the width of its kind,
    /// an inferred one at the widest ([`crate::memory::row_bytes()`]); and the
    /// texts of the cells, at most the text.
    pub fn need(&self, specs: &[ColumnSpec], held: u64) -> Need {
        let texts = if specs.iter().any(ColumnSpec::holds_text) {
            self.text_len()
        } else {
            0
        };
        Need::default()
            .part(need::TEXT, held)
            .part(need::COLUMNS, need::columns_bytes(specs, self.rows_bound()))
            .part(need::TEXTS, texts)
    }

    /// Admits [`Csv::need()`] to `memory`. Where the limit refuses it for the texts of the
    /// cells alone, one pass over the cells bounds those texts by column, at most the text
    /// of the file, and the need with that bound decides.
    pub fn admit(
        &self,
        specs: &[ColumnSpec],
        held: u64,
        memory: &mut ReadMemory,
    ) -> Result<(), Box<MemoryRefused>> {
        let (rows, columns) = (self.rows_bound(), specs.len() as u64);
        let most = self.need(specs, held);
        let Err(refused) = memory.admit(&most, rows, columns) else {
            return Ok(());
        };
        let without = Need::default()
            .part(need::TEXT, held)
            .part(need::COLUMNS, need::columns_bytes(specs, rows));
        // No bound of the texts admits a read whose other parts are refused.
        let mut trial = memory.clone();
        if most.total() == without.total() || trial.admit(&without, rows, columns).is_err() {
            return Err(refused);
        }
        let texts = self.texts_bound(specs).min(self.text_len());
        memory.admit(&without.part(need::TEXTS, texts), rows, columns)
    }

    /// A bound of the memory of the texts that a read of the cells as the columns of
    /// `specs` builds. A column whose kind the read infers builds none where each cell is a
    /// number or missing, and otherwise one text for each cell, as a declared column of
    /// text does. The bytes of a column of text double as they grow, and a growth holds the
    /// earlier ones, so the bound is twice the bytes, and the bytes of the longest column.
    fn texts_bound(&self, specs: &[ColumnSpec]) -> u64 {
        let mut bytes = vec![0u64; specs.len()];
        let mut builds: Vec<bool> = specs
            .iter()
            .map(|s| s.holds_text() && (s.kind != Kind::Infer || s.keep_text))
            .collect();
        let mut rows = self.rows();
        let mut cells = Vec::with_capacity(self.width());
        // A read ends at the line at which this pass ends.
        while let Ok(true) = rows.next(&mut cells) {
            progress::tick();
            if cells.len() != self.width() {
                continue;
            }
            for (k, (spec, cell)) in specs.iter().zip(self.taken(&cells)).enumerate() {
                let t = cell.text();
                bytes[k] += spec.longest_text(&t);
                if !builds[k] && spec.kind == Kind::Infer {
                    builds[k] = !spec.stays_number(&t, cell.quoted);
                }
            }
        }
        let built = || {
            bytes
                .iter()
                .zip(&builds)
                .filter_map(|(n, is)| is.then_some(*n))
        };
        let longest = built().max().unwrap_or(0);
        built().fold(longest, |t, n| t.saturating_add(n.saturating_mul(2)))
    }

    /// The cells, as the columns of `specs`, one for each name of the header, with
    /// at most `options.limit` cells that do not read of each column. A cell or a
    /// line that does not read is an error, [`ReadError::Incomplete`], which holds
    /// what was read.
    ///
    /// # Panics
    ///
    /// Where `specs` has another length than the header.
    pub fn read(
        &self,
        specs: &[ColumnSpec],
        options: &ReadOptions,
    ) -> Result<ColumnsRead, ReadError> {
        self.read_rows(specs, options, None)
    }

    /// [`Csv::read()`] of the rows `kept` alone, where it is given: the whole read cut to
    /// those rows. Every cell of a column decides its kind, so each row is read, and a cell
    /// of another row that does not read refuses nothing. The rows of a message are those of
    /// the file.
    ///
    /// # Panics
    ///
    /// Where `kept` is of a file of another number of rows.
    pub(crate) fn read_rows(
        &self,
        specs: &[ColumnSpec],
        options: &ReadOptions,
        kept: Option<&RowsKept>,
    ) -> Result<ColumnsRead, ReadError> {
        self.read_cells(specs, options, kept)?.whole()
    }

    /// The kinds of `"smart"`, which samples of the rows decide, and their places.
    fn decisions(
        &self,
        specs: &[ColumnSpec],
        options: &ReadOptions,
    ) -> (Decisions, Option<Places>) {
        if specs.iter().all(|s| s.kind != Kind::Smart) {
            return (vec![None; specs.len()], None);
        }
        let (deciders, places) = smart::sample_csv(self, specs, options);
        let decide = |(d, spec): (&Decider, &ColumnSpec)| {
            let (kind, fits) = (spec.kind == Kind::Smart).then(|| d.decision())?;
            Some((kind, d.sampled, fits, d.marked))
        };
        (deciders.iter().zip(specs).map(decide).collect(), places)
    }

    /// The cells that read, beside what the read states of the others.
    fn read_cells(
        &self,
        specs: &[ColumnSpec],
        options: &ReadOptions,
        kept: Option<&RowsKept>,
    ) -> Result<ColumnsRead, ReadError> {
        assert_eq!(specs.len(), self.header().len(), "one column for each name");
        let mut out = ColumnsRead::default();
        if let Some(r) = first_refusal(specs) {
            return Err(ReadError::Argument(r));
        }
        let (decisions, places) = self.decisions(specs, options);
        out.places = places;
        let specs = decided_specs(specs, &decisions);
        if let Some(r) = decision_refusal(&specs, &decisions, |_| false) {
            return Err(ReadError::Argument(r));
        }
        // Each column reserved once for the bound of the rows, so that no
        // cell is copied to grow it.
        let rows = usize::try_from(self.rows_bound()).unwrap_or(usize::MAX);
        let mut columns: Vec<Reading<'_>> = specs
            .iter()
            .zip(&decisions)
            .map(|(s, d)| Reading::decided(s, d, options, rows))
            .collect::<Result<_, _>>()?;
        columns.iter_mut().for_each(|c| c.of_rows = kept);
        self.pass(&mut columns, options.limit, None, &mut out)?;
        any_failed(&mut columns)?;
        mark_again(&mut columns);
        self.read_again(&mut columns, options.limit, None)?;
        if let Some(kept) = kept {
            assert_eq!(kept.of_file(), out.rows, "the rows of the file");
            out.rows = kept.count();
        }
        finish(columns, options, &mut out)?;
        Ok(out)
    }

    /// Reads the columns marked `again` as text, from their first cell; of the rows `only`
    /// alone, where they are given.
    fn read_again(
        &self,
        columns: &mut [Reading<'_>],
        limit: usize,
        only: Option<&RowsKept>,
    ) -> Result<(), ReadError> {
        if columns.iter().all(|c| !c.again) {
            return Ok(());
        }
        for c in &mut *columns {
            c.active = c.again;
            if c.again {
                c.restart_as_text();
            }
        }
        any_failed(columns)?;
        self.pass(columns, limit, only, &mut ColumnsRead::default())?;
        Ok(any_failed(columns)?)
    }

    /// Adds the cells of every row, or of the rows `only` alone, to the columns that are
    /// active, and counts the rows of the file in `out`.
    fn pass(
        &self,
        columns: &mut [Reading<'_>],
        limit: usize,
        only: Option<&RowsKept>,
        out: &mut ColumnsRead,
    ) -> Result<(), Malformed> {
        let mut rows = self.rows();
        let width = self.width();
        let mut cells = Vec::with_capacity(width);
        loop {
            let line = rows.line;
            if !rows.next(&mut cells)? {
                return Ok(());
            }
            progress::tick();
            if cells.len() != width {
                if cells.len() == 1 && cells[0].is_empty() {
                    continue;
                }
                out.other_widths += 1;
                if out.widths.len() < WIDTHS {
                    out.widths.push(Width {
                        line,
                        cells: cells.len(),
                    });
                }
                continue;
            }
            if only.is_some_and(|only| !only.holds(out.rows)) {
                out.rows += 1;
                continue;
            }
            for (c, cell) in columns.iter_mut().zip(self.taken(&cells)) {
                if c.active {
                    c.cell(cell, out.rows, limit);
                }
            }
            out.rows += 1;
        }
    }
}

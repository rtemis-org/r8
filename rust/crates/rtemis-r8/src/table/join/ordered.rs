//! The ordered match of an as-of join and of an overlap join,
//! `r8join_asof()` and `r8join_overlap()` in R, beside the equal keys of
//! `by`.
//!
//! An as-of join matches each row of `x` with the rows of `y` of its keys
//! whose ordered value is the greatest at or before its own
//! ([`SearchDirection::Backward`]), or the least at or after it
//! ([`SearchDirection::Forward`]): `allow_exact_matches` admits an equal
//! value, and `max_distance` bounds the distance, inclusive. The rows of `y`
//! tied at the matched value all match, in the order of `y`, under
//! `relationship`. An overlap join matches a point of one table with each
//! interval of the other, of the same keys, that holds it: the point in `x`
//! and the interval in `y` ([`Overlap::point`], [`Overlap::endpoints_y`]), or
//! the interval in `x` and the point in `y`. `bounds` states whether each end
//! of an interval is in it, and has no default.
//!
//! The ordered columns of both tables are numbers, dates, date-times, or civil
//! date-times, of one kind and one unit, keyed in one space
//! (`encode::ordered_keys`). A missing or `NaN` ordered value matches none. An
//! interval whose start is after its end is refused
//! ([`JoinRefusal::EndpointsInverted`]); an interval of a missing or `NaN`
//! endpoint matches none, and the message `join_endpoints_missing` counts its
//! rows ([`MissingEndpoints`]). Infinities order as values.
//!
//! spec: R8/joins#ordered-joins

use super::{Given, JoinRefusal, LISTED, Side};
use crate::diagnostic::{Diagnostic, Kind, Received, Severity, Suggestion};
use crate::duration::DurationUnit;
use crate::message::{group_digits, pluralize};
use crate::metadata::ColumnKind;
use crate::problem::{Position, Syntax, and_list, others};

/// The ordered match of a join, beside its equal keys.
#[derive(Debug, Clone, Copy)]
pub enum Ordered<'c> {
    /// An as-of join, `r8join_asof()`.
    AsOf(AsOf<'c>),
    /// An overlap join of a point in an interval, `r8join_overlap()`.
    Overlap(Overlap<'c>),
}

/// The arguments of an as-of join.
#[derive(Debug, Clone, Copy)]
pub struct AsOf<'c> {
    /// The ordered column of `x`.
    pub asof: &'c str,
    /// The ordered column of `y`; `None` for the name of `asof`.
    pub asof_y: Option<&'c str>,
    /// Whether a row matches the rows of `y` before or after it.
    pub search_direction: SearchDirection,
    /// Whether a row of `y` whose ordered value equals that of `x` matches.
    pub allow_exact_matches: bool,
    /// The greatest distance of a match, inclusive; `None` for no bound.
    pub max_distance: Option<&'c MaxDistance>,
}

/// The direction of an as-of match.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SearchDirection {
    /// The greatest ordered value of `y` at or before that of `x`.
    Backward,
    /// The least ordered value of `y` at or after that of `x`.
    Forward,
}

impl SearchDirection {
    /// The direction's name: `"backward"` or `"forward"`.
    pub fn name(self) -> &'static str {
        match self {
            SearchDirection::Backward => "backward",
            SearchDirection::Forward => "forward",
        }
    }

    /// The direction of the name `name`.
    pub fn parse(name: &str) -> Option<SearchDirection> {
        [SearchDirection::Backward, SearchDirection::Forward]
            .into_iter()
            .find(|d| d.name() == name)
    }
}

/// The greatest distance of an as-of match, as the host gives it.
#[derive(Debug, Clone, PartialEq)]
pub enum MaxDistance {
    /// A number, the distance of a column of numbers.
    Number(f64),
    /// A duration of `value` units, the distance of a column of dates or
    /// date-times: R's `difftime`, and Python's `timedelta` in microseconds.
    Duration {
        /// The number of units.
        value: f64,
        /// The unit.
        unit: DurationUnit,
    },
    /// Another object, as the host describes it.
    Other(Received),
}

/// The arguments of an overlap join: a point of one table and the interval
/// of the other, its start and end in that order.
#[derive(Debug, Clone, Copy)]
pub struct Overlap<'c> {
    /// The column of the points of `x`, with `endpoints_y`.
    pub point: Option<&'c str>,
    /// The column of the points of `y`, with `endpoints`.
    pub point_y: Option<&'c str>,
    /// The columns of the start and the end of the intervals of `x`.
    pub endpoints: Option<&'c [&'c str]>,
    /// The columns of the start and the end of the intervals of `y`.
    pub endpoints_y: Option<&'c [&'c str]>,
    /// Whether each end of an interval is in it; `None` where the call does
    /// not state it, which is refused.
    pub bounds: Option<Bounds>,
}

/// Whether each end of an interval is in it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Bounds {
    /// `"[]"`: both ends.
    Closed,
    /// `"[)"`: the start, and not the end.
    ClosedOpen,
    /// `"(]"`: the end, and not the start.
    OpenClosed,
    /// `"()"`: neither end.
    Open,
}

impl Bounds {
    /// Every value, in the order that a refusal lists them.
    pub const ALL: [Bounds; 4] = [
        Bounds::Closed,
        Bounds::ClosedOpen,
        Bounds::OpenClosed,
        Bounds::Open,
    ];

    /// The value's name: `"[]"`, `"[)"`, `"(]"`, or `"()"`.
    pub fn name(self) -> &'static str {
        match self {
            Bounds::Closed => "[]",
            Bounds::ClosedOpen => "[)",
            Bounds::OpenClosed => "(]",
            Bounds::Open => "()",
        }
    }

    /// The value of the name `name`.
    pub fn parse(name: &str) -> Option<Bounds> {
        Bounds::ALL.into_iter().find(|b| b.name() == name)
    }

    /// Whether the start of an interval is in it.
    pub fn start_in(self) -> bool {
        matches!(self, Bounds::Closed | Bounds::ClosedOpen)
    }

    /// Whether the end of an interval is in it.
    pub fn end_in(self) -> bool {
        matches!(self, Bounds::Closed | Bounds::OpenClosed)
    }
}

/// The checked columns of an ordered match: those of `x` and of `y`, by name,
/// each table's under the argument that names them, and the match.
#[derive(Debug, Clone)]
pub(super) struct Shape<'c> {
    /// The ordered columns of `x`: the as-of column, the point, or the start
    /// and the end.
    pub x: Vec<&'c str>,
    /// The argument that names the columns of `x`.
    pub x_argument: &'static str,
    /// The ordered columns of `y`.
    pub y: Vec<&'c str>,
    /// The argument that names the columns of `y`, or that of `x` where the
    /// call gives no `asof_y`.
    pub y_argument: &'static str,
    /// The match.
    pub kind: ShapeKind,
}

/// The kind of an ordered match.
#[derive(Debug, Clone, Copy)]
pub(super) enum ShapeKind {
    /// An as-of match.
    AsOf {
        /// Whether it searches forward.
        forward: bool,
        /// Whether an equal value matches.
        exact: bool,
    },
    /// The points of `x` in the intervals of `y`.
    PointInY(Bounds),
    /// The intervals of `x` that hold the points of `y`.
    IntervalInX(Bounds),
}

impl<'c> Ordered<'c> {
    /// The qualified name of the function of the join:
    /// `R8::join_asof` or `R8::join_overlap`.
    pub fn function(&self) -> &'static str {
        match self {
            Ordered::AsOf(_) => "R8::join_asof",
            Ordered::Overlap(_) => "R8::join_overlap",
        }
    }

    /// The checked columns of the match, or the refusal of arguments that name
    /// no point and interval, or an interval of other than two columns, or that
    /// do not state `bounds`.
    pub(super) fn shape(&self) -> Result<Shape<'c>, JoinRefusal> {
        let o = match *self {
            Ordered::AsOf(a) => {
                return Ok(Shape {
                    x: vec![a.asof],
                    x_argument: "asof",
                    y: vec![a.asof_y.unwrap_or(a.asof)],
                    y_argument: if a.asof_y.is_some() { "asof_y" } else { "asof" },
                    kind: ShapeKind::AsOf {
                        forward: a.search_direction == SearchDirection::Forward,
                        exact: a.allow_exact_matches,
                    },
                });
            }
            Ordered::Overlap(o) => o,
        };
        let given: Vec<String> = [
            ("point", o.point.is_some()),
            ("point_y", o.point_y.is_some()),
            ("endpoints", o.endpoints.is_some()),
            ("endpoints_y", o.endpoints_y.is_some()),
        ]
        .into_iter()
        .filter(|(_, g)| *g)
        .map(|(n, _)| n.to_string())
        .collect();
        for (argument, e) in [("endpoints", o.endpoints), ("endpoints_y", o.endpoints_y)] {
            if let Some(e) = e
                && e.len() != 2
            {
                return Err(JoinRefusal::EndpointsCount {
                    argument: argument.to_string(),
                    count: e.len() as u64,
                });
            }
        }
        let shape = match (o.point, o.endpoints_y, o.endpoints, o.point_y) {
            (Some(p), Some(e), None, None) => (vec![p], "point", e.to_vec(), "endpoints_y", true),
            (None, None, Some(e), Some(p)) => (e.to_vec(), "endpoints", vec![p], "point_y", false),
            _ => return Err(JoinRefusal::OverlapSides { given }),
        };
        let Some(bounds) = o.bounds else {
            return Err(JoinRefusal::BoundsMissing);
        };
        let (x, x_argument, y, y_argument, in_y) = shape;
        Ok(Shape {
            x,
            x_argument,
            y,
            y_argument,
            kind: if in_y {
                ShapeKind::PointInY(bounds)
            } else {
                ShapeKind::IntervalInX(bounds)
            },
        })
    }

    /// The arguments that a suggested call repeats, in the order of the
    /// function's parameters, each where the call gives it.
    pub(super) fn given(&self) -> Vec<(&'static str, Arg)> {
        let text = |s: &str| Arg::Text(s.to_string());
        let mut out = Vec::new();
        match *self {
            Ordered::AsOf(a) => {
                out.push(("asof", text(a.asof)));
                if let Some(y) = a.asof_y {
                    out.push(("asof_y", text(y)));
                }
                if a.search_direction != SearchDirection::Backward {
                    out.push(("search_direction", text(a.search_direction.name())));
                }
                if !a.allow_exact_matches {
                    out.push(("allow_exact_matches", Arg::Flag(false)));
                }
                match a.max_distance {
                    Some(MaxDistance::Number(v)) => out.push(("max_distance", Arg::Number(*v))),
                    Some(MaxDistance::Duration { value, unit }) => out.push((
                        "max_distance",
                        Arg::Duration {
                            value: *value,
                            unit: *unit,
                        },
                    )),
                    _ => {}
                }
            }
            Ordered::Overlap(o) => {
                let names = |e: &[&str]| Arg::Texts(e.iter().map(|n| n.to_string()).collect());
                if let Some(p) = o.point {
                    out.push(("point", text(p)));
                }
                if let Some(p) = o.point_y {
                    out.push(("point_y", text(p)));
                }
                if let Some(e) = o.endpoints {
                    out.push(("endpoints", names(e)));
                }
                if let Some(e) = o.endpoints_y {
                    out.push(("endpoints_y", names(e)));
                }
                if let Some(b) = o.bounds {
                    out.push(("bounds", text(b.name())));
                }
            }
        }
        out
    }
}

/// The tagged binary form of the arguments `args` of an ordered match
/// ([`Ordered::given()`]), which the plan hash reads: each argument's name,
/// then its tag and its value. A text is its length in bytes as a `u64`, then
/// its bytes; a number is the bits of its double; every integer is
/// little-endian.
pub(super) fn preimage(args: &[(&str, Arg)]) -> Vec<u8> {
    fn text(out: &mut Vec<u8>, s: &str) {
        out.extend((s.len() as u64).to_le_bytes());
        out.extend(s.as_bytes());
    }
    let mut out = Vec::new();
    for (name, arg) in args {
        text(&mut out, name);
        match arg {
            Arg::Text(t) => {
                out.push(1);
                text(&mut out, t);
            }
            Arg::Texts(ts) => {
                out.push(2);
                out.extend((ts.len() as u64).to_le_bytes());
                ts.iter().for_each(|t| text(&mut out, t));
            }
            Arg::Flag(b) => out.extend([3, u8::from(*b)]),
            Arg::Number(v) => {
                out.push(4);
                out.extend(v.to_bits().to_le_bytes());
            }
            Arg::Duration { value, unit } => {
                out.push(5);
                out.extend(value.to_bits().to_le_bytes());
                text(&mut out, unit.name());
            }
        }
    }
    out
}

/// The condition of an ordered match as a plan's labels write it:
/// `visit_time >= lab_time` for an as-of join backward, and
/// `point in [start, end)` for an overlap join.
pub(super) fn condition(shape: &Shape<'_>) -> String {
    match shape.kind {
        ShapeKind::AsOf { forward, exact } => {
            let op = match (forward, exact) {
                (false, true) => ">=",
                (false, false) => ">",
                (true, true) => "<=",
                (true, false) => "<",
            };
            format!("{} {op} {}", shape.x[0], shape.y[0])
        }
        ShapeKind::PointInY(b) | ShapeKind::IntervalInX(b) => {
            let (point, ends) = match shape.kind {
                ShapeKind::PointInY(_) => (shape.x[0], &shape.y),
                _ => (shape.y[0], &shape.x),
            };
            let name = b.name();
            format!(
                "{point} in {}{}, {}{}",
                &name[..1],
                ends[0],
                ends[1],
                &name[1..]
            )
        }
    }
}

/// An argument of a suggested call ([`Given`]).
#[derive(Debug, Clone, PartialEq)]
pub enum Arg {
    /// A text.
    Text(String),
    /// Texts, one written alone.
    Texts(Vec<String>),
    /// A logical.
    Flag(bool),
    /// A number.
    Number(f64),
    /// A duration, which each host's syntax writes
    /// ([`crate::diagnostic::call::CallExpr::Duration`]).
    Duration {
        /// The number of units.
        value: f64,
        /// The unit.
        unit: DurationUnit,
    },
}

/// The greatest distance of an as-of match, in the space of the keys of its
/// ordered columns.
#[derive(Debug, Clone, Copy, PartialEq)]
pub(super) enum Within {
    /// The keys of integers, of days, and of microseconds, whose difference is
    /// the difference of their values: the greatest difference.
    Keys(u64),
    /// The keys of doubles: the greatest difference of their values.
    Doubles(f64),
}

impl Within {
    /// Whether the distance from the value of the key `lo` to that of `hi`,
    /// at or above it, is within the bound, computed exactly.
    #[inline]
    pub(super) fn holds(self, hi: u64, lo: u64) -> bool {
        match self {
            Within::Keys(d) => hi - lo <= d,
            Within::Doubles(d) => hi == lo || difference_at_most(double_of(hi), double_of(lo), d),
        }
    }
}

/// The double of the key of a double ([`crate::table::keys::double_key`]).
#[inline]
fn double_of(k: u64) -> f64 {
    if k >> 63 == 1 {
        f64::from_bits(k ^ (1 << 63))
    } else {
        f64::from_bits(!k)
    }
}

/// Whether `a - b` is at most `d`, by the exact difference: its rounded sum
/// and the error of the rounding (Knuth's TwoSum).
#[inline]
fn difference_at_most(a: f64, b: f64, d: f64) -> bool {
    let s = a - b;
    let v = s - a;
    let err = (a - (s - v)) + (-b - v);
    s < d || (s == d && err <= 0.0)
}

/// What a `max_distance` that a column refuses gives.
#[derive(Debug, Clone, PartialEq)]
pub enum DistanceProblem {
    /// An object other than a number and a duration.
    NotADistance(Received),
    /// A negative number or duration.
    Negative(f64),
    /// A number or duration that is not finite.
    NotFinite(f64),
    /// A number for a column of times.
    NumberForTimes {
        /// The number.
        value: f64,
        /// The kind of the ordered column.
        kind: ColumnKind,
    },
    /// A duration for a column of numbers.
    DurationForNumbers {
        /// The number of units.
        value: f64,
        /// The unit.
        unit: DurationUnit,
    },
    /// A number that is not whole for two as-of columns of integers.
    NotWhole(f64),
    /// A duration that is not a whole number of the column's unit: days for
    /// dates, microseconds for date-times.
    NotExact {
        /// The number of units.
        value: f64,
        /// The unit.
        unit: DurationUnit,
        /// The kind of the ordered column.
        kind: ColumnKind,
    },
}

/// The kind in which the ordered values of the kinds `x` and `y` compare:
/// a double where either is, since an integer orders against a double by
/// value, and the kind of `x` otherwise. spec: R8/joins#ordered-joins
pub(super) fn compared_kind(x: ColumnKind, y: ColumnKind) -> ColumnKind {
    if x == ColumnKind::Double || y == ColumnKind::Double {
        ColumnKind::Double
    } else {
        x
    }
}

/// The bound of `max_distance` for as-of columns that compare as the kind
/// `kind` ([`compared_kind()`]), the column of `x` named `column`, whose
/// keys are those of doubles where `doubles`; or its refusal
/// ([`JoinRefusal::MaxDistance`]). A number serves numbers, a whole number
/// two columns of integers, and a duration dates, in whole days, and
/// date-times, in whole microseconds; each is finite and at least 0, and a
/// duration converts exactly where its decimal names a whole number of the
/// column's unit ([`whole_microseconds`]). Where a column of doubles takes
/// the keys of integers, its values being whole, the bound is the whole part
/// of the number, which matches the same rows, since every difference of
/// the values is whole. A number above `u64::MAX`, and a duration of
/// 9.2 × 10^18 microseconds or more, about 292,000 years, bound by
/// `u64::MAX`, which leaves no row out.
/// spec: R8/joins#ordered-joins
pub(super) fn within(
    d: &MaxDistance,
    kind: ColumnKind,
    column: &str,
    doubles: bool,
) -> Result<Within, JoinRefusal> {
    let refused = |problem| JoinRefusal::MaxDistance {
        column: column.to_string(),
        problem: Box::new(problem),
    };
    let numbers = matches!(kind, ColumnKind::Integer | ColumnKind::Double);
    let (value, unit) = match d {
        MaxDistance::Other(r) => return Err(refused(DistanceProblem::NotADistance(r.clone()))),
        MaxDistance::Number(v) => (*v, None),
        MaxDistance::Duration { value, unit } => (*value, Some(*unit)),
    };
    if !value.is_finite() {
        return Err(refused(DistanceProblem::NotFinite(value)));
    }
    if value < 0.0 {
        return Err(refused(DistanceProblem::Negative(value)));
    }
    match (unit, numbers) {
        (None, true) if doubles => Ok(Within::Doubles(value)),
        (None, true) if kind == ColumnKind::Integer && value.fract() != 0.0 => {
            Err(refused(DistanceProblem::NotWhole(value)))
        }
        (None, true) => Ok(Within::Keys(value.floor() as u64)),
        (None, false) => Err(refused(DistanceProblem::NumberForTimes { value, kind })),
        (Some(unit), true) => Err(refused(DistanceProblem::DurationForNumbers { value, unit })),
        (Some(unit), false) if value * unit.microseconds() >= 9.2e18 => Ok(Within::Keys(u64::MAX)),
        (Some(unit), false) => {
            let not_exact = || refused(DistanceProblem::NotExact { value, unit, kind });
            let Some(micros) = whole_microseconds(value, unit) else {
                return Err(not_exact());
            };
            if kind == ColumnKind::Date {
                const DAY: u64 = 86_400_000_000;
                if !micros.is_multiple_of(DAY) {
                    return Err(not_exact());
                }
                Ok(Within::Keys(micros / DAY))
            } else {
                Ok(Within::Keys(micros))
            }
        }
    }
}

/// The whole number of microseconds that `value` units name, where the decimal
/// that `value` holds names one: `k`, the product rounded to a whole number,
/// such that the double nearest to `k / per` is `value`, with `per` the
/// microseconds of the unit, below 9.2 × 10^18. The division of two doubles
/// that are whole numbers is rounded to the nearest double, so the test is
/// exact:
/// `0.1` hours is 360,000,000 microseconds, and `1e-7` seconds names none.
/// spec: R8/joins#ordered-joins
fn whole_microseconds(value: f64, unit: DurationUnit) -> Option<u64> {
    let per = unit.microseconds();
    let k = (value * per).round();
    (k.is_finite() && k < 9.2e18 && k / per == value).then_some(k as u64)
}

/// The intervals of a table of a missing or `NaN` endpoint, which match no
/// row: the message `join_endpoints_missing`, of the severity `info` and the
/// kind `cost`, whose condition class is `r8_cost`.
///
/// ```text
/// 2 rows of `y` hold a missing `start` or `end`, and match no row. [join_endpoints_missing]
///   rows: 4 and 9
/// * Give each interval both its `start` and its `end`, or drop these rows before the join.
/// ```
///
/// spec: R8/joins#ordered-joins
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct MissingEndpoints {
    /// The qualified name of the function, `R8::join_overlap`.
    pub function: String,
    /// The table of the intervals.
    pub table: Side,
    /// The columns of the start and the end.
    pub columns: [String; 2],
    /// The rows of a missing or `NaN` endpoint.
    pub count: u64,
    /// The first of them, from 0, at most [`LISTED`].
    pub rows: Vec<u64>,
}

impl MissingEndpoints {
    /// The code of the message, by which a host counts its calls.
    pub const CODE: &'static str = "join_endpoints_missing";

    /// The message.
    pub fn record(&self, s: &dyn Syntax) -> Diagnostic {
        let headline = format!(
            "{} of {} {} a missing {} or {}, and {} no row.",
            pluralize(self.count, "row", "rows"),
            s.name(self.table.name()),
            if self.count == 1 { "holds" } else { "hold" },
            s.name(&self.columns[0]),
            s.name(&self.columns[1]),
            if self.count == 1 { "matches" } else { "match" },
        );
        let mut rows: Vec<String> = self
            .rows
            .iter()
            .map(|&r| group_digits(Position(r).number(s)))
            .collect();
        let rest = self.count.saturating_sub(self.rows.len() as u64);
        if rest > 0 {
            rows.push(others(rest as usize));
        }
        Diagnostic {
            code: Self::CODE.to_string(),
            kind: Kind::Cost,
            severity: Severity::Info,
            function: Some(self.function.clone()),
            headline,
            detail: Some(format!(
                "  {}: {}",
                if self.count == 1 { "row" } else { "rows" },
                and_list(&rows)
            )),
            expected: None,
            received: None,
            suggestions: vec![Suggestion::words(format!(
                "give each interval both its {} and its {}, or drop these rows before the join",
                s.name(&self.columns[0]),
                s.name(&self.columns[1]),
            ))],
            problems: Vec::new(),
            cause: None,
        }
    }
}

/// The summary of the messages `join_endpoints_missing` that a command
/// counted, by function, each with its number of calls, whose message the
/// command printed once: `None` where it counted none.
///
/// ```text
/// `r8join_overlap()` met intervals of a missing endpoint in 3 further calls. [join_endpoints_missing_repeated]
/// ```
pub fn repeated(calls: &[(String, u64)], s: &dyn Syntax) -> Option<Diagnostic> {
    let code = "join_endpoints_missing_repeated";
    Diagnostic::summary(code, Kind::Cost, calls, true, s, |f, further| match f {
        Some(f) => format!("{f} met intervals of a missing endpoint in {further}."),
        None => format!("Calls met intervals of a missing endpoint in {further}."),
    })
}

/// An as-of or an overlap join that met a sort that memory refused: the
/// admission of its bytes within the call's budget, or a reservation of them,
/// was refused (`search::asof()`, `search::points_in_intervals()`,
/// `search::intervals_holding_points()`). Where the radix sort of the large
/// groups of `y` out of order was refused, the join sorted them in place;
/// where the sort of `x` of an as-of join's sorted merge that the sizes of the
/// tables call for was refused, it searched `y` for each row of `x`. Each
/// gives the same matches. The message
/// `join_sort_memory`, of the severity `info` and the kind `cost`, whose
/// condition class is `r8_cost`, states each refused sort and the path that
/// the join took in its place.
///
/// ```text
/// The as-of join sorted 1 large group of `y` in place (8,388,608 rows) in 150 ms, which takes about 1 to 6 times as long as the radix sort that its size calls for. [join_sort_memory]
///   With the radix sort of the large groups of `y`, the join needs about 412 MiB of memory, more than the 300 MiB that the setting "memory_limit" admits.
///   Suggestion: raise the setting "memory_limit" to the bytes that the call may take, or set it to `Inf`, which leaves the address space as the only bound; r8setting(key = "memory_limit") lists its sources;
///               order `y` by `id` and `t` before the join: the join reads a `y` in that order without a sort
/// ```
///
/// spec: R8/joins#memory
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SortMemory {
    /// The qualified name of the function, `R8::join_asof` or
    /// `R8::join_overlap`.
    pub function: String,
    /// The rows of `x`.
    pub x_rows: u64,
    /// The columns of `x` whose order the join reads without a sort: the
    /// keys of `by`, then the ordered column.
    pub columns: Vec<String>,
    /// The keys of `y`, whose order numbers the groups: `x` in the order of
    /// `columns` reads as sorted by group where `y` is in the order of these
    /// keys (the check of order of the as-of join).
    pub y_keys: Vec<String>,
    /// The ordered column of `y` that orders the rows of each group of `y`
    /// after `y_keys`: the as-of column, or of an overlap join the start of
    /// an interval or the point.
    pub y_ordered: String,
    /// Whether the join is an overlap join, which the headline names; an
    /// as-of join otherwise.
    pub overlap: bool,
    /// The refusal of the sort of `x` of an as-of join, in whose place the
    /// join searched `y`.
    pub x: Option<crate::memory::MemoryRefusal>,
    /// The large groups of `y` that the join sorted in place.
    pub y: Option<SortedInPlace>,
}

/// The large groups of `y` out of order that an as-of or an overlap join
/// sorted in place where memory refused the copies of R8's radix sort: their
/// count, their rows, the time of their sorts, and the first refusal, of the
/// admission of the sorts or of a reservation.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SortedInPlace {
    /// The groups sorted in place.
    pub groups: u64,
    /// Their rows.
    pub rows: u64,
    /// The longest time that one of the call's threads spent on the sorts in
    /// place, which the message states.
    pub time: std::time::Duration,
    /// The first refusal.
    pub refusal: crate::memory::MemoryRefusal,
}

/// The time of a sort in place of a large group of `y`
/// (`search::sort_in_place()`) against that of R8's radix sort on the
/// built-in count of threads, 4 on the Apple M5 of the measurement, as a
/// message states it after the time of the call's sorts: the least and the
/// greatest ratio, rounded, that `times_of_the_sorts_of_a_large_group`
/// measured over groups of 2^16 to 2^25 rows of random, narrow, and tied
/// integer and double keys (`joins/log/notes.md`, "The review's fixes of
/// J27"). spec: R8/joins#memory
const IN_PLACE_TIMES: &str = "1 to 6";

impl SortMemory {
    /// The code of the message, by which a host counts its calls.
    pub const CODE: &'static str = "join_sort_memory";

    /// The message.
    pub fn record(&self, s: &dyn Syntax) -> Diagnostic {
        let (x, y) = (s.name("x"), s.name("y"));
        let mut paths = Vec::new();
        let mut detail = Vec::new();
        if let Some(p) = &self.y {
            paths.push(format!(
                "sorted {} of {y} in place ({}) in {}, which takes about {IN_PLACE_TIMES} times as long as the radix sort that {} for",
                pluralize(p.groups, "large group", "large groups"),
                pluralize(p.rows, "row", "rows"),
                crate::message::duration(p.time.as_secs_f64()),
                if p.groups == 1 { "its size calls" } else { "their sizes call" },
            ));
            let subject = format!("With the radix sort of the large groups of {y}, the join");
            detail.push(format!("  {}", p.refusal.headline(&subject, s)));
        }
        if let Some(refusal) = &self.x {
            paths.push(format!(
                "searched {y} for each row of {x} in place of the sorted merge that the sizes of the tables call for"
            ));
            let subject = format!(
                "With the sort of the {} of {x}, the join",
                pluralize(self.x_rows, "row", "rows"),
            );
            detail.push(format!("  {}", refusal.headline(&subject, s)));
        }
        let refusal = self.y.as_ref().map(|p| &p.refusal).or(self.x.as_ref());
        let mut suggestions: Vec<Suggestion> = refusal
            .and_then(|r| r.setting_suggestion(s))
            .into_iter()
            .collect();
        let names = |columns: &[String]| -> String {
            and_list(&columns.iter().map(|c| s.name(c)).collect::<Vec<_>>())
        };
        // `y` in the order of its keys and its ordered column reads as
        // sorted in each group, and as in the order of its keys.
        let y_columns: Vec<String> = match self.y {
            Some(_) => self
                .y_keys
                .iter()
                .chain([&self.y_ordered])
                .cloned()
                .collect(),
            None => self.y_keys.clone(),
        };
        suggestions.push(Suggestion::words(match (self.x.is_some(), y_columns.is_empty()) {
            (true, true) => format!(
                "order {x} by {} before the join: the join reads an {x} in that order without a sort",
                names(&self.columns)
            ),
            (true, false) => format!(
                "order {x} by {}, and {y} by {}, before the join: the join reads tables in that order without a sort",
                names(&self.columns),
                names(&y_columns)
            ),
            (false, _) => format!(
                "order {y} by {} before the join: the join reads a {y} in that order without a sort",
                names(&y_columns)
            ),
        }));
        Diagnostic {
            code: Self::CODE.to_string(),
            kind: Kind::Cost,
            severity: Severity::Info,
            function: Some(self.function.clone()),
            headline: format!(
                "The {} join {}.",
                if self.overlap { "overlap" } else { "as-of" },
                paths.join(", and ")
            ),
            detail: Some(detail.join("\n")),
            expected: None,
            received: None,
            suggestions,
            problems: Vec::new(),
            cause: None,
        }
    }
}

/// The summary of the messages `join_sort_memory` that a command counted, by
/// function, each with its number of calls, whose message the command
/// printed once: `None` where it counted none.
///
/// ```text
/// `r8join_asof()` met a sort that memory refused in 3 further calls. [join_sort_memory_repeated]
/// ```
pub fn sort_repeated(calls: &[(String, u64)], s: &dyn Syntax) -> Option<Diagnostic> {
    let code = "join_sort_memory_repeated";
    Diagnostic::summary(code, Kind::Cost, calls, true, s, |f, further| match f {
        Some(f) => format!("{f} met a sort that memory refused in {further}."),
        None => format!("Calls met a sort that memory refused in {further}."),
    })
}

/// The intervals of the endpoint keys `start` and `end` of a table: the rows
/// of a missing or `NaN` endpoint, and those whose start is after their end,
/// each with their count and the first [`LISTED`] rows.
#[derive(Debug, Default)]
pub(super) struct Intervals {
    /// The rows of a missing or `NaN` endpoint: their count and the first.
    pub missing: (u64, Vec<u64>),
    /// The rows whose start is after their end: their count and the first.
    pub inverted: (u64, Vec<u64>),
}

impl Intervals {
    /// The intervals of the keys `start` and `end`.
    pub(super) fn of(start: &[u64], end: &[u64]) -> Intervals {
        use crate::table::keys::NAN_KEY;
        let mut out = Intervals::default();
        let note = |(n, first): &mut (u64, Vec<u64>), r: usize| {
            *n += 1;
            if first.len() < LISTED {
                first.push(r as u64);
            }
        };
        for (r, (&s, &e)) in start.iter().zip(end).enumerate() {
            if s >= NAN_KEY || e >= NAN_KEY {
                note(&mut out.missing, r);
            } else if s > e {
                note(&mut out.inverted, r);
            }
        }
        out
    }
}

/// The given call of the refusal of the ordered join `ordered`, for a
/// suggested call.
pub(super) fn given_of(ordered: Option<&Ordered<'_>>, given: &mut Given) {
    if let Some(o) = ordered {
        given.function = o.function();
        given.ordered = o.given();
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::table::keys::{double_key, integer_key};

    #[test]
    fn a_sort_that_memory_refuses_states_the_path_taken_and_what_to_do() {
        use crate::memory::{Limit, MemoryRefusal, Need};
        use crate::problem::r::RSyntax;
        let over = |part, bytes| MemoryRefusal::Over {
            need: Need::default().part(part, bytes),
            limit: Limit::Setting(300 << 20),
        };
        let m = SortMemory {
            function: "R8::join_asof".to_string(),
            x_rows: 10_000_000,
            columns: vec!["id".to_string(), "t".to_string()],
            y_keys: vec!["id".to_string()],
            y_ordered: "t".to_string(),
            overlap: false,
            x: Some(over(super::super::SORT_X, 412 << 20)),
            y: None,
        };
        let r = m.record(&RSyntax);
        assert_eq!((r.kind, r.severity), (Kind::Cost, Severity::Info));
        assert_eq!(
            r.render(&RSyntax),
            "The as-of join searched `y` for each row of `x` in place of the sorted merge that the sizes of the tables call for. [join_sort_memory]\n  \
             With the sort of the 10,000,000 rows of `x`, the join needs about 412 MiB of memory, more than the 300 MiB that the setting \"memory_limit\" admits.\n  \
             Suggestion: raise the setting \"memory_limit\" to the bytes that the call may take, or set it to `Inf`, which leaves the address space as the only bound; r8setting(key = \"memory_limit\") lists its sources;\n              \
             order `x` by `id` and `t`, and `y` by `id`, before the join: the join reads tables in that order without a sort"
        );
        // Without keys, the order of `x` alone.
        let alone = SortMemory {
            columns: vec!["t".to_string()],
            y_keys: Vec::new(),
            ..m.clone()
        };
        assert_eq!(
            alone.record(&RSyntax).suggestions[1].text(&RSyntax),
            "order `x` by `t` before the join: the join reads an `x` in that order without a sort"
        );
        // The large groups of `y` sorted in place.
        let placed = SortedInPlace {
            groups: 1,
            rows: 8_388_608,
            time: std::time::Duration::from_millis(150),
            refusal: over(super::super::SORT_Y, 420 << 20),
        };
        let y = SortMemory {
            x: None,
            y: Some(placed.clone()),
            ..m.clone()
        };
        assert_eq!(
            y.record(&RSyntax).render(&RSyntax),
            "The as-of join sorted 1 large group of `y` in place (8,388,608 rows) in 150 ms, which takes about 1 to 6 times as long as the radix sort that its size calls for. [join_sort_memory]\n  \
             With the radix sort of the large groups of `y`, the join needs about 420 MiB of memory, more than the 300 MiB that the setting \"memory_limit\" admits.\n  \
             Suggestion: raise the setting \"memory_limit\" to the bytes that the call may take, or set it to `Inf`, which leaves the address space as the only bound; r8setting(key = \"memory_limit\") lists its sources;\n              \
             order `y` by `id` and `t` before the join: the join reads a `y` in that order without a sort"
        );
        // Both sorts, in one message.
        let both = SortMemory {
            y: Some(SortedInPlace {
                groups: 3,
                ..placed.clone()
            }),
            ..m.clone()
        };
        let r = both.record(&RSyntax);
        assert_eq!(
            r.headline,
            "The as-of join sorted 3 large groups of `y` in place (8,388,608 rows) in 150 ms, which takes about 1 to 6 times as long as the radix sort that their sizes call for, and searched `y` for each row of `x` in place of the sorted merge that the sizes of the tables call for."
        );
        assert_eq!(
            r.detail.as_deref(),
            Some(
                "  With the radix sort of the large groups of `y`, the join needs about 420 MiB of memory, more than the 300 MiB that the setting \"memory_limit\" admits.\n  \
                 With the sort of the 10,000,000 rows of `x`, the join needs about 412 MiB of memory, more than the 300 MiB that the setting \"memory_limit\" admits."
            )
        );
        assert_eq!(
            r.suggestions[1].text(&RSyntax),
            "order `x` by `id` and `t`, and `y` by `id` and `t`, before the join: the join reads tables in that order without a sort"
        );
        // An overlap join, whose groups of `y` order by the start of each
        // interval.
        let overlap = SortMemory {
            function: "R8::join_overlap".to_string(),
            columns: Vec::new(),
            y_ordered: "start".to_string(),
            overlap: true,
            x: None,
            y: Some(placed.clone()),
            ..m.clone()
        };
        let r = overlap.record(&RSyntax);
        assert_eq!(
            r.headline,
            "The overlap join sorted 1 large group of `y` in place (8,388,608 rows) in 150 ms, which takes about 1 to 6 times as long as the radix sort that its size calls for."
        );
        assert_eq!(
            r.suggestions[1].text(&RSyntax),
            "order `y` by `id` and `start` before the join: the join reads a `y` in that order without a sort"
        );
        let repeated = |calls: &[(&str, u64)]| {
            let calls: Vec<(String, u64)> =
                calls.iter().map(|(f, n)| (f.to_string(), *n)).collect();
            sort_repeated(&calls, &RSyntax).map(|d| d.render(&RSyntax))
        };
        assert_eq!(repeated(&[]), None);
        assert_eq!(
            repeated(&[("R8::join_asof", 3)]).unwrap(),
            "`r8join_asof()` met a sort that memory refused in 3 further calls. [join_sort_memory_repeated]"
        );
        assert_eq!(
            repeated(&[("R8::join_asof", 3), ("R8::join", 1)]).unwrap(),
            "Calls met a sort that memory refused in 4 further calls. [join_sort_memory_repeated]\n  \
             `r8join_asof()`: 3 further calls\n  \
             `r8join()`: 1 further call"
        );
    }

    #[test]
    fn the_calls_that_met_a_missing_endpoint_are_summarized_by_function() {
        use crate::problem::RSyntax;
        let summary = |calls: &[(&str, u64)]| {
            let calls: Vec<(String, u64)> =
                calls.iter().map(|(f, n)| (f.to_string(), *n)).collect();
            repeated(&calls, &RSyntax).map(|d| d.render(&RSyntax))
        };
        assert_eq!(summary(&[]), None);
        assert_eq!(
            summary(&[("R8::join_overlap", 3)]).unwrap(),
            "`r8join_overlap()` met intervals of a missing endpoint in 3 further calls. [join_endpoints_missing_repeated]"
        );
        assert_eq!(
            summary(&[("R8::join_overlap", 1), ("R8::join_asof", 2)]).unwrap(),
            "Calls met intervals of a missing endpoint in 3 further calls. [join_endpoints_missing_repeated]\n  \
             `r8join_overlap()`: 1 further call\n  \
             `r8join_asof()`: 2 further calls"
        );
    }

    #[test]
    fn a_duration_converts_exactly_to_days_or_microseconds() {
        let d = |value, unit| MaxDistance::Duration { value, unit };
        let days = within(&d(30.0, DurationUnit::Days), ColumnKind::Date, "t", false);
        assert_eq!(days, Ok(Within::Keys(30)));
        let weeks = within(&d(2.0, DurationUnit::Weeks), ColumnKind::Date, "t", false);
        assert_eq!(weeks, Ok(Within::Keys(14)));
        let hours = within(
            &d(1.5, DurationUnit::Hours),
            ColumnKind::DateTime,
            "t",
            false,
        );
        assert_eq!(hours, Ok(Within::Keys(5_400_000_000)));
        // A decimal that names a whole number of the unit converts, whatever
        // the error of its double: 0.1 hours, 0.001 and 1.1 seconds, 48 hours
        // of dates.
        for (value, unit, kind, keys) in [
            (0.1, DurationUnit::Hours, ColumnKind::DateTime, 360_000_000),
            (0.001, DurationUnit::Seconds, ColumnKind::DateTime, 1_000),
            (
                1.1,
                DurationUnit::Seconds,
                ColumnKind::CivilDatetime,
                1_100_000,
            ),
            (0.1, DurationUnit::Seconds, ColumnKind::DateTime, 100_000),
            (48.0, DurationUnit::Hours, ColumnKind::Date, 2),
            (0.0, DurationUnit::Minutes, ColumnKind::DateTime, 0),
        ] {
            assert_eq!(
                within(&d(value, unit), kind, "t", false),
                Ok(Within::Keys(keys))
            );
        }
        for (value, unit, kind) in [
            (1.5, DurationUnit::Days, ColumnKind::Date),
            (36.0, DurationUnit::Hours, ColumnKind::Date),
            (0.1, DurationUnit::Microseconds, ColumnKind::DateTime),
            (1e-7, DurationUnit::Seconds, ColumnKind::DateTime),
            (0.1, DurationUnit::Weeks, ColumnKind::Date),
            (1.0000001, DurationUnit::Seconds, ColumnKind::DateTime),
        ] {
            assert!(matches!(
                within(&d(value, unit), kind, "t", false),
                Err(JoinRefusal::MaxDistance { problem, .. })
                    if matches!(*problem, DistanceProblem::NotExact { .. })
            ));
        }
        let problem = |m: &MaxDistance, kind| match within(m, kind, "t", false) {
            Err(JoinRefusal::MaxDistance { problem, .. }) => *problem,
            other => panic!("{other:?}"),
        };
        // A number that is not whole is refused for two columns of integers,
        // and columns that compare as doubles, of whole values, bound by its
        // whole part, which matches the same rows, an integer against a
        // double either way; a whole number beyond `u64::MAX` saturates.
        let (int, dbl) = (ColumnKind::Integer, ColumnKind::Double);
        assert_eq!(compared_kind(int, int), int);
        assert_eq!(compared_kind(int, dbl), dbl);
        assert_eq!(compared_kind(dbl, int), dbl);
        assert_eq!(
            compared_kind(ColumnKind::Date, ColumnKind::Date),
            ColumnKind::Date
        );
        assert_eq!(
            problem(&MaxDistance::Number(30.5), compared_kind(int, int)),
            DistanceProblem::NotWhole(30.5)
        );
        assert_eq!(
            within(
                &MaxDistance::Number(30.5),
                compared_kind(int, dbl),
                "t",
                false
            ),
            Ok(Within::Keys(30))
        );
        let number = |v: f64, kind, doubles| within(&MaxDistance::Number(v), kind, "t", doubles);
        assert_eq!(
            number(30.0, ColumnKind::Integer, false),
            Ok(Within::Keys(30))
        );
        assert_eq!(
            number(30.5, ColumnKind::Double, false),
            Ok(Within::Keys(30))
        );
        assert_eq!(
            number(30.5, ColumnKind::Double, true),
            Ok(Within::Doubles(30.5))
        );
        assert_eq!(
            number(1.84e19, ColumnKind::Integer, false),
            Ok(Within::Keys(18_400_000_000_000_000_000))
        );
        assert_eq!(
            number(1e30, ColumnKind::Integer, false),
            Ok(Within::Keys(u64::MAX))
        );
        // A duration beyond the keys of date-times leaves no row out.
        for (value, unit, kind) in [
            (1e15, DurationUnit::Days, ColumnKind::Date),
            (1e13, DurationUnit::Seconds, ColumnKind::DateTime),
        ] {
            assert_eq!(
                within(&d(value, unit), kind, "t", false),
                Ok(Within::Keys(u64::MAX))
            );
        }
        assert!(matches!(
            problem(&MaxDistance::Number(3.0), ColumnKind::DateTime),
            DistanceProblem::NumberForTimes { .. }
        ));
        assert!(matches!(
            problem(&d(3.0, DurationUnit::Days), ColumnKind::Double),
            DistanceProblem::DurationForNumbers { .. }
        ));
        assert!(matches!(
            problem(&MaxDistance::Number(-1.0), ColumnKind::Double),
            DistanceProblem::Negative(_)
        ));
        assert!(matches!(
            problem(&MaxDistance::Number(f64::INFINITY), ColumnKind::Double),
            DistanceProblem::NotFinite(_)
        ));
    }

    #[test]
    fn a_distance_of_doubles_compares_exactly() {
        let w = Within::Doubles(0.1);
        let k = |v: f64| double_key(v);
        assert!(w.holds(k(0.3), k(0.2)));
        // The exact difference of the doubles 0.3 and 0.1 is below the double 0.2.
        assert!(Within::Doubles(0.2).holds(k(0.3), k(0.1)));
        // 1 + 2^-60 rounds to 1: the rounded difference equals the distance, and
        // the exact difference exceeds it.
        let tiny = 2f64.powi(-60);
        assert!(!Within::Doubles(1.0).holds(k(1.0), k(-tiny)));
        assert!(Within::Doubles(1.0).holds(k(1.0), k(tiny)));
        assert!(Within::Doubles(0.0).holds(k(f64::INFINITY), k(f64::INFINITY)));
        assert!(!Within::Doubles(1e308).holds(k(f64::INFINITY), k(0.0)));
        let i = |v: i64| integer_key(v);
        assert!(Within::Keys(2).holds(i(5), i(3)) && !Within::Keys(2).holds(i(5), i(2)));
    }

    #[test]
    fn an_overlap_names_one_point_and_one_interval_and_states_bounds() {
        let ends = ["start", "end"];
        let call = |point, endpoints_y, endpoints, point_y, bounds| {
            Ordered::Overlap(Overlap {
                point,
                point_y,
                endpoints,
                endpoints_y,
                bounds,
            })
        };
        let shape = call(
            Some("t"),
            Some(&ends[..]),
            None,
            None,
            Some(Bounds::ClosedOpen),
        )
        .shape()
        .unwrap();
        assert_eq!((shape.x, shape.y), (vec!["t"], vec!["start", "end"]));
        assert!(matches!(
            shape.kind,
            ShapeKind::PointInY(Bounds::ClosedOpen)
        ));
        let shape = call(None, None, Some(&ends[..]), Some("t"), Some(Bounds::Closed))
            .shape()
            .unwrap();
        assert!(matches!(shape.kind, ShapeKind::IntervalInX(Bounds::Closed)));
        assert_eq!(
            call(Some("t"), Some(&ends[..]), None, None, None)
                .shape()
                .unwrap_err(),
            JoinRefusal::BoundsMissing
        );
        assert!(matches!(
            call(Some("t"), None, None, Some("u"), Some(Bounds::Open)).shape(),
            Err(JoinRefusal::OverlapSides { .. })
        ));
        assert!(matches!(
            call(Some("t"), Some(&ends[..1]), None, None, Some(Bounds::Open)).shape(),
            Err(JoinRefusal::EndpointsCount { count: 1, .. })
        ));
    }
}

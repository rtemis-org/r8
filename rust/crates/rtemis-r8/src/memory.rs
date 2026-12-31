//! The memory of a call: the bytes that a table operation allocates at its
//! peak, by part ([`Need`]); the memory that the machine has available at the
//! call ([`read()`]); and the rule that runs the call, runs it with the message
//! `memory_share`, or refuses it ([`admit()`], [`check()`]).
//!
//! A table operation whose allocation grows with its result computes its need
//! from the counts it holds before it allocates, in saturating `u64`
//! arithmetic, so that a count beyond the target's `usize` saturates where it
//! would wrap. A step whose need follows from the values it reads, as the
//! index of the groups of a grouping of rows, admits each allocation as it
//! makes it, within a [`Budget`] that holds the need of the call before the
//! step. The limit is the setting `memory_limit` ([`MemoryLimit`]): a
//! number of bytes that the setting states, `Inf` for none, or, by default, the
//! memory available at the call, a reading of the machine's current use. The
//! rule:
//!
//! | Need | Outcome |
//! |---|---|
//! | below [`FLOOR`], under the built-in limit | the call runs; nothing is read |
//! | at most half the limit | the call runs |
//! | above half the limit, at most the limit | the call runs, with the message `memory_share` of the kind `cost` |
//! | above the limit | the refusal of the operation (`pivot_memory`, `join_memory`, `unpivot_memory`, `summarize_memory`, `map_memory`, `set_memory`, and `table_memory` for every other function) |
//! | above the address space of the target | the same refusal, whatever the setting |
//!
//! A limit that the setting states applies at every size; the floor keeps a
//! small call under the built-in limit from reading the machine.
//!
//! The readings ([`read()`]): on Linux, `MemAvailable` of `/proc/meminfo` and,
//! for each level of the process's cgroup (v2 and v1), its limit less the
//! memory it holds outside its inactive file pages, the smallest; on macOS, the
//! free, inactive, and purgeable pages of `host_statistics64()`, the memory
//! that the kernel reclaims without compressing the active pages of other
//! programs, and `hw.memsize` for the machine's total; on Windows, the
//! smaller of the physical memory available and the commit charge left
//! (`GlobalMemoryStatusEx()`). Elsewhere, as under webR, and where a read
//! fails, the reading is none, the call runs under the fixed bounds alone, and
//! no text states a number that was not read. The functions are declared here,
//! without a crate: `libc` is an optional dependency of the feature
//! `resources`, and the reading holds in every build.
//!
//! Each allocation of an operation whose size follows from the data uses
//! `try_reserve_exact()` ([`try_vec()`]), and a failure is the same refusal,
//! naming the part ([`MemoryRefusal::Failed`]): the backstop where a platform
//! refuses an allocation beyond what memory can back (Windows, WebAssembly,
//! Linux under `RLIMIT_AS`).

use std::borrow::Cow;
use std::collections::HashMap;
use std::hash::{BuildHasher, Hash};

use crate::diagnostic::call::{call, named};
use crate::diagnostic::{
    Diagnostic, Kind, Object, PairKind, Received, Refusal, Severity, Suggestion,
};
use crate::message::pluralize;
use crate::metadata::ColumnKind;
use crate::problem::{Lit, Syntax};
use crate::text::format_size;

/// The need below which a call under the built-in limit reads nothing and
/// runs: 64 MiB.
pub const FLOOR: u64 = 64 << 20;

/// The bytes that the address space of the target holds in one process: a little below
/// 4 GiB on a 32-bit target such as WebAssembly, and `isize::MAX` elsewhere. A need above
/// it is refused whatever the setting. One allocation holds at most `isize::MAX` bytes,
/// 2 GiB on a 32-bit target, by the refusal of the allocation itself
/// ([`MemoryRefusal::Failed`]): a need is the sum of many.
pub const ADDRESS_SPACE: u64 = address_space(usize::BITS);

/// [`ADDRESS_SPACE`] of a target whose addresses have `bits` bits.
const fn address_space(bits: u32) -> u64 {
    match bits {
        32 => u32::MAX as u64,
        _ => i64::MAX as u64,
    }
}

/// The bytes of one cell of a column of the kind `kind` in the host's layout:
/// 4 for a logical, an integer, and a factor's code; 8 for a double, a date, a
/// date-time, a civil date-time, and a text, whose cell is the reference to a
/// string that the input holds; 8 for a column of no kind. R's vectors have
/// this layout, and so do Arrow's arrays of numbers.
pub fn cell_bytes(kind: Option<ColumnKind>) -> u64 {
    match kind {
        Some(ColumnKind::Logical | ColumnKind::Integer | ColumnKind::Factor { .. }) => 4,
        _ => 8,
    }
}

/// The bytes of `count` elements of `width` bytes, saturating.
pub fn bytes(count: u64, width: u64) -> u64 {
    count.saturating_mul(width)
}

/// The bytes that a call allocates at its peak, by part, each named for the
/// messages: "the new columns", "the placement of the rows". A name that quotes a
/// text of the user, such as a column's, is owned.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct Need {
    /// The parts, each its name and its bytes.
    pub parts: Vec<(Cow<'static, str>, u64)>,
}

impl Need {
    /// The need with the part `name` of `bytes` added.
    pub fn part(mut self, name: impl Into<Cow<'static, str>>, bytes: u64) -> Need {
        self.parts.push((name.into(), bytes));
        self
    }

    /// The parts, each its name and its bytes, of a need whose names are fixed.
    #[cfg(test)]
    pub(crate) fn fixed_parts(&self) -> Vec<(&'static str, u64)> {
        let fixed = |(name, bytes): &(Cow<'static, str>, u64)| match name {
            Cow::Borrowed(name) => (*name, *bytes),
            Cow::Owned(name) => panic!("`{name}` is an owned name"),
        };
        self.parts.iter().map(fixed).collect()
    }

    /// The bytes of every part, saturating.
    pub fn total(&self) -> u64 {
        self.parts
            .iter()
            .fold(0u64, |t, (_, b)| t.saturating_add(*b))
    }

    /// The parts in words, the largest first and the parts of no byte left
    /// out: `4.00 GiB for the new columns and 12.0 MiB for the id columns`.
    pub fn parts_text(&self) -> String {
        let mut parts: Vec<&(Cow<'_, str>, u64)> =
            self.parts.iter().filter(|(_, b)| *b > 0).collect();
        parts.sort_by_key(|p| std::cmp::Reverse(p.1));
        let words: Vec<String> = parts
            .iter()
            .map(|(name, b)| format!("{} for {name}", format_size(*b)))
            .collect();
        match words.as_slice() {
            [] => String::new(),
            [one] => one.clone(),
            [a, b] => format!("{a} and {b}"),
            [rest @ .., last] => format!("{}, and {last}", rest.join(", ")),
        }
    }
}

/// The setting `memory_limit` of a call, as its host read it.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub enum MemoryLimit {
    /// The built-in value: the memory available at the call, read from the
    /// machine where the need reaches [`FLOOR`].
    #[default]
    Available,
    /// A number of bytes that the setting states, which replaces the reading.
    Bytes(u64),
    /// `Inf`: no limit of memory; the address space alone bounds the call.
    Unlimited,
}

impl MemoryLimit {
    /// The setting of a number of bytes as a host holds it: `Inf` is
    /// [`MemoryLimit::Unlimited`], and a number at least 0 its whole bytes,
    /// rounded down; `None` for a negative number and `NaN`.
    pub fn of_number(x: f64) -> Option<MemoryLimit> {
        if x.is_nan() || x < 0.0 {
            None
        } else if x.is_infinite() {
            Some(MemoryLimit::Unlimited)
        } else {
            Some(MemoryLimit::Bytes(x as u64))
        }
    }

    /// Whether a need of `total` bytes runs under the setting without a message,
    /// whatever the machine's memory: below [`FLOOR`] under the built-in value, at
    /// most half of a stated limit, and at most the address space.
    fn is_quiet(self, total: u64) -> bool {
        match self {
            MemoryLimit::Available => total < FLOOR,
            MemoryLimit::Bytes(b) => total <= b / 2 && total <= ADDRESS_SPACE,
            MemoryLimit::Unlimited => total <= ADDRESS_SPACE,
        }
    }
}

/// The line of the message of the built-in `memory_limit` where the machine
/// gives no reading of its memory.
pub const NO_READING: &str = "The machine gives no reading of its memory: a call is bounded by the address space alone, and an allocation that the platform refuses refuses the call.";

/// The value of the setting `memory_limit` as a message writes it: `Inf`, or
/// the bytes in binary units followed by the exact count, `1000 B`,
/// `13.9 GiB (14,925,234,176 B)`.
pub fn limit_text(x: f64) -> String {
    if x.is_infinite() {
        "Inf".to_string()
    } else {
        crate::text::format_size_with_bytes(x.max(0.0) as u64)
    }
}

/// Where a reading of memory comes from.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Origin {
    /// `MemAvailable` and `MemTotal` of Linux's `/proc/meminfo`.
    Meminfo,
    /// The limit of the process's cgroup at this path, under
    /// `/sys/fs/cgroup`, and the memory that the cgroup holds.
    Cgroup(String),
    /// macOS's `host_statistics64()` and `hw.memsize`.
    HostStatistics,
    /// Windows's `GlobalMemoryStatusEx()`.
    MemoryStatus,
}

impl Origin {
    /// The origin in words: "`/proc/meminfo`", "the cgroup `/user.slice`".
    pub fn text(&self) -> String {
        match self {
            Origin::Meminfo => "`MemAvailable` of `/proc/meminfo`".to_string(),
            Origin::Cgroup(path) => format!("the cgroup `{path}`"),
            Origin::HostStatistics => {
                "the free, inactive, and purgeable pages of `host_statistics64()`".to_string()
            }
            Origin::MemoryStatus => "`GlobalMemoryStatusEx()`".to_string(),
        }
    }
}

/// A reading of the machine's memory at a call.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct Reading {
    /// The bytes available to a new allocation without swapping, and where
    /// they were read; `None` where the machine gave no reading.
    pub available: Option<(u64, Origin)>,
    /// The bytes of the machine, or of the cgroup whose limit is smaller, and
    /// where they were read; `None` where the machine gave no reading.
    pub total: Option<(u64, Origin)>,
}

impl Reading {
    /// The limit of the reading: the bytes available, or the total where the
    /// machine gave no available memory; `None` where it gave neither.
    pub fn limit(&self) -> Option<u64> {
        self.available
            .as_ref()
            .or(self.total.as_ref())
            .map(|(b, _)| *b)
    }

    /// The reading in words, for the message of the setting: "13.9 GiB
    /// available of 32.0 GiB, read from ... at the call, a reading of the
    /// machine's current use"; `None` where the machine gave no reading.
    pub fn text(&self) -> Option<String> {
        let total = self.total.as_ref().map(|(b, o)| match o {
            Origin::Cgroup(_) => format!("{}, the limit of {}", format_size(*b), o.text()),
            _ => format!("{} of the machine", format_size(*b)),
        });
        match (&self.available, total) {
            (Some((a, o)), Some(t)) => Some(format!(
                "{} available, read from {} at the call, a reading of the machine's current use, of {t}.",
                format_size(*a),
                o.text()
            )),
            (Some((a, o)), None) => Some(format!(
                "{} available, read from {} at the call, a reading of the machine's current use.",
                format_size(*a),
                o.text()
            )),
            (None, Some(t)) => Some(format!(
                "No available memory was read; the limit is the total, {t}."
            )),
            (None, None) => None,
        }
    }
}

/// The limit that a call compares its need with.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Limit {
    /// The bytes that the setting `memory_limit` states.
    Setting(u64),
    /// The machine's reading at the call, which gives a limit
    /// ([`Reading::limit()`]).
    Read(Reading),
}

impl Limit {
    /// The bytes of the limit; `None` for a reading that gives none.
    pub fn bytes(&self) -> Option<u64> {
        match self {
            Limit::Setting(b) => Some(*b),
            Limit::Read(r) => r.limit(),
        }
    }

    /// The limit in words, after "of the": "13.9 GiB of memory available at
    /// the call, a reading of the machine's current use", "1000 B that the
    /// setting `"memory_limit"` states".
    fn text(&self, s: &dyn Syntax) -> String {
        match self {
            Limit::Setting(b) => format!("{} that {} states", format_size(*b), setting_name(s)),
            Limit::Read(r) => match (&r.available, &r.total) {
                (Some((a, _)), _) => format!(
                    "{} of memory available at the call, a reading of the machine's current use",
                    format_size(*a)
                ),
                (None, Some((t, Origin::Cgroup(path)))) => format!(
                    "{} to which the cgroup `{path}` limits the process",
                    format_size(*t)
                ),
                (None, Some((t, _))) => format!("{} of memory of the machine", format_size(*t)),
                (None, None) => "memory available".to_string(),
            },
        }
    }
}

/// The setting as a text names it: `the setting "memory_limit"`, or
/// `` `memory_limit` `` in a host where the limit is an argument of a call alone.
fn setting_name(s: &dyn Syntax) -> String {
    match s.has("R8::setting") {
        true => format!(
            "the setting {}",
            s.lit(&Lit::Str("memory_limit".to_string()))
        ),
        false => s.name("memory_limit"),
    }
}

/// A call whose need is above half its limit, at most the limit: the facts
/// of the message `memory_share`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct MemoryShare {
    /// The qualified name of the call's function, such as `R8::pivot`.
    pub function: String,
    /// The call's need.
    pub need: Need,
    /// The limit.
    pub limit: Limit,
}

impl MemoryShare {
    /// The share of the limit that the need takes, in whole percent.
    fn percent(&self) -> u64 {
        let limit = self.limit.bytes().unwrap_or(0).max(1);
        ((self.need.total() as f64 / limit as f64) * 100.0).round() as u64
    }

    /// The message `memory_share`, of the severity `info` and the kind
    /// `cost`, whose condition class is `r8_cost`:
    ///
    /// ```text
    /// `r8pivot()` allocates about 9.18 GiB, 66% of the 13.9 GiB of memory available at the call, a reading of the machine's current use. [memory_share]
    ///   9.00 GiB for the new columns and 183 MiB for the id columns.
    /// ```
    pub fn record(&self, s: &dyn Syntax) -> Diagnostic {
        Diagnostic {
            function: Some(self.function.clone()),
            detail: Some(format!("  {}.", self.need.parts_text())),
            ..Diagnostic::new(
                "memory_share",
                Kind::Cost,
                Severity::Info,
                format!(
                    "{} allocates about {}, {}% of the {}.",
                    named(&self.function, s),
                    format_size(self.need.total()),
                    self.percent(),
                    self.limit.text(s)
                ),
            )
        }
        .checked()
    }
}

/// The message of the calls that a command counted, each function with its
/// number of calls, whose message `memory_share` the command printed once:
/// `None` where it counted none.
///
/// ```text
/// `r8pivot()` allocated more than half of its memory limit in 3 further calls. [memory_share_repeated]
/// ```
pub fn repeated(calls: &[(String, u64)], s: &dyn Syntax) -> Option<Diagnostic> {
    let code = "memory_share_repeated";
    Diagnostic::summary(code, Kind::Cost, calls, true, s, |f, further| match f {
        Some(f) => format!("{f} allocated more than half of its memory limit in {further}."),
        None => format!("Calls allocated more than half of their memory limit in {further}."),
    })
}

/// A call that its memory refuses, before it allocates by the data.
#[derive(Debug, Clone, PartialEq, Eq)]
#[non_exhaustive]
pub enum MemoryRefusal {
    /// A need above the limit.
    Over {
        /// The need, by part.
        need: Need,
        /// The limit.
        limit: Limit,
    },
    /// A need above the address space of the target ([`ADDRESS_SPACE`]).
    AddressSpace {
        /// The need, by part.
        need: Need,
    },
    /// An allocation that the allocator refused.
    Failed {
        /// The part that the allocation holds.
        part: &'static str,
        /// Its bytes.
        bytes: u64,
    },
}

/// `function -> (code, subject)`: the code of the refusal of the memory of a call of
/// `function`, a qualified name, and its work as the headline names it, such as
/// `join_memory` and "The join". `table_memory` is the code of every function
/// without one of its own, which the field `function` of the record names.
pub(crate) fn refusal_of(function: &str) -> (&'static str, &'static str) {
    match function {
        "R8::join" => ("join_memory", "The join"),
        "R8::pivot" => ("pivot_memory", "The pivot"),
        "R8::unpivot" => ("unpivot_memory", "The unpivot"),
        "R8::summarize" => ("summarize_memory", "The summary"),
        "R8::map" => ("map_memory", "The map"),
        "R8::set" => ("set_memory", "The computation"),
        _ => ("table_memory", "The result"),
    }
}

/// The memory of the table that a call of `function` makes, which is refused.
#[doc(hidden)]
#[derive(Debug)]
pub struct CallMemory<'a> {
    /// The qualified name of the function, `None` for a column made by itself.
    pub function: Option<&'a str>,
    /// The refusal, with the need by part.
    pub memory: &'a MemoryRefusal,
    /// The rows of the table `x` of the call, `None` where it has none.
    pub rows: Option<u64>,
}

impl Refusal for CallMemory<'_> {
    fn code(&self) -> String {
        refusal_of(self.function.unwrap_or_default()).0.to_string()
    }

    fn kind(&self) -> PairKind {
        PairKind::Value
    }

    fn headline(&self, s: &dyn Syntax) -> String {
        let subject = refusal_of(self.function.unwrap_or_default()).1;
        self.memory.headline(subject, self.function, s)
    }

    fn expected(&self, s: &dyn Syntax) -> String {
        self.memory.expected(s)
    }

    fn received(&self, _s: &dyn Syntax) -> Received {
        Received {
            text: Some(self.memory.need_text()),
            ..Received::of(Object::Other)
        }
    }

    fn detail(&self, s: &dyn Syntax) -> Option<String> {
        let rows = |n| rows_text(n, s);
        self.memory
            .detail(|| self.rows.map(rows).unwrap_or_default())
            .filter(|line| !line.is_empty())
    }

    fn suggestions(&self, s: &dyn Syntax) -> Vec<Suggestion> {
        self.memory.suggestion(s).into_iter().collect()
    }

    fn function(&self) -> Option<String> {
        self.function.map(str::to_string)
    }
}

/// `(rows, syntax) -> line`: the line of a table's rows under the headline of
/// an allocation that failed ([`MemoryRefusal::detail()`]).
pub(crate) fn rows_text(rows: u64, s: &dyn Syntax) -> String {
    format!("  {} has {}.", s.name("x"), pluralize(rows, "row", "rows"))
}

/// `(rows, x_rows, syntax) -> line`: [`rows_text()`] of a call that counts
/// the rows of its result.
pub(crate) fn result_rows_text(rows: u64, x_rows: u64, s: &dyn Syntax) -> String {
    format!(
        "  The result has {}, from the {} of {}.",
        pluralize(rows, "row", "rows"),
        pluralize(x_rows, "row", "rows"),
        s.name("x")
    )
}

impl MemoryRefusal {
    /// The headline of the refusal of `subject`, such as "The pivot": "The
    /// pivot needs about 60.0 GiB of memory, more than the 13.9 GiB available
    /// at the call."; where the need is above the machine's total, or the
    /// cgroup's limit, the headline states that total. An allocation that failed
    /// names the call of `function`, a qualified name: "`r8pivot()` ran out of
    /// memory: it needed at least 60.0 GiB more.", the bytes beyond those that
    /// the call held.
    pub fn headline(&self, subject: &str, function: Option<&str>, s: &dyn Syntax) -> String {
        match self {
            MemoryRefusal::Over { need, limit } => {
                let n = format_size(need.total());
                let above_total = match limit {
                    Limit::Read(r) => r.total.as_ref().filter(|(t, _)| need.total() > *t),
                    Limit::Setting(_) => None,
                };
                match (limit, above_total) {
                    (_, Some((t, Origin::Cgroup(path)))) => format!(
                        "{subject} needs about {n} of memory, more than the {} to which the cgroup `{path}` limits the process.",
                        format_size(*t)
                    ),
                    (_, Some((t, _))) => format!(
                        "{subject} needs about {n} of memory, more than the {} of the machine.",
                        format_size(*t)
                    ),
                    (Limit::Setting(b), None) => format!(
                        "{subject} needs about {n} of memory, more than the {} that {} admits.",
                        format_size(*b),
                        setting_name(s)
                    ),
                    (Limit::Read(_), None) => format!(
                        "{subject} needs about {n} of memory, more than the {}.",
                        limit.text(s)
                    ),
                }
            }
            MemoryRefusal::AddressSpace { need } => format!(
                "{subject} needs about {} of memory, more than the {} that the address space of this platform holds.",
                format_size(need.total()),
                format_size(ADDRESS_SPACE)
            ),
            MemoryRefusal::Failed { bytes, .. } => format!(
                "{} ran out of memory: it needed at least {} more.",
                function.map_or("The call".to_string(), |f| named(f, s)),
                format_size(*bytes)
            ),
        }
    }

    /// The lines under the headline of an allocation that failed, which
    /// `counts` gives, such as the rows of the call's table; `None` for a need
    /// that is refused, whose record states what the call admits and what it
    /// needs ([`Refusal::detail`]).
    pub fn detail(&self, counts: impl FnOnce() -> String) -> Option<String> {
        matches!(self, MemoryRefusal::Failed { .. }).then(counts)
    }

    /// The line Expected: "at most 13.9 GiB, the memory available at the
    /// call, a reading of the machine's current use"; empty for an allocation
    /// that failed, whose record has no such line ([`MemoryRefusal::detail()`]).
    pub fn expected(&self, s: &dyn Syntax) -> String {
        match self {
            MemoryRefusal::Over {
                limit: Limit::Setting(b),
                ..
            } => format!("at most {}, {}", format_size(*b), setting_name(s)),
            MemoryRefusal::Over {
                limit: Limit::Read(r),
                ..
            } => match (&r.available, &r.total) {
                (Some((a, _)), Some((t, o))) => format!(
                    "at most {}, the memory available at the call, a reading of the machine's current use, of {} {}",
                    format_size(*a),
                    format_size(*t),
                    match o {
                        Origin::Cgroup(path) =>
                            format!("to which the cgroup `{path}` limits the process"),
                        _ => "of the machine".to_string(),
                    }
                ),
                (Some((a, _)), None) => format!(
                    "at most {}, the memory available at the call, a reading of the machine's current use",
                    format_size(*a)
                ),
                (None, Some((t, _))) => {
                    format!("at most {}, the memory of the machine", format_size(*t))
                }
                (None, None) => "a need within the memory available".to_string(),
            },
            MemoryRefusal::AddressSpace { .. } => format!(
                "at most {}, the address space of this platform",
                format_size(ADDRESS_SPACE)
            ),
            MemoryRefusal::Failed { .. } => String::new(),
        }
    }

    /// The need in words, for the line Received: "about 60.0 GiB: 40.0 GiB
    /// for the new columns and 20.0 GiB for the placement of the rows".
    pub fn need_text(&self) -> String {
        match self {
            MemoryRefusal::Over { need, .. } | MemoryRefusal::AddressSpace { need } => {
                let parts = need.parts_text();
                if parts.is_empty() {
                    format!("about {}", format_size(need.total()))
                } else {
                    format!("about {}: {parts}", format_size(need.total()))
                }
            }
            MemoryRefusal::Failed { part, bytes } => {
                format!("{} for {part}", format_size(*bytes))
            }
        }
    }

    /// The suggestion for the refusal: for a need above the limit, the setting that
    /// admits the call; for an allocation that failed, which no setting grants, a
    /// smaller call, or, outside WebAssembly, whose memory no other program
    /// holds, more free memory; none for a need above the address space.
    pub fn suggestion(&self, s: &dyn Syntax) -> Option<Suggestion> {
        match self {
            MemoryRefusal::AddressSpace { .. } => None,
            MemoryRefusal::Failed { .. } => {
                Some(Suggestion::words(if cfg!(target_family = "wasm") {
                    "use fewer rows or columns"
                } else {
                    "use fewer rows or columns, or close other programs that hold much memory"
                }))
            }
            MemoryRefusal::Over { .. } if !s.has("R8::setting") => {
                Some(Suggestion::words(format!(
                    "raise {}, the bytes that the call may take",
                    s.name("memory_limit")
                )))
            }
            MemoryRefusal::Over { .. } => Some(Suggestion::words(format!(
                "raise {} to the bytes that the call may take, or set it to `Inf`, which leaves the address space as the only bound; {} lists its sources",
                setting_name(s),
                s.call(&call(
                    "R8::setting",
                    &[(
                        "key",
                        crate::diagnostic::call::CallExpr::from("memory_limit")
                    )]
                ))
            ))),
        }
    }
}

/// The rule of a need and a limit, which reads nothing: a need above the
/// address space or above the limit is refused; above half the limit, the
/// call runs with the facts of the message `memory_share`; otherwise it runs.
/// A limit that a reading does not give leaves the address space alone.
pub fn admit(
    function: &str,
    need: &Need,
    limit: &Limit,
) -> Result<Option<MemoryShare>, MemoryRefusal> {
    let total = need.total();
    if total > ADDRESS_SPACE {
        return Err(MemoryRefusal::AddressSpace { need: need.clone() });
    }
    let Some(bytes) = limit.bytes() else {
        return Ok(None);
    };
    if total > bytes {
        return Err(MemoryRefusal::Over {
            need: need.clone(),
            limit: limit.clone(),
        });
    }
    if total > bytes / 2 {
        return Ok(Some(MemoryShare {
            function: function.to_string(),
            need: need.clone(),
            limit: limit.clone(),
        }));
    }
    Ok(None)
}

/// The rule of [`admit()`] for a call of `function` under the setting
/// `setting`: a stated number of bytes is the limit at every size; `Inf`
/// leaves the address space alone; the built-in value reads the machine by
/// `read` where the need reaches [`FLOOR`], and below it the call runs.
pub fn check_with(
    function: &str,
    need: &Need,
    setting: MemoryLimit,
    read: impl FnOnce() -> Reading,
) -> Result<Option<MemoryShare>, MemoryRefusal> {
    match setting {
        MemoryLimit::Bytes(b) => admit(function, need, &Limit::Setting(b)),
        MemoryLimit::Unlimited => {
            if need.total() > ADDRESS_SPACE {
                Err(MemoryRefusal::AddressSpace { need: need.clone() })
            } else {
                Ok(None)
            }
        }
        MemoryLimit::Available if need.total() < FLOOR => Ok(None),
        MemoryLimit::Available => admit(function, need, &Limit::Read(read())),
    }
}

/// [`check_with()`], with the machine read at the call ([`read()`]).
pub fn check(
    function: &str,
    need: &Need,
    setting: MemoryLimit,
) -> Result<Option<MemoryShare>, MemoryRefusal> {
    check_with(function, need, setting, read)
}

/// The facts of the message `memory_share` of a call of `function` that allocates
/// `total` bytes, by the parts of `need`, for a need that no limit refuses: one
/// above half the limit of `setting`, or above the limit. The machine is read by
/// `read` where the setting is the built-in value and the bytes reach [`FLOOR`],
/// and `need` runs where they can exceed half the limit.
pub fn share_of(
    function: &str,
    total: u64,
    need: impl FnOnce() -> Need,
    setting: MemoryLimit,
    read: impl FnOnce() -> Reading,
) -> Option<MemoryShare> {
    if setting.is_quiet(total) {
        return None;
    }
    let limit = match setting {
        MemoryLimit::Bytes(b) => Limit::Setting(b),
        MemoryLimit::Available => Limit::Read(read()),
        MemoryLimit::Unlimited => return None,
    };
    (total > limit.bytes()? / 2).then(|| MemoryShare {
        function: function.to_string(),
        need: need(),
        limit,
    })
}

/// The part of a call's need that a grouping of its rows allocates in
/// proportion to the rows: the group of each row and its copy, the keys of
/// the key columns, and the facts of each group, at most one a row
/// ([`crate::rules::calc::grouping_bytes()`]).
pub const GROUPING: &str = "the grouping of the rows";

/// The part of a call's need that the index of the groups of a grouping of
/// rows holds, whose size follows from the values that the grouping reads: a
/// direct index of the places of the keys' values, or a hash of the distinct
/// keys ([`crate::rules::calc::groups_of()`]).
pub const GROUP_INDEX: &str = "the index of the groups";

/// The columns that `nan_to_missing()` writes, with a missing value for each `NaN`.
pub const WITHOUT_NAN: &str = "the columns without NaN";

/// The memory that a step of a call may allocate beyond the need that the
/// call holds before it: the call's function, that need, and the setting
/// `memory_limit`. The step admits each allocation that the data sizes
/// before it allocates ([`Budget::admit()`]): the need held, with the bytes
/// that the step holds then as one more part, under the rule of
/// [`check_with()`]. Under the built-in limit, a need below [`FLOOR`] reads
/// nothing, and the first need that reaches it reads the machine, once for
/// the budget and every budget that holds more of its need
/// ([`Budget::holding()`]). The budget keeps the facts of the message
/// `memory_share` of the largest need above half the limit that it admits
/// ([`Budget::share()`]). The threads of a step share it.
#[derive(Debug, Clone)]
pub struct Budget<'f> {
    /// The qualified name of the call's function, such as `R8::summarize`.
    function: &'f str,
    /// The need that the call holds before the step, by part.
    need: Need,
    /// The bytes of `need`.
    held: u64,
    /// The setting `memory_limit`.
    setting: MemoryLimit,
    /// The reading of the machine and the message, which the budgets of one
    /// call share.
    shared: std::sync::Arc<Shared>,
}

/// What the budgets of one call share: the reader of the machine, its
/// reading once read, and the facts of the message `memory_share` of the
/// largest need above half the limit.
#[derive(Debug)]
struct Shared {
    read: fn() -> Reading,
    reading: std::sync::OnceLock<Reading>,
    share: std::sync::Mutex<Option<MemoryShare>>,
}

impl<'f> Budget<'f> {
    /// The budget of a call of `function` under the setting `setting`, which
    /// holds no need yet and reads the machine by [`read()`].
    pub fn new(function: &'f str, setting: MemoryLimit) -> Budget<'f> {
        Budget::with_reader(function, setting, read)
    }

    /// [`Budget::new()`], whose reading of the machine is `read`.
    pub fn with_reader(
        function: &'f str,
        setting: MemoryLimit,
        read: fn() -> Reading,
    ) -> Budget<'f> {
        Budget {
            function,
            need: Need::default(),
            held: 0,
            setting,
            shared: std::sync::Arc::new(Shared {
                read,
                reading: std::sync::OnceLock::new(),
                share: std::sync::Mutex::new(None),
            }),
        }
    }

    /// The qualified name of the call's function.
    pub fn function(&self) -> &'f str {
        self.function
    }

    /// The budget whose need holds the part `part` of `bytes` beside the
    /// need of this one, with the same reading and message.
    pub fn holding(&self, part: impl Into<Cow<'static, str>>, bytes: u64) -> Budget<'f> {
        Budget {
            need: self.need.clone().part(part, bytes),
            held: self.held.saturating_add(bytes),
            ..self.clone()
        }
    }

    /// Admits `bytes` more of the part `part`, the bytes that the step holds
    /// with an allocation it is about to make, beside the need held: a need
    /// above the limit or the address space is the refusal
    /// [`MemoryRefusal::Over`] or [`MemoryRefusal::AddressSpace`], and a need
    /// above half the limit is kept for the message `memory_share`. A need
    /// that no limit can refuse or message returns without building it.
    pub fn admit(
        &self,
        part: impl Into<Cow<'static, str>>,
        bytes: u64,
    ) -> Result<(), MemoryRefusal> {
        let total = self.held.saturating_add(bytes);
        if self.setting.is_quiet(total) {
            return Ok(());
        }
        let need = self.need.clone().part(part, bytes);
        let shared = &self.shared;
        let read = || shared.reading.get_or_init(shared.read).clone();
        if let Some(share) = check_with(self.function, &need, self.setting, read)? {
            let mut kept = shared.share.lock().unwrap_or_else(|e| e.into_inner());
            if kept.as_ref().is_none_or(|k| k.need.total() < total) {
                *kept = Some(share);
            }
        }
        Ok(())
    }

    /// Admits the parts of `need`, which the step holds with an allocation it
    /// is about to make, beside the need held: [`Budget::admit()`] of its
    /// last part, within the budget that holds the others.
    pub fn admit_need(&self, need: &Need) -> Result<(), MemoryRefusal> {
        let Some(((last, bytes), rest)) = need.parts.split_last() else {
            return Ok(());
        };
        rest.iter()
            .fold(self.clone(), |b, (part, n)| b.holding(part.clone(), *n))
            .admit(last.clone(), *bytes)
    }

    /// The facts of the message `memory_share` of the largest need above
    /// half the limit that the budget or a budget that holds more of its need
    /// admitted; `None` where no need reached half the limit.
    pub fn share(&self) -> Option<MemoryShare> {
        self.shared
            .share
            .lock()
            .unwrap_or_else(|e| e.into_inner())
            .clone()
    }
}

/// The bytes of the table of a hash map of `capacity` entries of `entry`
/// bytes each, as Rust's map allocates it: a power of two of buckets, at
/// least `capacity` times 8 / 7, each an entry and a byte of control, and 16
/// bytes of control more.
pub fn hash_bytes(capacity: usize, entry: u64) -> u64 {
    if capacity == 0 {
        return 0;
    }
    let buckets = if capacity < 4 {
        4
    } else if capacity < 8 {
        8
    } else {
        ((capacity as u64).saturating_mul(8) / 7).next_power_of_two()
    };
    bytes(buckets, entry.saturating_add(1)).saturating_add(16)
}

/// A vector of `len` copies of `value`, its memory reserved by
/// `try_reserve_exact()`: the refusal [`MemoryRefusal::Failed`] of `part`
/// where the allocator refuses.
pub fn try_vec<T: Clone>(
    len: usize,
    value: T,
    part: &'static str,
) -> Result<Vec<T>, MemoryRefusal> {
    let mut v: Vec<T> = try_with_capacity(len, part)?;
    v.resize(len, value);
    Ok(v)
}

/// An empty vector with room for `len` elements, reserved by
/// `try_reserve_exact()`: the refusal [`MemoryRefusal::Failed`] of `part`
/// where the allocator refuses.
pub fn try_with_capacity<T>(len: usize, part: &'static str) -> Result<Vec<T>, MemoryRefusal> {
    let mut v: Vec<T> = Vec::new();
    try_reserve(&mut v, len, part)?;
    Ok(v)
}

/// The elements of `items`, whose count it states, in a vector whose memory
/// is reserved by `try_reserve_exact()`: the refusal
/// [`MemoryRefusal::Failed`] of `part` where the allocator refuses.
pub fn try_collect<T>(
    items: impl ExactSizeIterator<Item = T>,
    part: &'static str,
) -> Result<Vec<T>, MemoryRefusal> {
    let mut v = try_with_capacity(items.len(), part)?;
    v.extend(items);
    Ok(v)
}

/// Room for `additional` more elements in `v`, reserved by
/// `try_reserve_exact()`: the refusal [`MemoryRefusal::Failed`] of `part`,
/// with the bytes of the whole vector, where the allocator refuses.
pub fn try_reserve<T>(
    v: &mut Vec<T>,
    additional: usize,
    part: &'static str,
) -> Result<(), MemoryRefusal> {
    v.try_reserve_exact(additional)
        .map_err(|_| MemoryRefusal::Failed {
            part,
            bytes: bytes(
                (v.len() as u64).saturating_add(additional as u64),
                std::mem::size_of::<T>() as u64,
            ),
        })
}

/// A type whose value of bytes that are all zero is its zero, so that a
/// vector of it may be allocated zeroed ([`try_zeros()`]).
pub trait Zero: Copy {}

impl Zero for bool {}
impl Zero for u8 {}
impl Zero for u32 {}
impl Zero for u64 {}
impl Zero for usize {}
impl Zero for i32 {}
impl Zero for i64 {}
impl Zero for f64 {}
impl Zero for (u64, u32) {}
impl Zero for (usize, u32) {}
impl<const N: usize> Zero for [i64; N] {}

/// A vector of `len` zeros, allocated zeroed (`std::alloc::alloc_zeroed()`),
/// as `vec![0; len]` allocates it, so that the pages that no one has written
/// are not written: the refusal [`MemoryRefusal::Failed`] of `part` where the
/// allocator refuses.
pub fn try_zeros<T: Zero>(len: usize, part: &'static str) -> Result<Vec<T>, MemoryRefusal> {
    try_zeros_with_room(len, 0, part)
}

/// A vector of `len` zeros with room for `room` more elements, all
/// `len + room` of them allocated zeroed (`std::alloc::alloc_zeroed()`), as
/// `vec![0; len]` allocates its own, so that no pass writes the zeros and the
/// pages that no one writes stay unwritten. The refusal
/// [`MemoryRefusal::Failed`] of `part`, with the bytes of `len + room`
/// elements, is the result where those bytes exceed `isize::MAX`
/// (`Layout::array()`) and where the allocator refuses (a null pointer).
pub fn try_zeros_with_room<T: Zero>(
    len: usize,
    room: usize,
    part: &'static str,
) -> Result<Vec<T>, MemoryRefusal> {
    let capacity = len.saturating_add(room);
    let failed = || MemoryRefusal::Failed {
        part,
        bytes: bytes(capacity as u64, std::mem::size_of::<T>() as u64),
    };
    if capacity == 0 || std::mem::size_of::<T>() == 0 {
        return Ok(Vec::new());
    }
    let layout = std::alloc::Layout::array::<T>(capacity).map_err(|_| failed())?;
    // SAFETY: `layout` is the layout of `capacity` elements of `T`, whose
    // size is not zero, as `alloc_zeroed()` requires.
    let at = unsafe { std::alloc::alloc_zeroed(layout) }.cast::<T>();
    if at.is_null() {
        return Err(failed());
    }
    // SAFETY: the global allocator allocated `at` with the layout of
    // `capacity` elements of `T`; each element's bytes are zero, which is a
    // value of `T` (`Zero`: a number, `false`, or a pair or an array of
    // numbers); and `len` is at most `capacity`.
    Ok(unsafe { Vec::from_raw_parts(at, len, capacity) })
}

/// Room for `additional` more bytes in `text`, which grows as `String::push_str()`
/// grows it: the refusal [`MemoryRefusal::Failed`] of `part` where the allocator refuses.
pub fn try_reserve_text(
    text: &mut String,
    additional: usize,
    part: &'static str,
) -> Result<(), MemoryRefusal> {
    text.try_reserve(additional)
        .map_err(|_| MemoryRefusal::Failed {
            part,
            bytes: (text.len() as u64).saturating_add(additional as u64),
        })
}

/// Room for `additional` more elements in `v`, which grows as `Vec::extend()` grows it, for a
/// vector whose length follows from the cells: the refusal [`MemoryRefusal::Failed`] of
/// `part`, with the bytes of twice the vector, where the allocator refuses.
pub fn try_grow<T>(
    v: &mut Vec<T>,
    additional: usize,
    part: &'static str,
) -> Result<(), MemoryRefusal> {
    v.try_reserve(additional)
        .map_err(|_| MemoryRefusal::Failed {
            part,
            bytes: bytes(
                (v.len() as u64)
                    .saturating_add(additional as u64)
                    .saturating_mul(2),
                std::mem::size_of::<T>() as u64,
            ),
        })
}

/// Pushes `x` onto `v`, whose room grows as `Vec::push()` grows it, reserved
/// by `try_reserve()`: the refusal [`MemoryRefusal::Failed`] of `part`, with
/// the bytes of twice the vector, where the allocator refuses.
pub fn try_push<T>(v: &mut Vec<T>, x: T, part: &'static str) -> Result<(), MemoryRefusal> {
    if v.len() == v.capacity() {
        try_grow(v, 1, part)?;
    }
    v.push(x);
    Ok(())
}

/// Room for one more entry in `map`, which grows as `HashMap::insert()` grows it: the
/// refusal [`MemoryRefusal::Failed`] of `part`, with the bytes of twice the map, where
/// the allocator refuses.
pub fn try_room<K: Eq + Hash, V, S: BuildHasher>(
    map: &mut HashMap<K, V, S>,
    part: &'static str,
) -> Result<(), MemoryRefusal> {
    if map.len() < map.capacity() {
        return Ok(());
    }
    map.try_reserve(1).map_err(|_| MemoryRefusal::Failed {
        part,
        bytes: hash_bytes(
            map.len().saturating_add(1).saturating_mul(2),
            std::mem::size_of::<(K, V)>() as u64,
        ),
    })
}

/// The machine's memory at the call, from the readings of its platform; on a
/// platform without one, and where a read fails, none.
pub fn read() -> Reading {
    os::read()
}

/// The bytes of a line `Key: value kB` of `/proc/meminfo`.
fn meminfo_field(text: &str, key: &str) -> Option<u64> {
    text.lines().find_map(|line| {
        let rest = line.strip_prefix(key)?.strip_prefix(':')?;
        let mut words = rest.split_whitespace();
        let n: u64 = words.next()?.parse().ok()?;
        let scale = match words.next() {
            Some("kB") => 1024,
            None => 1,
            Some(_) => return None,
        };
        Some(n.saturating_mul(scale))
    })
}

/// `MemAvailable` and `MemTotal` of the text of Linux's `/proc/meminfo`, in
/// bytes.
pub fn parse_meminfo(text: &str) -> (Option<u64>, Option<u64>) {
    (
        meminfo_field(text, "MemAvailable"),
        meminfo_field(text, "MemTotal"),
    )
}

/// A level of the process's cgroup that limits its memory: its path, its
/// limit, the memory that it holds, and its inactive file pages, which the
/// kernel reclaims before it ends a process.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct CgroupLevel {
    /// The path under the controller's root, such as `/user.slice`.
    pub path: String,
    /// The limit, in bytes.
    pub limit: u64,
    /// The memory that the cgroup holds, in bytes.
    pub current: u64,
    /// Its inactive file pages, in bytes.
    pub inactive: u64,
}

impl CgroupLevel {
    /// The bytes that the cgroup admits before its limit: the limit less the
    /// memory it holds outside its inactive file pages.
    pub fn available(&self) -> u64 {
        self.limit
            .saturating_sub(self.current.saturating_sub(self.inactive))
    }
}

/// A cgroup v1 limit at or above this is no limit: the kernel writes the
/// largest multiple of the page size below `i64::MAX`.
const V1_UNLIMITED: u64 = 1 << 62;

/// The value of the line `key value` of a cgroup's `memory.stat`.
fn stat_field(text: &str, key: &str) -> Option<u64> {
    text.lines().find_map(|line| {
        let mut words = line.split_whitespace();
        (words.next()? == key).then_some(())?;
        words.next()?.parse().ok()
    })
}

/// The path and its ancestors, the path first: `/a/b`, `/a`, `/`.
fn ancestors(path: &str) -> Vec<String> {
    let mut out = Vec::new();
    let mut p = path.trim_end_matches('/').to_string();
    loop {
        if p.is_empty() {
            out.push("/".to_string());
            break;
        }
        out.push(p.clone());
        match p.rfind('/') {
            Some(i) => p.truncate(i),
            None => p.clear(),
        }
    }
    out
}

/// The levels of the process's cgroup that limit its memory, from the text of
/// `/proc/self/cgroup` and the files that `file` reads by their path: for
/// cgroup v2 (the line `0::<path>`), `memory.max`, `memory.current`, and
/// `inactive_file` of `memory.stat` under `/sys/fs/cgroup` at the path and at
/// each ancestor; for cgroup v1 (the line whose controllers include
/// `memory`), `memory.limit_in_bytes`, `memory.usage_in_bytes`, and
/// `total_inactive_file` under `/sys/fs/cgroup/memory`. A level without a
/// limit, or whose files do not read, is left out.
pub fn cgroup_levels(proc_cgroup: &str, file: impl Fn(&str) -> Option<String>) -> Vec<CgroupLevel> {
    let mut out = Vec::new();
    for line in proc_cgroup.lines() {
        let mut fields = line.splitn(3, ':');
        let (Some(id), Some(controllers), Some(path)) =
            (fields.next(), fields.next(), fields.next())
        else {
            continue;
        };
        let v2 = id == "0" && controllers.is_empty();
        let v1 = controllers.split(',').any(|c| c == "memory");
        let (root, max, current, stat, inactive_key) = if v2 {
            (
                "/sys/fs/cgroup",
                "memory.max",
                "memory.current",
                "memory.stat",
                "inactive_file",
            )
        } else if v1 {
            (
                "/sys/fs/cgroup/memory",
                "memory.limit_in_bytes",
                "memory.usage_in_bytes",
                "memory.stat",
                "total_inactive_file",
            )
        } else {
            continue;
        };
        for level in ancestors(path) {
            let dir = if level == "/" {
                root.to_string()
            } else {
                format!("{root}{level}")
            };
            let read = |name: &str| file(&format!("{dir}/{name}"));
            let Some(limit) = read(max).and_then(|t| t.trim().parse::<u64>().ok()) else {
                continue;
            };
            if v1 && limit >= V1_UNLIMITED {
                continue;
            }
            let Some(held) = read(current).and_then(|t| t.trim().parse::<u64>().ok()) else {
                continue;
            };
            let inactive = read(stat)
                .and_then(|t| stat_field(&t, inactive_key))
                .unwrap_or(0);
            out.push(CgroupLevel {
                path: level,
                limit,
                current: held,
                inactive,
            });
        }
    }
    out
}

/// The reading of Linux: `MemAvailable` and `MemTotal` of `meminfo`, each
/// bounded by the levels of the cgroup, the smallest of each.
pub fn linux_reading(meminfo: &str, levels: &[CgroupLevel]) -> Reading {
    let (available, total) = parse_meminfo(meminfo);
    let mut available = available.map(|a| (a, Origin::Meminfo));
    let mut total = total.map(|t| (t, Origin::Meminfo));
    for level in levels {
        let a = level.available();
        if available.as_ref().is_none_or(|(b, _)| a < *b) {
            available = Some((a, Origin::Cgroup(level.path.clone())));
        }
        if total.as_ref().is_none_or(|(b, _)| level.limit < *b) {
            total = Some((level.limit, Origin::Cgroup(level.path.clone())));
        }
    }
    Reading { available, total }
}

/// The reading of macOS from the counts of pages of `host_statistics64()` and
/// the bytes of the machine: the free, inactive, and purgeable pages.
pub fn macos_reading(
    free: u32,
    inactive: u32,
    purgeable: u32,
    page: u64,
    total: Option<u64>,
) -> Reading {
    let pages = u64::from(free) + u64::from(inactive) + u64::from(purgeable);
    Reading {
        available: Some((pages.saturating_mul(page), Origin::HostStatistics)),
        total: total.map(|t| (t, Origin::HostStatistics)),
    }
}

/// The reading of Windows from `GlobalMemoryStatusEx()`: the smaller of the
/// physical memory available and the commit charge left, which reflects the
/// limit of a job object, of the physical memory.
pub fn windows_reading(avail_phys: u64, avail_page_file: u64, total_phys: u64) -> Reading {
    Reading {
        available: Some((avail_phys.min(avail_page_file), Origin::MemoryStatus)),
        total: Some((total_phys, Origin::MemoryStatus)),
    }
}

#[cfg(target_os = "linux")]
mod os {
    use super::{Reading, cgroup_levels, linux_reading};

    pub(super) fn read() -> Reading {
        let file = |p: &str| std::fs::read_to_string(p).ok();
        let Some(meminfo) = file("/proc/meminfo") else {
            return Reading::default();
        };
        let levels = file("/proc/self/cgroup")
            .map(|c| cgroup_levels(&c, file))
            .unwrap_or_default();
        linux_reading(&meminfo, &levels)
    }
}

#[cfg(target_os = "macos")]
mod os {
    use super::{Reading, macos_reading};
    use std::ffi::{c_char, c_int, c_void};
    use std::sync::OnceLock;

    /// The fields of `vm_statistics64` through `speculative_count`, the
    /// layout of its first revision, whose count of `integer_t` is
    /// `HOST_VM_INFO64_REV0_COUNT`, 24; the kernel fills this prefix.
    #[repr(C, align(8))]
    #[derive(Default)]
    struct VmStatistics64 {
        free_count: u32,
        _active_count: u32,
        inactive_count: u32,
        _wire_count: u32,
        /// The counters from `zero_fill_count` through `purges`.
        _counters: [u64; 9],
        purgeable_count: u32,
        _speculative_count: u32,
    }

    /// `HOST_VM_INFO64` of `<mach/host_info.h>`.
    const HOST_VM_INFO64: c_int = 4;
    /// The count of `integer_t` of [`VmStatistics64`].
    const COUNT: u32 = (std::mem::size_of::<VmStatistics64>() / 4) as u32;

    unsafe extern "C" {
        fn mach_host_self() -> u32;
        fn host_statistics64(host: u32, flavor: c_int, info: *mut c_int, count: *mut u32) -> c_int;
        fn host_page_size(host: u32, size: *mut usize) -> c_int;
        fn sysctlbyname(
            name: *const c_char,
            oldp: *mut c_void,
            oldlenp: *mut usize,
            newp: *mut c_void,
            newlen: usize,
        ) -> c_int;
    }

    /// The host's port, its page size, and the bytes of the machine
    /// (`hw.memsize`), read once in a process.
    fn host() -> &'static (u32, u64, Option<u64>) {
        static HOST: OnceLock<(u32, u64, Option<u64>)> = OnceLock::new();
        HOST.get_or_init(|| {
            // SAFETY: `mach_host_self` takes no argument; `host_page_size`
            // writes the size it is given; `sysctlbyname` writes at most
            // `len` bytes of the integer.
            unsafe {
                let port = mach_host_self();
                let mut page: usize = 0;
                let page = if host_page_size(port, &raw mut page) == 0 && page > 0 {
                    page as u64
                } else {
                    4096
                };
                let mut total: u64 = 0;
                let mut len = std::mem::size_of::<u64>();
                let status = sysctlbyname(
                    c"hw.memsize".as_ptr(),
                    (&raw mut total).cast::<c_void>(),
                    &raw mut len,
                    std::ptr::null_mut(),
                    0,
                );
                let total = (status == 0 && len == std::mem::size_of::<u64>() && total > 0)
                    .then_some(total);
                (port, page, total)
            }
        })
    }

    pub(super) fn read() -> Reading {
        let &(port, page, total) = host();
        let mut stats = VmStatistics64::default();
        let mut count = COUNT;
        // SAFETY: the call writes at most `count` integers of the structure.
        let status = unsafe {
            host_statistics64(
                port,
                HOST_VM_INFO64,
                (&raw mut stats).cast::<c_int>(),
                &raw mut count,
            )
        };
        if status != 0 {
            return Reading {
                available: None,
                total: total.map(|t| (t, super::Origin::HostStatistics)),
            };
        }
        macos_reading(
            stats.free_count,
            stats.inactive_count,
            stats.purgeable_count,
            page,
            total,
        )
    }
}

#[cfg(windows)]
mod os {
    use super::{Reading, windows_reading};

    /// `MEMORYSTATUSEX` of `<sysinfoapi.h>`.
    #[repr(C)]
    #[derive(Default)]
    struct MemoryStatusEx {
        length: u32,
        _memory_load: u32,
        total_phys: u64,
        avail_phys: u64,
        _total_page_file: u64,
        avail_page_file: u64,
        _total_virtual: u64,
        _avail_virtual: u64,
        _avail_extended_virtual: u64,
    }

    #[link(name = "kernel32")]
    unsafe extern "system" {
        fn GlobalMemoryStatusEx(buffer: *mut MemoryStatusEx) -> i32;
    }

    pub(super) fn read() -> Reading {
        let mut m = MemoryStatusEx {
            length: std::mem::size_of::<MemoryStatusEx>() as u32,
            ..MemoryStatusEx::default()
        };
        // SAFETY: the call fills the structure whose size `length` states.
        if unsafe { GlobalMemoryStatusEx(&mut m) } == 0 {
            return Reading::default();
        }
        windows_reading(m.avail_phys, m.avail_page_file, m.total_phys)
    }
}

#[cfg(not(any(target_os = "linux", target_os = "macos", windows)))]
mod os {
    use super::Reading;

    /// No reading: WebAssembly, webR among its hosts, and other platforms.
    pub(super) fn read() -> Reading {
        Reading::default()
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::problem::r::RSyntax;

    fn need(parts: &[(&'static str, u64)]) -> Need {
        (parts.iter()).fold(Need::default(), |need, &(name, bytes)| {
            need.part(name, bytes)
        })
    }

    const GIB: u64 = 1 << 30;

    #[test]
    fn the_need_is_the_saturating_sum_of_its_parts() {
        let n = need(&[("the new columns", 40 * GIB), ("the id columns", 12 << 20)]);
        assert_eq!(n.total(), 40 * GIB + (12 << 20));
        assert_eq!(
            n.parts_text(),
            "40.0 GiB for the new columns and 12.0 MiB for the id columns"
        );
        let three = need(&[("a", 1024), ("b", 0), ("c", 4096), ("d", 2048)]);
        assert_eq!(
            three.parts_text(),
            "4.00 KiB for c, 2.00 KiB for d, and 1.00 KiB for a"
        );
        assert_eq!(need(&[("a", u64::MAX), ("b", 1)]).total(), u64::MAX);
        assert_eq!(bytes(u64::MAX / 2, 4), u64::MAX);
        assert_eq!(cell_bytes(Some(ColumnKind::Factor { ordered: false })), 4);
        assert_eq!(cell_bytes(Some(ColumnKind::Character)), 8);
    }

    #[test]
    fn the_rule_runs_messages_and_refuses_by_half_and_the_limit() {
        let limit = Limit::Setting(1000);
        let f = "R8::pivot";
        assert_eq!(admit(f, &need(&[("x", 500)]), &limit), Ok(None));
        let share = admit(f, &need(&[("x", 501)]), &limit).unwrap().unwrap();
        assert_eq!(share.percent(), 50);
        assert!(admit(f, &need(&[("x", 1000)]), &limit).unwrap().is_some());
        assert!(matches!(
            admit(f, &need(&[("x", 1001)]), &limit),
            Err(MemoryRefusal::Over { .. })
        ));
        // A reading without a number leaves the address space alone.
        assert_eq!(
            admit(
                f,
                &need(&[("x", 1 << 40)]),
                &Limit::Read(Reading::default())
            ),
            Ok(None)
        );
        assert!(matches!(
            admit(
                f,
                &need(&[("x", u64::MAX)]),
                &Limit::Read(Reading::default())
            ),
            Err(MemoryRefusal::AddressSpace { .. })
        ));
    }

    #[test]
    fn the_floor_reads_nothing_and_a_stated_limit_applies_at_every_size() {
        let f = "R8::pivot";
        let small = need(&[("x", FLOOR - 1)]);
        let unread = || -> Reading { panic!("the machine is read below the floor") };
        assert_eq!(
            check_with(f, &small, MemoryLimit::Available, unread),
            Ok(None)
        );
        let reading = || Reading {
            available: Some((100 << 20, Origin::Meminfo)),
            total: Some((GIB, Origin::Meminfo)),
        };
        assert!(matches!(
            check_with(
                f,
                &need(&[("x", 200 << 20)]),
                MemoryLimit::Available,
                reading
            ),
            Err(MemoryRefusal::Over { .. })
        ));
        assert!(
            check_with(f, &need(&[("x", FLOOR)]), MemoryLimit::Available, reading)
                .unwrap()
                .is_some()
        );
        assert!(matches!(
            check_with(f, &need(&[("x", 600)]), MemoryLimit::Bytes(500), unread),
            Err(MemoryRefusal::Over { .. })
        ));
        assert_eq!(
            check_with(f, &need(&[("x", 1 << 40)]), MemoryLimit::Unlimited, unread),
            Ok(None)
        );
        assert!(check_with(f, &need(&[("x", u64::MAX)]), MemoryLimit::Unlimited, unread).is_err());
    }

    #[test]
    fn the_value_of_the_setting_is_written_in_bytes() {
        assert_eq!(limit_text(f64::INFINITY), "Inf");
        assert_eq!(limit_text(1000.0), "1000 B");
        assert_eq!(limit_text(64e9), "59.6 GiB (64,000,000,000 B)");
    }

    #[test]
    fn a_setting_of_a_number_is_its_whole_bytes_and_inf_is_no_limit() {
        assert_eq!(
            MemoryLimit::of_number(64e9),
            Some(MemoryLimit::Bytes(64_000_000_000))
        );
        assert_eq!(MemoryLimit::of_number(1.5), Some(MemoryLimit::Bytes(1)));
        assert_eq!(
            MemoryLimit::of_number(f64::INFINITY),
            Some(MemoryLimit::Unlimited)
        );
        assert_eq!(MemoryLimit::of_number(-1.0), None);
        assert_eq!(MemoryLimit::of_number(f64::NAN), None);
    }

    #[test]
    fn the_message_states_the_share_and_that_the_reading_is_of_current_use() {
        let share = MemoryShare {
            function: "R8::pivot".into(),
            need: need(&[("the new columns", 9 * GIB), ("the id columns", 183 << 20)]),
            limit: Limit::Read(Reading {
                available: Some((14 * GIB, Origin::HostStatistics)),
                total: Some((32 * GIB, Origin::HostStatistics)),
            }),
        };
        let d = share.record(&RSyntax);
        assert_eq!(d.code, "memory_share");
        assert_eq!(d.kind.classes(d.severity), &["r8_cost"]);
        assert_eq!(
            d.render(&RSyntax),
            "`r8pivot()` allocates about 9.18 GiB, 66% of the 14.0 GiB of memory available at the call, a reading of the machine's current use. [memory_share]\n  9.00 GiB for the new columns and 183 MiB for the id columns."
        );
        let stated = MemoryShare {
            limit: Limit::Setting(1000),
            need: need(&[("the new columns", 600)]),
            ..share
        };
        assert_eq!(
            stated.record(&RSyntax).headline,
            "`r8pivot()` allocates about 600 B, 60% of the 1000 B that the setting \"memory_limit\" states."
        );
        let r = repeated(&[("R8::pivot".into(), 3)], &RSyntax).unwrap();
        assert_eq!(
            r.headline,
            "`r8pivot()` allocated more than half of its memory limit in 3 further calls."
        );
        assert_eq!(r.code, "memory_share_repeated");
        assert!(repeated(&[], &RSyntax).is_none());
    }

    #[test]
    fn the_refusal_names_the_need_the_reading_and_the_machine_where_the_need_exceeds_it() {
        let n = need(&[
            ("the new columns", 40 * GIB),
            ("the placement of the rows", 8 << 20),
        ]);
        let reading = Reading {
            available: Some((14 * GIB, Origin::HostStatistics)),
            total: Some((32 * GIB, Origin::HostStatistics)),
        };
        let r = MemoryRefusal::Over {
            need: n.clone(),
            limit: Limit::Read(reading.clone()),
        };
        assert_eq!(
            r.headline("The pivot", None, &RSyntax),
            "The pivot needs about 40.0 GiB of memory, more than the 32.0 GiB of the machine."
        );
        let within = MemoryRefusal::Over {
            need: need(&[("the new columns", 20 * GIB)]),
            limit: Limit::Read(reading),
        };
        assert_eq!(
            within.headline("The pivot", None, &RSyntax),
            "The pivot needs about 20.0 GiB of memory, more than the 14.0 GiB of memory available at the call, a reading of the machine's current use."
        );
        assert_eq!(
            within.expected(&RSyntax),
            "at most 14.0 GiB, the memory available at the call, a reading of the machine's current use, of 32.0 GiB of the machine"
        );
        assert_eq!(
            r.need_text(),
            "about 40.0 GiB: 40.0 GiB for the new columns and 8.00 MiB for the placement of the rows"
        );
        let cgroup = MemoryRefusal::Over {
            need: need(&[("the new columns", 20 * GIB)]),
            limit: Limit::Read(Reading {
                available: Some((10 * GIB, Origin::Cgroup("/slurm/job_1".into()))),
                total: Some((16 * GIB, Origin::Cgroup("/slurm/job_1".into()))),
            }),
        };
        assert_eq!(
            cgroup.headline("The join", None, &RSyntax),
            "The join needs about 20.0 GiB of memory, more than the 16.0 GiB to which the cgroup `/slurm/job_1` limits the process."
        );
        let stated = MemoryRefusal::Over {
            need: need(&[("the new columns", 1200)]),
            limit: Limit::Setting(1000),
        };
        assert_eq!(
            stated.headline("The pivot", None, &RSyntax),
            "The pivot needs about 1.17 KiB of memory, more than the 1000 B that the setting \"memory_limit\" admits."
        );
        assert_eq!(
            stated.expected(&RSyntax),
            "at most 1000 B, the setting \"memory_limit\""
        );
        let s = stated.suggestion(&RSyntax).unwrap();
        assert!(
            s.gloss.starts_with("raise the setting \"memory_limit\""),
            "{}",
            s.gloss
        );
        assert!(
            s.gloss
                .ends_with("r8setting(key = \"memory_limit\") lists its sources")
        );
        let failed = MemoryRefusal::Failed {
            part: "the placement of the rows",
            bytes: 4 * GIB,
        };
        assert_eq!(
            failed.headline("The pivot", Some("R8::pivot"), &RSyntax),
            "`r8pivot()` ran out of memory: it needed at least 4.00 GiB more."
        );
    }

    #[test]
    fn a_failed_reservation_is_the_refusal_of_its_part() {
        assert_eq!(try_vec(3, 7u32, "x").unwrap(), vec![7, 7, 7]);
        match try_vec(usize::MAX / 2, 0u64, "the placement of the rows") {
            Err(MemoryRefusal::Failed { part, bytes }) => {
                assert_eq!(part, "the placement of the rows");
                assert!(bytes > 1 << 60);
            }
            other => panic!("{other:?}"),
        }
        let mut v: Vec<u32> = try_with_capacity(4, "x").unwrap();
        assert!(v.is_empty() && v.capacity() >= 4);
        v.extend([1, 2]);
        // The bytes of a failed reservation are those of the whole vector.
        assert_eq!(
            try_reserve(&mut v, usize::MAX / 4, "the rows kept"),
            Err(MemoryRefusal::Failed {
                part: "the rows kept",
                bytes: bytes(2 + (usize::MAX / 4) as u64, 4),
            })
        );
        assert_eq!(v, vec![1, 2]);
        assert!(matches!(
            try_with_capacity::<u64>(usize::MAX / 4, "the rows"),
            Err(MemoryRefusal::Failed { .. })
        ));
    }

    #[test]
    fn meminfo_reads_available_and_total_in_bytes() {
        let text = "MemTotal:       32768000 kB\nMemFree:         1000000 kB\nMemAvailable:   20000000 kB\nBuffers:          100 kB\n";
        assert_eq!(
            parse_meminfo(text),
            (Some(20_000_000 * 1024), Some(32_768_000 * 1024))
        );
        assert_eq!(parse_meminfo("MemTotal: 1 kB\n"), (None, Some(1024)));
        assert_eq!(parse_meminfo(""), (None, None));
        assert_eq!(parse_meminfo("MemAvailable: x kB\n").0, None);
    }

    /// The files of a Linux host, by path.
    fn files(entries: &[(&str, &str)]) -> impl Fn(&str) -> Option<String> {
        let map: std::collections::HashMap<String, String> = entries
            .iter()
            .map(|(p, t)| (p.to_string(), t.to_string()))
            .collect();
        move |p: &str| map.get(p).cloned()
    }

    #[test]
    fn a_cgroup_v2_limits_the_memory_at_each_level() {
        let cgroup = "0::/slurm/job_1/step_0\n";
        let fs = files(&[
            ("/sys/fs/cgroup/slurm/job_1/step_0/memory.max", "max\n"),
            ("/sys/fs/cgroup/slurm/job_1/memory.max", "17179869184\n"),
            ("/sys/fs/cgroup/slurm/job_1/memory.current", "4294967296\n"),
            (
                "/sys/fs/cgroup/slurm/job_1/memory.stat",
                "anon 1\ninactive_file 1073741824\nactive_file 5\n",
            ),
        ]);
        let levels = cgroup_levels(cgroup, fs);
        assert_eq!(
            levels,
            vec![CgroupLevel {
                path: "/slurm/job_1".into(),
                limit: 16 << 30,
                current: 4 << 30,
                inactive: 1 << 30,
            }]
        );
        assert_eq!(levels[0].available(), 13 << 30);
        let meminfo = "MemTotal: 67108864 kB\nMemAvailable: 50331648 kB\n";
        let r = linux_reading(meminfo, &levels);
        assert_eq!(
            r.available,
            Some((13 << 30, Origin::Cgroup("/slurm/job_1".into())))
        );
        assert_eq!(
            r.total,
            Some((16 << 30, Origin::Cgroup("/slurm/job_1".into())))
        );
        // Without a cgroup that limits memory, /proc/meminfo alone.
        let r = linux_reading(meminfo, &[]);
        assert_eq!(r.available, Some((48 << 30, Origin::Meminfo)));
        assert_eq!(r.total, Some((64 << 30, Origin::Meminfo)));
    }

    #[test]
    fn a_container_reads_its_cgroup_at_the_root_of_its_namespace() {
        // cgroup v2 in a namespace: the path is `/`, the files at the root.
        let fs = files(&[
            ("/sys/fs/cgroup/memory.max", "2147483648\n"),
            ("/sys/fs/cgroup/memory.current", "1073741824\n"),
            ("/sys/fs/cgroup/memory.stat", "inactive_file 0\n"),
        ]);
        let levels = cgroup_levels("0::/\n", fs);
        assert_eq!(levels.len(), 1);
        assert_eq!(
            (levels[0].path.as_str(), levels[0].available()),
            ("/", 1 << 30)
        );
        // cgroup v1, whose path is the host's and absent in the container:
        // the controller's root.
        let fs = files(&[
            (
                "/sys/fs/cgroup/memory/memory.limit_in_bytes",
                "4294967296\n",
            ),
            (
                "/sys/fs/cgroup/memory/memory.usage_in_bytes",
                "3221225472\n",
            ),
            (
                "/sys/fs/cgroup/memory/memory.stat",
                "cache 1\ntotal_inactive_file 1073741824\n",
            ),
        ]);
        let levels = cgroup_levels("12:cpu,cpuacct:/docker/abc\n4:memory:/docker/abc\n", fs);
        assert_eq!(levels.len(), 1);
        assert_eq!(levels[0].available(), 2 << 30);
        // A v1 limit of no bound is left out.
        let fs = files(&[
            (
                "/sys/fs/cgroup/memory/memory.limit_in_bytes",
                "9223372036854771712\n",
            ),
            ("/sys/fs/cgroup/memory/memory.usage_in_bytes", "1\n"),
        ]);
        assert!(cgroup_levels("4:memory:/\n", fs).is_empty());
    }

    #[test]
    fn macos_and_windows_read_their_counts() {
        let r = macos_reading(100, 200, 50, 16384, Some(32 << 30));
        assert_eq!(r.available, Some((350 * 16384, Origin::HostStatistics)));
        assert_eq!(r.limit(), Some(350 * 16384));
        let w = windows_reading(8 << 30, 6 << 30, 16 << 30);
        assert_eq!(w.available, Some((6 << 30, Origin::MemoryStatus)));
        assert_eq!(w.total, Some((16 << 30, Origin::MemoryStatus)));
        let none = Reading::default();
        assert_eq!(none.limit(), None);
        assert_eq!(none.text(), None);
        let total_only = Reading {
            available: None,
            total: Some((8 << 30, Origin::Meminfo)),
        };
        assert_eq!(total_only.limit(), Some(8 << 30));
    }

    #[test]
    fn a_budget_reads_nothing_below_the_floor_and_the_machine_once_above_it() {
        use std::sync::atomic::{AtomicUsize, Ordering::Relaxed};
        static READS: AtomicUsize = AtomicUsize::new(0);
        fn reading() -> Reading {
            READS.fetch_add(1, Relaxed);
            Reading {
                available: Some((100 << 20, Origin::Meminfo)),
                total: Some((GIB, Origin::Meminfo)),
            }
        }
        let budget = Budget::with_reader("R8::summarize", MemoryLimit::Available, reading);
        assert_eq!(budget.function(), "R8::summarize");
        let held = budget.holding(GROUPING, FLOOR / 2);
        assert_eq!(held.admit(GROUP_INDEX, FLOOR / 2 - 1), Ok(()));
        assert_eq!(READS.load(Relaxed), 0);
        assert_eq!(budget.share(), None);
        // At the floor, the machine is read once for the budget and the
        // budgets that hold more of its need; each keeps the largest share.
        assert_eq!(held.admit(GROUP_INDEX, FLOOR / 2), Ok(()));
        assert_eq!(budget.admit(GROUP_INDEX, 80 << 20), Ok(()));
        assert_eq!(held.admit(GROUP_INDEX, 1), Ok(()));
        assert_eq!(READS.load(Relaxed), 1);
        let share = held.share().unwrap();
        assert_eq!(share.function, "R8::summarize");
        assert_eq!(share.need.fixed_parts(), [(GROUP_INDEX, 80 << 20)]);
        // Above the memory available, the need by part is refused.
        match held.admit(GROUP_INDEX, 70 << 20) {
            Err(MemoryRefusal::Over {
                need,
                limit: Limit::Read(_),
            }) => assert_eq!(
                need.fixed_parts(),
                [(GROUPING, FLOOR / 2), (GROUP_INDEX, 70 << 20)]
            ),
            other => panic!("{other:?}"),
        }
        assert_eq!(READS.load(Relaxed), 1);
    }

    /// A need that nothing refuses is stated above half the limit and above it, and
    /// its parts are named, and the machine read, where the bytes can exceed half.
    #[test]
    fn a_need_that_no_limit_refuses_is_stated_above_half_the_limit() {
        let of = |total: u64, setting, read: fn() -> Reading| {
            let need = || Need::default().part(format!("the copy of `{}`", "x$id"), total);
            share_of("p::f", total, need, setting, read)
        };
        let unread = || -> Reading { panic!("nothing is read") };
        assert_eq!(of(FLOOR - 1, MemoryLimit::Available, unread), None);
        assert_eq!(of(1 << 40, MemoryLimit::Unlimited, unread), None);
        assert_eq!(of(500, MemoryLimit::Bytes(1000), unread), None);
        let stated = of(501, MemoryLimit::Bytes(1000), unread).unwrap();
        assert_eq!(stated.need.parts_text(), "501 B for the copy of `x$id`");
        assert_eq!(
            of(2000, MemoryLimit::Bytes(1000), unread)
                .unwrap()
                .percent(),
            200
        );
        let read = || Reading {
            available: Some((4 * FLOOR, Origin::HostStatistics)),
            total: None,
        };
        assert_eq!(of(2 * FLOOR, MemoryLimit::Available, read), None);
        assert_eq!(
            of(3 * FLOOR, MemoryLimit::Available, read)
                .unwrap()
                .percent(),
            75
        );
        assert_eq!(of(FLOOR, MemoryLimit::Available, Reading::default), None);
    }

    #[test]
    fn a_budget_of_a_stated_limit_admits_the_need_held_with_the_bytes_of_the_step() {
        let unread = || -> Reading { panic!("a stated limit reads nothing") };
        let budget =
            Budget::with_reader("R8::map", MemoryLimit::Bytes(1000), unread).holding(GROUPING, 400);
        assert_eq!(budget.admit(GROUP_INDEX, 100), Ok(()));
        assert_eq!(budget.share(), None);
        assert_eq!(budget.admit(GROUP_INDEX, 600), Ok(()));
        assert_eq!(budget.admit(GROUP_INDEX, 300), Ok(()));
        let share = budget.share().unwrap();
        assert_eq!(
            share.need.fixed_parts(),
            [(GROUPING, 400), (GROUP_INDEX, 600)]
        );
        assert_eq!(share.percent(), 100);
        assert!(matches!(
            budget.admit(GROUP_INDEX, 601),
            Err(MemoryRefusal::Over { .. })
        ));
        let unlimited = Budget::with_reader("R8::map", MemoryLimit::Unlimited, unread);
        assert_eq!(unlimited.admit(GROUP_INDEX, 1 << 50), Ok(()));
        assert!(matches!(
            unlimited
                .holding(GROUPING, ADDRESS_SPACE)
                .admit(GROUP_INDEX, 1),
            Err(MemoryRefusal::AddressSpace { .. })
        ));
        assert_eq!(unlimited.share(), None);
    }

    #[test]
    fn a_target_of_32_bits_holds_twice_the_largest_allocation() {
        assert_eq!(format_size(address_space(32)), "4.00 GiB");
        assert_eq!(address_space(64), i64::MAX as u64);
        // Three columns of 1 GiB: each is one allocation, and the call needs all three.
        let need = Need::default().part("the new columns", 3 << 30);
        assert_eq!(check("R8::set", &need, MemoryLimit::Unlimited), Ok(None));
        let above = need.part(GROUPING, address_space(usize::BITS));
        assert_eq!(
            check("R8::set", &above, MemoryLimit::Unlimited),
            Err(MemoryRefusal::AddressSpace { need: above })
        );
        // One allocation above `isize::MAX` is refused by itself.
        let one = isize::MAX as usize / 8 + 1;
        assert!(matches!(
            try_with_capacity::<u64>(one, GROUPING),
            Err(MemoryRefusal::Failed { .. })
        ));
    }

    #[test]
    fn the_table_of_a_hash_holds_a_power_of_two_of_buckets_at_seven_eighths() {
        assert_eq!(hash_bytes(0, 8), 0);
        assert_eq!(hash_bytes(3, 8), 4 * 9 + 16);
        assert_eq!(hash_bytes(7, 8), 8 * 9 + 16);
        assert_eq!(hash_bytes(14, 8), 16 * 9 + 16);
        assert_eq!(hash_bytes(15, 8), 32 * 9 + 16);
        assert_eq!(hash_bytes(112, 24), 128 * 25 + 16);
        // The capacity of a map is the entries that its buckets hold.
        let mut m: std::collections::HashMap<u64, u64> = std::collections::HashMap::new();
        m.reserve(100);
        assert_eq!(m.capacity(), 112);
    }

    #[test]
    fn vectors_of_zeros_and_pushes_are_reserved_or_refused_with_their_part() {
        let v: Vec<u32> = try_zeros(1000, GROUP_INDEX).unwrap();
        assert_eq!(v.len(), 1000);
        assert!(v.iter().all(|&x| x == 0));
        assert!(try_zeros::<u64>(0, GROUP_INDEX).unwrap().is_empty());
        // A length whose bytes are above the address space.
        let len = usize::MAX / 4;
        assert_eq!(
            try_zeros::<u64>(len, GROUP_INDEX),
            Err(MemoryRefusal::Failed {
                part: GROUP_INDEX,
                bytes: bytes(len as u64, 8)
            })
        );
        let mut v: Vec<u32> = Vec::new();
        for x in 0..100 {
            try_push(&mut v, x, GROUPING).unwrap();
        }
        assert_eq!(v, (0..100).collect::<Vec<_>>());
    }

    #[test]
    fn the_machine_gives_a_reading_on_the_platforms_that_have_one() {
        let r = read();
        if cfg!(any(target_os = "linux", target_os = "macos", windows)) {
            let (a, _) = r.available.clone().expect("the memory available");
            let (t, _) = r.total.clone().expect("the machine's memory");
            assert!(t > 0 && a <= t, "{r:?}");
            assert!(
                r.text()
                    .unwrap()
                    .contains("a reading of the machine's current use")
            );
        } else {
            assert_eq!(r, Reading::default());
        }
    }
}

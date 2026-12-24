//! What a call of an operation over the tables of the core takes beside them,
//! and what it states beside its result.

use crate::memory::{MemoryLimit, MemoryShare};
use crate::settings::builtin_threads;
use crate::table::facts_dropped::FactsDropped;
use crate::validate::Change;

/// The settings of a call, as its host reads them.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Settings {
    /// The setting `memory_limit`.
    pub memory_limit: MemoryLimit,
    /// The threads that the call may use, at least 1.
    pub threads: usize,
}

impl Default for Settings {
    /// The built-in value of each setting.
    fn default() -> Settings {
        Settings {
            memory_limit: MemoryLimit::default(),
            threads: builtin_threads(),
        }
    }
}

/// What a call did to its result beside what it was asked for: the facts from
/// which a host words the call's messages. Each part is empty where the call has
/// nothing to state.
#[derive(Debug, Clone, Default, PartialEq)]
#[non_exhaustive]
pub struct Notes {
    /// The changes of storage ([`crate::diagnostic::conversions`]).
    pub changes: Vec<Change>,
    /// The facts of columns that the result lacks, for `facts_dropped`.
    pub facts_dropped: FactsDropped,
    /// The largest need of memory above half the limit, for `memory_share`.
    pub memory_share: Option<MemoryShare>,
}

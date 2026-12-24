//! What a call of an operation over the tables of the core takes beside them,
//! and what it states beside its result.

use crate::diagnostic::join_rules::JoinRules;
use crate::diagnostic::rules_dropped::RulesDropped;
use crate::diagnostic::types::TypeChanged;
use crate::memory::{MemoryLimit, MemoryShare};
use crate::rules::AggregatesNa;
use crate::settings::builtin_threads;
use crate::table::convert::Replaced;
use crate::table::facts_dropped::FactsDropped;
use crate::table::join::types::JoinTypes;
use crate::table::join::{DefaultKeys, MissingEndpoints, SortMemory};
use crate::table::reshape::pivot::{PivotByDefault, PivotTypes};
use crate::table::reshape::unpivot::UnpivotTypes;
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
    /// The rules of the table that the result leaves out, for `rules_dropped`.
    pub rules_dropped: Option<RulesDropped>,
    /// The change of the result to a raven, for `type_changed`.
    pub type_changed: Option<TypeChanged>,
    /// The aggregates of a rule whose value is missing, for `rule_aggregate_na`.
    pub aggregates_na: Option<AggregatesNa>,
    /// What the declaration of a type replaces in the table that a call converts
    /// to it, for `convert_replaced`.
    pub replaced: Option<Replaced>,
    /// The keys that a join took by default, for `join_by_default`.
    pub default_keys: Option<DefaultKeys>,
    /// The intervals of an overlap join without an endpoint, for
    /// `join_endpoints_missing`.
    pub endpoints_missing: Option<MissingEndpoints>,
    /// The sorts of a join that memory refused, for `join_sort_memory`.
    pub sort_memory: Option<SortMemory>,
    /// The rules of the two tables that a join keeps and leaves, for
    /// `join_rules`.
    pub join_rules: Option<JoinRules>,
    /// The columns whose types a join changes, for `join_types`.
    pub join_types: Option<JoinTypes>,
    /// The id columns that a pivot took by default, for `pivot_by_default`.
    pub pivot_by_default: Option<PivotByDefault>,
    /// The new columns of a pivot of another type than their sources, for
    /// `pivot_types`.
    pub pivot_types: Option<PivotTypes>,
    /// The stacked columns whose types an unpivot widens, for `unpivot_types`.
    pub unpivot_types: Option<UnpivotTypes>,
    /// The largest need of memory above half the limit, for `memory_share`.
    pub memory_share: Option<MemoryShare>,
}

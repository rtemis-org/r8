//! What a call of an operation over the tables of the core takes beside them,
//! and what it states beside its result.

use super::Worded;
use crate::diagnostic::calculation_nan::CalculationNan;
use crate::diagnostic::comparison_nan::ComparisonNan;
use crate::diagnostic::join_rules::JoinRules;
use crate::diagnostic::rules_dropped::RulesDropped;
use crate::diagnostic::types::TypeChanged;
use crate::memory::{MemoryLimit, MemoryShare};
use crate::name::QualifiedName;
use crate::rules::{ItemsMissing, NanMeaning, RowsNote};
use crate::settings::builtin_threads;
use crate::table::convert::Replaced;
use crate::table::facts_dropped::FactsDropped;
use crate::table::join::types::JoinTypes;
use crate::table::join::{DefaultKeys, MissingEndpoints, SortMemory};
use crate::table::levels::LevelsRemoved;
use crate::table::nan_to_missing::NanMadeMissing;
use crate::table::reshape::pivot::{PivotByDefault, PivotTypes};
use crate::table::reshape::unpivot::{UniqueNotKept, UnpivotTypes};
use crate::table::text_marks::TextMarks;
use crate::update::Updated;
use crate::validate::Change;

/// The settings of a call, as its host reads them. Every operation takes them, also
/// one that reads none, whose result and time follow from its arguments alone.
///
/// ```
/// use rtemis_r8::memory::MemoryLimit;
/// use rtemis_r8::table::owned::Settings;
///
/// let settings = Settings::default().with_threads(2).with_memory_limit(MemoryLimit::Unlimited);
/// assert_eq!(settings.threads, 2);
/// ```
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[non_exhaustive]
pub struct Settings {
    /// The setting `memory_limit`.
    pub memory_limit: MemoryLimit,
    /// The threads that the call may use, at least 1.
    pub threads: usize,
    /// The `verbosity` of the call. At 0 its host gives no message, and the call
    /// leaves out the work that only a message needs, such as the count of the
    /// rows where the rule of a filter is missing.
    pub verbosity: u32,
    /// Whether the condition of a filter is an expression that R captured, whose comparisons
    /// and `is.na()` take a `NaN` as a missing value ([`NanMeaning::R`](crate::rules::NanMeaning)).
    pub expressions_of_r: bool,
}

impl Settings {
    /// The settings with the limit of memory `limit`.
    pub fn with_memory_limit(self, limit: MemoryLimit) -> Settings {
        Settings {
            memory_limit: limit,
            ..self
        }
    }

    /// The settings with the number of threads `threads`, at least 1.
    pub fn with_threads(self, threads: usize) -> Settings {
        Settings {
            threads: threads.max(1),
            ..self
        }
    }

    /// The settings with the verbosity `verbosity`.
    pub fn with_verbosity(self, verbosity: u32) -> Settings {
        Settings { verbosity, ..self }
    }

    /// The settings of a call whose condition is an expression that R captured.
    pub fn with_expressions_of_r(self) -> Settings {
        Settings {
            expressions_of_r: true,
            ..self
        }
    }

    /// The meaning of a `NaN` in the condition of a filter.
    pub(super) fn nan_meaning(&self) -> NanMeaning {
        match self.expressions_of_r {
            true => NanMeaning::R,
            false => NanMeaning::Core,
        }
    }
}

impl Default for Settings {
    /// The built-in value of each setting.
    fn default() -> Settings {
        Settings {
            memory_limit: MemoryLimit::default(),
            threads: builtin_threads(),
            verbosity: 1,
            expressions_of_r: false,
        }
    }
}

/// What a call did to its result beside what it was asked for: the facts from
/// which [`Notes::diagnostics()`] words the call's messages. Each part is empty
/// where the call has nothing to state.
#[derive(Debug, Clone, Default, PartialEq)]
#[non_exhaustive]
pub struct Notes {
    /// The type of the table of the call, which the changes of storage name.
    pub(super) of: Option<QualifiedName>,
    /// The changes of storage ([`crate::diagnostic::conversions`]).
    pub changes: Vec<Change>,
    /// The facts of columns that the result lacks, for `facts_dropped`.
    pub facts_dropped: FactsDropped,
    /// The columns of original texts whose marks the call decides without naming them,
    /// for `texts_sensitive`.
    pub text_marks: TextMarks,
    /// The rules of the table that the result leaves out, for `rules_dropped`.
    pub rules_dropped: Option<RulesDropped>,
    /// The change of the result to a raven, for `type_changed`.
    pub type_changed: Option<TypeChanged>,
    /// The missing values of the condition that chose the rows, for
    /// `rule_aggregate_na` or `rule_rows_missing`, or that it reads no column, for
    /// `rule_reads_no_column`.
    pub rows_missing: Option<RowsNote>,
    /// Where a calculation of the call gives `NaN`, for `calculation_nan`.
    pub nan_results: Vec<CalculationNan>,
    /// Where a comparison of the call met a `NaN`, for `comparison_nan`.
    pub comparisons_nan: Vec<ComparisonNan>,
    /// The items that each `filter()` in the function of a map leaves out, for
    /// `rule_items_missing`.
    pub items_missing: Vec<ItemsMissing>,
    /// What the declaration of a type replaces in the table that a call converts
    /// to it, for `convert_replaced`.
    pub replaced: Option<Replaced>,
    /// The levels that a call removes, for `levels_removed`.
    pub levels_removed: Option<LevelsRemoved>,
    /// The cells in which a call makes `NaN` a missing value, for `nan_made_missing`.
    pub nan_made_missing: Option<NanMadeMissing>,
    /// What differs between the two declarations of an update, which
    /// [`Notes::diagnostics()`] leaves out: [`Updated::record()`] words it for a user
    /// who asks for it.
    pub updated: Option<Updated>,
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
    /// The unique columns of the table that an unpivot takes apart, for
    /// `unique_not_kept`.
    pub unique_not_kept: Option<UniqueNotKept>,
    /// The largest need of memory above half the limit, for `memory_share`.
    pub memory_share: Option<MemoryShare>,
    /// The messages whose facts another crate holds, such as those of a read of a
    /// table file.
    #[doc(hidden)]
    pub worded: Vec<Worded>,
}

impl Notes {
    /// Adds what the calculation of `other` states of its values, for the message of the
    /// call that reads its result: the items that it leaves out, and where it gives or
    /// compares `NaN`.
    pub fn add_calculation(&mut self, other: Notes) {
        self.items_missing.extend(other.items_missing);
        self.nan_results.extend(other.nan_results);
        self.comparisons_nan.extend(other.comparisons_nan);
    }
}

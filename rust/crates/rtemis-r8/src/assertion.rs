//! An assertion over the rows of a table: conditions that must be true in every row, or once
//! for conditions of whole columns, such as `n() >= 100`.
//!
//! [`check_conditions`] reads each condition as a report reads a rule
//! ([`crate::report::check_rules`]), but a condition that does not fit the table is refused,
//! and a condition that is missing fails: an assertion holds where each of its conditions is
//! true ([`Tally::is_true`]). [`crate::diagnostic::assertion`] words the failure.

use crate::access::{Access, Form};
use crate::ir::{ColumnDef, RuleDef};
use crate::report::Withheld;
use crate::rules::{Held, RowRule, RowsNotEvaluated, RuleError, Tally, TypeLookup};

/// The rows that a failed assertion names for each condition, of each of the three ways to
/// fail: false, missing, and without a value.
pub const LISTED_ROWS: usize = 5;

/// A condition of an assertion.
#[derive(Debug, Clone)]
pub struct AssertedCondition {
    /// The condition, with its `when` where it is a rule that has one. Its description is the
    /// rationale that a failure shows.
    pub rule: RuleDef,
    /// The texts of its user, where the condition names a value that `rule` holds as a
    /// constant.
    pub written: Option<Written>,
}

/// The texts of a condition as its user wrote them.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Written {
    /// The condition, without its `when`.
    pub condition: String,
    /// The operands of the comparison that the condition is, in their order; none for another
    /// condition.
    pub operands: Vec<String>,
}

/// What the conditions of an assertion are in a table.
#[derive(Debug, Clone)]
pub struct Tested {
    /// The rows of the table.
    pub rows: u64,
    /// What each condition is in them.
    pub tallies: Vec<Tally>,
}

/// Why a condition was not tested.
#[derive(Debug, Clone)]
pub enum NotTested {
    /// The table does not read.
    Table(Form),
    /// The condition at this position does not fit the columns.
    Condition(usize, Vec<RuleError>),
    /// The condition at this position is not evaluated.
    Rows(usize, RowsNotEvaluated),
}

/// `(table, columns, conditions, lookup) -> tested`: what each of `conditions` is in the rows of
/// `table`, with the first [`LISTED_ROWS`] rows where it is false, missing, or without a value.
/// The cells of the columns that the table's own type, whose columns are `own`, or its metadata
/// marks sensitive are withheld; all are where `own` is `None`, since the declaration of the
/// type is not found.
pub fn check_conditions<'a, A: Access<'a>>(
    table: A,
    own: Option<&[ColumnDef]>,
    conditions: &[AssertedCondition],
    lookup: &dyn TypeLookup,
) -> Result<Tested, NotTested> {
    let t = table
        .table::<ColumnDef>(&[], true)
        .map_err(NotTested::Table)?;
    let meta = table
        .table_metadata::<ColumnDef>(&[], &t)
        .map_err(NotTested::Table)?;
    let held = Held::<A, ColumnDef>::new(&[], table, &t, &meta);
    let withheld = Withheld::of(own, &t, &meta);
    let mut tallies = Vec::with_capacity(conditions.len());
    for (i, c) in conditions.iter().enumerate() {
        let mut rule = RowRule::assertion(&c.rule, &held, lookup)
            .map_err(|errors| NotTested::Condition(i, errors))?;
        rule.withhold(|column| withheld.has(column));
        let tally = rule.tally(table, t.rows as usize, LISTED_ROWS);
        tallies.push(tally.map_err(|cause| NotTested::Rows(i, cause))?);
    }
    Ok(Tested {
        rows: t.rows,
        tallies,
    })
}

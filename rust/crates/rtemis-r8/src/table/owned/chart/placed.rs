//! The place of each row in a chart of categories: its category, and its group beside the
//! others of the category.

use std::cmp::Reverse;

use super::{Call, as_text, complete, limits_of, text_of, written};
use crate::ir::Literal;
use crate::rules::Statistics;
use crate::table::chart::grouped;
use crate::table::chart::refusal::Why;
use crate::table::owned::extract::taken;
use crate::table::owned::{FactorColumn, OwnedColumn, TableError};

/// The options that name a side of a chart of categories by its role, and stand in a
/// document under another name.
pub(super) const BY_ROLE: [&str; 5] = [
    "category",
    "value",
    "category_label",
    "value_label",
    "value_limits",
];

/// The rows of a table by a column: the texts of its groups in their order, and the
/// position among them of the group of each row.
pub(super) struct Groups {
    pub texts: Vec<String>,
    pub of_row: Vec<usize>,
}

impl Groups {
    /// The factor of `codes`, positions among the groups, from 0.
    pub fn factor(&self, codes: impl Iterator<Item = usize>) -> OwnedColumn {
        let codes: Vec<i32> = codes.map(|c| c as i32 + 1).collect();
        let levels = self.texts.iter().map(|t| Box::from(t.as_str())).collect();
        let made = FactorColumn::new(codes.into(), levels, false);
        OwnedColumn::Factor(made.expect("distinct texts, and a code of one for each row"))
    }
}

/// The columns in which a row that a chart leaves out has no finite value.
#[derive(Default)]
pub(super) struct Lacking {
    pub columns: Vec<String>,
    pub is_infinite: bool,
}

impl Lacking {
    /// Clears `is_complete` at each row in which the column `i` has no finite value.
    pub fn check(&mut self, call: &Call, i: usize, is_complete: &mut [bool]) {
        let cells = &call.table.columns()[i];
        let is_lacking = complete(cells, is_complete, &mut self.is_infinite);
        if is_lacking && !self.columns.contains(&call.name(i)) {
            self.columns.push(call.name(i));
        }
    }
}

/// The positions in the table of the rows that have a category and a group, in ascending
/// order, and the category and the group of each, where the chart has them.
pub(super) struct Placed {
    pub rows: Vec<u32>,
    pub categories: Option<Groups>,
    pub groups: Option<Groups>,
}

impl Call<'_> {
    /// The rows of `is_named` by the columns `category` and `group`. The refusals are those
    /// of more categories or groups than a chart has.
    pub(super) fn placed(
        &self,
        category: &[usize],
        group: &[usize],
        is_named: &[bool],
    ) -> Result<Placed, TableError> {
        self.check_groups("category", category, is_named)?;
        self.check_groups("group", group, is_named)?;
        let rows = (0..).zip(is_named).filter(|(_, is)| **is);
        let rows: Vec<u32> = rows.map(|(i, _)| i).collect();
        let groups_of = |i: &usize| -> Result<Groups, TableError> {
            let kept = taken([&self.table.columns()[*i]].into_iter(), &rows, 1)?;
            let (texts, of_row) = grouped(&kept[0]);
            Ok(Groups { texts, of_row })
        };
        Ok(Placed {
            categories: category.first().map(groups_of).transpose()?,
            groups: group.first().map(groups_of).transpose()?,
            rows,
        })
    }

    /// The positions of `n` names, by the option `order`: their own order, or that of the
    /// falling mean or median of the `values` of each, where a name without a value stands last.
    pub(super) fn ordered(&self, n: usize, values: impl Fn(usize) -> Vec<f64>) -> Vec<usize> {
        let mut order: Vec<usize> = (0..n).collect();
        if let Some(by @ ("mean" | "median")) = self.given("order").and_then(as_text) {
            let of = |name: usize| {
                Statistics::of(&mut values(name))
                    .map(|s| if by == "mean" { s.mean } else { s.median })
            };
            let of: Vec<Option<f64>> = order.iter().map(|&name| of(name)).collect();
            order.sort_by(|&a, &b| {
                let [a, b] = [a, b].map(|i| Reverse(of[i].unwrap_or(f64::NEG_INFINITY)));
                a.partial_cmp(&b).expect("finite numbers")
            });
        }
        order
    }

    /// The limits of the axis of the values that the call gives, by their name in a document.
    pub(super) fn value_limits(&self) -> Result<Option<(&'static str, Literal)>, TableError> {
        let Some(l) = self.given("value_limits") else {
            return Ok(None);
        };
        let limits = limits_of(l, false).ok_or_else(|| {
            let (given, is_time) = (written(l), false);
            self.refused("value_limits", Why::Limits { given, is_time })
        })?;
        Ok(Some(("ylim", limits)))
    }

    /// The labels of the two axes, those that the call gives before `category` and `value`,
    /// by the side at which each stands, which is its name in a document.
    pub(super) fn labels_by_side(
        &self,
        category: Option<String>,
        value: Option<String>,
    ) -> impl Iterator<Item = (&'static str, Literal)> {
        let label = |option: &str, left_out: Option<String>| {
            self.given(option).cloned().or(left_out.map(text_of))
        };
        let category = label("category_label", category);
        let value = label("value_label", value);
        let (across, up) = match self.given("horizontal") {
            Some(Literal::Logical(true)) => (value, category),
            _ => (category, value),
        };
        let sides = [("xlab", across), ("ylab", up)];
        sides
            .into_iter()
            .filter_map(|(side, l)| l.map(|l| (side, l)))
    }
}

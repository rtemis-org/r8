//! The items that the condition of a `filter()` over an array leaves out because it is
//! missing for them, and the information message that counts them, `rule_items_missing`.

use crate::diagnostic::{Diagnostic, MISSING_VALUES, Severity, Suggestion};
use crate::ir::{Logic, Operator};
use crate::message::{group_digits, in_backticks, pluralize};
use crate::problem::Syntax;
use crate::rules::text::shown_in;

/// The items that one `filter()` of a calculation leaves out because its condition is
/// missing for them.
///
/// ```text
/// 1 of 3 items was left out because it is missing. [rule_items_missing]
///   Suggestion: keep it with the condition `.x > 1 || is_missing(.x)`;
///               leave it out without this message with the condition `.x > 1 && !is_missing(.x)`
/// ```
#[derive(Debug, Clone, PartialEq)]
pub struct ItemsMissing {
    /// The place of the `filter()` in the calculation, `/mean/0`.
    pub path: String,
    /// The condition, the body of the function.
    pub condition: Logic,
    /// The items for which it is missing, at least one.
    pub count: u64,
    /// The items of the calls of the `filter()` that leave one out: more than one call where
    /// a function around it calls it for each of its own items.
    pub items: u64,
    /// The items that are missing themselves.
    pub missing: u64,
}

impl ItemsMissing {
    /// The code of the message.
    pub const CODE: &'static str = "rule_items_missing";

    /// Adds the items to those of the same `filter()` in `all`.
    pub(crate) fn added_to(self, all: &mut Vec<ItemsMissing>) {
        match all.iter_mut().find(|x| x.path == self.path) {
            Some(x) => {
                x.count += self.count;
                x.items += self.items;
                x.missing += self.missing;
            }
            None => all.push(self),
        }
    }

    /// The message.
    pub fn record(&self, s: &dyn Syntax) -> Diagnostic {
        let one = self.count == 1;
        let (it, was, is) = match one {
            true => ("it", "was", "it is"),
            false => ("them", "were", "they are"),
        };
        let text = |e: &Logic| in_backticks(&shown_in(e, s));
        let tested = self.tested();
        let because = match tested {
            Logic::Element(_) => format!("{is} missing"),
            e => format!("the condition {} is missing for {it}", text(e)),
        };
        let headline = format!(
            "{} of {} {was} left out because {because}.",
            group_digits(self.count),
            pluralize(self.items, "item", "items"),
        );
        let call = |op, args: &[Logic]| crate::ir::build::call(op, args.to_vec());
        let is_missing = call(Operator::IsNa, std::slice::from_ref(tested));
        let present = call(Operator::Not, std::slice::from_ref(&is_missing));
        let suggest = |what: &str, op, other: Logic| {
            let with = text(&call(op, &[self.condition.clone(), other]));
            Suggestion::words(format!("{what} with the condition {with}"))
        };
        let leave = format!("leave {it} out without this message");
        Diagnostic {
            suggestions: vec![
                suggest(&format!("keep {it}"), Operator::Or, is_missing),
                suggest(&leave, Operator::And, present),
            ],
            ..Diagnostic::new(Self::CODE, MISSING_VALUES, Severity::Info, headline)
        }
    }

    /// The expression that is missing for the items left out and for no other: the item
    /// that a comparison reads, which is missing wherever its item is, where no more items
    /// are left out than are missing, and otherwise the whole condition.
    fn tested(&self) -> &Logic {
        use Operator::{Ge, Gt, Le, Lt, StrictEq, StrictNe};
        match &self.condition {
            Logic::Call {
                op: StrictEq | StrictNe | Lt | Le | Gt | Ge,
                args,
            } => match &**args {
                [item @ Logic::Element(_), _] | [_, item @ Logic::Element(_)]
                    if self.count == self.missing =>
                {
                    item
                }
                _ => &self.condition,
            },
            _ => &self.condition,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::problem::Neutral;
    use crate::rules::{ExprPlace, NoSession, parse};

    fn message(call: &str, count: u64, missing: u64) -> String {
        let read = parse(call, ExprPlace::Arrays, &NoSession).expect(call);
        let Logic::Call { args, .. } = read else {
            panic!("{call} is no call")
        };
        let missing = ItemsMissing {
            path: String::new(),
            condition: args[1].body().clone(),
            count,
            items: 1200,
            missing,
        };
        missing.record(&Neutral).render(&Neutral)
    }

    #[test]
    fn a_comparison_of_the_item_names_the_item() {
        assert_eq!(
            message("filter(x, .x > 1)", 1, 1),
            "1 of 1,200 items was left out because it is missing. [rule_items_missing]\n  \
             Suggestion: keep it with the condition `.x > 1 || is_missing(.x)`;\n              \
             leave it out without this message with the condition `.x > 1 && !is_missing(.x)`"
        );
        let named = message("filter(x, |v| limit < v)", 1_100, 1_100);
        let first = "1,100 of 1,200 items were left out because they are missing.";
        assert!(named.starts_with(first), "{named}");
        assert!(named.contains("`limit < v || is_missing(v)`"), "{named}");
    }

    #[test]
    fn another_condition_is_tested_whole() {
        let text = message("filter(x, .x > mean(x))", 2, 1);
        let first = "were left out because the condition `.x > mean(x)` is missing for them.";
        assert!(text.contains(first), "{text}");
        let kept = "`.x > mean(x) || is_missing(.x > mean(x))`";
        assert!(text.contains(kept), "{text}");
    }
}

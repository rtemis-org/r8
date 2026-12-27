//! The names of the elements that a host's expression reads: `.x`, and a name that a
//! function inside a call gives, `|v|` in r8's text and `\(v)` in R. The reader of each
//! host enters a closure ([`Closures::enter`]), reads its body, in which
//! [`Closures::unnamed`] and [`Closures::named`] give the elements, and leaves it
//! ([`Closures::leave`]), so that one name has one meaning in every host.
//!
//! A name is that of the nearest closure that gives it, before a field or a column of
//! the name. `.x` is the element of the nearest closure without a name, of which nested
//! closures have one at most.

use super::read::{ClosureFault, ReadFault};
use super::spelling::is_na_rm_allowed;
use crate::ir::{Closure, Element, Logic, Operator, Spelling};

/// The closures around an expression that a host reads, the nearest last.
#[derive(Debug, Default)]
pub struct Closures {
    around: Vec<Spelling>,
    /// A closure without a name stands in another.
    nested: bool,
}

impl Closures {
    /// Enters a closure whose element has the name `name`, `None` for `.x`.
    pub fn enter(&mut self, name: Option<&str>) {
        let written = name.map_or(Spelling::Dot, Spelling::of);
        self.nested |= is_unnamed(&written) && self.around.iter().any(is_unnamed);
        self.around.push(written);
    }

    /// The condition of `op` over `of`: the closure of `body`, which is left. Refuses
    /// two nested closures without a name at the outer one, and a closure without a
    /// name whose body does not read `.x`.
    pub fn leave(&mut self, op: Operator, of: &Logic, body: Logic) -> Result<Logic, ClosureFault> {
        let closure = self.leave_unchecked(body);
        let unnamed = is_unnamed(closure.written());
        // The print names the element where `.x` alone would not read back.
        let named = |c: &Closure| {
            let condition = Logic::Closure(Box::new(c.clone()));
            Box::new(crate::ir::build::call(op, vec![of.clone(), condition]))
        };
        if unnamed && !self.around.iter().any(is_unnamed) && std::mem::take(&mut self.nested) {
            let named = named(&closure);
            return Err(ClosureFault::Nested { named });
        }
        if unnamed && !self.nested && !closure.reads_element() {
            let collection = of.clone().into_closure();
            let over = closure.body().replaced(&collection, &Logic::element());
            let reads = !matches!(of, Logic::Array(_)) && over != *closure.body();
            // `length(x) > 3` reads the collection as a whole.
            let reads = reads && !summarizes(closure.body());
            let named = match reads {
                true => named(&Closure::new(Spelling::Dot, over)),
                false => named(&closure),
            };
            let is_value = matches!(
                closure.body(),
                Logic::Array(_) | Logic::Integer(_) | Logic::Double(_) | Logic::String(_)
            );
            let named = (reads || !is_value).then_some(named);
            return Err(ClosureFault::Unread { op, named, reads });
        }
        Ok(Logic::Closure(Box::new(closure)))
    }

    /// The closure of `body`, which is left, for a tree that a message shows.
    pub(crate) fn leave_unchecked(&mut self, body: Logic) -> Closure {
        Closure::new(self.around.pop().unwrap_or(Spelling::Dot), body)
    }

    /// `.x` and the names of a member of it; `None` outside every closure, and a refusal
    /// where each closure around it names its element.
    pub fn unnamed(&self, members: &[&str]) -> Result<Option<Logic>, ReadFault> {
        match (self.element(is_unnamed, members)?, self.around.last()) {
            (None, Some(nearest)) => Err(ReadFault::Closure(ClosureFault::Named {
                name: nearest.name().to_string(),
            })),
            (found, _) => Ok(found),
        }
    }

    /// The element that the first of `names` names, and the names of a member of it;
    /// `None` where it is the name of no element.
    pub fn named(&self, names: &[&str]) -> Result<Option<Logic>, ReadFault> {
        let Some((first, members)) = names.split_first() else {
            return Ok(None);
        };
        self.element(|w| !is_unnamed(w) && w.name() == *first, members)
    }

    fn element(
        &self,
        of: impl Fn(&Spelling) -> bool,
        members: &[&str],
    ) -> Result<Option<Logic>, ReadFault> {
        let mut around = self.around.iter().rev().enumerate();
        let Some((depth, written)) = around.find(|(_, w)| of(w)) else {
            return Ok(None);
        };
        let depth = u8::try_from(depth).unwrap_or(u8::MAX);
        let element = Element::new(depth, members, written.clone())?;
        Ok(Some(Logic::Element(Box::new(element))))
    }
}

/// The closure that the name of `op` alone gives, `is_missing` for `is_missing(.x)`.
pub fn of_function(op: Operator) -> Logic {
    let body = crate::ir::build::call(op, vec![Logic::element()]);
    Logic::Closure(Box::new(Closure::new(Spelling::Bare, body)))
}

fn is_unnamed(written: &Spelling) -> bool {
    !matches!(written, Spelling::Named(_))
}

/// Whether `e` takes a summary or the length of a vector.
fn summarizes(e: &Logic) -> bool {
    match e {
        Logic::Call { op, .. } if is_na_rm_allowed(*op) || *op == Operator::Length => true,
        e => e.body().operands().iter().any(summarizes),
    }
}

#[cfg(test)]
mod tests {
    use crate::problem::Neutral;
    use crate::rules::session::NoSession;
    use crate::rules::{ExprPlace, parse};

    /// Each refusal of the condition of `all()` and `any()`, with its suggestion.
    #[test]
    fn a_wrong_condition_is_refused_with_the_call_that_is_meant() {
        for (text, sentence, hint) in [
            (
                "all(x, |v| .x > 0)",
                "each item must be read by the name that the function gives it, `v`, not `.x`",
                None,
            ),
            (
                "all(x, 3 > 0)",
                "the condition of `all()` must read `.x`, which stands for each item",
                Some("to test the same for every item, write `all(x, |v| 3 > 0)`"),
            ),
            (
                "all(x, x > 0)",
                "the condition of `all()` must read `.x`, which stands for each item",
                Some("write `all(x, .x > 0)`"),
            ),
            (
                "all(x, [1, 2])",
                "the condition of `all()` must read `.x`, which stands for each item",
                None,
            ),
            (
                "all(x, any(y, .x > 0))",
                "the item of the outer condition must have a name of its own, since the inner \
                 condition also reads `.x`",
                Some("write `all(x, |v| any(y, .x > 0))`"),
            ),
            (
                "|v| v > 0",
                "a function of an item must be the condition of `all()` or `any()`",
                Some("write the call around it: the values to test, then this function"),
            ),
        ] {
            let e = parse(text, ExprPlace::Rule, &NoSession).expect_err(text);
            assert_eq!(e.code, "rule_closure", "{text}");
            let told = hint.map_or(sentence.to_string(), |h: &str| format!("{sentence}; {h}"));
            assert_eq!(e.fault.sentence(&Neutral), told, "{text}");
        }
    }
}

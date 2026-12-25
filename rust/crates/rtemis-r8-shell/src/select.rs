//! The columns that `select()` and `drop()` name with `each()`: an `each()` alone, or a
//! list of names and `each()`.

use rtemis_r8::diagnostic::tables::{SelectListFault, select_items_problem, select_list_refusal};
use rtemis_r8::diagnostic::{Diagnostic, Object, Received};
use rtemis_r8::index::IndexFault;
use rtemis_r8::ir::{Logic, Operator};
use rtemis_r8::rules::calc::selection_of_items;
use rtemis_r8::rules::each::{SelectItem, SelectItemsFault};
use rtemis_r8::rules::{ExprPlace, SessionValue, from_parsed};
use rtemis_r8::table::owned::OwnedView;
use rtemis_r8_lang::{SourceSpan, Value as Written, ValueKind};
use rtemis_r8_parser::{ParsedExpr, ParsedExprKind};

use crate::refusal::Refusal;
use crate::session::{Run, SYNTAX, Session};
use crate::value::{Table, Value};

/// An item of a list that selects columns.
enum Item {
    Name(String),
    Each(Logic),
}

impl Item {
    fn select(&self) -> SelectItem<'_> {
        match self {
            Item::Name(n) => SelectItem::Name(n),
            Item::Each(e) => SelectItem::Each(e),
        }
    }
}

/// The expression of `v` where it is a call of `each()`.
pub(crate) fn each_of(v: &Written) -> Option<&ParsedExpr> {
    let ValueKind::Expression(e) = v.kind() else {
        return None;
    };
    let of = matches!(
        e.kind(),
        ParsedExprKind::Call {
            op: Operator::Each,
            ..
        }
    );
    of.then_some(e)
}

/// The items of `v`, of which one is an `each()`; `None` for another value.
pub(crate) fn with_each(v: &Written) -> Option<&[Written]> {
    let items = match v.kind() {
        ValueKind::List(items) => &**items,
        _ => std::slice::from_ref(v),
    };
    items.iter().any(|i| each_of(i).is_some()).then_some(items)
}

impl Session {
    /// The list of the names of the columns that `items` select in `x`, in the order
    /// of the items, each once. An item is one string or an `each()`.
    pub(crate) fn selected(
        &self,
        items: &[Written],
        x: &Table,
        run: &mut Run<'_>,
    ) -> Result<Value, Refusal> {
        let mut read = Vec::with_capacity(items.len());
        for (at, v) in items.iter().enumerate() {
            read.push(match each_of(v) {
                Some(e) => Item::Each(from_parsed(e, ExprPlace::Calculation, self)?),
                None => match bare_name(v) {
                    Some(name) => {
                        return Err(self.not_an_item(items, at, received(SYNTAX.name(name))));
                    }
                    None => match self.value(v, run)? {
                        Value::Constant(Logic::String(s)) => Item::Name(s.into()),
                        other => {
                            let found = match other.in_expression() {
                                SessionValue::Other(found) => found,
                                _ => {
                                    let text = match self.held_list(v) {
                                        Some((name, _)) => ["@", name].concat(),
                                        None => other.text(),
                                    };
                                    received(format!("`{text}`"))
                                }
                            };
                            return Err(self.not_an_item(items, at, found));
                        }
                    },
                },
            });
        }
        let read: Vec<_> = read.iter().map(Item::select).collect();
        let found = selection_of_items(OwnedView::new(x), x.table_type().def(), &read);
        match found.expect("a table of the core reads") {
            Ok((positions, _)) => {
                let name = |i: usize| Logic::String(x.names().get(i).into());
                let names = positions.into_iter().map(name).collect();
                Ok(Value::Constant(Logic::Array(names)))
            }
            Err(fault) => {
                let at = match &fault {
                    SelectItemsFault::Each { at, .. } => *at,
                    SelectItemsFault::Name(
                        IndexFault::Unknown { at, .. } | IndexFault::Repeated { at, .. },
                    ) => *at as usize,
                    SelectItemsFault::Name(_) => 0,
                };
                let names: Vec<_> = x.names().iter().map(ToString::to_string).collect();
                let error = select_items_problem(&fault, &read, &names, SYNTAX);
                Err(refused(error, items[at].span()))
            }
        }
    }

    /// The refusal of the item at `at` of `items`, which is `received`, with the list that is
    /// meant where the items are names, lists of names, and `each()`.
    fn not_an_item(&self, items: &[Written], at: usize, received: Received) -> Refusal {
        let mut meant = Vec::with_capacity(items.len());
        let known = items
            .iter()
            .all(|v| self.add_meant(v, &mut meant).is_some());
        let meant: Option<Vec<_>> = known.then(|| meant.iter().map(Item::select).collect());
        let fault = SelectListFault::Item { at, received };
        let error = select_list_refusal(&fault, meant.as_deref(), SYNTAX);
        refused(error, items[at].span())
    }

    /// Adds the items that `v` means to `out`: the names of a list are items each.
    fn add_meant(&self, v: &Written, out: &mut Vec<Item>) -> Option<()> {
        if let Some(e) = each_of(v) {
            out.push(Item::Each(
                from_parsed(e, ExprPlace::Calculation, self).ok()?,
            ));
        } else if let Some(name) = bare_name(v) {
            out.push(Item::Name(name.into()));
        } else if let Some((_, names)) = self.held_list(v) {
            out.extend(names.into_iter().map(|n| Item::Name(n.into())));
        } else if let ValueKind::List(items) = v.kind() {
            items.iter().try_for_each(|v| self.add_meant(v, out))?;
        } else {
            let ValueKind::Expression(e) = v.kind() else {
                return None;
            };
            let ParsedExprKind::String(s) = e.kind() else {
                return None;
            };
            out.push(Item::Name(s.to_string()));
        }
        Some(())
    }

    /// The name and the strings of the list that `v` writes as a value of the session,
    /// such as `@keys`.
    fn held_list<'a>(&'a self, v: &'a Written) -> Option<(&'a str, Vec<&'a str>)> {
        let ValueKind::Expression(e) = v.kind() else {
            return None;
        };
        let ParsedExprKind::SessionValue(path) = e.kind() else {
            return None;
        };
        let [(name, _)] = &**path else { return None };
        let Some(Value::Constant(Logic::Array(items))) = self.get(name) else {
            return None;
        };
        let strings = items.iter().map(|l| match l {
            Logic::String(s) => Some(&**s),
            _ => None,
        });
        Some((name, strings.collect::<Option<_>>()?))
    }
}

/// The name that `v` writes without quotes.
fn bare_name(v: &Written) -> Option<&str> {
    let ValueKind::Expression(e) = v.kind() else {
        return None;
    };
    match e.kind() {
        ParsedExprKind::Path(names) if names.len() == 1 => Some(&names[0].0),
        _ => None,
    }
}

fn received(text: String) -> Received {
    Received {
        text: Some(text),
        ..Received::of(Object::Other)
    }
}

fn refused(error: Diagnostic, at: SourceSpan) -> Refusal {
    Refusal::Record {
        error: Box::new(error),
        at,
    }
}

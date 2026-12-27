//! The columns that `select()`, `drop()`, and `pairwise_cor()` name with `each()`: an `each()`
//! alone, or a list of names and `each()`.

use rtemis_r8::diagnostic::tables::{SelectListFault, select_items_problem, select_list_refusal};
use rtemis_r8::diagnostic::{Diagnostic, Object, Received};
use rtemis_r8::index::IndexFault;
use rtemis_r8::ir::{Logic, Operator};
use rtemis_r8::rules::calc::selection_of_items;
use rtemis_r8::rules::each::{SelectItem, SelectItemsFault};
use rtemis_r8::rules::{ExprPlace, from_parsed};
use rtemis_r8::table::correlation::ColumnsRefusal;
use rtemis_r8::table::owned::OwnedView;
use rtemis_r8_lang::{SourceSpan, Value as Written, ValueKind};
use rtemis_r8_parser::{ParsedExpr, ParsedExprKind};

use crate::call::name_received;
use crate::refusal::{self as refuse, Refusal};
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
    /// of the items, each once. An item is a name, a string, `@names`, or an `each()`.
    pub(crate) fn selected(
        &self,
        items: &[Written],
        x: &Table,
        run: &mut Run<'_>,
    ) -> Result<Value, Refusal> {
        let mut read = Vec::with_capacity(items.len());
        // The place in the text of each of `read`: `@names` gives several.
        let mut places = Vec::with_capacity(items.len());
        for (at, v) in items.iter().enumerate() {
            match each_of(v) {
                Some(e) => read.push(Item::Each(from_parsed(e, ExprPlace::Calculation, self)?)),
                None => match self.columns_of_item(v, false, run)? {
                    Ok(names) => read.extend(names.into_iter().map(Item::Name)),
                    Err(found) => {
                        let SourceSpan { start, end } = v.span();
                        let written = || run.text[start as usize..end as usize].to_string();
                        let found = format!("`{}`", found.unwrap_or_else(written));
                        let meant = self.meant(items, run);
                        let meant: Option<Vec<_>> =
                            meant.as_ref().map(|m| m.iter().map(Item::select).collect());
                        let received = Received {
                            text: Some(found),
                            ..Received::of(Object::Other)
                        };
                        let fault = SelectListFault::Item { at, received };
                        let error = select_list_refusal(&fault, meant.as_deref(), SYNTAX);
                        return Err(refused(error, v.span()));
                    }
                },
            }
            places.resize(read.len(), v.span());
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
                let mut error = select_items_problem(&fault, &read, &names, SYNTAX);
                // `select([keys, each()])`, where `keys` holds names.
                if let SelectItem::Name(n) = read[at]
                    && error.suggestions.is_empty()
                    && self.get(n).is_some_and(Value::is_constant)
                {
                    error.suggestions = vec![refuse::for_the_value(&["@", n].concat(), n)];
                }
                let place = places[at];
                name_received(
                    &mut error,
                    &run.text[place.start as usize..place.end as usize],
                );
                Err(refused(error, place))
            }
        }
    }

    /// The items that `items` mean, where those of a list in the list are items each.
    fn meant(&self, items: &[Written], run: &mut Run<'_>) -> Option<Vec<Item>> {
        let mut out = Vec::with_capacity(items.len());
        for v in items {
            match (v.kind(), each_of(v)) {
                (ValueKind::List(items), _) => out.extend(self.meant(items, run)?),
                (_, Some(e)) => out.push(Item::Each(
                    from_parsed(e, ExprPlace::Calculation, self).ok()?,
                )),
                _ => {
                    let names = self.columns_of_item(v, false, run).ok()?.ok()?;
                    out.extend(names.into_iter().map(Item::Name));
                }
            }
        }
        Some(out)
    }
}

/// The refusal of an `each()` at `at`, the one item of the `columns` of `pairwise_cor()`,
/// where the `names` that it selects are fewer than two.
pub(crate) fn a_pair_matched(at: SourceSpan, names: &Value, run: &Run<'_>) -> Result<(), Refusal> {
    let Value::Constant(Logic::Array(names)) = names else {
        return Ok(());
    };
    if names.len() > 1 {
        return Ok(());
    }
    let few = ColumnsRefusal::Few {
        column: names.first().and_then(|name| match name {
            Logic::String(name) => Some(name.to_string()),
            _ => None,
        }),
        each: Some(run.text[at.start as usize..at.end as usize].to_string()),
    };
    Err(refused(Diagnostic::refusal(&few, SYNTAX), at))
}

fn refused(error: Diagnostic, at: SourceSpan) -> Refusal {
    Refusal::Record {
        error: Box::new(error),
        at,
    }
}

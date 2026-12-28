//! The tables that a host shows in viewers, such as the tabs of an editor or of a notebook:
//! the pages of their cells, and the rows of a condition in an order.
//!
//! A viewer asks by JSON documents, and [`Viewers`] answers from any thread. Each table shares
//! its columns with the host's own, so that a viewer costs the positions of its rows alone.
//! What a condition means is the host's, by the trait [`Rows`].

use std::cell::RefCell;
use std::panic::{AssertUnwindSafe, catch_unwind, resume_unwind};
use std::sync::atomic::{AtomicU64, Ordering::Relaxed};
use std::sync::{Arc, Mutex, MutexGuard, PoisonError};

use serde_json::{Value as Json, json};

use super::owned::{PageOptions, Settings, Table};
use crate::layout::Decimals;
use crate::message::{call_fault_text, pluralize};
use crate::problem::{R8Syntax, Syntax};
use crate::progress;

pub mod document;

/// The rows and the columns of a page of a table at most.
const LARGEST_PAGE: (usize, usize) = (200, 50);

/// The rows of a table that a viewer shows, and their order.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct Arrangement {
    /// The condition that a row meets, `age >= 18`; empty for every row.
    pub condition: String,
    /// The columns that order the rows, the first foremost, each with whether it descends;
    /// none for the order of the table.
    pub by: Vec<(String, bool)>,
}

impl Arrangement {
    /// `table -> message`: takes the columns that `table` lacks out of the order, and states
    /// each.
    pub fn keep_columns_of(&mut self, table: &Table) -> String {
        let mut told = String::new();
        self.by.retain(|(column, _)| {
            let is_held = table.names().iter().any(|n| n == column);
            if !is_held {
                told.push_str(&format!(
                    "The sort by `{column}` was turned off: the table has no column `{column}`.\n"
                ));
            }
            is_held
        });
        told
    }
}

/// How a host finds the rows of an arrangement, and what it says of them.
pub trait Rows: Send + 'static {
    /// The positions in `table` of the rows of `arrangement`, from 0 and in its order, and
    /// what the host says of them; the error is its refusal. The messages call the table
    /// `name`. Where the table `is_new` in its viewer, `arrangement` is that of the one before
    /// it, and loses what the table does not take.
    ///
    /// A walk of the core's ends by unwinding once nobody waits for the rows, and a walk of
    /// the host's own does where it calls [`progress::tick()`].
    fn find(
        &self,
        table: &Table,
        name: &str,
        arrangement: &mut Arrangement,
        is_new: bool,
    ) -> Result<(Vec<u32>, String), String>;

    /// The statement of a script that gives the rows of `arrangement` of the table that `text`
    /// gives; `None` where the host has none.
    fn statement(&self, text: &str, arrangement: &Arrangement) -> Option<String>;

    /// What the host says where [`Rows::find()`] fails by a fault of the code.
    fn fault(&self) -> String {
        call_fault_text("view.rs:find")
    }
}

/// What takes the answer to an arrangement.
type Tell = Arc<dyn Fn(Json) + Send + Sync>;

/// The tables of a host's viewers, each under a number `output`, from 1. A clone holds the
/// same tables.
#[derive(Clone)]
pub struct Viewers(Arc<Mutex<Held>>);

struct Held {
    /// How the host writes a missing value and counts the rows.
    syntax: &'static (dyn Syntax + Sync),
    views: Vec<(usize, View)>,
    /// The number of the last one.
    last: usize,
    tell: Option<Tell>,
}

/// A table of a viewer, with the rows that the viewer shows of it.
struct View {
    table: Table,
    /// What gave the table, `labs |> filter(age >= 18)`.
    text: String,
    /// What the messages call the table.
    name: String,
    /// The number of the arrangement that the viewer asked for last, [`GONE`] once the table
    /// is let go. The thread of an earlier one ends.
    asked: Arc<AtomicU64>,
    /// The number of the arrangement that the pages have, and the positions of its rows;
    /// `None` for the table as it is.
    rows: Option<(u64, Arc<Vec<u32>>)>,
}

/// The number of no arrangement, which ends that of a table that is let go.
const GONE: u64 = u64::MAX;

impl Drop for View {
    fn drop(&mut self) {
        self.asked.store(GONE, Relaxed);
    }
}

/// The viewers of r8, which counts the rows from 1.
impl Default for Viewers {
    fn default() -> Self {
        Viewers::new(&R8Syntax)
    }
}

impl Viewers {
    /// The viewers of a host that writes `syntax`, without a table.
    pub fn new(syntax: &'static (dyn Syntax + Sync)) -> Viewers {
        Viewers(Arc::new(Mutex::new(Held {
            syntax,
            views: Vec::new(),
            last: 0,
            tell: None,
        })))
    }

    fn held(&self) -> MutexGuard<'_, Held> {
        self.0.lock().unwrap_or_else(PoisonError::into_inner)
    }

    /// Sets what takes the answers to the arrangements, or that nothing does.
    pub fn tell_by(&self, tell: Option<Tell>) {
        self.held().tell = tell;
    }

    /// Keeps `table`, which `text` gave and the messages call `name`, for a viewer, and gives
    /// its number.
    pub fn keep(&self, text: &str, name: &str, table: Table) -> usize {
        let mut held = self.held();
        held.last += 1;
        let view = View {
            table,
            text: text.to_string(),
            name: name.to_string(),
            asked: Arc::default(),
            rows: None,
        };
        let output = held.last;
        held.views.push((output, view));
        output
    }

    /// Lets the table `output` go, with the thread that looks for its rows.
    pub fn close(&self, output: usize) {
        self.held().views.retain(|(n, _)| *n != output);
    }

    /// Lets every table go, as [`Viewers::close()`] lets one.
    pub fn close_all(&self) {
        self.held().views.clear();
    }

    /// How many tables are kept.
    pub fn count(&self) -> usize {
        self.held().views.len()
    }

    /// The table `output`, and what the messages call it.
    pub fn table(&self, output: usize) -> Option<(Table, String)> {
        self.held()
            .view(output)
            .map(|v| (v.table.clone(), v.name.clone()))
    }

    /// The page of the table `output` that its viewer asks for by `of`: `rows` and `columns`,
    /// each a first position and one after the last, at most 200 rows and 50 columns;
    /// `decimals`, those that an earlier page gave each of these columns, or `null`; and whether to
    /// `count_missing`, over every row of the table, and to give the `distributions`, a `plot`
    /// of each whole column. Where the viewer shows an arrangement, `rows` are positions in it,
    /// `request` is its number, and `numbers` are those of its rows in the table, from 1 or
    /// from 0 as the host counts. The answer has in `line` the type and the size of the whole table, as [`line()`] words them.
    /// No cell of a sensitive column is in it. `None` for a table that is let go.
    pub fn page(&self, output: usize, of: &Json) -> Option<Json> {
        // No other question waits for the page.
        let (table, rows, syntax) = {
            let mut held = self.held();
            let syntax = held.syntax;
            let view = held.view(output)?;
            (view.table.clone(), view.rows.clone(), syntax)
        };
        let find = || page(&table, rows, output, of, syntax);
        let mut page = catch_unwind(AssertUnwindSafe(find)).ok()??;
        page["line"] = json!(line(&table));
        Some(page)
    }

    /// Finds, on a thread of its own, the rows that the viewer of the table `output` asks for
    /// by `of`: `request`, a number above that of its last question; `condition`, a text, or
    /// `null`; and `by`, the columns that order the rows, `{"name": "crp", "descending":
    /// true}` each. A table that `is_new` takes what it can of them, those of the table before
    /// it in the viewer. What [`Viewers::tell_by()`] set then takes the number of the `rows`,
    /// or `null` where `host` refuses them, and the pages keep the rows that they had; the
    /// `condition` and the order `by` that gave them; the `total` of the table's rows; the
    /// `message` of the host; and the `statement` that gives the rows in a script. Without a
    /// condition and a column, the pages are those of the table as it is.
    ///
    /// The thread ends, without an answer, once a later question follows, the table is let go,
    /// or the last clone of these viewers is: it holds the table, and not the viewers. `None`
    /// where the question is none, or the table is let go.
    pub fn arrange(&self, output: usize, of: &Json, host: impl Rows) -> Option<()> {
        let request = of["request"].as_u64().filter(|n| *n != GONE)?;
        let columns = of["by"].as_array().into_iter().flatten();
        let column = |c: &Json| Some((c["name"].as_str()?.to_string(), c["descending"] == true));
        let is_new = of["is_new"] == true;
        let mut arrangement = Arrangement {
            condition: of["condition"].as_str().unwrap_or_default().to_string(),
            by: columns.map(column).collect::<Option<_>>()?,
        };
        let (table, name, text, asked) = {
            let mut held = self.held();
            let view = held.view(output)?;
            view.asked.store(request, Relaxed);
            let asked = Arc::clone(&view.asked);
            (
                view.table.clone(),
                view.name.clone(),
                view.text.clone(),
                asked,
            )
        };
        let viewers = Arc::downgrade(&self.0);
        std::thread::spawn(move || {
            FINDS.set(Some((asked, request)));
            progress::set_hook(Some(end_if_late));
            let find = || host.find(&table, &name, &mut arrangement, is_new);
            let found = catch_unwind(AssertUnwindSafe(find));
            let Some(viewers) = viewers.upgrade().map(Viewers) else {
                return;
            };
            let mut held = viewers.held();
            let Some(view) = held.view(output) else {
                return;
            };
            if view.asked.load(Relaxed) != request {
                return;
            }
            let (rows, message) = match found {
                Ok(Ok((rows, message))) => (Some(rows.len()), {
                    let is_as_it_is = arrangement == Arrangement::default();
                    view.rows = (!is_as_it_is).then(|| (request, Arc::new(rows)));
                    message
                }),
                Ok(Err(message)) => (None, message),
                Err(_) => (None, host.fault()),
            };
            let tell = held.tell.clone();
            drop(held);
            let Arrangement { condition, by } = &arrangement;
            let by = by
                .iter()
                .map(|(name, down)| json!({"name": name, "descending": down}));
            let told = json!({
                "output": output, "request": request, "rows": rows, "total": table.rows(),
                "condition": Some(condition).filter(|c| !c.is_empty()),
                "by": by.collect::<Json>(),
                "message": message.trim(),
                "statement": rows.and_then(|_| host.statement(&text, &arrangement)),
            });
            if let Some(tell) = tell {
                tell(told);
            }
        });
        Some(())
    }
}

impl Held {
    fn view(&mut self, output: usize) -> Option<&mut View> {
        let view = self.views.iter_mut().find(|(n, _)| *n == output);
        view.map(|(_, view)| view)
    }
}

thread_local! {
    /// The arrangement that this thread finds: the number that its viewer asked for last, and
    /// its own.
    static FINDS: RefCell<Option<(Arc<AtomicU64>, u64)>> = const { RefCell::new(None) };
}

/// Ends the walk of an arrangement once its viewer has asked for another one or has closed.
fn end_if_late() {
    let is_late = |f: &Option<(Arc<AtomicU64>, u64)>| {
        (f.as_ref()).is_some_and(|(asked, own)| asked.load(Relaxed) != *own)
    };
    if FINDS.with_borrow(is_late) {
        resume_unwind(Box::new(()));
    }
}

/// `name -> message`: what a viewer says where the host lacks the table that it asks for, by the
/// `name` that held it or by its number alone.
pub fn not_held(name: Option<&str>) -> String {
    let table = name.map_or("the table of this tab".to_string(), |n| {
        format!("a table `{n}`")
    });
    format!(
        "The session does not hold {table}.\n  Suggestion: run the cell that makes the table, and \
         open the viewer again"
    )
}

/// The type and the size of `table`: `table, 212 rows × 9 columns`.
pub fn line(table: &Table) -> String {
    format!("{}, {}", kind(table), extent(table))
}

/// The type of `table`, and `table` where it takes any columns.
pub fn kind(table: &Table) -> String {
    match table.table_type() {
        of if of.is_raven() => "table".to_string(),
        of => of.name().to_string(),
    }
}

/// The rows and the columns of `table`: `212 rows × 9 columns`.
pub fn extent(table: &Table) -> String {
    let rows = pluralize(table.rows() as u64, "row", "rows");
    let columns = pluralize(table.columns().len() as u64, "column", "columns");
    format!("{rows} × {columns}")
}

/// The page of `table` that [`Viewers::page()`] gives, of the rows `arranged`.
fn page(
    table: &Table,
    arranged: Option<(u64, Arc<Vec<u32>>)>,
    output: usize,
    of: &Json,
    syntax: &'static (dyn Syntax + Sync),
) -> Option<Json> {
    let range = |name: &str, most: usize| {
        let [from, to] = [0, 1].map(|i| of[name][i].as_u64().unwrap_or_default() as usize);
        from..to.clamp(from, from.saturating_add(most))
    };
    let decimals = |d: &Json| match d.as_str() {
        Some("each") => Some(Decimals::Each),
        _ => Some(Decimals::Same(d.as_u64()?.try_into().ok()?)),
    };
    let given = of["decimals"].as_array();
    let given = given.map(|d| d.iter().map(decimals).collect());
    let options = PageOptions::default()
        .syntax(syntax)
        .base(syntax.base())
        .exact(true)
        .decimals(given.unwrap_or_default());
    let whole = options
        .clone()
        .count_missing(of["count_missing"] == true)
        .distributions(of["distributions"] == true);
    let (rows, columns) = LARGEST_PAGE;
    let (rows, columns) = (range("rows", rows), range("columns", columns));
    let Some((request, found)) = arranged else {
        return Some(document::page(output, &table.page(rows, columns, &whole)));
    };
    let rows = rows.start.min(found.len())..rows.end.min(found.len());
    let shown = &found[rows.clone()];
    // The header is that of the table, and the cells are those of the rows shown.
    let mut page = table.page(0..0, columns, &whole);
    let names: Vec<&str> = page.page.iter().map(|c| &*c.name).collect();
    let (cells, _) = table.index(shown, &names, &Settings::default()).ok()?;
    let cells = cells.page(0..shown.len(), 0..names.len(), &options);
    for (column, of) in page.page.iter_mut().zip(cells.page) {
        (column.cells, column.decimals) = (of.cells, of.decimals);
    }
    (page.rows, page.row_range) = (found.len(), rows);
    let mut page = document::page(output, &page);
    page["request"] = json!(request);
    page["numbers"] = shown
        .iter()
        .map(|r| u64::from(*r) + syntax.base())
        .collect();
    Some(page)
}

#[cfg(test)]
mod tests;

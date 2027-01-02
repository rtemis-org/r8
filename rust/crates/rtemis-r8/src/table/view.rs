//! The tables that a host shows in viewers, such as the tabs of an editor or of a notebook:
//! the pages of their cells, and the rows of a condition in an order.
//!
//! A viewer asks by JSON documents, and [`Viewers`] answers from any thread. Each table shares
//! its columns with the host's own, so that a viewer costs the positions of its rows alone.
//! What a condition means is the host's, by the trait [`Rows`].

use std::borrow::Cow;
use std::cell::RefCell;
use std::panic::{AssertUnwindSafe, catch_unwind, resume_unwind};
use std::sync::atomic::{AtomicU64, Ordering::Relaxed};
use std::sync::{Arc, Mutex, MutexGuard, PoisonError};

use serde_json::{Value as Json, json};

use super::owned::{OwnedColumn, PageOptions, Settings, Table};
use crate::diagnostic::tables::BY_TEMPLATE;
use crate::diagnostic::{Diagnostic, Severity};
use crate::layout::Decimals;
use crate::message::{call_fault_text, pluralize};
use crate::name::is_identifier;
use crate::problem::{R8Syntax, Syntax};
use crate::progress;
use crate::rules::template;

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
    /// The rows where the condition is missing, which [`Rows::find()`] counts and the viewer
    /// states beside those that it shows.
    pub undecided: u64,
}

impl Arrangement {
    /// The condition of a statement that gives the rows shown: with `?? false` where it is
    /// missing in some row, which a `filter()` otherwise refuses.
    pub fn decided(&self) -> Cow<'_, str> {
        let condition = self.condition.trim();
        // An `if` takes parentheses as an operand.
        let is_if = |rest: &str| rest.starts_with(|c: char| c == '(' || c.is_whitespace());
        match self.undecided {
            0 => Cow::Borrowed(condition),
            _ if condition.strip_prefix("if").is_some_and(is_if) => {
                Cow::Owned(format!("({condition}) ?? false"))
            }
            _ => Cow::Owned(format!("{condition} ?? false")),
        }
    }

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

    /// `(table, find) -> (positions, message)`: the rows that `find` gives of the arrangement
    /// of an earlier table in the new table `table`. The arrangement loses the columns of its
    /// order that `table` lacks, and a condition that `find` refuses, each of which the message
    /// states.
    pub fn find_again(
        &mut self,
        table: &Table,
        mut find: impl FnMut(&mut Arrangement) -> Result<Vec<u32>, String>,
    ) -> Result<(Vec<u32>, String), String> {
        let mut told = self.keep_columns_of(table);
        let mut rows = find(self);
        if let Err(refused) = &rows
            && !self.condition.trim().is_empty()
        {
            told.push_str(&format!(
                "The filter was turned off: it does not fit the new table of this tab.\n{}\n",
                refused.trim_end()
            ));
            self.condition.clear();
            rows = find(self);
        }
        Ok((rows?, told))
    }

    /// `(table, kept, sort) -> positions`: the positions in `table` of the rows `kept` by the
    /// condition, `None` for every row, in the order of `sort`. `sort` takes the table of the
    /// rows kept, which has the columns of the order alone, and gives its positions. No other
    /// column is copied.
    pub fn sorted(
        &self,
        table: &Table,
        kept: Option<Vec<u32>>,
        s: &dyn Syntax,
        sort: impl FnOnce(Table) -> Result<Vec<u32>, String>,
    ) -> Result<Vec<u32>, String> {
        if self.by.is_empty() {
            return Ok(kept.unwrap_or_else(|| (0..table.rows() as u32).collect()));
        }
        let Some(kept) = kept else {
            return sort(table.clone());
        };
        let by: Vec<&str> = self.by.iter().map(|(name, _)| &**name).collect();
        let keys = table.index(&kept, &by, &Settings::default());
        let (keys, _) = keys.map_err(|e| e.diagnostic(s).render(s))?;
        let order = sort(keys)?;
        Ok(order.into_iter().map(|r| kept[r as usize]).collect())
    }
}

/// `(message, table, syntax) -> text`: what a viewer of `table` says of `d`, a message on the
/// condition of its field, which takes no template string. A message that is no refusal is
/// without its code.
pub fn field_text(mut d: Diagnostic, table: &Table, s: &dyn Syntax) -> String {
    if d.code == template::CODE {
        let example = example(table).map_or(String::new(), |e| format!(", such as `{e}`"));
        return format!(
            "The filter must read the columns of the table alone, not a value of the session.\n  \
             Suggestion: write the value itself in the filter{example}"
        );
    }
    d.suggestions.retain(|t| !t.gloss.starts_with(BY_TEMPLATE));
    for t in &mut d.suggestions {
        t.gloss = bare(&t.gloss);
    }
    let text = d.render(s);
    match d.severity {
        Severity::Info => text.replacen(&format!(" [{}]", d.code), "", 1),
        _ => text,
    }
}

/// `gloss` with the text of each template string, `` `t"is_nan(crp)"` ``, in its place, as the
/// field takes it: `` `is_nan(crp)` ``.
fn bare(gloss: &str) -> String {
    let (mut out, mut rest) = (String::with_capacity(gloss.len()), gloss);
    while let Some((before, from)) = rest.split_once("`t\"") {
        let Some((code, after)) = from.split_once("\"`") else {
            break;
        };
        out.push_str(before);
        out.push('`');
        let mut chars = code.chars();
        while let Some(c) = chars.next() {
            match c {
                // The escapes of a quote and of a backslash, and a doubled brace.
                '\\' | '{' | '}' => out.extend(chars.next()),
                c => out.push(c),
            }
        }
        out.push('`');
        rest = after;
    }
    out + rest
}

/// `table -> condition`: a condition that shows the form of one, `age > 10`, on the first column
/// of numbers whose name stands without backticks; `None` for a table without one.
pub fn example(table: &Table) -> Option<String> {
    let is_number = |c: &OwnedColumn| matches!(c, OwnedColumn::Double(_) | OwnedColumn::Integer(_));
    let mut columns = table.names().iter().zip(table.columns());
    let (name, _) = columns.find(|(name, c)| is_number(c) && is_identifier(name))?;
    Some(format!("{name} > 10"))
}

/// How a host finds the rows of an arrangement, and what it says of them.
pub trait Rows: Send + 'static {
    /// The positions in `table` of the rows of `arrangement`, from 0 and in its order, and
    /// what the host says of them; the error is its refusal. The host counts in `arrangement`
    /// the rows where its condition is missing, which are not among them. The messages call the table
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

/// What the viewer says where the user stopped a filter or a sort.
pub const STOPPED: &str =
    "You stopped this filter or sort. The table keeps the rows that it showed before.";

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
    /// from 0 as the host counts. The answer has in `line` the type and the size of the whole
    /// table, as [`line()`] words them. No cell of a sensitive column is in it. `None` for a
    /// table that is let go.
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
    /// `condition` and the order `by` that gave them; the `total` of the table's rows, and
    /// of them those `undecided`, where the condition is missing; the
    /// `message` of the host; and the `statement` that gives the rows in a script. Without a
    /// condition and a column, the pages are those of the table as it is.
    ///
    /// The thread ends, without an answer, once a later question follows, the table is let go,
    /// or the last clone of these viewers is: it holds the table, and not the viewers. `None`
    /// where the question is none, or the table is let go.
    pub fn arrange(&self, output: usize, of: &Json, host: impl Rows) -> Option<()> {
        let mut question = self.question(output, of)?;
        let viewers = Arc::downgrade(&self.0);
        std::thread::spawn(move || {
            FINDS.set(Some((Arc::clone(&question.asked), question.request)));
            progress::set_hook(Some(end_if_late));
            let find = || question.find(&host);
            let found = catch_unwind(AssertUnwindSafe(find)).unwrap_or_else(|_| Err(host.fault()));
            let Some(viewers) = viewers.upgrade().map(Viewers) else {
                return;
            };
            let Some(told) = viewers.settle(&question, &host, found) else {
                return;
            };
            let tell = viewers.held().tell.clone();
            if let Some(tell) = tell {
                tell(told);
            }
        });
        Some(())
    }

    /// Finds the rows that [`Viewers::arrange()`] finds within this call, for a host without
    /// threads, and gives what [`Viewers::tell_by()`] takes there. The hook of the host's own
    /// statements ends the walk, which unwinds through this call and leaves the pages as they
    /// are.
    pub fn arrange_here(&self, output: usize, of: &Json, host: &impl Rows) -> Option<Json> {
        let mut question = self.question(output, of)?;
        let found = question.find(host);
        self.settle(&question, host, found)
    }

    /// The arrangement that `of` asks for of the table `output`, which ends an earlier one.
    fn question(&self, output: usize, of: &Json) -> Option<Question> {
        let request = of["request"].as_u64().filter(|n| *n != GONE)?;
        let columns = of["by"].as_array().into_iter().flatten();
        let column = |c: &Json| Some((c["name"].as_str()?.to_string(), c["descending"] == true));
        let arrangement = Arrangement {
            condition: of["condition"].as_str().unwrap_or_default().to_string(),
            by: columns.map(column).collect::<Option<_>>()?,
            undecided: 0,
        };
        let mut held = self.held();
        let view = held.view(output)?;
        view.asked.store(request, Relaxed);
        Some(Question {
            output,
            request,
            arrangement,
            is_new: of["is_new"] == true,
            table: view.table.clone(),
            name: view.name.clone(),
            text: view.text.clone(),
            asked: Arc::clone(&view.asked),
        })
    }

    /// Gives the pages the rows `found` for `question`, and gives the answer to it; `None` where
    /// a later question follows or the table is let go.
    fn settle(&self, question: &Question, host: &impl Rows, found: Found) -> Option<Json> {
        let Question {
            output,
            request,
            arrangement,
            table,
            ..
        } = question;
        let mut held = self.held();
        let view = held.view(*output)?;
        if view.asked.load(Relaxed) != *request {
            return None;
        }
        let (rows, message) = match found {
            Ok((rows, message)) => (Some(rows.len()), {
                let is_as_it_is = *arrangement == Arrangement::default();
                view.rows = (!is_as_it_is).then(|| (*request, Arc::new(rows)));
                message
            }),
            Err(message) => (None, message),
        };
        drop(held);
        let Arrangement {
            condition,
            by,
            undecided,
        } = arrangement;
        let by = by
            .iter()
            .map(|(name, down)| json!({"name": name, "descending": down}));
        Some(json!({
            "output": output, "request": request, "rows": rows, "total": table.rows(),
            "undecided": undecided, "condition": Some(condition).filter(|c| !c.is_empty()),
            "by": by.collect::<Json>(),
            "message": message.trim(),
            "statement": rows.and_then(|_| host.statement(&question.text, arrangement)),
        }))
    }
}

/// The rows of an arrangement with what the host says of them, or its refusal.
type Found = Result<(Vec<u32>, String), String>;

/// An arrangement that a viewer asks for.
struct Question {
    output: usize,
    request: u64,
    arrangement: Arrangement,
    is_new: bool,
    table: Table,
    name: String,
    /// What gave the table.
    text: String,
    /// The number of the arrangement that the viewer asked for last.
    asked: Arc<AtomicU64>,
}

impl Question {
    fn find(&mut self, host: &impl Rows) -> Found {
        host.find(&self.table, &self.name, &mut self.arrangement, self.is_new)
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

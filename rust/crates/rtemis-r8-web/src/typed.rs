//! The typed functions over tables, for the script of a page: a table that the page holds by
//! a number, a filter and a summary of it by expressions given as values, and its cells as
//! the bytes of typed arrays.

use std::borrow::Cow;
use std::collections::BTreeSet;
use std::ops::Range;
use std::path::Path;
use std::rc::Rc;
use std::sync::Arc;

use rtemis_r8::diagnostic::messages::sensitive::hash_refusal;
use rtemis_r8::diagnostic::{Diagnostic, Severity};
use rtemis_r8::hash::SensitiveMode;
use rtemis_r8::ir::Logic;
use rtemis_r8::metadata::TableMetadata;
use rtemis_r8::problem::{R8Syntax, Syntax};
use rtemis_r8::rules::calc::{Entry, Naming, expand};
use rtemis_r8::rules::reads;
use rtemis_r8::table::owned::{
    Aggregate, ArrowValues, Assignment, ColumnNames, Error, Notes, OwnedColumn, OwnedView,
    PageOptions, SampleGroups, Settings, TablePage, Values,
};
use rtemis_r8::table::reshape::{Columns, RowOrder, Unpivot};
use rtemis_r8::text::format_size;
use rtemis_r8_io::{
    ReadCall, ReadTableOptions, TextForm, WriteTableOptions, unread_columns, write_table,
};
use rtemis_r8_lang::RecipeCall;
use rtemis_r8_shell::document::typed::{
    ArrayPlace, CellsAsked, ColumnAsked, ColumnsAsked, DistributionsAsked, ExtremesAsked,
    LevelsChange, NamesAsked, OrderAsked, PairsAsked, RelevelAsked, RowsRefused, SampleAsked,
    SetAsked, UnpivotAsked, WriteAsked, arrays_json, binding_json, by_asked, cells_asked,
    columns_asked, columns_given_asked, condition_asked, condition_text_json, distributions_asked,
    distributions_json, extremes_asked, file_asked, hash_json, names_asked, new_names_asked,
    order_asked, pairs_asked, recipe_asked, recipe_calls_json, recipe_json, recipe_names_asked,
    refusal_json, relevel_asked, sample_asked, set_asked, table_columns_json, table_json,
    unpivot_asked, unread_columns_json, write_asked, written_json,
};
use rtemis_r8_shell::document::{End, OutputDocument, message_json};
use rtemis_r8_shell::{
    RecipeArguments, Table, Value, call_fault_text, column_summaries, read_file,
};

use crate::Host;
use crate::given::{GiveBytes, column_of, statements};
use crate::guard::{Ended, guarded};
use crate::levels::{Levels, with_levels};

/// The answer for a number under which the host keeps no table.
pub(crate) const RELEASED: &str = "r8 no longer holds this table: it was released, or r8 started again \
                        without it.\n  \
                        Suggestion: open the file again, or repeat the filter or the summary that \
                        made the table";

/// Takes the bytes of the arrays of a call: the place of the first of them, the bytes, and
/// the number of bytes of all arrays.
pub type TakeBytes<'a> = &'a mut dyn FnMut(usize, &[u8], usize);

/// A table that the page holds: every row of it, or those at positions, from 0, in their
/// order, so that a filter and a sort copy no column.
pub struct Held {
    pub table: Table,
    rows: Option<Rc<Vec<u32>>>,
}

/// Why a typed function gives no answer.
enum Refusal {
    /// The core's refusal.
    Core(Box<Diagnostic>),
    /// The core's refusal of some rows.
    Rows(Box<Diagnostic>, RowsRefused),
    /// The refusal of the entry of a recipe at this position, from 0.
    Entry(usize, Box<Refusal>),
    /// A sentence of this crate.
    Text(String),
}

impl From<Error> for Refusal {
    fn from(e: Error) -> Refusal {
        let refusal = Box::new(e.diagnostic(&R8Syntax));
        match RowsRefused::of(&e) {
            Some(rows) => Refusal::Rows(refusal, rows),
            None => Refusal::Core(refusal),
        }
    }
}

impl From<Box<Diagnostic>> for Refusal {
    fn from(d: Box<Diagnostic>) -> Refusal {
        Refusal::Core(d)
    }
}

impl Refusal {
    fn json(&self) -> String {
        match self {
            Refusal::Core(d) => refusal_json(d, None, None),
            Refusal::Rows(d, rows) => refusal_json(d, Some(rows), None),
            Refusal::Entry(entry, refusal) => match &**refusal {
                Refusal::Core(d) => refusal_json(d, None, Some(*entry)),
                Refusal::Rows(d, rows) => refusal_json(d, Some(rows), Some(*entry)),
                other => other.json(),
            },
            Refusal::Text(text) => message_json(text, Severity::Error),
        }
    }
}

/// The settings of a read of cells beside a call, which gives no message.
fn silent() -> Settings {
    Settings::default().with_verbosity(0)
}

fn strs(names: &[String]) -> Vec<&str> {
    names.iter().map(String::as_str).collect()
}

impl Held {
    /// The whole table `table`.
    pub fn whole(table: Table) -> Held {
        Held { table, rows: None }
    }

    fn row_count(&self) -> usize {
        (self.rows.as_ref()).map_or(self.table.rows(), |rows| rows.len())
    }

    pub fn page(
        &self,
        rows: Range<usize>,
        columns: Range<usize>,
        options: &PageOptions,
    ) -> TablePage {
        match &self.rows {
            None => self.table.page(rows, columns, options),
            Some(at) => self.table.page_at(at, rows, columns, options),
        }
    }

    /// The table of the rows `at` with the columns that a call reads, those of `names` in the
    /// order of the table, or its first one where the call reads none, whose rows it counts.
    /// A name that no column has gives the table without rows, whose refusal is that of the
    /// call over the whole table.
    fn read_at(&self, at: &[u32], names: &[String]) -> Result<Table, Error> {
        let of = self.table.names();
        let found: Option<BTreeSet<usize>> = names.iter().map(|n| of.find(n).first()).collect();
        let Some(mut found) = found else {
            return Ok(self.table.take(&[], &silent())?.0);
        };
        if found.is_empty() && !self.table.columns().is_empty() {
            found.insert(0);
        }
        let names: Vec<&str> = found.iter().map(|&i| of.get(i)).collect();
        Ok(self.table.index(at, &names, &silent())?.0)
    }

    /// The rows where `condition` is true, which share the columns.
    fn filter(&self, condition: &Logic) -> Result<(Held, Notes), Refusal> {
        let settings = Settings::default();
        let (rows, notes) = match &self.rows {
            None => self.table.rows_where(condition, &settings)?,
            Some(at) => {
                let read = self.read_at(at, &reads(condition))?;
                let (mut rows, notes) = read.rows_where(condition, &settings)?;
                rows.iter_mut().for_each(|r| *r = at[*r as usize]);
                (rows, notes)
            }
        };
        let held = Held {
            table: self.table.clone(),
            rows: Some(Rc::new(rows)),
        };
        Ok((held, notes))
    }

    /// The rows in the order of the columns of `asked`, which share the columns. Rows of equal
    /// keys keep their order.
    fn sort(&self, asked: &OrderAsked) -> Result<(Held, Notes), Refusal> {
        let (by, descending) = (strs(&asked.by), strs(&asked.descending));
        let settings = Settings::default();
        let rows = match &self.rows {
            None => self.table.row_order(&by, &descending, &settings)?,
            Some(at) => {
                let read = self.read_at(at, &[&asked.by[..], &asked.descending].concat())?;
                let mut rows = read.row_order(&by, &descending, &settings)?;
                rows.iter_mut().for_each(|r| *r = at[*r as usize]);
                rows
            }
        };
        let held = Held {
            table: self.table.clone(),
            rows: Some(Rc::new(rows)),
        };
        Ok((held, Notes::default()))
    }

    /// The first of the rows that are equal by the columns `by`, by every column where they
    /// are `None`, which share the columns.
    fn deduplicate(&self, by: Option<&[String]>) -> Result<(Held, Notes), Refusal> {
        let settings = Settings::default();
        let names = by.map(strs);
        let rows = match &self.rows {
            None => self.table.rows_deduplicated(names.as_deref(), &settings)?,
            Some(at) => {
                let read = match by {
                    Some(by) => self.read_at(at, by)?,
                    None => self.whole_table()?,
                };
                let mut rows = read.rows_deduplicated(names.as_deref(), &settings)?;
                rows.iter_mut().for_each(|r| *r = at[*r as usize]);
                rows
            }
        };
        let held = Held {
            table: self.table.clone(),
            rows: Some(Rc::new(rows)),
        };
        Ok((held, Notes::default()))
    }

    /// The correlation of each pair of the columns of `asked`, a row for each pair.
    fn pairwise_cor(&self, asked: &PairsAsked) -> Result<(Held, Notes), Refusal> {
        let coefficient = asked.coefficient.clone().map_err(Refusal::Text)?;
        let columns = strs(&asked.columns);
        let settings = Settings::default();
        let of = |x: &Table| x.pairwise_cor(&columns, coefficient, asked.skip_missing, &settings);
        let (made, notes) = match &self.rows {
            None => of(&self.table)?,
            Some(at) => of(&self.read_at(at, &asked.columns)?)?,
        };
        Ok((Held::whole(made), notes))
    }

    /// The rows `chosen` of the whole table, which are rows of this one, in the order of this
    /// one. They share the columns.
    fn of_chosen(&self, chosen: Vec<u32>) -> (Held, Notes) {
        let rows = match &self.rows {
            Some(at) if !at.is_sorted() => {
                let is_chosen = |row: &u32| chosen.binary_search(row).is_ok();
                at.iter().copied().filter(is_chosen).collect()
            }
            _ => chosen,
        };
        let held = Held {
            table: self.table.clone(),
            rows: Some(Rc::new(rows)),
        };
        (held, Notes::default())
    }

    /// A sample of the rows. The rows of a filter are chosen by their positions in the table
    /// that was filtered, so that they stay in the sample of each filter that keeps them.
    fn sample(&self, asked: &SampleAsked) -> Result<(Held, Notes), Refusal> {
        let by = strs(&asked.by);
        let groups = (!by.is_empty()).then_some(SampleGroups {
            by: &by,
            at_least: asked.min_per_group,
        });
        let among = self.rows.as_ref().map(|at| at.as_slice());
        let settings = Settings::default();
        let rows = (self.table).rows_sampled(asked.n, asked.seed, among, groups, &settings)?;
        Ok(self.of_chosen(rows))
    }

    /// The rows with the lowest or the highest cell of a column of `asked` in their group.
    fn rows_at_extremes(&self, asked: &ExtremesAsked) -> Result<(Held, Notes), Refusal> {
        let (columns, by) = (strs(&asked.columns), strs(&asked.by));
        let among = self.rows.as_ref().map(|at| at.as_slice());
        let settings = Settings::default();
        let rows = (self.table).rows_at_extremes(&columns, &by, among, &settings)?;
        Ok(self.of_chosen(rows))
    }

    /// The document of the counts of the columns of `asked`, over the rows of the table and
    /// over those of them where its condition is true.
    fn distributions(&self, asked: &DistributionsAsked) -> Result<String, Refusal> {
        let read;
        let table = match &self.rows {
            None => &self.table,
            Some(at) => {
                let of_condition = asked.among.as_ref().map(reads).unwrap_or_default();
                read = self.read_at(at, &[&asked.columns[..], &of_condition].concat())?;
                &read
            }
        };
        let settings = silent();
        let among = asked.among.as_ref();
        let among = among.map(|condition| table.rows_where(condition, &settings));
        let among = among.transpose()?.map(|(rows, _)| rows);
        // One call of the core counts a part of many columns.
        let names = strs(&asked.columns);
        let mut columns = Vec::with_capacity(names.len());
        while columns.len() < names.len() {
            let left = &names[columns.len()..];
            let made = table.distributions(Some(left), among.as_deref(), &settings)?;
            columns.extend_from_slice(made.columns());
        }
        let count = among.as_ref().map(Vec::len);
        Ok(distributions_json(
            table.rows(),
            count,
            &columns,
            asked.max_levels,
        ))
    }

    /// The table with the columns of `asked`, replaced or added: those of an expression, an
    /// aggregate in it over the row's group, and those whose cells `give` gives. It shares the other columns with a table of every row, and copies those of
    /// the rows at positions.
    fn set(&self, asked: &SetAsked, give: GiveBytes) -> Result<(Held, Notes), Refusal> {
        let by = strs(&asked.by);
        let mut cells = Vec::new();
        let mut facts = Vec::new();
        for (name, given) in &asked.columns {
            if let ColumnAsked::Array(array) = given {
                cells.push(column_of(name, array, give)?);
                facts.extend(statements(&self.table, name, array));
            }
        }
        // Each array has its cells, in the order of the arrays.
        let mut cells = cells.iter();
        let columns = asked.columns.iter().filter_map(|(column, given)| {
            let values = match given {
                ColumnAsked::Expression(expr) => Values::Expr(expr),
                ColumnAsked::Array(_) => Values::Cells(cells.next()?),
            };
            let ty = asked.types.iter().find(|(name, _)| name == column);
            let ty = ty.map(|(_, ty)| *ty);
            Some(Assignment { column, values, ty })
        });
        let columns: Vec<Assignment> = columns.collect();
        let settings = Settings::default();
        let (made, notes) = match &self.rows {
            None => (self.table).assign_with_facts(&columns, &facts, &by, &settings)?,
            Some(at) => {
                let (read, _) = self.table.take(at, &silent())?;
                read.assign_with_facts(&columns, &facts, &by, &settings)?
            }
        };
        Ok((Held::whole(made), notes))
    }

    /// The table with the levels of a column as `asked` states them, those that the cells of
    /// the rows hold among them. It shares the other columns with a table of every row, and
    /// copies those of the rows at positions.
    fn relevel(&self, asked: &RelevelAsked) -> Result<(Held, Notes), Refusal> {
        let whole = self.whole_table()?;
        let (column, settings) = (&*asked.column, Settings::default());
        let (made, notes) = match &asked.change {
            LevelsChange::Set(levels) => whole.set_levels(column, Some(&strs(levels)), &settings),
            LevelsChange::Rename(NamesAsked { from, to }) => {
                whole.rename_levels(column, &strs(from), &strs(to), &settings)
            }
        }?;
        Ok((Held::whole(made), notes))
    }

    /// The table with the columns that `call` chooses or names, which shares them. Rows at
    /// positions stay so, but where the type declares columns, against which `call` can check
    /// cells: those of the rows alone.
    fn with_columns(
        &self,
        call: impl FnOnce(&Table) -> Result<(Table, Notes), Error>,
    ) -> Result<(Held, Notes), Refusal> {
        let is_checked = !self.table.table_type().def().columns.is_empty();
        if is_checked && self.rows.is_some() {
            let (made, notes) = call(&self.whole_table()?)?;
            return Ok((Held::whole(made), notes));
        }
        let (table, notes) = call(&self.table)?;
        let rows = self.rows.clone();
        Ok((Held { table, rows }, notes))
    }

    /// The rows `range` of those of the table, as far as it has them, which share the columns.
    fn slice(&self, range: Range<usize>) -> Held {
        let end = range.end.min(self.row_count());
        let range = range.start.min(end)..end;
        match &self.rows {
            None => Held::whole(self.table.slice(range)),
            Some(at) => Held {
                table: self.table.clone(),
                rows: Some(Rc::new(at[range].to_vec())),
            },
        }
    }

    /// The table of the rows alone, which copies the columns where the rows are at positions.
    fn whole_table(&self) -> Result<Table, Error> {
        Ok(match &self.rows {
            None => self.table.clone(),
            Some(at) => self.table.take(at, &silent())?.0,
        })
    }

    /// The long form of the table that `asked` states: a row for each stacked column of each
    /// row.
    fn unpivot(&self, asked: &UnpivotAsked) -> Result<(Held, Notes), Refusal> {
        let labels = asked.labels.as_ref().map(|labels| strs(labels));
        let settings = Settings::default();
        let call = Unpivot {
            columns: Columns::One(&strs(&asked.columns)),
            names_to: &asked.names_to,
            values_to: asked.values_to.as_deref(),
            labels: labels.as_deref(),
            drop_missing: asked.drop_missing,
            row_order: RowOrder::default(),
            memory_limit: settings.memory_limit,
            threads: settings.threads,
        };
        let (made, notes) = self.whole_table()?.unpivot(&call, &settings)?;
        Ok((Held::whole(made), notes))
    }

    /// The table with the cells of `asked`, whose bytes `give` gives, in its rows.
    fn write_cells(&self, asked: &CellsAsked, give: GiveBytes) -> Result<(Held, Notes), Refusal> {
        let mut cells = Vec::with_capacity(asked.columns.len());
        for (name, array) in &asked.columns {
            cells.push((name.as_str(), column_of(name, array, give)?));
        }
        let cells: Vec<_> = cells.iter().map(|(name, c)| (*name, c)).collect();
        let settings = Settings::default();
        let (made, notes) = (self.whole_table()?).write_cells(&asked.rows, &cells, &settings)?;
        Ok((Held::whole(made), notes))
    }

    /// A row for each group of the rows by `asked.by`, with its aggregates.
    fn summarize(&self, asked: &ColumnsAsked) -> Result<(Held, Notes), Refusal> {
        let by = strs(&asked.by);
        let aggregates = asked.columns.iter().map(|(name, expr)| Aggregate {
            name,
            expr,
            ty: None,
        });
        let aggregates: Vec<Aggregate> = aggregates.collect();
        let settings = Settings::default();
        let (made, notes) = match &self.rows {
            None => self.table.summarize(&aggregates, &by, &settings)?,
            Some(at) => {
                let read = self.read_at(at, &self.reads_of(asked, &by))?;
                read.summarize(&aggregates, &by, &settings)?
            }
        };
        Ok((Held::whole(made), notes))
    }

    /// The columns that a summary reads, those that an `each()` selects among them. Where the
    /// summary is refused, they hold a name that no column has.
    fn reads_of(&self, asked: &ColumnsAsked, by: &[&str]) -> Vec<String> {
        let entries = asked.columns.iter().map(|(name, expr)| Entry {
            name: Some(name),
            expr,
            names: None,
        });
        let entries: Vec<Entry> = entries.collect();
        let (view, def) = (OwnedView::new(&self.table), self.table.table_type().def());
        let expanded = expand(view, def, by, &entries, Naming::Entries);
        let read = expanded.map(|e| e.columns.iter().flat_map(|c| reads(&c.expr)).collect());
        let read: Vec<String> = read.unwrap_or_else(|_| vec![String::new()]);
        [&asked.by[..], &read].concat()
    }

    /// The cells of the columns `names`, given to `take`, and the document of their places.
    fn arrays(&self, names: &[String], take: TakeBytes) -> Result<String, Refusal> {
        let at = names
            .iter()
            .filter_map(|n| self.table.names().find(n).first());
        if let Some(refused) = at.into_iter().find_map(|i| self.table.read_refusal(i)) {
            let refused = Diagnostic::refusal(&refused, &R8Syntax);
            return Err(Refusal::Core(Box::new(refused)));
        }
        let asked = strs(names);
        let (read, _) = match &self.rows {
            None => self.table.select(&asked, &silent())?,
            Some(at) => self.table.index(at, &asked, &silent())?,
        };
        let at = |name: &&str| read.names().find(name).first().expect("a column asked for");
        let mut bytes = Bytes::default();
        let mut places = Vec::with_capacity(asked.len());
        for name in &asked {
            let (at, name) = (at(name), *name);
            let column = &read.columns()[at];
            let facts = column_summaries(&read, at, 1).pop();
            let buffers = column.arrow_buffers().map_err(Error::from)?;
            let mut place = ArrayPlace {
                name,
                kind: column.kind(),
                values: 0..0,
                offsets: None,
                valid: buffers.validity.map(|bits| bytes.add(bits.into())),
                levels: None,
                zone: None,
                unit: facts.as_ref().and_then(|f| f.unit.clone()),
                description: facts.and_then(|f| f.description),
            };
            place.values = match buffers.values {
                ArrowValues::Logical(bits) => {
                    let cell = |i: usize| (bits[i / 8] >> (i % 8)) & 1;
                    bytes.add((0..column.len()).map(cell).collect())
                }
                ArrowValues::Integer(x) | ArrowValues::Date(x) => bytes.add(bytes_of(x)),
                ArrowValues::Double(x) => bytes.add(bytes_of(x)),
                ArrowValues::CivilDatetime(x) => bytes.add(bytes_of(x)),
                ArrowValues::DateTime { cells, zone } => {
                    place.zone = zone;
                    bytes.add(bytes_of(cells))
                }
                ArrowValues::Factor { codes, levels, .. } => {
                    place.levels = Some(levels);
                    bytes.add(bytes_of(&codes).into_owned().into())
                }
                ArrowValues::Character {
                    offsets,
                    bytes: texts,
                } => {
                    let (first, last) = (offsets[0], offsets[column.len()]);
                    if i32::try_from(last - first).is_err() {
                        return Err(Refusal::Text(too_long(name, last - first)));
                    }
                    let offsets: Vec<i32> = offsets.iter().map(|o| (o - first) as i32).collect();
                    place.offsets = Some(bytes.add(bytes_of(&offsets).into_owned().into()));
                    let texts_at = first as usize..last as usize;
                    bytes.add(match texts {
                        Cow::Borrowed(texts) => texts[texts_at].into(),
                        Cow::Owned(texts) => texts[texts_at].to_vec().into(),
                    })
                }
            };
            places.push(place);
        }
        for (at, part) in &bytes.parts {
            take(*at, part, bytes.len);
        }
        Ok(arrays_json(read.rows(), &places))
    }
}

/// The table of integer columns named `names`, without a row.
fn table_without_rows<'a>(names: impl IntoIterator<Item = &'a str>) -> Result<Table, Error> {
    let names = ColumnNames::from_iter(names);
    let columns = vec![OwnedColumn::Integer(vec![].into()); names.len()];
    let facts = TableMetadata::empty(names.len());
    Table::new(0, Arc::new(names), columns, Arc::new(facts))
}

/// The refusal of a column whose texts have more bytes than the offsets of an array count.
fn too_long(name: &str, bytes: u64) -> String {
    format!(
        "The column {} must hold at most 2 GiB of text for the page to read it at once, not {}.\n  \
         Suggestion: filter the table to fewer rows first",
        R8Syntax.name(name),
        format_size(bytes)
    )
}

/// The parts of the bytes of a call, each at a multiple of 8 bytes, where an array of any
/// number can begin.
#[derive(Default)]
struct Bytes<'a> {
    parts: Vec<(usize, Cow<'a, [u8]>)>,
    len: usize,
}

impl<'a> Bytes<'a> {
    /// The place of `part`, after the parts before it.
    fn add(&mut self, part: Cow<'a, [u8]>) -> Range<usize> {
        let at = self.len.next_multiple_of(8);
        self.len = at + part.len();
        self.parts.push((at, part));
        at..self.len
    }
}

/// A number whose every byte is written, and of which any bytes are one.
pub(crate) trait Number: Copy + Default {}
impl Number for u8 {}
impl Number for i32 {}
impl Number for i64 {}
impl Number for f64 {}

/// The bytes of `cells`, in the order of the machine, which is that of a typed array.
fn bytes_of<T: Number>(cells: &[T]) -> Cow<'_, [u8]> {
    // SAFETY: the pointer and the length are those of `cells`, which is borrowed as long as
    // the bytes, and a `Number` has no byte that is not written.
    let bytes = unsafe { std::slice::from_raw_parts(cells.as_ptr().cast(), size_of_val(cells)) };
    Cow::Borrowed(bytes)
}

/// `call -> document`: the answer of `call`, or the message of the fault of r8 that ended it.
/// A stop gives the document of a stopped statement, by which the script of the page tells it
/// from a refusal.
fn told(call: impl FnOnce() -> String) -> String {
    match guarded(call) {
        Ended::Whole(document) => document,
        Ended::Stopped => OutputDocument::Ended(End::Stopped).json(0),
        Ended::Fault(place) => message_json(&call_fault_text(&place), Severity::Error),
    }
}

impl Host {
    /// `(number, call) -> document`: the answer of `call` over the table under `number`.
    fn over(&self, number: usize, call: impl FnOnce(&Held) -> Result<String, Refusal>) -> String {
        told(|| match self.tables.get(&number) {
            Some(held) => call(held).unwrap_or_else(|refusal| refusal.json()),
            None => message_json(RELEASED, Severity::Error),
        })
    }

    /// Keeps the table that `call` makes, whose document has its number, or gives the refusal.
    fn keep(&mut self, call: impl FnOnce(&Host) -> Result<(Held, Notes), Refusal>) -> String {
        self.keep_read(|host| {
            let (held, notes) = call(host)?;
            Ok((held, notes.diagnostics(&R8Syntax), None))
        })
    }

    /// [`Host::keep()`], with the form of the text file that the table was read from.
    fn keep_read(
        &mut self,
        call: impl FnOnce(&Host) -> Result<(Held, Vec<Diagnostic>, Option<TextForm>), Refusal>,
    ) -> String {
        told(|| match call(self) {
            Err(refusal) => refusal.json(),
            Ok((held, messages, form)) => {
                self.shown += 1;
                let (rows, columns) = (held.row_count(), held.table.columns().len());
                self.tables.insert(self.shown, held);
                table_json(self.shown, rows, columns, &messages, form)
            }
        })
    }

    /// `(number, call) -> document`: the table that `call` makes of the one under `number`.
    fn keep_of(
        &mut self,
        number: usize,
        call: impl FnOnce(&Held) -> Result<(Held, Notes), Refusal>,
    ) -> String {
        self.keep(|host| match host.tables.get(&number) {
            Some(held) => call(held),
            None => Err(Refusal::Text(RELEASED.to_string())),
        })
    }

    /// `file -> document`: the columns of a file that [`Host::open()`] refuses to read, each
    /// with the reason. No cell is read.
    pub fn unread_columns(&self, file: &str) -> String {
        told(
            || match unread_columns(file, &ReadTableOptions::default()) {
                Err(error) => Refusal::from(error).json(),
                Ok(columns) => {
                    let of = columns.iter().map(|c| (&*c.name, &*c.form));
                    unread_columns_json(&of.collect::<Vec<_>>())
                }
            },
        )
    }

    /// `{"file", "columns", "descriptor", "levels"} -> document`: the table of a file, or of
    /// the columns named, whose text columns that `levels` names are factors of these
    /// levels, from one read of the file. The document of a CSV or TSV file states the
    /// character between two cells and whether the first line is the header, by which another
    /// read need not find them.
    pub fn open(&mut self, asked: &str) -> String {
        let asked = match file_asked(asked) {
            Ok(asked) => asked,
            Err(refused) => return self.keep(|_| Err(Refusal::Core(refused))),
        };
        let options = ReadTableOptions::default();
        let options = match &asked.descriptor {
            Some(path) => options.descriptor_file(path),
            None => options,
        };
        let options = match &asked.columns {
            Some(columns) => options.columns(columns),
            None => options,
        };
        let options = match asked.filter {
            Some(condition) => options.filter(condition),
            None => options,
        };
        self.keep_read(|_| {
            let call = ReadCall {
                function: "R8::read_table",
                path: Path::new(&asked.file),
                label: &asked.file,
                ty: None,
                options: &options,
            };
            let read = call.cells(&Settings::default())?;
            if let Some(why) = read.failure(None) {
                return Err(why.error(call.function).into());
            }
            let form = read.form();
            let (table, notes) = read.into_table(&Settings::default())?;
            let notes = notes.diagnostics(&R8Syntax);
            if asked.levels.is_empty() {
                return Ok((Held::whole(table), notes, form));
            }
            let given = asked.levels.iter().map(|l| Levels {
                column: &l.column,
                is_ordered: l.is_ordered,
                levels: strs(&l.levels),
            });
            let given: Vec<Levels> = given.collect();
            let table = with_levels(&table, &asked.file, &given).map_err(Refusal::Text)?;
            Ok((Held::whole(table), notes, form))
        })
    }

    /// `name -> document`: the table that a name of the session holds, whose columns it
    /// shares.
    pub fn table(&mut self, name: &str) -> String {
        self.keep(|host| match host.session.get(name) {
            Some(Value::Table(table)) => Ok((Held::whole(table.clone()), Notes::default())),
            held => {
                let name = R8Syntax.name(name);
                Err(Refusal::Text(match held {
                    None => format!(
                        "The session has no table {name}.\n  \
                         Suggestion: run a statement that gives a table the name {name}"
                    ),
                    Some(value) => {
                        let value = value.line();
                        format!("{name} must be a table, not a value of another type ({value}).")
                    }
                }))
            }
        })
    }

    /// `(number, from, count) -> document`: columns of the table, without a cell of them.
    pub fn table_columns(&self, number: usize, from: usize, count: usize) -> String {
        self.over(number, |x| Ok(table_columns_json(&x.table, from, count)))
    }

    /// `(expression, number) -> document`: the table of the rows where the condition is true.
    pub fn filter(&mut self, asked: &str, number: usize) -> String {
        self.keep_of(number, |x| x.filter(&condition_asked(asked)?))
    }

    /// `(order, number) -> document`: the table of the rows in the order of columns.
    pub fn sort(&mut self, asked: &str, number: usize) -> String {
        self.keep_of(number, |x| x.sort(&order_asked(asked)))
    }

    /// `recipe -> document`: for each entry of the recipe of a view the columns that it reads and
    /// the form of its condition in a filter panel, or its refusal. No table is read.
    pub fn recipe_calls(&self, recipe: &str) -> String {
        told(|| {
            let entries = recipe_asked(recipe);
            let read = |(op, r8): &(String, String)| self.session.recipe_arguments(op, r8, None);
            recipe_calls_json(&entries.iter().map(read).collect::<Vec<_>>())
        })
    }

    /// `(recipe, names) -> document`: the recipe with new names of columns, all of them at once,
    /// and the rest of each entry as it is written.
    pub fn rename_recipe(&self, asked: &str) -> String {
        told(|| {
            let (mut entries, NamesAsked { from, to }) = recipe_names_asked(asked);
            let to = |name: &str| to.get(from.iter().position(|n| n == name)?).cloned();
            for (at, (op, r8)) in entries.iter_mut().enumerate() {
                *r8 = match RecipeCall::parse(op, r8) {
                    Ok(call) => call.rename(&to),
                    Err(fault) => {
                        return refusal_json(&fault.record(&R8Syntax), None, Some(at));
                    }
                };
            }
            recipe_json(&entries)
        })
    }

    /// `(recipe, number) -> document`: the table after each entry of the recipe, in their order,
    /// which shares the columns, or the refusal of an entry, with its position.
    pub fn apply_recipe(&mut self, recipe: &str, number: usize) -> String {
        let entries = recipe_asked(recipe);
        self.keep_read(|host| {
            let Some(held) = host.tables.get(&number) else {
                return Err(Refusal::Text(RELEASED.to_string()));
            };
            let mut made = Held {
                table: held.table.clone(),
                rows: held.rows.clone(),
            };
            let mut messages = Vec::new();
            for (at, (op, r8)) in entries.iter().enumerate() {
                let of = host.session.recipe_arguments(op, r8, Some(&made.table));
                let of = of.map_err(Refusal::from).and_then(|of| match of {
                    RecipeArguments::Filter(condition) => made.filter(&condition),
                    RecipeArguments::Sort { by, descending } => {
                        made.sort(&OrderAsked { by, descending })
                    }
                    RecipeArguments::Select { columns, .. } => {
                        made.with_columns(|t| t.select(&strs(&columns), &Settings::default()))
                    }
                });
                let (next, notes) = of.map_err(|why| Refusal::Entry(at, Box::new(why)))?;
                messages.extend(notes.diagnostics(&R8Syntax));
                made = next;
            }
            Ok((made, messages, None))
        })
    }

    /// `expression -> document`: the text of a condition in r8.
    pub fn condition_text(&self, asked: &str) -> String {
        told(|| match condition_asked(asked) {
            Ok(condition) => condition_text_json(&condition),
            Err(refused) => refusal_json(&refused, None, None),
        })
    }

    /// `(columns, number, give) -> document`: the table with columns computed from
    /// expressions, or of the cells whose bytes `give` gives.
    pub fn set(&mut self, asked: &str, number: usize, give: GiveBytes) -> String {
        self.keep_of(number, |x| x.set(&set_asked(asked)?, give))
    }

    /// `(columns, give) -> document`: a table of the cells whose bytes `give` gives, which
    /// has no declared type.
    pub fn table_from_arrays(&mut self, asked: &str, give: GiveBytes) -> String {
        self.keep(|_| {
            let asked = set_asked(asked)?;
            // `set()` takes the last of the columns of one name, so a table without a row
            // refuses names that repeat.
            table_without_rows(asked.columns.iter().map(|(name, _)| name.as_str()))?;
            // A table without a column takes the length of the first one that it gets.
            Held::whole(table_without_rows([])?).set(&asked, give)
        })
    }

    /// `(names, number) -> document`: the table of the columns named.
    pub fn select(&mut self, asked: &str, number: usize) -> String {
        let names = names_asked(asked);
        self.keep_of(number, |x| {
            x.with_columns(|t| t.select(&strs(&names), &Settings::default()))
        })
    }

    /// `(names, number) -> document`: the table without the columns named.
    pub fn drop(&mut self, asked: &str, number: usize) -> String {
        let names = names_asked(asked);
        self.keep_of(number, |x| {
            x.with_columns(|t| t.drop(&strs(&names), &Settings::default()))
        })
    }

    /// `(names, number) -> document`: the table with columns under new names.
    pub fn rename(&mut self, asked: &str, number: usize) -> String {
        let NamesAsked { from, to } = new_names_asked(asked);
        self.keep_of(number, |x| {
            x.with_columns(|t| t.rename(&strs(&from), &strs(&to), &Settings::default()))
        })
    }

    /// `(levels, number) -> document`: the table with a column of other levels, or of levels
    /// under new names.
    pub fn relevel(&mut self, asked: &str, number: usize) -> String {
        let asked = relevel_asked(asked);
        self.keep_of(number, |x| x.relevel(&asked))
    }

    /// `(number, rows) -> document`: the table of the rows at the positions `rows`.
    pub fn slice(&mut self, number: usize, rows: Range<usize>) -> String {
        self.keep_of(number, |x| Ok((x.slice(rows), Notes::default())))
    }

    /// `(number, include) -> document`: the hash of the table's type, cells, facts, and rules, which each
    /// host of r8 gives an equal table. A table with a sensitive column is refused, unless
    /// `include` states that the hash reads the column's cells.
    pub fn hash(&self, number: usize, include: bool) -> String {
        let mode = match include {
            true => SensitiveMode::Include,
            false => SensitiveMode::Refuse,
        };
        self.over(number, |x| {
            let hash = x.whole_table()?.content_hash(mode, &Settings::default());
            let refused = |found| Refusal::Core(Box::new(hash_refusal(&found, &R8Syntax)));
            Ok(hash_json(&hash.map_err(refused)?))
        })
    }

    /// `(unpivot, number) -> document`: the table of a row for each stacked column.
    pub fn unpivot(&mut self, asked: &str, number: usize) -> String {
        self.keep_of(number, |x| x.unpivot(&unpivot_asked(asked)))
    }

    /// `(cells, number, give) -> document`: the table with the cells whose bytes `give`
    /// gives in some of its rows.
    pub fn write_cells(&mut self, asked: &str, number: usize, give: GiveBytes) -> String {
        self.keep_of(number, |x| x.write_cells(&cells_asked(asked), give))
    }

    /// `(number, below) -> document`: the table of the rows of `number`, then those of `below`.
    pub fn bind_rows(&mut self, number: usize, below: usize) -> String {
        self.keep(|host| {
            let whole = |number| match host.tables.get(&number) {
                Some(held) => Ok(held.whole_table()?),
                None => Err(Refusal::Text(RELEASED.to_string())),
            };
            let (first, below) = (whole(number)?, whole(below)?);
            let (made, notes) = Table::bind(&[&first, &below], &Settings::default())?;
            Ok((Held::whole(made), notes))
        })
    }

    /// `(file, number) -> document`: writes the table with its type to an `.r8d` file.
    pub fn write(&self, asked: &str, number: usize) -> String {
        let WriteAsked {
            file, overwrite, ..
        } = write_asked(asked);
        self.over(number, |x| {
            (x.whole_table()?).write_file(Path::new(&file), overwrite)?;
            Ok(written_json(&[]))
        })
    }

    /// `(file, number) -> document`: writes the cells of the table to a CSV, TSV, or Parquet
    /// file.
    pub fn write_table(&self, asked: &str, number: usize) -> String {
        let asked = write_asked(asked);
        let options = WriteTableOptions::default()
            .overwrite(asked.overwrite)
            .descriptor(asked.descriptor);
        self.over(number, |x| {
            let notes = write_table(&x.whole_table()?, &asked.file, &options)?;
            Ok(written_json(&notes.diagnostics(&R8Syntax)))
        })
    }

    /// `file -> document`: the table of an `.r8d` file, with its type.
    pub fn read(&mut self, file: &str) -> String {
        self.keep(|_| {
            let (table, notes) = read_file(file, None)?;
            Ok((Held::whole(table), notes))
        })
    }

    /// `(name, number) -> document`: gives a name of the session the table, which statements
    /// then read.
    pub fn bind(&mut self, name: &str, number: usize) -> String {
        let mut made = None;
        let refused = self.over(number, |x| {
            // The parser words the refusal of a name that no statement can bind.
            let statement = [&R8Syntax.name(name), " = 1"].concat();
            if !R8Syntax.is_identifier(name)
                && let Err(e) = rtemis_r8_lang::parse(&statement)
            {
                let failure = self.session.syntax_failure(&e, &statement);
                return Err(Refusal::Core(Box::new(failure.error)));
            }
            made = Some(x.whole_table()?);
            Ok(String::new())
        });
        match made {
            Some(table) => binding_json(&self.session.give(name, Value::Table(table))),
            None => refused,
        }
    }

    /// `(summary, number) -> document`: the table of a row for each group.
    pub fn summarize(&mut self, asked: &str, number: usize) -> String {
        self.keep_of(number, |x| x.summarize(&columns_asked(asked)?))
    }

    /// `(columns, number) -> document`: the first of the rows that are equal by the columns.
    pub fn deduplicate(&mut self, asked: &str, number: usize) -> String {
        self.keep_of(number, |x| x.deduplicate(by_asked(asked).as_deref()))
    }

    /// `(columns, number) -> document`: the rows without a missing cell in the columns.
    pub fn omit_missing(&mut self, asked: &str, number: usize) -> String {
        let columns = columns_given_asked(asked);
        let columns = columns.as_deref().map(strs);
        self.keep_of(number, |x| {
            let of = x.whole_table()?;
            let (made, notes) = of.omit_missing(columns.as_deref(), &Settings::default())?;
            Ok((Held::whole(made), notes))
        })
    }

    /// `(columns, number) -> document`: the table whose columns must have no missing cell.
    pub fn require_nonmissing(&mut self, asked: &str, number: usize) -> String {
        let columns = columns_given_asked(asked);
        let columns = columns.as_deref().map(strs);
        self.keep_of(number, |x| {
            let of = x.whole_table()?;
            let (made, notes) = of.require_nonmissing(columns.as_deref(), &Settings::default())?;
            Ok((Held::whole(made), notes))
        })
    }

    /// `(columns, number) -> document`: the correlation of each pair of the columns.
    pub fn pairwise_cor(&mut self, asked: &str, number: usize) -> String {
        self.keep_of(number, |x| x.pairwise_cor(&pairs_asked(asked)))
    }

    /// `(sample, number) -> document`: the table of a sample of the rows.
    pub fn sample(&mut self, asked: &str, number: usize) -> String {
        self.keep_of(number, |x| x.sample(&sample_asked(asked)))
    }

    /// `(extremes, number) -> document`: the table of the rows with a lowest or a highest cell.
    pub fn rows_at_extremes(&mut self, asked: &str, number: usize) -> String {
        self.keep_of(number, |x| x.rows_at_extremes(&extremes_asked(asked)))
    }

    /// `(columns, number) -> document`: the counts of the cells of columns by bin or level.
    pub fn distributions(&self, asked: &str, number: usize) -> String {
        self.over(number, |x| x.distributions(&distributions_asked(asked)?))
    }

    /// `(names, number, take) -> document`: the cells of the columns, whose bytes `take` gets
    /// before the document that states their places.
    pub fn arrays(&self, asked: &str, number: usize, take: TakeBytes) -> String {
        self.over(number, |x| x.arrays(&names_asked(asked), take))
    }
}

//! The documents of the typed functions over tables, by which the script of a page asks for
//! a table, a condition, or aggregates as values, and reads the answer.

use std::ops::Range;

use rtemis_r8::Error;
use rtemis_r8::diagnostic::Diagnostic;
use rtemis_r8::diagnostic::call::CallExpr;
use rtemis_r8::diagnostic::tables::expression_problems;
use rtemis_r8::ir::{FieldType, Logic};
use rtemis_r8::metadata::ColumnKind;
use rtemis_r8::problem::{R8Syntax, Syntax};
use rtemis_r8::rules::condition_form::{ConditionForm, Question, RangeEnd};
use rtemis_r8::rules::{RowError, read};
use rtemis_r8::semi_structured::untyped;
use rtemis_r8::table::correlation::Coefficient;
use rtemis_r8::table::owned::{
    Bin, Classes, ColumnDistribution, Edge, Group, MissingAmong, NoDistribution,
};
use rtemis_r8::tree::Tree;
use rtemis_r8_io::TextForm;
use serde_json::{Value as Json, json};

use super::{column_members, message, of_kind};
use crate::recipe::RecipeArguments;
use crate::{Table, column_summaries};

/// The levels of a factor whose cells a file holds as texts.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct LevelsAsked {
    /// The column.
    pub column: String,
    /// The levels, in order.
    pub levels: Vec<String>,
    /// Whether the factor is ordered.
    pub is_ordered: bool,
}

/// A file that a page asks for, the columns and the rows to read of it, and its descriptor or
/// the levels of its factors.
#[derive(Debug, Clone, PartialEq)]
pub struct FileAsked {
    /// The path of the file.
    pub file: String,
    /// The path of its descriptor, `None` for the one beside the file.
    pub descriptor: Option<String>,
    /// The columns to read, by name, `None` for every column.
    pub columns: Option<Vec<String>>,
    /// The condition of the rows to read, `None` for every row.
    pub filter: Option<Logic>,
    /// The levels of the columns of texts that are factors.
    pub levels: Vec<LevelsAsked>,
}

/// The columns that a summary gives: each its name and its expression, and the columns that
/// group the rows.
#[derive(Debug, Clone, PartialEq)]
pub struct ColumnsAsked {
    /// The columns, in order.
    pub columns: Vec<(String, Logic)>,
    /// The columns that group the rows.
    pub by: Vec<String>,
}

/// The columns that a table takes: each its name, and its expression or its cells, and the
/// columns that group the rows of the expressions.
#[derive(Debug, Clone, PartialEq)]
pub struct SetAsked {
    /// The columns, in order.
    pub columns: Vec<(String, ColumnAsked)>,
    /// The columns that group the rows.
    pub by: Vec<String>,
    /// The types that the page states for columns of `columns`: the default type of a kind.
    pub types: Vec<(String, &'static FieldType)>,
}

/// What a page gives a column.
#[derive(Debug, Clone, PartialEq)]
pub enum ColumnAsked {
    /// The expression that computes it.
    Expression(Logic),
    /// Its cells.
    Array(ArrayAsked),
}

/// The cells of a column in the bytes that come from a page beside the text, as
/// [`ArrayPlace`] states those that go to it, and the facts that the page states.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ArrayAsked {
    /// The kind of its cells.
    pub kind: ColumnKind,
    /// The number of its cells.
    pub rows: usize,
    /// The values: numbers, the codes of a factor, or the bytes of texts.
    pub values: Range<usize>,
    /// The offsets of texts.
    pub offsets: Range<usize>,
    /// The bitmap of the cells that hold a value, `None` where no cell is missing.
    pub valid: Option<Range<usize>>,
    /// The levels of a factor.
    pub levels: Vec<String>,
    /// The zone of a date-time, `None` for an unset one.
    pub zone: Option<String>,
    /// The unit, `None` where the page states none.
    pub unit: Option<String>,
    /// The description, `None` where the page states none.
    pub description: Option<String>,
    /// Whether the page states that the column is sensitive.
    pub sensitive: bool,
}

/// The columns by which a table is sorted.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct OrderAsked {
    /// The columns, the first foremost.
    pub by: Vec<String>,
    /// Those of them in descending order.
    pub descending: Vec<String>,
}

/// The pairs of columns that a page correlates.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PairsAsked {
    /// The columns of numbers.
    pub columns: Vec<String>,
    /// The coefficient, or the refusal of its name.
    pub coefficient: Result<Coefficient, String>,
    /// Whether each pair leaves out the rows where one of its columns is missing.
    pub skip_missing: bool,
}

/// The sample of rows that a page asks for.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SampleAsked {
    /// The most rows of the sample.
    pub n: usize,
    /// The number that decides which rows it has.
    pub seed: u64,
    /// The columns whose equal cells make a group.
    pub by: Vec<String>,
    /// The rows of each group that come before the others.
    pub min_per_group: usize,
}

/// The columns whose lowest and highest cells a page asks for, and those that group the rows.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ExtremesAsked {
    /// The columns that have an order.
    pub columns: Vec<String>,
    /// The columns whose equal cells make a group.
    pub by: Vec<String>,
}

/// The columns whose cells a page counts by bin or level.
#[derive(Debug, Clone, PartialEq)]
pub struct DistributionsAsked {
    /// The columns.
    pub columns: Vec<String>,
    /// The condition of the rows that are counted a second time, `None` for no such rows.
    pub among: Option<Logic>,
    /// The most levels that have a count of their own.
    pub max_levels: usize,
}

/// The cells of a column in the bytes that go to a page beside the document. Each range
/// counts the bytes from the first one.
#[derive(Debug, Clone, PartialEq)]
pub struct ArrayPlace<'a> {
    /// The column's name.
    pub name: &'a str,
    /// The kind of its cells.
    pub kind: ColumnKind,
    /// The values: numbers, the codes of a factor, or the bytes of texts.
    pub values: Range<usize>,
    /// The offsets of texts.
    pub offsets: Option<Range<usize>>,
    /// The bitmap of the cells that hold a value, `None` where no cell is missing.
    pub valid: Option<Range<usize>>,
    /// The levels of a factor.
    pub levels: Option<&'a [Box<str>]>,
    /// The zone of a date-time, `None` for an unset one and for another kind.
    pub zone: Option<&'a str>,
    /// The unit.
    pub unit: Option<String>,
    /// The description.
    pub description: Option<String>,
}

/// The members of `asked`, which the script of the page writes; `null` for another text.
fn members(asked: &str) -> Json {
    serde_json::from_str(asked).unwrap_or_default()
}

fn texts(of: &Json) -> Vec<String> {
    let texts = of.as_array().into_iter().flatten();
    texts
        .filter_map(|t| Some(t.as_str()?.to_string()))
        .collect()
}

/// The expression `of`, which computes the column `name`, or chooses rows without one.
fn expression(of: &Json, name: Option<&str>) -> Result<Logic, Box<Diagnostic>> {
    let tree = untyped(of).unwrap_or(Tree::Null);
    read(&tree, "").map_err(|errors| {
        Box::new(expression_problems(
            &[(name.map(str::to_string), errors)],
            &R8Syntax,
        ))
    })
}

/// `{"file", "columns", "filter", "descriptor", "levels": {column: {"levels", "is_ordered"}}} ->
/// file`, or the refusal of a filter that is no expression.
pub fn file_asked(asked: &str) -> Result<FileAsked, Box<Diagnostic>> {
    let of = members(asked);
    let text = |name: &str| of[name].as_str().map(str::to_string);
    let levels = of["levels"].as_object().into_iter().flatten();
    let levels = levels.map(|(column, of)| LevelsAsked {
        column: column.clone(),
        levels: texts(&of["levels"]),
        is_ordered: of["is_ordered"] == true,
    });
    let filter = Some(&of["filter"]).filter(|f| !f.is_null());
    Ok(FileAsked {
        filter: filter.map(|f| expression(f, None)).transpose()?,
        levels: levels.collect(),
        file: text("file").unwrap_or_default(),
        descriptor: text("descriptor"),
        columns: of["columns"].is_array().then(|| texts(&of["columns"])),
    })
}

/// `expression -> condition`, or the refusal of what is no expression.
pub fn condition_asked(asked: &str) -> Result<Logic, Box<Diagnostic>> {
    expression(&members(asked), None)
}

/// `{"by": [name, ...], "descending": [name, ...]} -> order`.
pub fn order_asked(asked: &str) -> OrderAsked {
    let of = members(asked);
    OrderAsked {
        by: texts(&of["by"]),
        descending: texts(&of["descending"]),
    }
}

/// `{"by": [name, ...]} -> columns`: the columns whose cells are compared, `None` for every
/// column.
pub fn by_asked(asked: &str) -> Option<Vec<String>> {
    let by = &members(asked)["by"];
    by.is_array().then(|| texts(by))
}

/// `{"columns": [name, ...]} -> columns`: the columns that a call takes, `None` for every one.
pub fn columns_given_asked(asked: &str) -> Option<Vec<String>> {
    let columns = &members(asked)["columns"];
    columns.is_array().then(|| texts(columns))
}

/// `{"columns": [name, ...], "coefficient": name, "skip_missing": flag} -> pairs`, by
/// Pearson and with every row where the call states no other.
pub fn pairs_asked(asked: &str) -> PairsAsked {
    let of = members(asked);
    let coefficient = of["coefficient"].as_str().map(Coefficient::parse);
    PairsAsked {
        columns: texts(&of["columns"]),
        coefficient: coefficient.unwrap_or(Ok(Coefficient::default())),
        skip_missing: of["skip_missing"].as_bool().unwrap_or(false),
    }
}

/// `{"n", "seed", "by": [name, ...], "min_per_group"} -> sample`, whose numbers the script of the
/// page has checked.
pub fn sample_asked(asked: &str) -> SampleAsked {
    let of = members(asked);
    let number = |name: &str| of[name].as_u64().unwrap_or_default();
    let count = |name: &str| usize::try_from(number(name)).unwrap_or(usize::MAX);
    SampleAsked {
        n: count("n"),
        seed: number("seed"),
        by: texts(&of["by"]),
        min_per_group: count("min_per_group"),
    }
}

/// `{"columns": [name, ...], "by": [name, ...]} -> extremes`.
pub fn extremes_asked(asked: &str) -> ExtremesAsked {
    let of = members(asked);
    ExtremesAsked {
        columns: texts(&of["columns"]),
        by: texts(&of["by"]),
    }
}

/// `{"columns": [name, ...], "subgroup": condition, "max_levels"} -> columns`, or the refusal of
/// what is no expression.
pub fn distributions_asked(asked: &str) -> Result<DistributionsAsked, Box<Diagnostic>> {
    let of = members(asked);
    let among = Some(&of["subgroup"]).filter(|among| !among.is_null());
    Ok(DistributionsAsked {
        columns: texts(&of["columns"]),
        among: among.map(|among| expression(among, None)).transpose()?,
        max_levels: of["max_levels"].as_u64().map_or(1, |n| n as usize),
    })
}

/// `{"columns": [[name, expression], ...], "by": [name, ...]} -> columns`, or the refusal of
/// what is no expression.
pub fn columns_asked(asked: &str) -> Result<ColumnsAsked, Box<Diagnostic>> {
    let of = members(asked);
    let column = |a: &Json| -> Result<(String, Logic), Box<Diagnostic>> {
        let name = a[0].as_str().unwrap_or_default();
        Ok((name.to_string(), expression(&a[1], Some(name))?))
    };
    let columns = of["columns"].as_array().into_iter().flatten();
    Ok(ColumnsAsked {
        columns: columns.map(column).collect::<Result<_, _>>()?,
        by: texts(&of["by"]),
    })
}

/// `{"columns": [column, ...], "by": [name, ...], "types": {name: kind}} -> columns`, each column
/// `[name, expression]`, or an object as [`arrays_json()`] writes it with its number of
/// `rows`; or the refusal of what is no expression.
pub fn set_asked(asked: &str) -> Result<SetAsked, Box<Diagnostic>> {
    let of = members(asked);
    let column = |a: &Json| -> Result<(String, ColumnAsked), Box<Diagnostic>> {
        let is_array = a.is_object();
        let name = if is_array { &a["name"] } else { &a[0] };
        let name = name.as_str().unwrap_or_default();
        let given = match is_array {
            true => ColumnAsked::Array(array_asked(a)),
            false => ColumnAsked::Expression(expression(&a[1], Some(name))?),
        };
        Ok((name.to_string(), given))
    };
    let columns = of["columns"].as_array().into_iter().flatten();
    let types = of["types"].as_object().into_iter().flatten();
    Ok(SetAsked {
        columns: columns.map(column).collect::<Result<_, _>>()?,
        by: texts(&of["by"]),
        types: types
            .filter_map(|(name, k)| Some((name.clone(), kind(k, false).default_of()?)))
            .collect(),
    })
}

/// The new names of columns, `from[i]` as `to[i]`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct NamesAsked {
    /// The names that the columns have.
    pub from: Vec<String>,
    /// Their new names.
    pub to: Vec<String>,
}

/// `{"from": [name, ...], "to": [name, ...]} -> names`.
pub fn new_names_asked(asked: &str) -> NamesAsked {
    let of = members(asked);
    NamesAsked {
        from: texts(&of["from"]),
        to: texts(&of["to"]),
    }
}

/// The levels that a page sets or renames.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct RelevelAsked {
    /// The column.
    pub column: String,
    /// What the call does.
    pub change: LevelsChange,
}

/// What a call of a page does to the levels of a column.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum LevelsChange {
    /// The levels that the column has after the call.
    Set(Vec<String>),
    /// New names of levels.
    Rename(NamesAsked),
}

/// `{"column": name, "levels": [text, ...]}`, or `from` and `to` in place of `levels`, `->
/// levels`.
pub fn relevel_asked(asked: &str) -> RelevelAsked {
    let of = members(asked);
    let change = match of.get("levels") {
        Some(levels) => LevelsChange::Set(texts(levels)),
        None => LevelsChange::Rename(new_names_asked(asked)),
    };
    RelevelAsked {
        column: of["column"].as_str().unwrap_or_default().to_string(),
        change,
    }
}

/// The cells that a page writes into rows of a table.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct CellsAsked {
    /// The rows, positions from 0.
    pub rows: Vec<u32>,
    /// The columns, each its name and its cells: one, or one for each row.
    pub columns: Vec<(String, ArrayAsked)>,
}

/// `{"rows": [row, ...], "columns": [array, ...]} -> cells`.
pub fn cells_asked(asked: &str) -> CellsAsked {
    let of = members(asked);
    let rows = of["rows"].as_array().into_iter().flatten();
    let columns = of["columns"].as_array().into_iter().flatten();
    let column = |a: &Json| {
        (
            a["name"].as_str().unwrap_or_default().into(),
            array_asked(a),
        )
    };
    CellsAsked {
        // No table has a row at the largest number, which stands for one beyond it.
        rows: (rows.map(|r| r.as_u64().and_then(|r| r.try_into().ok())))
            .map(|r| r.unwrap_or(u32::MAX))
            .collect(),
        columns: columns.map(column).collect(),
    }
}

/// A file that takes a table.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct WriteAsked {
    /// The path of the file.
    pub file: String,
    /// Whether the write replaces a file.
    pub overwrite: bool,
    /// Whether the write of a table file writes its descriptor.
    pub descriptor: bool,
}

/// `{"file", "overwrite", "descriptor"} -> file`.
pub fn write_asked(asked: &str) -> WriteAsked {
    let of = members(asked);
    WriteAsked {
        file: of["file"].as_str().unwrap_or_default().to_string(),
        overwrite: of["overwrite"] == true,
        descriptor: of["descriptor"] == true,
    }
}

/// The kind that `of` names, which the script of the page has checked; `ordered` is that of a
/// factor.
fn kind(of: &Json, ordered: bool) -> ColumnKind {
    match of.as_str().unwrap_or_default() {
        "logical" => ColumnKind::Logical,
        "integer" => ColumnKind::Integer,
        "double" => ColumnKind::Double,
        "character" => ColumnKind::Character,
        "date" => ColumnKind::Date,
        "datetime" => ColumnKind::DateTime,
        "civil_datetime" => ColumnKind::CivilDatetime,
        "factor" => ColumnKind::Factor { ordered },
        // The script of the page checked the kind.
        _ => unreachable!(),
    }
}

/// The columns that an unpivot stacks, and the names of what it makes.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct UnpivotAsked {
    /// The stacked columns.
    pub columns: Vec<String>,
    /// The name of the column of their names.
    pub names_to: String,
    /// The name of the column of their cells, `None` for the core's own.
    pub values_to: Option<String>,
    /// The levels of the column of names, `None` for the names of the columns.
    pub labels: Option<Vec<String>>,
    /// Whether the rows with a missing value are dropped.
    pub drop_missing: bool,
}

/// `{"columns", "names_to", "values_to", "labels", "drop_missing"} -> unpivot`.
pub fn unpivot_asked(asked: &str) -> UnpivotAsked {
    let of = members(asked);
    let text = |name: &str| of[name].as_str().map(str::to_string);
    UnpivotAsked {
        columns: texts(&of["columns"]),
        names_to: text("names_to").unwrap_or_default(),
        values_to: text("values_to"),
        labels: of["labels"].is_array().then(|| texts(&of["labels"])),
        drop_missing: of["drop_missing"] == true,
    }
}

/// The array `of`, whose kind the script of the page has checked.
fn array_asked(of: &Json) -> ArrayAsked {
    let number = |x: &Json| x.as_u64().map_or(0, |n| n as usize);
    let range = |x: &Json| number(&x[0])..number(&x[1]);
    let text = |name: &str| of[name].as_str().map(str::to_string);
    let is = |name: &str| of[name] == true;
    ArrayAsked {
        kind: kind(&of["kind"], is("is_ordered")),
        rows: number(&of["rows"]),
        values: range(&of["values"]),
        offsets: range(&of["offsets"]),
        valid: of["valid"].is_array().then(|| range(&of["valid"])),
        levels: texts(&of["levels"]),
        zone: text("zone"),
        unit: text("unit"),
        description: text("description"),
        sensitive: is("sensitive"),
    }
}

/// `[name, ...] -> names`.
pub fn names_asked(asked: &str) -> Vec<String> {
    texts(&members(asked))
}

/// The rows by which a call over a table is refused.
#[derive(Debug, Clone, PartialEq)]
pub enum RowsRefused {
    /// An expression has no value in them.
    WithoutValue(RowError),
    /// The condition of a filter is missing in them: the first, from 0, and their count.
    Undecided { first: u64, count: u64 },
}

impl RowsRefused {
    /// The rows of `error`, `None` where it is of no row.
    pub fn of(error: &Error) -> Option<RowsRefused> {
        let undecided = error.rows_undecided().map(|m| RowsRefused::Undecided {
            first: m.first,
            count: m.count,
        });
        undecided.or_else(|| {
            Some(RowsRefused::WithoutValue(
                error.rows_without_value()?.clone(),
            ))
        })
    }
}

/// `(refusal, rows) -> document`: an error that belongs to no text, and its rows, where it
/// has any: `rows_without_value`, in which an expression has none, with the reason of the
/// first, or `rows_undecided`, in which the condition of a filter is missing, each with the
/// number of the first, from 1, and their count. With `entry`, the refusal is that of the
/// entry of a recipe at this position, from 0.
pub fn refusal_json(
    refusal: &Diagnostic,
    rows: Option<&RowsRefused>,
    entry: Option<usize>,
) -> String {
    let mut of = message("error", refusal);
    match rows {
        Some(RowsRefused::WithoutValue(rows)) => {
            let (reason, first) = (rows.cause.text(), rows.row + 1);
            of["rows_without_value"] =
                json!({"reason": reason, "first_row_number": first, "n_rows": rows.count});
        }
        Some(RowsRefused::Undecided { first, count }) => {
            of["rows_undecided"] = json!({"first_row_number": first + 1, "n_rows": count});
        }
        None => {}
    }
    if let Some(entry) = entry {
        of["entry"] = json!(entry);
    }
    of.to_string()
}

/// `[{"op": name, "r8": text}, ...] -> entries`: the recipe of a view, each entry its operation
/// and the text of its arguments.
fn entries_asked(recipe: &Json) -> Vec<(String, String)> {
    let text = |of: &Json| of.as_str().unwrap_or_default().to_string();
    let entries = recipe.as_array().into_iter().flatten();
    entries.map(|e| (text(&e["op"]), text(&e["r8"]))).collect()
}

/// `[{"op": name, "r8": text}, ...] -> entries`.
pub fn recipe_asked(asked: &str) -> Vec<(String, String)> {
    entries_asked(&members(asked))
}

/// `{"recipe": [entry, ...], "from": [name, ...], "to": [name, ...]} -> (entries, names)`.
pub fn recipe_names_asked(asked: &str) -> (Vec<(String, String)>, NamesAsked) {
    (
        entries_asked(&members(asked)["recipe"]),
        new_names_asked(asked),
    )
}

/// `entries -> document`: a recipe as [`recipe_asked()`] reads it.
pub fn recipe_json(entries: &[(String, String)]) -> String {
    let entry = |(op, r8): &(String, String)| json!({"op": op, "r8": r8});
    let entries: Json = entries.iter().map(entry).collect();
    of_kind("recipe", json!({"recipe": entries}))
}

/// `entries -> document`: for each entry of a recipe the columns that it reads and the form of
/// its condition, its order, or its selection, or its refusal.
pub fn recipe_calls_json(entries: &[Result<RecipeArguments, Box<Diagnostic>>]) -> String {
    let entry = |of: &Result<RecipeArguments, Box<Diagnostic>>| match of {
        Err(refusal) => message("error", refusal),
        Ok(of) => {
            let condition = match of {
                RecipeArguments::Filter(l) => ConditionForm::of(l).map(|f| form_json(&f)),
                _ => None,
            };
            let order = match of {
                RecipeArguments::Sort { by, descending } => {
                    json!({"by": by, "descending": descending})
                }
                _ => Json::Null,
            };
            let selection = match of {
                RecipeArguments::Select { form: Some(f), .. } => {
                    json!({"columns": f.columns, "exclude": f.exclude})
                }
                _ => Json::Null,
            };
            json!({
                "kind": "recipe_call",
                "reads": of.reads(),
                "reads_by_type": of.reads_by_type(),
                "condition": condition,
                "order": order,
                "selection": selection,
            })
        }
    };
    let entries: Json = entries.iter().map(entry).collect();
    of_kind("recipe_calls", json!({"entries": entries}))
}

/// `form -> json`: the form of a condition, whose constants are expressions, an integer as
/// `{"$integer": 40}`.
fn form_json(form: &ConditionForm) -> Json {
    let constant = |l: &Logic| serde_json::to_value(l).unwrap_or_default();
    let end = |end: &RangeEnd| match end.is_exclusive {
        true => json!({"value": constant(end.value), "exclusive": true}),
        false => json!({"value": constant(end.value)}),
    };
    let mut of = match &form.question {
        Question::Range { least, greatest } => {
            let mut of = json!({"kind": "range"});
            for (name, given) in [("least", least), ("greatest", greatest)] {
                if let Some(given) = given {
                    of[name] = end(given);
                }
            }
            of
        }
        Question::Equals(value) => json!({"kind": "equals", "value": constant(value)}),
        Question::In {
            values,
            is_negated,
            or_missing,
        } => json!({
            "kind": "in",
            "values": values.iter().map(constant).collect::<Json>(),
            "is_negated": is_negated,
            "or_missing": or_missing,
        }),
        Question::Present => json!({"kind": "present"}),
        Question::Contains {
            string,
            ignores_case,
        } => json!({"kind": "contains", "string": string, "ignores_case": ignores_case}),
        Question::Matches { text, pattern } => {
            let mut of = json!({"kind": "matches", "pattern": pattern});
            if let Some(text) = text {
                of["text"] = constant(text);
            }
            of
        }
        _ => return Json::Null,
    };
    of["column"] = json!(form.column);
    of
}

/// `condition -> document`: its text in r8.
pub fn condition_text_json(condition: &Logic) -> String {
    let text = R8Syntax.call_line(&CallExpr::Expression(condition.clone()));
    of_kind("condition_text", json!({"text": text}))
}

/// `(number, rows, columns, messages) -> document`: the table that the host keeps under
/// `number`, and what the call that made it states beside it.
/// With `form`, the table is that of a CSV or TSV file of this form, which `text_form` states.
pub fn table_json(
    number: usize,
    rows: usize,
    columns: usize,
    messages: &[Diagnostic],
    form: Option<TextForm>,
) -> String {
    let messages: Json = messages.iter().map(|m| message("message", m)).collect();
    let mut members = json!({
        "table": number,
        "n_rows": rows,
        "n_columns": columns,
        "messages": messages,
    });
    if let Some(form) = form {
        let delimiter = char::from(form.delimiter);
        members["text_form"] = json!({"delimiter": delimiter, "header": form.header});
    }
    of_kind("table_made", members)
}

/// `messages -> document`: the end of a write of a file, and what it states.
pub fn written_json(messages: &[Diagnostic]) -> String {
    let messages: Json = messages.iter().map(|m| message("message", m)).collect();
    of_kind("written", json!({"messages": messages}))
}

/// `columns -> document`: the columns of a file that no read takes, each its name and why.
pub fn unread_columns_json(columns: &[(&str, &str)]) -> String {
    let column = |(name, reason): &(&str, &str)| json!({"name": name, "reason": reason});
    let columns: Json = columns.iter().map(column).collect();
    of_kind("unread_columns", json!({"columns": columns}))
}

/// `hash -> document`: the hash of the content of a table.
pub fn hash_json(hash: &str) -> String {
    of_kind("hash", json!({"hash": hash}))
}

/// `line -> document`: the line of a name that takes a value.
pub fn binding_json(line: &Diagnostic) -> String {
    message("binding", line).to_string()
}

/// `(table, from, count) -> document`: at most `count` columns of the table from the position
/// `from`, without a cell of them, each with whether it is sensitive.
pub fn table_columns_json(table: &Table, from: usize, count: usize) -> String {
    let sensitive = table.sensitive_columns();
    let column = |c: &crate::ColumnSummary| {
        let mut of = column_members(c);
        of["sensitive"] = json!(sensitive.iter().any(|(name, _)| *name == c.name));
        of
    };
    let columns: Json = column_summaries(table, from, count)
        .iter()
        .map(column)
        .collect();
    let count = table.columns().len();
    of_kind("columns", json!({"n_columns": count, "columns": columns}))
}

/// `(rows, among, columns, max levels) -> document`: the counts of the cells of each column by
/// bin or level, over every row and over the `among` rows that the page chose. A column without
/// counts states why as `no_distribution`, and a sensitive one the missing cells of every row alone.
pub fn distributions_json(
    rows: usize,
    among: Option<usize>,
    columns: &[ColumnDistribution],
    max_levels: usize,
) -> String {
    let edge = |e: &Edge| json!({"text": e.text, "value": e.value});
    let bin = |b: &Bin| json!({"lower": edge(&b.lower), "upper": edge(&b.upper), "label": b.label});
    let group = |g: &Group| {
        json!({
            "n_rows": g.rows,
            "missing": g.missing,
            "nan": g.nan,
            "negative_infinite": g.negative_infinite,
            "positive_infinite": g.positive_infinite,
            "counts": g.counts,
        })
    };
    let column = |c: &ColumnDistribution| {
        let mut of = json!({
            "name": c.name,
            "missing": c.missing,
            "missing_in_subgroup": match c.missing_among {
                Some(MissingAmong::Count(n)) => Some(n),
                Some(MissingAmong::Withheld) | None => None,
            },
        });
        match &c.counts {
            Ok(counts) => {
                let counts = counts.with_most_levels(max_levels);
                match &counts.classes {
                    Classes::Bins(bins) => of["bins"] = bins.iter().map(bin).collect(),
                    Classes::Levels(levels) => {
                        of["levels"] = json!(levels);
                        of["n_other_levels"] = json!(counts.merged);
                    }
                }
                of["all_rows"] = group(&counts.every_row);
                of["subgroup"] = json!(counts.among.as_ref().map(group));
            }
            Err(why) => {
                of["no_distribution"] = json!(match why {
                    NoDistribution::Sensitive => "sensitive",
                    NoDistribution::Type => "unsupported_type",
                    _ => "invalid_cell",
                });
            }
        }
        of
    };
    let columns: Json = columns.iter().map(column).collect();
    let members = json!({"n_rows": rows, "n_subgroup_rows": among, "columns": columns});
    of_kind("distributions", members)
}

/// `(rows, columns) -> document`: where the cells of each column stand in the bytes beside
/// the document.
pub fn arrays_json(rows: usize, columns: &[ArrayPlace]) -> String {
    let range = |r: &Range<usize>| json!([r.start, r.end]);
    let column = |c: &ArrayPlace| {
        let mut of = json!({
            "name": c.name,
            "kind": match c.kind {
                // The base type is named after R's class.
                ColumnKind::DateTime => "datetime",
                kind => kind.base_type(),
            },
            "values": range(&c.values),
            "valid": c.valid.as_ref().map(range),
            "unit": c.unit,
            "description": c.description,
        });
        if let Some(offsets) = &c.offsets {
            of["offsets"] = range(offsets);
        }
        if let ColumnKind::Factor { ordered } = c.kind {
            of["levels"] = json!(c.levels);
            of["is_ordered"] = json!(ordered);
        }
        if c.kind == ColumnKind::DateTime {
            of["zone"] = json!(c.zone);
        }
        of
    };
    let columns: Json = columns.iter().map(column).collect();
    of_kind("arrays", json!({"n_rows": rows, "columns": columns}))
}

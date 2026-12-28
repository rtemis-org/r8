//! The levels of the factors of a Parquet file whose writer stores factors as texts, as a
//! database does: a page gives them, and a descriptor beside the file states them, by
//! which `read_table()` reads the factors. A call that opens the file takes them without one.
//! A column that the file marks as a factor itself takes them too, in place of its own.

use std::collections::HashMap;
use std::path::Path;

use rtemis_r8::metadata::TableMetadata;
use rtemis_r8::problem::{R8Syntax, Syntax};
use rtemis_r8::r8d::describe;
use rtemis_r8::table::owned::{FactorColumn, OwnedColumn, OwnedView, Settings, Table};
use rtemis_r8_io::descriptor::path_beside;
use rtemis_r8_io::{ReadTableOptions, read_table};
use rtemis_r8_shell::message_text;

/// The answer to fields that hold their own separator.
const INVISIBLE: &str = "A column's name or a level holds an invisible character (U+0000), which \
                         r8 cannot store in a text.\n  \
                         Suggestion: remove it from the names and the levels that were given";

/// The levels of a factor, in order.
pub(crate) struct Levels<'a> {
    pub column: &'a str,
    pub is_ordered: bool,
    pub levels: Vec<&'a str>,
}

/// `fields -> levels`: the fields of each column, which U+0000 ends, a character that no
/// text of r8 holds: its name, `1` for an ordered factor and `0` for another, the number of
/// its levels, and the levels.
fn read_fields(fields: &str) -> Option<Vec<Levels<'_>>> {
    let mut fields = fields.split_terminator('\0');
    let mut all = Vec::new();
    while let Some(column) = fields.next() {
        let is_ordered = fields.next()? == "1";
        let count: usize = fields.next()?.parse().ok()?;
        let levels: Vec<&str> = fields.by_ref().take(count).collect();
        if levels.len() != count {
            return None;
        }
        all.push(Levels {
            column,
            is_ordered,
            levels,
        });
    }
    Some(all)
}

/// `(path, name, fields) -> ()`: writes the descriptor of the Parquet file at `path`, which
/// messages name `name`, into the file of its path and `.r8h`: its table with the columns
/// of `fields` as factors of these levels. A column that lacks, one that holds no text, and
/// a cell that is none of the levels are refused, and no file is written.
pub(crate) fn write_levels(path: &str, name: &str, fields: &str) -> Result<(), String> {
    let given = read_fields(fields).ok_or(INVISIBLE)?;
    let options = ReadTableOptions::default().descriptor(false);
    let (table, _) = read_table(path, None, &options, &Settings::default())
        .map_err(|e| message_text(&e.diagnostic(&R8Syntax)).replace(path, name))?;
    let table = with_levels(&table, name, &given)?;
    let (view, ty) = (OwnedView::new(&table), table.table_type());
    let described = describe(view, table.type_name(), ty, Settings::default().threads)
        .map_err(|e| e.to_string())?;
    std::fs::write(Path::new(&path_beside(path)), described.bytes).map_err(|e| e.to_string())
}

/// `(table, name, levels) -> table`: the table of the file `name` with the columns of
/// `given`, texts or factors, as factors of their levels, by the text of each cell. A
/// column that lacks, one that holds no text, and a
/// cell that is none of the levels are refused.
pub(crate) fn with_levels(table: &Table, name: &str, given: &[Levels]) -> Result<Table, String> {
    let mut texts = (given.iter()).flat_map(|of| of.levels.iter().chain([&of.column]));
    if texts.any(|text| text.contains('\0')) {
        return Err(INVISIBLE.to_string());
    }
    let file = R8Syntax.name(name);
    let mut columns = table.columns().to_vec();
    for of in given {
        let column = R8Syntax.name(of.column);
        let Some(i) = table.names().iter().position(|n| n == of.column) else {
            return Err(format!(
                "{file} has no column {column}, for which levels were given."
            ));
        };
        let made = match &columns[i] {
            OwnedColumn::Character(texts) => factor(texts.iter(), of, &file)?,
            OwnedColumn::Factor(f) => {
                let level = |code: &i32| f.levels().get((*code as usize).wrapping_sub(1));
                let texts = f.codes().iter().map(|code| level(code).map(|l| &**l));
                factor(texts, of, &file)?
            }
            other => {
                let held = other.kind().base_type();
                return Err(format!(
                    "The column {column} of {file} must hold text to have levels, not {held}."
                ));
            }
        };
        columns[i] = OwnedColumn::Factor(made);
    }
    let mut meta = TableMetadata::builder(columns.len());
    for (i, c) in columns.iter().enumerate() {
        let facts = table.metadata().facts(i).cloned().unwrap_or_default();
        meta.push(c.stored_type(), facts);
    }
    let names = table.names().clone();
    Table::new(table.rows(), names, columns, meta.finish().into())
        .map_err(|e| message_text(&e.diagnostic(&R8Syntax)))
}

/// The factor of the cells `texts` by the levels `of`, or the message of a cell that is none
/// of them.
fn factor<'a>(
    texts: impl Iterator<Item = Option<&'a str>>,
    of: &Levels,
    file: &str,
) -> Result<FactorColumn, String> {
    let column = R8Syntax.name(of.column);
    let mut code = HashMap::with_capacity(of.levels.len());
    for (k, level) in of.levels.iter().enumerate() {
        if code.insert(*level, k as i32 + 1).is_some() {
            let level = R8Syntax.string(level);
            return Err(format!(
                "The levels of {column} must differ from one another, and {level} was given twice."
            ));
        }
    }
    let codes: Result<Vec<i32>, &str> = texts
        .map(|text| text.map_or(Ok(i32::MIN), |t| code.get(t).copied().ok_or(t)))
        .collect();
    let codes = codes.map_err(|text| {
        let text = R8Syntax.string(text);
        format!(
            "The column {column} of {file} holds {text}, which is none of the levels that were given.\n  \
             Suggestion: add {text} to the levels of {column}"
        )
    })?;
    let levels: Vec<Box<str>> = of.levels.iter().map(|l| (*l).into()).collect();
    FactorColumn::new(codes.into(), levels.into(), of.is_ordered)
}

//! The columns whose cells the script of a page gives as the bytes of typed arrays.

use std::ops::Range;

use rtemis_r8::metadata::ColumnKind;
use rtemis_r8::table::facts::{Fact, MARKED, Statement};
use rtemis_r8::table::owned::{Error, GivenBuffers, GivenValues, OwnedColumn};
use rtemis_r8_shell::document::typed::ArrayAsked;
use rtemis_r8_shell::{Table, column_summaries};

use crate::typed::Number;

/// Fills a buffer with the bytes of the arrays of a call, from a place among them.
pub type GiveBytes<'a> = &'a mut dyn FnMut(usize, &mut [u8]);

/// The numbers whose bytes stand at `at`.
fn numbers<T: Number>(at: &Range<usize>, give: GiveBytes) -> Vec<T> {
    let mut made = vec![T::default(); at.len() / size_of::<T>()];
    // SAFETY: the pointer and the length are those of `made`, which nothing else reads while
    // `bytes` lives, and any bytes are a `Number`.
    let bytes = unsafe {
        std::slice::from_raw_parts_mut(made.as_mut_ptr().cast::<u8>(), size_of_val(&made[..]))
    };
    give(at.start, bytes);
    made
}

/// `(name, array, give) -> column`: the column of the cells of `array`, or the core's refusal
/// of them, which names the column `name`.
pub fn column_of(name: &str, array: &ArrayAsked, give: GiveBytes) -> Result<OwnedColumn, Error> {
    let valid = array.valid.as_ref().map(|at| numbers::<u8>(at, give));
    let made = |values: GivenValues| {
        let chunk = GivenBuffers {
            rows: array.rows,
            values,
            validity: valid.as_deref(),
            offset: 0,
        };
        OwnedColumn::from_arrow_buffers(name, &[chunk])
    };
    let at = &array.values;
    match array.kind {
        ColumnKind::Logical => made(GivenValues::LogicalBytes(&numbers(at, give))),
        ColumnKind::Integer => made(GivenValues::Integer(&numbers(at, give))),
        ColumnKind::Double => made(GivenValues::Double(&numbers(at, give))),
        ColumnKind::Date => made(GivenValues::Date(&numbers(at, give))),
        ColumnKind::CivilDatetime => made(GivenValues::CivilDatetime(&numbers(at, give))),
        ColumnKind::DateTime => made(GivenValues::DateTime {
            cells: &numbers(at, give),
            zone: array.zone.as_deref(),
        }),
        ColumnKind::Character => made(GivenValues::Character {
            offsets: &numbers(&array.offsets, give),
            bytes: &numbers(at, give),
        }),
        ColumnKind::Factor { ordered } => made(GivenValues::Factor {
            codes: &numbers(at, give),
            levels: &array.levels.iter().map(String::as_str).collect::<Vec<_>>(),
            ordered,
        }),
    }
}

/// `(table, name, array) -> statements`: the facts that `array` states of the column `name`,
/// without those that the type of `table` declares of it with the same text. A column without
/// the mark in place of a sensitive one keeps the mark, which the core gives it.
pub fn statements(table: &Table, name: &str, array: &ArrayAsked) -> Vec<Statement> {
    let declared = table.table_type().def().columns.iter();
    let is_declared = declared.into_iter().any(|c| c.name.as_str() == name);
    let at = table.names().find(name).first().filter(|_| is_declared);
    let held = at.and_then(|i| column_summaries(table, i, 1).pop());
    let is_held = |fact: Fact, text: &str| match (&held, fact) {
        (None, _) => false,
        (Some(h), Fact::Unit) => h.unit.as_deref() == Some(text),
        (Some(h), Fact::Description) => h.description.as_deref() == Some(text),
        (Some(_), _) => table.sensitive_columns().iter().any(|(s, _)| s == name),
    };
    let mark = array.sensitive.then_some(MARKED);
    [
        (Fact::Unit, array.unit.as_deref()),
        (Fact::Description, array.description.as_deref()),
        (Fact::Sensitive, mark),
    ]
    .into_iter()
    .filter_map(|(fact, text)| Some((fact, text.filter(|t| !is_held(fact, t))?)))
    .map(|(fact, text)| Statement {
        column: name.to_string(),
        fact,
        text: Some(text.to_string()),
    })
    .collect()
}

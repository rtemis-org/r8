//! The JSON documents of a page of a table and of lines of text, for the script of a page. The
//! core words and lays out every text, and the script draws it: a span is `[text, role]`, and
//! a cell is the text that a print writes.

use serde_json::{Value as Json, json};

use crate::layout::Decimals;
use crate::table::owned::{Cells, PageColumn, TablePage};
use crate::text::{self, Line, Role, Span};

/// `(output, page) -> document`: a page of the table that the host keeps under the number
/// `output`. A member whose name ends in `_offset` counts from 0, and one in `_number` from 1.
pub fn page(output: usize, page: &TablePage) -> Json {
    let mut of = table(page);
    of["output_id"] = json!(output);
    of
}

fn table(page: &TablePage) -> Json {
    let columns: Json = page.page.iter().map(column).collect();
    json!({
        "kind": "table",
        "header": spans(&page.header.spans),
        "n_rows": page.rows,
        "n_columns": page.columns,
        "row_offset": page.row_range.start,
        "column_offset": page.first_column,
        "first_row_number": page.first_number,
        "missing_word": page.missing_word,
        "columns": columns,
        "rules": lines(&page.rules),
    })
}

/// A column of a page: a sensitive one has no cells, and a missing cell is `null`.
fn column(c: &PageColumn) -> Json {
    let mut of = json!({
        "name": c.name,
        "type": c.ty,
        "role": c.role.name(),
        "unit": c.unit,
        "qualifier": c.qualifier,
        "description": c.description,
        "missing": c.missing,
        "missing_text": c.missing_text,
        "is_number": c.is_number,
    });
    match c.decimals {
        Some(Decimals::Each) => of["decimals"] = json!("each"),
        Some(Decimals::Same(d)) => of["decimals"] = json!(d),
        None => {}
    }
    if let Some(lines) = &c.plot {
        of["plot"] = json!(lines);
    }
    match &c.cells {
        Cells::Withheld => of["sensitive"] = json!(true),
        Cells::Texts { shown, exact } => {
            of["cells"] = json!(shown);
            if !exact.is_empty() {
                of["exact"] = json!(exact);
            }
        }
    }
    of
}

/// The CSS declarations of each styled role on a light and on a dark page, by the names that
/// the spans and the columns of a document state.
pub fn role_styles() -> Json {
    let of = |(role, [light, dark]): (Role, [String; 2])| {
        (
            role.name().to_string(),
            json!({"light": light, "dark": dark}),
        )
    };
    Json::Object(text::role_styles().map(of).collect())
}

/// The lines of a text, each with its indent, as [`spans()`] gives one.
pub fn lines(lines: &[Line]) -> Json {
    let line = |l: &Line| match l.indent() {
        indent if indent.is_empty() => spans(&l.spans),
        indent => {
            let all = [&[Span::new(indent, Role::Plain)], &l.spans[..]].concat();
            spans(&all)
        }
    };
    lines.iter().map(line).collect()
}

/// The parts of a line, `[text, role]` each.
pub fn spans(spans: &[Span]) -> Json {
    let span = |s: &Span| json!([s.text, s.role.name()]);
    spans.iter().map(span).collect()
}

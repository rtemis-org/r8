//! The files that a call reads whole, which a page copies into memory for the call: a
//! browser reads a whole file in less time from a copy, and some columns of it from the disk.

use rtemis_r8_io::format::Format;
use rtemis_r8_lang::{Call, StatementKind, Value, ValueKind, parse};
use rtemis_r8_parser::ParsedExprKind;
use rtemis_r8_shell::document::typed::file_asked;

/// `text -> files`: those that the calls of `read_table()` and `read()` in a text of
/// statements name by a text and read whole, each once. A name that the text computes is
/// left out, as is every file of a text that does not parse, and that of `File()`, which
/// reads its contents part by part for their hash and holds none of them.
pub fn files_of_text(text: &str) -> Vec<String> {
    let mut files = Vec::new();
    let Ok(script) = parse(text) else {
        return files;
    };
    for statement in script.statements() {
        if let StatementKind::Binding { value, .. } | StatementKind::Value(value) = statement.kind()
        {
            of_value(value, &mut files);
        }
    }
    files
}

/// `{"file", "columns"} -> files`: the file of a typed read, where the read takes it whole.
pub fn files_of_open(asked: &str) -> Vec<String> {
    // A read that `r8_open()` refuses reads no file.
    let Ok(asked) = file_asked(asked) else {
        return Vec::new();
    };
    let takes_some = asked.columns.is_some() || asked.filter.is_some();
    match takes_some && is_read_by_parts(&asked.file) {
        true => Vec::new(),
        false => vec![asked.file],
    }
}

/// Whether a read of some columns or some rows of the file takes their bytes alone: a Parquet file or an
/// `.r8d` file, by its name.
fn is_read_by_parts(file: &str) -> bool {
    Format::of_name(file) == Some(Format::Parquet) || file.ends_with(".r8d")
}

fn of_value(value: &Value, files: &mut Vec<String>) {
    match value.kind() {
        ValueKind::Call(call) => of_call(call, files),
        ValueKind::Pipeline { input, calls, .. } => {
            of_value(input, files);
            calls.iter().for_each(|call| of_call(call, files));
        }
        ValueKind::List(values) => values.iter().for_each(|v| of_value(v, files)),
        ValueKind::Record(entries) => entries.iter().for_each(|e| of_value(e.value(), files)),
        _ => {}
    }
}

fn of_call(call: &Call, files: &mut Vec<String>) {
    let arguments = call.arguments();
    arguments.iter().for_each(|a| of_value(a.value(), files));
    if !matches!(call.name().name(), "read_table" | "read") {
        return;
    }
    let is_named = |name: &str| {
        let is_it =
            move |a: &&_| rtemis_r8_lang::Argument::name(a).is_some_and(|n| n.name() == name);
        arguments.iter().find(is_it)
    };
    let first = arguments.first().filter(|a| a.name().is_none());
    let Some(ValueKind::Expression(file)) = is_named("file").or(first).map(|a| a.value().kind())
    else {
        return;
    };
    let takes_some = is_named("columns").or(is_named("filter")).is_some();
    if let ParsedExprKind::String(file) = file.kind()
        && !(takes_some && is_read_by_parts(file))
        && !files.iter().any(|f| **f == **file)
    {
        files.push(file.to_string());
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_text_names_each_file_that_it_reads_whole_once() {
        for (text, files) in [
            (r#"x = read_table("a.parquet")"#, &["a.parquet"][..]),
            (
                r#"read_table(file = "a.csv") |> filter(crp > 1)"#,
                &["a.csv"],
            ),
            (r#"read_table("a.parquet", columns = [id])"#, &[]),
            (r#"read("a.r8d", columns = ["id"])"#, &[]),
            (r#"read_table("a.parquet", filter = crp > 1)"#, &[]),
            (r#"read_table("a.csv", filter = crp > 1)"#, &["a.csv"]),
            // The text of a CSV file is read whole for any column.
            (r#"read_table("a.csv", columns = ["id"])"#, &["a.csv"]),
            (
                "a = read_table(\"a.parquet\", columns = [\"id\"])\n\
                 b = read(\"b.r8d\") |> join(read_table(\"a.parquet\"), by = \"id\")\n\
                 c = read_table(\"a.parquet\")",
                &["b.r8d", "a.parquet"],
            ),
            (r#"File("a.csv")"#, &[]),
            (r#"name = "a.csv""#, &[]),
            ("read_table(name)", &[]),
            (r#"read_table("a.csv""#, &[]),
            (":values", &[]),
        ] {
            assert_eq!(files_of_text(text), files, "{text}");
        }
    }

    #[test]
    fn a_typed_read_names_its_file_unless_it_reads_some_columns() {
        let whole = |asked: &str| files_of_open(asked).len();
        assert_eq!(whole(r#"{"file": "a.parquet"}"#), 1);
        assert_eq!(whole(r#"{"file": "a.parquet", "columns": ["id"]}"#), 0);
        assert_eq!(whole(r#"{"file": "a.csv", "columns": ["id"]}"#), 1);
        let filter = r#"{"file": "a.parquet", "filter": {">": [{"val": ["crp"]}, 1]}}"#;
        assert_eq!(whole(filter), 0);
    }
}

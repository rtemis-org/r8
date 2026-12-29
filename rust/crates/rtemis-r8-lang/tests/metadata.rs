//! The block `metadata`: its place, its values, and the messages of its refusals.

use rtemis_r8::diagnostic::catalog::METADATA_CODES;
use rtemis_r8::problem::R8Syntax;
use rtemis_r8_lang::{StatementKind, ValueKind, format, parse, statements};

/// The block that states every field.
const WHOLE: &str = "\
# Cleans the laboratory measurements.
metadata {
  title: \"Labs cleaning\",
  question: \"Which measurements exceed the CRP threshold?\",
  date_started: \"2026-12-12\",
  date_updated: \"2026-12-26\",
  data_sources: [
    {
      name: \"Trial laboratory export\",
      identifier: \"https://doi.org/10.1234/example\",
      version: \"3.1\",
      citation: \"Carberry J. Trial laboratory export. 2026.\",
    },
  ],
  custom: {
    protocol: \"B-114\",
    `study arm`: 2,
    sites: [\"North\", \"South\"],
    limits: [1, 2.5, -3],
    exploratory: true,
    note: \"\",
    others: [],
  },
}

namespace trial
";

fn message(text: &str) -> String {
    let error = parse(text).expect_err(text);
    error.record(text, &R8Syntax).render(&R8Syntax)
}

#[test]
fn a_block_stands_first_and_keeps_its_layout() {
    let script = parse(WHOLE).expect("a block");
    let [block, namespace] = script.statements() else {
        panic!("two statements");
    };
    let StatementKind::Metadata(record) = block.kind() else {
        panic!("{block:?}");
    };
    assert!(matches!(record.kind(), ValueKind::Record(entries) if entries.len() == 6));
    assert!(matches!(namespace.kind(), StatementKind::Namespace(_)));
    assert_eq!(format(WHOLE).as_deref(), Ok(WHOLE));
    assert_eq!(
        format("metadata{title:\"a\",data_sources:[],custom:{ }}\n-1").as_deref(),
        Ok("metadata {\n  title: \"a\",\n  data_sources: [],\n  custom: {},\n}\n-1\n")
    );
    assert_eq!(format("metadata { }").as_deref(), Ok("metadata {}\n"));
}

/// The fields stand in any order, and `metadata` is a name without its braces.
#[test]
fn a_block_takes_its_fields_in_any_order() {
    for text in [
        "metadata {custom: {a: 1}, goal: \"b\", title: \"a\"}",
        "metadata {data_sources: [{version: \"1\", name: \"a\"}]}",
        "metadata = 1\nmetadata |> print()\nf(metadata)",
    ] {
        assert!(parse(text).is_ok(), "{text}");
    }
    assert!(parse("metadata {\n  title:").is_err_and(|e| e.is_incomplete()));
}

/// Each statement of a text that is still being written has its own refusal.
#[test]
fn a_refused_block_leaves_the_statements_after_it() {
    let text = "metadata {title: 1}\nnamespace trial\nx = 1\nmetadata {}";
    let refused: Vec<bool> = statements(text)
        .iter()
        .map(|s| s.error().is_some())
        .collect();
    // Alone, the last is the first statement of its text.
    assert_eq!(refused, [true, false, false, true]);
}

/// Each text of a block with its message, without the line that it marks: the sentence and
/// its code, the text marked, and the suggestion.
const REFUSED: &[(&str, &str, &str, &str)] = &[
    (
        "x = 1\nmetadata {title: \"a\"}",
        "The block `metadata` must stand once, at the top of the text. [metadata_not_first]",
        "metadata",
        "move the block above every other line of code, or join it with the block there",
    ),
    (
        "metadata {}\nmetadata {}",
        "The block `metadata` must stand once, at the top of the text. [metadata_not_first]",
        "metadata",
        "move the block above every other line of code, or join it with the block there",
    ),
    (
        "x = 1\nnamespace a",
        "`namespace` must stand before every other statement. [namespace_not_first]",
        "namespace",
        "move the line to the top of the text, or directly below the block `metadata`",
    ),
    (
        "metadata {title: labs}",
        "`title` must be a value written out, not the name `labs`. [metadata_value]",
        "labs",
        "write a string in quotes, such as \"labs\"",
    ),
    (
        "metadata {title: @labs.name}",
        "`title` must be a value written out, not the name `@labs.name`. [metadata_value]",
        "@labs.name",
        "write the value itself in place of what gives it",
    ),
    (
        "metadata {title: 1 + 2}",
        "`title` must be a value written out, not a calculation. [metadata_value]",
        "1 + 2",
        "write the value itself in place of what gives it",
    ),
    (
        "metadata {title: missing}",
        "`title` must be a value written out, not `missing`. [metadata_value]",
        "missing",
        "leave it out",
    ),
    (
        "metadata {tilte: \"a\"}",
        "`tilte` must be one of the names `title`, `question`, `goal`, `date_started`, `date_updated`, `data_sources`, or `custom`. [unknown_field]",
        "tilte",
        "write `title`, or put the entry between the braces of `custom`",
    ),
    (
        "metadata {protocol: \"a\"}",
        "`protocol` must be one of the names `title`, `question`, `goal`, `date_started`, `date_updated`, `data_sources`, or `custom`. [unknown_field]",
        "protocol",
        "put the entry between the braces of `custom`",
    ),
    (
        "metadata {title: 12}",
        "`title` must be a string in quotes, not a number. [type_mismatch]",
        "12",
        "",
    ),
    (
        "metadata {title: \"\"}",
        "`title` must have text between its quotes. [pattern_mismatch]",
        "\"\"",
        "leave `title` out",
    ),
    (
        "metadata {title: \"a\\nb\"}",
        "`title` must be a string on one line, without tabs or characters that do not print. [pattern_mismatch]",
        "\"a\\nb\"",
        "",
    ),
    (
        "metadata {question: \"a\", title: \"c\", goal: \"b\"}",
        "`metadata` must have at most one of `question` and `goal`. [rule_violation]",
        "goal: \"b\"",
        "remove one of the two",
    ),
    (
        "metadata {date_started: \"March 2026\"}",
        "`date_started` must be a date, written as `\"2026-12-26\"`, with the year, the month, and the day. [type_mismatch]",
        "\"March 2026\"",
        "",
    ),
    (
        "metadata {date_started: 2026}",
        "`date_started` must be a date, written as `\"2026-12-26\"`, with the year, the month, and the day, not a number. [type_mismatch]",
        "2026",
        "",
    ),
    (
        "metadata {date_started: \"2026-03-02\", date_updated: \"2026-01-02\"}",
        "`date_updated` must be on or after `date_started`. [rule_violation]",
        "date_updated: \"2026-01-02\"",
        "",
    ),
    (
        "metadata {data_sources: {name: \"a\"}}",
        "`data_sources` must be a list of records, such as `[{name: \"Trial laboratory export\"}]`, not a record. [type_mismatch]",
        "{name: \"a\"}",
        "",
    ),
    (
        "metadata {data_sources: [\"a\"]}",
        "Each item of `data_sources` must be a record, such as `{name: \"Trial laboratory export\"}`, not a string. [type_mismatch]",
        "\"a\"",
        "",
    ),
    (
        "metadata {data_sources: [{name: \"a\"}, {version: \"1\"}]}",
        "Each source in `data_sources` must have a `name`. [missing_field]",
        "{version: \"1\"}",
        "",
    ),
    (
        "metadata {data_sources: [{name: \"a\", url: \"b\"}]}",
        "`url` must be one of the names `name`, `version`, `identifier`, or `citation`. [unknown_field]",
        "url",
        "",
    ),
    (
        "metadata {data_sources: [{name: \"a\", versoin: \"b\"}]}",
        "`versoin` must be one of the names `name`, `version`, `identifier`, or `citation`. [unknown_field]",
        "versoin",
        "write `version`",
    ),
    (
        "metadata {custom: \"a\"}",
        "`custom` must be a record, such as `{protocol: \"B-114\"}`, not a string. [metadata_value]",
        "\"a\"",
        "",
    ),
    (
        "metadata {custom: {a: {b: 1}}}",
        "`a` must be a string in quotes, a number, `true`, `false`, or a list of one kind of these, not a record. [metadata_value]",
        "{b: 1}",
        "",
    ),
    (
        "metadata {custom: {a: labs}}",
        "`a` must be a string in quotes, a number, `true`, `false`, or a list of one kind of these, not the name `labs`. [metadata_value]",
        "labs",
        "write a string in quotes, such as \"labs\"",
    ),
    (
        "metadata {custom: {a: missing}}",
        "`a` must be a string in quotes, a number, `true`, `false`, or a list of one kind of these, not `missing`. [metadata_value]",
        "missing",
        "leave it out",
    ),
    (
        "metadata {custom: {a: [1, \"b\"]}}",
        "`a` must be a string in quotes, a number, `true`, `false`, or a list of one kind of these, not a list of several kinds. [metadata_value]",
        "\"b\"",
        "",
    ),
    (
        "metadata {custom: {a: [[1]]}}",
        "`a` must be a string in quotes, a number, `true`, `false`, or a list of one kind of these, not a list in a list. [metadata_value]",
        "[1]",
        "",
    ),
    (
        "metadata {custom: {a: [1, missing]}}",
        "`a` must be a string in quotes, a number, `true`, `false`, or a list of one kind of these, not `missing`. [metadata_value]",
        "missing",
        "leave it out",
    ),
    (
        "metadata {custom: {a: \"b\\tc\"}}",
        "`a` must be a string on one line, without tabs or characters that do not print. [metadata_value]",
        "\"b\\tc\"",
        "",
    ),
    (
        "metadata {title: \"a\", title: \"b\"}",
        "The name `title` must be given once between the braces. [entry_repeated]",
        "title",
        "",
    ),
    (
        "metadata {date_started: \"x\", title: 1}",
        "`date_started` must be a date, written as `\"2026-12-26\"`, with the year, the month, and the day. [type_mismatch]",
        "\"x\"",
        "",
    ),
];

#[test]
fn a_refusal_names_the_entry_and_marks_it() {
    for (text, sentence, marked, suggestion) in REFUSED {
        let error = parse(text).expect_err(text);
        let at = error.place(text);
        assert_eq!(&text[at.start as usize..at.end as usize], *marked, "{text}");
        let message = message(text);
        assert_eq!(message.lines().next(), Some(*sentence), "{text}");
        let hint = message.split_once("Suggestion: ").map_or("", |(_, h)| h);
        assert_eq!(hint, *suggestion, "{text}");
    }
}

/// Each code of the catalog's list for the block is that of a refusal.
#[test]
fn each_code_of_the_block_is_reached() {
    for code in METADATA_CODES {
        let end = std::format!("[{code}]");
        let is_reached = |(_, sentence, ..): &(&str, &str, _, _)| sentence.ends_with(&end);
        assert!(REFUSED.iter().any(is_reached), "`{code}`");
    }
}

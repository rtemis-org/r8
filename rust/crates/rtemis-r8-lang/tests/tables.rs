//! `table`, the declaration of the type of a table with its columns and its rules, and a table
//! declared in place.

use rtemis_r8::problem::Neutral;
use rtemis_r8_lang::{AttributeValue, SourceSpan, StatementKind, Table, format, parse, statements};

const RESULT: &str = "\
/// Two sites export different columns; these are the ones both have.
#[version(2)]
#[extension(\"lab:owner\", \"biomarkers\")]
open table CrpResult {
  /// One row for each tube.
  unique sample_id: string,
  collected: date,

  #[description(\"C-reactive protein in serum\")]
  #[unit(\"mg/L\")]
  crp: double(min = 0, allow_missing = true),
  dilution: double(min = 1),
  #[sensitive]
  optional unique barcode: string(allow_missing = true),

  rules {
    diluted = rule(dilution > 1, when = crp > 200)
  }
}
";

const IN_PLACE: &str = "\
struct Fitted {
  folds: Table {  # one row a fold
    unique fold: integer(min = 1),
    n_train: integer(min = 1),

    rules {
      larger = rule(n_train > 1)
    }
  },
  extra: open Table {
    id: string,
    seen: Array<
      Table {
        day: date,
      }
    >,
  },
  empty: Table {},
}
";

fn at(text: &str, span: SourceSpan) -> &str {
    &text[span.start as usize..span.end as usize]
}

fn declared(text: &str) -> Table {
    let script = parse(text).unwrap_or_else(|e| panic!("{text}: {e}"));
    match script.statements()[0].kind() {
        StatementKind::Table(t) => t.clone(),
        k => panic!("{k:?}"),
    }
}

#[test]
fn a_table_holds_its_columns_and_its_rules() {
    let result = declared(RESULT);
    assert_eq!(result.name().name(), "CrpResult");
    assert_eq!(result.attributes().len(), 2);
    assert_eq!(result.attributes()[0].value(), &AttributeValue::Version(2));
    assert!(result.columns().is_open());
    let columns = result.columns().columns();
    let read: Vec<_> = columns
        .iter()
        .map(|c| (c.name().name(), c.is_optional(), c.is_unique()))
        .collect();
    let expected = [
        ("sample_id", false, true),
        ("collected", false, false),
        ("crp", false, false),
        ("dilution", false, false),
        ("barcode", true, true),
    ];
    assert_eq!(read, expected);
    let rationale = columns[0].rationale().map(|r| r.text());
    assert_eq!(rationale, Some("One row for each tube."));
    assert_eq!(columns[2].attributes().len(), 2);
    let ty = at(RESULT, columns[2].ty().span);
    assert_eq!(ty, "double(min = 0, allow_missing = true)");
    assert!(columns.iter().all(|c| c.default().is_none()));
    let [rule] = result.columns().rules() else {
        panic!("{result:?}")
    };
    assert_eq!(rule.name().map(|n| n.name()), Some("diluted"));
    assert!(at(RESULT, result.columns().span()).starts_with("{\n  /// One"));
}

#[test]
fn a_table_can_hold_little() {
    let empty = declared("table A {}");
    assert!(empty.columns().columns().is_empty() && !empty.columns().is_open());
    // The words of a declaration name a column where a type follows them.
    let words = declared("table A { optional: B, unique: B, open: B, table: B }");
    let columns = words.columns().columns();
    let names: Vec<_> = columns.iter().map(|c| c.name().name()).collect();
    assert_eq!(names, ["optional", "unique", "open", "table"]);
    let words = declared("table A { unique unique: B, optional optional: B }");
    let columns = words.columns().columns();
    assert!(columns[0].is_unique() && columns[1].is_optional());
    // Each word of the declaration stays a name of a value.
    for text in ["table = 1", "open = 1", "table |> sort(a)", "open(a)"] {
        let script = parse(text).expect(text);
        assert!(!matches!(
            script.statements()[0].kind(),
            StatementKind::Table(_)
        ));
    }
}

/// `Table { ... }` stands wherever a type does.
#[test]
fn a_type_declares_a_table_in_place() {
    let script = parse(IN_PLACE).expect("a script");
    let StatementKind::Struct(fitted) = script.statements()[0].kind() else {
        panic!("{script:?}")
    };
    let [folds, extra, empty] = fitted.fields() else {
        panic!("{fitted:?}")
    };
    let [table] = folds.tables() else {
        panic!("{folds:?}")
    };
    assert_eq!((table.columns().len(), table.rules().len()), (2, 1));
    assert!(table.columns()[0].is_unique() && !table.is_open());
    let [table] = extra.tables() else {
        panic!("{extra:?}")
    };
    assert!(table.is_open());
    let [seen] = table.columns()[1].tables() else {
        panic!("{table:?}")
    };
    assert_eq!(at(IN_PLACE, seen.span()), "{\n        day: date,\n      }");
    assert_eq!(empty.tables().len(), 1);

    for text in [
        "args {\n  labs: Table { a: B },\n}\n",
        "workflow w(labs: Table { a: B }) -> open Table { a: B } {\n  f(labs)\n}\n",
        "struct A {\n  a: Map<string, Table { b: C }>,\n}\n",
        "struct A {\n  a: Table<Visit>,\n  b: Matrix<Point>,\n}\n",
    ] {
        parse(text).unwrap_or_else(|e| panic!("{text}: {e}"));
    }
}

#[test]
fn a_table_has_one_layout() {
    for text in [RESULT, IN_PLACE] {
        assert_eq!(format(text).as_deref(), Ok(text));
    }
    let typed =
        "open  table A{ # a\nunique a:B , optional  unique b:C,\n\n\nrules{c=rule( a>1 )}}\nb=1";
    let expected = "open table A {  # a\n  unique a: B,\n  optional unique b: C,\n\n  rules {\n    \
                    c = rule(a > 1)\n  }\n}\nb = 1\n";
    assert_eq!(format(typed).as_deref(), Ok(expected));
    for text in [typed, RESULT, IN_PLACE] {
        let once = format(text).expect("a layout");
        assert_eq!(format(&once).as_deref(), Ok(&*once), "{text}");
        let [a, b] = [text, &*once].map(|t| parse(t).expect(t).statements()[0].clone());
        assert!(a.is_same(&b), "{once}");
    }
}

/// The refusal of each text: its code and the part that it marks.
#[test]
fn a_wrong_table_is_refused_at_its_place() {
    for (text, code, place) in [
        ("table { a: B }", "token_unexpected", "{"),
        ("open table { a: B }", "token_unexpected", "{"),
        ("table A", "token_unexpected", ""),
        ("table A(a: B)", "token_unexpected", "("),
        ("table A { a }", "token_unexpected", "a"),
        ("table A { unique }", "token_unexpected", "unique"),
        ("table A { a: B, a: C }", "entry_repeated", "a"),
        ("table A { a: B = 1 }", "column_default", "="),
        ("table A { optional a: B = 1 }", "column_default", "="),
        (
            "table A { a: Option<B> }",
            "field_type_optional",
            "Option<B>",
        ),
        (
            "table A { a: optional(B) }",
            "field_type_optional",
            "optional(B)",
        ),
        (
            "table A { unique optional a: B }",
            "optional_after_unique",
            "optional",
        ),
        ("struct A { unique a: B }", "field_unique", "unique"),
        (
            "table A { #[resolve(context)] a: B }",
            "attribute_unknown",
            "resolve",
        ),
        ("#[unit(\"mg\")] table A {}", "attribute_unknown", "unit"),
        ("#[version(1)]\ntable = 1", "attribute_misplaced", "#["),
        ("table A { rules {}, a: B }", "token_unexpected", ","),
        ("table A { rules { a > 1 } }", "rule_form", "a > 1"),
        ("const A = 1\ntable A {}", "constant_repeated", "A"),
        (
            "workflow w(x: File) -> File { table A {} }",
            "declaration_in_workflow",
            "table",
        ),
        (
            "workflow w(x: File) -> File { open table A {} }",
            "declaration_in_workflow",
            "open",
        ),
        // Within a table in place.
        ("struct A { a: Table { b: C = 1 } }", "column_default", "="),
        (
            "struct A { a: Table { b: C, b: C } }",
            "entry_repeated",
            "b",
        ),
        ("args { a: Table { b } }", "token_unexpected", "b"),
        (
            "struct A { a: Array<Table { rules { 1 } }> }",
            "rule_form",
            "1",
        ),
    ] {
        let e = parse(text).expect_err(text);
        let record = e.record(text, &Neutral);
        assert_eq!(record.code, code, "{text}\n{}", record.render(&Neutral));
        assert_eq!(at(text, e.span()), place, "{text}");
        // An editor refuses the same part and leaves the statements around it.
        if code != "constant_repeated" {
            let read = statements(text);
            let refused = read.iter().filter(|s| s.error().is_some()).count();
            assert_eq!(refused, 1, "{text}: {read:?}");
        }
    }
}

#[test]
fn a_refusal_states_what_to_write() {
    for (text, stated) in [
        (
            "table A { a }",
            "The column `a` must have a type after its name. [token_unexpected]",
        ),
        (
            "table A\n{\n  a: B,\n}",
            "`{` must stand on the line of the name of the table, directly after the name. \
             [token_unexpected]",
        ),
        (
            "table A { rules {}, a: B }",
            "The block `rules` must stand below every column, without a comma after it. \
             [token_unexpected]",
        ),
        (
            "table A { a: B = 1 }",
            "The column `a` must be declared without a default. [column_default]",
        ),
        (
            "table A { a: optional(B) }",
            "The type of the column `a` must be written without `Option<>` and without \
             `optional()`. [field_type_optional]",
        ),
        (
            "struct A { unique a: B }",
            "The word `unique` must stand before the name of a column of a `table`. \
             [field_unique]",
        ),
        (
            "table A { unique optional a: B }",
            "The word `optional` must stand before the word `unique`. [optional_after_unique]",
        ),
        (
            "table A { #[resolve(context)] a: B }",
            "The attribute `resolve` must stand above a field of a `struct`. [attribute_unknown]",
        ),
        (
            "workflow w(x: File) -> File { table A {} }",
            "`table` must stand outside the braces of a workflow. [declaration_in_workflow]",
        ),
    ] {
        let e = parse(text).expect_err(text);
        let message = e.record(text, &Neutral).render(&Neutral);
        assert!(message.contains(stated), "{message}");
    }
}

#[test]
fn an_open_table_text_is_incomplete() {
    for text in [
        "table A {",
        "open table A {\n  unique a: B,",
        "#[version(2)]\ntable A {\n  rules {",
        "struct A {\n  a: Table {",
        "struct A {\n  a: Table {\n    b: C,\n  }",
        "args {\n  a: open Table {\n    rules {\n    }",
    ] {
        assert!(parse(text).expect_err(text).is_incomplete(), "{text}");
    }
}

/// The lines of `///` make no difference between two tables, and each other part does.
#[test]
fn a_table_is_the_same_wherever_it_stands() {
    let is_same = |a: &str, b: &str| {
        let [a, b] = [a, b].map(|t| parse(t).expect(t).statements()[0].clone());
        a.is_same(&b)
    };
    let one =
        "#[version(2)] open table A { unique a: Table { b: C, rules { rule(b > 1) } }, d: E }";
    let apart = "/// f\n#[version(2)]\nopen table A {\n  /// g\n  unique a: Table {\n    /// h\n    \
                 b: C,\n    rules {\n      rule(b > 1)\n    }\n  },\n  d: E,\n}";
    assert!(is_same(one, apart));
    for (from, to) in [
        ("version(2)", "version(3)"),
        ("open table", "table"),
        ("table A", "table D"),
        ("unique a", "a"),
        ("unique a", "optional unique a"),
        ("a: Table", "a: open Table"),
        ("b: C", "b: D"),
        ("b: C", "unique b: C"),
        ("b > 1", "b > 2"),
        ("d: E", "d: F"),
    ] {
        let other = one.replacen(from, to, 1);
        assert!(!is_same(one, &other), "{other}");
    }
}

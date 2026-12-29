//! A sensitive column stays sensitive in every table made from its table.

use std::io::Cursor;
use std::sync::Arc;

use super::test_support::{made, snapshot};
use super::{Aggregate, ArrayValue, Assignment, ColumnNames, ConvertOptions, Notes, OwnedColumn};
use super::{Error, FactorColumn, OwnedView, Settings, Table, Values};
use crate::access::ColumnFacts;
use crate::compiled::Snapshot;
use crate::hash::SensitiveMode;
use crate::ir::build;
use crate::ir::{ColumnDef, FieldDef, FieldType, Logic, TableDef};
use crate::layout::LayoutOptions;
use crate::memory::MemoryLimit;
use crate::metadata::TableMetadata;
use crate::name::{Name, QualifiedName};
use crate::problem::{R8Syntax, RSyntax, Syntax, ValuesHidden};
use crate::r8d::{Reader, write};
use crate::report::{Texts, check_rules, check_table};
use crate::rules::NoLookup;
use crate::rules::fault::ExprPlace;
use crate::rules::parse::parse;
use crate::rules::session::NoSession;
use crate::table::columns::schema;
use crate::table::facts::{Fact, MARKED, Statement};
use crate::table::join::{How, Join, Relationship};
use crate::table::reshape::pivot::{MAX_COLUMNS, Pivot};
use crate::table::reshape::unpivot::Unpivot;
use crate::table::reshape::{Columns, RowOrder};
use crate::text::notebook_html;
use crate::validate::{Options, RuleCache, check_access};

/// A column `name` of doubles, `sensitive` where `sensitive`.
fn doubles(name: &str, sensitive: bool) -> ColumnDef {
    let ty = FieldType::Double(Default::default());
    let mut field = FieldDef::new(Name::new(name).unwrap(), ty);
    field.sensitive = sensitive;
    ColumnDef::new(field)
}

/// The type `t::Labs`: the integers `id`, the doubles `crp`, `sensitive` where
/// `sensitive`, and the doubles `dose`.
fn labs(sensitive: bool) -> Snapshot {
    let id = FieldDef::new(
        Name::new("id").unwrap(),
        FieldType::Integer(Default::default()),
    );
    let columns = vec![
        ColumnDef::new(id),
        doubles("crp", sensitive),
        doubles("dose", false),
    ];
    snapshot([TableDef::new(Name::new("Labs").unwrap(), columns)])
}

/// A table of [`labs()`], whose `crp` holds the cells 7007.25 and 7008.25.
fn table(docs: &Snapshot) -> Table {
    let cells = |x: [f64; 2]| OwnedColumn::Double(x.to_vec().into());
    let columns = vec![
        OwnedColumn::Integer(vec![1, 2].into()),
        cells([7007.25, 7008.25]),
        cells([1.5, 2.5]),
    ];
    let names = Arc::new(ColumnNames::from_iter(["id", "crp", "dose"]));
    let meta = Arc::new(TableMetadata::empty(3));
    made("t::Labs", docs, 2, names, columns, meta).unwrap()
}

/// The raven of the columns of [`table()`].
fn raven(docs: &Snapshot) -> Table {
    let to = docs.table_type(&QualifiedName::parse("R8::Raven").unwrap());
    of(table(docs).convert(
        &to.unwrap(),
        &ConvertOptions::default(),
        &Settings::default(),
    ))
}

fn of(made: Result<(Table, Notes), Error>) -> Table {
    made.unwrap().0
}

fn expr(text: &str) -> Logic {
    parse(text, ExprPlace::Calculation, &NoSession).unwrap()
}

fn shown(x: &Table) -> String {
    x.layout(&LayoutOptions::default()).to_string()
}

/// The names of the sensitive columns of `x`.
fn sensitive(x: &Table) -> Vec<String> {
    x.sensitive_columns()
        .into_iter()
        .map(|(name, _)| name)
        .collect()
}

/// Checks that the sensitive columns of `x` are `columns`, and that its print shows no
/// cell of `crp`.
#[track_caller]
fn assert_sensitive(x: &Table, columns: &[&str]) {
    assert_eq!(sensitive(x), columns);
    assert_eq!(x.has_sensitive(), !columns.is_empty());
    let text = shown(x);
    assert!(!text.contains("700"), "{text}");
    if x.rows() > 0 && !columns.is_empty() {
        assert!(text.contains("<sensitive>"), "{text}");
    }
}

/// A raven of the columns of a named type keeps the marks of the type, and every
/// operation over the raven keeps them, also where no row is left.
#[test]
fn a_raven_keeps_the_marks_of_its_columns() {
    let s = Settings::default();
    let docs = labs(true);
    let x = table(&docs);
    assert_sensitive(&x, &["crp"]);
    assert_sensitive(&of(x.select(&["dose", "crp"], &s)), &["crp"]);
    assert_sensitive(&of(x.drop(&["id"], &s)), &["crp"]);
    let r = raven(&docs);
    assert!(r.table_type().is_raven());
    let none = expr("id > 9");
    let first = expr("id < 2");
    for y in [
        r.clone(),
        of(r.filter(&first, &s)),
        of(r.filter(&none, &s)),
        of(r.sort(&["dose"], &["dose"], &s)),
        of(r.take(&[1], &s)),
        of(r.index(&[1], &["crp"], &s)),
        of(Table::bind(&[&r, &r], &s)),
        r.slice(0..1),
    ] {
        assert_sensitive(&y, &["crp"]);
    }
    assert_sensitive(&of(r.drop(&["crp"], &s)), &[]);
    assert_sensitive(&of(r.rename(&["crp"], &["c"], &s)), &["c"]);
    let y = of(r.select(&["id", "crp"], &s));
    let call = Join::default()
        .by(&["id"])
        .relationship(Relationship::ManyToMany)
        .suffix_y("_y");
    assert_sensitive(&of(r.join(&y, &call, &s)), &["crp", "crp_y"]);
}

/// Cells given to a sensitive column leave it sensitive, and a key of a summary, the
/// values of a pivot, and a stack of columns of which one is sensitive are sensitive.
#[test]
fn a_mark_is_kept_by_a_write_a_summary_and_a_reshape() {
    let s = Settings::default();
    let r = raven(&labs(true));
    let cells = OwnedColumn::Double(vec![7001.0, 7002.0].into());
    let given = Assignment {
        column: "crp",
        values: Values::Cells(&cells),
        ty: None,
    };
    assert_sensitive(&of(r.assign(&[given], &[], &s)), &["crp"]);
    let n = expr("n()");
    let count = Aggregate {
        name: "n",
        expr: &n,
        ty: None,
    };
    assert_sensitive(&of(r.summarize(&[count], &["crp"], &s)), &["crp"]);
    let long = |columns: &[&str]| {
        let call = Unpivot {
            columns: Columns::One(columns),
            names_to: "name",
            values_to: Some("value"),
            labels: None,
            drop_missing: false,
            row_order: RowOrder::default(),
            memory_limit: MemoryLimit::Available,
            threads: 1,
        };
        of(r.unpivot(&call, &s))
    };
    let stacked = long(&["dose", "crp"]);
    assert_sensitive(&stacked, &["value"]);
    assert_sensitive(&long(&["dose"]), &["crp"]);
    let call = Pivot {
        names_from: "name",
        values_from: Some(&["value"]),
        aggregates: None,
        by: Some(&["id"]),
        separator: "_",
        max_columns: MAX_COLUMNS,
        memory_limit: MemoryLimit::Available,
        threads: 1,
    };
    let wide = of(stacked.pivot(&call, None, &s));
    assert_sensitive(&wide, &["dose", "crp"]);
}

/// A map marks each column that it computes from a sensitive one, and its refusals show no
/// value of one.
#[test]
fn a_map_keeps_the_marks_and_withholds_the_values() {
    let docs = labs(true);
    let map = |text: &str| {
        let Logic::Call { args, .. } = expr(&format!("map(x, {text})")) else {
            unreachable!("a call")
        };
        let Logic::Closure(f) = &args[1] else {
            unreachable!("a function")
        };
        let made = [table(&docs), raven(&docs)].map(|x| x.map_columns(f, &Settings::default()));
        made.map(|x| x.map(|(x, _)| x))
    };
    for (f, columns) in [
        ("range", &["crp"][..]),
        ("|v| v - mean(v)", &["crp"]),
        ("|v| any(v, |x| x > 1)", &["crp"]),
        ("|v| v * crp", &["id", "crp", "dose"]),
    ] {
        for made in map(f) {
            assert_sensitive(&made.unwrap(), columns);
        }
    }
    for f in [
        "|v| quantile(v, first(crp))",
        "|v| any(v, |x| quantile(v, first(crp)) > x)",
        "|v| any(v, |x| starts_with(x, crp))",
    ] {
        for made in map(f) {
            let text = made.unwrap_err().to_string();
            assert!(!text.contains("700"), "{text}");
        }
    }
}

/// The file of a raven keeps its marks, and the mark changes neither the equality of two
/// tables nor the hash that includes the cells. Without the mode, a marked table has none.
#[test]
fn a_file_keeps_the_marks_and_a_hash_leaves_them_out() {
    let docs = labs(true);
    let x = raven(&docs);
    let bytes = write(Vec::new(), OwnedView::new(&x), x.type_name(), &docs).unwrap();
    let mut reader = Reader::open(Cursor::new(bytes)).unwrap();
    let (y, _) = Table::from_file(&mut reader, None, &docs).unwrap();
    assert_sensitive(&y, &["crp"]);
    let plain = raven(&labs(false));
    assert!(!plain.has_sensitive());
    assert!(x == plain);
    let settings = Settings::default();
    let hash = |x: &Table| x.content_hash(SensitiveMode::Include, &settings).unwrap();
    assert_eq!(hash(&x), hash(&plain));
    let refuse = |x: &Table| x.content_hash(SensitiveMode::Refuse, &settings);
    assert_eq!(refuse(&plain), Ok(hash(&plain)));
    assert_eq!(refuse(&x).unwrap_err().columns, ["crp"]);
    // The refusal reads no cell, so that a table without rows has it too.
    let (none, _) = x.take(&[], &settings).unwrap();
    assert_eq!(refuse(&none).unwrap_err().columns, ["crp"]);
}

/// The sensitive columns of the summary of `x` by `by` that one expression computes.
fn summary(x: &Table, by: &[&str], e: &str) -> Vec<String> {
    let e = expr(e);
    let entry = Aggregate {
        name: "made",
        expr: &e,
        ty: None,
    };
    let made = of(x.summarize(&[entry], by, &Settings::default()));
    if sensitive(&made).iter().any(|c| c.starts_with("made")) {
        let text = shown(&made);
        assert!(
            text.contains("<sensitive>") && !text.contains("700"),
            "{text}"
        );
    }
    sensitive(&made)
}

fn computed<'a>(column: &'a str, e: &'a Logic) -> Assignment<'a> {
    Assignment {
        column,
        values: Values::Expr(e),
        ty: None,
    }
}

/// A column is sensitive where its expression reads a sensitive column, whatever it
/// computes: a mean, a count of the column's cells, a flag, or a column of an `each()`.
/// `n()` reads no column, also in the groups of a sensitive key.
#[test]
fn a_column_computed_from_a_sensitive_one_is_sensitive() {
    let s = Settings::default();
    let docs = labs(true);
    let each = r#"mean(each("dose", "crp"))"#;
    for x in [table(&docs), raven(&docs)] {
        for (e, marked) in [
            ("mean(crp)", true),
            ("n_distinct(crp)", true),
            ("sum(if is_missing(crp) { 1 } else { 0 })", true),
            ("mean(dose + crp)", true),
            ("max(rank(crp))", true),
            ("max(row_number())", false),
            ("mean(dose)", false),
            ("n()", false),
        ] {
            let want: &[&str] = if marked { &["made"] } else { &[] };
            assert_eq!(summary(&x, &[], e), want, "{e}");
            assert_eq!(summary(&x, &["id"], e), want, "{e}");
        }
        assert_eq!(summary(&x, &["crp"], "n()"), ["crp"]);
        assert_eq!(summary(&x, &["id"], each).len(), 1);
    }
    let r = raven(&docs);
    let set = |columns: &[Assignment<'_>], by: &[&str]| of(r.assign(columns, by, &s));
    let missing = expr("is_missing(crp)");
    let mean = expr("mean(crp)");
    let double = expr("dose * 2");
    let made = set(
        &[
            computed("a", &missing),
            computed("b", &mean),
            computed("c", &double),
        ],
        &["id"],
    );
    assert_eq!(sensitive(&made), ["crp", "a", "b"]);
    // A later call reads the computed column as it reads `crp`.
    let again = expr("b + 1");
    let made = of(made.assign(&[computed("d", &again)], &[], &s));
    assert_eq!(sensitive(&made), ["crp", "a", "b", "d"]);
    // A column that is replaced stays sensitive, whatever replaces its cells, as a
    // declared column does.
    assert_eq!(sensitive(&set(&[computed("crp", &double)], &[])), ["crp"]);
    assert_eq!(
        sensitive(&set(&[computed("dose", &mean)], &[])),
        ["crp", "dose"]
    );
    // The columns that a pivot computes.
    let entry = |name, expr| Aggregate {
        name,
        expr,
        ty: None,
    };
    let n = expr("n()");
    let text = expr(r#"if id > 1 { "late" } else { "early" }"#);
    let named = set(&[computed("arm", &text)], &[]);
    for (e, want) in [(&mean, 2), (&n, 0)] {
        let call = Pivot {
            names_from: "arm",
            values_from: None,
            aggregates: Some(&[entry("made", e)]),
            by: Some(&["id"]),
            separator: "_",
            max_columns: MAX_COLUMNS,
            memory_limit: MemoryLimit::Available,
            threads: 1,
        };
        let wide = of(named.pivot(&call, None, &s));
        assert_eq!(wide.sensitive_columns().len(), want);
    }
}

/// `x` with the mark `sensitive` stated of each column of `marks`, `false` to remove it.
fn marked(x: &Table, marks: &[(&str, bool)]) -> Result<Table, Error> {
    let states = |&(column, on): &(&str, bool)| Statement {
        column: column.to_string(),
        fact: Fact::Sensitive,
        text: on.then(|| MARKED.to_string()),
    };
    let marks: Vec<Statement> = marks.iter().map(states).collect();
    x.assign_with_facts(&[], &marks, &[], &Settings::default())
        .map(|(x, _)| x)
}

/// A statement gives a column the mark and is the one call that removes it: other cells,
/// and a statement of another fact, keep it. The schema states the mark.
#[test]
fn a_statement_marks_a_column_and_removes_the_mark() {
    let s = Settings::default();
    let docs = labs(true);
    let x = raven(&docs);
    let plain = marked(&x, &[("crp", false)]).unwrap();
    assert!(sensitive(&plain).is_empty() && !plain.has_sensitive());
    assert!(shown(&plain).contains("700"));
    let again = marked(&plain, &[("crp", true)]).unwrap();
    assert_sensitive(&again, &["crp"]);
    // Other cells, with a statement of another fact.
    let half = expr("dose * 0.5");
    let unit = Statement {
        column: "crp".to_string(),
        fact: Fact::Unit,
        text: Some("mg/L".to_string()),
    };
    let cells = [computed("crp", &half)];
    let kept = of(x.assign_with_facts(&cells, std::slice::from_ref(&unit), &[], &s));
    assert_eq!(sensitive(&kept), ["crp"]);
    assert_eq!(
        kept.metadata().facts(1).unwrap().unit.as_deref(),
        Some("mg/L")
    );
    // The mark of a computed column, removed by the call that computes it.
    let off = Statement {
        column: "made".to_string(),
        fact: Fact::Sensitive,
        text: None,
    };
    let double = expr("crp * 2");
    let made = of(x.assign_with_facts(&[computed("made", &double)], &[off], &[], &s));
    assert_eq!(sensitive(&made), ["crp"]);
    // The type states the mark of a column that it declares.
    let e = marked(&table(&docs), &[("crp", false)]).unwrap_err();
    assert_eq!(e.code(), "facts_of_declared");
    let e = marked(&x, &[("cpr", true)]).unwrap_err();
    assert_eq!(e.code(), "unknown_column");
    for (x, want) in [(&x, true), (&plain, false)] {
        let names = x.names().iter();
        let cells = |i: usize| OwnedView::of_column(&x.columns()[i]);
        let schema = schema(x.def(), names, x.metadata(), OwnedView::new(x), cells);
        let Ok(FieldType::Table { columns, .. }) = schema else {
            panic!("a schema")
        };
        let crp = columns.iter().find(|c| c.name.as_str() == "crp").unwrap();
        assert_eq!(crp.sensitive, want);
    }
}

/// A bind of a marked and an unmarked column is refused, in either order, and the call
/// that the message states marks the other.
#[test]
fn a_bind_takes_columns_that_agree_in_the_mark() {
    let s = Settings::default();
    let x = raven(&labs(true));
    let plain = marked(&x, &[("crp", false)]).unwrap();
    for (tables, first, place) in [
        (
            [&x, &plain],
            "Column `crp` is not sensitive in value 2, and sensitive in the first value.",
            "value 2",
        ),
        (
            [&plain, &x],
            "Column `crp` is sensitive in value 2, and not sensitive in the first value.",
            "the first value",
        ),
    ] {
        let e = Table::bind(&tables, &s).unwrap_err();
        assert_eq!(e.code(), "bind_column");
        let text = e.diagnostic(&R8Syntax).render(&R8Syntax);
        assert!(text.starts_with(first), "{text}");
        let way =
            format!("set(x, sensitive = {{crp: true}}) marks the column, where `x` is {place}");
        assert!(text.contains(&way), "{text}");
    }
    let again = marked(&plain, &[("crp", true)]).unwrap();
    assert_sensitive(&of(Table::bind(&[&x, &again], &s)), &["crp"]);
}

/// A column computed from a sensitive one by a function of strings is sensitive.
#[test]
fn a_function_of_strings_keeps_the_mark() {
    let s = Settings::default();
    let r = raven(&labs(true));
    let hidden = expr(r#"if crp > 7007.5 { "late" } else { "early" }"#);
    let shown = expr(r#"if dose > 2 { "late" } else { "early" }"#);
    let texts = [computed("hidden", &hidden), computed("shown", &shown)];
    let x = of(r.assign(&texts, &[], &s));
    for (e, sensitive) in [
        (r#"contains(hidden, "at")"#, true),
        ("starts_with(shown, hidden)", true),
        (r#"ends_with(hidden, ["y", "z"])"#, true),
        (r#"matches(hidden, "^l")"#, true),
        ("n_chars(hidden)", true),
        ("trim(hidden)", true),
        ("to_uppercase(hidden)", true),
        ("to_uppercase(shown)", false),
        (r#"replace(hidden, "l", "")"#, true),
        (r#"replace(shown, "l", hidden)"#, true),
        (r#"replace_matches(hidden, "^l", "")"#, true),
        (r#"extract_match(hidden, "^l")"#, true),
        (r#"extract_part(hidden, "a", 1)"#, true),
        (r#"concat(shown, hidden)"#, true),
        (
            r#"parse_double(replace_matches(hidden, "^.+$", "1"))"#,
            true,
        ),
        (
            r#"parse_double(if shown == "late" { "1" } else { "2" })"#,
            false,
        ),
        (
            r#"parse_date(replace_matches(hidden, "^.+$", "2026-01-31"))"#,
            true,
        ),
        (
            r#"hour(parse_civil_datetime(replace_matches(hidden, "^.+$", "2026-01-31 10:00")))"#,
            true,
        ),
        (
            r#"month_name(parse_date(replace_matches(hidden, "^.+$", "2026-01-31")))"#,
            true,
        ),
        (
            r#"year(parse_date(replace_matches(hidden, "^.+$", "2026-01-31")))"#,
            true,
        ),
        (r#"extract_part(shown, "a", 1)"#, false),
        (r#"matches(shown, "^l")"#, false),
        ("n_chars(shown)", false),
    ] {
        let calc = expr(e);
        let made = of(x.assign(&[computed("made", &calc)], &[], &s));
        let marked = self::sensitive(&made).iter().any(|c| c == "made");
        assert_eq!(marked, sensitive, "{e}");
    }
}

/// A column that the table's type declares without `sensitive` takes no sensitive cells:
/// the declaration decides the print, which would show them.
#[test]
fn a_column_declared_without_the_mark_takes_no_sensitive_cells() {
    let s = Settings::default();
    let docs = labs(true);
    let x = table(&docs);
    let log = expr("log(crp)");
    let e = x.assign(&[computed("dose", &log)], &[], &s).unwrap_err();
    assert_eq!(e.code(), "sensitive_undeclared");
    assert_eq!(
        e.diagnostic(&R8Syntax).render(&R8Syntax),
        "The expression of `dose` reads a sensitive column, and `t::Labs` does not declare `dose` as sensitive. [sensitive_undeclared]\n    \
         Expected: an expression that reads no sensitive column\n    \
         Received: an expression that reads a sensitive column\n  \
         Suggestion: declare `dose` in `t::Labs` as `field(double(), sensitive = true)`;\n              \
         convert(set(y, sensitive = {dose: false}), type = Labs) gives a `t::Labs` that shows the values of `dose`, where `y` is what this call gives for `to_raven(x)` in place of `x`"
    );
    let text = e.diagnostic(&RSyntax).render(&RSyntax);
    let way = r#"r8convert(r8set(y, sensitive = c("dose" = FALSE)), type = Labs)"#;
    assert!(text.contains(way), "{text}");
    // The way that the message states.
    let y = of(raven(&docs).assign(&[computed("dose", &log)], &[], &s));
    let to = docs
        .table_type(&QualifiedName::parse("t::Labs").unwrap())
        .unwrap();
    let z = marked(&y, &[("dose", false)]).unwrap();
    let z = of(z.convert(&to, &ConvertOptions::default(), &s));
    assert_eq!(sensitive(&z), ["crp"]);
    let half = expr("dose * 0.5");
    assert!(x.assign(&[computed("dose", &half)], &[], &s).is_ok());
    assert!(x.assign(&[computed("crp", &half)], &[], &s).is_ok());
    // A sensitive column does not take such a column's name either.
    let columns = [("crp", false), ("dose", true)].map(|(name, sensitive)| ColumnDef {
        required: false,
        ..doubles(name, sensitive)
    });
    let def = TableDef {
        open: true,
        ..TableDef::new(Name::new("Open").unwrap(), columns.into())
    };
    let docs = snapshot([def]);
    let mut meta = TableMetadata::builder(1);
    meta.push(None, ColumnFacts::SENSITIVE);
    let x = made(
        "t::Open",
        &docs,
        2,
        Arc::new(ColumnNames::from_iter(["marker"])),
        vec![OwnedColumn::Double(vec![7007.25, 7008.25].into())],
        Arc::new(meta.finish()),
    )
    .unwrap();
    assert_sensitive(&x, &["marker"]);
    let e = x.rename(&["marker"], &["crp"], &s).unwrap_err();
    assert_eq!(e.code(), "sensitive_undeclared");
    let text = e.to_string();
    let first = "`marker` is sensitive and cannot be renamed to `crp`, which `t::Open` does not declare as sensitive.";
    assert!(text.starts_with(first), "{text}");
    assert_sensitive(&of(x.rename(&["marker"], &["dose"], &s)), &["dose"]);
}

/// The type of the doubles of at most 10.
fn at_most_ten() -> FieldType {
    build::double(build::DoubleSpec {
        max: Some(10.0),
        ..Default::default()
    })
    .unwrap()
}

/// Checks that the refusal of `call` over a raven holds no cell of `crp` in either host's
/// syntax, and that the refusal of the same call over a table without the mark holds one,
/// so that the call is one that states a cell.
fn assert_withheld(call: impl Fn(&Table) -> Result<(Table, Notes), Error>) {
    let texts = |sensitive: bool| {
        let e = call(&raven(&labs(sensitive))).unwrap_err();
        [&R8Syntax as &dyn Syntax, &RSyntax].map(|s| e.diagnostic(s).render(s))
    };
    for text in texts(false) {
        assert!(text.contains("700"), "{text}");
    }
    for text in texts(true) {
        assert!(!text.contains("700"), "{text}");
    }
}

/// A message withholds the cells of a sensitive column of a raven, as it does those of a
/// column that a type declares sensitive.
#[test]
fn a_message_withholds_the_cells_of_a_raven() {
    let s = Settings::default();
    let low = at_most_ten();
    let cells = OwnedColumn::Double(vec![7007.25, 1.0].into());
    let plus = expr("crp + 0.5");
    let most = expr("max(crp)");
    // A cell that a stated type refuses: given, computed, and of a summary.
    for values in [Values::Cells(&cells), Values::Expr(&plus)] {
        assert_withheld(|x| {
            let given = Assignment {
                column: "crp",
                values,
                ty: Some(&low),
            };
            x.assign(&[given], &[], &s)
        });
    }
    let entry = Aggregate {
        name: "most",
        expr: &most,
        ty: Some(&low),
    };
    assert_withheld(|x| x.summarize(&[entry], &[], &s));
}

/// A rule of a raven withholds the cells that it reads, and so do a report and the
/// refusal of a group of rows.
#[test]
fn a_rule_a_report_and_a_group_withhold_the_cells_of_a_raven() {
    let s = Settings::default();
    let below = |text| build::rule(expr(text), None, None, None).unwrap();
    let (low, high) = (below("crp < 7008"), below("crp < 10000"));
    // The table's own rule, which a write breaks.
    let more = expr("crp + 10000");
    assert_withheld(|x| {
        let names = Arc::new(ColumnNames::from_iter(x.names().iter()));
        let meta = TableMetadata::clone(x.metadata()).with_rules(vec![high.clone()]);
        let x = Table::new(2, names, x.columns().to_vec(), Arc::new(meta)).unwrap();
        x.assign(&[computed("crp", &more)], &[], &s)
    });
    for sensitive in [false, true] {
        let x = raven(&labs(sensitive));
        let view = OwnedView::new(&x);
        let rules = std::slice::from_ref(&low);
        let (_, alone) = check_rules(view, Some(&[]), rules, &NoLookup, 9).unwrap();
        let columns = [doubles("crp", false)];
        let unit = |_: &str| None;
        let typed = check_table(view, Some(&[]), &unit, &columns, true, rules, &NoLookup, 9);
        for lines in [alone, typed.unwrap().1] {
            let texts = format!("{:?}", Texts::of(&lines, rules, &columns, &R8Syntax));
            assert_eq!(texts.contains("7008.25"), !sensitive, "{texts}");
        }
    }
    // A check of the whole table, whose cell its stored type refuses.
    let docs = labs(false);
    for sensitive in [false, true] {
        let facts = ColumnFacts {
            sensitive,
            ..Default::default()
        };
        let mut meta = TableMetadata::builder(1);
        meta.push(Some(at_most_ten()), facts);
        let names = Arc::new(ColumnNames::from_iter(["crp"]));
        let columns = vec![OwnedColumn::Double(vec![7007.25].into())];
        let x = made(
            "R8::Raven",
            &docs,
            1,
            names,
            columns,
            Arc::new(meta.finish()),
        )
        .unwrap();
        let (view, cache) = (OwnedView::new(&x), &mut RuleCache::new());
        let found = check_access(view, x.type_name(), &docs, cache, Options::default());
        assert_eq!(found.errors.len(), 1);
        let text = format!("{:?}", found.errors);
        assert_eq!(text.contains("7007.25"), !sensitive, "{text}");
    }
    // Two rows of one key and one name in a pivot.
    let same = expr("7007.25 + 0 * crp");
    assert_withheld(|x| {
        let arm = expr(r#""a""#);
        let x = of(x.assign(&[computed("crp", &same), computed("arm", &arm)], &[], &s));
        let call = Pivot {
            names_from: "arm",
            values_from: Some(&["dose"]),
            aggregates: None,
            by: Some(&["crp"]),
            separator: "_",
            max_columns: MAX_COLUMNS,
            memory_limit: MemoryLimit::Available,
            threads: 1,
        };
        x.pivot(&call, None, &s)
    });
}

/// A raven of the integers `id`, 1 and 2, and the factor `arm`, `sensitive` where
/// `sensitive`.
fn arms(levels: [&str; 2], sensitive: bool) -> Table {
    let levels: Box<[Box<str>]> = levels.map(Box::from).into();
    let ty = build::factor_of(levels.clone(), false, false).unwrap();
    let levels = levels.to_vec().into();
    let arm = FactorColumn::new(vec![1, 2].into(), levels, false).unwrap();
    let columns = vec![
        OwnedColumn::Integer(vec![1, 2].into()),
        OwnedColumn::Factor(arm),
    ];
    let mut meta = TableMetadata::builder(2);
    meta.push(None, ColumnFacts::default());
    let facts = ColumnFacts {
        sensitive,
        ..Default::default()
    };
    meta.push(Some(ty), facts);
    let names = Arc::new(ColumnNames::from_iter(["id", "arm"]));
    Table::new(2, names, columns, Arc::new(meta.finish())).unwrap()
}

/// The levels of a sensitive factor of a raven are withheld where two tables differ in
/// them, in whichever of the two the column is sensitive.
#[test]
fn a_bind_and_a_join_withhold_the_levels_of_a_raven() {
    for (first, second) in [(false, false), (true, false), (false, true)] {
        let tables = [arms(["zq1", "zq2"], first), arms(["zq1", "zq3"], second)];
        let e = Table::bind(&[&tables[0], &tables[1]], &Settings::default()).unwrap_err();
        for s in [&R8Syntax as &dyn Syntax, &RSyntax] {
            let text = e.diagnostic(s).render(s);
            assert_eq!(text.contains("zq"), !(first || second), "{text}");
        }
    }
    // A join whose rows may lack a value states the type before and after.
    for sensitive in [false, true] {
        let x = arms(["zq1", "zq2"], sensitive);
        let left = of(x.select(&["id"], &Settings::default()));
        let more = expr("id + 1");
        let left = of(left.assign(&[computed("id", &more)], &[], &Settings::default()));
        let call = Join::default().by(&["id"]);
        let (_, notes) = left.join(&x, &call, &Settings::default()).unwrap();
        let texts = notes.diagnostics(&RSyntax);
        let text: String = texts.iter().map(|d| d.render(&RSyntax)).collect();
        assert_eq!(text.contains("zq"), !sensitive, "{text}");
        assert!(text.contains("arm"), "{text}");
    }
}

/// A repeated level of a factor that a type declares `unique` and sensitive is refused
/// at its row, without the level, for stated and for open levels.
#[test]
fn a_repeated_level_of_a_sensitive_unique_factor_is_withheld() {
    let levels: Box<[Box<str>]> = ["zq1", "zq2"].map(Box::from).into();
    let stated = build::factor_of(levels.clone(), false, false).unwrap();
    let open = FieldType::FactorOpen {
        ordered: false,
        missing: false,
    };
    for ty in [stated, open] {
        for sensitive in [false, true] {
            let mut field = FieldDef::new(Name::new("arm").unwrap(), ty.clone());
            field.sensitive = sensitive;
            let mut column = ColumnDef::new(field);
            column.unique = true;
            let docs = snapshot([TableDef::new(Name::new("Arms").unwrap(), vec![column])]);
            let arm = FactorColumn::new(vec![1, 2].into(), levels.to_vec().into(), false);
            let columns = vec![OwnedColumn::Factor(arm.unwrap())];
            let names = Arc::new(ColumnNames::from_iter(["arm"]));
            let meta = Arc::new(TableMetadata::empty(1));
            let x = made("t::Arms", &docs, 2, names, columns, meta).unwrap();
            let s = Settings::default();
            for e in [x.take(&[1, 1], &s), Table::bind(&[&x, &x], &s)] {
                let e = e.unwrap_err();
                for s in [&R8Syntax as &dyn Syntax, &RSyntax] {
                    let text = e.diagnostic(s).render(s);
                    assert!(text.contains("not_unique"), "{text}");
                    assert_eq!(text.contains("zq"), !sensitive, "{text}");
                }
            }
        }
    }
}

/// The levels of a sensitive factor of a raven are withheld where a conversion states the
/// type that it replaces, and where a pivot refuses its fill.
#[test]
fn a_conversion_and_a_pivot_withhold_the_levels_of_a_raven() {
    let s = Settings::default();
    let levels = ["zq1", "zq2"].map(Box::from).into();
    let ty = build::factor_of(levels, false, true).unwrap();
    let id = FieldDef::new(
        Name::new("id").unwrap(),
        FieldType::Integer(Default::default()),
    );
    let arm = FieldDef::new(Name::new("arm").unwrap(), ty);
    let to = |sensitive: bool| {
        let arm = FieldDef {
            sensitive,
            ..arm.clone()
        };
        let columns = vec![ColumnDef::new(id.clone()), ColumnDef::new(arm)];
        let docs = snapshot([TableDef::new(Name::new("Arms").unwrap(), columns)]);
        let to = docs.table_type(&QualifiedName::parse("t::Arms").unwrap());
        to.unwrap()
    };
    let fill = OwnedColumn::Double(vec![1.5].into());
    for sensitive in [false, true] {
        let x = arms(["zq1", "zq2"], sensitive);
        let (_, notes) = x
            .convert(&to(sensitive), &ConvertOptions::default(), &s)
            .unwrap();
        let wide = of(x.assign(&[computed("name", &expr(r#""a""#))], &[], &s));
        let call = Pivot {
            names_from: "name",
            values_from: Some(&["arm"]),
            aggregates: None,
            by: Some(&["id"]),
            separator: "_",
            max_columns: MAX_COLUMNS,
            memory_limit: MemoryLimit::Available,
            threads: 1,
        };
        let e = wide.pivot(&call, Some(&fill), &s).unwrap_err();
        let texts = notes.diagnostics(&RSyntax);
        let stated: String = texts.iter().map(|d| d.render(&RSyntax)).collect();
        for text in [stated, e.diagnostic(&RSyntax).render(&RSyntax)] {
            assert_eq!(text.contains("zq"), !sensitive, "{text}");
        }
    }
}

/// The levels of a sensitive factor are withheld where a condition or an expression
/// compares it with a text that is none of them, where the host hides values, and in the
/// box of a notebook.
#[test]
fn a_comparison_withholds_the_levels_of_a_raven() {
    let s = Settings::default();
    for sensitive in [false, true] {
        let x = arms(["zq1", "zq2"], sensitive);
        let shown = x.layout(&LayoutOptions::default().distributions(true));
        let html = notebook_html(&shown);
        assert_eq!(html.contains("zq"), !sensitive, "{html}");
        for condition in [r#"arm == "b""#, r#""b" != arm"#, r#"arm in ["zq1", "b"]"#] {
            let condition = expr(condition);
            let refused = [
                x.filter(&condition, &s).unwrap_err(),
                x.assign(&[computed("is", &condition)], &[], &s)
                    .unwrap_err(),
            ];
            for e in refused {
                for syntax in [&R8Syntax as &dyn Syntax, &RSyntax] {
                    let text = e.diagnostic(syntax).render(syntax);
                    assert_eq!(text.contains("zq2"), !sensitive, "{text}");
                    let hidden = &ValuesHidden {
                        syntax,
                        hidden: true,
                    };
                    let text = e.diagnostic(hidden).render(hidden);
                    assert!(!text.contains("zq2") && text.contains("2 levels"), "{text}");
                }
            }
        }
    }
}

/// A key is sensitive in the result where it is in either table, with the column of its
/// original texts; a semi and an anti join hold no cell of `y` and leave the marks of `x`.
#[test]
fn a_key_is_sensitive_where_it_is_in_either_table() {
    let s = Settings::default();
    let plain = of(raven(&labs(false)).select(&["id", "crp"], &s));
    let secret = marked(&plain, &[("id", true)]).unwrap();
    let secret = of(secret.select(&["id"], &s));
    for how in How::ALL {
        for (x, y) in [(&plain, &secret), (&secret, &plain)] {
            let call = Join {
                how,
                ..Join::default().by(&["id"])
            };
            let made = of(x.join(y, &call, &s));
            let is_marked = !how.filters() || std::ptr::eq(x, &secret);
            let marks: &[&str] = if is_marked { &["id"] } else { &[] };
            assert_eq!(sensitive(&made), marks, "{how:?}");
            let none = of(made.filter(&expr("id > 5"), &s));
            assert_eq!(sensitive(&none), marks, "no rows, {how:?}");
        }
    }
    // The column of the original texts of the key.
    let id = expr(r#""a""#);
    let of_id = Statement {
        column: "id_text".to_string(),
        fact: Fact::Of,
        text: Some("id".to_string()),
    };
    let texts = of(plain.assign_with_facts(&[computed("id_text", &id)], &[of_id], &[], &s));
    let made = of(texts.join(&secret, &Join::default().by(&["id"]), &s));
    assert_eq!(sensitive(&made), ["id", "id_text"]);
}

/// A type that declares the key without the mark cannot state it, so the result is a
/// raven; a type that declares it sensitive is kept.
#[test]
fn a_join_that_marks_a_declared_key_gives_a_raven() {
    let s = Settings::default();
    for declared in [false, true] {
        let x = table(&labs(declared));
        let y = of(raven(&labs(true)).select(&["crp"], &s));
        let call = Join {
            how: How::Inner,
            relationship: Relationship::OneToOne,
            ..Join::default().by(&["crp"])
        };
        let (made, notes) = x.join(&y, &call, &s).unwrap();
        let said: Vec<String> = (notes.diagnostics(&R8Syntax).iter())
            .filter(|d| d.code == "type_changed")
            .map(|d| d.headline.clone())
            .collect();
        let why = "The result is a raven: the key `crp` is sensitive in `y`, and `t::Labs` does not declare it as sensitive.";
        assert_eq!(said, if declared { vec![] } else { vec![why] });
        let name = if declared { "t::Labs" } else { "R8::Raven" };
        assert_eq!(made.table_type().name().to_string(), name);
        assert_sensitive(&made, &["crp"]);
        // A semi and an anti join hold no cell of `y`.
        for how in [How::Semi, How::Anti] {
            let call = Join {
                how,
                ..Join::default().by(&["crp"])
            };
            let (made, notes) = x.join(&y, &call, &s).unwrap();
            let mut said = notes.diagnostics(&R8Syntax).into_iter();
            assert!(!said.any(|d| d.code == "type_changed"), "{how:?}");
            assert_eq!(made.table_type().name().to_string(), "t::Labs");
            assert_eq!(sensitive(&made).is_empty(), !declared, "{how:?}");
        }
    }
}

/// A conversion refuses a sensitive column that the type declares without the mark, and
/// the call that its suggestion gives makes the value; a type that declares the mark
/// takes the column with the mark and without it.
#[test]
fn a_conversion_refuses_a_sensitive_column_declared_without_the_mark() {
    let s = Settings::default();
    let options = ConvertOptions::default();
    let to = |docs: &Snapshot| {
        docs.table_type(&QualifiedName::parse("t::Labs").unwrap())
            .unwrap()
    };
    let (plain, secret) = (labs(false), labs(true));
    let x = raven(&secret);
    let e = x.convert(&to(&plain), &options, &s).unwrap_err();
    assert_eq!(e.code(), "sensitive_undeclared");
    assert_eq!(
        e.diagnostic(&R8Syntax).render(&R8Syntax),
        "`crp` is sensitive, and `t::Labs` does not declare it as sensitive. [sensitive_undeclared]\n    \
         Expected: a column that is not sensitive\n    \
         Received: a sensitive column\n  \
         Suggestion: declare `crp` in `t::Labs` as `field(double(), sensitive = true)`;\n              \
         convert(set(x, sensitive = {crp: false}), type = Labs) gives a `t::Labs` that shows the values of `crp`"
    );
    let text = e.diagnostic(&RSyntax).render(&RSyntax);
    let way = r#"r8convert(r8set(x, sensitive = c("crp" = FALSE)), type = Labs)"#;
    assert!(text.contains(way), "{text}");
    let shown = marked(&x, &[("crp", false)]).unwrap();
    assert_eq!(
        sensitive(&of(shown.convert(&to(&plain), &options, &s))),
        [""; 0]
    );
    for x in [&x, &shown] {
        assert_sensitive(&of(x.convert(&to(&secret), &options, &s)), &["crp"]);
    }
    // No row is left to show, and the mark is refused as it is with rows.
    let none = of(x.filter(&expr("id > 5"), &s));
    assert!(none.convert(&to(&plain), &options, &s).is_err());
}

/// A pivot refuses a sensitive names column, whose cells would be names, and the call that
/// its suggestion gives makes the table to pivot.
#[test]
fn a_pivot_refuses_names_from_a_sensitive_column() {
    let s = Settings::default();
    let call = Pivot {
        names_from: "arm",
        values_from: Some(&["id"]),
        aggregates: None,
        by: Some(&[]),
        separator: "_",
        max_columns: MAX_COLUMNS,
        memory_limit: MemoryLimit::Available,
        threads: 1,
    };
    let x = arms(["zq1", "zq2"], true);
    let e = x.pivot(&call, None, &s).unwrap_err();
    assert_eq!(e.code(), "pivot_names_sensitive");
    assert_eq!(
        e.diagnostic(&R8Syntax).render(&R8Syntax),
        "The names column `arm` is sensitive, and the pivot would show its values as the names of columns. [pivot_names_sensitive]\n    \
         Expected: a names column that is not sensitive\n    \
         Received: a sensitive column\n  \
         Suggestion: take the names from a column of codes in place of `arm`;\n              \
         set(x, sensitive = {arm: false}) gives a table to pivot that shows the values of `arm`"
    );
    let shown = marked(&x, &[("arm", false)]).unwrap();
    assert!(shown.pivot(&call, None, &s).is_ok());
}

/// A value calculated outside a table from a sensitive one is sensitive, as is each item of a
/// sensitive array, and a refusal states no value.
#[test]
fn a_value_calculated_from_a_sensitive_one_is_sensitive() {
    let ages = OwnedColumn::Integer(vec![41, 2_000_000_000].into());
    let ages = ArrayValue::array(ages).with_sensitive(true);
    let names = OwnedColumn::Character(["p01", "p02"].into_iter().map(Some).collect());
    let names = ArrayValue::array(names).with_sensitive(true);
    let open = ArrayValue::array(OwnedColumn::Integer(vec![1, 2].into()));
    let read = [("ages", &ages), ("names", &names), ("open", &open)];
    let calculate = |text: &str| {
        let e = parse(text, ExprPlace::Calculation, &NoSession).expect(text);
        let read: Vec<_> = read
            .iter()
            .copied()
            .filter(|(n, _)| text.contains(n))
            .collect();
        ArrayValue::calculate(&e, &read, &Settings::default())
    };
    for text in [
        "mean(ages)",
        "ages - mean(ages)",
        "ages / open",
        "any(ages, .x > 60)",
        "map(ages, .x - 1)",
        "filter(ages, .x > 60)",
        "concat(names, \".csv\")",
        "if mean(ages) > 60 { 1 } else { 2 }",
    ] {
        let (made, _) = calculate(text).expect(text);
        assert!(made.is_sensitive(), "{text}");
    }
    assert!(!calculate("open + 1").expect("a value").0.is_sensitive());
    let first = ages.item(0).expect("an item");
    assert!(first.is_sensitive() && !first.is_array());
    assert_eq!(ages.item(2), None);
    let refused = calculate("ages * 2").expect_err("too large");
    let shown = refused.to_string();
    assert!(
        !shown.contains("2,000") && !shown.contains("2000"),
        "{shown}"
    );
}

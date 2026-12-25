use super::*;

fn ty() -> QualifiedName {
    QualifiedName::parse("R8::Changes").unwrap()
}

fn lines(c: &Changes, options: &LayoutOptions) -> Vec<String> {
    text(c, &ty(), options).plain_lines()
}

fn col(
    table: Option<&str>,
    column: Option<&str>,
    to: Option<&str>,
    change: &str,
    ty: Option<&str>,
    ty_to: Option<&str>,
) -> ColumnChange {
    ColumnChange {
        table: table.map(str::to_string),
        column: column.map(str::to_string),
        to: to.map(str::to_string),
        change: change.to_string(),
        ty: ty.map(str::to_string),
        ty_to: ty_to.map(str::to_string),
    }
}

fn kept(name: &str, ty: &str) -> ColumnChange {
    col(
        Some("x"),
        Some(name),
        Some(name),
        "kept",
        Some(ty),
        Some(ty),
    )
}

fn added(name: &str, ty: &str) -> ColumnChange {
    col(None, None, Some(name), "added", None, Some(ty))
}

fn dropped(name: &str, ty: &str) -> ColumnChange {
    col(Some("x"), Some(name), None, "dropped", Some(ty), None)
}

/// ASCII signs in a grid without lines.
fn ascii() -> LayoutOptions {
    LayoutOptions {
        unicode: false,
        ..LayoutOptions::default()
    }
}

fn rule(table: Option<&str>, position: i64, id: Option<&str>, kept: bool) -> RuleKept {
    RuleKept {
        table: table.map(str::to_string),
        position,
        id: id.map(str::to_string),
        kept,
        id_to: if kept { id.map(str::to_string) } else { None },
        equal_to: None,
    }
}

const DOUBLE: &str = "double [-Inf, Inf], NaN, or NA";
const TEXT: &str = "character or NA";
const INTEGER: &str = "integer or NA";

fn set() -> Changes {
    Changes {
        call: "r8set(r, list(z = calc(sbp + 1), sbp = calc(sbp > 1, type = type_logical())))"
            .into(),
        rows: 3,
        rows_after: Some(3),
        columns: vec![
            kept("sex", TEXT),
            col(
                Some("x"),
                Some("sbp"),
                Some("sbp"),
                "retyped",
                Some(DOUBLE),
                Some("logical"),
            ),
            added("z", DOUBLE),
        ],
        ..Changes::default()
    }
}

/// The header breaks the call after its commas to the width, the rows that
/// do not change are written once, the count lists each change with the
/// columns kept last, and the grid lists the columns that change, each type
/// in short notation and `a -> b` where it changes.
#[test]
fn a_set_prints_its_call_rows_count_and_the_columns_that_change() {
    assert_eq!(
        lines(&set(), &LayoutOptions::default()),
        [
            "<R8::Changes> r8set(r, list(z = calc(sbp + 1), sbp = calc(sbp > 1,",
            "  type = type_logical())))",
            "rows: 3",
            "columns: 1 added, 1 retyped, 1 kept",
            "┌────────┬─────────┬──────────────────┐",
            "│ column │ change  │ type             │",
            "├────────┼─────────┼──────────────────┤",
            "│ sbp    │ retyped │ double → logical │",
            "│ z      │ added   │ double           │",
            "└────────┴─────────┴──────────────────┘",
        ]
    );
    // Without characters outside ASCII, the grid has no lines and the arrow
    // is `->`; the style `grid` draws the same grid.
    let want = [
        "<R8::Changes> r8set(r, list(z = calc(sbp + 1), sbp = calc(sbp > 1,",
        "  type = type_logical())))",
        "rows: 3",
        "columns: 1 added, 1 retyped, 1 kept",
        "  column  change   type",
        "  sbp     retyped  double -> logical",
        "  z       added    double",
    ];
    assert_eq!(lines(&set(), &ascii()), want);
    let grid = LayoutOptions {
        table_style: TableStyle::Grid,
        ..LayoutOptions::default()
    };
    let unicode: Vec<String> = lines(&set(), &grid)
        .into_iter()
        .map(|l| l.replace('\u{2192}', "->"))
        .collect();
    assert_eq!(unicode, want);
}

/// A retyped column whose short notations are equal writes its notations in
/// full, so that its row shows the change that it reports.
#[test]
fn a_retype_that_the_short_notation_hides_writes_the_full_notations() {
    let c = Changes {
        call: "r8set(x, list(sbp = calc(sbp / 7.5)))".into(),
        rows: 3,
        rows_after: Some(3),
        columns: vec![col(
            Some("x"),
            Some("sbp"),
            Some("sbp"),
            "retyped",
            Some("double [0, 300]"),
            Some("double or NA"),
        )],
        ..Changes::default()
    };
    assert_eq!(
        lines(&c, &ascii())[3..],
        [
            "  column  change   type",
            "  sbp     retyped  double [0, 300] -> double or NA",
        ]
    );
}

/// A retyped column whose levels are withheld, of as many levels after as
/// before, writes the number of its levels beside `retyped`.
#[test]
fn a_retype_between_withheld_levels_writes_their_number() {
    let f2 = Some("factor of 2 levels");
    let c = Changes {
        call: "r8set(x, list(arm = arm2))".into(),
        rows: 3,
        rows_after: Some(3),
        columns: vec![col(Some("x"), Some("arm"), Some("arm"), "retyped", f2, f2)],
        ..Changes::default()
    };
    assert_eq!(
        lines(&c, &ascii())[2..],
        [
            "columns: 1 retyped",
            "  column  change   type",
            "  arm     retyped  factor (2 levels)",
        ]
    );
}

/// A part without content writes no line: a call that changes no column has
/// no grid, and a value of no column no count; rows that change are written
/// `a -> b`, and rows that the dry run does not count `a -> unknown`.
#[test]
fn a_part_without_content_writes_no_line() {
    let filter = Changes {
        call: "r8filter(r, rule(sbp > 125))".into(),
        rows: 1500,
        rows_after: Some(2),
        columns: vec![kept("sex", TEXT), kept("sbp", DOUBLE)],
        ..Changes::default()
    };
    assert_eq!(
        lines(&filter, &ascii()),
        [
            "<R8::Changes> r8filter(r, rule(sbp > 125))",
            "rows: 1,500 -> 2",
            "columns: 2 kept",
        ]
    );
    let none = Changes {
        call: "r8summarize(r, list(), by = NULL)".into(),
        rows: 3,
        rows_after: None,
        ..Changes::default()
    };
    assert_eq!(
        lines(&none, &ascii()),
        [
            "<R8::Changes> r8summarize(r, list(), by = NULL)",
            "rows: 3 -> unknown",
        ]
    );
}

/// A selection writes one line for each `each()`, with its entry where the
/// value holds it, the columns that it selects, and those that it leaves
/// out with the argument that leaves each out.
#[test]
fn each_selection_writes_one_line() {
    let selection = |entry: Option<i64>, each: &str, column: &str, why: Option<&str>| Selection {
        entry,
        each: each.into(),
        column: column.into(),
        selected: why.is_none(),
        left_out: why.map(str::to_string),
    };
    let each = "each(base_type = \"double\")";
    let c = Changes {
        call: "r8summarize(r, calcs(n = n(), mean(each(base_type = \"double\")), max(each(\"age\"))), by = \"sex\")".into(),
        rows: 3,
        rows_after: None,
        columns: vec![
            kept("sex", TEXT),
            dropped("sbp", DOUBLE),
            dropped("age", INTEGER),
            added("n", INTEGER),
            added("sbp_mean", DOUBLE),
            added("age_max", INTEGER),
        ],
        selections: vec![
            selection(Some(2), each, "sex", Some("key")),
            selection(Some(2), each, "sbp", None),
            selection(Some(2), each, "age", Some("base_type")),
            selection(Some(3), "each(\"age\")", "age", None),
            selection(Some(4), "each(\"none\")", "sex", Some("key")),
        ],
        ..Changes::default()
    };
    assert_eq!(
        lines(
            &c,
            &LayoutOptions {
                width: 100,
                ..ascii()
            }
        ),
        [
            "<R8::Changes> r8summarize(r, calcs(n = n(), mean(each(base_type = \"double\")), max(each(\"age\"))),",
            "  by = \"sex\")",
            "rows: 3 -> unknown",
            "columns: 3 added, 2 dropped, 1 kept",
            "  column    change   type",
            "  sbp       dropped  double",
            "  age       dropped  integer",
            "  n         added    integer",
            "  sbp_mean  added    double",
            "  age_max   added    integer",
            "entry 2, each(base_type = \"double\"): selects sbp; leaves out sex (key), age (base_type)",
            "entry 3, each(\"age\"): selects age",
            "entry 4, each(\"none\"): selects no column; leaves out sex (key)",
        ]
    );
    // A selection of `r8select()` has no entry.
    let select = Changes {
        call: "r8select(r, each(base_type = \"double\"))".into(),
        rows: 3,
        rows_after: Some(3),
        columns: vec![dropped("sex", TEXT), kept("sbp", DOUBLE)],
        selections: vec![
            selection(None, each, "sex", Some("base_type")),
            selection(None, each, "sbp", None),
        ],
        ..Changes::default()
    };
    assert_eq!(
        lines(&select, &ascii())[2..],
        [
            "columns: 1 dropped, 1 kept",
            "  column  change   type",
            "  sex     dropped  character",
            "each(base_type = \"double\"): selects sbp; leaves out sex (base_type)",
        ]
    );
}

/// Each fact that a call changes writes a line, its values quoted and a
/// missing one `none`.
#[test]
fn each_fact_that_changes_writes_one_line() {
    let fact = |column: &str, fact: &str, from: Option<&str>, to: Option<&str>| FactChange {
        column: column.into(),
        fact: fact.into(),
        from: from.map(str::to_string),
        to: to.map(str::to_string),
    };
    let c = Changes {
        call: "r8set(r, list(sbp = calc(sbp / 10)), unit = c(dbp = \"mm[Hg]\"))".into(),
        rows: 2,
        rows_after: Some(2),
        columns: vec![
            col(
                Some("x"),
                Some("sbp"),
                Some("sbp"),
                "replaced",
                Some(DOUBLE),
                Some(DOUBLE),
            ),
            kept("dbp", DOUBLE),
        ],
        facts: vec![
            fact("sbp", "unit", Some("mm[Hg]"), None),
            fact("sbp", "description", Some("Systolic \"pressure\""), None),
            fact("dbp", "unit", None, Some("mm[Hg]")),
        ],
        ..Changes::default()
    };
    assert_eq!(
        lines(&c, &ascii())[5..],
        [
            "unit of sbp: \"mm[Hg]\" -> none",
            "description of sbp: \"Systolic \\\"pressure\\\"\" -> none",
            "unit of dbp: none -> \"mm[Hg]\"",
        ]
    );
}

fn join() -> Changes {
    Changes {
        call: "r8join(x, y, by = \"id\", by_y = \"pid\", suffix_y = \"_y\")".into(),
        rows: 4,
        rows_after: Some(5),
        columns: vec![
            kept("id", INTEGER),
            kept("v", DOUBLE),
            col(
                Some("y"),
                Some("pid"),
                Some("id"),
                "merged",
                Some(DOUBLE),
                Some(INTEGER),
            ),
            col(
                Some("y"),
                Some("v"),
                Some("v_y"),
                "renamed",
                Some(DOUBLE),
                Some(DOUBLE),
            ),
            col(
                Some("y"),
                Some("w"),
                Some("w"),
                "kept",
                Some(TEXT),
                Some(TEXT),
            ),
        ],
        filter: None,
        join: Some(JoinPart {
            keys: vec![JoinKey {
                x: "id".into(),
                y: "pid".into(),
                type_x: INTEGER.into(),
                type_y: DOUBLE.into(),
            }],
            by_default: false,
            rows_y: 1,
            x_unmatched: 1,
            x_several: 1,
            y_unmatched: 0,
            y_several: 1,
            relationship_found: "many_to_many".into(),
            result_type: "R8::Raven".into(),
            rules: vec![
                rule(Some("x"), 1, Some("POS"), true),
                rule(Some("x"), 2, None, true),
                RuleKept {
                    id_to: Some("POS_2".into()),
                    ..rule(Some("y"), 1, Some("POS"), true)
                },
                RuleKept {
                    equal_to: Some(2),
                    ..rule(Some("y"), 2, None, true)
                },
                rule(Some("y"), 3, Some("Q"), false),
            ],
            ordered: None,
        }),
        ..Changes::default()
    }
}

/// The dry run of an as-of join states its match under the keys, with its
/// greatest distance, and the rows of a missing ordered value under the
/// matches; none writes no such line.
#[test]
fn an_ordered_join_states_its_match_and_its_rows_of_a_missing_value() {
    let mut c = join();
    let j = c.join.as_mut().unwrap();
    j.rules = Vec::new();
    j.ordered = Some(OrderedPart {
        condition: "visit_date >= lab_date".into(),
        max_distance: None,
        x_missing: 1,
        y_missing: 2,
    });
    let text = lines(&c, &LayoutOptions::default());
    let at = |line: &str| text.iter().position(|l| l == line);
    let (keys, matched) = (
        at("keys: id (integer) = pid (double)").unwrap(),
        at("match: visit_date >= lab_date").unwrap(),
    );
    assert_eq!(matched, keys + 1);
    let missing = at("missing: 1 row of x and 2 rows of y hold a missing ordered value");
    assert_eq!(
        missing,
        at("y: 0 of 1 row unmatched, 1 matched more than once").map(|y| y + 1)
    );
    j_without_missing(&mut c);
    let o = c.join.as_mut().unwrap().ordered.as_mut().unwrap();
    o.max_distance = Some("30 days".into());
    let text = lines(&c, &LayoutOptions::default());
    assert!(text.iter().all(|l| !l.starts_with("missing:")));
    assert!(text.contains(&"match: visit_date >= lab_date, within 30 days".to_string()));
}

/// `c` with no row of a missing ordered value.
fn j_without_missing(c: &mut Changes) {
    let o = c.join.as_mut().unwrap().ordered.as_mut().unwrap();
    o.x_missing = 0;
    o.y_missing = 0;
}

/// A join lists every column of `y` with its table, its keys with their
/// types where they differ, the matches of the rows of each table, its
/// relationship and result's type, and the rules that it keeps and leaves.
#[test]
fn a_join_lists_the_columns_of_y_its_keys_matches_and_rules() {
    assert_eq!(
        lines(&join(), &LayoutOptions::default()),
        [
            "<R8::Changes> r8join(x, y, by = \"id\", by_y = \"pid\", suffix_y = \"_y\")",
            "rows: 4 → 5",
            "columns: 1 renamed, 1 merged, 3 kept",
            "┌───────┬──────────┬─────────┬──────────────────┐",
            "│ table │ column   │ change  │ type             │",
            "├───────┼──────────┼─────────┼──────────────────┤",
            "│ y     │ pid → id │ merged  │ double → integer │",
            "│ y     │ v → v_y  │ renamed │ double           │",
            "│ y     │ w        │ kept    │ character        │",
            "└───────┴──────────┴─────────┴──────────────────┘",
            "keys: id (integer) = pid (double)",
            "x: 1 of 4 rows unmatched, 1 matched more than once",
            "y: 0 of 1 row unmatched, 1 matched more than once",
            "relationship: many_to_many; result type: R8::Raven",
            "rules kept: POS of x, rule 2 of x, POS of y as POS_2, rule 2 of y as rule 2 of x",
            "rules left: Q of y",
        ]
    );
    // Keys of one name and one type, taken by default; no rule writes no line.
    let mut shared = join();
    let j = shared.join.as_mut().unwrap();
    j.keys = vec![JoinKey {
        x: "id".into(),
        y: "id".into(),
        type_x: INTEGER.into(),
        type_y: INTEGER.into(),
    }];
    j.by_default = true;
    j.rules.clear();
    assert_eq!(
        lines(&shared, &ascii())[7..],
        [
            "keys: id (by default)",
            "x: 1 of 4 rows unmatched, 1 matched more than once",
            "y: 0 of 1 row unmatched, 1 matched more than once",
            "relationship: many_to_many; result type: R8::Raven",
        ]
    );
}

/// An unpivot writes the levels of its names column and its rules; a pivot
/// its id columns, its names, its cells, and its rules.
#[test]
fn an_unpivot_and_a_pivot_write_their_parts() {
    let unpivot = Changes {
        call: "r8unpivot(bp, c(\"sbp_v1\", \"sbp_v2\"), drop_missing = TRUE)".into(),
        rows: 2,
        rows_after: Some(3),
        columns: vec![
            kept("id", INTEGER),
            col(
                Some("x"),
                Some("sbp_v1"),
                Some("value"),
                "stacked",
                Some(DOUBLE),
                Some("double [-Inf, Inf] or NaN"),
            ),
            col(
                Some("x"),
                Some("sbp_v2"),
                Some("value"),
                "stacked",
                Some(DOUBLE),
                Some("double [-Inf, Inf] or NaN"),
            ),
            added("name", "factor {\"sbp_v1\", \"sbp_v2\"}"),
            added("value", "double [-Inf, Inf] or NaN"),
        ],
        unpivot: Some(UnpivotPart {
            levels: vec!["sbp_v1".into(), "sbp_v2".into()],
            rules: vec![rule(None, 1, Some("R"), false)],
        }),
        ..Changes::default()
    };
    assert_eq!(
        lines(&unpivot, &ascii())[1..],
        [
            "rows: 2 -> 3",
            "columns: 2 added, 2 stacked, 1 kept",
            "  column           change   type",
            "  sbp_v1 -> value  stacked  double",
            "  sbp_v2 -> value  stacked  double",
            "  name             added    factor (2 levels)",
            "  value            added    double",
            "levels: \"sbp_v1\", \"sbp_v2\"",
            "rules left: R",
        ]
    );
    let pivot = Changes {
        call: "r8pivot(labs, \"test\", values_from = \"value\")".into(),
        rows: 3,
        rows_after: Some(2),
        columns: vec![
            kept("id", INTEGER),
            col(Some("x"), Some("test"), None, "names", Some(TEXT), None),
            col(Some("x"), Some("value"), None, "spread", Some(DOUBLE), None),
            added("a", DOUBLE),
            added("b", DOUBLE),
        ],
        pivot: Some(PivotPart {
            names: vec!["a".into(), "b".into()],
            cells: 4.0,
            cells_absent: 1.0,
            by_default: true,
            rules: vec![rule(None, 1, Some("POS"), true)],
        }),
        ..Changes::default()
    };
    assert_eq!(
        lines(&pivot, &ascii())[1..],
        [
            "rows: 3 -> 2",
            "columns: 2 added, 1 names, 1 spread, 1 kept",
            "  column  change  type",
            "  test    names   character",
            "  value   spread  double",
            "  a       added   double",
            "  b       added   double",
            "id columns: id (by default)",
            "names: \"a\", \"b\"",
            "cells: 4, 1 absent",
            "rules kept: POS",
        ]
    );
}

/// The grid and the lines below it are cut to the width, and the call is
/// broken after its commas.
#[test]
fn lines_are_cut_to_the_width() {
    let mut c = set();
    c.columns[1].column = Some("a_long_name_of_the_systolic_pressure".into());
    c.selections = vec![Selection {
        entry: None,
        each: "each(base_type = \"double\")".into(),
        column: "a_long_name_of_the_systolic_pressure".into(),
        selected: true,
        left_out: None,
    }];
    let narrow = LayoutOptions {
        width: 40,
        ..LayoutOptions::default()
    };
    let got = lines(&c, &narrow);
    assert_eq!(
        got,
        [
            "<R8::Changes> r8set(r,",
            "  list(z = calc(sbp + 1),",
            "  sbp = calc(sbp > 1,",
            "  type = type_logical())))",
            "rows: 3",
            "columns: 1 added, 1 retyped, 1 kept",
            "┌──────────────┬─────────┬─────────────┐",
            "│ column       │ change  │ type        │",
            "├──────────────┼─────────┼─────────────┤",
            "│ a_long_name… │ retyped │ double → l… │",
            "│ z            │ added   │ double      │",
            "└──────────────┴─────────┴─────────────┘",
            "each(base_type = \"double\"): selects a_l…",
        ]
    );
    for l in &got {
        assert!(display_width(l) <= 40, "{l}");
    }
}

/// A grid of more than [`ALL_ROWS`] columns shows the first and the last
/// [`END_ROWS`], and counts the others.
#[test]
fn a_grid_of_many_columns_shows_its_ends() {
    let mut columns = vec![kept("c1", INTEGER)];
    columns.extend((2..=20).map(|i| dropped(&format!("c{i}"), INTEGER)));
    let c = Changes {
        call: "r8select(w, \"c1\")".into(),
        rows: 1,
        rows_after: Some(1),
        columns,
        ..Changes::default()
    };
    let got = lines(&c, &ascii());
    assert_eq!(got.len(), 3 + 1 + 5 + 1 + 5);
    assert_eq!(got[2], "columns: 19 dropped, 1 kept");
    assert_eq!(got[8], "  c6      dropped  integer");
    assert_eq!(got[9], "  ... 9 columns not shown");
    assert_eq!(got[10], "  c16     dropped  integer");
    let boxed = lines(&c, &LayoutOptions::default());
    assert_eq!(boxed[11], "│ …      │ …       │ …       │");
    assert_eq!(boxed.last().unwrap(), "9 columns not shown");
}

#[test]
fn a_filter_states_the_rows_it_leaves_out_for_a_missing_condition() {
    let filter = |count, columns: &[&str]| Changes {
        rows: 1_344,
        rows_after: Some(242),
        filter: Some(MissingRows {
            count,
            columns: columns.iter().map(|c| (c.to_string(), 0)).collect(),
        }),
        ..set()
    };
    assert_eq!(
        lines(&filter(2, &["bill_len"]), &ascii())[2],
        "rows: 1,344 -> 242 (2 left out because `bill_len` is missing in them)"
    );
    assert_eq!(
        lines(&filter(1, &["a", "b"]), &ascii())[2],
        "rows: 1,344 -> 242 (1 left out because `a` or `b` is missing in it)"
    );
}

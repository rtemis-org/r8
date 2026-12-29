//! The factors of the Parquet files of arrow, pandas, Polars, and pyarrow, and of files whose
//! lists of levels do not hold every cell.

use std::path::{Path, PathBuf};

use rtemis_r8::ir::build::factor_of;
use rtemis_r8::ir::{ColumnDef, FieldDef, FieldType, Logic, TableDef, TypeDef};
use rtemis_r8::memory::MemoryLimit;
use rtemis_r8::name::{Name, QualifiedName};
use rtemis_r8::problem::{Neutral, R8Syntax, RSyntax, ValuesHidden};
use rtemis_r8::registry::Registry;
use rtemis_r8::table::owned::{Notes, OwnedColumn, Settings, Table, TableType};

use super::*;
use crate::arguments::InferTypes;
use crate::arrow_schema::VALUE;
use crate::parquet::{Column, TextCells, write_groups};
use crate::{ReadTableOptions, Scalar, read_table, read_table_start};

const STAGE: [&str; 4] = ["low", "mid", "high", "none"];

fn fixture(name: &str) -> PathBuf {
    let of = env!("CARGO_MANIFEST_DIR");
    format!("{of}/tests/fixtures/factors_{name}.parquet").into()
}

fn options() -> ReadTableOptions {
    ReadTableOptions::default()
}

fn read_as(path: &Path, ty: Option<&TableType>, o: &ReadTableOptions) -> (Table, Notes) {
    read_table(path, ty, o, &Settings::default()).unwrap()
}

fn read(path: &Path) -> (Table, Notes) {
    read_as(path, None, &options())
}

/// The column `name`: an ordered or an unordered factor of its levels, or its type.
fn kind(x: &Table, name: &str) -> String {
    let k = x.names().iter().position(|n| n == name).unwrap();
    match &x.columns()[k] {
        OwnedColumn::Factor(f) => {
            let levels: Vec<&str> = f.levels().iter().map(|l| &**l).collect();
            levels.join(if f.is_ordered() { " < " } else { ", " })
        }
        other => format!("({})", other.kind().base_type()),
    }
}

/// The messages of a read of `path`, without the name of the file.
fn said(path: &Path, notes: &Notes, s: &dyn Syntax) -> Vec<String> {
    let label = format!("`{}`: ", path.display());
    let of = |w: &rtemis_r8::table::owned::Worded| w.diagnostic(s).headline.replace(&label, "");
    notes.worded.iter().map(of).collect()
}

/// A Parquet file of the columns `site`, marked as an ordered factor, and `arm`, as an
/// unordered one, in groups of `of_group` rows, which its drop removes.
struct Written(PathBuf);

struct Cells(Vec<Option<String>>);

impl TextCells for Cells {
    fn text(&self, i: usize) -> Option<&str> {
        self.0[i].as_deref()
    }
}

impl Written {
    fn new(name: &str, key: &str, cells: Vec<Option<String>>, of_group: usize) -> Written {
        let path = format!("r8-factors-{name}-{}.parquet", std::process::id());
        let path = std::env::temp_dir().join(path);
        let (rows, cells) = (cells.len(), Cells(cells));
        let columns = [Column::Text(&cells), Column::Text(&cells)];
        let to = std::fs::File::create(&path).unwrap();
        let keys = [("ARROW:schema", key)];
        write_groups(to, &["site", "arm"], &columns, rows, &keys, of_group).unwrap();
        Written(path)
    }

    fn of(name: &str, key: &str, cells: &[&str], of_group: usize) -> Written {
        let cells = cells.iter().map(|t| (!t.is_empty()).then(|| t.to_string()));
        Written::new(name, key, cells.collect(), of_group)
    }
}

impl Drop for Written {
    fn drop(&mut self) {
        let _ = std::fs::remove_file(&self.0);
    }
}

fn condition(text: &str) -> Logic {
    use rtemis_r8::rules::{ExprPlace, NoSession, parse};
    parse(text, ExprPlace::Filter, &NoSession).unwrap()
}

/// Every read of a part of the file gives the kinds and the levels of the whole read: some
/// columns, some rows, none of them, and the start of the file.
fn parts_are_the_whole(path: &Path, conditions: &[&str]) {
    let (whole, _) = read(path);
    let names: Vec<&str> = whole.names().iter().collect();
    let kinds = |x: &Table| -> Vec<String> { x.names().iter().map(|n| kind(x, n)).collect() };
    let start = read_table_start(path, &options(), 1024).unwrap();
    assert_eq!(kinds(&start.table), kinds(&whole), "the start");
    for name in &names {
        let (one, _) = read_as(path, None, &options().columns([*name]));
        let of = whole.select(&[name], &Settings::default()).unwrap().0;
        assert_eq!(one.columns(), of.columns(), "{name}");
    }
    for text in conditions {
        let rule = condition(text);
        let of = whole.filter(&rule, &Settings::default()).unwrap().0;
        let (some, _) = read_as(path, None, &options().filter(rule.clone()));
        assert_eq!(some.columns(), of.columns(), "{text}");
        assert_eq!(kinds(&some), kinds(&whole), "{text}");
        for name in &names {
            let o = options().columns([*name]).filter(rule.clone());
            let of = of.select(&[name], &Settings::default()).unwrap().0;
            assert_eq!(
                read_as(path, None, &o).0.columns(),
                of.columns(),
                "{text}: {name}"
            );
        }
    }
}

const CONDITIONS: [&str; 7] = [
    "stage > \"low\"",
    "stage <= \"mid\"",
    "stage == \"high\"",
    "stage != \"low\"",
    "stage in [\"mid\", \"none\"]",
    "stage == \"none\"",
    "id > 2 && arm == \"b\"",
];

/// The factors of R's arrow, pandas, and Polars have the levels that they were written with,
/// `none` and `z`, which no cell has, included, and their ordered flags.
#[test]
fn the_factors_of_other_writers_are_factors() {
    for (writer, arm) in [
        ("arrow", "b, a, z"),
        ("pandas", "b, a, z"),
        ("polars", "b, a, c"),
    ] {
        // Polars writes its file with zstd.
        if writer == "polars" && !cfg!(feature = "parquet-zstd") {
            continue;
        }
        let path = fixture(writer);
        let (x, notes) = read(&path);
        assert_eq!(kind(&x, "stage"), STAGE.join(" < "), "{writer}");
        assert_eq!(kind(&x, "arm"), arm, "{writer}");
        let said = said(&path, &notes, &RSyntax);
        let order = "`stage` is an ordered factor: \"low\" < \"mid\" < \"high\" < \"none\".";
        assert_eq!(said[0], order, "{writer}");
        assert_eq!(notes.worded[0].diagnostic(&RSyntax).code, "levels_of_file");
        parts_are_the_whole(&path, &CONDITIONS);
    }
    let (x, _) = read(&fixture("pandas"));
    assert_eq!(kind(&x, "note"), "(character)");
}

/// Row groups whose lists differ give the levels of an unordered factor in the order in which
/// the file first holds them, also where a condition leaves the row group out that holds a
/// level alone, and leave an ordered one a text.
#[test]
fn row_groups_that_list_the_levels_differently_give_one_list() {
    let path = fixture("groups");
    let (x, notes) = read(&path);
    assert_eq!(kind(&x, "stage"), STAGE.join(" < "));
    assert_eq!(kind(&x, "arm"), "b, a, c, d");
    assert_eq!(kind(&x, "grade"), "(character)");
    let expected = [
        "`stage` is an ordered factor: \"low\" < \"mid\" < \"high\" < \"none\".",
        "`grade` was read as text. It was written as an ordered factor, but parts of the file list its levels differently: \"low\" < \"high\" and \"mid\" < \"low\", so the file states no one order. `r8set_types(x, types = list(grade = type_factor(levels, ordered = TRUE)))` makes it an ordered factor, in the order of the levels that you give in `levels`.",
        "The levels of `arm` are in the order in which they first appear in the file, since parts of the file list them in different orders or list other levels. No cell is changed. To choose another order, call `r8set_levels(x, column = \"arm\", levels = levels)` with the levels of `arm` in that order.",
    ];
    assert_eq!(said(&path, &notes, &RSyntax), expected);
    parts_are_the_whole(&path, &CONDITIONS);
    parts_are_the_whole(
        &path,
        &["id == 5", "id == 1", "id > 9", "grade == \"high\""],
    );
}

/// A file that lists no levels, or lists them for no row, gives texts, with the reason. The
/// call is written as the host writes it.
#[test]
fn a_factor_without_a_list_of_levels_is_a_text() {
    let path = fixture("plain");
    let (x, notes) = read(&path);
    assert_eq!(
        (kind(&x, "site"), kind(&x, "stage")),
        ("(character)".into(), "(character)".into())
    );
    let line = "`site` and `stage` were read as text. They were written as factors, but the file does not hold their lists of levels.";
    let call = " `r8set_levels(x, column = \"site\", levels = levels)` makes `site` a factor of the levels that you give in `levels`.";
    assert_eq!(said(&path, &notes, &RSyntax), [format!("{line}{call}")]);
    let line = line.replace("factors", "categorical columns");
    let call = " `set_levels(x, column = site, levels = levels)` makes `site` a categorical column of the levels that you give in `levels`.";
    assert_eq!(said(&path, &notes, &R8Syntax), [format!("{line}{call}")]);
    parts_are_the_whole(&path, &["site == \"a\""]);
    let path = fixture("no_rows");
    let (x, notes) = read(&path);
    assert_eq!((x.rows(), kind(&x, "site")), (0, "(character)".into()));
    let line = "`site` and `stage` were read as text. They were written as factors, but the file has no rows and does not hold their levels.";
    assert_eq!(said(&path, &notes, &RSyntax), [line]);
}

/// A writer that gives up its list within a row group stores the later cells as texts: the
/// column is a factor where the list holds each of them, and a text where one is another,
/// whatever part of the file is read.
#[test]
fn a_list_that_the_writer_gave_up_is_held_against_every_cell() {
    let long = |c: &str| Some(c.repeat(600_000));
    let cells = |last: &str| {
        let mut cells = vec![Some("s".to_string()), long("y"), long("x"), None];
        cells.resize(3000, Some("s".to_string()));
        cells.push(Some(last.to_string()));
        cells
    };
    let rules = [
        "site == \"s\"",
        "arm != \"s\"",
        "site == \"nowhere\" && arm == \"s\"",
    ];
    let listed = Written::new("listed", VALUE, cells("s"), 5000);
    let (x, notes) = read(&listed.0);
    let levels = ["s".to_string(), long("y").unwrap(), long("x").unwrap()];
    assert_eq!(kind(&x, "site"), levels.join(" < "));
    assert_eq!(said(&listed.0, &notes, &RSyntax).len(), 1);
    // A comparison with a text that is no level is refused.
    parts_are_the_whole(&listed.0, &rules[..2]);
    let partly = Written::new("partly", VALUE, cells("other"), 5000);
    let (x, _) = read(&partly.0);
    assert_eq!(
        (kind(&x, "site"), kind(&x, "arm")),
        ("(character)".into(), "(character)".into())
    );
    parts_are_the_whole(&partly.0, &rules);
}

/// A key that is damaged, or that names other columns, marks none.
#[test]
fn a_damaged_or_a_foreign_key_gives_texts() {
    let cut = &VALUE[..200];
    for key in ["", "no key", cut] {
        let of = Written::of("damaged", key, &["b", "a", "b"], 5);
        let (x, notes) = read(&of.0);
        assert_eq!(kind(&x, "site"), "(character)", "{key}");
        assert!(notes.is_empty(), "{key}");
    }
    // The key names `id`, which the file lacks, before the two columns that it has.
    let of = Written::of("foreign", VALUE, &["b", "", "a", "b"], 5);
    let (x, _) = read(&of.0);
    assert_eq!(
        (kind(&x, "site"), kind(&x, "arm")),
        ("b < a".into(), "b, a".into())
    );
}

/// A table type `t::Labs` of the column `stage`.
fn typed(stage: FieldType) -> TableType {
    typed_as(stage, false)
}

/// [`typed()`], with the column `sensitive` or not.
fn typed_as(stage: FieldType, sensitive: bool) -> TableType {
    let mut field = FieldDef::new(
        Name::new("stage").unwrap(),
        rtemis_r8::ir::build::with_missing(stage, true),
    );
    field.sensitive = sensitive;
    let def = TypeDef::from(TableDef {
        name: Name::new("Labs").unwrap(),
        description: Default::default(),
        version: 1,
        columns: vec![ColumnDef::new(field)],
        open: true,
        rules: Vec::new(),
        extensions: Default::default(),
    });
    let registry = Registry::new();
    let of = Name::new("t").unwrap();
    registry.declare_type(&of, def).unwrap();
    let name = QualifiedName::parse("t::Labs").unwrap();
    registry.table_type(&name).unwrap()
}

/// The arguments of the call decide over the file: `"none"` reads texts without a message, a
/// declared factor has its own levels, and an open one those of the file.
#[test]
fn the_call_decides_over_the_file() {
    let path = fixture("arrow");
    let (x, notes) = read_as(&path, None, &options().infer_types(InferTypes::None));
    assert_eq!(
        (kind(&x, "stage"), kind(&x, "arm")),
        ("(character)".into(), "(character)".into())
    );
    assert!(notes.is_empty());
    let (x, notes) = read_as(&path, None, &options().infer_types(InferTypes::Smart));
    assert_eq!(
        (kind(&x, "stage"), kind(&x, "arm")),
        (STAGE.join(" < "), "b, a, z".into())
    );
    assert!(said(&path, &notes, &Neutral)[1].ends_with("categorical: `stage` and `arm`."));
    // A text that the call reads as another names the level so.
    let recoded = options().infer_types(InferTypes::Smart).recode_in(
        "stage",
        [
            ("mid", Scalar::Text("middle".into())),
            ("none", Scalar::Text("low".into())),
        ],
    );
    assert_eq!(
        kind(&read_as(&path, None, &recoded).0, "stage"),
        "low < middle < high"
    );
    // A text that reads as another level joins it, and its own level goes.
    let merged = options()
        .infer_types(InferTypes::Smart)
        .recode_in("stage", [("mid", Scalar::Text("low".into()))]);
    let (x, _) = read_as(&path, None, &merged);
    assert_eq!(kind(&x, "stage"), "low < high < none");
    let missing = options().missing_strings_in("arm", ["a"]);
    let (x, _) = read_as(&path, None, &missing);
    assert_eq!(kind(&x, "arm"), "b, a, z");

    let factor = |levels: &[&str], ordered| {
        factor_of(
            levels.iter().map(|l| Box::from(*l)).collect(),
            ordered,
            false,
        )
        .unwrap()
    };
    let unordered = typed(factor(&["high", "low", "mid"], false));
    assert_eq!(
        kind(&read_as(&path, Some(&unordered), &options()).0, "stage"),
        "high, low, mid"
    );
    let same = typed(factor(&["low", "mid", "high", "highest"], true));
    assert_eq!(
        kind(&read_as(&path, Some(&same), &options()).0, "stage"),
        "low < mid < high < highest"
    );
    let open = typed(FieldType::FactorOpen {
        ordered: true,
        missing: false,
    });
    assert_eq!(
        kind(&read_as(&path, Some(&open), &options()).0, "stage"),
        STAGE.join(" < ")
    );
    let turned = typed(factor(&["high", "mid", "low"], true));
    let refused = read_table(&path, Some(&turned), &options(), &Settings::default()).unwrap_err();
    let refused = refused.diagnostic(&RSyntax);
    assert_eq!(refused.code, "levels_reversed");
    assert_eq!(
        refused.headline,
        "`type` must list the levels of `stage` in the order in which the file lists them, \"low\" < \"mid\" < \"high\" < \"none\", not \"high\" < \"mid\" < \"low\"."
    );
}

/// Many levels are listed in part, many ordered factors are counted, and a syntax that hides
/// values states no level.
#[test]
fn the_lines_are_short_and_hide_values() {
    let levels: Vec<String> = (1..=1200).map(|k| format!("l{k}")).collect();
    let note = StatedLevels {
        levels,
        is_ordered: true,
        differ: false,
    };
    let note = note.note(&ColumnSpec::new(Kind::Infer)).unwrap();
    let header: Vec<String> = (1..=10).map(|k| format!("c{k}")).collect();
    let notes: Vec<(usize, FactorNote)> = (0..10).map(|k| (k, note.clone())).collect();
    let lines = factor_sentences(&header, &notes, &Neutral);
    assert_eq!(lines.len(), 9);
    assert_eq!(
        lines[0],
        "`c1` is an ordered factor of 1,200 levels: \"l1\" < \"l2\" < \"l3\" < \"l4\" < \"l5\" < \"l6\" < ... < \"l1200\"."
    );
    assert_eq!(
        lines[8],
        "`c9` and `c10` are ordered factors too, by the order of their levels."
    );
    let hidden = ValuesHidden {
        syntax: &Neutral,
        hidden: true,
    };
    assert_eq!(
        factor_sentences(&header, &notes[..1], &hidden),
        ["`c1` is an ordered factor of 1,200 levels."]
    );
}

/// No message states a level of a column that the type declares `sensitive`: that of an
/// ordered factor states their number, and the refusal of a turned order none of them.
#[test]
fn the_levels_of_a_sensitive_column_are_in_no_message() {
    let path = fixture("arrow");
    let open = FieldType::FactorOpen {
        ordered: true,
        missing: false,
    };
    let (x, notes) = read_as(&path, Some(&typed_as(open, true)), &options());
    assert_eq!(kind(&x, "stage"), STAGE.join(" < "));
    let line = "`stage` is an ordered factor of 4 levels.";
    assert!(said(&path, &notes, &RSyntax).contains(&line.to_string()));

    let levels = ["high", "mid", "low"].map(Box::from).to_vec();
    let turned = typed_as(factor_of(levels.into(), true, false).unwrap(), true);
    let refused = read_table(&path, Some(&turned), &options(), &Settings::default()).unwrap_err();
    assert_eq!(refused.code(), "levels_reversed");
    let text = format!("{refused:#}");
    assert!(
        text.contains("in the order in which the file lists them. ["),
        "{text}"
    );
    assert!(text.contains("another order of 3 levels"), "{text}");
    for level in STAGE {
        assert!(!text.contains(&format!("\"{level}\"")), "{text}");
    }
}

/// The memory of each list of levels is admitted before the list is read, also where the read
/// takes no cell of its row group.
#[test]
fn the_lists_of_levels_are_admitted_by_the_memory_limit() {
    let long = "x".repeat(100_000);
    let of = Written::of("memory", VALUE, &["a", "b", &long, "a"], 2);
    let file = crate::parquet::Parquet::open(of.0.to_str().unwrap()).unwrap();
    let mut asked = Vec::new();
    let levels = file.levels(0, false, &mut |bytes| {
        asked.push(bytes);
        Ok(())
    });
    assert_eq!(levels.unwrap().unwrap().levels.len(), 3);
    // Before each list is read, and before it is split.
    assert_eq!(asked.len(), 4);
    assert!(asked[1] < 1000 && asked[2] > 100_000 && asked[3] > 300_000);

    let levels = [long.as_str(), "b", "a"].map(Box::from).to_vec();
    let mut site = typed(factor_of(levels.into(), true, false).unwrap())
        .def()
        .clone();
    site.columns[0].field.name = Name::new("site").unwrap();
    let registry = Registry::new();
    registry
        .declare_type(&Name::new("t").unwrap(), site.into())
        .unwrap();
    let site = registry
        .table_type(&QualifiedName::parse("t::Labs").unwrap())
        .unwrap();
    let mut settings = Settings::default();
    settings.memory_limit = MemoryLimit::Bytes(100_000);
    let refused = read_table(&of.0, Some(&site), &options(), &settings).unwrap_err();
    assert_eq!(refused.code(), "read_memory");
    settings.memory_limit = MemoryLimit::Bytes(10_000_000);
    assert!(read_table(&of.0, Some(&site), &options(), &settings).is_ok());
}

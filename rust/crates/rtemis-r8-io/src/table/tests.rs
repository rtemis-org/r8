use std::path::PathBuf;

use rtemis_r8::file::Replacement;
use rtemis_r8::ir::build;
use rtemis_r8::ir::{ColumnDef, FieldDef, FieldType, RuleDef, TableDef, TypeDef};
use rtemis_r8::memory::MemoryLimit;
use rtemis_r8::name::{Name, QualifiedName};
use rtemis_r8::problem::{Neutral, RSyntax, ValuesHidden};
use rtemis_r8::registry::Registry;
use rtemis_r8::table::owned::OwnedView;

use super::*;
use crate::descriptor::path_beside;

/// A new empty directory, which its drop removes.
struct Dir(PathBuf);

impl Dir {
    fn new(name: &str) -> Dir {
        let at = std::env::temp_dir().join(format!("r8-table-{name}-{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&at);
        std::fs::create_dir_all(&at).unwrap();
        Dir(at)
    }

    /// The path of the file `name`, which holds `text`.
    fn file(&self, name: &str, text: impl AsRef<[u8]>) -> PathBuf {
        let path = self.0.join(name);
        std::fs::write(&path, text).unwrap();
        path
    }
}

impl Drop for Dir {
    fn drop(&mut self) {
        let _ = std::fs::remove_dir_all(&self.0);
    }
}

fn options() -> ReadTableOptions {
    ReadTableOptions::default()
}

fn read(path: &Path, ty: Option<&TableType>, o: ReadTableOptions) -> Result<(Table, Notes), Error> {
    read_table(path, ty, &o, &Settings::default())
}

/// The type `t::Labs`, open: the text `id`, the double `crp`, `sensitive` where
/// `sensitive`, and the factor `site` of the levels `b` and `a`.
fn labs(sensitive: bool) -> TableType {
    labs_of(sensitive, false)
}

/// `labs()`, whose `id` states `unique`.
fn labs_of(sensitive: bool, unique: bool) -> TableType {
    let column = |name: &str, ty: FieldType, sensitive: bool| {
        let ty = build::with_missing(ty, true);
        let mut field = FieldDef::new(Name::new(name).unwrap(), ty);
        field.sensitive = sensitive;
        let mut column = ColumnDef::new(field);
        column.unique = unique && name == "id";
        column
    };
    let site = ["b", "a"].map(Box::from).into();
    declared(vec![
        column("id", FieldType::Character(Default::default()), false),
        column("crp", FieldType::Double(Default::default()), sensitive),
        column("site", build::factor_of(site, false, false).unwrap(), false),
    ])
}

/// The type `t::Labs`, open, of `columns`.
fn declared(columns: Vec<ColumnDef>) -> TableType {
    let def = TypeDef::from(TableDef {
        name: Name::new("Labs").unwrap(),
        description: Default::default(),
        version: 1,
        columns,
        open: true,
        rules: Vec::new(),
        extensions: Default::default(),
    });
    let registry = Registry::new();
    registry
        .declare_type(&Name::new("t").unwrap(), def)
        .unwrap();
    let name = QualifiedName::parse("t::Labs").unwrap();
    registry.table_type(&name).unwrap()
}

fn names(x: &Table) -> Vec<&str> {
    x.names().iter().collect()
}

fn kinds(x: &Table) -> Vec<&'static str> {
    x.columns().iter().map(|c| c.kind().base_type()).collect()
}

/// The defaults are those of R's `r8read_table()`: a type that every cell has, the
/// missing cells `""` and `"NA"`, and the format by the file's name.
#[test]
fn a_file_without_a_type_is_a_raven_of_the_types_of_its_cells() {
    let dir = Dir::new("raven");
    let text = "id,n,crp,at\na,1,0.5,2024-01-31 10:00:00\n\"b,c\",NA,,2024-02-01 11:30:00\n";
    let path = dir.file("labs.csv", text);
    let (x, notes) = read(&path, None, options()).unwrap();
    assert!(x.table_type().is_raven());
    assert_eq!(x.rows(), 2);
    assert_eq!(names(&x), ["id", "n", "crp", "at"]);
    assert_eq!(
        kinds(&x),
        ["character", "integer", "double", "civil_datetime"]
    );
    let said = notes.diagnostics(&Neutral);
    assert!(said.is_empty(), "{said:?}");
    // A tab sets the cells of a TSV file apart, and an option takes the place of
    // what the name states.
    let path = dir.file("labs.tsv", "a\tb\n1\t2\n");
    let (x, notes) = read(&path, None, options()).unwrap();
    assert_eq!((names(&x), notes.is_empty()), (vec!["a", "b"], true));
    let path = dir.file("labs.txt", "a;b\n1;2\n");
    let o = options().format(Format::Csv).delimiter(";");
    assert_eq!(names(&read(&path, None, o).unwrap().0), ["a", "b"]);
    // The texts of a missing cell, the zone, and no inference.
    let path = dir.file("at.csv", "at,x\n2024-01-31 10:00:00,-\n");
    let o = options().time_zone("Europe/Athens").missing_strings(["-"]);
    let (x, _) = read(&path, None, o).unwrap();
    let OwnedColumn::DateTime(at) = &x.columns()[0] else {
        panic!("a column of date-times")
    };
    assert_eq!(at.zone(), Some("Europe/Athens"));
    let (x, _) = read(&path, None, options().infer_types(InferTypes::None)).unwrap();
    assert_eq!(kinds(&x), ["character", "character"]);
}

/// A text `NA` of a column of texts or of a factor can be a value, so that the notes
/// state the cells that the default made missing: none of a column of numbers, no
/// empty cell, and none by a text that the call names.
#[test]
fn the_notes_state_the_texts_that_the_default_made_missing() {
    let dir = Dir::new("missing");
    let path = dir.file("x.csv", "id,crp,site\nNA,NA,a\nb,2,NA\n,3,NA\n");
    for ty in [None, Some(labs(false))] {
        let (x, notes) = read(&path, ty.as_ref(), options()).unwrap();
        assert_eq!(x.rows(), 3);
        let said = notes.diagnostics(&Neutral);
        assert_eq!(said.len(), 1);
        assert_eq!(said[0].code, "texts_missing");
        let end = "in 1 cell of `id` and 2 cells of `site`.";
        assert!(said[0].headline.ends_with(end), "{}", said[0].headline);
        assert_eq!(said[0].suggestions.len(), 1);
    }
    for o in [
        options().missing_strings(["", "NA"]),
        options()
            .missing_strings_in("id", ["NA"])
            .missing_strings_in("site", ["NA"]),
    ] {
        assert!(read(&path, None, o).unwrap().1.is_empty());
    }
}

/// A type gives the kinds, the levels, and the order of the columns, and the notes
/// state nothing of the raven that the read holds first.
#[test]
fn a_type_reads_and_checks_the_file() {
    let dir = Dir::new("typed");
    let ty = labs(false);
    let path = dir.file("labs.csv", "extra,site,id,crp\n1,a,007,2\n2,b,008,3\n");
    let (x, notes) = read(&path, Some(&ty), options()).unwrap();
    assert_eq!(x.table_type().name(), ty.name());
    assert_eq!(names(&x), ["id", "crp", "site", "extra"]);
    assert_eq!(kinds(&x), ["character", "double", "factor", "integer"]);
    let OwnedColumn::Factor(site) = &x.columns()[2] else {
        panic!("a factor")
    };
    assert_eq!(site.codes().to_vec(), [2, 1]);
    assert!(notes.is_empty(), "{:?}", notes.diagnostics(&Neutral));
    // A required column that the file lacks.
    let path = dir.file("few.csv", "id,crp\n007,2\n");
    let refused = read(&path, Some(&ty), options()).unwrap_err();
    assert_eq!(refused.code(), "value_problems");
}

/// Every cell and every line is read, or the read is refused with those that are
/// not; `recode_in` and `missing_strings_in` complete it.
#[test]
fn a_file_with_an_unread_cell_or_line_is_refused() {
    let dir = Dir::new("unread");
    let ty = labs(false);
    let path = dir.file("labs.csv", "id,crp,site\n007,<0.3,a\n008,high,b\n");
    let refused = read(&path, Some(&ty), options()).unwrap_err();
    assert_eq!(refused.code(), "cells_unread");
    let text = format!("{refused:#}");
    assert!(
        text.contains("\"<0.3\"") && text.contains("\"high\""),
        "{text}"
    );
    let o = options()
        .recode_in("crp", [("high", Scalar::Double(9.0))])
        .missing_strings_in("crp", ["<0.3"]);
    let (x, notes) = read(&path, Some(&ty), o).unwrap();
    let OwnedColumn::Double(crp) = &x.columns()[1] else {
        panic!("a column of doubles")
    };
    assert!(crate::is_missing_double(crp[0]) && crp[1] == 9.0);
    assert!(notes.is_empty());
    let o = options().missing_strings_in("crq", ["-"]);
    let refused = read(&path, None, o).unwrap_err();
    assert_eq!(refused.code(), "unknown_column");
    let path = dir.file("lines.csv", "a,b\n1,2\n3\n");
    let refused = read(&path, None, options()).unwrap_err();
    assert_eq!(refused.code(), "lines_unequal");
}

/// The texts of a `sensitive` column, and every text where the host hides values,
/// stay out of the message.
#[test]
fn a_refusal_withholds_the_texts_of_a_sensitive_column() {
    let dir = Dir::new("withheld");
    let path = dir.file("labs.csv", "id,crp,site\n007,secret,a\n");
    let refused = read(&path, Some(&labs(true)), options()).unwrap_err();
    assert!(!format!("{refused:#}").contains("secret"));
    let refused = read(&path, Some(&labs(false)), options()).unwrap_err();
    assert!(format!("{refused:#}").contains("secret"));
    let hidden = ValuesHidden {
        syntax: &Neutral,
        hidden: true,
    };
    assert!(
        !refused
            .diagnostic(&hidden)
            .render(&hidden)
            .contains("secret")
    );
}

/// The character between the cells is found and stated, and one that the call states is not
/// searched.
#[test]
fn a_csv_file_is_read_by_the_delimiter_that_its_first_lines_show() {
    let dir = Dir::new("delimiter");
    let path = dir.file("labs.csv", "id;crp;note\na;0,3;\"b; c\"\nb;1,5;d\n");
    let (made, notes) = read(&path, None, options()).unwrap();
    assert_eq!(names(&made), ["id", "crp", "note"]);
    let said = notes.diagnostics(&RSyntax);
    assert_eq!(said[0].code, "delimiter_found");
    let line = "The cells are separated by semicolons (`delimiter = \";\"`).";
    assert!(said[0].headline.ends_with(line), "{}", said[0].headline);
    let stated = read(&path, None, options().delimiter(";")).unwrap();
    assert_eq!(stated.0, made);
    let stated = stated.1.diagnostics(&RSyntax);
    assert!(stated.iter().all(|d| d.code != "delimiter_found"));
    let start = read_table_start(&path, &options(), 16).unwrap().table;
    assert_eq!(names(&start), names(&made));

    let two = dir.file("two.csv", "a,b;c\n1,5;2\n");
    let refused = read(&two, None, options()).unwrap_err();
    let refused = refused.diagnostic(&RSyntax);
    assert_eq!(refused.code, "delimiter_unclear");
    assert_eq!(
        refused.detail.as_deref(),
        Some(
            "  line 1 has 2 cells between commas: \"a\", \"b;c\"\n  \
             line 1 has 2 cells between semicolons: \"a,b\", \"c\""
        )
    );
    assert_eq!(refused.suggestions.len(), 2);
    assert_eq!(
        names(&read(&two, None, options().delimiter(",")).unwrap().0),
        ["a", "b;c"]
    );
    // A tab stands between the cells of a TSV file, and a comma between those that a
    // descriptor describes.
    let tsv = dir.file("a.tsv", "a;b\n1;2\n");
    assert_eq!(names(&read(&tsv, None, options()).unwrap().0), ["a;b"]);
}

/// What a file is that is not read, each by its code.
#[test]
fn what_a_read_refuses() {
    let dir = Dir::new("refused");
    let code =
        |path: &Path, o: ReadTableOptions| read(path, None, o).unwrap_err().code().to_string();
    let plain = dir.file("x.csv", "a\n1\n");
    assert_eq!(code(&dir.0.join("none.csv"), options()), "file_missing");
    let folder = dir.0.join("folder.csv");
    std::fs::create_dir(&folder).unwrap();
    assert_eq!(code(&folder, options()), "file_missing");
    assert_eq!(
        code(&dir.file("x.txt", "a\n1\n"), options()),
        "format_unknown"
    );
    assert_eq!(
        code(&dir.file("empty.csv", ""), options()),
        "file_unreadable"
    );
    assert_eq!(
        code(&dir.file("latin.csv", b"a\n\xe9\n"), options()),
        "file_unreadable"
    );
    assert_eq!(
        code(&dir.file("twice.csv", "a,a\n1,2\n"), options()),
        "header_repeated"
    );
    assert_eq!(code(&plain, options().delimiter("ab")), "delimiter_invalid");
    assert_eq!(code(&plain, options().time_zone("Mars")), "zone_unknown");
    let o = options().recode_in("a", [("1", Scalar::Integer(2))]);
    assert_eq!(code(&plain, o), "recode_undeclared");
    let mut none = Settings::default();
    none.memory_limit = MemoryLimit::Bytes(8);
    let refused = read_table(&plain, None, &options(), &none).unwrap_err();
    assert_eq!(refused.code(), "read_memory");
    assert!(refused.is_out_of_memory());
}

/// A quoted text of a missing cell is a text where the call says so.
#[test]
fn a_quoted_code_is_a_text_where_the_call_says_so() {
    let dir = Dir::new("quoted");
    let path = dir.file("x.csv", "country\n\"NA\"\nNA\n\"NO\"\n");
    let missing = |o| {
        let (x, _) = read(&path, None, o).unwrap();
        let OwnedColumn::Character(c) = &x.columns()[0] else {
            panic!("a column of texts");
        };
        (0..3).map(|i| c.get(i).is_none()).collect::<Vec<_>>()
    };
    assert_eq!(missing(options()), [true, true, false]);
    assert_eq!(
        missing(options().missing_if_quoted(true)),
        [true, true, false]
    );
    assert_eq!(
        missing(options().missing_if_quoted(false)),
        [false, true, false]
    );
}

/// The original texts of a column stand in a column after it, or after those that a type
/// declares, whose fact names it; a type that is closed, and a name that is no column or
/// whose second column exists, are refused.
#[test]
fn the_original_texts_of_a_column_stand_beside_it() {
    let dir = Dir::new("kept");
    let path = dir.file("x.csv", "id,crp,site\na,-99,a\nNA,0.5,b\nc,,a\n");
    let o = || {
        let o = options().missing_strings_in("crp", ["-99"]);
        o.keep_text_in(["crp", "id"])
    };
    for (ty, names) in [
        (None, ["id", "id.text", "crp", "crp.text", "site"]),
        (
            Some(labs(true)),
            ["id", "crp", "site", "id.text", "crp.text"],
        ),
    ] {
        let (x, _) = read(&path, ty.as_ref(), o()).unwrap();
        assert_eq!(x.names().iter().collect::<Vec<_>>(), names);
        let texts = |name: &str| {
            let k = names.iter().position(|n| *n == name).unwrap();
            let OwnedColumn::Character(c) = &x.columns()[k] else {
                panic!("a column of texts");
            };
            let of = x.metadata().facts(k).and_then(|f| f.of.clone());
            assert_eq!(of.as_deref(), name.strip_suffix(".text"));
            // The type marks `crp`, and the texts of its cells are withheld with it.
            let is_marked = ty.is_some() && name == "crp.text";
            assert_eq!(x.metadata().is_sensitive(k), is_marked, "{name}");
            (0..3)
                .map(|i| c.get(i).map(str::to_string))
                .collect::<Vec<_>>()
        };
        assert_eq!(texts("crp.text"), [Some("-99".to_string()), None, None]);
        assert_eq!(texts("id.text"), [None, Some("NA".to_string()), None]);
    }
    let code = |name: &str| {
        let refused = read(&path, None, options().keep_text_in([name]));
        refused.unwrap_err().code().to_string()
    };
    assert_eq!(code("crpp"), "unknown_column");
    let path = dir.file("taken.csv", "crp,crp.text\n1,a\n");
    let refused = read(&path, None, options().keep_text_in(["crp"])).unwrap_err();
    assert_eq!(refused.code(), "column_exists");
}

/// A table of `t::Labs` in the file `name` of `dir`, with its descriptor beside it, and
/// the path.
fn described(dir: &Dir, name: &str) -> (Table, PathBuf) {
    let path = dir.file("source.csv", "id,crp,site\na,0.5,a\nNA,,b\n");
    let (x, _) = read(&path, Some(&labs(false)), options()).unwrap();
    let path = dir.0.join(name);
    write_table(&x, &path, &WriteTableOptions::default().descriptor(true)).unwrap();
    (x, path)
}

/// The descriptor of `x`.
fn descriptor(x: &Table) -> Vec<u8> {
    let view = OwnedView::new(x);
    let made = r8d::describe(view, x.type_name(), x.table_type(), 1);
    made.unwrap().bytes
}

/// A file with a descriptor gives the table that was written, and the message names the
/// descriptor; the cells alone give a raven.
#[test]
fn a_file_with_a_descriptor_is_the_table_that_it_describes() {
    let dir = Dir::new("described");
    for name in ["x.csv", "x.tsv"] {
        let (x, path) = described(&dir, name);
        let (y, notes) = read(&path, None, options()).unwrap();
        assert_eq!(y.type_name().to_string(), "t::Labs");
        assert_eq!(descriptor(&y), descriptor(&x));
        let said = notes.diagnostics(&Neutral);
        assert_eq!(said.len(), 1);
        let by = format!("{name} as t::Labs with the column types of");
        assert!(said[0].headline.contains(&by), "{}", said[0].headline);
        let (y, notes) = read(&path, None, options().descriptor(false)).unwrap();
        assert!(y.table_type().is_raven() && notes.diagnostics(&Neutral).is_empty());
        // Its own type, and a descriptor at another place.
        read(&path, Some(&labs(false)), options()).unwrap();
        let held = dir.file("held.r8h", descriptor(&x));
        std::fs::remove_file(dir.0.join(format!("{name}.r8h"))).unwrap();
        let o = options().descriptor_file(held.to_str().unwrap());
        assert!(!read(&path, None, o).unwrap().0.table_type().is_raven());
    }
}

/// A Parquet file holds its descriptor under a key.
#[cfg(feature = "parquet")]
#[test]
fn a_parquet_file_is_read_by_the_descriptor_of_its_key() {
    use crate::parquet::{Column, write_parquet};
    let dir = Dir::new("key");
    let path = dir.file("source.csv", "n\n1\n2\n");
    let (x, _) = read(&path, None, options()).unwrap();
    let key = rtemis_r8::access::base64_encode(&descriptor(&x));
    let write = |name: &str, cells: &[i32]| {
        let path = dir.0.join(name);
        let mut file = std::fs::File::create(&path).unwrap();
        let columns = [Column::Integer(cells)];
        write_parquet(&mut file, &["n"], &columns, 2, &[("r8", &key)]).unwrap();
        path
    };
    let (y, notes) = read(&write("x.parquet", &[1, 2]), None, options()).unwrap();
    assert_eq!(descriptor(&y), descriptor(&x));
    let said = notes.diagnostics(&Neutral);
    assert!(
        said[0]
            .headline
            .contains(" with the column types stored in the file")
    );
    let other = write("y.parquet", &[1, 3]);
    let refused = read(&other, None, options()).unwrap_err();
    assert_eq!(refused.code(), "descriptor_cells");
    assert!(read(&other, None, options().descriptor(false)).is_ok());
}

/// A file that changed after its descriptor, a descriptor that is none, an option of
/// the cells, and another type are refused, each with the read of the cells alone.
#[test]
fn a_file_that_its_descriptor_does_not_describe_is_refused() {
    let dir = Dir::new("differs");
    let (_, path) = described(&dir, "x.csv");
    let refused = |ty: Option<&TableType>, o| {
        let e = read(&path, ty, o).unwrap_err();
        let text = format!("{e:#}");
        assert!(text.contains("descriptor = "), "{text}");
        e.code().to_string()
    };
    for o in [
        options().delimiter(","),
        options().time_zone("UTC"),
        options().infer_types(InferTypes::Strict),
        options().missing_strings(["-"]),
        options().missing_if_quoted(true),
        options().keep_text_in(["crp"]),
    ] {
        assert_eq!(refused(None, o), "descriptor_option");
    }
    assert_eq!(refused(Some(&labs(true)), options()), "descriptor_type");
    for (text, code) in [
        ("id,crp,site\na,0.6,a\n,,b\n", "descriptor_cells"),
        ("id,crp,site\na,high,a\n,,b\n", "descriptor_cells"),
        ("id,crp,site\na,0.5,a\n", "descriptor_rows"),
        ("id,crp\na,0.5\n,\n", "descriptor_columns"),
    ] {
        dir.file("x.csv", text);
        assert_eq!(refused(None, options()), code);
    }
    dir.file("x.csv.r8h", "none");
    assert_eq!(refused(None, options()), "descriptor_magic");
    let missing = read(&path, None, options().descriptor_file("gone.r8h")).unwrap_err();
    assert_eq!(missing.code(), "file_missing");
    let argument = missing.diagnostic(&Neutral).argument;
    assert_eq!(argument.as_deref(), Some("descriptor"));
}

/// The types that samples decide are stated, with the texts that became missing.
#[test]
fn the_types_that_samples_decide_are_stated() {
    let dir = Dir::new("smart");
    let mut text = String::from("x\n");
    (0..40).for_each(|i| text.push_str(&format!("{i}\n")));
    text.push_str("pending\n");
    let path = dir.file("x.csv", text);
    let o = options().infer_types(InferTypes::Smart);
    let (x, notes) = read(&path, None, o).unwrap();
    assert_eq!(kinds(&x), ["integer"]);
    let said = notes.diagnostics(&Neutral);
    assert_eq!(said.len(), 1);
    assert_eq!(said[0].code, "types_inferred");
    let whole = said[0].render(&Neutral);
    assert!(
        whole.contains("41 rows") && whole.contains("pending"),
        "{whole}"
    );
    let hidden = ValuesHidden {
        syntax: &Neutral,
        hidden: true,
    };
    assert!(
        !notes.diagnostics(&hidden)[0]
            .render(&hidden)
            .contains("pending")
    );
}

/// A table of a column of each kind, with a missing cell in each, and a text of
/// every character that a CSV file quotes.
fn every_kind() -> Table {
    use rtemis_r8::table::owned::{DateTimeColumn, FactorColumn, LogicalColumn};
    let levels = ["low", "high, or more"].map(Box::from).into();
    let at = vec![1_706_695_200_000_001, i64::MIN];
    let columns = vec![
        OwnedColumn::Logical(LogicalColumn::new(vec![1, i32::MIN].into()).unwrap()),
        OwnedColumn::Integer(vec![-7, i32::MIN].into()),
        OwnedColumn::Double(vec![0.1 + 0.2, crate::missing_double()].into()),
        OwnedColumn::Character([Some("a \"b\",\nNA"), None].into_iter().collect()),
        OwnedColumn::Date(vec![19_753, i32::MIN].into()),
        OwnedColumn::DateTime(
            DateTimeColumn::new(at.clone().into(), Some(Arc::from("Europe/Athens"))).unwrap(),
        ),
        OwnedColumn::CivilDatetime(at.into()),
        OwnedColumn::Factor(FactorColumn::new(vec![2, i32::MIN].into(), levels, false).unwrap()),
    ];
    let mut metadata = TableMetadata::builder(columns.len());
    for c in &columns {
        metadata.push(c.stored_type(), ColumnFacts::default());
    }
    let names = ["l", "i", "d", "t", "day", "at", "civil", "f"];
    let names = Arc::new(ColumnNames::from_iter(names));
    Table::new(2, names, columns, Arc::new(metadata.finish())).unwrap()
}

/// A file that is written reads back with every cell: a factor as the texts of its
/// labels, and a date-time as its instant, whose zone the file does not hold.
#[test]
fn a_written_table_reads_back() {
    let dir = Dir::new("written");
    let x = every_kind();
    let mut names = vec!["x.csv", "x.tsv"];
    if cfg!(feature = "parquet") {
        names.push("x.parquet");
    }
    for name in names {
        let path = dir.0.join(name);
        let notes = write_table(&x, &path, &WriteTableOptions::default()).unwrap();
        let said = notes.diagnostics(&Neutral);
        assert_eq!(said.len(), 1, "{name}");
        assert_eq!(said[0].code, "file_written");
        assert!(said[0].headline.starts_with("Wrote 2 rows × 8 columns to "));
        let (y, _) = read(&path, None, options()).unwrap();
        for k in [0, 1, 3, 4, 6] {
            assert_eq!(y.columns()[k], x.columns()[k], "{name}, column {k}");
        }
        let OwnedColumn::Double(d) = &y.columns()[2] else {
            panic!("a column of doubles")
        };
        assert!(
            d[0] == 0.1 + 0.2 && crate::is_missing_double(d[1]),
            "{name}"
        );
        let (OwnedColumn::DateTime(a), OwnedColumn::DateTime(b)) =
            (&x.columns()[5], &y.columns()[5])
        else {
            panic!("a column of date-times")
        };
        assert_eq!(a.cells().to_vec(), b.cells().to_vec(), "{name}");
        assert_eq!(b.zone(), None, "{name}");
        let labels = [Some("high, or more"), None].into_iter().collect();
        assert_eq!(y.columns()[7], OwnedColumn::Character(labels), "{name}");
    }
}

/// A table of every kind of column written with its descriptor reads as itself, from
/// each format, and the message names the descriptor.
#[test]
fn a_table_written_with_its_descriptor_reads_as_itself() {
    let dir = Dir::new("itself");
    let x = every_kind();
    let o = || WriteTableOptions::default().descriptor(true);
    let mut formats = vec![("x.csv", "x.csv.r8h"), ("x.tsv", "x.tsv.r8h")];
    if cfg!(feature = "parquet") {
        formats.push(("x.parquet", "stored in the file"));
    }
    for (name, named) in formats {
        let path = dir.0.join(name);
        let notes = write_table(&x, &path, &o()).unwrap();
        let said = notes.diagnostics(&Neutral);
        assert_eq!(said.len(), 1);
        assert!(said[0].headline.contains(named), "{}", said[0].headline);
        let (y, _) = read(&path, None, options()).unwrap();
        assert_eq!(descriptor(&y), descriptor(&x), "{name}");
        assert_eq!(y.metadata(), x.metadata());
    }
}

/// Equal tables give equal bytes, whether they were computed on one thread or on many, read
/// from a file, or written before, so that a digest of a file states its table. A Parquet
/// file names its writer without the version.
#[test]
fn equal_tables_give_equal_bytes() {
    let dir = Dir::new("bytes");
    let rows = 150_000_u64;
    let cells = (0..rows).map(|i| {
        let x = i * 7919 % rows;
        let crp = match x % 11 {
            0 => String::new(),
            _ => format!("{}.25", x % 5000),
        };
        format!("p{x},{crp},{}\n", ["b", "a", ""][(x % 3) as usize])
    });
    let text = ["id,crp,site\n".to_string()].into_iter().chain(cells);
    let path = dir.file("cells.csv", text.collect::<String>());
    let made = |threads: usize| {
        let settings = Settings::default().with_threads(threads);
        let read = read_table(&path, Some(&labs(false)), &options(), &settings);
        let sorted = read.unwrap().0.sort(&["site", "crp", "id"], &[], &settings);
        sorted.unwrap().0
    };
    let (one, many) = (made(1), made(8));
    let mut names = vec!["x.csv", "x.tsv"];
    if cfg!(feature = "parquet") {
        names.push("x.parquet");
    }
    for name in names {
        for is_described in [false, true] {
            let path = dir.0.join(name);
            let bytes = |x: &Table| {
                let o = WriteTableOptions::default().overwrite(true);
                write_table(x, &path, &o.descriptor(is_described)).unwrap();
                let beside = std::fs::read(path_beside(path.to_str().unwrap())).ok();
                (std::fs::read(&path).unwrap(), beside)
            };
            let own = bytes(&one);
            assert!(own == bytes(&many), "{name}");
            if is_described {
                let (again, _) = read(&path, None, options()).unwrap();
                assert!(own == bytes(&again), "{name}");
            }
            if name == "x.parquet" && !is_described {
                let holds = |text: &str| own.0.windows(text.len()).any(|w| w == text.as_bytes());
                assert!(holds("rtemis-r8-io") && !holds("rtemis-r8-io "));
            }
        }
    }
}

/// A write with a descriptor replaces neither file without the call's word, takes the
/// format's own delimiter, and writes no cells where the descriptor has no place.
#[test]
fn a_write_with_a_descriptor_writes_both_files_or_none() {
    let dir = Dir::new("both");
    let x = every_kind();
    let o = || WriteTableOptions::default().descriptor(true);
    let path = dir.0.join("x.csv");
    let code = |o| write_table(&x, &path, &o).unwrap_err().code().to_string();
    assert_eq!(code(o().delimiter(";")), "descriptor_delimiter");
    let beside = dir.file("x.csv.r8h", "kept");
    assert_eq!(code(o()), "file_exists");
    assert_eq!(std::fs::read(&beside).unwrap(), b"kept");
    std::fs::remove_file(&beside).unwrap();
    std::fs::create_dir(&beside).unwrap();
    assert_eq!(code(o().overwrite(true)), "file_not_written");
    assert!(!path.exists());
    std::fs::remove_dir(&beside).unwrap();
    write_table(&x, &path, &o()).unwrap();
    write_table(&x, &path, &o().overwrite(true)).unwrap();
    assert!(read(&path, None, options()).is_ok());
}

/// A table without columns, or with a sensitive one, is refused before the file that
/// stands at the path is touched; the table without that column is written.
#[test]
fn a_write_refuses_no_column_and_a_sensitive_one() {
    let dir = Dir::new("columns");
    let path = dir.file("x.csv", "id,crp,site\n1,2.5,a\n");
    let o = || WriteTableOptions::default().overwrite(true);
    let settings = Settings::default();
    let (x, _) = read(&path, Some(&labs(true)), options()).unwrap();
    let e = write_table(&x, &path, &o().descriptor(true)).unwrap_err();
    assert_eq!(e.code(), "columns_sensitive");
    let text = e.to_string();
    assert!(
        text.contains("The sensitive column `crp` must be left out"),
        "{text}"
    );
    // A raven keeps the mark that the type of `x` states.
    let (raven, _) = x.select(&["crp", "id"], &settings).unwrap();
    assert!(raven.table_type().is_raven());
    let e = write_table(&raven, &path, &o()).unwrap_err();
    assert_eq!(e.code(), "columns_sensitive");
    let (rest, _) = x.drop(&["crp"], &settings).unwrap();
    let (none, _) = x.drop(&["id", "crp", "site"], &settings).unwrap();
    let e = write_table(&none, &path, &o()).unwrap_err();
    assert_eq!(e.code(), "no_columns");
    assert!(std::fs::read_to_string(&path).unwrap().contains("crp"));
    write_table(&rest, &path, &o()).unwrap();
    assert!(!std::fs::read_to_string(&path).unwrap().contains("crp"));
}

/// Where the descriptor's place fails after the cells have theirs, the new cells stand
/// alone, or beside the descriptor of an earlier write, which a read refuses them by; the
/// error states which.
#[test]
fn a_descriptor_without_its_place_is_stated_with_what_stands_beside_the_cells() {
    let dir = Dir::new("unplaced");
    let place = |path: &Path, overwrite: bool| {
        let new = |target: &Path| Replacement::open(target, overwrite).unwrap().1;
        let cells = new(path);
        std::fs::write(cells.path(), "id\n1\n").unwrap();
        let taken = dir.0.join("taken");
        let descriptor = new(&taken);
        // The new file is gone, or a directory took its place, which no rename
        // replaces.
        match overwrite {
            true => std::fs::create_dir(&taken).unwrap(),
            false => std::fs::remove_file(descriptor.path()).unwrap(),
        }
        let refused = write::placed(cells, Some(descriptor), path, "x.csv").unwrap_err();
        assert_eq!(std::fs::read_to_string(path).unwrap(), "id\n1\n");
        refused.diagnostic(&Neutral)
    };
    let alone = "  `x.csv` is written, without its descriptor.";
    let path = dir.0.join("new.csv");
    let d = place(&path, false);
    assert_eq!(d.code, "file_not_written");
    assert!(d.headline.starts_with("`x.csv.r8h` is not written: "));
    assert_eq!(d.detail.as_deref(), Some(alone));
    assert_eq!(d.suggestions.len(), 1);
    assert!(!dir.0.join("new.csv.r8h").exists());
    assert!(read(&path, None, options()).is_ok());

    let (_, path) = described(&dir, "old.csv");
    let d = place(&path, true);
    let kept = "\n  The earlier `x.csv.r8h` is still beside it: a read of `x.csv` uses the column types in it, and refuses the file where its cells are not those that it describes.";
    assert_eq!(d.detail, Some(format!("{alone}{kept}")));
    let refused = read(&path, None, options()).unwrap_err();
    assert_eq!(refused.code(), "descriptor_columns");

    // A descriptor that does not reach the drive leaves both files as they were.
    let (_, path) = described(&dir, "whole.csv");
    let r8h = PathBuf::from(path_beside(path.to_str().unwrap()));
    let earlier = || (std::fs::read(&path).unwrap(), std::fs::read(&r8h).unwrap());
    let before = earlier();
    let new = |target: &Path| Replacement::open(target, true).unwrap().1;
    let (cells, descriptor) = (new(&path), new(&r8h));
    std::fs::remove_file(descriptor.path()).unwrap();
    let refused = write::placed(cells, Some(descriptor), &path, "x.csv").unwrap_err();
    let d = refused.diagnostic(&Neutral);
    assert!(d.headline.starts_with("`x.csv.r8h` is not written: "));
    assert_eq!((d.detail, earlier()), (None, before));

    let files = std::fs::read_dir(&dir.0).unwrap();
    assert!(
        files
            .flatten()
            .all(|f| !f.file_name().to_string_lossy().ends_with(".tmp"))
    );
}

/// A write over a table file that its owner alone reads gives its new descriptor, which
/// holds the levels of its factors, no other reader.
#[cfg(unix)]
#[test]
fn a_new_descriptor_admits_the_readers_of_its_table_file() {
    use std::os::unix::fs::PermissionsExt;
    let dir = Dir::new("readers");
    let path = dir.file("x.csv", "");
    std::fs::set_permissions(&path, std::fs::Permissions::from_mode(0o600)).unwrap();
    let mode = |p: &str| std::fs::metadata(p).unwrap().permissions().mode() & 0o777;
    write_table(
        &every_kind(),
        &path,
        &WriteTableOptions::default()
            .overwrite(true)
            .descriptor(true),
    )
    .unwrap();
    let path = path.to_str().unwrap();
    assert_eq!((mode(path), mode(&path_beside(path))), (0o600, 0o600));
}

/// A file that exists stays unless the call replaces it, and a descriptor of an
/// earlier write that stays beside the file is stated.
#[test]
fn a_write_replaces_a_file_only_where_the_call_says_so() {
    let dir = Dir::new("overwrite");
    let x = every_kind();
    let o = WriteTableOptions::default;
    let code = |path: &Path, o| write_table(&x, path, &o).unwrap_err().code().to_string();
    let path = dir.file("x.csv", "kept");
    assert_eq!(code(&path, o()), "file_exists");
    assert_eq!(std::fs::read_to_string(&path).unwrap(), "kept");
    dir.file("x.csv.r8h", "");
    let notes = write_table(&x, &path, &o().overwrite(true).delimiter(";")).unwrap();
    let said = notes.diagnostics(&Neutral);
    let codes: Vec<&str> = said.iter().map(|d| &*d.code).collect();
    assert_eq!(codes, ["file_written", "descriptor_kept"]);
    assert_eq!(said[1].suggestions.len(), 2);
    // A read takes no directory of the descriptor's name.
    let other = dir.file("y.csv", "");
    std::fs::create_dir(dir.0.join("y.csv.r8h")).unwrap();
    let notes = write_table(&x, &other, &o().overwrite(true)).unwrap();
    assert_eq!(notes.diagnostics(&Neutral).len(), 1);
    std::fs::remove_file(&other).unwrap();
    std::fs::remove_dir(dir.0.join("y.csv.r8h")).unwrap();
    assert!(
        std::fs::read_to_string(&path)
            .unwrap()
            .starts_with("l;i;d;t;")
    );
    assert_eq!(code(&dir.0.join("x.txt"), o()), "format_unknown");
    assert_eq!(code(&dir.0.join("x.csv.gz"), o()), "delimited_compressed");
    assert_eq!(code(&dir.0.join("none/x.csv"), o()), "file_not_written");
    assert_eq!(
        code(&dir.0, o().format(Format::Csv).overwrite(true)),
        "file_not_written"
    );
    // A write that fails leaves no other file.
    let held = std::fs::read_dir(&dir.0).unwrap().count();
    assert_eq!(held, 2);
}

/// A gzip stream of one member that holds `text`.
#[cfg(feature = "gzip")]
fn packed(text: impl AsRef<[u8]>) -> Vec<u8> {
    use std::io::Write;
    let mut to = flate2::write::GzEncoder::new(Vec::new(), flate2::Compression::default());
    to.write_all(text.as_ref()).unwrap();
    to.finish().unwrap()
}

/// The first two bytes of a file state whether it is a gzip stream, under a name that
/// ends in `.gz` and under one that does not, and every member of a stream is read.
#[cfg(feature = "gzip")]
#[test]
fn a_gzip_stream_is_known_by_its_first_bytes() {
    let dir = Dir::new("gzip");
    let text = "a,b\n1,x\n2,y\n";
    let plain = read(&dir.file("plain.csv", text), None, options())
        .unwrap()
        .0;
    let members = [
        packed("a,b\n1,"),
        packed(""),
        packed("x\n2,y\n"),
        packed(""),
    ]
    .concat();
    let latin = packed(b"a,b\n1,x\n2,\xe9\n");
    for (name, bytes) in [
        ("p.csv.gz", text.as_bytes().to_vec()),
        ("z.csv.gz", packed(text)),
        ("z.csv", packed(text)),
        ("z.tsv", packed(text.replace(',', "\t"))),
        ("members.csv.gz", members),
    ] {
        let (table, _) = read(&dir.file(name, bytes), None, options()).unwrap();
        assert_eq!(table.columns(), plain.columns(), "{name}");
    }
    let o = options().encoding(Encoding::Latin1);
    let (table, _) = read(&dir.file("latin.csv.gz", latin), None, o).unwrap();
    assert_eq!(table.rows(), 2);
}

/// A gzip stream that is cut anywhere or damaged is `file_not_decompressed`, and an
/// empty one is an empty file.
#[cfg(feature = "gzip")]
#[test]
fn a_damaged_gzip_stream_is_refused() {
    let dir = Dir::new("gzip-damaged");
    let refused = |bytes: &[u8]| read(&dir.file("x.csv.gz", bytes), None, options()).unwrap_err();
    let text: String = (0..500)
        .map(|i| format!("{},{}\n", i * 7919 % 1000, i))
        .collect();
    let whole = packed(format!("a,b\n{text}"));
    for cut in 2..whole.len() {
        let e = refused(&whole[..cut]);
        assert_eq!(e.code(), "file_not_decompressed", "{cut}: {e}");
        assert!(e.to_string().contains("it is cut short"), "{cut}: {e}");
    }
    for at in [30, whole.len() / 2, whole.len() - 6, whole.len() - 2] {
        let mut damaged = whole.clone();
        damaged[at] ^= 0x55;
        let e = refused(&damaged);
        assert_eq!(e.code(), "file_not_decompressed", "{at}: {e}");
    }
    let followed = [&whole[..], b"a,b\n"].concat();
    assert_eq!(refused(&followed).code(), "file_not_decompressed");
    assert_eq!(refused(&packed("")).code(), "file_unreadable");
}

/// The memory of a gzip stream is that of its text, whose size a stream of one member
/// states and a stream of several does not.
#[cfg(feature = "gzip")]
#[test]
fn the_text_of_a_gzip_stream_is_admitted_before_it_is_loaded() {
    let dir = Dir::new("gzip-memory");
    let text = format!("a\n{}", "1\n".repeat(50_000));
    let one = dir.file("one.csv.gz", packed(&text));
    let two = dir.file("two.csv.gz", [packed(&text), packed("")].concat());
    let mut settings = Settings::default();
    settings.memory_limit = MemoryLimit::Bytes(100_001);
    for path in [&one, &two] {
        let e = read_table(path, None, &options(), &settings).unwrap_err();
        assert_eq!(e.code(), "read_memory");
        assert!(
            format!("{e:#}").contains("97.7 KiB for the text of the file"),
            "{e:#}"
        );
    }
    // A stream whose last bytes state another size is damaged, whatever the memory.
    let mut stated = packed(&text);
    let end = stated.len();
    stated[end - 4..].fill(0xFF);
    let e = read_table(dir.file("x.csv.gz", stated), None, &options(), &settings);
    assert_eq!(e.unwrap_err().code(), "file_not_decompressed");
}

/// A build without the feature `gzip` states that the file is compressed.
#[cfg(not(feature = "gzip"))]
#[test]
fn a_build_without_gzip_refuses_a_gzip_stream() {
    let dir = Dir::new("no-gzip");
    let e = read(&dir.file("x.csv", b"\x1f\x8b\x08"), None, options()).unwrap_err();
    assert_eq!(e.code(), "file_unreadable");
    assert!(e.to_string().contains("is compressed"), "{e}");
}

/// The names and the kinds of the columns of a start, and whether they are guessed.
fn start(path: &Path, o: ReadTableOptions, size: usize) -> Result<(String, bool), String> {
    let found = read_table_start(path, &o, size).map_err(|e| e.code().to_string())?;
    assert_eq!(found.table.rows(), 0);
    let kinds = found.table.columns().iter().map(OwnedColumn::kind);
    let named = found.table.names().iter().zip(kinds);
    let named: Vec<_> = named.map(|(n, k)| format!("{n} {k:?}")).collect();
    Ok((named.join(", "), found.is_guessed))
}

#[test]
fn a_start_holds_the_columns_and_the_kinds_of_its_whole_lines() {
    let dir = Dir::new("start");
    let text = "id,crp,note\n1,2.5,\"a\nb\"\n2,NA,日\nx,<3,z\n";
    let path = dir.file("a.csv", text);
    let known = |of: &str, is_guessed| Ok((of.to_string(), is_guessed));
    // The whole file gives what a read gives.
    let whole = known("id Character, crp Character, note Character", false);
    assert_eq!(start(&path, options(), text.len()), whole);
    // Every size at which the header is whole gives the names, whatever the cut splits.
    let header = text.find('\n').expect("a line") + 1;
    for size in header..text.len() {
        let found = start(&path, options(), size);
        let (names, is_guessed) = found.unwrap_or_else(|e| panic!("{size}: {e}"));
        assert!(
            names.starts_with("id ") && names.contains(", crp "),
            "{names}"
        );
        assert!(is_guessed, "{size}");
    }
    let before_x = text.find("x,").expect("a line");
    let first = known("id Integer, crp Double, note Character", true);
    assert_eq!(start(&path, options(), before_x), first);
    // A header that the start cuts names no column.
    for size in 0..header {
        let refused = Err("file_unreadable".to_string());
        assert_eq!(start(&path, options(), size), refused, "{size}");
    }
    // The other encodings, whose characters the cut splits too.
    for big in [false, true] {
        let unit = |u: u16| {
            if big {
                u.to_be_bytes()
            } else {
                u.to_le_bytes()
            }
        };
        let wide = "\u{feff}id,b\n1,😀\n2,😀\n";
        let bytes: Vec<u8> = wide.encode_utf16().flat_map(unit).collect();
        let path = dir.file("wide.csv", &bytes);
        for size in 12..bytes.len() {
            let (names, _) =
                start(&path, options(), size).unwrap_or_else(|e| panic!("{size}: {e}"));
            assert!(
                names.starts_with("id ") && names.contains(", b "),
                "{names}"
            );
        }
    }
    #[cfg(feature = "gzip")]
    {
        use std::io::Write;
        let mut gz = flate2::write::GzEncoder::new(Vec::new(), Default::default());
        gz.write_all(text.as_bytes()).unwrap();
        let path = dir.file("a.csv.gz", gz.finish().unwrap());
        assert_eq!(start(&path, options(), before_x), first);
        assert_eq!(start(&path, options(), text.len()), whole);
    }
    let latin = dir.file("latin.tsv", b"id\tn\xe4me\n1\t\xe4\n2\t\xe4\n");
    let o = options().encoding(Encoding::Latin1);
    assert_eq!(
        start(&latin, o, 14),
        known("id Integer, näme Character", true)
    );
}

/// A descriptor states the types, and the start holds them with the facts.
#[test]
fn a_start_takes_the_types_of_a_descriptor_and_of_a_schema() {
    let dir = Dir::new("start-described");
    let source = dir.file("source.csv", "id,crp,site\na,0.3,b\nb,NA,a\n");
    let (made, _) = read(&source, Some(&labs(false)), options()).unwrap();
    for name in ["labs.csv", "labs.parquet"] {
        if name.ends_with(".parquet") && cfg!(not(feature = "parquet")) {
            continue;
        }
        let path = dir.0.join(name);
        write_table(&made, &path, &WriteTableOptions::default().descriptor(true)).unwrap();
        let found = read_table_start(&path, &options(), 20).unwrap();
        assert!(!found.is_guessed, "{name}");
        assert_eq!(found.table.type_name(), made.type_name(), "{name}");
        assert_eq!(found.table.rows(), 0);
        let kinds = |t: &Table| -> Vec<_> { t.columns().iter().map(|c| c.kind()).collect() };
        assert_eq!(kinds(&found.table), kinds(&made), "{name}");
        // Without the descriptor, the kinds are those of the first cells or the schema.
        let own = start(&path, options().descriptor(false), 1024).unwrap().0;
        assert_eq!(own, "id Character, crp Double, site Character", "{name}");
    }
    assert_eq!(
        start(&dir.0.join("no.csv"), options(), 9),
        Err("file_missing".into())
    );
    assert_eq!(
        start(&dir.0, options().format(Format::Csv), 9),
        Err("file_missing".into())
    );
}

/// A choice of columns comes before every other argument: the table has the columns named,
/// in the order given, a column left out refuses nothing, and an argument by column and a
/// type meet the columns named alone. A line is held against the whole header.
#[test]
fn a_choice_of_columns_comes_first() {
    let dir = Dir::new("choice");
    let path = dir.file("a.csv", "id,crp,,crp,n\na,x,1,2,3\nb,NA,1,2,4\n");
    for infer in [InferTypes::Strict, InferTypes::Smart] {
        let (x, _) = read(
            &path,
            None,
            options().columns(["n", "id"]).infer_types(infer),
        )
        .unwrap();
        assert_eq!(
            (names(&x), kinds(&x)),
            (vec!["n", "id"], vec!["integer", "character"])
        );
        let OwnedColumn::Integer(n) = &x.columns()[0] else {
            panic!("integers")
        };
        assert_eq!(n[..], [3, 4]);
    }
    let code = |o| read(&path, None, o).unwrap_err().code().to_string();
    assert_eq!(code(options()), "header_unnamed");
    assert_eq!(code(options().columns(["idd"])), "unknown_column");
    assert_eq!(code(options().columns(["crp"])), "index_ambiguous");
    assert_eq!(
        code(options().columns(["n"]).keep_text_in(["id"])),
        "unknown_column"
    );
    let (x, _) = read_start(&path, options().columns(["n"]));
    assert_eq!(x, "n");
    let short = dir.file("b.csv", "id,crp\na,1\nb\n");
    assert_eq!(
        read(&short, None, options().columns(["id"]))
            .unwrap_err()
            .code(),
        "lines_unequal"
    );
    // The type of the read meets the columns named: a required one is missing.
    let of = dir.file("c.csv", "id,crp,site\na,0.3,b\n");
    let ty = labs(false);
    let refused = read(&of, Some(&ty), options().columns(["id", "crp"])).unwrap_err();
    let refused = format!("{refused:#}");
    assert!(refused.contains("site"), "{refused}");
    let all = options().columns(["site", "crp", "id"]);
    assert_eq!(
        names(&read(&of, Some(&ty), all).unwrap().0),
        ["id", "crp", "site"]
    );
}

/// The columns that a start of the file gives, joined by commas.
fn read_start(path: &Path, o: ReadTableOptions) -> (String, bool) {
    let start = read_table_start(path, &o, 1024).unwrap();
    (names(&start.table).join(","), start.is_guessed)
}

/// Of a file with a descriptor a choice gives what a selection of the whole table gives,
/// its type and its rules, and checks the cells of the columns named alone.
#[test]
fn a_choice_of_a_described_file_is_a_selection_of_its_table() {
    let dir = Dir::new("choice-described");
    let (x, path) = described(&dir, "x.csv");
    let every = names(&x);
    for asked in [vec![every[1]], vec![every[2], every[0]], every.clone()] {
        let (y, notes) = read(&path, None, options().columns(asked.clone())).unwrap();
        let (z, of) = x.select(&asked, &Settings::default()).unwrap();
        assert_eq!((names(&y), y.type_name()), (names(&z), z.type_name()));
        assert_eq!((y.metadata(), y.columns()), (z.metadata(), z.columns()));
        let mut changed = of.type_changed;
        if let Some(c) = &mut changed {
            c.function = "R8::read_table".to_string();
        }
        assert_eq!(
            (notes.rules_dropped, notes.type_changed),
            (of.rules_dropped, changed)
        );
        let start = read_table_start(&path, &options().columns(asked), 1024).unwrap();
        assert_eq!(names(&start.table), names(&z));
    }
    let text = std::fs::read_to_string(&path).unwrap();
    let last = text.trim_end().rfind(',').unwrap();
    std::fs::write(&path, format!("{}\n", &text[..=last])).unwrap();
    let last = every.last().unwrap();
    assert!(read(&path, None, options().columns([every[0]])).is_ok());
    let refused = read(&path, None, options().columns([*last])).unwrap_err();
    assert_eq!(refused.code(), "descriptor_cells");
}

/// The columns of a file that no read takes are listed with their forms, those of a choice
/// alone, and a file of texts has none.
#[cfg(feature = "parquet")]
#[test]
fn the_columns_that_do_not_read_are_listed() {
    let file = concat!(
        env!("CARGO_MANIFEST_DIR"),
        "/tests/fixtures/arrow_unread.parquet"
    );
    let of = |o: ReadTableOptions| {
        let columns = unread_columns(file, &o).unwrap();
        let columns = columns
            .into_iter()
            .map(|c| format!("{}: {}", c.name, c.form));
        columns.collect::<Vec<_>>()
    };
    assert_eq!(
        of(options()),
        [
            "s: lists or records",
            "l: lists or records",
            "ts: date-times in the old INT96 form"
        ]
    );
    assert_eq!(
        of(options().columns(["ts", "x"])),
        ["ts: date-times in the old INT96 form"]
    );
    let (x, _) = read(Path::new(file), None, options().columns(["x", "id"])).unwrap();
    assert_eq!((names(&x), x.rows()), (vec!["x", "id"], 2));
    let dir = Dir::new("unread");
    assert!(
        unread_columns(dir.file("a.csv", "a\n1\n"), &options())
            .unwrap()
            .is_empty()
    );
    let absent = unread_columns(dir.0.join("no.parquet"), &options()).unwrap_err();
    assert_eq!(absent.code(), "file_missing");
}

/// The condition of the text `text`.
fn condition(text: &str) -> Logic {
    use rtemis_r8::rules::{ExprPlace, NoSession, parse};
    parse(text, ExprPlace::Filter, &NoSession).unwrap()
}

/// `(path, options, table, condition) -> (read, filtered)`: the read of the file with the
/// condition that `??` decides in every row, and the filter of its `table`. The condition
/// alone gives both the same rows, or the same refusal of the rows where it is missing.
fn read_and_filtered(
    (path, ty): (&Path, Option<&TableType>),
    options: &ReadTableOptions,
    whole: &Table,
    text: &str,
) -> (Table, Table) {
    let settings = Settings::default();
    let both = |text: &str| {
        let read = read(path, ty, options.clone().filter(condition(text)));
        let filtered = whole.filter(&condition(text), &settings);
        (read.map(|x| x.0), filtered.map(|x| x.0))
    };
    let at = format!("{}: {text}", path.display());
    match both(text) {
        (Ok(read), Ok(filtered)) => assert_eq!(read, filtered, "{at}"),
        (Err(read), Err(filtered)) => {
            assert_eq!(read.code(), "condition_missing", "{at}: {read}");
            assert_eq!(read.to_string(), filtered.to_string(), "{at}");
        }
        other => panic!("{at}: {other:?}"),
    }
    let (read, filtered) = both(&format!("({text}) ?? false"));
    let of = |x: Result<Table, Error>| x.unwrap_or_else(|e| panic!("{at}: {e:#}"));
    (of(read), of(filtered))
}

/// Twelve visits as a CSV file and, in groups of 4 rows, as a Parquet file.
fn visits(dir: &Dir) -> Vec<PathBuf> {
    let text = "id,age,site,seen,crp\n\
                1,40,a,2024-01-01,0.5\n2,NA,b,2024-01-02,1.5\n3,41,a,2024-01-03,NA\n4,42,c,,2\n\
                5,66,a,2024-02-01,3\n6,67,NA,2024-02-02,4\n7,68,b,2024-02-03,5\n8,69,b,2024-02-04,6\n\
                9,50,c,2024-03-01,7\n10,NA,c,2024-03-02,8\n11,80,a,2024-03-03,9\n12,30,d,2024-03-04,10\n";
    let csv = dir.file("visits.csv", text);
    let mut paths = vec![csv.clone()];
    #[cfg(feature = "parquet")]
    {
        let (x, _) = read(&csv, None, options()).unwrap();
        paths.push(grouped(dir, "visits.parquet", &x, 4));
    }
    let _ = &mut paths;
    paths
}

/// The table `x` as a Parquet file of groups of `of_group` rows, without a descriptor.
#[cfg(feature = "parquet")]
fn grouped(dir: &Dir, name: &str, x: &Table, of_group: usize) -> PathBuf {
    use crate::parquet::{Column, TextCells, write_groups};
    struct Texts<'a>(&'a rtemis_r8::table::owned::TextColumn);
    impl TextCells for Texts<'_> {
        fn text(&self, i: usize) -> Option<&str> {
            self.0.get(i)
        }
    }
    let texts: Vec<Option<Texts<'_>>> = (x.columns().iter())
        .map(|c| match c {
            OwnedColumn::Character(t) => Some(Texts(t)),
            _ => None,
        })
        .collect();
    let columns: Vec<Column<'_>> = (x.columns().iter().zip(&texts))
        .map(|(c, t)| match (c, t) {
            (_, Some(t)) => Column::Text(t),
            (OwnedColumn::Integer(x), _) => Column::Integer(x),
            (OwnedColumn::Double(x), _) => Column::Double(x),
            (OwnedColumn::Date(x), _) => Column::Date(x),
            other => panic!("a column of the tests: {:?}", other.0),
        })
        .collect();
    let names: Vec<&str> = x.names().iter().collect();
    let path = dir.0.join(name);
    let file = std::fs::File::create(&path).unwrap();
    write_groups(file, &names, &columns, x.rows(), &[], of_group).unwrap();
    path
}

const CONDITIONS: [&str; 14] = [
    "age > 65",
    "age > 65 && site == \"b\"",
    "age < 45 || crp > 8",
    "age > 200",
    "age > 0",
    "id == 7",
    "id in [1, 12]",
    "site == \"d\"",
    "seen >= \"2024-03-01\"",
    "is_missing(age)",
    "!is_missing(age) && !is_missing(crp)",
    "crp > mean(crp, skip_missing = true)",
    "crp / id > 0.7",
    "true",
];

/// A read with a condition gives the table that a whole read and a filter give, of each
/// format, with a choice of columns that need not hold those of the condition.
#[test]
fn a_read_with_a_condition_is_the_whole_read_filtered() {
    let dir = Dir::new("condition");
    let settings = Settings::default();
    for path in visits(&dir) {
        let (whole, _) = read(&path, None, options()).unwrap();
        for text in CONDITIONS {
            let at = format!("{}: {text}", path.display());
            let (x, filtered) = read_and_filtered((&path, None), &options(), &whole, text);
            assert_eq!(x, filtered, "{at}");
            let (some, _) = filtered.select(&["site", "id"], &settings).unwrap();
            let o = options().columns(["site", "id"]);
            let decided = condition(&format!("({text}) ?? false"));
            assert_eq!(
                read(&path, None, o.filter(decided)).unwrap().0,
                some,
                "{at}"
            );
        }
    }
}

/// The types, the levels, and the original texts of a read with a condition are those of
/// the whole file, however few rows stay.
#[test]
fn a_condition_leaves_the_types_of_the_whole_file() {
    let dir = Dir::new("condition-types");
    // The last row makes `v` a column of texts, and `w` one of doubles.
    let text = "id,v,w,k\n1,10,1,a\n2,20,2,b\n3,x,2.5,a\n";
    let path = dir.file("x.csv", text);
    let settings = Settings::default();
    let o = || {
        options()
            .missing_strings_in("w", ["2"])
            .keep_text_in(["w"])
            .categoricals(Categoricals::new(5, 0))
    };
    let (whole, _) = read(&path, None, o()).unwrap();
    for text in ["id == 1", "id > 5"] {
        let (filtered, _) = whole.filter(&condition(text), &settings).unwrap();
        let (x, _) = read(&path, None, o().filter(condition(text))).unwrap();
        assert_eq!(x, filtered, "{text}");
        assert_eq!(x.metadata(), filtered.metadata(), "{text}");
    }
}

/// A condition over a column of whole numbers whose last row makes it one of doubles gives
/// the rows and the refusals of the whole table.
#[test]
fn a_condition_goes_on_where_whole_numbers_become_doubles() {
    let dir = Dir::new("condition-late");
    let path = dir.file(
        "x.csv",
        "id,n\n1,1\n2,2\n3,NA\n4,4\n5,2000000000\n6,6\n7,7.5\n",
    );
    let settings = Settings::default();
    let (whole, _) = read(&path, None, options()).unwrap();
    for text in [
        "n > 1",
        "n == 2 || n == 7.5",
        "n + n > 9",
        "n * n > 9",
        "n / 2 > 1",
        "n % 2 > 0",
        "-n < -3",
        "n > id",
        "!(n < 5)",
    ] {
        let (x, filtered) = read_and_filtered((&path, None), &options(), &whole, text);
        assert_eq!(x, filtered, "{text}");
    }
    // Exact in whole numbers, and refused of doubles.
    let inexact = condition("n * 2 == 4");
    let refused = whole.filter(&inexact, &settings).unwrap_err();
    let of_file = read(&path, None, options().filter(inexact)).unwrap_err();
    assert_eq!(of_file.code(), refused.code());
}

/// A cell that does not read refuses the read of its row alone, or of any row where the
/// condition reads its column.
#[test]
fn a_cell_of_a_row_left_out_is_not_checked() {
    let dir = Dir::new("condition-cells");
    let path = dir.file("x.csv", "id,crp,site\n1,2,a\n2,low,b\n3,4,a\n");
    let ty = labs(false);
    let of = |text: &str| read(&path, Some(&ty), options().filter(condition(text)));
    let (x, _) = of("site == \"a\"").unwrap();
    assert_eq!(
        (x.rows(), x.type_name().to_string()),
        (2, "t::Labs".to_string())
    );
    let refused = of("site == \"b\"").unwrap_err();
    assert_eq!(refused.code(), "cells_unread");
    assert!(format!("{refused:#}").contains("row 2"), "{refused:#}");
    assert_eq!(of("crp > 3").unwrap_err().code(), "cells_unread");
}

/// A cell that the type refuses is named by its row of the file.
#[test]
fn a_refused_cell_is_named_by_its_row_of_the_file() {
    let dir = Dir::new("condition-rows");
    let path = dir.file("x.csv", "id,crp,site\n1,2,a\n2,3,b\n1,4,a\n1,5,b\n");
    let o = options().filter(condition("crp > 3 || crp < 3"));
    let refused = read(&path, Some(&labs_of(false, true)), o).unwrap_err();
    // The rows of the host-neutral syntax are counted from 0.
    assert!(
        format!("{refused:#}").contains("at rows 2, 3"),
        "{refused:#}"
    );
}

/// A read with a condition over a `sensitive` or a `unique` column gives the rows of the
/// typed table, also none, and a refusal withholds the texts of the first.
#[test]
fn a_condition_over_a_marked_column_reads_a_typed_table() {
    let dir = Dir::new("condition-marks");
    let path = dir.file("x.csv", "id,crp,site\n1,2,a\n2,731.25,b\n3,,a\n");
    let ty = labs_of(true, true);
    let (whole, _) = read(&path, Some(&ty), options()).unwrap();
    for text in ["crp > 2", "id == \"1\"", "crp > 1000"] {
        let (x, filtered) = read_and_filtered((&path, Some(&ty)), &options(), &whole, text);
        assert_eq!(
            (&x, x.metadata()),
            (&filtered, filtered.metadata()),
            "{text}"
        );
        assert_eq!(x.type_name(), ty.name(), "{text}");
    }
    let refused = read(&path, Some(&ty), options().filter(condition("crp > 2"))).unwrap_err();
    assert_eq!(refused.code(), "condition_missing");
    assert!(!format!("{refused:#}").contains("731.25"), "{refused:#}");
    let path = dir.file("y.csv", "id,crp,site\n1,2,a\n2,low-zq,b\n");
    let refused = read(&path, Some(&ty), options().filter(condition("crp > 2"))).unwrap_err();
    assert_eq!(refused.code(), "cells_unread");
    assert!(!format!("{refused:#}").contains("low-zq"), "{refused:#}");
}

/// A condition that does not fit the file is refused as a filter of its table refuses it.
#[test]
fn a_condition_that_does_not_fit_the_file_is_refused() {
    let dir = Dir::new("condition-refused");
    for path in visits(&dir) {
        let (whole, _) = read(&path, None, options()).unwrap();
        for text in ["agee > 65", "site > 3", "id", "id * 2147483647 > 0"] {
            let by_filter = whole.filter(&condition(text), &Settings::default());
            let by_filter = by_filter.unwrap_err();
            let o = options().filter(condition(text));
            let refused = read(&path, None, o.clone()).unwrap_err();
            assert_eq!(refused.code(), by_filter.code(), "{text}");
            assert_eq!(format!("{refused}"), format!("{by_filter}"), "{text}");
            // The columns of the file are known where a choice leaves them out.
            let refused = read(&path, None, o.columns(["seen"])).unwrap_err();
            assert_eq!(refused.code(), by_filter.code(), "{text}");
        }
        let unknown = options().columns(["idd"]).filter(condition("id > 1"));
        let unknown = read(&path, None, unknown).unwrap_err();
        assert_eq!(unknown.code(), "unknown_column");
    }
}

/// The refusal of a condition over a file that is read in parts counts the missing values
/// and the `NaN` of every part.
#[test]
fn a_condition_counts_missing_values_and_nan_of_every_part() {
    let dir = Dir::new("condition-nan");
    let mut csv = String::from("id,crp,site\n1,,a\n2,-1,a\n");
    csv.extend((3..400_000).map(|i| format!("{i},5,b\n")));
    csv.push_str("400000,NaN,a\n400001,,b\n400002,-1,a\n");
    let path = dir.file("x.csv", &csv);
    let ty = labs_of(false, true);
    let (x, _) = read(&path, Some(&ty), options()).unwrap();
    for text in ["nan_to_missing(crp) > 0", "nan_to_missing(sqrt(crp)) > 0"] {
        let (y, filtered) = read_and_filtered((&path, Some(&ty)), &options(), &x, text);
        assert_eq!(y, filtered, "{text}");
    }
}

/// A group stays unread where the statistics show that the condition is false in each of its
/// rows: also one that holds a missing cell where `??` decides it, and otherwise one without.
#[cfg(feature = "parquet")]
#[test]
fn a_group_that_the_statistics_exclude_is_not_read() {
    use parquet::file::reader::{FileReader, SerializedFileReader};
    let dir = Dir::new("condition-groups");
    let csv = "id,age\n1,40\n2,NA\n3,70\n4,NA\n";
    let (x, _) = read(&dir.file("x.csv", csv), None, options()).unwrap();
    let path = grouped(&dir, "x.parquet", &x, 2);
    let (whole, _) = read(&path, None, options()).unwrap();
    let (y, filtered) = read_and_filtered((&path, None), &options(), &whole, "age > 65");
    assert_eq!((&y, y.rows()), (&filtered, 1));
    // Whether a read with the condition `text` skips the rows of a group.
    let skipped = |text: &str| {
        let (_, notes) = read(&path, None, options().filter(condition(text))).unwrap();
        let said: Vec<String> = notes
            .diagnostics(&Neutral)
            .iter()
            .map(|d| d.render(&Neutral))
            .collect();
        said.join("\n").contains("The read skipped 2 rows")
    };
    assert!(skipped("age > 65 ?? false"));
    assert!(skipped("id > 2"));
    assert!(!skipped("age > 65 ?? true"));
    // A refusal of the condition names the row of the file.
    let divides = condition("age > 65 && id * 2147483647 > 0");
    let by_filter = whole.filter(&divides, &Settings::default()).unwrap_err();
    let by_read = read(&path, None, options().filter(divides)).unwrap_err();
    assert_eq!(format!("{by_read}"), format!("{by_filter}"));
    // The first group is damaged, which a whole read alone meets.
    let file = SerializedFileReader::new(std::fs::File::open(&path).unwrap()).unwrap();
    let mut bytes = std::fs::read(&path).unwrap();
    for column in file.metadata().row_group(0).columns() {
        let (start, length) = column.byte_range();
        bytes[start as usize..(start + length) as usize].fill(0xFF);
    }
    std::fs::write(&path, bytes).unwrap();
    let of = |text: &str| read(&path, None, options().filter(condition(text)));
    assert_eq!(of("age > 65 ?? false").unwrap().0, filtered);
    assert_eq!(of("id > 2").unwrap().0.rows(), 2);
    // The group whose missing cell refuses the condition is read.
    assert_eq!(of("age > 65").unwrap_err().code(), "file_unreadable");
    assert_eq!(
        read(&path, None, options()).unwrap_err().code(),
        "file_unreadable"
    );
}

/// A file with a descriptor gives the rows of the table that it describes, with its type
/// and its facts.
#[test]
fn a_condition_reads_a_described_file() {
    let dir = Dir::new("condition-described");
    let ty = labs(false);
    let csv = dir.file("x.csv", "id,crp,site\nu,1,b\nv,2,a\nw,3,b\n");
    let (x, _) = read(&csv, Some(&ty), options()).unwrap();
    let settings = Settings::default();
    let mut names = vec!["y.csv"];
    if cfg!(feature = "parquet") {
        names.push("y.parquet");
    }
    for name in names {
        let path = dir.0.join(name);
        write_table(&x, &path, &WriteTableOptions::default().descriptor(true)).unwrap();
        let rule = condition("site == \"b\"");
        let (whole, _) = read(&path, None, options()).unwrap();
        let (filtered, _) = whole.filter(&rule, &settings).unwrap();
        let (y, _) = read(&path, None, options().filter(rule)).unwrap();
        assert_eq!(y, filtered, "{name}");
        assert_eq!(y.type_name(), x.type_name(), "{name}");
        assert_eq!(y.metadata(), filtered.metadata(), "{name}");
    }
}

/// A first line that looks like a row is refused with both calls, which read the file.
#[test]
fn a_first_line_that_looks_like_a_row_needs_the_header_stated() {
    let dir = Dir::new("header");
    let path = dir.file("visits.csv", "p01,63\np02,41\n");
    let refused = read(&path, None, options())
        .unwrap_err()
        .diagnostic(&RSyntax);
    assert_eq!(refused.code, "header_unclear");
    let detail = refused.detail.unwrap_or_default();
    assert_eq!(detail, "  line 1: p01,63\n  line 2: p02,41");
    assert_eq!(refused.suggestions.len(), 2);
    let (rows, notes) = read(&path, None, options().header(false)).unwrap();
    assert_eq!((names(&rows), rows.rows()), (vec!["x_1", "x_2"], 2));
    assert!(notes.is_empty());
    let (row, _) = read(&path, None, options().header(true)).unwrap();
    assert_eq!((names(&row), row.rows()), (vec!["p01", "63"], 1));
    // The columns that the call names are those of the first line.
    let (chosen, _) = read(&path, None, options().columns(["63"])).unwrap();
    assert_eq!(chosen.rows(), 1);
    // The start of the file is refused as the whole is.
    assert!(read_table_start(&path, &options(), 14).is_err());
    let start = read_table_start(&path, &options().header(false), 14).unwrap();
    assert_eq!(names(&start.table), ["x_1", "x_2"]);
}

/// The notes state a file of one line and the columns whose form a read leaves as text.
#[test]
fn the_notes_state_what_a_read_leaves() {
    let dir = Dir::new("left");
    let codes = |name: &str, text: &str| {
        let (_, notes) = read(&dir.file(name, text), None, options()).unwrap();
        let said = notes.diagnostics(&RSyntax);
        said.into_iter().map(|d| d.code).collect::<Vec<_>>()
    };
    assert_eq!(codes("one.csv", "id,crp\n"), ["header_only"]);
    assert_eq!(
        codes("left.csv", "id;crp;visit\na;0,3;31/12/2024\n"),
        ["delimiter_found", "read_as_text", "read_as_text"]
    );
}

#[test]
fn limits_in_gives_a_column_its_own_factors() {
    let dir = Dir::new("limits-in");
    let path = dir.file("labs.csv", "id,crp,site\na,<4,b\nb,>8,a\n");
    let ty = labs(false);
    let own = Limits::new(Some(1.0), None).unwrap();
    let every = Limits::new(Some(0.5), Some(2.0)).unwrap();
    // The factor of the other side is that of every column.
    let crp = |o: ReadTableOptions| {
        let (x, _) = read(&path, Some(&ty), o).unwrap();
        match &x.columns()[1] {
            OwnedColumn::Double(v) => v.to_vec(),
            c => panic!("{c:?}"),
        }
    };
    assert_eq!(crp(options().limits(every)), [2.0, 16.0]);
    assert_eq!(
        crp(options().limits(every).limits_in("crp", own)),
        [4.0, 16.0]
    );

    // A column that the file lacks, and a file whose descriptor states how its cells read.
    let e = read(&path, None, options().limits_in("ldl", own)).unwrap_err();
    let d = e.diagnostic(&RSyntax);
    assert_eq!(
        (&*d.code, d.argument.as_deref()),
        ("unknown_column", Some("limits_in"))
    );
    let (x, _) = read(&path, None, options()).unwrap();
    let described = dir.0.join("described.csv");
    let o = WriteTableOptions::default().descriptor(true);
    write_table(&x, &described, &o).unwrap();
    let e = read(&described, None, options().limits_in("crp", own)).unwrap_err();
    assert_eq!(e.diagnostic(&RSyntax).code, "descriptor_option");
}

#[test]
fn a_read_in_two_steps_keeps_the_cells_of_a_failure() {
    let dir = Dir::new("two-steps");
    let path = dir.file("labs.csv", "id,crp,site\na,1.5,a\nb,low,b\nc,high,b\n");
    let ty = labs(false);
    let o = options().report(1);
    let call = ReadCall {
        function: "R8::check_file",
        path: &path,
        label: "~/labs.csv",
        ty: Some(&ty),
        options: &o,
    };
    let settings = Settings::default();
    let cells = call.cells(&settings).unwrap();
    assert_eq!(cells.header().names(), ["id", "crp", "site"]);
    assert_eq!(cells.specs().len(), 3);
    let found = cells.columns();
    // Every row, two texts that do not read, one of their cells by the limit, and a profile
    // of each column.
    assert_eq!(
        (found.rows, found.unread.len(), found.unread_cells.len()),
        (3, 2, 1)
    );
    assert_eq!(found.profiles.len(), 3);
    let report = ReportCall::CheckFile {
        file: "files[[1]]",
        ty: "Labs",
    };
    let with = |report| cells.failure(report).unwrap().error(call.function);
    let d = with(Some(report)).diagnostic(&RSyntax);
    assert!(d.headline.contains("~/labs.csv"), "{}", d.headline);
    let calls: Vec<String> = d.suggestions.iter().map(|s| s.text(&RSyntax)).collect();
    let call_of_report = "r8check_file(files[[1]], Labs) gives a report";
    assert!(calls.iter().any(|s| s == call_of_report), "{calls:?}");
    // read_table() gives the same error without the call.
    let e = read(&path, Some(&ty), options()).unwrap_err();
    let said = e.diagnostic(&RSyntax).headline;
    assert_eq!(
        said.replace(&path.display().to_string(), "~/labs.csv"),
        with(None).diagnostic(&RSyntax).headline
    );

    // The refusal of the memory names the function of the call.
    let mut little = Settings::default();
    little.memory_limit = MemoryLimit::Bytes(1);
    let d = call.cells(&little).unwrap_err().diagnostic(&RSyntax);
    assert_eq!(d.function.as_deref(), Some(call.function));

    // Cells of the condition that do not read: the columns of the condition alone.
    let near = options().filter(condition("crp > 1")).report(5);
    let call_near = ReadCall {
        options: &near,
        ..call
    };
    let cells = call_near.cells(&settings).unwrap();
    assert_eq!(cells.header().names(), ["crp"]);
    assert_eq!(cells.columns().unread_cells.len(), 2);

    // A file whose every cell reads has no failure, and gives the table of read_table().
    let path = dir.file("labs.csv", "id,crp,site\na,1.5,a\n");
    let call = ReadCall {
        path: &path,
        ..call
    };
    let cells = call.cells(&settings).unwrap();
    assert!(cells.failure(None).is_none());
    let (x, _) = cells.into_table(&settings).unwrap();
    assert!(x == read(&path, Some(&ty), options()).unwrap().0);
}

/// A factor whose levels are its cells has no level where every cell is missing, and is
/// refused before the cells of another column that do not read.
#[test]
fn a_factor_without_a_level_is_refused_before_cells_that_do_not_read() {
    let column =
        |name: &str, ty: FieldType| ColumnDef::new(FieldDef::new(Name::new(name).unwrap(), ty));
    let ty = declared(vec![
        column("crp", FieldType::Double(Default::default())),
        column("site", build::factor_open(false, true)),
    ]);
    let dir = Dir::new("no-level");
    let code = |text: &str| {
        let path = dir.file("labs.csv", text);
        let e = read(&path, Some(&ty), options()).unwrap_err();
        e.diagnostic(&RSyntax).code
    };
    assert_eq!(code("crp,site\nlow,a\n"), "cells_unread");
    assert_eq!(code("crp,site\n1.5,NA\n"), "factor_no_levels");
    assert_eq!(code("crp,site\nlow,NA\n"), "factor_no_levels");
}

/// A type that a call states without a name gives a raven in the order of the file, with the
/// type's columns, facts, and rules, and is checked as another type.
#[test]
fn a_type_without_a_name_gives_a_raven_with_its_types_and_rules() {
    let low = RuleDef {
        id: Some(Name::new("low").unwrap()),
        invariant: condition("crp < 10"),
        when: None,
        description: None,
        inherited_from: None,
    };
    let def = labs_of(true, true).def().clone();
    let ty = FieldType::Table {
        columns: def.columns.into(),
        open: true,
        rules: vec![low].into(),
    };
    let ty = TableType::unnamed(&ty).unwrap();
    assert!(ty.is_unnamed() && !ty.is_raven());
    assert!(TableType::unnamed(&FieldType::Date).is_none());

    let dir = Dir::new("unnamed");
    let path = dir.file("labs.csv", "n,site,crp,id\n1,a,0.5,x\n2,b,1.5,y\n");
    let (x, notes) = read(&path, Some(&ty), options()).unwrap();
    assert!(x.table_type().is_raven() && notes.is_empty());
    assert_eq!(names(&x), ["n", "site", "crp", "id"]);
    assert_eq!(x.metadata().rules().len(), 1);
    let sensitive = x.sensitive_columns();
    assert_eq!(
        sensitive.iter().map(|(n, _)| &**n).collect::<Vec<_>>(),
        ["crp"]
    );

    // A value that a rule refuses, and a cell that does not read, whose message names the
    // function that states the type.
    let path = dir.file("high.csv", "site,crp,id\na,0.5,x\nb,15,y\n");
    let e = read(&path, Some(&ty), options()).unwrap_err();
    assert!(matches!(e.why(), TableError::Invalid(_)));
    let path = dir.file("text.csv", "site,crp,id\na,low,x\n");
    let e = read(&path, Some(&ty), options()).unwrap_err();
    let said = e.diagnostic(&RSyntax).headline;
    assert!(said.contains("type_table()"), "{said}");
}

/// A host that builds its own vectors admits their memory, and states the message of the
/// read after them.
#[test]
fn a_host_admits_its_vectors_and_words_the_message_after_them() {
    let dir = Dir::new("host");
    let path = dir.file("labs.csv", "id,crp\na,0.5\nb,1.5\n");
    let o = options().columns(["crp"]);
    let call = ReadCall {
        function: FUNCTION,
        path: &path,
        label: "labs.csv",
        ty: None,
        options: &o,
    };
    let settings = Settings::default();
    let mut cells = call.cells(&settings).unwrap();
    cells.admit(Layout::R).unwrap();
    let (x, notes, said) = cells.into_table_and_message(&settings).unwrap();
    assert!(notes.is_empty());
    let d = said.record(
        x.table_type(),
        (2, 1),
        Some("A line.".to_string()),
        &RSyntax,
    );
    assert!(d.headline.contains("labs.csv"), "{}", d.headline);
    // What the read found of the file stands in the one message, and in the notes of a
    // host without it.
    let semicolons = dir.file("semicolons.csv", "id;crp\na;0.5\n");
    let of = ReadCall {
        path: &semicolons,
        ..call
    };
    let read = || of.cells(&settings).unwrap();
    let (y, notes, said) = read().into_table_and_message(&settings).unwrap();
    assert!(notes.is_empty());
    let one = said.record(y.table_type(), (1, 1), None, &RSyntax);
    assert!(format!("{one:?}").contains(';'), "{one:?}");
    assert_eq!(read().into_table(&settings).unwrap().1.worded.len(), 1);
    let columns = x.into_columns();
    assert!(matches!(&columns[..], [OwnedColumn::Double(v)] if v.to_vec() == [0.5, 1.5]));

    let mut little = call.cells(&settings).unwrap();
    little.memory = ReadMemory::new(MemoryLimit::Bytes(1), FUNCTION, "labs.csv", Source::File);
    let refused = little.admit(Layout::R).unwrap_err().diagnostic(&RSyntax);
    assert_eq!(refused.code, "read_memory");
}

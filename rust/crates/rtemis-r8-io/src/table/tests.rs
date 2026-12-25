use std::path::PathBuf;

use rtemis_r8::ir::build;
use rtemis_r8::ir::{ColumnDef, FieldDef, FieldType, TableDef, TypeDef};
use rtemis_r8::memory::MemoryLimit;
use rtemis_r8::name::{Name, QualifiedName};
use rtemis_r8::problem::{Neutral, ValuesHidden};
use rtemis_r8::registry::Registry;

use super::*;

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
    let column = |name: &str, ty: FieldType, sensitive: bool| {
        let ty = build::with_na(ty, true);
        let mut field = FieldDef::new(Name::new(name).unwrap(), ty);
        field.sensitive = sensitive;
        ColumnDef::new(field)
    };
    let site = ["b", "a"].map(Box::from).into();
    let def = TypeDef::from(TableDef {
        name: Name::new("Labs").unwrap(),
        description: Default::default(),
        version: 1,
        columns: vec![
            column("id", FieldType::Character(Default::default()), false),
            column("crp", FieldType::Double(Default::default()), sensitive),
            column("site", build::factor_of(site, false, false).unwrap(), false),
        ],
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
    assert_eq!(said.len(), 1);
    assert_eq!(said[0].code, "texts_missing");
    assert!(said[0].headline.ends_with("\"NA\" in 1 cell of `n`."));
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
    let o = options().time_zone("Europe/Athens").na_strings(["-"]);
    let (x, _) = read(&path, None, o).unwrap();
    let OwnedColumn::DateTime(at) = &x.columns()[0] else {
        panic!("a column of date-times")
    };
    assert_eq!(at.zone(), Some("Europe/Athens"));
    let (x, _) = read(&path, None, options().infer_types(InferTypes::None)).unwrap();
    assert_eq!(kinds(&x), ["character", "character"]);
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
/// not; `recode_in` and `na_strings_in` complete it.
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
        .na_strings_in("crp", ["<0.3"]);
    let (x, notes) = read(&path, Some(&ty), o).unwrap();
    let OwnedColumn::Double(crp) = &x.columns()[1] else {
        panic!("a column of doubles")
    };
    assert!(crate::is_missing_double(crp[0]) && crp[1] == 9.0);
    assert_eq!(notes.diagnostics(&Neutral)[0].code, "texts_missing");
    let o = options().na_strings_in("crq", ["-"]);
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
        code(&dir.file("x.csv.gz", "a\n1\n"), options()),
        "file_unreadable"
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

/// A file with a descriptor is refused, since its types would be lost, unless the
/// call leaves the descriptor out.
#[test]
fn a_file_with_a_descriptor_is_refused_unless_it_is_left_out() {
    let dir = Dir::new("described");
    let path = dir.file("x.csv", "a\n1\n");
    dir.file("x.csv.r8h", "");
    let refused = read(&path, None, options()).unwrap_err();
    assert_eq!(refused.code(), "file_unreadable");
    let text = format!("{refused:#}");
    assert!(
        text.contains("x.csv.r8h") && text.contains("descriptor = "),
        "{text}"
    );
    assert_eq!(
        read(&path, None, options().descriptor(false))
            .unwrap()
            .0
            .rows(),
        1
    );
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

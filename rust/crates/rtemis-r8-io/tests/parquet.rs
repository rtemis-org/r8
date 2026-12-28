//! Parquet files: those of other writers, and those that the crate writes.

#![cfg(feature = "parquet")]

mod columns;
use columns::{Column, codes, date_time, logical};
use rtemis_r8_io::parquet::{Column as Out, Parquet, ParquetError, TextCells, write_parquet};
use rtemis_r8_io::{
    ColumnSpec, ColumnsRead, Kind, MISSING_DATETIME, MISSING_INTEGER, ReadError, ReadOptions,
    Scalar, Zone, missing_double,
};

fn fixture(name: &str) -> String {
    format!("{}/tests/fixtures/{name}", env!("CARGO_MANIFEST_DIR"))
}

fn read_as(
    path: &str,
    kind: impl Fn(&str) -> Kind,
    options: &ReadOptions,
) -> (Vec<String>, ColumnsRead) {
    let p = Parquet::open(path).unwrap();
    let specs: Vec<ColumnSpec> = p
        .header()
        .iter()
        .map(|h| ColumnSpec::new(kind(h)).missing(vec![String::new(), "NA".to_string()]))
        .collect();
    (
        p.header().to_vec(),
        p.read(&specs, options)
            .or_else(ReadError::into_columns)
            .unwrap(),
    )
}

fn inferred(path: &str) -> Vec<(String, Column)> {
    // The column `d` holds NaN, which a column of declared doubles reads.
    let kind = |h: &str| if h == "d" { Kind::Double } else { Kind::Infer };
    let (h, r) = read_as(path, kind, &ReadOptions::default());
    assert!(r.unread.is_empty());
    h.into_iter().zip(r.columns).collect()
}

fn column<'a>(of: &'a [(String, Column)], name: &str) -> &'a Column {
    &of.iter().find(|(h, _)| h == name).unwrap().1
}

fn texts(c: &Column) -> Vec<Option<&str>> {
    let Column::Character(x) = c else {
        panic!("a column of text: {c:?}")
    };
    (0..x.len()).map(|i| x.get(i)).collect()
}

fn doubles(c: &Column) -> Vec<Option<f64>> {
    let Column::Double(x) = c else {
        panic!("a column of doubles: {c:?}")
    };
    x.iter()
        .map(|v| (v.to_bits() != missing_double().to_bits()).then_some(*v))
        .collect()
}

const NA: i32 = MISSING_INTEGER;
const TS: i64 = 1_580_464_800_000_000;

#[test]
fn the_files_of_arrow_read_as_their_types() {
    let codecs: &[&str] = if cfg!(feature = "parquet-zstd") {
        &["snappy", "zstd", "gzip"]
    } else {
        &["snappy", "gzip"]
    };
    for codec in codecs {
        let c = inferred(&fixture(&format!("arrow_{codec}.parquet")));
        assert_eq!(*column(&c, "i"), Column::Integer(vec![1, NA, 3].into()));
        let d = doubles(column(&c, "d"));
        assert!(d[0] == Some(1.5) && d[1].unwrap().is_nan() && d[2].is_none());
        // A string is a quoted text: "" is a text.
        assert_eq!(texts(column(&c, "s")), [Some("a"), None, Some("")]);
        assert_eq!(*column(&c, "b"), logical(vec![1, NA, 0]));
        assert_eq!(*column(&c, "dt"), Column::Date(vec![18292, NA, -1].into()));
        assert_eq!(
            *column(&c, "ts"),
            date_time(vec![TS, MISSING_DATETIME, TS + 500_000])
        );
        // A dictionary is an encoding: the factor of R is a text.
        assert_eq!(texts(column(&c, "f")), [Some("lo"), Some("hi"), None]);
        assert_eq!(*column(&c, "i64"), Column::Integer(vec![1, 2, NA].into()));
        // 2^40 is beyond R8's integers and within 2^53.
        assert_eq!(
            doubles(column(&c, "big")),
            [Some(1_099_511_627_776.0), Some(1.0), Some(2.0)]
        );
        // A timestamp not adjusted to UTC is a civil date-time.
        assert_eq!(
            *column(&c, "naive"),
            Column::CivilDatetime(vec![TS, MISSING_DATETIME, 1_609_459_200_000_000].into())
        );
        assert_eq!(
            *column(&c, "ns"),
            date_time(vec![TS, MISSING_DATETIME, 1_609_459_200_000_000])
        );
        assert_eq!(doubles(column(&c, "dec")), [Some(1.25), None, Some(3.0)]);
    }
}

#[test]
fn the_files_of_nanoparquet_and_duckdb_read() {
    let c = inferred(&fixture("nano.parquet"));
    assert_eq!(*column(&c, "i"), Column::Integer(vec![1, NA, 3].into()));
    assert_eq!(texts(column(&c, "f")), [Some("lo"), Some("hi"), None]);
    assert_eq!(
        *column(&c, "ts"),
        date_time(vec![TS, MISSING_DATETIME, TS + 500_000])
    );
    let c = inferred(&fixture("duck_flat.parquet"));
    assert_eq!(*column(&c, "a"), Column::Integer(vec![1, NA].into()));
    // DECIMAL(10, 2) is a double, DECIMAL(5, 0) a whole number.
    assert_eq!(doubles(column(&c, "dec")), [Some(2.5), Some(-0.01)]);
    assert_eq!(*column(&c, "d0"), Column::Integer(vec![7, NA].into()));
    assert_eq!(doubles(column(&c, "big")), [Some(123_456_789_012.34), None]);
    assert_eq!(
        *column(&c, "ts"),
        Column::CivilDatetime(vec![1_577_872_800_000_000, MISSING_DATETIME].into())
    );
}

#[test]
fn a_clock_reading_is_an_instant_of_the_zone() {
    let options = ReadOptions::default().zone(Some(Zone::from_name("America/New_York").unwrap()));
    let (h, r) = read_as(&fixture("duck_flat.parquet"), |_| Kind::Infer, &options);
    let ts = h.iter().position(|n| n == "ts").unwrap();
    // 10:00 in New York on 2020-01-01 is 15:00 UTC.
    assert_eq!(
        r.columns[ts],
        date_time(vec![
            1_577_872_800_000_000 + 5 * 3_600_000_000,
            MISSING_DATETIME
        ])
    );
}

/// A column of Arrow's type Null is that of a CSV column without a value, a logical one,
/// and a 16-bit float is the double of its value.
#[test]
fn a_column_of_nulls_and_one_of_half_floats_read() {
    let path = fixture("pandas_null_half.parquet");
    let c = inferred(&path);
    assert_eq!(*column(&c, "id"), Column::Integer(vec![1, 2, 3, 4].into()));
    assert_eq!(*column(&c, "none"), logical(vec![NA; 4]));
    // The least subnormal, a value that 10 bits round, and the greatest.
    let halves = [
        Some(2f64.powi(-24)),
        None,
        Some(0.0999755859375),
        Some(-65504.0),
    ];
    assert_eq!(doubles(column(&c, "half")), halves);
    let kind = |h: &str| match h {
        "none" => Kind::Date,
        _ => Kind::Infer,
    };
    let (h, r) = read_as(&path, kind, &ReadOptions::default());
    let none = h.iter().position(|n| n == "none").unwrap();
    assert_eq!(r.columns[none], Column::Date(vec![NA; 4].into()));
}

/// The columns that a refusal suggests to read are read by the call that it gives.
#[test]
fn the_columns_that_a_refusal_suggests_read() {
    let path = fixture("arrow_unread.parquet");
    let Err(ParquetError::Columns(c)) = Parquet::open(&path) else {
        panic!("the file opens");
    };
    assert_eq!(c.read, ["id", "x"]);
    let p = Parquet::open_columns(&path, Some(&c.read)).unwrap();
    let specs = vec![ColumnSpec::new(Kind::Infer); 2];
    let read = p.read(&specs, &ReadOptions::default()).unwrap();
    assert_eq!(read.columns.len(), 2);
}

/// A file that holds columns that R8 does not read is refused as it opens,
/// with every such column, its form, and the Arrow type that a reader through
/// Arrow gives it, and the number of those that read.
#[test]
fn a_file_with_columns_without_an_r8_kind_is_refused_with_each() {
    use rtemis_r8::problem::ArrowType;
    use rtemis_r8_io::parquet::UnreadColumn;
    let refused = |name: &str| match Parquet::open(&fixture(name)) {
        Err(ParquetError::Columns(c)) => (c.unread, c.read),
        Err(e) => panic!("{name}: {e}"),
        Ok(_) => panic!("{name} opens"),
    };
    let column = |n: &str, f: &str, arrow: ArrowType| UnreadColumn {
        name: n.to_string(),
        form: f.to_string(),
        arrow,
    };
    assert_eq!(
        refused("arrow_unread.parquet"),
        (
            vec![
                column("s", "lists or records", ArrowType::Nested),
                column("l", "lists or records", ArrowType::Nested),
                column(
                    "ts",
                    "date-times in the old INT96 form",
                    ArrowType::Timestamp
                ),
            ],
            vec!["id".to_string(), "x".to_string()]
        )
    );
    for (file, name, form, arrow) in [
        (
            "duck_nested.parquet",
            "lst",
            "lists or records",
            ArrowType::Nested,
        ),
        ("duck_blob.parquet", "bin", "binary data", ArrowType::Binary),
        ("duck_time.parquet", "tm", "times of day", ArrowType::Time),
    ] {
        let (unread, _) = refused(file);
        assert!(
            unread.contains(&column(name, form, arrow)),
            "{file}: {unread:?}"
        );
    }
    assert!(matches!(
        Parquet::open(&fixture("README.md")),
        Err(ParquetError::File(_))
    ));
}

/// A choice reads the columns that it names, in the order given, past the nested columns
/// that stand between them, and refuses a column that does not read, with what it reads
/// of the choice, and a name that the file lacks.
#[test]
fn a_choice_of_columns_reads_the_others_of_a_file() {
    let names = |of: &[&str]| of.iter().map(|n| n.to_string()).collect::<Vec<_>>();
    let open =
        |of: &[&str]| Parquet::open_columns(&fixture("arrow_unread.parquet"), Some(&names(of)));
    let p = open(&["x", "id"]).unwrap();
    assert_eq!(p.header(), names(&["x", "id"]));
    assert_eq!(p.columns().of_file().len(), 5);
    let specs = vec![ColumnSpec::new(Kind::Infer); 2];
    let read = p.read(&specs, &ReadOptions::default()).unwrap();
    assert_eq!(doubles(&read.columns[0]), [Some(1.5), Some(2.5)]);
    assert!(matches!(&read.columns[1], Column::Integer(x) if x[..] == [1, 2]));
    // The read holds the stored cells of one column at a time.
    let need = |of: &[&str]| open(of).unwrap().stored_need().total();
    assert_eq!(need(&["x", "id"]), need(&["x"]).max(need(&["id"])));
    match open(&["x", "ts"]) {
        Err(ParquetError::Columns(c)) => {
            assert_eq!((c.unread.len(), &c.read), (1, &names(&["x"])));
            let d = rtemis_r8_io::records::columns_unread_record(&c, &rtemis_r8::problem::RSyntax);
            assert!(d.headline.starts_with("`columns` names 1 column of `"));
            assert_eq!(d.suggestions.len(), 1);
        }
        _ => panic!("INT96 does not read"),
    }
    for asked in [&["idd"][..], &["x", "x"]] {
        assert!(matches!(open(asked), Err(ParquetError::Choice(_))));
    }
}

/// The record names the first ten columns with their forms and counts the others, and
/// suggests the call that reads the columns that r8 reads, by name, or the first three of
/// more than ten. R's second suggestion reads through arrow every column whose Arrow type
/// has an r8 kind, where the call reads fewer: the columns other than those left out, by
/// name, or by a test of their Arrow types where more than ten are left out, and the whole
/// file where none is. A file whose every column is left out has no suggestion.
#[test]
fn the_refusal_of_unread_columns_suggests_a_read_of_the_others() {
    use rtemis_r8::problem::{ArrowType, Neutral, RSyntax, Syntax};
    use rtemis_r8_io::parquet::{ColumnsUnread, UnreadColumn};
    let columns_unread_record = |unread: &[UnreadColumn], read: usize, s: &dyn Syntax| {
        let c = ColumnsUnread {
            file: "f.parquet".into(),
            unread: unread.to_vec(),
            read: (1..=read).map(|i| format!("c{i}")).collect(),
            is_chosen: false,
        };
        rtemis_r8_io::records::columns_unread_record(&c, s)
    };
    let column = |n: String, f: &str, arrow: ArrowType| UnreadColumn {
        name: n,
        form: f.to_string(),
        arrow,
    };
    let few = vec![
        column("s".into(), "lists or records", ArrowType::Nested),
        column(
            "ts".into(),
            "date-times in the old INT96 form",
            ArrowType::Timestamp,
        ),
    ];
    assert_eq!(
        columns_unread_record(&few, 3, &RSyntax).render(&RSyntax),
        "`f.parquet` holds 2 columns that R8 does not read, and 3 that it reads. \
         [file_unreadable]\n  \
         `s`   lists or records\n  \
         `ts`  date-times in the old INT96 form\n  \
         Suggestion: r8read_table(\"f.parquet\", columns = c(\"c1\", \"c2\", \"c3\")) reads \
         the other columns;\n              \
         read through Arrow the columns whose Arrow type has an R8 kind, then \
         set their types: d <- arrow::open_dataset(\"f.parquet\"); x <- as.data.frame(d[, \
         setdiff(names(d), c(\"s\"))]); r8set_types(x, types = )"
    );
    // A host without Arrow gets the call alone, of the first three of many columns.
    let d = columns_unread_record(&few, 12, &Neutral);
    assert_eq!(d.suggestions.len(), 1);
    assert_eq!(
        d.suggestions[0].text(&Neutral),
        "read_table(\"f.parquet\", columns = [\"c1\", \"c2\", \"c3\"]) reads 3 of \
         those 12 columns; name more of them to read more"
    );
    // Every unread column has an R8 kind through Arrow: the whole file reads.
    let kinds = vec![column(
        "ts".into(),
        "date-times in the old INT96 form",
        ArrowType::Timestamp,
    )];
    let code = columns_unread_record(&kinds, 0, &RSyntax).suggestions[0].text(&RSyntax);
    assert!(
        code.ends_with("x <- arrow::read_parquet(\"f.parquet\"); r8set_types(x, types = )"),
        "{code}"
    );
    let many: Vec<UnreadColumn> = (1..=12)
        .map(|i| column(format!("n{i}"), "lists or records", ArrowType::Nested))
        .collect();
    let d = columns_unread_record(&many, 11, &RSyntax);
    let detail = d.detail.unwrap();
    assert!(
        detail.contains("`n10`") && !detail.contains("`n11`"),
        "{detail}"
    );
    assert!(detail.ends_with("  and 2 other columns"), "{detail}");
    let code = d.suggestions[1].text(&RSyntax);
    assert!(
        code.contains("names(d)[vapply(d$schema$fields, function(f) f$type$num_fields == 0L, NA)]")
            && !code.contains("n11"),
        "{code}"
    );
    // The test of the Arrow types names the groups that are left out.
    let mut mixed = many.clone();
    mixed.push(column("tm".into(), "times of day", ArrowType::Time));
    mixed.push(column("b".into(), "binary data", ArrowType::Binary));
    let code = columns_unread_record(&mixed, 11, &RSyntax).suggestions[1].text(&RSyntax);
    assert!(
        code.contains(
            "function(f) f$type$num_fields == 0L && !inherits(f$type, c(\"Time32\", \
             \"Time64\", \"Binary\", \"LargeBinary\", \"FixedSizeBinary\"))"
        ),
        "{code}"
    );
    // A type outside the groups is named, however many columns are left out.
    let mut other = many.clone();
    other.push(column("o".into(), "INT64 (Bson)", ArrowType::Other));
    let code = columns_unread_record(&other, 11, &RSyntax).suggestions[1].text(&RSyntax);
    assert!(
        code.contains("\"n12\", \"o\"))") && !code.contains("vapply"),
        "{code}"
    );
    // No column reads: no suggestion.
    let d = columns_unread_record(&many, 0, &RSyntax);
    assert_eq!(
        d.headline,
        "`f.parquet` holds 12 columns that R8 does not read, and none that it reads."
    );
    assert!(d.suggestions.is_empty());
}

#[test]
fn a_declared_kind_reads_the_values_that_are_of_it_exactly() {
    let kind = |h: &str| match h {
        "i64" | "big" | "d" | "dec" => Kind::Integer,
        "i" => Kind::Double,
        "s" | "dt" => Kind::Text,
        "f" => Kind::factor(vec!["lo".to_string(), "hi".to_string()]),
        "ts" => Kind::Date,
        _ => Kind::Infer,
    };
    let (h, r) = read_as(
        &fixture("arrow_snappy.parquet"),
        kind,
        &ReadOptions::default(),
    );
    let at = |n: &str| h.iter().position(|x| x == n).unwrap();
    assert_eq!(r.columns[at("i64")], Column::Integer(vec![1, 2, NA].into()));
    assert_eq!(r.columns[at("big")], Column::Integer(vec![NA, 1, 2].into()));
    assert_eq!(doubles(&r.columns[at("i")]), [Some(1.0), None, Some(3.0)]);
    // Any value reads as its text.
    assert_eq!(
        texts(&r.columns[at("dt")]),
        [Some("2020-01-31"), None, Some("1969-12-31")]
    );
    assert_eq!(codes(&r.columns[at("f")]), [1, 2, NA]);
    let unread: Vec<_> = r
        .unread
        .iter()
        .map(|u| (h[u.column].as_str(), u.text.as_deref().unwrap(), u.cells))
        .collect();
    assert_eq!(
        unread,
        [
            ("d", "1.5", 1),
            ("d", "NaN", 1),
            ("ts", "2020-01-31T10:00:00.000000Z", 1),
            ("ts", "2020-01-31T10:00:00.500000Z", 1),
            ("big", "1099511627776", 1),
            ("dec", "1.25", 1),
        ]
    );
}

#[test]
fn a_typed_value_is_recoded_and_made_missing_by_its_text() {
    let p = Parquet::open(&fixture("arrow_snappy.parquet")).unwrap();
    let specs: Vec<ColumnSpec> = p
        .header()
        .iter()
        .map(|h| match h.as_str() {
            "d" => ColumnSpec::new(Kind::Integer)
                .recode(vec![("1.5".to_string(), Scalar::Integer(2))])
                .missing_here(vec!["NaN".to_string()]),
            "i" => ColumnSpec::new(Kind::Infer).missing_here(vec!["3".to_string()]),
            _ => ColumnSpec::new(Kind::Infer),
        })
        .collect();
    let r = p.read(&specs, &ReadOptions::default()).unwrap();
    let at = |n: &str| p.header().iter().position(|x| x == n).unwrap();
    assert!(r.unread.is_empty());
    assert_eq!(r.columns[at("d")], Column::Integer(vec![2, NA, NA].into()));
    assert_eq!(r.columns[at("i")], Column::Integer(vec![1, NA, NA].into()));
    assert_eq!(r.recoded[0].cells, 1);
}

/// A missing code is compared with a typed cell by value, as the grammar of
/// inference reads the code: `-99.0` makes the whole number -99 missing, `.5`
/// the double 0.5, `false` the logical false, and a date, a date-time with an
/// offset, and a civil date-time their values. A code that reads as no typed
/// value matches none.
#[test]
fn a_missing_code_matches_a_typed_value_by_value() {
    use rtemis_r8_io::{Replacement, Stored, read_stored};
    let day = 18_292; // 2020-01-31
    let ten = (i64::from(day) * 86_400 + 36_000) * 1_000_000; // 10:00
    let columns: Vec<Vec<Stored<'static>>> = vec![
        vec![
            Stored::Logical(true),
            Stored::Logical(false),
            Stored::Missing,
        ],
        vec![
            Stored::Integer(-99),
            Stored::Integer(5),
            Stored::Integer(-99),
        ],
        vec![
            Stored::Double(-99.0),
            Stored::Double(0.5),
            Stored::Double(1.5),
        ],
        vec![Stored::Date(day), Stored::Date(day + 1), Stored::Missing],
        vec![
            Stored::DateTime(ten - 3_600_000_000),
            Stored::DateTime(ten),
            Stored::Missing,
        ],
        vec![Stored::Clock(ten), Stored::Clock(ten + 1), Stored::Missing],
    ];
    let codes: [&[&str]; 6] = [
        &["false"],
        &["-99.0"],
        &["-99", ".5"],
        &["2020-01-31"],
        &["2020-01-31T10:00:00+01:00"],
        &["2020-01-31 10:00"],
    ];
    let specs: Vec<ColumnSpec> = codes
        .iter()
        .map(|c| {
            ColumnSpec::new(Kind::Infer)
                .missing(vec!["NA".to_string(), "pending".to_string()])
                .missing_here(c.iter().map(|t| t.to_string()))
        })
        .collect();
    let r = read_stored(
        &specs,
        3,
        |k| columns[k].clone().into_iter(),
        |_| Kind::Text,
        &ReadOptions::default(),
    )
    .unwrap();
    assert!(r.unread.is_empty(), "{:?}", r.unread);
    assert_eq!(r.columns[0], logical(vec![1, NA, NA]));
    assert_eq!(r.columns[1], Column::Integer(vec![NA, 5, NA].into()));
    assert_eq!(doubles(&r.columns[2]), vec![None, None, Some(1.5)]);
    assert_eq!(r.columns[3], Column::Date(vec![NA, day + 1, NA].into()));
    assert_eq!(
        r.columns[4],
        date_time(vec![MISSING_DATETIME, ten, MISSING_DATETIME])
    );
    // Each code is reported with its cells and its first row.
    let mut replaced: Vec<(usize, &str, u64, u64)> = r
        .replaced
        .iter()
        .filter(|x| x.why == Replacement::Missing)
        .map(|x| (x.column, x.text.as_deref().unwrap(), x.cells, x.first_row))
        .collect();
    replaced.sort();
    assert_eq!(
        replaced,
        vec![
            (0, "false", 1, 1),
            (1, "-99.0", 2, 0),
            (2, "-99", 1, 0),
            (2, ".5", 1, 1),
            (3, "2020-01-31", 1, 0),
            (4, "2020-01-31T10:00:00+01:00", 1, 0),
            (5, "2020-01-31 10:00", 1, 0),
        ]
    );
    // A code that reads as no typed value matches no typed cell.
    let none =
        vec![ColumnSpec::new(Kind::Infer).missing(vec![".".to_string(), "-99x".to_string()])];
    let r = read_stored(
        &none,
        3,
        |_| columns[1].clone().into_iter(),
        |_| Kind::Text,
        &ReadOptions::default(),
    )
    .unwrap();
    assert_eq!(r.columns[0], Column::Integer(vec![-99, 5, -99].into()));
}

struct Strings(Vec<Option<String>>);

impl TextCells for Strings {
    fn text(&self, i: usize) -> Option<&str> {
        self.0[i].as_deref()
    }
}

#[test]
fn a_table_that_is_written_reads_back() {
    let n = 2_500;
    let logical: Vec<i32> = (0..n).map(|i| [0, 1, NA][i % 3]).collect();
    let integer: Vec<i32> = (0..n)
        .map(|i| if i % 7 == 0 { NA } else { i as i32 - 1000 })
        .collect();
    let na = missing_double();
    let double: Vec<f64> = (0..n)
        .map(|i| [0.1, f64::NAN, na, f64::INFINITY, -2.5e-300][i % 5])
        .collect();
    let text = Strings(
        (0..n)
            .map(|i| {
                ["", "NA", "a,\"b\"\n", "é"]
                    .get(i % 5)
                    .map(|t| t.to_string())
            })
            .collect(),
    );
    let levels = vec!["lo".to_string(), "hi".to_string()];
    let codes: Vec<i32> = (0..n).map(|i| [1, 2, NA][i % 3]).collect();
    let date: Vec<i32> = (0..n)
        .map(|i| if i % 4 == 0 { NA } else { i as i32 - 1000 })
        .collect();
    let datetime: Vec<i64> = (0..n)
        .map(|i| {
            if i % 4 == 1 {
                MISSING_DATETIME
            } else {
                i as i64 * 1_000_001 - 7
            }
        })
        .collect();
    let civil: Vec<i64> = datetime.iter().rev().copied().collect();
    let path = std::env::temp_dir().join(format!("r8-io-{}.parquet", std::process::id()));
    let file = std::fs::File::create(&path).unwrap();
    write_parquet(
        file,
        &["l", "i", "d", "t", "f", "date", "dt", "civil"],
        &[
            Out::Logical(&logical),
            Out::Integer(&integer),
            Out::Double(&double),
            Out::Text(&text),
            Out::Factor {
                codes: &codes,
                levels: &levels,
            },
            Out::Date(&date),
            Out::DateTime(&datetime),
            Out::Civil(&civil),
        ],
        n,
        &[("r8", "aVI4SA==")],
    )
    .unwrap();
    let path = path.to_str().unwrap().to_string();
    let p = Parquet::open(&path).unwrap();
    // The key-value metadata holds the keys written.
    assert_eq!(p.key("r8"), Some("aVI4SA=="));
    assert_eq!(p.key("other"), None);
    // No text is missing by a code: what was written reads back, the doubles,
    // NaN and infinite ones among them, as declared doubles.
    let mut specs = vec![ColumnSpec::new(Kind::Infer).missing(Vec::<String>::new()); 8];
    specs[2] = ColumnSpec::new(Kind::Double).missing(Vec::<String>::new());
    let r = p.read(&specs, &ReadOptions::default()).unwrap();
    // A column whose kind is inferred reads NaN and the infinite values, as the
    // default type of a raven's column of doubles admits them.
    let inferred = vec![ColumnSpec::new(Kind::Infer).missing(Vec::<String>::new()); 8];
    let i = p.read(&inferred, &ReadOptions::default()).unwrap();
    // With a zone, the civil date-times read as the instants of its clocks, and
    // the column states the zone.
    let utc = ReadOptions::default().zone(Some(Zone::from_name("UTC").unwrap()));
    let z = p.read(&inferred, &utc).unwrap();
    assert_eq!(z.columns[7], date_time(civil.clone()));
    assert_eq!(z.zone_of(7), Some("UTC"));
    assert_eq!(z.zone_of(6), None);
    assert!(i.unread.is_empty(), "{:?}", i.unread);
    let (Column::Double(a), Column::Double(b)) = (&i.columns[2], &r.columns[2]) else {
        panic!()
    };
    assert!(
        a.iter()
            .zip(b.iter())
            .all(|(x, y)| x.to_bits() == y.to_bits())
    );
    std::fs::remove_file(&path).unwrap();
    assert_eq!(r.rows, n as u64);
    assert_eq!(r.columns[0], columns::logical(logical));
    assert_eq!(r.columns[1], Column::Integer(integer.into()));
    let Column::Double(d) = &r.columns[2] else {
        panic!()
    };
    assert!(
        d.iter()
            .zip(&double)
            .all(|(a, b)| a.to_bits() == b.to_bits())
    );
    assert_eq!(
        texts(&r.columns[3]),
        text.0.iter().map(|t| t.as_deref()).collect::<Vec<_>>()
    );
    let labels: Vec<Option<&str>> = codes
        .iter()
        .map(|&k| (k != NA).then(|| levels[k as usize - 1].as_str()))
        .collect();
    assert_eq!(texts(&r.columns[4]), labels);
    assert_eq!(r.columns[5], Column::Date(date.into()));
    assert_eq!(r.columns[6], date_time(datetime));
    assert_eq!(r.columns[7], Column::CivilDatetime(civil.into()));
}

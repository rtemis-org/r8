//! `"smart"`: kinds decided from samples, the cells that do not fit, and limits.

mod columns;
use columns::Column;
use rtemis_r8_io::{
    ColumnSpec, ColumnsRead, Csv, Kind, Limits, MISSING_INTEGER, Options, ReadError, ReadOptions,
    Replacement, Scalar, Stored, missing_double, read_stored,
};

fn spec(kind: Kind) -> ColumnSpec {
    ColumnSpec::new(kind).missing(vec![String::new(), "NA".to_string()])
}

fn read_with(t: &str, specs: &[ColumnSpec]) -> ColumnsRead {
    Csv::new(t, Options::default())
        .unwrap()
        .read(specs, &ReadOptions::default())
        .or_else(ReadError::into_columns)
        .unwrap()
}

/// A file of one column `x` of the cells, and a column `n` of row numbers.
fn file(cells: &[&str]) -> String {
    let mut t = String::from("x,n\n");
    for (k, c) in cells.iter().enumerate() {
        t.push_str(&format!("{c},{k}\n"));
    }
    t
}

fn smart(cells: &[&str]) -> ColumnsRead {
    read_with(&file(cells), &[spec(Kind::Smart), spec(Kind::Infer)])
}

fn repeat(cells: &[(&'static str, usize)]) -> Vec<&'static str> {
    cells
        .iter()
        .flat_map(|(c, n)| std::iter::repeat_n(*c, *n))
        .collect()
}

fn replaced(r: &ColumnsRead) -> Vec<(String, Option<Scalar>, u64, Replacement)> {
    r.replaced
        .iter()
        .filter(|x| x.column == 0)
        .map(|x| (x.text.clone().unwrap(), x.value.clone(), x.cells, x.why))
        .collect()
}

fn unread(r: &ColumnsRead) -> Vec<(Option<&str>, u64)> {
    r.unread
        .iter()
        .filter(|u| u.column == 0)
        .map(|u| (u.text.as_deref(), u.cells))
        .collect()
}

#[test]
fn a_column_has_the_kind_that_nine_of_ten_cells_fit() {
    // 19 numbers and a word: the word is missing and counted by its text.
    let r = smart(&repeat(&[("1.5", 19), ("pending", 1)]));
    assert!(matches!(&r.columns[0], Column::Double(x) if x[0] == 1.5 && x[19].is_nan()));
    assert_eq!(
        replaced(&r),
        [("pending".to_string(), None, 1, Replacement::Residue)]
    );
    let d = &r.decided[0];
    assert_eq!(
        (&d.kind, d.sampled, d.sample_fits, d.cells, d.fits, d.again),
        (&Kind::Double, 20, 19, 20, 19, false)
    );
    // Whole numbers are integers, and an empty cell or `NA` is left out of the counts.
    let r = smart(&repeat(&[("7", 12), ("", 3), ("NA", 2)]));
    assert_eq!(r.columns[0], {
        let mut x = vec![7; 12];
        x.extend([MISSING_INTEGER; 5]);
        Column::Integer(x.into())
    });
    assert_eq!(r.decided[0].sampled, 12);
    // Logicals, dates, and date-times.
    assert!(matches!(
        smart(&repeat(&[("TRUE", 10), ("?", 1)])).columns[0],
        Column::Logical(_)
    ));
    assert!(matches!(
        smart(&repeat(&[("2026-01-31", 10)])).columns[0],
        Column::Date(_)
    ));
    assert!(matches!(
        smart(&repeat(&[("2026-01-31T10:00:00Z", 10)])).columns[0],
        Column::DateTime(_)
    ));
    assert!(matches!(
        smart(&repeat(&[("2026-01-31 10:00:00", 10)])).columns[0],
        Column::CivilDatetime(_)
    ));
    // Texts with and without an offset fit neither kind.
    assert!(matches!(
        smart(&repeat(&[
            ("2026-01-31 10:00:00", 5),
            ("2026-01-31T10:00:00Z", 5)
        ]))
        .columns[0],
        Column::Character(_)
    ));
    // Under 90%, the column is text, with every cell as it is.
    let r = smart(&repeat(&[("1", 8), ("a", 2)]));
    assert!(matches!(&r.columns[0], Column::Character(_)));
    assert!(r.replaced.iter().all(|x| x.column != 0));
}

#[test]
fn a_text_with_a_digit_that_does_not_fit_does_not_read() {
    let r = smart(&repeat(&[("12", 18), ("\"1,234\"", 1), ("?", 1)]));
    assert_eq!(unread(&r), [(Some("1,234"), 1)]);
    assert_eq!(
        replaced(&r),
        [("?".to_string(), None, 1, Replacement::Residue)]
    );
}

#[test]
fn a_number_of_the_declared_grammar_alone_marks_identifiers() {
    for mark in ["02139", "+5", "9007199254740993"] {
        let cells = repeat(&[("12345", 15)]);
        let mut cells: Vec<&str> = cells;
        cells.push(mark);
        let r = smart(&cells);
        let Column::Character(x) = &r.columns[0] else {
            panic!("text for {mark}: {:?}", r.columns[0])
        };
        assert_eq!(x.get(15), Some(mark));
    }
}

#[test]
fn a_column_of_few_cells_is_read_as_strict_reads_it() {
    let r = smart(&repeat(&[("1", 5), ("pending", 1)]));
    assert!(matches!(&r.columns[0], Column::Character(_)));
    assert_eq!(r.decided[0].sampled, 6);
}

#[test]
fn an_integer_column_that_meets_a_fraction_is_double() {
    // The sample of a file of at most 10,000 rows is every row, so the fraction is
    // in it; a column that is integer by its sample meets one in a larger file.
    let mut cells = repeat(&[("3", 30_000)]);
    cells[15_050] = "2.5";
    let r = smart(&cells);
    assert!(matches!(&r.columns[0], Column::Double(x) if x[15_050] == 2.5 && x[0] == 3.0));
    assert_eq!(r.decided[0].sample_fits, r.decided[0].sampled);
}

#[test]
fn a_column_whose_cells_do_not_fit_in_the_read_is_read_again_as_text() {
    // 20,000 rows of 9 bytes: place k starts after row 200k, and takes 100 rows,
    // so the texts of the rows 200k + 101 to 200k + 199 are not sampled.
    let mut t = String::from("x,n\n");
    for k in 0..20_000 {
        let x = if k % 200 >= 100 { "x1" } else { "10" };
        t.push_str(&format!("{x},{k:05}\n"));
    }
    let r = read_with(&t, &[spec(Kind::Smart), spec(Kind::Infer)]);
    let d = &r.decided[0];
    assert_eq!(d.kind, Kind::Text);
    assert!(d.again);
    assert!(d.sample_fits * 10 >= d.sampled * 9);
    assert!(d.fits * 10 < d.cells * 9);
    assert!(r.unread.iter().all(|u| u.column != 0));
    assert_eq!(r.places.unwrap().taken, 100);
}

#[test]
fn a_limit_reads_as_its_number_times_its_side_factor() {
    let mut s = spec(Kind::Smart);
    s.limits = Limits::new(Some(0.5), None).unwrap();
    let t = file(&repeat(&[("1.2", 15), ("<0.3", 3), (">1000", 2)]));
    let r = read_with(&t, &[s, spec(Kind::Infer)]);
    let Column::Double(x) = &r.columns[0] else {
        panic!("double")
    };
    assert_eq!(x[15], 0.15);
    assert!(x[18].is_nan());
    assert!(replaced(&r).contains(&(
        "<0.3".to_string(),
        Some(Scalar::Double(0.15)),
        3,
        Replacement::Limit
    )));
    // A limit whose side has no factor does not read.
    assert_eq!(unread(&r), [(Some(">1000"), 2)]);
    // Under a declared type as under `"smart"`; an integer column takes whole values.
    let mut s = spec(Kind::Integer);
    s.limits = Limits::new(Some(1.0), Some(2.0)).unwrap();
    let r = read_with("x\n4\n<3\n>5\n<0.5\n", &[s]);
    assert_eq!(
        r.columns[0],
        Column::Integer(vec![4, 3, 10, MISSING_INTEGER].into())
    );
    assert_eq!(unread(&r), [(Some("<0.5"), 1)]);
    // `≤` and `≥` are limits, with spaces after them.
    assert_eq!(
        rtemis_r8_io::text::limit("\u{2264} 5"),
        Some((rtemis_r8_io::text::Side::Below, 5.0))
    );
}

#[test]
fn a_text_of_recode_counts_as_its_value() {
    let mut s = spec(Kind::Smart);
    s.recode = vec![("trace".to_string(), Scalar::Double(0.01))];
    let t = file(&repeat(&[("2", 9), ("trace", 3)]));
    let r = read_with(&t, &[s, spec(Kind::Infer)]);
    assert!(matches!(&r.columns[0], Column::Double(x) if x[9] == 0.01));
    assert!(replaced(&r).contains(&(
        "trace".to_string(),
        Some(Scalar::Double(0.01)),
        3,
        Replacement::Recoded
    )));
    assert!(s_refuses_no_smart_recode());
}

fn s_refuses_no_smart_recode() -> bool {
    let mut s = spec(Kind::Smart);
    s.recode = vec![("x".to_string(), Scalar::Double(1.0))];
    s.refused_argument().is_none()
}

#[test]
fn missing_codes_are_counted_by_their_texts() {
    let mut s = spec(Kind::Integer);
    s.missing_here = vec!["-99".to_string()];
    let r = read_with("x\n1\nNA\n-99\n\n-99\n", &[s]);
    assert_eq!(
        replaced(&r),
        [
            ("NA".to_string(), None, 1, Replacement::Missing),
            ("-99".to_string(), None, 2, Replacement::Missing)
        ]
    );
}

#[test]
fn stored_texts_are_decided_by_their_samples() {
    // A column of stored texts, as a Parquet STRING column, and one of doubles,
    // which keeps its kind.
    let texts: Vec<Stored<'static>> = repeat(&[("4.5", 18), ("n/a", 2)])
        .into_iter()
        .map(|t| Stored::Text {
            text: std::borrow::Cow::Borrowed(t),
            quoted: true,
        })
        .collect();
    let doubles: Vec<Stored<'static>> = (0..20).map(|k| Stored::Double(f64::from(k))).collect();
    let specs = [spec(Kind::Smart), spec(Kind::Smart)];
    let r = read_stored(
        &specs,
        20,
        |k| {
            if k == 0 {
                texts.clone().into_iter()
            } else {
                doubles.clone().into_iter()
            }
        },
        |k| if k == 0 { Kind::Text } else { Kind::Double },
        &ReadOptions::default(),
    )
    .unwrap();
    assert!(matches!(&r.columns[0], Column::Double(x) if x[0] == 4.5 && x[19].is_nan()));
    assert!(matches!(&r.columns[1], Column::Double(x) if x[3] == 3.0));
    assert_eq!(r.decided[1].sampled, 0);
    let _ = missing_double();
}

#[test]
fn an_inferred_column_of_few_values_is_categorical() {
    let options = ReadOptions::default().categoricals(rtemis_r8_io::Categoricals::new(3, 4));
    let read = |t: &str, kinds: &[Kind]| {
        let specs: Vec<ColumnSpec> = kinds.iter().map(|k| spec(k.clone())).collect();
        Csv::new(t, Options::default())
            .unwrap()
            .read(&specs, &options)
            .unwrap()
    };
    // Text: the levels in code-point order, with 5 cells or more for each.
    let mut t = String::from("site,smoker,n,id\n");
    for k in 0..30 {
        let site = ["b", "a", "C"][k % 3];
        let smoker = k % 2;
        t.push_str(&format!("{site},{smoker},{k},x{k}\n"));
    }
    let kinds = [Kind::Infer, Kind::Infer, Kind::Infer, Kind::Infer];
    let r = read(&t, &kinds);
    assert_eq!(r.categoricals, [0, 1]);
    let levels = |k: usize| match &r.columns[k] {
        Column::Factor(x) => x.levels().iter().map(|l| l.to_string()).collect(),
        _ => Vec::new(),
    };
    assert_eq!(levels(0), ["C", "a", "b"]);
    assert!(matches!(&r.columns[0], Column::Factor(x) if x.codes()[0..3] == [3, 2, 1]));
    // Integer codes 0..k, in numeric order.
    assert_eq!(levels(1), ["0", "1"]);
    assert!(matches!(&r.columns[1], Column::Factor(x) if x.codes()[0..2] == [1, 2]));
    // Integers of more values than the limit, and texts of as many values as rows.
    assert!(matches!(&r.columns[2], Column::Integer(_)));
    assert!(matches!(&r.columns[3], Column::Character(_)));
    // Fewer than 5 cells for each value: text.
    let r = read("site\na\nb\nc\na\n", &[Kind::Infer]);
    assert!(matches!(&r.columns[0], Column::Character(_)));
    // Codes that skip a value, and ones that start at 2, are not codes.
    let mut t = String::from("a,b\n");
    for k in 0..20 {
        t.push_str(&format!("{},{}\n", [0, 2][k % 2], [2, 3][k % 2]));
    }
    let r = read(&t, &[Kind::Infer, Kind::Infer]);
    assert!(r.categoricals.is_empty());
    // A declared column is never categorical, and a column of identifiers is not.
    let mut t = String::from("a,b\n");
    for k in 0..20 {
        t.push_str(&format!(
            "{},{}\n",
            ["x", "y"][k % 2],
            ["007", "008"][k % 2]
        ));
    }
    let r = read(&t, &[Kind::Text, Kind::Infer]);
    assert!(r.categoricals.is_empty());
    // Under `"smart"`, the decision reports the levels.
    let r = read(
        &file(&repeat(&[("yes", 10), ("no", 10)])),
        &[Kind::Smart, Kind::Infer],
    );
    assert_eq!(
        r.decided[0].kind,
        Kind::factor(vec!["no".to_string(), "yes".to_string()])
    );
}

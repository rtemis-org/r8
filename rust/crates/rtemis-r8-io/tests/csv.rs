//! The splitting of delimited text, and the kinds of its columns.

mod columns;
use columns::{Column, codes, date_time, logical};
use rtemis_r8_io::{
    ColumnSpec, ColumnsRead, Csv, Encoding, Kind, MISSING_INTEGER, MalformedKind, Options,
    ReadError, ReadOptions, Refused, Scalar, Zone, decode, text,
};

fn limit(limit: usize) -> ReadOptions {
    ReadOptions::default().limit(limit)
}

fn read(t: &str, kinds: &[Kind]) -> ColumnsRead {
    read_options(t, kinds, &limit(5))
}

/// A read in which a quoted `""` or `"NA"` is a text of a column of text.
fn read_quoted(t: &str, kinds: &[Kind]) -> ColumnsRead {
    read_options(t, kinds, &limit(5).na_quoted(false))
}

fn read_options(t: &str, kinds: &[Kind], options: &ReadOptions) -> ColumnsRead {
    let csv = Csv::new(t, Options::default()).unwrap();
    let specs: Vec<ColumnSpec> = kinds
        .iter()
        .map(|k| ColumnSpec::new(k.clone()).missing(vec![String::new(), "NA".to_string()]))
        .collect();
    csv.read(&specs, options)
        .or_else(ReadError::into_columns)
        .unwrap()
}

fn inferred(t: &str) -> Vec<Column> {
    let n = Csv::new(t, Options::default()).unwrap().header().len();
    read(t, &vec![Kind::Infer; n]).columns
}

fn texts(c: &Column) -> Vec<Option<&str>> {
    let Column::Character(x) = c else {
        panic!("a column of text: {c:?}")
    };
    (0..x.len()).map(|i| x.get(i)).collect()
}

#[test]
fn cells_split_as_the_standard_states() {
    let t = "a,b\n\"x, \"\"y\"\"\nz\",2\r\nu\"v,\rw,\n";
    let r = read(t, &[Kind::Text, Kind::Text]);
    assert_eq!(
        texts(&r.columns[0]),
        [Some("x, \"y\"\nz"), Some("u\"v"), Some("w")]
    );
    assert_eq!(texts(&r.columns[1]), [Some("2"), None, None]);
    // The last line has no end, or the last cell no character.
    for t in ["a,b\n1,2", "a,b\n1,2\n", "\n\na,b\n\n1,2\n\n"] {
        assert_eq!(inferred(t)[1], Column::Integer(vec![2].into()), "{t:?}");
    }
    assert_eq!(texts(&inferred("a,b\nx,")[0]), [Some("x")]);
    // An empty line is a missing cell of one column.
    assert_eq!(
        inferred("a\n1\n\n2\n")[0],
        Column::Integer(vec![1, MISSING_INTEGER, 2].into())
    );
}

#[test]
fn a_text_that_does_not_split_gives_its_line() {
    let of = |t: &str| {
        let read = Csv::new(t, Options::default())
            .map_err(ReadError::from)
            .and_then(|c| {
                c.read(
                    &vec![ColumnSpec::new(Kind::Infer); c.header().len()],
                    &limit(5),
                )
            })
            .unwrap_err();
        match read {
            ReadError::Malformed(e) => (e.line, e.kind),
            e => panic!("{e}"),
        }
    };
    assert_eq!(of("a,b\n\"x\"y,2\n"), (2, MalformedKind::AfterQuote));
    assert_eq!(of("a,b\n1,2\n\"x,2\n3,4\n"), (3, MalformedKind::Unclosed));
    assert_eq!(of("a\n\"x\ny\"\n\"z"), (4, MalformedKind::Unclosed));
    assert_eq!(of("\n\n"), (1, MalformedKind::Empty));
    let e = Csv::new("a", Options::default().delimiter(b'"')).unwrap_err();
    assert_eq!(e.kind, MalformedKind::Delimiter);
    // A line of another width is counted, and the others are read.
    let r = read("a,b\n1,2\n3\n4,5,6\n7,8\n", &[Kind::Infer, Kind::Infer]);
    assert_eq!((r.rows, r.other_widths), (2, 2));
    assert_eq!(
        r.widths
            .iter()
            .map(|w| (w.line, w.cells))
            .collect::<Vec<_>>(),
        [(3, 1), (4, 3)]
    );
    assert_eq!(r.columns[0], Column::Integer(vec![1, 7].into()));
}

#[test]
fn a_column_has_the_kind_that_all_its_cells_have() {
    let one = |cells: &[&str]| inferred(&format!("a,b\n{},\n", cells.join(",\n"))).remove(0);
    assert_eq!(
        one(&["1", "NA", "-3"]),
        Column::Integer(vec![1, MISSING_INTEGER, -3].into())
    );
    assert_eq!(one(&["TRUE", "false"]), logical(vec![1, 0]));
    assert!(matches!(one(&["1", "2.5"]), Column::Double(x) if x[..] == [1.0, 2.5]));
    assert!(matches!(one(&["1", "3000000000"]), Column::Double(x) if x[..] == [1.0, 3e9]));
    // 2^53 is a double, and the whole numbers beyond it are text.
    assert!(matches!(one(&["9007199254740992", "-9007199254740992"]),
        Column::Double(x) if x[..] == [9_007_199_254_740_992.0, -9_007_199_254_740_992.0]));
    assert!(matches!(one(&["", "1", "", ".5"]),
        Column::Double(x) if x[0].is_nan() && x[1..2] == [1.0] && x[2].is_nan() && x[3] == 0.5));
    // A number that is not finite reads in an inferred column of doubles, as
    // the default type of a raven's column of doubles admits it; `NaN` is apart
    // from a missing cell.
    assert!(matches!(one(&["1e3", "Inf", "NaN", ""]),
        Column::Double(x) if x[0] == 1000.0 && x[1] == f64::INFINITY && x[2].is_nan()
            && !rtemis_r8_io::is_missing_double(x[2]) && rtemis_r8_io::is_missing_double(x[3])));
    assert!(matches!(one(&["-Infinity", "2"]),
        Column::Double(x) if x[0] == f64::NEG_INFINITY && x[1] == 2.0));
    assert_eq!(
        one(&["2020-01-31", "1970-01-02"]),
        Column::Date(vec![18292, 1].into())
    );
    assert_eq!(
        one(&["1970-01-01T00:00:01Z", "1970-01-01 01:00:00+01:00"]),
        date_time(vec![1_000_000, 0])
    );
    // A date-time without an offset is a civil date-time where the read has no
    // zone.
    assert_eq!(
        one(&["2024-01-31T10:00:00", "2024-01-31 10:00:00.5"]),
        Column::CivilDatetime(vec![1_706_695_200_000_000, 1_706_695_200_500_000].into())
    );
    assert_eq!(one(&[" 1", "2 "]), Column::Integer(vec![1, 2].into()));
    assert_eq!(one(&["\"1\"", "2"]), Column::Integer(vec![1, 2].into()));
    // A column of missing cells has the first kind.
    assert_eq!(one(&["NA", ""]), logical(vec![MISSING_INTEGER; 2]));
    // Every other mixture is the text of the file.
    for cells in [
        vec!["00123", "00456"],
        vec!["1", "00456"],
        vec!["1.50", "x"],
        vec!["1", "2", "missing"],
        vec!["TRUE", "1"],
        vec!["1", "TRUE"],
        vec!["2024-01-31", "2024-02-30"],
        vec!["2024-01-31", "2024-01-31T00:00:00Z"],
        vec!["2024-01-31T10:00:00", "2024-01-31T10:00:00Z"],
        vec!["2024-01-31T10:00:00Z", "2024-01-31T10:00:00"],
        vec!["T", "F"],
        vec!["12345678901234567890"],
        vec!["9007199254740993"],
        vec!["1", "-9007199254740993"],
        vec!["1", "12345678901234567890"],
        vec!["1", "+2"],
        vec!["-0", "1"],
        vec!["1,5".trim_end_matches(",5"), "1e999"],
        vec!["0x10"],
        vec!["1e"],
        vec!["."],
        vec!["-"],
        vec!["inf"],
        vec!["nan"],
        vec!["1_000"],
    ] {
        let c = one(&cells);
        let expected: Vec<Option<&str>> = cells.iter().map(|c| Some(*c)).collect();
        // `-0` is the double.
        if cells[0] == "-0" {
            assert!(matches!(c, Column::Double(x) if x[0] == 0.0 && x[0].is_sign_negative()));
            continue;
        }
        assert_eq!(texts(&c), expected);
    }
}

#[test]
fn a_declared_column_reads_every_text_of_one_meaning() {
    let t = "a,b,c,d\n+5,007,2.,TRUE\n40.0,1e2,.5,true\n-2147483647,-0,+1E-3,False\n";
    let r = read(
        t,
        &[Kind::Integer, Kind::Double, Kind::Double, Kind::Logical],
    );
    assert_eq!(
        r.columns[0],
        Column::Integer(vec![5, 40, -2_147_483_647].into())
    );
    assert_eq!(r.columns[1], Column::Double(vec![7.0, 100.0, -0.0].into()));
    assert_eq!(r.columns[2], Column::Double(vec![2.0, 0.5, 1e-3].into()));
    assert_eq!(r.columns[3], logical(vec![1, 1, 0]));
    assert!(r.unread.is_empty());
    for t in [
        "1.5",
        "1e2",
        "2147483648",
        "-2147483648",
        "x",
        "0x1",
        "1,0",
        "1 2",
    ] {
        assert_eq!(text::integer(t, true), None, "{t}");
    }
    for t in ["1e999", "", "e5", "1.2.3", "--1", "1e+", "∞", "１"] {
        assert_eq!(text::double(t, true), None, "{t}");
    }
    for t in [
        "2020-1-31",
        "31/01/2020",
        "2020-13-01",
        "2020-01-31 ",
        "２020-01-3",
    ] {
        assert_eq!(text::date(t), None, "{t}");
    }
    for t in [
        "2020-01-31T10:00:00",
        "2020-01-31T24:00:00Z",
        "2020-01-31T10:00.5Z",
        "2020-01-31T10:00:00.Z",
        "2020-01-31T10:00:00.1234567Z",
        "2020-01-31T10:00:00+1",
        "2020-01-31T10:00:00+01:0",
        "2020-01-31T10:00:00+010",
        "2020-01-31T10:00:00Zx",
        "2020-01-31T10",
    ] {
        assert_eq!(text::datetime(t), None, "{t}");
    }
    // Without seconds, and with an offset of two or four digits.
    let at = text::datetime("2020-01-31T10:00:00+01:00");
    for t in [
        "2020-01-31T10:00+01:00",
        "2020-01-31 10:00:00+01",
        "2020-01-31 10:00:00+0100",
        "2020-01-31T10:00+0100",
    ] {
        assert_eq!(text::datetime(t), at, "{t}");
    }
    assert_eq!(
        text::clock("2020-01-31 10:00"),
        text::clock("2020-01-31 10:00:00")
    );
    assert_eq!(
        text::datetime("1969-12-31T23:59:59.5-00:30"),
        Some(1_799_500_000)
    );
    // The last date-time of the type, and one beyond it, with an offset and
    // without one.
    let last = "2112-09-17T23:53:47.370495";
    assert_eq!(
        text::datetime(&format!("{last}Z")),
        Some(rtemis_r8::access::POSIXCT_MICROS)
    );
    assert_eq!(text::datetime("2112-09-17T23:53:47.370496Z"), None);
    for t in ["9999-12-31T00:00:00", "0001-01-01 00:00"] {
        assert_eq!(text::datetime(&format!("{t}Z")), None, "{t}Z");
        assert_eq!(text::clock(t), None, "{t}");
        for t in [t.to_string(), format!("{t}Z")] {
            assert!(
                matches!(inferred(&format!("x\n{t}\n"))[0], Column::Character(_)),
                "{t}"
            );
        }
    }
}

#[test]
fn a_text_that_does_not_read_is_collected_once() {
    let mut t = String::from("id,lab,g\n");
    for k in 0..50 {
        let lab = match k % 5 {
            0 => "<0.1",
            1 if k < 10 => "hemol",
            _ => "1.5",
        };
        t.push_str(&format!("{k},{lab},{}\n", if k == 7 { "IV" } else { "II" }));
    }
    let kinds = [
        Kind::Integer,
        Kind::Double,
        Kind::factor(vec!["I".to_string(), "II".to_string()]),
    ];
    let r = read(&t, &kinds);
    let of: Vec<_> = r
        .unread
        .iter()
        .map(|u| (u.column, u.text.as_deref().unwrap(), u.cells, u.rows[0]))
        .collect();
    assert_eq!(
        of,
        [(1, "<0.1", 10, 0), (1, "hemol", 2, 1), (2, "IV", 1, 7)]
    );
    assert_eq!(r.rows, 50);
    let cells: Vec<_> = r
        .unread_cells
        .iter()
        .map(|c| (c.column, c.row, c.text.as_deref().unwrap()))
        .collect();
    assert_eq!(
        cells,
        [
            (1, 0, "<0.1"),
            (1, 1, "hemol"),
            (1, 5, "<0.1"),
            (1, 6, "hemol"),
            (1, 10, "<0.1"),
            (2, 7, "IV")
        ]
    );
    // The texts of a free text are many, and are listed to a limit.
    let many: String = (0..1500).map(|k| format!("x{k}\n")).collect();
    let r = read(&format!("a\n{many}"), &[Kind::Double]);
    assert_eq!(r.unread.len(), 1001);
    assert_eq!((r.unread[1000].cells, &r.unread[1000].text), (500, &None));
}

#[test]
fn a_text_reads_as_a_given_value() {
    let t = "lab,g,d\n<0.1,hi,never\n2,lo,2020-01-31\n<0.1,I,never\nhemol,I,\n";
    let csv = Csv::new(t, Options::default()).unwrap();
    let specs = vec![
        ColumnSpec::new(Kind::Double)
            .recode(vec![
                ("<0.1".to_string(), Scalar::Double(0.1)),
                ("<0.2".to_string(), Scalar::Integer(0)),
            ])
            .missing_here(vec!["hemol".to_string()]),
        ColumnSpec::new(Kind::factor(vec!["I".to_string(), "II".to_string()])).recode(vec![
            ("hi".to_string(), Scalar::Text("II".to_string())),
            ("lo".to_string(), Scalar::Text("I".to_string())),
        ]),
        ColumnSpec::new(Kind::Date).recode(vec![("never".to_string(), Scalar::Date(0))]),
    ];
    assert!(specs.iter().all(|s| s.refused_argument().is_none()));
    let r = csv.read(&specs, &limit(5)).unwrap();
    assert!(
        matches!(&r.columns[0], Column::Double(x) if x[..3] == [0.1, 2.0, 0.1] && x[3].is_nan())
    );
    assert_eq!(codes(&r.columns[1]), [2, 1, 1, 1]);
    assert_eq!(
        r.columns[2],
        Column::Date(vec![0, 18292, 0, MISSING_INTEGER].into())
    );
    assert!(r.unread.is_empty());
    assert_eq!(
        r.recoded
            .iter()
            .map(|r| (r.column, r.text, r.cells))
            .collect::<Vec<_>>(),
        [(0, 0, 2), (0, 1, 0), (1, 0, 1), (1, 1, 1), (2, 0, 2)]
    );
    let refused = |kind: Kind, recode: &[(&str, Scalar)]| {
        ColumnSpec::new(kind)
            .recode(recode.iter().map(|(t, v)| (*t, v.clone())))
            .missing_here(vec!["unk".to_string()])
            .refused_argument()
    };
    let d = Scalar::Double(0.1);
    assert_eq!(
        refused(Kind::Double, &[("5", d.clone())]),
        Some(Refused::Reads(0))
    );
    assert_eq!(
        refused(Kind::Double, &[("unk", d.clone())]),
        Some(Refused::Missing(0))
    );
    assert_eq!(
        refused(Kind::Double, &[("", d.clone())]),
        Some(Refused::Missing(0))
    );
    assert_eq!(
        refused(Kind::Integer, &[("x", d.clone())]),
        Some(Refused::Kind(0))
    );
    assert_eq!(
        refused(Kind::Infer, &[("x", d.clone())]),
        Some(Refused::Inferred(0))
    );
    assert_eq!(
        refused(Kind::Double, &[("x", d.clone()), ("x", d.clone())]),
        Some(Refused::Twice(1))
    );
    assert_eq!(
        refused(
            Kind::factor(vec!["I".to_string()]),
            &[("x", Scalar::Text("II".to_string()))]
        ),
        Some(Refused::Kind(0))
    );
}

#[test]
fn a_missing_cell_and_a_text_are_apart() {
    let t = "s,x\n,\n\"\",\"\"\nNA,NA\n\"NA\",\"NA\"\na,1\n";
    // A missing code makes a quoted cell missing, as it does an unquoted one.
    let r = read(t, &[Kind::Infer, Kind::Infer]);
    assert_eq!(texts(&r.columns[0]), [None, None, None, None, Some("a")]);
    // Where it does not, a quoted `""` and `"NA"` are texts of a column of text.
    let r = read_quoted(t, &[Kind::Infer, Kind::Infer]);
    assert_eq!(
        texts(&r.columns[0]),
        [None, Some(""), None, Some("NA"), Some("a")]
    );
    assert_eq!(
        r.columns[1],
        Column::Integer(
            vec![
                MISSING_INTEGER,
                MISSING_INTEGER,
                MISSING_INTEGER,
                MISSING_INTEGER,
                1
            ]
            .into()
        )
    );
    // A column of missing cells and quoted `""` and `"NA"` alone is text; a column
    // whose quoted cells are missing codes of it alone is not.
    let r = read_quoted(
        "s,n\n,1\n\"\",2\nNA,3\n\"NA\",4\n",
        &[Kind::Infer, Kind::Infer],
    );
    assert_eq!(texts(&r.columns[0]), [None, Some(""), None, Some("NA")]);
    let csv = Csv::new("s\n\"\"\n\"NA\"\n", Options::default()).unwrap();
    let spec = ColumnSpec::new(Kind::Infer)
        .missing(vec![String::new(), "NA".to_string()])
        .missing_here(vec![String::new(), "NA".to_string()]);
    let r = csv.read(&[spec], &limit(5).na_quoted(false)).unwrap();
    assert_eq!(r.columns[0], logical(vec![MISSING_INTEGER; 2]));
}

#[test]
fn a_file_is_text_in_its_encoding() {
    assert_eq!(decode(b"\xEF\xBB\xBFa,b", Encoding::Utf8).unwrap(), "a,b");
    assert_eq!(decode(b"\xFF\xFEa\0,\0", Encoding::Utf8).unwrap(), "a,");
    assert_eq!(decode(b"\xFE\xFF\0a\0,", Encoding::Utf8).unwrap(), "a,");
    assert_eq!(decode(b"caf\xE9", Encoding::Latin1).unwrap(), "café");
    assert_eq!(
        decode(b"\x80 \x93q\x94", Encoding::Windows1252).unwrap(),
        "€ “q”"
    );
    let e = decode(b"a\nb\ncaf\xE9,1\n", Encoding::Utf8).unwrap_err();
    assert_eq!((e.line, e.byte, e.nul), (3, 4, false));
    let e = decode(b"a\nb\0\n", Encoding::Utf8).unwrap_err();
    assert_eq!((e.line, e.byte, e.nul), (2, 2, true));
    assert_eq!(decode(b"\x81", Encoding::Windows1252).unwrap_err().byte, 1);
}

/// A generator of numbers, as a seed gives them.
struct Numbers(u64);

impl Numbers {
    fn below(&mut self, n: usize) -> usize {
        self.0 = self
            .0
            .wrapping_mul(0x5851_F42D_4C95_7F2D)
            .wrapping_add(0x1405_7B7E_F767_814F);
        ((self.0 >> 33) as usize) % n
    }

    fn text(&mut self) -> String {
        const PARTS: [&str; 14] = [
            "a", "\"", ",", "\n", "\r", "\r\n", " ", "é", "0", "-1.5", "NA", "\"\"", "TRUE", "😀",
        ];
        (0..self.below(5))
            .map(|_| PARTS[self.below(PARTS.len())])
            .collect()
    }
}

#[test]
fn what_is_written_is_read() {
    for seed in 0..500 {
        let mut g = Numbers(seed);
        let (n, m) = (1 + g.below(4), 1 + g.below(6));
        let cells: Vec<Vec<String>> = (0..m).map(|_| (0..n).map(|_| g.text()).collect()).collect();
        let end = ["\n", "\r\n", "\r"][g.below(3)];
        let quoted = |t: &str| format!("\"{}\"", t.replace('"', "\"\""));
        let mut t = (0..n)
            .map(|k| format!("c{k}"))
            .collect::<Vec<_>>()
            .join(",")
            + end;
        for row in &cells {
            t += &row
                .iter()
                .map(|c| {
                    let plain = !c.is_empty() && !c.contains(['"', ',', '\n', '\r']) && c != "NA";
                    if plain { c.clone() } else { quoted(c) }
                })
                .collect::<Vec<_>>()
                .join(",");
            t += end;
        }
        let r = read_quoted(&t, &vec![Kind::Text; n]);
        assert_eq!(
            (r.rows as usize, r.other_widths),
            (m, 0),
            "seed {seed}: {t:?}"
        );
        for k in 0..n {
            let expected: Vec<Option<&str>> = cells.iter().map(|row| Some(&*row[k])).collect();
            assert_eq!(texts(&r.columns[k]), expected, "seed {seed}: {t:?}");
        }
        // Inference changes no text: a column of text has the texts of the file, and
        // a column of another kind has a cell for each row.
        for (k, c) in read_quoted(&t, &vec![Kind::Infer; n])
            .columns
            .iter()
            .enumerate()
        {
            assert_eq!(c.len(), m);
            if matches!(c, Column::Character(_)) {
                let expected: Vec<Option<&str>> = cells.iter().map(|row| Some(&*row[k])).collect();
                assert_eq!(texts(c), expected, "seed {seed}: {t:?}");
            }
        }
    }
}

#[test]
fn any_text_is_read_or_refused() {
    for seed in 0..3000 {
        let mut g = Numbers(seed);
        let t: String = (0..g.below(12)).map(|_| g.text()).collect();
        if let Ok(csv) = Csv::new(&t, Options::default()) {
            let n = csv.header().len();
            for kind in [Kind::Infer, Kind::Text, Kind::Double, Kind::DateTime] {
                if let Ok(r) = csv.read(&vec![ColumnSpec::new(kind); n], &limit(5)) {
                    assert!(r.columns.iter().all(|c| c.len() as u64 == r.rows));
                }
            }
        }
    }
}

struct Strings(Vec<Option<String>>);

impl rtemis_r8_io::Cells for Strings {
    fn is_text(&self) -> bool {
        true
    }
    fn text(&self, row: usize, out: &mut String) -> bool {
        match &self.0[row] {
            Some(t) => {
                out.push_str(t);
                true
            }
            None => false,
        }
    }
}

#[test]
fn a_table_that_is_written_reads_back() {
    for seed in 0..500 {
        let mut g = Numbers(seed);
        let (n, m) = (1 + g.below(3), 1 + g.below(6));
        let columns: Vec<Strings> = (0..n)
            .map(|_| Strings((0..m).map(|_| (g.below(5) > 0).then(|| g.text())).collect()))
            .collect();
        let names: Vec<String> = (0..n).map(|k| format!("{}{k}", g.text())).collect();
        let names: Vec<&str> = names.iter().map(String::as_str).collect();
        let cells: Vec<&dyn rtemis_r8_io::Cells> = columns
            .iter()
            .map(|c| c as &dyn rtemis_r8_io::Cells)
            .collect();
        let mut out = Vec::new();
        let delimiter = b",\t;"[g.below(3)];
        rtemis_r8_io::write(&mut out, &names, &cells, m, delimiter).unwrap();
        let t = String::from_utf8(out).unwrap();
        let csv = Csv::new(&t, Options::default().delimiter(delimiter)).unwrap();
        assert_eq!(csv.header(), names, "seed {seed}: {t:?}");
        let specs =
            vec![ColumnSpec::new(Kind::Text).missing(vec![String::new(), "NA".to_string()]); n];
        let r = csv.read(&specs, &limit(0).na_quoted(false)).unwrap();
        for (c, written) in r.columns.iter().zip(&columns) {
            let expected: Vec<Option<&str>> = written.0.iter().map(Option::as_deref).collect();
            assert_eq!(texts(c), expected, "seed {seed}: {t:?}");
        }
    }
}

#[test]
fn a_quoted_text_is_a_level() {
    let r = read_quoted(
        "g\n\"\"\n\"NA\"\n\nNA\nx\n",
        &[Kind::factor(vec![
            "".to_string(),
            "NA".to_string(),
            "x".to_string(),
        ])],
    );
    assert_eq!(
        codes(&r.columns[0]),
        [1, 2, MISSING_INTEGER, MISSING_INTEGER, 3]
    );
}

#[test]
fn a_clock_reading_is_an_instant_of_its_zone() {
    let t =
        "at\n2024-06-01 08:15:00\n2024-03-10 02:30:00\n2024-11-03 01:30:00\n2024-06-01T08:15:00Z\n";
    let csv = Csv::new(t, Options::default()).unwrap();
    let zone = Zone::from_name("America/New_York").unwrap();
    let options = ReadOptions::default().limit(5).zone(Some(zone.clone()));
    let declared = csv
        .read(&[ColumnSpec::new(Kind::DateTime)], &options)
        .or_else(ReadError::into_columns)
        .unwrap();
    // 08:15 in New York in June is 12:15 UTC; an offset keeps its instant. The clock
    // skips 02:30 on 2024-03-10 and shows 01:30 twice on 2024-11-03.
    assert_eq!(
        declared.columns[0],
        date_time(vec![
            1_717_244_100_000_000,
            rtemis_r8_io::MISSING_DATETIME,
            rtemis_r8_io::MISSING_DATETIME,
            1_717_229_700_000_000
        ])
    );
    let unread: Vec<_> = declared
        .unread
        .iter()
        .map(|u| (u.text.as_deref(), u.rows.clone()))
        .collect();
    assert_eq!(
        unread,
        [
            (Some("2024-03-10 02:30:00"), vec![1]),
            (Some("2024-11-03 01:30:00"), vec![2])
        ]
    );
    // Inferred, the column of such texts is text.
    let inferred = csv.read(&[ColumnSpec::new(Kind::Infer)], &options).unwrap();
    assert!(matches!(inferred.columns[0], Column::Character(_)));
    assert!(Zone::from_name("Mars/Olympus").is_err());
    assert_eq!(Zone::from_name("UTC").unwrap().instant(5), Ok(5));
}

#[test]
fn a_text_without_an_offset_is_civil_without_a_zone_and_an_instant_with_one() {
    use rtemis_r8::ir::FieldType;
    let t = "c,o,m\n2024-03-10 02:30:00,2024-03-10T02:30:00Z,2024-03-10 02:30:00\n\
             2024-06-01 08:15,2024-06-01T08:15:00+02:00,2024-06-01T08:15:00Z\n";
    let csv = Csv::new(t, Options::default()).unwrap();
    let specs = vec![ColumnSpec::new(Kind::Infer); 3];
    let civil = csv.read(&specs, &ReadOptions::default()).unwrap();
    // Without a zone, a text without an offset is a civil date-time, one with an
    // offset an instant whose zone is unset, and a column of both text.
    assert_eq!(
        civil.columns[0],
        Column::CivilDatetime(vec![1_710_037_800_000_000, 1_717_229_700_000_000].into())
    );
    assert_eq!(
        civil.columns[1],
        date_time(vec![1_710_037_800_000_000, 1_717_222_500_000_000])
    );
    assert!(matches!(civil.columns[2], Column::Character(_)));
    assert_eq!(civil.column_type(0), FieldType::CivilDatetime);
    assert_eq!(
        civil.column_type(1),
        FieldType::Posixct {
            zone: None,
            round_to_microsecond: false
        }
    );
    // With a zone, a text without an offset is the instant at which the zone's
    // clocks show it, and the column states the zone; a column of offsets alone
    // states none. A column that mixes the two reads as instants.
    let utc = ReadOptions::default().zone(Some(Zone::from_name("UTC").unwrap()));
    let instants = csv.read(&specs, &utc).unwrap();
    assert_eq!(
        instants.columns[0],
        date_time(vec![1_710_037_800_000_000, 1_717_229_700_000_000])
    );
    assert_eq!(
        instants.column_type(0),
        FieldType::Posixct {
            zone: Some("UTC".into()),
            round_to_microsecond: false
        }
    );
    assert_eq!(instants.zone_of(1), None);
    assert_eq!(
        instants.columns[2],
        date_time(vec![1_710_037_800_000_000, 1_717_229_700_000_000])
    );
    assert_eq!(instants.zone_of(2), Some("UTC"));
    // A declared civil column reads a text without an offset alone; a declared
    // column of instants reads such a text only with a zone, and states the
    // zone of its type.
    let declared = [
        ColumnSpec::new(Kind::Civil),
        ColumnSpec::new(Kind::Civil),
        ColumnSpec::new(Kind::DateTime),
    ];
    let d = csv
        .read(&declared, &ReadOptions::default())
        .or_else(ReadError::into_columns)
        .unwrap();
    assert_eq!(
        d.columns[1],
        Column::CivilDatetime(vec![rtemis_r8_io::MISSING_DATETIME; 2].into())
    );
    assert_eq!(
        d.columns[2],
        date_time(vec![rtemis_r8_io::MISSING_DATETIME, 1_717_229_700_000_000])
    );
    let d = csv
        .read(&declared, &utc)
        .or_else(ReadError::into_columns)
        .unwrap();
    assert_eq!(
        d.columns[2],
        date_time(vec![1_710_037_800_000_000, 1_717_229_700_000_000])
    );
    assert_eq!(d.zone_of(2), None);
}

#[test]
fn a_column_reads_as_the_type_of_its_cells() {
    use rtemis_r8::ir::{DoubleType, FieldType};
    let t = "o,x,d,f\nb,1.5,2024-06-01T08:15:00Z,\na,Inf,,\nb,2,2024-06-02T08:15:00Z,\n";
    let csv = Csv::new(t, Options::default()).unwrap();
    let specs = vec![
        ColumnSpec::new(Kind::FactorOpen { ordered: true }),
        ColumnSpec::new(Kind::Infer),
        ColumnSpec::new(Kind::DateTime).zone(Some("Europe/Paris".to_string())),
        ColumnSpec::new(Kind::FactorOpen { ordered: false }),
    ]
    .into_iter()
    .map(|s| s.missing(vec![String::new()]))
    .collect::<Vec<_>>();
    let r = csv.read(&specs, &limit(5)).unwrap();
    // An open factor has the levels of its cells in byte order, and the ordered
    // flag that its spec states.
    assert_eq!(
        r.kind_of(0),
        Kind::Factor {
            levels: vec!["a".to_string(), "b".to_string()],
            ordered: true
        }
    );
    assert_eq!(codes(&r.columns[0]), [2, 1, 2]);
    assert_eq!(
        r.column_type(0),
        FieldType::Factor {
            levels: vec!["a".into(), "b".into()].into(),
            ordered: true,
            missing: false,
        }
    );
    // An inferred column of doubles admits infinite values where it holds one.
    assert_eq!(
        r.column_type(1),
        FieldType::Double(DoubleType {
            infinite: true,
            ..Default::default()
        })
    );
    // A date-time column states its spec's zone, optional where a cell is missing.
    assert_eq!(
        r.column_type(2),
        FieldType::Option {
            inner: Box::new(FieldType::Posixct {
                zone: Some("Europe/Paris".into()),
                round_to_microsecond: false
            })
        }
    );
    // An open factor whose cells are all missing has no level.
    assert_eq!(r.factor_without_levels(&specs), Some(3));
}

#[test]
fn a_declared_column_reads_as_its_type() {
    use rtemis_r8::declared::DeclaredColumn;
    use rtemis_r8::ir::FieldType;
    let factor = FieldType::Factor {
        levels: ["lo", "hi"].map(Into::into).into(),
        ordered: true,
        missing: false,
    };
    let open = FieldType::FactorOpen {
        ordered: true,
        missing: false,
    };
    let zoned = FieldType::Posixct {
        zone: Some("Europe/Athens".into()),
        round_to_microsecond: false,
    };
    let levels = vec!["lo".to_string(), "hi".to_string()];
    let ordered = true;
    let cases = [
        (FieldType::Logical, Kind::Logical, None),
        (FieldType::Integer(Default::default()), Kind::Integer, None),
        (FieldType::Double(Default::default()), Kind::Double, None),
        (FieldType::Character(Default::default()), Kind::Text, None),
        (FieldType::Date, Kind::Date, None),
        (FieldType::CivilDatetime, Kind::Civil, None),
        (zoned, Kind::DateTime, Some("Europe/Athens")),
        (factor, Kind::Factor { levels, ordered }, None),
        (open, Kind::FactorOpen { ordered }, None),
    ];
    for (ty, kind, zone) in &cases {
        let mut column = DeclaredColumn::new("x", ty).expect("a column type");
        column.sensitive = true;
        let spec = ColumnSpec::of_declared(&column);
        assert_eq!(&spec.kind, kind);
        assert_eq!(spec.zone.as_deref(), *zone);
        assert!(spec.declared && spec.sensitive);
    }
}

#[test]
fn a_read_that_leaves_out_a_cell_or_a_line_is_an_error() {
    let of = |text: &str, kind: Kind| {
        let csv = Csv::new(text, Options::default()).unwrap();
        csv.read(&vec![ColumnSpec::new(kind); 2], &limit(5))
    };
    assert_eq!(of("a,b\n1,2\n", Kind::Double).unwrap().rows, 1);
    let e = of("a,b\n1,x\ny,2\n", Kind::Double).unwrap_err();
    assert_eq!(e.to_string(), "2 cells did not read");
    let ReadError::Incomplete(e) = e else {
        panic!("an incomplete read")
    };
    let cells: Vec<_> = e.unread_cells().iter().map(|c| (c.column, c.row)).collect();
    assert_eq!(cells, [(0, 1), (1, 0)]);
    assert_eq!((e.unread().len(), e.other_widths().1), (2, 0));
    let read = e.into_columns();
    assert!(!read.is_complete());
    assert_eq!((read.rows, read.unread.len()), (2, 2));
    let e = of("a,b\n1\n1,2\n", Kind::Double).unwrap_err();
    assert_eq!(
        e.to_string(),
        "1 line of another number of cells than the header"
    );
    let ReadError::Incomplete(e) = e else {
        panic!("an incomplete read")
    };
    let (lines, all) = e.other_widths();
    assert_eq!((lines[0].line, lines[0].cells, all), (2, 1, 1));
    // A text that does not split holds no read.
    let e = of("a,b\n\"x", Kind::Text).unwrap_err();
    assert!(matches!(e.into_columns(), Err(ReadError::Malformed(_))));
    // A stored text that is no number is an error too.
    let stored = rtemis_r8_io::read_stored(
        &[ColumnSpec::new(Kind::Double)],
        1,
        |_| {
            [rtemis_r8_io::Stored::Text {
                text: "x".into(),
                quoted: false,
            }]
            .into_iter()
        },
        |_| Kind::Text,
        &limit(5),
    );
    assert_eq!(stored.unwrap_err().to_string(), "1 cell did not read");
}

/// Without a header every line is a row, and the columns have the names of their places.
#[test]
fn a_text_without_a_header_names_its_columns() {
    let of = Options::default().header(false);
    let csv = Csv::new("\na,5\nb\nc,7\n", of).unwrap();
    assert_eq!(csv.header(), ["x_1", "x_2"]);
    let specs = vec![ColumnSpec::new(Kind::Infer).declared(false); 2];
    let refused = csv.read(&specs, &ReadOptions::default()).unwrap_err();
    let read = refused.into_columns().unwrap();
    assert_eq!(read.rows, 2);
    assert_eq!((read.widths[0].line, read.other_widths), (3, 1));
}

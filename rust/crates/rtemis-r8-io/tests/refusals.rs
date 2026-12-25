//! The arguments of a read that do not apply ([`rtemis_r8_io::Refusal`]), before
//! the read and after the decision of `"smart"`, and their messages.

mod columns;
use columns::Column;
use rtemis_r8_io::message::refusal;
use rtemis_r8_io::{
    ColumnSpec, Csv, CsvError, Decision, Kind, Limits, Options, Placed, Read, ReadOptions, Refused,
    Scalar, Stored, read_stored, text_column_name,
};

fn spec(kind: Kind) -> ColumnSpec {
    ColumnSpec::new(kind).missing(["", "NA"])
}

fn read(t: &str, specs: &[ColumnSpec]) -> Read {
    Csv::new(t, Options::default())
        .unwrap()
        .read(specs, &ReadOptions::default())
        .or_else(CsvError::partial)
        .unwrap()
}

/// A file of one column `x` of the cells.
fn file(cells: &[&str]) -> String {
    let mut t = String::from("x\n");
    for c in cells {
        t.push_str(c);
        t.push('\n');
    }
    t
}

fn message(t: &str, specs: &[ColumnSpec]) -> Option<String> {
    let header: Vec<String> = Csv::new(t, Options::default()).unwrap().header().to_vec();
    read(t, specs)
        .refused
        .as_ref()
        .map(|r| refusal(&header, specs, r))
}

#[test]
fn smart_checks_recode_against_the_kind_it_decided() {
    let numbers = file(&["12"; 12]);
    // A text that reads as the decided kind.
    let s = spec(Kind::Smart).recode([("12", Scalar::Integer(99))]);
    let r = read(&numbers, std::slice::from_ref(&s));
    let refused = r.refused.as_ref().unwrap();
    assert_eq!(refused.why, Refused::Reads(0));
    assert_eq!(refused.decision, Some(Decision::Kind(Kind::Integer)));
    assert!(r.columns.is_empty());
    assert_eq!(
        message(&numbers, &[s]).unwrap(),
        "`recode_in` gives a value for \"12\" of `x`, which reads as it is: \
         `infer_types = \"smart\"` reads `x` as integer"
    );
    // A value of another kind than the decided one.
    let s = spec(Kind::Smart).recode([("pending", Scalar::Text("zz".into()))]);
    let mut cells = vec!["12"; 12];
    cells.push("pending");
    assert_eq!(
        read(&file(&cells), &[s]).refused.unwrap().why,
        Refused::Kind(0)
    );
    // A column decided text, and one of fewer than 10 sampled cells.
    let texts = file(&["abc"; 12]);
    let s = spec(Kind::Smart).recode([("pending", Scalar::Integer(0))]);
    assert_eq!(
        message(&texts, &[s]).unwrap(),
        "`recode_in` names `x`, which `infer_types = \"smart\"` reads as text; a value is of a \
         declared column"
    );
    let few = file(&["12"; 4]);
    let s = spec(Kind::Smart).limits_here(Limits::new(Some(0.5), None).unwrap());
    let r = read(&few, std::slice::from_ref(&s));
    assert_eq!(
        r.refused.as_ref().unwrap().decision,
        Some(Decision::FewCells)
    );
    assert!(
        message(&few, &[s])
            .unwrap()
            .starts_with("`limits_in` names `x`, which has fewer")
    );
    // A recode that applies is read.
    let mut cells = vec!["12"; 12];
    cells.push("pending");
    let s = spec(Kind::Smart).recode([("pending", Scalar::Integer(0))]);
    let r = read(&file(&cells), &[s]);
    assert!(r.refused.is_none());
    assert!(matches!(&r.columns[0], Column::Integer(x) if x[12] == 0));
}

#[test]
fn a_fraction_of_recode_makes_a_decided_integer_column_double() {
    let s = spec(Kind::Smart).recode([("<0.3", Scalar::Double(0.15))]);
    // The text does not occur, and the column is double all the same.
    let r = read(&file(&["12"; 12]), &[s]);
    assert!(matches!(&r.columns[0], Column::Double(x) if x[0] == 12.0));
}

#[test]
fn limits_that_no_column_reads_are_refused() {
    let t = "x,y\n<0.3,a\n";
    let specs = [
        spec(Kind::Infer).limits(Limits::new(Some(0.5), None).unwrap()),
        spec(Kind::Infer).limits(Limits::new(Some(0.5), None).unwrap()),
    ];
    let r = read(t, &specs);
    let refused = r.refused.as_ref().unwrap();
    assert_eq!(
        (refused.column, refused.why),
        (None, Refused::LimitsNowhere)
    );
    // A declared column of numbers reads them.
    let specs = [
        spec(Kind::Double).limits(Limits::new(Some(0.5), None).unwrap()),
        spec(Kind::Infer).limits(Limits::new(Some(0.5), None).unwrap()),
    ];
    assert!(read(t, &specs).refused.is_none());
    // Limits of a column that holds no numbers.
    let specs = [
        spec(Kind::Infer).limits_here(Limits::new(Some(0.5), None).unwrap()),
        spec(Kind::Infer),
    ];
    assert_eq!(read(t, &specs).refused.unwrap().why, Refused::Limits);
}

#[test]
fn a_stored_whole_number_reads_as_a_double_where_it_is_exact() {
    let cells = [
        Stored::Integer(1 << 60),
        Stored::Integer((1 << 53) + 1),
        Stored::Integer(i64::MAX),
    ];
    let r = read_stored(
        &[spec(Kind::Double)],
        3,
        |_| cells.iter().cloned(),
        |_| Kind::Integer,
        &ReadOptions::default(),
    )
    .unwrap_or_else(|e| *e.0);
    assert!(
        matches!(&r.columns[0], Column::Double(x) if x[0] == (1u64 << 60) as f64 && x[1].is_nan())
    );
    let texts: Vec<_> = r.unread.iter().filter_map(|u| u.text.clone()).collect();
    assert_eq!(texts, ["9007199254740993", "9223372036854775807"]);
}

#[test]
fn the_columns_of_texts_follow_their_columns() {
    let header = ["id".to_string(), "crp".to_string(), "note".to_string()];
    let t = "id,crp,note\n1,<0.3,a\n";
    let specs = [
        spec(Kind::Integer),
        spec(Kind::Double)
            .limits(Limits::new(Some(0.5), None).unwrap())
            .keep_text(true),
        spec(Kind::Text),
    ];
    let r = read(t, &specs);
    let placed: Vec<(String, Placed)> = r.table_columns(&header);
    assert_eq!(
        placed,
        [
            ("id".to_string(), Placed::Column(0)),
            ("crp".to_string(), Placed::Column(1)),
            ("crp.text".to_string(), Placed::Texts(1)),
            ("note".to_string(), Placed::Column(2)),
        ]
    );
    assert_eq!(r.texts_of(1).unwrap().get(0), Some("<0.3"));
    assert_eq!(text_column_name("crp"), "crp.text");
}

/// A text that a message quotes writes `"` and `\` with a backslash and its
/// control characters as the core writes them, `\t` and `\u{1b}`.
#[test]
fn a_quoted_text_escapes_its_control_characters() {
    assert_eq!(
        rtemis_r8_io::message::quote("a\u{1b}[31mb\t\"c\\"),
        "\"a\\u{1b}[31mb\\t\\\"c\\\\\""
    );
}

/// `Limits::new()` takes `below` in [0, 1] and `above` in [1, Inf), the
/// bounds that `R8::Limits` declares, and refuses another factor with the
/// refusal `limits_factor`, which the core words.
#[test]
fn the_factors_of_limits_keep_a_value_on_its_side() {
    use rtemis_r8::diagnostic::{Diagnostic, Refusal};
    use rtemis_r8::problem::RSyntax;
    use rtemis_r8_io::records::IoRefusal;
    use rtemis_r8_io::text::Side;
    for (below, above) in [(0.0, 1.0), (1.0, 1e6), (0.5, 2.0)] {
        let l = Limits::new(Some(below), Some(above)).unwrap();
        assert_eq!((l.below(), l.above()), (Some(below), Some(above)));
    }
    assert!(Limits::new(None, None).unwrap().is_empty());
    let side = |below: Option<f64>, above: Option<f64>| match Limits::new(below, above) {
        Err(r) => match *r {
            IoRefusal::LimitsFactor { side, .. } => Some(side),
            _ => None,
        },
        Ok(_) => None,
    };
    for f in [-0.5, 1.5, f64::NAN, f64::INFINITY] {
        assert_eq!(side(Some(f), None), Some(Side::Below), "below = {f}");
    }
    for f in [0.0, 0.999, f64::INFINITY, f64::NAN] {
        assert_eq!(side(None, Some(f)), Some(Side::Above), "above = {f}");
    }
    let r = Limits::new(Some(2.0), None).unwrap_err();
    assert_eq!(r.code(), "limits_factor");
    assert_eq!(
        Diagnostic::refusal(&*r, &RSyntax).render(&RSyntax),
        "`limits()` takes `below` from 0 to 1, so that a limit below its number reads as a \
         value at most that number. [limits_factor]\n    \
         Expected: a number from 0 to 1, such as 0.5\n    \
         Received: 2"
    );
}

/// A limit of a negative number does not read under any factor: it is a text
/// that does not read, and a limit of 0 reads as 0.
#[test]
fn a_limit_of_a_negative_number_does_not_read() {
    let s = spec(Kind::Double).limits(Limits::new(Some(0.5), Some(2.0)).unwrap());
    let r = read(&file(&["<-5", "> -2", "<0", "3"]), &[s]);
    let missing = rtemis_r8_io::missing_double().to_bits();
    match &r.columns[0] {
        Column::Double(x) => {
            assert_eq!(x[0].to_bits(), missing);
            assert_eq!(x[1].to_bits(), missing);
            assert_eq!(&x[2..], &[0.0, 3.0]);
        }
        c => panic!("{c:?}"),
    }
    let texts: Vec<_> = r.unread.iter().map(|u| u.text.as_deref()).collect();
    assert_eq!(texts, [Some("<-5"), Some("> -2")]);
}

#[test]
fn a_zone_or_a_level_that_no_column_takes_is_refused_before_the_first_cell() {
    let refused = |s: ColumnSpec, code: &str, text: &str| {
        let specs = [s];
        let r = read("x\n1\n", &specs);
        assert!(r.columns.is_empty() && r.rows == 0);
        let header = ["x".to_string()];
        let why = r.refused.unwrap();
        let d = rtemis_r8_io::records::read_refusal(
            &header,
            &specs,
            &why,
            &rtemis_r8::problem::Neutral,
        );
        assert_eq!(d.code, code);
        assert_eq!(d.headline, text);
        let stored = read_stored(
            &specs,
            1,
            |_| std::iter::once(Stored::Missing),
            |_| Kind::Text,
            &ReadOptions::default(),
        )
        .unwrap_or_else(|e| *e.0);
        assert_eq!(stored.refused, Some(why));
    };
    let base = rtemis_r8::zone::database_text();
    refused(
        spec(Kind::DateTime).zone(Some("Mars/Base".into())),
        "zone_unknown",
        &format!("The zone of `x` must be a name of {base}, not \"Mars/Base\"."),
    );
    let repeated = || spec(Kind::factor(["a", "b", "a"]));
    refused(
        repeated(),
        "level_repeated",
        "The levels of `x` must be distinct, and \"a\" was given twice.",
    );
    refused(
        repeated().sensitive(true),
        "level_repeated",
        "The levels of `x` must be distinct, and one was given twice.",
    );
}

#[test]
fn a_column_holds_the_zone_that_its_cells_were_read_in() {
    let zone = rtemis_r8::civil::Zone::from_name("Asia/Tokyo").unwrap();
    let options = ReadOptions::default().zone(Some(zone));
    let read = |s: ColumnSpec| {
        Csv::new("x\n2026-01-02 03:04:05\n", Options::default())
            .unwrap()
            .read(&[s], &options)
            .unwrap()
    };
    let of = |r: &Read| match &r.columns[0] {
        Column::DateTime(x) => x.zone().map(str::to_string),
        other => panic!("{other:?}"),
    };
    let r = read(spec(Kind::Infer).declared(false));
    assert_eq!(of(&r).as_deref(), Some("Asia/Tokyo"));
    let r = read(spec(Kind::DateTime).zone(Some("UTC".into())));
    assert_eq!(of(&r).as_deref(), Some("UTC"));
}

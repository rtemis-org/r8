//! The arguments of a read that do not apply ([`rtemis_r8_io::Refusal`]), before
//! the read and after the decision of `"smart"`, and their messages.

use rtemis_r8_io::message::{keep_text_refusal, refusal};
use rtemis_r8_io::{
    Column, ColumnSpec, Csv, Decision, Kind, Limits, Options, Placed, Read, ReadOptions, Refused,
    Scalar, Stored, read_stored, text_column_name,
};

fn spec(kind: Kind) -> ColumnSpec {
    ColumnSpec::new(kind).missing(["", "NA"])
}

fn read(t: &str, specs: &[ColumnSpec]) -> Read {
    Csv::new(t, Options::default())
        .unwrap()
        .read(specs, &ReadOptions::default())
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
    let s = spec(Kind::Smart).limits_here(Limits::new(Some(0.5), None));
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
        spec(Kind::Infer).limits(Limits::new(Some(0.5), None)),
        spec(Kind::Infer).limits(Limits::new(Some(0.5), None)),
    ];
    let r = read(t, &specs);
    let refused = r.refused.as_ref().unwrap();
    assert_eq!(
        (refused.column, refused.why),
        (None, Refused::LimitsNowhere)
    );
    // A declared column of numbers reads them.
    let specs = [
        spec(Kind::Double).limits(Limits::new(Some(0.5), None)),
        spec(Kind::Infer).limits(Limits::new(Some(0.5), None)),
    ];
    assert!(read(t, &specs).refused.is_none());
    // Limits of a column that holds no numbers.
    let specs = [
        spec(Kind::Infer).limits_here(Limits::new(Some(0.5), None)),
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
    );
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
            .limits(Limits::new(Some(0.5), None))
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
    let keep = |k: &[&str], open: bool| {
        let k: Vec<String> = k.iter().map(|s| s.to_string()).collect();
        keep_text_refusal(&header, &k, open)
    };
    assert_eq!(keep(&["crp"], true), None);
    assert!(keep(&["crp", "crp"], true).unwrap().contains("twice"));
    assert!(keep(&["x"], true).unwrap().contains("not a column"));
    assert!(keep(&["crp"], false).unwrap().contains("closed"));
    let header = ["crp".to_string(), "crp.text".to_string()];
    assert!(
        keep_text_refusal(&header, &["crp".to_string()], true)
            .unwrap()
            .contains("already")
    );
}

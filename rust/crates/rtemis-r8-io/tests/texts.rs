//! The original texts of the cells that did not read as written
//! ([`rtemis_r8_io::ColumnsRead::texts`]).

mod columns;
use columns::{Column, Texts};
use rtemis_r8_io::{
    ColumnSpec, ColumnsRead, Csv, Kind, Options, ReadError, ReadOptions, Replacement, Scalar,
    Stored, read_stored, text_column_name,
};

fn spec(kind: Kind, keep_text: bool) -> ColumnSpec {
    ColumnSpec::new(kind)
        .missing(vec![String::new(), "NA".to_string()])
        .keep_text(keep_text)
}

fn all(t: &Texts) -> Vec<Option<&str>> {
    (0..t.len()).map(|i| t.get(i)).collect()
}

fn csv(t: &str, specs: &[ColumnSpec]) -> ColumnsRead {
    Csv::new(t, Options::default())
        .unwrap()
        .read(specs, &ReadOptions::default())
        .or_else(ReadError::into_columns)
        .unwrap()
}

#[test]
fn a_column_keeps_texts_where_its_spec_asks() {
    let r = csv(
        "a,b\n1,x\n<0.1,y\n",
        &[spec(Kind::Double, true), spec(Kind::Text, false)],
    );
    assert_eq!(r.texts.len(), 1);
    assert_eq!(r.texts[0].0, 0);
    assert_eq!(all(&r.texts[0].1), [None, Some("<0.1")]);
    // A read that keeps none holds no texts.
    let r = csv("a\n1\n<0.1\n", &[spec(Kind::Double, false)]);
    assert!(r.texts.is_empty());
    assert_eq!(text_column_name("crp"), "crp.text");
}

#[test]
fn stored_cells_keep_their_texts() {
    // A typed value whose text is a missing code, a recoded value, and a value that
    // does not read.
    let cells: Vec<Stored<'static>> = vec![
        Stored::Integer(4),
        Stored::Integer(-99),
        Stored::Missing,
        Stored::Double(2.5),
        Stored::Double(3.5),
    ];
    let specs = [spec(Kind::Integer, true)
        .missing_here(vec!["-99".to_string()])
        .recode(vec![("2.5".to_string(), Scalar::Integer(2))])];
    let r = read_stored(
        &specs,
        5,
        |_| cells.clone().into_iter(),
        |_| Kind::Integer,
        &ReadOptions::default(),
    )
    .or_else(ReadError::into_columns)
    .unwrap();
    assert!(matches!(
        &r.columns[0],
        Column::Integer(x) if x[0] == 4 && x[3] == 2
    ));
    assert_eq!(
        all(&r.texts[0].1),
        [None, Some("-99"), None, Some("2.5"), Some("3.5")]
    );
    // The missing code and the recoded value are replaced texts, each with its
    // first row.
    let replaced: Vec<(&str, Replacement, u64)> = r
        .replaced
        .iter()
        .map(|x| (x.text.as_deref().unwrap(), x.why, x.first_row))
        .collect();
    assert_eq!(
        replaced,
        [
            ("-99", Replacement::Missing, 1),
            ("2.5", Replacement::Recoded, 3)
        ]
    );
    assert_eq!(r.unread[0].text.as_deref(), Some("3.5"));
}

//! A host's columns of text, which [`rtemis_r8_io::ColumnSpec::infer_texts`]
//! marks, read by the grammar of a file's cells; and stored texts without the
//! mark, as a Parquet STRING column holds them.

use std::borrow::Cow;

mod columns;
use columns::Column;
use rtemis_r8::problem::Neutral;
use rtemis_r8_io::message::inference_lines;
use rtemis_r8_io::{
    ColumnSpec, ColumnsRead, Csv, Kind, Options, ReadError, ReadOptions, Scalar, Stored, TypeBasis,
    read_stored,
};

fn spec(kind: Kind, infer_texts: bool) -> ColumnSpec {
    ColumnSpec::new(kind)
        .missing(vec![String::new(), "NA".to_string()])
        .infer_texts(infer_texts)
}

/// The stored cells of a host's character vector: `None` is a missing cell.
fn texts(cells: &[Option<&'static str>]) -> Vec<Stored<'static>> {
    cells
        .iter()
        .map(|c| match c {
            Some(t) => Stored::Text {
                text: Cow::Borrowed(t),
                quoted: false,
            },
            None => Stored::Missing,
        })
        .collect()
}

/// Reads columns of stored texts, each of `rows` cells, as the columns of `specs`.
fn read(columns: &[Vec<Stored<'static>>], specs: &[ColumnSpec]) -> ColumnsRead {
    let rows = columns.first().map_or(0, Vec::len) as u64;
    read_stored(
        specs,
        rows,
        |k| columns[k].clone().into_iter(),
        |_| Kind::Text,
        &ReadOptions::default().profile(true),
    )
    .unwrap()
}

fn text_cells(c: &Column) -> Vec<Option<&str>> {
    match c {
        Column::Character(t) => (0..t.len()).map(|i| t.get(i)).collect(),
        other => panic!("a column of text, not {:?}", other.kind()),
    }
}

#[test]
fn a_hosts_texts_read_as_a_files_cells_under_strict() {
    let columns = [
        texts(&[Some("TRUE"), Some("FALSE"), None]),
        texts(&[Some("1"), Some("2"), Some("NA")]),
        texts(&[Some("1"), Some("2.5"), None]),
        texts(&[Some("2024-01-31"), Some("2024-02-01"), None]),
        texts(&[Some("2024-01-31 10:00"), Some("2024-02-01T11:30:00"), None]),
        texts(&[
            Some("2024-01-31T10:00:00Z"),
            Some("2024-02-01 11:30+01:00"),
            None,
        ]),
        texts(&[Some("00123"), Some("2"), None]),
        texts(&[Some("a"), Some("b"), None]),
    ];
    let specs: Vec<ColumnSpec> = (0..columns.len())
        .map(|_| spec(Kind::Infer, true))
        .collect();
    let r = read(&columns, &specs);
    let kinds: Vec<Kind> = (0..r.columns.len()).map(|k| r.kind_of(k)).collect();
    assert_eq!(
        kinds,
        [
            Kind::Logical,
            Kind::Integer,
            Kind::Double,
            Kind::Date,
            Kind::Civil,
            Kind::DateTime,
            Kind::Text,
            Kind::Text,
        ]
    );
    assert!(matches!(&r.columns[1], Column::Integer(x) if x[..2] == [1, 2]));
    // A number with zeros before it is text, and no cell changes to fit.
    assert_eq!(text_cells(&r.columns[6]), [Some("00123"), Some("2"), None]);
    assert_eq!(r.inferred_texts, (0..columns.len()).collect::<Vec<_>>());
    assert!(
        r.profiles
            .iter()
            .all(|p| p.type_basis == TypeBasis::Inferred)
    );
}

#[test]
fn a_mixture_after_cells_are_read_reads_the_column_again_as_text() {
    let columns = [texts(&[Some("1"), Some("2"), Some("a"), Some("3")])];
    let r = read(&columns, &[spec(Kind::Infer, true)]);
    assert_eq!(
        text_cells(&r.columns[0]),
        [Some("1"), Some("2"), Some("a"), Some("3")]
    );
    assert_eq!(r.columns[0].len(), 4);
    // Integers that meet a fraction become doubles, without a second read.
    let columns = [texts(&[Some("1"), Some("2"), Some("2.5")])];
    let r = read(&columns, &[spec(Kind::Infer, true)]);
    assert!(matches!(&r.columns[0], Column::Double(x) if x[..] == [1.0, 2.0, 2.5]));
}

#[test]
fn a_hosts_column_of_missing_cells_stays_text() {
    let columns = [texts(&[None, Some(""), Some("NA")])];
    let r = read(&columns, &[spec(Kind::Infer, true)]);
    assert_eq!(text_cells(&r.columns[0]), [None, None, None]);
    // A CSV column of missing cells reads as logical.
    let csv = Csv::new("x,n\n,1\nNA,2\n", Options::default())
        .unwrap()
        .read(
            &[spec(Kind::Infer, false), spec(Kind::Infer, false)],
            &ReadOptions::default(),
        )
        .unwrap();
    assert_eq!(
        csv.columns[0].kind(),
        rtemis_r8::metadata::ColumnKind::Logical
    );
}

#[test]
fn stored_texts_without_the_mark_stay_text_under_strict() {
    // A Parquet STRING column keeps the kind of text that the file stores.
    let columns = [texts(&[Some("1"), Some("2"), None])];
    let r = read(&columns, &[spec(Kind::Infer, false)]);
    assert_eq!(text_cells(&r.columns[0]), [Some("1"), Some("2"), None]);
    assert!(r.inferred_texts.is_empty());
    assert!(inference_lines(&["x".to_string()], &r, &Neutral).is_empty());
}

#[test]
fn few_sampled_texts_read_as_strict_reads_a_files_cells() {
    // Under `"smart"`, fewer than 10 sampled cells: the grammar of a file's
    // cells, for a host's texts and for a Parquet STRING column alike.
    for marked in [true, false] {
        let columns = [
            texts(&[Some("1"), Some("2"), Some("3")]),
            texts(&[Some("1"), Some("x"), None]),
            texts(&[None, None, None]),
        ];
        let specs = [
            spec(Kind::Smart, marked),
            spec(Kind::Smart, marked),
            spec(Kind::Smart, marked),
        ];
        let r = read(&columns, &specs);
        assert!(matches!(&r.columns[0], Column::Integer(x) if x[..] == [1, 2, 3]));
        assert_eq!(text_cells(&r.columns[1]), [Some("1"), Some("x"), None]);
        assert_eq!(text_cells(&r.columns[2]), [None, None, None]);
        assert_eq!(r.decided.len(), 3);
        assert_eq!(r.decided[0].sampled, 3);
        assert_eq!(r.profiles[0].type_basis, TypeBasis::FewCells);
        assert!(r.inferred_texts.is_empty());
    }
}

#[test]
fn the_inference_of_a_hosts_texts_is_stated() {
    let columns = [
        texts(&[Some("1"), Some("2")]),
        texts(&[Some("a"), Some("b")]),
    ];
    let r = read(
        &columns,
        &[spec(Kind::Infer, true), spec(Kind::Infer, true)],
    );
    assert_eq!(
        inference_lines(&["n".to_string(), "id".to_string()], &r, &Neutral),
        ["integer: `n`; text: `id`."]
    );
}

#[test]
fn a_stored_date_time_beyond_the_range_makes_a_column_text_or_missing() {
    let read = |cell: Stored<'static>, spec: ColumnSpec, stored: Kind| {
        read_stored(
            &[spec],
            2,
            |_| {
                let within = match cell {
                    Stored::Clock(_) => Stored::Clock(0),
                    _ => Stored::DateTime(0),
                };
                [within, cell.clone()].into_iter()
            },
            |_| stored.clone(),
            &ReadOptions::default(),
        )
        .or_else(ReadError::into_columns)
        .unwrap()
    };
    // 9999-12-31 00:00:00.
    let end = 253_402_214_400_000_000;
    for (cell, kind, code) in [
        (
            Stored::DateTime(end),
            Kind::DateTime,
            "9999-12-31T00:00:00Z",
        ),
        (Stored::Clock(end), Kind::Civil, "9999-12-31 00:00:00"),
    ] {
        let r = read(cell.clone(), ColumnSpec::new(Kind::Infer), kind.clone());
        assert_eq!(r.kind_of(0), Kind::Text, "{code}");
        // Declared, the cell does not read.
        let r = read(cell.clone(), ColumnSpec::new(kind.clone()), kind.clone());
        assert_eq!(r.unread.len(), 1, "{code}");
        // A missing code names it, and the others keep their kind.
        let spec = ColumnSpec::new(Kind::Infer).missing([code]);
        let r = read(cell, spec, kind.clone());
        assert_eq!(r.kind_of(0), kind, "{code}");
        assert!(r.unread.is_empty());
    }
}

#[test]
fn a_stored_civil_date_time_has_the_text_that_a_file_holds() {
    let clock = |t: &str| Stored::Clock(rtemis_r8_io::text::clock(t).unwrap());
    let cells = [clock("2024-01-31T10:00:00"), clock("2024-01-31 10:00:00.5")];
    let read = |kind: Kind, recode: Vec<(&str, Scalar)>| {
        read_stored(
            &[ColumnSpec::new(kind).recode(recode)],
            2,
            |_| cells.clone().into_iter(),
            |_| Kind::Civil,
            &ReadOptions::default(),
        )
        .unwrap()
    };
    let written = ["2024-01-31 10:00:00", "2024-01-31 10:00:00.5"];
    let r = read(Kind::Text, Vec::new());
    assert_eq!(text_cells(&r.columns[0]), written.map(Some));
    // `recode` names a cell by the same text.
    let r = read(
        Kind::Integer,
        written
            .iter()
            .zip([1, 2])
            .map(|(t, v)| (*t, Scalar::Integer(v)))
            .collect(),
    );
    assert_eq!(r.columns[0], Column::Integer(vec![1, 2].into()));
    assert!(r.unread.is_empty());
}

#[test]
fn a_stored_instant_reads_as_the_date_of_its_zones_midnight() {
    // 2026-01-31 00:00 in New York, and 2026-01-31 00:00 in UTC.
    let (new_york, utc) = (1_769_835_600_000_000, 1_769_817_600_000_000);
    let read_in = |m: i64, spec: ColumnSpec| {
        let read = read_stored(
            &[spec],
            1,
            |_| [Stored::DateTime(m)].into_iter(),
            |_| Kind::DateTime,
            &ReadOptions::default(),
        )
        .or_else(ReadError::into_columns)
        .unwrap();
        read.unread.is_empty().then(|| read.columns[0].clone())
    };
    let day = Some(Column::Date(vec![20_484].into()));
    let date = || ColumnSpec::new(Kind::Date);
    let zone = |z: &str| date().date_zone(Some(z.to_string()));
    // A file's instants are in UTC.
    assert_eq!(read_in(utc, date()), day);
    assert_eq!(read_in(new_york, date()), None);
    assert_eq!(read_in(new_york, zone("America/New_York")), day);
    assert_eq!(read_in(utc, zone("America/New_York")), None);
    // An unset zone, and one that the database does not hold, show no midnight.
    assert_eq!(read_in(utc, date().date_zone(None)), None);
    assert_eq!(read_in(utc, zone("Foo/Bar")), None);
}

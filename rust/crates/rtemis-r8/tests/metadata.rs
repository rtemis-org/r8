//! The metadata of a table value and its record: every structure round-trips
//! through the codec; a committed golden record decodes to its structure and
//! the current encoder reproduces its bytes; the decoder refuses every form
//! that is not the one encoding of one structure, and damaged and hostile
//! input returns an error without a panic. spec: R8/class-system#table-metadata

use std::path::Path;

use rtemis_r8::access::ColumnFacts;
use rtemis_r8::ir::{Bound, CharacterType, DoubleType, FieldType, IntegerType};
use rtemis_r8::metadata::{ColumnKind, TableMetadata};
use rtemis_r8::record::{self, RecordError};

fn opt(t: FieldType) -> FieldType {
    FieldType::Option { inner: Box::new(t) }
}

fn finite() -> FieldType {
    FieldType::Double(DoubleType::default())
}

fn at_least(min: f64) -> FieldType {
    FieldType::Double(DoubleType {
        lower: Some(Bound {
            value: min,
            exclusive: false,
        }),
        ..Default::default()
    })
}

fn factor(levels: &[&str], ordered: bool) -> FieldType {
    FieldType::Factor {
        levels: levels.iter().map(|&l| l.into()).collect(),
        ordered,
    }
}

fn facts(
    unit: Option<&str>,
    description: Option<&str>,
    of: Option<&str>,
    source: Option<&str>,
) -> ColumnFacts {
    let mut f = ColumnFacts::default();
    f.unit = unit.map(str::to_string);
    f.description = description.map(str::to_string);
    f.of = of.map(str::to_string);
    f.source_name = source.map(str::to_string);
    f
}

/// A structure of every kind of column: R's own types, which store nothing; a
/// stricter double; factors of reordered levels and of the ordered flag; a
/// stated zone; and facts of each member.
fn sample() -> TableMetadata {
    let columns: Vec<(Option<FieldType>, ColumnKind, ColumnFacts)> = vec![
        (None, ColumnKind::Double, ColumnFacts::default()),
        (
            Some(opt(finite())),
            ColumnKind::Double,
            facts(Some("mmHg"), None, None, None),
        ),
        (
            Some(opt(factor(&["neg", "pos"], false))),
            ColumnKind::Factor { ordered: false },
            ColumnFacts::default(),
        ),
        (
            Some(opt(factor(&["pos", "neg"], false))),
            ColumnKind::Factor { ordered: false },
            facts(None, Some("the result"), None, Some("Result")),
        ),
        (
            Some(opt(factor(&["lo", "mid", "hi"], true))),
            ColumnKind::Factor { ordered: true },
            ColumnFacts::default(),
        ),
        (
            Some(opt(FieldType::Posixct {
                zone: Some("Asia/Tokyo".into()),
            })),
            ColumnKind::DateTime,
            ColumnFacts::default(),
        ),
        (
            Some(opt(FieldType::Posixct { zone: None })),
            ColumnKind::DateTime,
            ColumnFacts::default(),
        ),
        (
            Some(FieldType::Character(CharacterType::default())),
            ColumnKind::Character,
            facts(None, None, Some("site"), None),
        ),
        (
            Some(opt(finite())),
            ColumnKind::Double,
            ColumnFacts::default(),
        ),
        (
            Some(opt(FieldType::Integer(IntegerType::default()))),
            ColumnKind::Integer,
            ColumnFacts::default(),
        ),
    ];
    let mut b = TableMetadata::builder(columns.len());
    for (ty, kind, f) in columns {
        b.push(ty, kind.default_type().as_ref(), f);
    }
    b.finish()
}

#[test]
fn the_sample_stores_what_differs_from_each_default() {
    let m = sample();
    assert_eq!(m.len(), 10);
    // R's own double, date-time of an unset zone, and integer store nothing.
    assert_eq!(m.stored(0), None);
    assert_eq!(m.stored(6), None);
    assert_eq!(m.stored(9), None);
    // A factor's type is always stored, and two columns of one type share it.
    assert_eq!(m.stored(2), Some(&opt(factor(&["neg", "pos"], false))));
    assert_eq!(m.stored(3), Some(&opt(factor(&["pos", "neg"], false))));
    assert_eq!(m.entry(1), m.entry(8));
    assert_eq!(m.types().len(), 6);
    assert_eq!(
        m.facts(3).and_then(|f| f.source_name.as_deref()),
        Some("Result")
    );
}

#[test]
fn every_structure_round_trips() {
    let m = sample();
    let bytes = record::encode_table_metadata(&m);
    assert_eq!(
        record::decode_table_metadata(&bytes, m.len()),
        Ok(m.clone())
    );
    // A structure of no stored type and no fact.
    let empty = TableMetadata::empty(3);
    let bytes = record::encode_table_metadata(&empty);
    assert_eq!(record::decode_table_metadata(&bytes, 3), Ok(empty));
    // A select of some columns, and a reorder of every column.
    for positions in [
        vec![9, 2, 0],
        vec![5],
        vec![9, 8, 7, 6, 5, 4, 3, 2, 1, 0],
        vec![],
    ] {
        let g = m.gather(&positions);
        let bytes = record::encode_table_metadata(&g);
        assert_eq!(
            record::decode_table_metadata(&bytes, positions.len()),
            Ok(g)
        );
    }
    // Two and four bytes for each entry of the index.
    for count in [300usize, 70_000] {
        let mut b = TableMetadata::builder(count);
        for i in 0..count {
            b.push(Some(at_least(i as f64)), None, ColumnFacts::default());
        }
        let m = b.finish();
        let bytes = record::encode_table_metadata(&m);
        assert_eq!(record::decode_table_metadata(&bytes, count), Ok(m));
    }
}

#[test]
fn a_structure_has_one_encoding() {
    // The same columns given in any order of construction encode the same
    // list of types; equal structures give equal bytes.
    let a = sample();
    let b = sample().gather(&(0..10).collect::<Vec<_>>());
    assert_eq!(
        record::encode_table_metadata(&a),
        record::encode_table_metadata(&b)
    );
    // 490,000 columns of one stricter double: one type, one byte for each.
    let n = 490_000;
    let mut b = TableMetadata::builder(n);
    for _ in 0..n {
        b.push(Some(finite()), None, ColumnFacts::default());
    }
    let m = b.finish();
    assert_eq!(m.types(), &[finite()]);
    let bytes = record::encode_table_metadata(&m);
    assert!(bytes.len() < n + 32, "{} bytes", bytes.len());
}

/// The golden record of the current format: `tests/fixtures/sample.r8m` holds
/// the sample as that format writes it. With `R8_UPDATE_RECORD=1`, the test
/// writes it.
#[test]
fn the_golden_record_of_the_current_format_reads_and_writes_back() {
    let path = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/fixtures/sample.r8m");
    let m = sample();
    let bytes = record::encode_table_metadata(&m);
    if std::env::var_os("R8_UPDATE_RECORD").is_some() {
        std::fs::write(&path, &bytes).unwrap();
    }
    let golden = std::fs::read(&path).unwrap();
    assert_eq!(record::decode_table_metadata(&golden, m.len()), Ok(m));
    assert_eq!(
        bytes, golden,
        "set R8_UPDATE_RECORD=1 only for a new format version"
    );
}

/// The payload of a record: after the magic bytes, the format, and the
/// checksum.
const PAYLOAD: usize = 4 + 1 + 4;

/// A record of the current format around `payload`.
fn sealed(payload: &[u8]) -> Vec<u8> {
    let mut out = record::TABLE_MAGIC.to_vec();
    out.push(record::FORMAT as u8);
    out.extend_from_slice(&record::crc32c(payload).to_le_bytes());
    out.extend_from_slice(payload);
    out
}

fn type_bytes(t: &FieldType) -> Vec<u8> {
    record::type_bytes(t)
}

fn refused(payload: &[u8], columns: usize) -> String {
    match record::decode_table_metadata(&sealed(payload), columns) {
        Err(RecordError::TableForm(why)) => why,
        other => panic!("expected a refusal of the form, got {other:?}"),
    }
}

#[test]
fn a_form_other_than_the_one_encoding_is_refused() {
    let a = type_bytes(&opt(finite()));
    let b = type_bytes(&opt(factor(&["x"], false)));
    let (first, second) = if a < b { (a, b) } else { (b, a) };
    // Types out of order, or repeated.
    let mut p = vec![2, 2];
    p.extend(&second);
    p.extend(&first);
    p.extend([1, 2, 0]);
    assert!(refused(&p, 2).contains("in the order of their bytes"));
    let mut p = vec![2, 2];
    p.extend(&first);
    p.extend(&first);
    p.extend([1, 2, 0]);
    assert!(refused(&p, 2).contains("in the order of their bytes"));
    // A type of no column.
    let mut p = vec![2, 2];
    p.extend(&first);
    p.extend(&second);
    p.extend([1, 1, 0]);
    assert!(refused(&p, 2).contains("the type of no column"));
    // An entry beyond the types.
    let mut p = vec![1, 1];
    p.extend(&first);
    p.extend([2, 0]);
    assert!(refused(&p, 1).contains("names no column type"));
    // Another number of columns than the table's.
    let mut p = vec![3, 1];
    p.extend(&first);
    p.extend([1, 1, 1, 0]);
    assert!(refused(&p, 2).contains("states 3 columns, and the table has 2"));
    // Facts out of order, beyond the columns, or of no fact.
    assert!(refused(&[2, 0, 2, 1, 1, 1, b'a', 0, 1, 1, b'b'], 2).contains("increasing positions"));
    assert!(refused(&[2, 0, 1, 2, 1, 1, b'a'], 2).contains("increasing positions"));
    assert!(refused(&[2, 0, 1, 0, 0], 2).contains("are none"));
    // An unknown bit of the facts' flags.
    assert!(matches!(
        record::decode_table_metadata(&sealed(&[1, 0, 1, 0, 0x10]), 1),
        Err(RecordError::Tag("column facts", 0x10))
    ));
}

#[test]
fn a_type_that_is_no_valid_column_type_is_refused() {
    let one = |t: FieldType| {
        let mut p = vec![1, 1];
        p.extend(type_bytes(&t));
        p.extend([1, 0]);
        refused(&p, 1)
    };
    assert!(one(FieldType::Raw).contains("column type 1 fails its check"));
    assert!(
        one(FieldType::Vec {
            element: Box::new(finite()),
            min_length: None,
            max_length: None,
            unique: false,
        })
        .contains("fails its check")
    );
    assert!(one(factor(&[], false)).contains("at least one level"));
    assert!(one(factor(&["a", "a"], false)).contains("fails its check"));
    assert!(
        one(FieldType::Posixct {
            zone: Some("Asia/Tokio".into())
        })
        .contains("Asia/Tokyo")
    );
}

#[test]
fn damaged_and_hostile_records_return_errors() {
    let m = sample();
    let bytes = record::encode_table_metadata(&m);
    // Every strict prefix is an error.
    for n in 0..bytes.len() {
        assert!(
            record::decode_table_metadata(&bytes[..n], m.len()).is_err(),
            "prefix of {n} bytes"
        );
    }
    // A changed payload byte fails the checksum.
    let mut flipped = bytes.clone();
    flipped[PAYLOAD + 3] ^= 0x40;
    assert_eq!(
        record::decode_table_metadata(&flipped, m.len()),
        Err(RecordError::Checksum)
    );
    // With the checksum recomputed, every single-byte change of the payload
    // reaches the decoder, which returns without a panic.
    for i in PAYLOAD..bytes.len() {
        for x in [0x01u8, 0x80, 0xff] {
            let mut p = bytes[PAYLOAD..].to_vec();
            p[i - PAYLOAD] ^= x;
            let _ = record::decode_table_metadata(&sealed(&p), m.len());
        }
    }
    // The header: a declaration record is not a table's metadata, and another
    // format is refused.
    assert_eq!(
        record::decode_table_metadata(b"R8D\0\x0d", 1),
        Err(RecordError::TableMagic)
    );
    for other in [record::FORMAT - 1, record::FORMAT + 1] {
        let mut b = bytes.clone();
        b[4] = other as u8;
        assert_eq!(
            record::decode_table_metadata(&b, m.len()),
            Err(RecordError::TableFormat(other))
        );
    }
    let mut trailing = bytes[PAYLOAD..].to_vec();
    trailing.push(0);
    assert_eq!(
        record::decode_table_metadata(&sealed(&trailing), m.len()),
        Err(RecordError::Trailing)
    );
    // An index longer than the bytes that remain is refused before
    // allocation, and so is a count of types or facts.
    let mut huge = vec![0xff, 0xff, 0xff, 0x7f, 1];
    huge.extend(type_bytes(&finite()));
    assert_eq!(
        record::decode_table_metadata(&sealed(&huge), 0x0fff_ffff),
        Err(RecordError::Truncated)
    );
    assert_eq!(
        record::decode_table_metadata(&sealed(&[1, 0xff, 0xff, 0x03]), 1),
        Err(RecordError::Truncated)
    );
}

//! The metadata of a table value and its record: every structure round-trips
//! through the codec; a committed golden record decodes to its structure and
//! the current encoder reproduces its bytes; the decoder refuses every form
//! that is not the one encoding of one structure, and damaged and hostile
//! input returns an error without a panic; a structure made from another
//! shares its rules, and keeps those whose columns remain.

use std::path::Path;

use serde_json::json;

use rtemis_r8::access::ColumnFacts;
use rtemis_r8::ir::{Bound, CharacterType, DoubleType, FieldType, IntegerType, RuleDef};
use rtemis_r8::metadata::TableMetadata;
use rtemis_r8::record::{self, RecordError};

fn opt(t: FieldType) -> FieldType {
    rtemis_r8::ir::build::with_missing(t, true)
}

fn finite() -> FieldType {
    FieldType::Double(DoubleType {
        upper: Some(Bound::exclusive(f64::INFINITY)),
        ..Default::default()
    })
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
        missing: false,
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

/// A rule of the invariant `invariant` and the condition `when`, as JSON.
fn rule(invariant: serde_json::Value, when: Option<serde_json::Value>) -> RuleDef {
    let mut r = json!({"invariant": invariant});
    if let Some(w) = when {
        r["when"] = w;
    }
    serde_json::from_value(r).unwrap()
}

/// Two rules: one of an ID and a message over columns 0 and 1, and one of a
/// condition over columns 7 and 8.
fn rules() -> Vec<RuleDef> {
    let mut first = rule(json!({"<": [{"val": ["c0"]}, {"val": ["c1"]}]}), None);
    first.id = Some(rtemis_r8::name::Name::new("ORDER").unwrap());
    first.description = Some("c0 is below c1.".into());
    let second = rule(
        json!({">=": [{"val": ["c8"]}, {"$integer": 0}]}),
        Some(json!({"==": [{"val": ["c7"]}, "a"]})),
    );
    vec![first, second]
}

/// A structure of every kind of column: R's own types, which store nothing; a
/// stricter double; factors of reordered levels and of the ordered flag; a
/// stated zone; facts of each member; and rules of the table's own.
fn sample() -> TableMetadata {
    let columns: Vec<(Option<FieldType>, ColumnFacts)> = vec![
        (None, ColumnFacts::default()),
        (Some(opt(finite())), facts(Some("mmHg"), None, None, None)),
        (
            Some(opt(factor(&["neg", "pos"], false))),
            ColumnFacts::default(),
        ),
        (
            Some(opt(factor(&["pos", "neg"], false))),
            facts(None, Some("the result"), None, Some("Result")),
        ),
        (
            Some(opt(factor(&["lo", "mid", "hi"], true))),
            ColumnFacts::default(),
        ),
        (
            Some(opt(FieldType::Posixct {
                zone: Some("Asia/Tokyo".into()),
                round_to_microsecond: false,
            })),
            ColumnFacts::default(),
        ),
        (
            Some(opt(FieldType::Posixct {
                zone: None,
                round_to_microsecond: false,
            })),
            ColumnFacts::default(),
        ),
        (
            Some(FieldType::Character(CharacterType::default())),
            facts(None, None, Some("site"), None),
        ),
        (Some(opt(finite())), ColumnFacts::default()),
        (
            Some(opt(FieldType::Integer(IntegerType::default()))),
            ColumnFacts::default(),
        ),
    ];
    let mut b = TableMetadata::builder(columns.len());
    for (ty, f) in columns {
        b.push(ty, f);
    }
    b.finish().with_rules(rules())
}

#[test]
fn the_sample_stores_what_differs_from_each_default() {
    let m = sample();
    assert_eq!(m.len(), 10);
    // R's own double, date-time of an unset zone, and integer store nothing.
    assert_eq!(m.stored_type(0), None);
    assert_eq!(m.stored_type(6), None);
    assert_eq!(m.stored_type(9), None);
    // A factor's type is always stored, and two columns of one type share it.
    assert_eq!(m.stored_type(2), Some(&opt(factor(&["neg", "pos"], false))));
    assert_eq!(m.stored_type(3), Some(&opt(factor(&["pos", "neg"], false))));
    assert_eq!(m.entry(1), m.entry(8));
    assert_eq!(m.types().len(), 6);
    assert_eq!(
        m.facts(3).and_then(|f| f.source_name.as_deref()),
        Some("Result")
    );
    assert_eq!(m.rules(), rules().as_slice());
    assert!(!m.stores_nothing());
    assert!(!TableMetadata::empty(2).with_rules(rules()).stores_nothing());
}

#[test]
fn a_structure_made_from_another_keeps_the_rules_whose_columns_remain() {
    let m = sample();
    // A structure made from another shares its rules.
    let g = m.gather(&[9, 0, 1]);
    assert!(std::ptr::eq(g.rules().as_ptr(), m.rules().as_ptr()));
    let f = m.map_facts(|_, f| f.cloned().unwrap_or_default());
    assert!(std::ptr::eq(f.rules().as_ptr(), m.rules().as_ptr()));
    // The caller keeps the rules whose columns remain: every one shares them,
    // and a structure without `c8` keeps the first rule alone.
    let all = m.clone().keep_rules(|_| true);
    assert!(std::ptr::eq(all.rules().as_ptr(), m.rules().as_ptr()));
    let some = m.clone().keep_rules(|n| n != "c8");
    assert_eq!(some.rules(), &rules()[..1]);
    // The condition's columns count: without `c7`, the second rule goes.
    let some = m.clone().keep_rules(|n| n != "c7");
    assert_eq!(some.rules(), &rules()[..1]);
    assert!(m.clone().keep_rules(|_| false).rules().is_empty());
    // A new structure has none.
    assert!(TableMetadata::builder(0).finish().rules().is_empty());
    assert!(TableMetadata::empty(1).rules().is_empty());
}

#[test]
fn a_split_names_each_rule_it_leaves_with_the_columns_it_lacks() {
    let m = sample();
    let (kept, dropped) = m.clone().split_rules(|_| true);
    assert!(std::ptr::eq(kept.rules().as_ptr(), m.rules().as_ptr()));
    assert!(dropped.is_empty());
    // Without `c7` and `c8`, the second rule goes; it reads `c8`, then `c7`.
    let (kept, dropped) = m.clone().split_rules(|n| n != "c7" && n != "c8");
    assert_eq!(kept.rules(), &rules()[..1]);
    assert_eq!(dropped, vec![(1, vec!["c8".to_string(), "c7".to_string()])]);
    let (kept, dropped) = m.split_rules(|n| n == "c7");
    assert!(kept.rules().is_empty());
    assert_eq!(dropped.len(), 2);
    assert_eq!(dropped[0], (0, vec!["c0".to_string(), "c1".to_string()]));
    // A structure without rules leaves none.
    let (_, dropped) = TableMetadata::empty(2).split_rules(|_| false);
    assert!(dropped.is_empty());
}

#[test]
fn a_rename_rewrites_the_rules_that_read_a_renamed_column() {
    let m = sample();
    // No renamed column read: the rules are shared.
    let same = m
        .clone()
        .rename_rules(&|n| (n == "c3").then(|| "x".to_string()));
    assert!(std::ptr::eq(same.rules().as_ptr(), m.rules().as_ptr()));
    // `c1` of the first rule and `c7` of the second rule's condition.
    let to = |n: &str| match n {
        "c1" => Some("upper".to_string()),
        "c7" => Some("arm".to_string()),
        _ => None,
    };
    let r = m.rename_rules(&to);
    let mut first = rule(json!({"<": [{"val": ["c0"]}, {"val": ["upper"]}]}), None);
    first.id = Some(rtemis_r8::name::Name::new("ORDER").unwrap());
    first.description = Some("c0 is below c1.".into());
    let second = rule(
        json!({">=": [{"val": ["c8"]}, {"$integer": 0}]}),
        Some(json!({"==": [{"val": ["arm"]}, "a"]})),
    );
    assert_eq!(r.rules(), &[first, second]);
    // A column named by `path`, as a name that is no R8 name is, and a path
    // into a field keep their other parts.
    let p = rule(
        json!({"and": [
            {">": [{"val": ["Petal.Width"]}, 0]},
            {"==": [{"val": ["c0", "a"]}, 1]}
        ]}),
        None,
    );
    let to = |n: &str| match n {
        "Petal.Width" => Some("petal_width".to_string()),
        "c0" => Some("first".to_string()),
        _ => None,
    };
    let r = rtemis_r8::rules::rename(&p, &to).unwrap();
    assert_eq!(
        r,
        rule(
            json!({"and": [
                {">": [{"val": ["petal_width"]}, 0]},
                {"==": [{"val": ["first", "a"]}, 1]}
            ]}),
            None
        )
    );
    assert!(rtemis_r8::rules::rename(&p, &|_| None).is_none());
}

#[test]
fn every_structure_round_trips() {
    let m = sample();
    let bytes = record::encode_table_metadata(&m);
    assert_eq!(
        record::decode_table_metadata(&bytes, m.len()),
        Ok(m.clone())
    );
    // A structure of no stored type and no fact, and one of rules alone.
    let empty = TableMetadata::empty(3);
    let bytes = record::encode_table_metadata(&empty);
    assert_eq!(record::decode_table_metadata(&bytes, 3), Ok(empty));
    let ruled = TableMetadata::empty(3).with_rules(rules());
    let bytes = record::encode_table_metadata(&ruled);
    assert_eq!(record::decode_table_metadata(&bytes, 3), Ok(ruled));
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
            b.push(Some(at_least(i as f64)), ColumnFacts::default());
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
        b.push(Some(finite()), ColumnFacts::default());
    }
    let m = b.finish();
    assert_eq!(m.types(), &[finite()]);
    let bytes = record::encode_table_metadata(&m);
    assert!(bytes.len() < n + 32, "{} bytes", bytes.len());
}

/// The golden record of the current format: `tests/fixtures/metadata.bin` holds
/// the sample as that format writes it. With `R8_UPDATE_RECORD=1`, the test
/// writes it.
#[test]
fn the_golden_record_of_the_current_format_reads_and_writes_back() {
    let path = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/fixtures/metadata.bin");
    let m = sample();
    let bytes = record::encode_table_metadata(&m);
    if std::env::var_os("R8_UPDATE_RECORD").is_some() {
        std::fs::write(&path, &bytes).unwrap();
    }
    let golden = std::fs::read(&path).unwrap();
    assert_eq!(record::decode_table_metadata(&golden, m.len()), Ok(m));
    assert_eq!(
        bytes, golden,
        "set R8_UPDATE_RECORD=1 only for a new layout of the record"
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
    p.extend([1, 2, 0, 0]);
    assert!(refused(&p, 2).contains("in the order of their bytes"));
    let mut p = vec![2, 2];
    p.extend(&first);
    p.extend(&first);
    p.extend([1, 2, 0, 0]);
    assert!(refused(&p, 2).contains("in the order of their bytes"));
    // A type of no column.
    let mut p = vec![2, 2];
    p.extend(&first);
    p.extend(&second);
    p.extend([1, 1, 0, 0]);
    assert!(refused(&p, 2).contains("the type of no column"));
    // An entry beyond the types.
    let mut p = vec![1, 1];
    p.extend(&first);
    p.extend([2, 0, 0]);
    assert!(refused(&p, 1).contains("names no column type"));
    // Another number of columns than the table's.
    let mut p = vec![3, 1];
    p.extend(&first);
    p.extend([1, 1, 1, 0, 0]);
    assert!(refused(&p, 2).contains("states 3 columns, and the table has 2"));
    // Facts out of order, beyond the columns, or of no fact.
    assert!(
        refused(&[2, 0, 2, 1, 1, 1, b'a', 0, 1, 1, b'b', 0], 2).contains("increasing positions")
    );
    assert!(refused(&[2, 0, 1, 2, 1, 1, b'a', 0], 2).contains("increasing positions"));
    assert!(refused(&[2, 0, 1, 0, 0, 0], 2).contains("are none"));
    // An unknown bit of the facts' flags.
    assert!(matches!(
        record::decode_table_metadata(&sealed(&[1, 0, 1, 0, 0x40, 0]), 1),
        Err(RecordError::Tag("column facts", 0x40))
    ));
    // Rules that their check refuses: two of one ID, a rule without an ID
    // repeated, a blank message, and a rule inherited from a type.
    let ruled = |rs: Vec<RuleDef>| {
        let bytes = record::encode_table_metadata(&TableMetadata::empty(1).with_rules(rs));
        match record::decode_table_metadata(&bytes, 1) {
            Err(RecordError::TableForm(why)) => why,
            other => panic!("expected a refusal of the form, got {other:?}"),
        }
    };
    let mut twice = rules();
    twice[1].id = twice[0].id.clone();
    assert!(
        ruled(twice)
            .contains("the rule at index 1, from 0, fails its check: each rule must have an ID")
    );
    let one = rules()[1].clone();
    assert!(ruled(vec![one.clone(), one.clone()]).contains("the rule repeats an earlier one"));
    let mut blank = one.clone();
    blank.description = Some(" ".into());
    assert!(ruled(vec![blank]).contains("description is blank"));
    let mut inherited = one;
    inherited.inherited_from = Some(Box::new(
        rtemis_r8::name::QualifiedName::parse("ns::T").unwrap(),
    ));
    assert!(ruled(vec![inherited]).contains("inherited from"));
}

#[test]
fn a_type_that_is_no_valid_column_type_is_refused() {
    let one = |t: FieldType| {
        let mut p = vec![1, 1];
        p.extend(type_bytes(&t));
        p.extend([1, 0, 0]);
        refused(&p, 1)
    };
    assert!(one(FieldType::Raw).contains("the column type at index 0, from 0, fails its check"));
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
            zone: Some("Asia/Tokio".into()),
            round_to_microsecond: false,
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
    // allocation, and so is a count of types, facts, or rules.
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
    assert_eq!(
        record::decode_table_metadata(&sealed(&[1, 0, 0, 0xff, 0xff, 0x03]), 1),
        Err(RecordError::Truncated)
    );
}

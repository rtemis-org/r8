use super::Connection::{Always, Depends, Never};
use super::*;
use crate::ir::{Bound, Double, IntegerType, IrDocument, Literal, LiteralRef};
use crate::rules::{DocumentSet, NoLookup};
use crate::validate::{RuleCache, validate_field_access};

fn q(s: &str) -> QualifiedName {
    QualifiedName::parse(s).unwrap()
}

fn named(s: &str) -> FieldType {
    FieldType::Named { name: q(s) }
}

fn subtype(s: &str) -> FieldType {
    FieldType::Subtype { of: q(s) }
}

fn implementor(s: &str) -> FieldType {
    FieldType::Dyn { r#trait: q(s) }
}

fn option(t: FieldType) -> FieldType {
    FieldType::Option { inner: Box::new(t) }
}

fn vec(t: FieldType, min_length: Option<u32>, max_length: Option<u32>) -> FieldType {
    FieldType::Vec {
        element: Box::new(t),
        min_length,
        max_length,
        unique: false,
    }
}

fn integer(min: Option<i32>, max: Option<i32>) -> FieldType {
    FieldType::Integer(IntegerType {
        min,
        max,
        ..Default::default()
    })
}

fn double(lower: Option<Bound<f64>>, upper: Option<Bound<f64>>) -> FieldType {
    FieldType::Double(DoubleType {
        lower,
        upper,
        ..Default::default()
    })
}

fn text(values: &[&str]) -> FieldType {
    let values = values.iter().map(|v| Box::from(*v)).collect::<Box<[_]>>();
    FieldType::Character(CharacterType {
        pattern: None,
        values: (!values.is_empty()).then_some(values),
    })
}

fn factor(levels: &[&str], ordered: bool, missing: bool) -> FieldType {
    FieldType::Factor {
        levels: levels.iter().map(|l| Box::from(*l)).collect(),
        ordered,
        missing,
    }
}

fn posixct(zone: Option<&str>, round_to_microsecond: bool) -> FieldType {
    FieldType::Posixct {
        zone: zone.map(Box::from),
        round_to_microsecond,
    }
}

fn matrix(t: FieldType, nrow: Option<u32>) -> FieldType {
    FieldType::Matrix {
        element: Box::new(t),
        nrow,
        ncol: None,
    }
}

/// The scalar types of the oracle: each kind, and numbers and texts whose
/// ranges are equal, nested, overlapping, adjoining, and apart.
fn scalars() -> Vec<FieldType> {
    let (at, beyond) = (Bound::inclusive, Bound::exclusive);
    vec![
        FieldType::Logical,
        integer(None, None),
        integer(Some(0), None),
        integer(None, Some(-1)),
        integer(Some(1), Some(2)),
        FieldType::Integer(IntegerType {
            values: Some([0, 2].into()),
            ..Default::default()
        }),
        FieldType::Position,
        double(None, None),
        double(Some(at(0.0)), None),
        double(Some(beyond(0.0)), None),
        double(None, Some(at(0.0))),
        double(None, Some(beyond(0.0))),
        double(Some(at(0.25)), Some(at(0.75))),
        FieldType::Double(DoubleType {
            values: Some([0.5, 2.0].into()),
            ..Default::default()
        }),
        FieldType::Double(DoubleType {
            infinite: true,
            nan: true,
            ..Default::default()
        }),
        FieldType::Double(DoubleType {
            nan: true,
            lower: Some(at(5.0)),
            ..Default::default()
        }),
        text(&[]),
        text(&["a"]),
        text(&["a", "b"]),
        text(&["c"]),
        FieldType::Character(CharacterType {
            pattern: Some("^a".into()),
            values: None,
        }),
        FieldType::Date,
        posixct(None, false),
        posixct(Some("Asia/Tokyo"), false),
        posixct(None, true),
        FieldType::PosixctOpen {
            round_to_microsecond: false,
        },
        FieldType::CivilDatetime,
    ]
}

/// The types of the oracle: the scalars, and options, sequences, factors,
/// maps, and matrices of a sample of them.
fn types() -> Vec<FieldType> {
    let mut out = scalars();
    let sample = [
        FieldType::Logical,
        integer(None, None),
        integer(Some(1), Some(2)),
        double(None, None),
        double(None, Some(Bound::exclusive(0.0))),
        text(&["a", "b"]),
        text(&["c"]),
        FieldType::Date,
    ];
    for t in sample {
        out.extend([
            option(t.clone()),
            vec(t.clone(), None, None),
            vec(t.clone(), Some(1), None),
            vec(t.clone(), Some(2), Some(3)),
            vec(t.clone(), None, Some(1)),
            vec(option(t.clone()), Some(1), None),
            option(vec(t.clone(), None, None)),
            FieldType::Vec {
                element: Box::new(t.clone()),
                min_length: None,
                max_length: None,
                unique: true,
            },
            FieldType::BtreeMap {
                value: Box::new(t.clone()),
                keys: CharacterType::default(),
            },
            matrix(t.clone(), None),
            matrix(t.clone(), Some(1)),
            matrix(t, Some(2)),
        ]);
    }
    out.extend([
        FieldType::Raw,
        FieldType::SemiStructured,
        factor(&["a", "b"], false, false),
        factor(&["a", "b"], false, true),
        factor(&["b", "a"], false, false),
        factor(&["c"], true, false),
        FieldType::FactorOpen {
            ordered: false,
            missing: false,
        },
    ]);
    out
}

/// Values of every kind, among them each bound of the types of the oracle and
/// a value on either side of it.
fn values() -> Vec<Literal> {
    let texts = ["a", "ab", "b", "c", ""];
    let mut items: Vec<Literal> = [-3, -1, 0, 1, 2, 3, 6].map(Literal::Integer).into();
    items.extend(
        [
            f64::NEG_INFINITY,
            -1.5,
            -1.0,
            0.0,
            0.25,
            0.5,
            0.75,
            1.0,
            2.0,
            6.0,
            f64::INFINITY,
            f64::NAN,
        ]
        .map(|x| Literal::Double(Double::value(x))),
    );
    items.extend(texts.map(|t| Literal::Character(t.into())));
    items.extend([
        Literal::Null,
        Literal::Logical(true),
        Literal::Logical(false),
        Literal::Date(1),
        Literal::Datetime {
            micros: 1,
            zone: None,
        },
        Literal::Datetime {
            micros: 1,
            zone: Some("Asia/Tokyo".into()),
        },
        Literal::CivilDatetime(1),
    ]);
    let mut out = items.clone();
    out.push(Literal::Raw([1].into()));
    out.push(Literal::Factor {
        levels: ["a".into()].into(),
        codes: [1].into(),
    });
    out.push(Literal::List([].into()));
    out.push(Literal::Map([].into()));
    let dense = |data: Vec<Literal>, shape: [u64; 2]| Literal::Dense {
        shape: shape.into(),
        data: data.into(),
        dimnames: None,
    };
    out.push(dense(Vec::new(), [0, 1]));
    for (i, a) in items.iter().enumerate() {
        out.push(Literal::List([a.clone()].into()));
        out.push(Literal::Map([("k".into(), a.clone())].into()));
        out.push(dense(vec![a.clone()], [1, 1]));
        for b in items.iter().skip(i.saturating_sub(1)).take(3) {
            let pair = [a.clone(), b.clone()];
            out.push(Literal::List(pair.clone().into()));
            out.push(dense(pair.into(), [2, 1]));
        }
        out.push(Literal::List(vec![a.clone(); 4].into()));
    }
    out
}

/// `x` in the storage of `want`, as a host reads an integer at a double and a
/// whole double at an integer.
fn stored(x: &Literal, want: &FieldType) -> Literal {
    let all = |xs: &[Literal], t: &FieldType| xs.iter().map(|x| stored(x, t)).collect();
    match (x, want) {
        (x, FieldType::Option { inner }) => stored(x, inner),
        (Literal::Integer(i), FieldType::Double(_)) => Literal::double(f64::from(*i)),
        (Literal::Double(d), FieldType::Integer(_) | FieldType::Position)
            if d.get().fract() == 0.0 && d.get().abs() < 1e9 =>
        {
            Literal::Integer(d.get() as i32)
        }
        (Literal::List(xs), FieldType::Vec { element, .. }) => Literal::List(all(xs, element)),
        (Literal::Map(m), FieldType::BtreeMap { value, .. }) => {
            Literal::Map((m.iter().map(|(k, x)| (k.clone(), stored(x, value)))).collect())
        }
        (
            Literal::Dense {
                shape,
                data,
                dimnames,
            },
            FieldType::Matrix { element, .. },
        ) => Literal::Dense {
            shape: shape.clone(),
            data: all(data, element),
            dimnames: dimnames.clone(),
        },
        (x, _) => x.clone(),
    }
}

/// Whether `x` is one of the values that [`Never`] leaves out: a missing value,
/// an empty container, or a container of these alone.
fn is_empty_or_missing(x: &Literal) -> bool {
    match x {
        Literal::Null => true,
        Literal::List(xs) => xs.iter().all(is_empty_or_missing),
        Literal::Map(m) => m.iter().all(|(_, x)| is_empty_or_missing(x)),
        Literal::Dense { data, .. } => data.iter().all(is_empty_or_missing),
        _ => false,
    }
}

/// The validator as the oracle: of the values that a type admits, every one
/// satisfies the types that it always connects to, and none a type that it
/// never does, but for those of [`is_empty_or_missing`].
#[test]
fn the_validator_admits_what_a_connection_states() {
    let (types, values) = (types(), values());
    let mut cache = RuleCache::new();
    let mut admits = |x: &Literal, t: &FieldType| {
        validate_field_access(LiteralRef::new(x), t, &NoLookup, &mut cache).is_empty()
    };
    let mut counts = [0; 3];
    for have in &types {
        let of: Vec<&Literal> = values.iter().filter(|x| admits(x, have)).collect();
        assert!(!of.is_empty(), "no value of {have:?}");
        for want in &types {
            let passed = (of.iter())
                .filter(|x| admits(&stored(x, want), want))
                .collect::<Vec<_>>();
            let found = connection(&NoLookup, have, want);
            counts[found as usize] += 1;
            match found {
                Always => assert_eq!(passed.len(), of.len(), "{have:?}\n{want:?}"),
                Never => assert!(
                    passed.iter().all(|x| is_empty_or_missing(x)),
                    "{have:?}\n{want:?}"
                ),
                Depends => {}
            }
        }
    }
    // Each answer is given for many pairs.
    assert!(counts.iter().all(|n| *n > 100), "{counts:?}");
}

/// A pair of ranges of numbers or of closed sets of texts is decided wherever
/// it is one within the other or the two are apart.
#[test]
fn ranges_and_closed_sets_are_decided() {
    let (at, beyond) = (Bound::inclusive, Bound::exclusive);
    let above = |b| double(Some(b), None);
    let below = |b| double(None, Some(b));
    let free = || double(None, None);
    for (have, want, expected) in [
        (integer(None, None), free(), Always),
        (integer(Some(1), Some(9)), above(at(1.0)), Always),
        (integer(Some(1), None), below(beyond(1.0)), Never),
        (integer(Some(1), None), below(at(1.0)), Depends),
        (free(), integer(None, None), Depends),
        (above(at(3.0)), integer(None, Some(2)), Never),
        (above(beyond(0.0)), above(at(0.0)), Always),
        (above(at(0.0)), above(beyond(0.0)), Depends),
        (above(at(0.0)), below(beyond(0.0)), Never),
        (above(at(0.0)), below(at(0.0)), Depends),
        (text(&["a"]), text(&["a", "b"]), Always),
        (text(&["a", "b"]), text(&["a"]), Depends),
        (text(&["a"]), text(&["b"]), Never),
        (text(&[]), text(&["b"]), Depends),
        (text(&["a"]), factor(&["b"], false, false), Never),
        (text(&["a"]), factor(&["a"], false, false), Depends),
        (
            factor(&["a"], false, true),
            factor(&["b"], false, true),
            Never,
        ),
        (
            factor(&["a"], false, false),
            factor(&["a", "b"], false, false),
            Depends,
        ),
        (text(&[]), free(), Never),
        (FieldType::Logical, integer(None, None), Never),
        (FieldType::Date, posixct(None, false), Never),
    ] {
        let found = connection(&NoLookup, &have, &want);
        assert_eq!(found, expected, "{have:?}\n{want:?}");
    }
}

/// Two types that only an empty container or a missing value satisfies never
/// connect, at any depth and in any form of a container.
#[test]
fn an_empty_and_a_missing_value_connect_no_types() {
    let (a, b) = (FieldType::Logical, FieldType::Date);
    let map = |t: &FieldType, keys: &[&str]| {
        let FieldType::Character(keys) = text(keys) else {
            unreachable!("a text")
        };
        FieldType::BtreeMap {
            value: Box::new(t.clone()),
            keys,
        }
    };
    let any = |t: &FieldType| vec(t.clone(), None, None);
    for (have, want, expected) in [
        (a.clone(), option(a.clone()), Always),
        (option(a.clone()), a.clone(), Depends),
        (option(a.clone()), b.clone(), Never),
        (option(a.clone()), option(b.clone()), Never),
        (any(&option(a.clone())), any(&option(b.clone())), Never),
        (any(&any(&a)), any(&any(&b)), Never),
        (option(any(&a)), option(any(&b)), Never),
        (map(&a, &[]), map(&b, &[]), Never),
        (map(&a, &["k"]), map(&a, &["l"]), Never),
        (map(&a, &["k"]), map(&a, &[]), Always),
        (matrix(a.clone(), None), matrix(b.clone(), None), Never),
        (any(&a), matrix(b.clone(), None), Never),
        (any(&a), map(&b, &[]), Never),
        (any(&a), matrix(a.clone(), None), Depends),
        (factor(&["a"], false, true), option(b.clone()), Never),
        (any(&integer(None, None)), any(&double(None, None)), Always),
        (a.clone(), option(b.clone()), Never),
        (
            vec(a.clone(), None, None),
            vec(b.clone(), None, None),
            Never,
        ),
        (
            vec(a.clone(), None, None),
            vec(b.clone(), Some(1), None),
            Never,
        ),
        (
            vec(a.clone(), Some(3), None),
            vec(a.clone(), None, Some(2)),
            Never,
        ),
        (a.clone(), vec(a.clone(), None, None), Depends),
        (a.clone(), vec(a.clone(), Some(2), None), Never),
        (a.clone(), vec(b, None, None), Never),
        (vec(a.clone(), None, None), a, Depends),
    ] {
        let found = connection(&NoLookup, &have, &want);
        assert_eq!(found, expected, "{have:?}\n{want:?}");
    }
}

/// Structs, tables, enums, and traits, by the declarations of a lookup: a
/// literal states no class of its own, so the pairs are stated here.
#[test]
fn objects_connect_by_their_declarations() {
    let doc = IrDocument::from_json(
        r#"{"$ir": 1, "namespace": "ns",
            "types": [
                {"kind": "struct", "name": "Base", "version": 1, "fields": []},
                {"kind": "struct", "name": "Child", "version": 1, "fields": [], "extends": "ns::Base"},
                {"kind": "struct", "name": "Other", "version": 1, "fields": []},
                {"kind": "table", "name": "Rows", "version": 1, "columns": [], "open": true},
                {"kind": "table", "name": "Cells", "version": 1, "columns": [], "open": true},
                {"kind": "enum", "name": "E", "version": 1, "variants": [{"name": "V", "kind": "unit"}]}
            ],
            "traits": [{"name": "Run", "methods": []}],
            "impls": [
                {"trait": "ns::Run", "target": {"kind": "named", "name": "ns::Base"}, "methods": []},
                {"trait": "ns::Run", "target": {"kind": "named", "name": "ns::Rows"}, "methods": []}
            ]}"#,
        &NoLookup,
    )
    .unwrap();
    let docs = DocumentSet::from(vec![doc]);
    let table = || FieldType::Table {
        columns: [].into(),
        open: true,
        rules: [].into(),
    };
    let lm = || FieldType::HostClass {
        host: "r".into(),
        package: "".into(),
        class: "lm".into(),
        system: crate::ir::ClassSystem::S3,
    };
    let run = || implementor("ns::Run");
    for (have, want, expected) in [
        (named("ns::Child"), subtype("ns::Base"), Always),
        (named("ns::Child"), run(), Always),
        (subtype("ns::Base"), run(), Always),
        (subtype("ns::Base"), named("ns::Child"), Depends),
        (subtype("ns::Base"), subtype("ns::Child"), Depends),
        (subtype("ns::Other"), subtype("ns::Base"), Never),
        // A subtype of `Other` may have an impl of its own.
        (subtype("ns::Other"), run(), Depends),
        (named("ns::Other"), run(), Never),
        (run(), named("ns::Other"), Never),
        (named("ns::Other"), named("ns::Base"), Never),
        (named("ns::E"), named("ns::Base"), Never),
        // A trait to a table type that implements it.
        (run(), named("ns::Rows"), Depends),
        (named("ns::Cells"), named("ns::Rows"), Depends),
        // The class of a data frame may have an impl, but it is no R8 table.
        (table(), run(), Depends),
        (table(), implementor("R8::Table"), Never),
        (table(), named("ns::Rows"), Depends),
        (table(), FieldType::Logical, Never),
        (named("ns::Base"), FieldType::Logical, Never),
        (text(&[]), named("ns::E"), Depends),
        (text(&[]), named("ns::Base"), Never),
        // What the lookup does not hold is not decided.
        (named("ns::Gone"), named("ns::Base"), Depends),
        (named("ns::Other"), implementor("ns::Gone"), Depends),
        (lm(), named("ns::Base"), Depends),
        (lm(), lm(), Always),
    ] {
        let found = connection(&docs, &have, &want);
        assert_eq!(found, expected, "{have:?}\n{want:?}");
    }
}

/// A file of one format is never one of another, and a file that states less
/// than the type requires is decided by its value.
#[test]
fn files_and_directories_connect() {
    use crate::ir::build;
    let owned = |xs: &[&str]| xs.iter().map(|x| x.to_string()).collect::<Vec<_>>();
    let file = |format, beside: &[&str]| build::file(format, owned(beside)).unwrap();
    let directory = |paths: &[&str]| build::directory(owned(paths)).unwrap();
    for (have, want, expected) in [
        (file(Some("bam"), &[".bai"]), file(None, &[]), Always),
        (file(Some("bam"), &[".bai"]), file(Some("bam"), &[]), Always),
        (
            file(Some("bam"), &[]),
            file(Some("bam"), &[".bai"]),
            Depends,
        ),
        (file(None, &[]), file(Some("bam"), &[]), Depends),
        (file(Some("bam"), &[]), file(Some("cram"), &[]), Never),
        (directory(&["a", "b"]), directory(&["b"]), Always),
        (directory(&[]), directory(&["b"]), Depends),
        (directory(&[]), file(None, &[]), Never),
        (text(&[]), file(None, &[]), Never),
        (text(&[]), directory(&[]), Never),
        (option(file(None, &[])), file(None, &[]), Depends),
        (
            vec(text(&[]), None, None),
            vec(file(None, &[]), None, None),
            Never,
        ),
    ] {
        let found = connection(&NoLookup, &have, &want);
        assert_eq!(found, expected, "{have:?}\n{want:?}");
    }
}

/// `connection()` answers "always" wherever `fits()` does.
#[test]
fn a_type_that_fits_always_connects() {
    let types = types();
    for have in &types {
        assert_eq!(connection(&NoLookup, have, have), Always);
        for want in &types {
            if fits(&NoLookup, have, want) {
                assert_eq!(connection(&NoLookup, have, want), Always);
            }
        }
    }
}

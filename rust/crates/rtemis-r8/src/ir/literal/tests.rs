use super::*;
use crate::access::Access;
use crate::ir::{FieldType, IrDocument};
use crate::name::{Name, QualifiedName};
use crate::tree::Tree;

/// A document that declares a struct of a field of each kind, the named
/// types that its fields name, and a trait of a tag member.
const DOC: &str = r#"{
  "$ir": 1,
  "namespace": "t",
  "types": [
    {"kind": "struct", "name": "P", "version": 1, "fields": [
      {"name": "b", "type": {"kind": "logical"}},
      {"name": "i", "type": {"kind": "integer"}},
      {"name": "pos", "type": {"kind": "position"}},
      {"name": "d", "type": {"kind": "double"}},
      {"name": "s", "type": {"kind": "character"}},
      {"name": "raw", "type": {"kind": "raw"}},
      {"name": "day", "type": {"kind": "date"}},
      {"name": "at", "type": {"kind": "posixct", "zone": "Europe/Paris"}},
      {"name": "open", "type": {"kind": "posixct_open"}},
      {"name": "civil", "type": {"kind": "civil_datetime"}},
      {"name": "f", "type": {"kind": "factor", "levels": ["a", "b"], "allow_missing": true}},
      {"name": "fo", "type": {"kind": "factor_open", "allow_missing": true}},
      {"name": "m", "type": {"kind": "matrix", "element": {"kind": "double"}, "nrow": 2, "ncol": 2}},
      {"name": "v", "type": {"kind": "vec", "element": {"kind": "double", "allow_missing": true}}},
      {"name": "bm", "type": {"kind": "btree_map", "value": {"kind": "integer"}}},
      {"name": "im", "type": {"kind": "index_map", "value": {"kind": "character"}}},
      {"name": "j", "type": {"kind": "semi_structured"}},
      {"name": "o", "type": {"kind": "integer", "allow_missing": true}},
      {"name": "w", "type": {"kind": "integer", "allow_missing": true}, "default": 4},
      {"name": "e", "type": {"kind": "named", "name": "t::Shape"}},
      {"name": "e2", "type": {"kind": "named", "name": "t::Shape"}},
      {"name": "e3", "type": {"kind": "named", "name": "t::Shape"}},
      {"name": "c", "type": {"kind": "named", "name": "t::Color"}},
      {"name": "dy", "type": {"kind": "dyn", "trait": "t::Area"}},
      {"name": "sub", "type": {"kind": "subtype", "of": "t::Base"}}
    ]},
    {"kind": "enum", "name": "Shape", "version": 1, "variants": [
      {"name": "Empty", "kind": "unit"},
      {"name": "Circle", "kind": "struct", "fields": [{"name": "r", "type": {"kind": "double"}}]},
      {"name": "Square", "kind": "newtype", "of": "t::Side"}
    ]},
    {"kind": "struct", "name": "Side", "version": 1, "fields": [
      {"name": "len", "type": {"kind": "double"}}
    ]},
    {"kind": "enum", "name": "Color", "version": 1, "variants": [
      {"name": "Red", "kind": "unit"},
      {"name": "Blue", "kind": "unit"}
    ]},
    {"kind": "struct", "name": "Base", "version": 1, "fields": [
      {"name": "id", "type": {"kind": "integer"}}
    ]},
    {"kind": "struct", "name": "Child", "version": 1, "extends": "t::Base", "fields": [
      {"name": "id", "type": {"kind": "integer"}, "inherited_from": "t::Base"},
      {"name": "name", "type": {"kind": "character"}}
    ]}
  ],
  "traits": [{"name": "Area", "methods": [], "tag": "shape"}],
  "impls": [{"trait": "t::Area", "target": {"kind": "named", "name": "t::Side"}, "tag_value": "side", "methods": []}]
}"#;

/// A value of `t::P` in its document form, a member of each field but `w`.
const VALUE: &str = r#"{
  "b": true, "i": -7, "pos": 3, "d": -0.0, "s": "x", "raw": "AQID",
  "day": "2024-02-29", "at": "2024-01-01T12:00:00.000000Z",
  "open": {"zone": null, "instant": "2024-01-01T12:00:00.000001Z"}, "civil": "2024-01-01T12:00:00.000000",
  "f": ["b", null, "a"], "fo": {"levels": ["x", "y", "z"], "codes": [2, null]},
  "m": {"shape": [2, 2], "data": [1.5, 2, 3, 4], "dimnames": [["r1", "r2"], null]},
  "v": [1, null, 2.5], "bm": {"z": 1, "a": 2},
  "im": [{"name": "z", "value": "1"}, {"name": "a", "value": "2"}],
  "j": {"b": [1, 2.5, "s", null, true], "a": {}},
  "o": null,
  "e": {"type": "Circle", "r": 2},
  "e2": {"type": "Square", "len": 3},
  "e3": {"type": "Empty"},
  "c": "Blue",
  "dy": {"shape": "side", "len": 3},
  "sub": {"$type": "t::Child", "id": 1, "name": "n"}
}"#;

fn doc() -> IrDocument {
    IrDocument::from_json(DOC, &crate::rules::NoLookup).unwrap()
}

fn q(name: &str) -> QualifiedName {
    QualifiedName::new(Name::new("t").unwrap(), Name::new(name).unwrap())
}

fn p() -> FieldType {
    FieldType::Named { name: q("P") }
}

fn tree(text: &str) -> Tree {
    serde_json::from_str(text).unwrap()
}

fn s(x: &str) -> Literal {
    Literal::Character(x.into())
}

fn members(m: &[(&str, Literal)]) -> Members {
    m.iter().map(|(k, x)| (Box::from(*k), x.clone())).collect()
}

fn hash(l: &Literal) -> u64 {
    use std::hash::{Hash, Hasher};
    let mut h = std::collections::hash_map::DefaultHasher::new();
    l.hash(&mut h);
    h.finish()
}

/// The literal of `VALUE`, arm by arm.
fn expected() -> Literal {
    Literal::Record(members(&[
        ("b", Literal::Logical(true)),
        ("i", Literal::Integer(-7)),
        ("pos", Literal::Integer(3)),
        ("d", Literal::double(-0.0)),
        ("s", s("x")),
        ("raw", Literal::Raw(Box::from(&[1u8, 2, 3][..]))),
        ("day", Literal::Date(19_782)),
        (
            "at",
            Literal::Datetime {
                micros: 1_704_110_400_000_000,
                zone: None,
            },
        ),
        (
            "open",
            Literal::Datetime {
                micros: 1_704_110_400_000_001,
                zone: None,
            },
        ),
        ("civil", Literal::CivilDatetime(1_704_110_400_000_000)),
        (
            "f",
            Literal::List(Box::new([s("b"), Literal::Missing, s("a")])),
        ),
        (
            "fo",
            Literal::Factor {
                levels: Box::new(["x".into(), "y".into(), "z".into()]),
                codes: Box::new([2, crate::access::MISSING_CODE]),
            },
        ),
        (
            "m",
            Literal::Dense {
                shape: Box::new([2, 2]),
                data: [1.5, 2.0, 3.0, 4.0].map(Literal::double).into(),
                dimnames: Some(Box::new([
                    Literal::List(Box::new([s("r1"), s("r2")])),
                    Literal::Null,
                ])),
            },
        ),
        (
            "v",
            Literal::List(Box::new([
                Literal::double(1.0),
                Literal::Missing,
                Literal::double(2.5),
            ])),
        ),
        (
            "bm",
            Literal::Map(members(&[
                ("a", Literal::Integer(2)),
                ("z", Literal::Integer(1)),
            ])),
        ),
        ("im", Literal::Map(members(&[("z", s("1")), ("a", s("2"))]))),
        (
            "j",
            Literal::Map(members(&[
                ("a", Literal::Map(Box::new([]))),
                (
                    "b",
                    Literal::List(Box::new([
                        Literal::double(1.0),
                        Literal::double(2.5),
                        s("s"),
                        Literal::Null,
                        Literal::Logical(true),
                    ])),
                ),
            ])),
        ),
        ("o", Literal::Missing),
        (
            "e",
            Literal::Variant {
                name: "Circle".into(),
                value: VariantValue::Struct(members(&[("r", Literal::double(2.0))])),
            },
        ),
        (
            "e2",
            Literal::Variant {
                name: "Square".into(),
                value: VariantValue::Newtype(members(&[("len", Literal::double(3.0))])),
            },
        ),
        (
            "e3",
            Literal::Variant {
                name: "Empty".into(),
                value: VariantValue::Unit,
            },
        ),
        (
            "c",
            Literal::Variant {
                name: "Blue".into(),
                value: VariantValue::Unit,
            },
        ),
        (
            "dy",
            Literal::Concrete {
                ty: q("Side"),
                value: Box::new(Literal::Record(members(&[("len", Literal::double(3.0))]))),
            },
        ),
        (
            "sub",
            Literal::Concrete {
                ty: q("Child"),
                value: Box::new(Literal::Record(members(&[
                    ("id", Literal::Integer(1)),
                    ("name", s("n")),
                ]))),
            },
        ),
    ]))
}

#[test]
fn a_document_builds_its_literal_by_type() {
    let doc = doc();
    let built = Literal::from_tree(&tree(VALUE), &p(), &doc).unwrap();
    let want = expected();
    // Arm by arm, so that a failure names its member.
    let Literal::Record(m) = &want else {
        unreachable!()
    };
    for (k, x) in m.iter() {
        assert_eq!(built.member(k), Some(x), "member `{k}`");
    }
    assert_eq!(built, want);
    // A member omitted stays omitted, and takes its default where it is
    // read: `w` is absent from the record.
    assert_eq!(built.member("w"), None);
    // The numbers of a field are decided by its type: `1` is a double in a
    // double field and an integer in an integer field.
    let one = tree("1");
    let double = FieldType::Double(Default::default());
    let integer = FieldType::Integer(Default::default());
    assert_eq!(
        Literal::from_tree(&one, &double, &doc).unwrap(),
        Literal::double(1.0)
    );
    assert_eq!(
        Literal::from_tree(&one, &integer, &doc).unwrap(),
        Literal::Integer(1)
    );
    // R's `NA_real_` read for a double is its missing value.
    let na = Tree::Num(crate::ir::Number::F64(f64::from_bits(
        crate::abi::NA_DOUBLE_BITS,
    )));
    assert_eq!(
        Literal::from_tree(&na, &double, &doc).unwrap(),
        Literal::Missing
    );
    // A non-finite double reads from its string.
    for (text, x) in [
        ("\"NaN\"", f64::NAN),
        ("\"Infinity\"", f64::INFINITY),
        ("\"-Infinity\"", f64::NEG_INFINITY),
    ] {
        assert_eq!(
            Literal::from_tree(&tree(text), &double, &doc).unwrap(),
            Literal::double(x)
        );
    }
}

#[test]
fn a_literal_reads_as_a_valid_value_through_its_access() {
    let doc = doc();
    let lit = expected();
    let errors = crate::validate::validate_field_access(
        LiteralRef::new(&lit),
        &p(),
        &doc,
        &mut crate::validate::RuleCache::new(),
    );
    assert!(errors.is_empty(), "{errors:?}");
    // The literal is a host of the builder, which reads it back unchanged.
    assert_eq!(Literal::of(LiteralRef::new(&lit), &p(), &doc).unwrap(), lit);
    // A constraint of the type holds for the literal as for any host's
    // value: an integer below the type's minimum, and a level that the
    // factor does not declare.
    let bounded: FieldType = serde_json::from_str(r#"{"kind": "integer", "min": 0}"#).unwrap();
    let errors = crate::validate::validate_field_access(
        LiteralRef::new(&Literal::Integer(-1)),
        &bounded,
        &doc,
        &mut crate::validate::RuleCache::new(),
    );
    assert_eq!(errors.len(), 1, "{errors:?}");
    let factor: FieldType = serde_json::from_str(r#"{"kind": "factor", "levels": ["a"]}"#).unwrap();
    let errors = crate::validate::validate_field_access(
        LiteralRef::new(&Literal::List(Box::new([s("c")]))),
        &factor,
        &doc,
        &mut crate::validate::RuleCache::new(),
    );
    assert_eq!(errors.len(), 1, "{errors:?}");
    // A literal of another kind than its type's is refused at its member.
    let wrong = Literal::Record(members(&[("len", Literal::Integer(3))]));
    let side = FieldType::Named { name: q("Side") };
    let errors = crate::validate::validate_field_access(
        LiteralRef::new(&wrong),
        &side,
        &doc,
        &mut crate::validate::RuleCache::new(),
    );
    assert_eq!(errors.len(), 1, "{errors:?}");
    assert_eq!(errors[0].path, "/len");
}

#[test]
fn a_literal_reads_through_the_trait() {
    let lit = expected();
    let r = LiteralRef::new(&lit);
    assert!(r.member("w").is_omitted());
    assert!(r.member("o").is_absent() && !r.member("o").is_omitted());
    assert_eq!(r.member("i").integer(), Ok(-7));
    assert_eq!(r.member("pos").position(), Ok(3));
    assert_eq!(r.member_at(2, "pos").position(), Ok(3));
    assert!(r.member("i").double().is_err(), "an integer is no double");
    assert_eq!(r.member("raw").bytes().unwrap().as_ref(), &[1, 2, 3]);
    let v = r.member("v");
    assert_eq!(v.vec(&FieldType::SemiStructured), Ok(3));
    assert!(v.item(1).is_absent());
    assert!(v.item(3).is_omitted());
    // An open factor states its levels; a factor of declared levels holds
    // the level of each cell.
    let fo = r.member("fo").factor(None, false).unwrap();
    assert!(fo.stated);
    assert_eq!(fo.levels.len(), 3);
    let f = r.member("f").factor(Some(&["a".into(), "b".into()]), false);
    let f = f.unwrap();
    assert_eq!(f.level(f.codes.slice().unwrap()[0]), Some("b"));
    // A matrix reads its shape, data, and names.
    let m = r.member("m").dense(&FieldType::SemiStructured).unwrap();
    assert_eq!((m.shape, m.len), (vec![2, 2], 4));
    assert_eq!(m.data.item(3).double(), Ok(4.0));
    assert!(m.dimnames.as_ref().unwrap()[1].is_none());
    // A value of `dyn()` names its type, and no member names it.
    let doc = doc();
    let dy = r.member("dy");
    assert_eq!(dy.implementor(&q("Area"), &doc), Ok((q("Side"), None)));
    assert_eq!(dy.member("len").double(), Ok(3.0));
    assert!(dy.record(&q("Side")).is_ok());
    // A zone that a date-time of `type_posixct_open()` states.
    let zoned = Literal::Datetime {
        micros: 0,
        zone: Some("Asia/Tokyo".into()),
    };
    assert_eq!(
        LiteralRef::new(&zoned)
            .datetime_zone()
            .and_then(|z| z.name().map(str::to_string)),
        Some("Asia/Tokyo".to_string())
    );
    // A value of `type_semi_structured()` reads its nodes, an integer as an integer,
    // and refuses a kind with a declared type.
    use crate::access::SemiNode;
    let j = Literal::List(Box::new([Literal::Integer(1), Literal::double(2.0)]));
    let jr = LiteralRef::new(&j);
    assert!(matches!(jr.semi_structured(), Ok(SemiNode::List(2))));
    assert!(matches!(
        jr.item(0).semi_structured(),
        Ok(SemiNode::Integer(1))
    ));
    assert!(matches!(jr.item(1).semi_structured(), Ok(SemiNode::Double(x)) if x == 2.0));
    let dated = Literal::Map(members(&[("d", Literal::Date(0))]));
    let Ok(SemiNode::Map(m)) = LiteralRef::new(&dated).semi_structured() else {
        panic!("a map")
    };
    assert!(matches!(m[0].1.semi_structured(), Err(f) if f.code == "not_semi_structured"));
    // Identity reads the literals.
    assert!(r.identical(LiteralRef::new(&expected())));
    assert!(!r.member("i").identical(r.member("pos")));
}

#[test]
fn a_literal_writes_its_document_form_and_reads_it_back() {
    let doc = doc();
    let lit = expected();
    let t = lit.to_tree(&p(), &doc).unwrap();
    let text = serde_json::to_string(&t).unwrap();
    // Each kind in the form of its type.
    for part in [
        r#""i":-7"#,
        r#""d":-0.0"#,
        r#""raw":"AQID""#,
        r#""day":"2024-02-29""#,
        r#""at":"2024-01-01T12:00:00.000000Z""#,
        r#""civil":"2024-01-01T12:00:00.000000""#,
        r#""f":["b",null,"a"]"#,
        r#""fo":{"levels":["x","y","z"],"codes":[2,null]}"#,
        r#""m":{"shape":[2,2],"data":[1.5,2.0,3.0,4.0],"dimnames":[["r1","r2"],null]}"#,
        r#""v":[1.0,null,2.5]"#,
        r#""bm":{"a":2,"z":1}"#,
        r#""im":[{"name":"z","value":"1"},{"name":"a","value":"2"}]"#,
        r#""j":{"a":{},"b":[1,2.5,"s",null,true]}"#,
        r#""o":null"#,
        r#""e":{"r":2.0,"type":"Circle"}"#,
        r#""e2":{"len":3.0,"type":"Square"}"#,
        r#""e3":{"type":"Empty"}"#,
        r#""c":"Blue""#,
        r#""dy":{"len":3.0,"shape":"side"}"#,
        r#""sub":{"id":1,"name":"n","$type":"t::Child"}"#,
    ] {
        assert!(text.contains(part), "{part} in {text}");
    }
    assert!(!text.contains("\"w\""), "an omitted member stays omitted");
    // The text reads back to the literal.
    assert_eq!(Literal::from_tree(&tree(&text), &p(), &doc).unwrap(), lit);
    // A NaN and an infinity are their strings.
    let double = FieldType::Double(Default::default());
    for (x, want) in [
        (f64::NAN, "\"NaN\""),
        (f64::NEG_INFINITY, "\"-Infinity\""),
        (1e300, "1e+300"),
    ] {
        let t = Literal::double(x).to_tree(&double, &doc).unwrap();
        assert_eq!(serde_json::to_string(&t).unwrap(), want);
        assert_eq!(
            Literal::from_tree(&t, &double, &doc).unwrap(),
            Literal::double(x)
        );
    }
    // A date-time of `type_posixct_open()` states its zone beside its instant.
    let open: FieldType = serde_json::from_str(r#"{"kind": "posixct_open"}"#).unwrap();
    let zoned = Literal::Datetime {
        micros: 5,
        zone: Some("Asia/Tokyo".into()),
    };
    let t = zoned.to_tree(&open, &doc).unwrap();
    assert_eq!(
        serde_json::to_string(&t).unwrap(),
        r#"{"zone":"Asia/Tokyo","instant":"1970-01-01T00:00:00.000005Z"}"#
    );
    assert_eq!(Literal::from_tree(&t, &open, &doc).unwrap(), zoned);
    // Several state it once, and each keeps it.
    let several = FieldType::Vec {
        element: Box::new(open),
        min_length: None,
        max_length: None,
        unique: false,
    };
    let zoned = Literal::List(Box::new([zoned]));
    let t = zoned.to_tree(&several, &doc).unwrap();
    assert_eq!(
        serde_json::to_string(&t).unwrap(),
        r#"{"zone":"Asia/Tokyo","instants":["1970-01-01T00:00:00.000005Z"]}"#
    );
    assert_eq!(Literal::from_tree(&t, &several, &doc).unwrap(), zoned);
    let zone = LiteralRef::new(&zoned).datetime_zone();
    assert_eq!(zone.as_ref().and_then(|z| z.name()), Some("Asia/Tokyo"));
    // A literal of another kind than its type's has no document form.
    let e = Literal::Integer(1).to_tree(&double, &doc).unwrap_err();
    assert_eq!(
        e.reason,
        Reason::Kind {
            expected: "a double",
            found: "an integer"
        }
    );
    let bad = Literal::Record(members(&[("i", Literal::double(1.0))]));
    let e = bad.to_tree(&p(), &doc).unwrap_err();
    assert_eq!(e.path, vec![Step::Member("i".into())]);
}

#[test]
fn the_builder_refuses_what_a_literal_would_drop_or_change() {
    let doc = doc();
    let integer = FieldType::Integer(Default::default());
    let refused =
        |text: &str, ft: &FieldType| Literal::from_tree(&tree(text), ft, &doc).unwrap_err();
    assert_eq!(
        refused("2147483648", &integer).reason,
        Reason::IntegerRange(2_147_483_648)
    );
    assert_eq!(
        refused("-2147483648", &integer).reason,
        Reason::IntegerRange(-2_147_483_648)
    );
    assert!(matches!(
        refused("1.5", &integer).reason,
        Reason::Form(f) if f.code == "not_integer"
    ));
    let side = FieldType::Named { name: q("Side") };
    assert_eq!(
        refused(r#"{"len": 1, "wide": 2}"#, &side).reason,
        Reason::UnknownMember("wide".into())
    );
    let index: FieldType =
        serde_json::from_str(r#"{"kind": "index_map", "value": {"kind": "integer"}}"#).unwrap();
    assert_eq!(
        refused(
            r#"[{"name": "a", "value": 1}, {"name": "a", "value": 2}]"#,
            &index
        )
        .reason,
        Reason::RepeatedKey("a".into())
    );
    let shape = FieldType::Named { name: q("Shape") };
    assert_eq!(
        refused(r#"{"type": "Hexagon"}"#, &shape).reason,
        Reason::UnknownVariant("Hexagon".into())
    );
    let e = refused(r#"{"type": "Circle", "r": "wide"}"#, &shape);
    assert_eq!(e.path, vec![Step::Member("r".into())]);
    let ints: FieldType =
        serde_json::from_str(r#"{"kind": "vec", "element": {"kind": "integer"}}"#).unwrap();
    assert_eq!(refused("[1, 2, 3.5]", &ints).path, vec![Step::Item(2)]);
    // A host's stated zone other than its type's is refused; the literal is
    // a host of the builder.
    let paris: FieldType =
        serde_json::from_str(r#"{"kind": "posixct", "zone": "Europe/Paris"}"#).unwrap();
    let tokyo = Literal::Datetime {
        micros: 0,
        zone: Some("Asia/Tokyo".into()),
    };
    assert_eq!(
        Literal::of(LiteralRef::new(&tokyo), &paris, &doc)
            .unwrap_err()
            .reason,
        Reason::Zone {
            declared: Some("Europe/Paris".into()),
            stated: Some("Asia/Tokyo".into()),
        }
    );
    // A type that holds no literal.
    let sparse: FieldType =
        serde_json::from_str(r#"{"kind": "sparse_matrix", "element": {"kind": "double"}}"#)
            .unwrap();
    assert_eq!(
        refused(
            r#"{"shape": [1, 1], "indptr": [0, 0], "indices": [], "data": []}"#,
            &sparse
        )
        .reason,
        Reason::NoLiteral("type_sparse_matrix()")
    );
    // Its message names the option of the type and the value given at use.
    assert_eq!(
        Reason::NoLiteral("type_table()").to_string(),
        "a declaration holds no value of `type_table()`: declare \
         `optional(type_table(...))` with the missing value as its default, or give the \
         value where the struct is built or the function is called"
    );
    // A value nested deeper than a value may.
    let mut deep = FieldType::SemiStructured;
    for _ in 0..=crate::validate::MAX_NESTING {
        deep = FieldType::Vec {
            element: Box::new(deep),
            min_length: None,
            max_length: None,
            unique: false,
        };
    }
    let text = format!(
        "{}{}",
        "[".repeat(crate::validate::MAX_NESTING as usize + 1),
        "]".repeat(crate::validate::MAX_NESTING as usize + 1)
    );
    assert_eq!(refused(&text, &deep).reason, Reason::TooDeep);
}

#[test]
fn a_literal_reads_back_from_its_record() {
    use crate::record::{literal_bytes, literal_of_bytes};
    let lit = expected();
    assert_eq!(literal_of_bytes(&literal_bytes(&lit)), Ok(lit));
}

#[test]
fn equality_and_the_hash_compare_doubles_by_their_bits() {
    let (neg, pos) = (Literal::double(-0.0), Literal::double(0.0));
    assert_ne!(neg, pos, "values differ by bits");
    assert_ne!(hash(&neg), hash(&pos));
    let (a, b) = (
        Literal::double(f64::NAN),
        Literal::double(f64::from_bits(crate::abi::NA_DOUBLE_BITS)),
    );
    assert_eq!(a, b, "two NaNs are one");
    assert_eq!(hash(&a), hash(&b));
    // A double and an integer of one number are two literals.
    assert_ne!(Literal::double(1.0), Literal::Integer(1));
    assert_eq!(expected(), expected());
    assert_eq!(hash(&expected()), hash(&expected()));
}

#[test]
fn the_readers_of_the_core_read_a_literal_as_its_document() {
    use crate::access::JsonOf;
    use crate::tree::TreeRef;
    let doc = doc();
    let t = tree(VALUE);
    let lit = Literal::from_tree(&t, &p(), &doc).unwrap();
    let json = JsonOf::of(TreeRef::new(&t));
    let r = LiteralRef::new(&lit);
    assert_eq!(
        crate::canonical::canonical_access(r, &q("P"), &doc),
        crate::canonical::canonical_access(json, &q("P"), &doc),
    );
    let options = crate::hash::HashOptions::default();
    assert_eq!(
        crate::hash::content_hash(r, &q("P"), &doc, &options),
        crate::hash::content_hash(json, &q("P"), &doc, &options),
    );
    // The `.r8d` writer keeps a host's order of the keys of a
    // `btree_map()`, so the document compared holds them in code-point
    // order, as the literal does.
    let sorted = tree(&VALUE.replace(r#""bm": {"z": 1, "a": 2}"#, r#""bm": {"a": 2, "z": 1}"#));
    assert_ne!(sorted, t);
    let from_json = crate::r8d::write(Vec::new(), JsonOf::of(TreeRef::new(&sorted)), &q("P"), &doc)
        .map_err(|e| format!("{e:?}"));
    let from_literal =
        crate::r8d::write(Vec::new(), r, &q("P"), &doc).map_err(|e| format!("{e:?}"));
    assert!(from_json.is_ok(), "{from_json:?}");
    assert_eq!(from_literal, from_json);
    // The equality of values takes `-0.0` as `0.0`, where two literals
    // differ by the bits of their doubles.
    let Literal::Record(m) = &lit else {
        unreachable!()
    };
    let zero: Members = m
        .iter()
        .map(|(k, x)| match &**k {
            "d" => (k.clone(), Literal::double(0.0)),
            _ => (k.clone(), x.clone()),
        })
        .collect();
    let zero = Literal::Record(zero);
    assert_ne!(lit, zero);
    assert!(crate::equal::equal_access(
        &q("P"),
        r,
        LiteralRef::new(&zero),
        &doc
    ));
    let other = Literal::Record(
        m.iter()
            .map(|(k, x)| match &**k {
                "i" => (k.clone(), Literal::Integer(8)),
                _ => (k.clone(), x.clone()),
            })
            .collect(),
    );
    assert!(!crate::equal::equal_access(
        &q("P"),
        r,
        LiteralRef::new(&other),
        &doc
    ));
}

#[test]
fn a_literal_fills_its_defaults_at_every_depth_in_declared_order() {
    const FILL: &str = r#"{
      "$ir": 1,
      "namespace": "t",
      "types": [
        {"kind": "struct", "name": "In", "version": 1, "fields": [
          {"name": "a", "type": {"kind": "double"}, "default": 1.0},
          {"name": "c", "type": {"kind": "character"}},
          {"name": "z", "type": {"kind": "integer"}, "default": 3}
        ]},
        {"kind": "struct", "name": "Mid", "version": 1, "fields": [
          {"name": "x", "type": {"kind": "named", "name": "t::In"}, "default": {"c": "k"}},
          {"name": "y", "type": {"kind": "vec", "element": {"kind": "named", "name": "t::In"}}}
        ]},
        {"kind": "enum", "name": "E", "version": 1, "variants": [
          {"name": "V", "kind": "struct", "fields": [
            {"name": "w", "type": {"kind": "double"}, "default": 0.5}
          ]},
          {"name": "N", "kind": "newtype", "of": "t::In"}
        ]}
      ]
    }"#;
    let doc = IrDocument::from_json(FILL, &crate::rules::NoLookup).unwrap();
    let inner = |c: &str, z: i32| {
        Literal::Record(members(&[
            ("a", Literal::double(1.0)),
            ("c", s(c)),
            ("z", Literal::Integer(z)),
        ]))
    };
    // A member omitted takes its default, filled in turn; a member present
    // is filled; each record keeps the declared order.
    let mid = FieldType::Named { name: q("Mid") };
    let mut l = Literal::from_tree(&tree(r#"{"y": [{"z": 4, "c": "p"}]}"#), &mid, &doc).unwrap();
    l.fill_defaults(&mid, &doc);
    let filled = Literal::Record(members(&[
        ("x", inner("k", 3)),
        ("y", Literal::List(Box::new([inner("p", 4)]))),
    ]));
    assert_eq!(l, filled);
    let e = FieldType::Named { name: q("E") };
    let mut v = Literal::from_tree(&tree(r#"{"type": "V"}"#), &e, &doc).unwrap();
    v.fill_defaults(&e, &doc);
    let w = members(&[("w", Literal::double(0.5))]);
    assert_eq!(
        v,
        Literal::Variant {
            name: "V".into(),
            value: VariantValue::Struct(w)
        }
    );
    let mut n = Literal::from_tree(&tree(r#"{"type": "N", "c": "q"}"#), &e, &doc).unwrap();
    n.fill_defaults(&e, &doc);
    let Literal::Record(m) = inner("q", 3) else {
        unreachable!()
    };
    assert_eq!(
        n,
        Literal::Variant {
            name: "N".into(),
            value: VariantValue::Newtype(m)
        }
    );
}

/// The message of a vector given for a value of `type_semi_structured()`, as an
/// extension's value: in R's syntax with its list of items, and in the
/// host-neutral syntax with the action in words.
#[test]
fn a_vector_for_a_free_form_value_suggests_its_list_of_items() {
    let form = |vector: bool| {
        LiteralError::from(Form::problem(
            "not_semi_structured",
            crate::problem::Problem::semi_structured("a semi-structured value", vector),
            Some(crate::rules::Shown::Kind(
                "a numeric vector of length 2".into(),
            )),
        ))
    };
    let problem = "The value must be a semi-structured value; found a numeric vector of length 2.";
    assert_eq!(
        form(true).message_in(&crate::problem::RSyntax),
        "The value must be a semi-structured value; found a numeric vector of length 2; give the value as a list of its items, with `as.list()`."
    );
    assert_eq!(form(false).message_in(&crate::problem::RSyntax), problem);
    assert_eq!(
        form(true).message_in(&crate::problem::Neutral),
        "The value must be a semi-structured value; found a numeric vector of length 2; give the value as a list of its items."
    );
    assert_eq!(form(true).to_string(), problem);
}

/// The zones of a literal's date-time and of its type are string literals of
/// the syntax that prints the message; `Display` writes the host-neutral one.
#[test]
fn a_literals_zones_are_literals_of_each_syntax() {
    let e = LiteralError::new(Reason::Zone {
        declared: Some("UTC".into()),
        stated: Some("a\u{1}".into()),
    });
    assert_eq!(
        e.message_in(&crate::problem::RSyntax),
        "the date-time states the zone \"a\\001\", and its type the zone \"UTC\""
    );
    let neutral = "the date-time states the zone \"a\\u0001\", and its type the zone \"UTC\"";
    assert_eq!(e.message_in(&crate::problem::Neutral), neutral);
    assert_eq!(e.to_string(), neutral);
    let unset = LiteralError::new(Reason::Zone {
        declared: None,
        stated: Some("UTC".into()),
    });
    assert_eq!(
        unset.message_in(&crate::problem::RSyntax),
        "the date-time states the zone \"UTC\", and its type an unset zone"
    );
}

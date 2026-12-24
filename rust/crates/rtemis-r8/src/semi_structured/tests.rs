use serde_json::json;

use super::*;
use crate::access::Json;
use crate::ir::{FieldType, LiteralRef};
use crate::name::QualifiedName;
use crate::problem::NameOrder;
use crate::rules::{DocumentSet, NoLookup};
use crate::validate::{Checked, Converted, Options, RuleCache, check_field_access};

fn double(x: f64) -> Literal {
    Literal::Double(Double::constant(x).unwrap())
}

fn map(members: &[(&str, Literal)]) -> Literal {
    Literal::Map(
        members
            .iter()
            .map(|(k, v)| (Box::<str>::from(*k), v.clone()))
            .collect(),
    )
}

/// The code and the pointer of a refusal of a host form.
fn refused<T: std::fmt::Debug>(r: Read<T>) -> (&'static str, String) {
    let f = r.unwrap_err();
    (f.code, f.suffix)
}

/// The check of `l` as a value of `type_semi_structured()`.
fn checked(l: &Literal) -> Checked {
    check_field_access(
        LiteralRef::new(l),
        &FieldType::SemiStructured,
        &NoLookup,
        &mut RuleCache::new(),
        Options::default(),
    )
}

/// The codes and the paths of the problems that the check of `l` finds.
fn errors(l: &Literal) -> Vec<(&'static str, String)> {
    checked(l)
        .errors
        .into_iter()
        .map(|e| (e.code, e.path))
        .collect()
}

/// A document reads a number as a double and `{"$integer": n}` as an
/// integer, and refuses a tag whose member is no integer of R8's domain at
/// the member.
/// spec: R8/class-system#free-form-values
#[test]
fn a_document_reads_a_number_as_a_double_and_its_tag_as_an_integer() {
    let read = |v: serde_json::Value| -> Read<String> {
        Json::new(&v).semi_structured().map(|n| match n {
            SemiNode::Null => "null".into(),
            SemiNode::Logical(b) => format!("logical {b}"),
            SemiNode::Integer(x) => format!("integer {x}"),
            SemiNode::Double(x) => format!("double {x:?}"),
            SemiNode::Character(s) => format!("character {s}"),
            SemiNode::List(n) => format!("list {n}"),
            SemiNode::Map(m) => format!(
                "map {}",
                m.iter().map(|(k, _)| &**k).collect::<Vec<_>>().join(",")
            ),
        })
    };
    assert_eq!(read(json!(null)).unwrap(), "null");
    assert_eq!(read(json!(true)).unwrap(), "logical true");
    assert_eq!(read(json!(12)).unwrap(), "double 12.0");
    assert_eq!(read(json!(-0.0)).unwrap(), "double -0.0");
    assert_eq!(read(json!("a")).unwrap(), "character a");
    assert_eq!(read(json!([1, {"$integer": 2}])).unwrap(), "list 2");
    assert_eq!(read(json!({"$integer": 12})).unwrap(), "integer 12");
    assert_eq!(
        read(json!({"$integer": -2147483647})).unwrap(),
        "integer -2147483647"
    );
    // A second member makes a map.
    assert_eq!(
        read(json!({"$integer": 1, "a": 2})).unwrap(),
        "map $integer,a"
    );
    for (tag, code) in [
        (json!(1.5), "not_integer"),
        (json!(3_000_000_000_i64), "out_of_range"),
        (json!(-2147483648_i64), "out_of_range"),
        (json!("1"), "type_mismatch"),
        (json!(null), "type_mismatch"),
    ] {
        assert_eq!(
            refused(read(json!({ "$integer": tag }))),
            (code, "/$integer".to_string()),
            "{tag}"
        );
    }
}

/// The literal of a value keeps an integer an integer, holds `-0` as `0`,
/// and puts the names of each map into code-point order.
/// spec: R8/class-system#free-form-values
#[test]
fn a_literal_keeps_each_kind_and_sorts_the_names_of_a_map() {
    let v = json!({"é": null, "b": {"$integer": 2}, "a": [-0.0, 1.5, true, "x"]});
    let l = literal(Json::new(&v), 64).unwrap();
    let expected = map(&[
        (
            "a",
            Literal::List(Box::new([
                double(0.0),
                double(1.5),
                Literal::Logical(true),
                Literal::Character("x".into()),
            ])),
        ),
        ("b", Literal::Integer(2)),
        ("é", Literal::Null),
    ]);
    assert_eq!(l, expected);
    let Literal::Map(m) = &l else { unreachable!() };
    let Literal::List(xs) = &m[0].1 else {
        unreachable!()
    };
    let Literal::Double(zero) = &xs[0] else {
        unreachable!()
    };
    assert_eq!(zero.get().to_bits(), 0, "-0 is held as 0");
    // The literal of a literal is itself.
    assert_eq!(literal(LiteralRef::new(&l), 64).unwrap(), l);
}

/// The literal of a value refuses an empty name, a repeated name, a map
/// whose only name is `$integer`, a double that is not finite, a literal of a
/// declared type, and a value that nests too deep, each at its place.
/// spec: R8/class-system#free-form-values
#[test]
fn a_literal_refuses_what_is_no_value_of_the_seven_kinds() {
    let of = |l: &Literal| literal(LiteralRef::new(l), 64).unwrap_err();
    let empty = literal(Json::new(&json!({"a": {"": 1}})), 64).unwrap_err();
    assert_eq!(empty.pointer(), "/a");
    assert!(
        matches!(&empty.reason, Reason::Form(f) if f.code == "invalid_key"),
        "{empty:?}"
    );
    let repeated = of(&map(&[("k", Literal::Null), ("k", Literal::Null)]));
    assert_eq!(repeated.reason, Reason::RepeatedKey("k".into()));
    let reserved = of(&map(&[("x", map(&[("$integer", Literal::Integer(1))]))]));
    assert_eq!(reserved.pointer(), "/x");
    let Reason::Form(f) = &reserved.reason else {
        panic!("{reserved:?}")
    };
    assert_eq!(f.code, "map_name_reserved");
    assert_eq!(
        f.message(),
        "The value must be a map whose names are not `$integer` alone, which R8's JSON form \
         reads as an integer; found a map whose only name is `$integer`; give the member a \
         name other than `$integer`."
    );
    let nan = of(&Literal::List(Box::new([Literal::Double(
        crate::ir::Double::value(f64::NAN),
    )])));
    assert_eq!(nan.pointer(), "/0");
    assert!(
        matches!(&nan.reason, Reason::Form(f) if f.code == "not_semi_structured"),
        "{nan:?}"
    );
    let day = of(&Literal::Date(3));
    assert!(
        matches!(&day.reason, Reason::Form(f) if f.code == "not_semi_structured"
            && f.message() == "a date is not a value of type_semi_structured()"),
        "{day:?}"
    );
    let deep = json!([[[1]]]);
    assert_eq!(
        literal(Json::new(&deep), 2).unwrap_err().reason,
        Reason::TooDeep
    );
    assert!(literal(Json::new(&deep), 3).is_ok());
}

/// The extensions of a field are a map of values of `type_semi_structured()`, or an
/// empty list; another value is refused, and a value of an extension is
/// refused at its place.
/// spec: R8/class-system#free-form-values
#[test]
fn extensions_are_a_map_of_free_form_values() {
    let x = Literal::List(Box::new([Literal::Integer(1)]));
    let given = map(&[("up1:note", double(1.0)), ("rtemis:tags", x.clone())]);
    let read = extensions(LiteralRef::new(&given)).unwrap();
    assert_eq!(
        read.into_iter().collect::<Vec<_>>(),
        [
            ("rtemis:tags".to_string(), x),
            ("up1:note".to_string(), double(1.0))
        ]
    );
    let none = Literal::List(Box::new([]));
    assert!(extensions(LiteralRef::new(&none)).unwrap().is_empty());
    let unnamed = extensions(LiteralRef::new(&Literal::Logical(true))).unwrap_err();
    let Reason::Form(f) = &unnamed.reason else {
        panic!("{unnamed:?}")
    };
    assert_eq!(f.code, "type_mismatch");
    let inner = map(&[("a:b", map(&[("$integer", Literal::Integer(1))]))]);
    let reserved = extensions(LiteralRef::new(&inner)).unwrap_err();
    assert_eq!(reserved.pointer(), "/a:b");
}

/// A host's extensions refuse a value at its place within the extension,
/// `extension_value_invalid`, and a form other than a named list at the
/// extensions, `declaration_not_read`.
/// spec: R8/class-system#free-form-values
#[test]
fn a_hosts_extensions_are_refused_at_their_place() {
    let read = |v: &Literal| {
        let s = &crate::problem::Neutral;
        host_extensions(LiteralRef::new(v), "/fields/0/extensions", &NoLookup, s)
    };
    let given = map(&[("a:v", map(&[("n", Literal::Integer(1))]))]);
    assert_eq!(read(&given).unwrap().len(), 1);
    let inner = map(&[("a:b", map(&[("$integer", Literal::Integer(1))]))]);
    let e = read(&inner).unwrap_err();
    assert_eq!(
        (e.code, e.path.as_str()),
        ("extension_value_invalid", "/fields/0/extensions/a:b")
    );
    assert_eq!(
        e.message_in(&crate::problem::Neutral),
        "the value of extension `a:b` must not be a map whose only name is `$integer`, which R8 keeps for its own use when it writes JSON; give the element another name"
    );
    let e = read(&Literal::Logical(true)).unwrap_err();
    assert_eq!(
        (e.code, e.path.as_str()),
        ("declaration_not_read", "/fields/0/extensions")
    );
}

/// The JSON form writes a double as a number and an integer as
/// `{"$integer": n}`, and reads back as the value written.
/// spec: R8/class-system#free-form-values
#[test]
fn the_json_form_tags_an_integer_and_reads_back_as_the_value() {
    let (docs, q) = declared();
    let v = json!({"j": {"x": 12, "é": 1.5, "n": {"$integer": 12}, "l": [-0.0, null]}});
    let written = crate::canonical::document_access(Json::new(&v), &q, &docs);
    let at = written.find(r#""j":"#).expect("the field is written");
    assert_eq!(
        &written[at..],
        r#""j":{"l":[0,null],"n":{"$integer":12},"x":12,"é":1.5}}"#
    );
    let read: serde_json::Value = serde_json::from_str(&written).unwrap();
    let l = literal(Json::new(&v["j"]), 64).unwrap();
    assert_eq!(literal(Json::new(&read["j"]), 64).unwrap(), l);
}

/// The check of a value refuses each departure from the seven kinds at its
/// place, and reports the names of a map out of code-point order as a change
/// of storage (`names_sorted`).
/// spec: R8/class-system#free-form-values
#[test]
fn a_check_refuses_each_departure_and_sorts_the_names_of_a_map() {
    let v = json!({"a": {"b": [1, {"$integer": 2}, "s", null, false]}});
    let ok = check_field_access(
        Json::new(&v),
        &FieldType::SemiStructured,
        &NoLookup,
        &mut RuleCache::new(),
        Options::default(),
    );
    assert!(
        ok.errors.is_empty() && ok.changes.is_empty(),
        "{:?}",
        ok.errors
    );
    let tag = json!({"a": {"$integer": 1.5}});
    let e = check_field_access(
        Json::new(&tag),
        &FieldType::SemiStructured,
        &NoLookup,
        &mut RuleCache::new(),
        Options::default(),
    )
    .errors;
    assert_eq!(
        e.iter().map(|e| (e.code, &*e.path)).collect::<Vec<_>>(),
        [("not_integer", "/a/$integer")]
    );
    // A map whose only name is `$integer`, with the suggestion of another.
    let reserved = checked(&map(&[("m", map(&[("$integer", double(1.0))]))]));
    let [e] = &reserved.errors[..] else {
        panic!("{:?}", reserved.errors)
    };
    assert_eq!((e.code, &*e.path), ("map_name_reserved", "/m"));
    assert_eq!(
        e.problem,
        Some(crate::problem::Problem::ReservedName {
            name: "$integer".into()
        })
    );
    // The remedy is the problem's: another name, which the sentence and the
    // message state as written.
    assert_eq!(e.suggestion, None);
    assert!(
        e.message
            .ends_with("; give the member a name other than `$integer`."),
        "{}",
        e.message
    );
    use crate::diagnostic::problems::{Item, group, suggestions};
    let item = Item::of(e, &crate::problem::Neutral);
    assert_eq!(
        suggestions(&group(&[item])),
        ["give the member a name other than `$integer`"]
    );
    assert_eq!(
        errors(&map(&[("k", Literal::Null), ("k", Literal::Null)])),
        [("duplicate_key", String::new())]
    );
    assert_eq!(
        errors(&map(&[("", Literal::Null)])),
        [("invalid_key", "/".to_string())]
    );
    assert_eq!(
        errors(&Literal::Double(crate::ir::Double::value(f64::INFINITY))),
        [("not_semi_structured", String::new())]
    );
    // Names out of order are put into code-point order, at each map.
    let unsorted = map(&[
        ("b", Literal::Null),
        ("a", map(&[("z", Literal::Null), ("y", Literal::Null)])),
    ]);
    let sorted = checked(&unsorted);
    assert!(sorted.errors.is_empty(), "{:?}", sorted.errors);
    assert_eq!(
        sorted
            .changes
            .iter()
            .map(|c| (c.code, &*c.path, &c.converted))
            .collect::<Vec<_>>(),
        [
            ("names_sorted", "", &Converted::Sorted(NameOrder::CodePoint)),
            (
                "names_sorted",
                "/a",
                &Converted::Sorted(NameOrder::CodePoint)
            ),
        ]
    );
}

/// The declarations of the tests below: `t::S`, of one field `j` of
/// `type_semi_structured()`.
fn declared() -> (DocumentSet, QualifiedName) {
    let docs = DocumentSet::from(vec![
        crate::ir::IrDocument::from_json(
            r#"{"$ir": 1, "namespace": "t", "types": [
                {"kind": "struct", "name": "S", "description": "", "version": 1,
                 "fields": [{"name": "j", "type": {"kind": "semi_structured"}, "description": ""}]}]}"#,
            &NoLookup,
        )
        .unwrap(),
    ]);
    (docs, QualifiedName::parse("t::S").unwrap())
}

/// An integer and a double are two values with two hashes, and equality
/// tells them apart; `-0` and `0` are one value, and so are two orders of
/// the members of one object.
/// spec: R8/class-system#free-form-values
#[test]
fn an_integer_and_a_double_have_two_hashes() {
    let (docs, q) = declared();
    let hash = |j: serde_json::Value| {
        crate::hash::content_hash(
            Json::new(&json!({ "j": j })),
            &q,
            &docs,
            &crate::hash::HashOptions::default(),
        )
    };
    let equal = |a: serde_json::Value, b: serde_json::Value| {
        crate::equal::equal_access(
            &q,
            Json::new(&json!({ "j": a })),
            Json::new(&json!({ "j": b })),
            &docs,
        )
    };
    let integer = json!({"n": {"$integer": 12}});
    let double = json!({"n": 12});
    assert_ne!(hash(integer.clone()), hash(double.clone()));
    assert!(!equal(integer.clone(), double.clone()));
    assert!(equal(integer.clone(), integer.clone()));
    assert_eq!(hash(double.clone()), hash(json!({"n": 12.0})));
    assert!(equal(double, json!({"n": 12.0})));
    assert_eq!(hash(json!([-0.0])), hash(json!([0])));
    assert_eq!(
        hash(json!({"x": 1, "y": [true]})),
        hash(json!({"y": [true], "x": 1}))
    );
    assert_ne!(hash(json!([1, 2])), hash(json!([2, 1])));
    assert_ne!(hash(json!({"a": null})), hash(json!(null)));
}

/// `bytes`, the file of a value, with the first `from` of its footer
/// replaced by `to`, of the same length, and its checksum written again.
fn patched(mut bytes: Vec<u8>, from: &[u8], to: &[u8]) -> Vec<u8> {
    assert_eq!(from.len(), to.len());
    let at = bytes
        .windows(from.len())
        .position(|w| w == from)
        .expect("the bytes are in the file");
    bytes[at..at + to.len()].copy_from_slice(to);
    let end = bytes.len() - 20;
    let len = u64::from_le_bytes(bytes[end..end + 8].try_into().unwrap()) as usize;
    let crc = crate::record::crc32c(&bytes[end - len..end]);
    bytes[end + 8..end + 12].copy_from_slice(&crc.to_le_bytes());
    bytes
}

/// A `.r8d` file holds a value of `type_semi_structured()` in the codec of literals, an
/// integer as an integer, and its reader refuses a map whose only name is
/// `$integer`, a double that is not finite, and names out of code-point
/// order.
/// spec: R8/r8d#layout
#[test]
fn a_file_holds_the_seven_kinds_and_refuses_what_is_none() {
    let (docs, q) = declared();
    let file = |j: serde_json::Value| {
        crate::r8d::write(Vec::new(), Json::new(&json!({ "j": j })), &q, &docs).unwrap()
    };
    let open = |bytes: Vec<u8>| crate::r8d::Reader::open(std::io::Cursor::new(bytes)).map(|_| ());
    let integer = file(json!({"n": {"$integer": 12}, "l": [true, null, "s", 1.5]}));
    open(integer.clone()).unwrap();
    assert_ne!(integer, file(json!({"n": 12, "l": [true, null, "s", 1.5]})));
    assert_eq!(file(json!([-0.0])), file(json!([0])));
    let reserved = open(patched(
        file(json!({"$integex": 1})),
        b"$integex",
        b"$integer",
    ))
    .unwrap_err();
    assert_eq!(reserved.code(), "r8d_cells");
    assert!(
        reserved
            .to_string()
            .contains("holds a map whose only name is `$integer`"),
        "{reserved}"
    );
    let nan = open(patched(
        file(json!(1234.5678)),
        &1234.5678_f64.to_le_bytes(),
        &f64::NAN.to_le_bytes(),
    ))
    .unwrap_err();
    assert!(nan.to_string().contains("holds the double NaN"), "{nan}");
    let order = open(patched(
        file(json!({"name1": 1, "name2": 2})),
        b"name1",
        b"name3",
    ))
    .unwrap_err();
    assert!(
        order
            .to_string()
            .contains("holds the name `name2` of a map repeated or out of code-point order"),
        "{order}"
    );
}

/// The names of a literal read from a file are checked for what the codec
/// of literals admits and a value of `type_semi_structured()` does not.
#[test]
fn a_literal_of_a_file_is_checked_for_its_names() {
    assert_eq!(
        check_literal(&Literal::List(Box::new([map(&[(
            "$integer",
            Literal::Integer(1)
        )])]))),
        Err("holds a map whose only name is `$integer`".to_string())
    );
    assert_eq!(
        check_literal(&map(&[("a", map(&[("", Literal::Null)]))])),
        Err("holds a map with an empty name".to_string())
    );
    assert_eq!(
        check_literal(&map(&[("$integer", Literal::Null), ("b", Literal::Null)])),
        Ok(())
    );
}

/// serde reads a member of an internally tagged enum, such as `Resolve`, from
/// a buffer that reports itself human-readable: JSON reads there in R8's JSON
/// form, and a host's deserializer, inside `in_host_form()`, in its kinds.
#[test]
fn a_hosts_numbers_keep_their_kinds_inside_an_internally_tagged_form() {
    use crate::ir::{Logic, Resolve};
    let doc = json!({"policy": "computed", "expr": {"+": [{"val": ["a"]}, 1]}});
    let constant = |r: Resolve| match r {
        Resolve::Computed {
            expr: Logic::Call { args, .. },
        } => args[1].clone(),
        other => panic!("{other:?} is no computed sum"),
    };
    let json: Resolve = serde_json::from_value(doc.clone()).unwrap();
    assert!(matches!(constant(json), Logic::Double(_)));
    let host: Resolve = in_host_form(|| serde_json::from_value(doc.clone())).unwrap();
    assert_eq!(constant(host), Logic::Integer(1));
    // The scope ends with its call.
    let after: Resolve = serde_json::from_value(doc).unwrap();
    assert!(matches!(constant(after), Logic::Double(_)));
}

/// A reader of a document inside a host's scope reads R8's JSON form: a plain
/// number is a double and `{"$integer": n}` an integer. The host's form
/// holds again after the inner call.
#[test]
fn json_text_inside_a_hosts_scope_reads_the_json_form() {
    let text = r#"{"n": 10, "i": {"$integer": 3}}"#;
    let read = || -> Tree { untyped(&mut serde_json::Deserializer::from_str(text)).unwrap() };
    let member = |t: &Tree, name: &str| match t {
        Tree::Object(m) => m.iter().find(|(k, _)| &**k == name).unwrap().1.clone(),
        other => panic!("{other:?} is no object"),
    };
    let (json, host) = in_host_form(|| (in_json_form(read), read()));
    assert_eq!(member(&json, "n"), Tree::Num(Number::F64(10.0)));
    assert_eq!(member(&json, "i"), Tree::Num(Number::I64(3)));
    // In the host's form, the plain number keeps the kind that serde_json
    // gives it, and the tag is an object.
    assert_eq!(member(&host, "n"), Tree::Num(Number::U64(10)));
    assert!(matches!(member(&host, "i"), Tree::Object(_)));
}

/// A count of a type reads a whole double of a host's form, as R holds a count
/// from 2^31, through serde's buffer of a tagged type; a document's count is an
/// integer. Either is at most 4,294,967,295.
#[test]
fn a_hosts_whole_double_reads_as_a_count() {
    use crate::ir::json::forms::FieldTypeForm;
    let read = |ty: &serde_json::Value| serde_json::from_value::<FieldTypeForm>(ty.clone());
    let element = json!({"kind": "double"});
    for (kind, member) in [
        ("vec", "min_length"),
        ("vec", "max_length"),
        ("matrix", "nrow"),
        ("matrix", "ncol"),
        ("sparse_matrix", "nrow"),
        ("sparse_matrix", "ncol"),
        ("array", "dim"),
    ] {
        let of = |n: serde_json::Value| {
            let n = if member == "dim" { json!([n, 2]) } else { n };
            json!({"kind": kind, "element": element, member: n})
        };
        for n in [2_147_483_647_u32, 2_147_483_648, u32::MAX] {
            let (whole, double) = (of(json!(n)), of(json!(f64::from(n))));
            let form = read(&whole).unwrap();
            assert_eq!(serde_json::to_value(form).unwrap(), whole, "{member}");
            let host = in_host_form(|| read(&double)).unwrap();
            assert_eq!(serde_json::to_value(host).unwrap(), whole, "{member}");
            assert!(read(&double).is_err(), "{member}");
        }
        let refusal = |n: serde_json::Value| read(&of(n)).err().unwrap().to_string();
        assert_eq!(
            refusal(json!(4_294_967_296_u64)),
            "invalid value: integer `4294967296`, expected u32"
        );
        assert_eq!(
            refusal(json!(-1)),
            "invalid value: integer `-1`, expected u32"
        );
        for n in [json!(4_294_967_296_f64), json!(1.5), json!(-1.0)] {
            assert!(
                in_host_form(|| read(&of(n.clone()))).is_err(),
                "{member} {n}"
            );
        }
    }
}

/// An extension's value in a host's form keeps each number's kind, and a map
/// whose only name is `$integer`, the tag of R8's JSON form, is refused.
#[test]
fn an_extension_in_a_hosts_form_keeps_its_kinds() {
    use crate::ir::json::forms::SelfDescribing;
    let of = |t: Tree| SelfDescribing::of_tree(&t);
    let numbers = [Tree::Num(Number::F64(1.0)), Tree::Num(Number::I64(2))];
    assert_eq!(
        of(Tree::Array(Box::new(numbers))).unwrap(),
        Literal::List(Box::new([
            Literal::Double(Double::constant(1.0).unwrap()),
            Literal::Integer(2),
        ]))
    );
    let tag = ("$integer".into(), Tree::Num(Number::F64(1.5)));
    assert!(of(Tree::Object(Box::new([tag]))).is_err());
}

#[test]
fn a_semi_structured_value_holds_the_stored_form_of_the_seven_kinds() {
    let text = |s: &str| Literal::Character(s.into());
    let good = [
        Literal::Null,
        Literal::Logical(true),
        Literal::Logical(false),
        Literal::Integer(i32::MAX),
        Literal::Integer(-i32::MAX),
        double(1.5),
        text("é"),
        Literal::List(Box::new([])),
        map(&[]),
        map(&[
            ("B", double(1.0)),
            ("a", Literal::Null),
            ("z", text("x")),
            ("é", map(&[("k", Literal::Integer(1))])),
        ]),
    ];
    for l in good {
        let x = SemiStructured::try_from(l.clone()).unwrap();
        assert_eq!(x.as_literal(), &l);
        assert_eq!(x.as_ref(), &l);
        assert_eq!(x.into_literal(), l);
    }
    // `-0.0` is held as `0.0`, at any depth.
    let negative_zero = Literal::Double(Double::value(-0.0));
    let x = SemiStructured::try_from(Literal::List(Box::new([negative_zero]))).unwrap();
    assert_eq!(x.as_literal(), &Literal::List(Box::new([double(0.0)])));
    // A list nests at most `MAX_NESTING` levels.
    let nest = |n: u32| (0..n).fold(Literal::Null, |l, _| Literal::List(Box::new([l])));
    assert!(SemiStructured::try_from(nest(crate::validate::MAX_NESTING)).is_ok());
    let e = SemiStructured::try_from(nest(crate::validate::MAX_NESTING + 1)).unwrap_err();
    assert_eq!(e.reason, Reason::TooDeep);
    assert_eq!(e.path.len(), crate::validate::MAX_NESTING as usize);
}

#[test]
fn a_semi_structured_value_refuses_each_departure_at_its_place() {
    let refused = |l: Literal| {
        let e = SemiStructured::try_from(l).unwrap_err();
        (e.pointer(), e.to_string())
    };
    let at = |l: Literal| Literal::List(Box::new([map(&[("a", l)])]));
    let cases = [
        (
            Literal::Integer(i32::MIN),
            "-2147483648 lies outside R8's integers, -2147483647 to 2147483647",
        ),
        (
            Literal::Double(Double::value(f64::NAN)),
            "type_semi_structured() does not admit NaN",
        ),
        (
            Literal::Double(Double::value(f64::INFINITY)),
            "type_semi_structured() does not admit Inf",
        ),
        (
            Literal::Date(1),
            "a date is not a value of type_semi_structured()",
        ),
        (
            map(&[("$integer", Literal::Integer(1))]),
            "The value must be a map whose names are not `$integer` alone, which R8's JSON form reads as an integer; found a map whose only name is `$integer`; give the member a name other than `$integer`.",
        ),
        (
            map(&[("", Literal::Null)]),
            "The value must be a key that is not empty.",
        ),
        (
            map(&[("a", Literal::Null), ("a", Literal::Null)]),
            "the key `a` appears twice",
        ),
        (
            map(&[("b", Literal::Null), ("a", Literal::Null)]),
            "the key `a` follows `b`, which it precedes in code-point order",
        ),
        (
            map(&[("é", Literal::Null), ("z", Literal::Null)]),
            "the key `z` follows `é`, which it precedes in code-point order",
        ),
    ];
    for (l, message) in cases {
        let (pointer, text) = refused(at(l.clone()));
        assert_eq!(pointer, "/0/a", "{l:?}");
        let (_, alone) = refused(l.clone());
        assert_eq!(text, alone, "{l:?}");
        assert_eq!(text, message, "{l:?}");
    }
}

#[test]
fn a_host_form_refuses_r_s_missing_integer() {
    let e = literal(LiteralRef::new(&Literal::Integer(i32::MIN)), 10).unwrap_err();
    assert_eq!(e.reason, Reason::IntegerRange(-2_147_483_648));
    let e = literal(
        LiteralRef::new(&Literal::List(Box::new([Literal::Integer(i32::MIN)]))),
        10,
    )
    .unwrap_err();
    assert_eq!(e.pointer(), "/0");
    assert_eq!(
        literal(LiteralRef::new(&Literal::Integer(-i32::MAX)), 10),
        Ok(Literal::Integer(-i32::MAX))
    );
}

/// A vector given for a free-form value is shown by its number of items.
#[test]
fn a_vector_is_shown_by_its_items() {
    use crate::rules::Shown;
    let kind = |t: &str| Shown::Kind(t.to_string());
    assert_eq!(VectorItems::Numbers.shown(2), kind("a vector of 2 numbers"));
    assert_eq!(VectorItems::Texts.shown(1), kind("a vector of 1 text"));
    assert_eq!(
        VectorItems::Logicals.shown(1_000),
        kind("a vector of 1,000 logicals")
    );
}

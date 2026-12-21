//! Open fields of derived types: `SubtypeOf` and `ImplementorOf` declare
//! `subtype()` and `dyn()`, hold values of types the crate does not know, and
//! write and read documents with the declarations that hold those types.
//! spec: R8/class-system#types-declared-in-rust
#![cfg(feature = "macros")]

mod common;

use std::collections::BTreeMap;

use rtemis_r8::R8;
use rtemis_r8::derive::{
    Encode, ImplementorOf, R8 as _, Subtype, SubtypeOf, TraitObject, TypedImplementorOf,
    TypedSubtypeOf,
};
use rtemis_r8::ir::{FieldType, IrDocument, StructDef, TypeDef};
use rtemis_r8::name::{Name, QualifiedName};
use rtemis_r8::rules::DocumentSet;
use serde_json::{Value, json};

#[derive(R8, Debug, Clone, PartialEq)]
#[r8(namespace = "demo", version = 1, extensible)]
#[r8(rule(
    id = "ordered",
    invariant = r#"{"<=": [{"val": ["lo"]}, {"val": ["hi"]}]}"#
))]
pub struct Range {
    pub lo: f64,
    pub hi: f64,
}

#[derive(R8, Debug, Clone, PartialEq)]
#[r8(namespace = "demo", version = 1, extensible)]
pub struct Window {
    #[r8(extends)]
    pub base: Range,
    pub label: String,
}

#[derive(R8, Debug, Clone, PartialEq)]
#[r8(namespace = "demo", version = 1)]
pub struct Axis {
    pub range: SubtypeOf<Range>,
    pub inset: Option<SubtypeOf<Window>>,
    pub others: Vec<SubtypeOf<Range>>,
    pub named: BTreeMap<String, SubtypeOf<Range>>,
}

/// The type of a package that the crate does not know.
fn pane() -> StructDef {
    let TypeDef::Struct(parent) = Window::type_def() else {
        panic!("a struct")
    };
    let mut child: StructDef = common::from_value(json!({
        "name": "Pane",
        "version": 3,
        "fields": [{"name": "number", "type": {"kind": "integer"}}],
        "rules": [{"id": "wide", "invariant": {">=": [{"-": [{"val": ["hi"]}, {"val": ["lo"]}]}, 1]}}],
    }), &rtemis_r8::rules::NoLookup)
    .unwrap();
    rtemis_r8::ir::extend(&mut child, &Window::qualified_name(), &parent, &[]).unwrap();
    child
}

/// The declarations of `T`, of `Window`, and of `other::Pane`.
fn types<T: rtemis_r8::derive::R8>() -> DocumentSet {
    let mut set = T::declarations();
    Window::register(&mut set);
    set.put_type(&Name::new("other").unwrap(), TypeDef::Struct(pane()));
    set
}

fn axis_text() -> String {
    json!({
        "$type": "demo::Axis",
        "$types": {"demo::Axis": 1, "demo::Range": 1, "demo::Window": 1, "other::Pane": 3},
        "range": {"$type": "other::Pane", "lo": 0, "hi": 4, "label": "p", "number": 2},
        "inset": {"$type": "demo::Window", "lo": 1, "hi": 2, "label": "w"},
        "others": [
            {"$type": "demo::Range", "lo": 5, "hi": 6},
            {"$type": "other::Pane", "lo": 1, "hi": 3, "label": "q", "number": 1},
        ],
        "named": {"a": {"$type": "demo::Range", "lo": 7, "hi": 8}},
    })
    .to_string()
}

fn q(s: &str) -> QualifiedName {
    QualifiedName::parse(s).unwrap()
}

fn codes(e: &[rtemis_r8::validate::ValueError]) -> Vec<&str> {
    e.iter().map(|e| e.code).collect()
}

#[test]
fn a_holder_declares_its_field_type() {
    let TypeDef::Struct(s) = Axis::type_def() else {
        panic!("a struct")
    };
    assert_eq!(
        s.fields[0].ty,
        FieldType::Subtype {
            of: q("demo::Range")
        }
    );
    assert_eq!(
        s.fields[1].ty,
        FieldType::Option {
            inner: Box::new(FieldType::Subtype {
                of: q("demo::Window")
            })
        }
    );
    let reached: Vec<String> = Axis::declarations().documents()[0]
        .types
        .iter()
        .map(|t| t.name().to_string())
        .collect();
    assert_eq!(reached, ["Axis", "Range", "Window"]);
}

#[test]
fn a_document_of_unknown_types_round_trips_unchanged() {
    let types = types::<Axis>();
    let text = axis_text();
    let x = Axis::from_document_in(&text, &types).unwrap();
    assert_eq!(x.range.type_name().to_string(), "other::Pane");
    let written = x.to_document_in(&types).unwrap();
    // The text of the test names no declarations.
    let of = |s: &str| {
        let mut v = serde_json::from_str::<Value>(s).unwrap();
        v.as_object_mut().unwrap().remove("$declarations");
        v
    };
    assert_eq!(of(&written), of(&text));
    assert_eq!(Axis::from_document_in(&written, &types).unwrap(), x);
    // The declarations that `Axis` reaches hold no `other::Pane`.
    assert_eq!(
        codes(&Axis::from_document(&text).unwrap_err()),
        ["unknown_type", "unknown_type"]
    );
    assert_eq!(
        codes(&x.to_document().unwrap_err()),
        ["unknown_type", "unknown_type"]
    );
}

#[test]
fn a_holder_has_the_interface_of_its_struct() {
    fn width(x: &impl RangeLike) -> f64 {
        x.hi() - x.lo()
    }
    fn end(x: &dyn WindowLike) -> f64 {
        *x.hi()
    }
    let types = types::<Axis>();
    let x = Axis::from_document_in(&axis_text(), &types).unwrap();
    assert_eq!(width(&x.range), 4.0);
    let inset = x.inset.as_ref().unwrap();
    assert_eq!((end(inset), inset.label().as_str()), (2.0, "w"));
    let base: &Range = inset.upcast();
    assert_eq!(base, &inset.to_range());
    // Another value of an ancestor keeps the value's type and other fields.
    let moved = x.range.with_range(Range { lo: 2.0, hi: 9.0 });
    assert_eq!(moved.type_name().to_string(), "other::Pane");
    assert_eq!(
        moved.encode().unwrap(),
        json!({"$type": "other::Pane", "lo": 2.0, "hi": 9.0, "label": "p", "number": 2})
    );
    // The rule of the unknown type is checked where the document is written.
    let narrow = Axis {
        range: x.range.with_range(Range { lo: 2.0, hi: 2.5 }),
        ..x.clone()
    };
    let errors = narrow.to_document_in(&types).unwrap_err();
    assert_eq!(codes(&errors), ["rule_violation"]);
    assert_eq!(errors[0].path, "/range");
}

#[test]
fn a_holder_gives_a_value_of_a_known_type() {
    let window = Window {
        base: Range { lo: 1.0, hi: 2.0 },
        label: "w".into(),
    };
    let held: SubtypeOf<Range> = SubtypeOf::new(&window).unwrap();
    assert_eq!(held.downcast::<Window>().unwrap(), Some(window.clone()));
    assert_eq!(held.downcast::<Range>().unwrap(), None);
    let own: SubtypeOf<Range> = SubtypeOf::new(&window.base).unwrap();
    assert_eq!(own.downcast::<Range>().unwrap(), Some(window.base));
    let shifted = held.with_range(Range { lo: 3.0, hi: 4.0 });
    assert_eq!(shifted.downcast::<Window>().unwrap().unwrap().lo(), &3.0);
    let nan = Range {
        lo: f64::NAN,
        hi: 1.0,
    };
    assert!(SubtypeOf::<Range>::new(&nan).is_err());
}

#[test]
fn the_declarations_declare_the_type_as_it_does() {
    let x = Axis::from_document_in(&axis_text(), &types::<Axis>()).unwrap();
    let mut changed = types::<Axis>();
    let TypeDef::Struct(mut range) = Range::type_def() else {
        panic!("a struct")
    };
    range.rules.clear();
    changed.put_type(&Name::new("demo").unwrap(), TypeDef::Struct(range));
    assert_eq!(
        codes(&x.to_document_in(&changed).unwrap_err()),
        ["declaration_changed"]
    );
    let errors = Axis::from_document_in(&axis_text(), &DocumentSet::default()).unwrap_err();
    assert_eq!(codes(&errors), ["unknown_type"; 3]);
}

/// The Rust side of `demo::Shape`, which R declares.
pub trait Shape {}
impl TraitObject for dyn Shape {
    const NAME: &'static str = "demo::Shape";
}

/// The Rust side of `demo::Model`, whose tag member is `algorithm`.
pub trait Model {}
impl TraitObject for dyn Model {
    const NAME: &'static str = "demo::Model";
}

#[derive(R8, Debug, Clone, PartialEq)]
#[r8(namespace = "demo", version = 1)]
pub enum Color {
    Red,
    Blue,
}

#[derive(R8, Debug, Clone, PartialEq)]
#[r8(namespace = "demo", version = 1)]
pub struct Drawing {
    pub shape: ImplementorOf<dyn Shape>,
    pub models: Vec<ImplementorOf<dyn Model>>,
}

/// The declarations of `Drawing`, with the traits and impls of `demo`.
fn drawing_types() -> DocumentSet {
    let mut set = types::<Drawing>();
    Color::register(&mut set);
    let more: IrDocument = common::from_value(json!({
        "$ir": 1,
        "namespace": "demo",
        "traits": [
            {"name": "Shape", "methods": [{"name": "area", "params": [{"name": "x"}]}]},
            {"name": "Model", "tag": "algorithm",
             "methods": [{"name": "fit", "params": [{"name": "x"}]}]},
        ],
        "impls": [
            {"trait": "demo::Shape", "target": {"kind": "named", "name": "demo::Range"}, "methods": ["area"]},
            {"trait": "demo::Shape", "target": {"kind": "named", "name": "demo::Color"}, "methods": ["area"]},
            {"trait": "demo::Model", "target": {"kind": "named", "name": "demo::Window"},
             "tag_value": "WIN", "methods": ["fit"]},
        ],
    }), &rtemis_r8::rules::NoLookup)
    .unwrap();
    let d = set.document_position(&more.namespace);
    set.traits_mut(d).extend(more.traits);
    set.impls_mut(d).extend(more.impls);
    set
}

#[test]
fn an_implementor_round_trips_by_its_type_and_by_its_tag() {
    let types = drawing_types();
    let text = json!({
        "$type": "demo::Drawing",
        "$types": {"demo::Drawing": 1, "demo::Range": 1, "demo::Window": 1, "other::Pane": 3},
        "shape": {"$type": "demo::Range", "lo": 0, "hi": 1},
        "models": [
            {"algorithm": "WIN", "lo": 0, "hi": 1, "label": "a"},
            {"algorithm": "other::Pane", "lo": 0, "hi": 1, "label": "b", "number": 1},
        ],
    })
    .to_string();
    let x = Drawing::from_document_in(&text, &types).unwrap();
    let names: Vec<String> = x.models.iter().map(|m| m.type_name().to_string()).collect();
    assert_eq!(names, ["demo::Window", "other::Pane"]);
    let window = x.models[0].downcast::<Window>().unwrap().unwrap();
    assert_eq!(window.label, "a");
    assert_eq!(x.models[1].downcast::<Window>().unwrap(), None);
    // The text of the test names no declarations.
    let of = |s: &str| {
        let mut v = serde_json::from_str::<Value>(s).unwrap();
        v.as_object_mut().unwrap().remove("$declarations");
        v
    };
    assert_eq!(of(&x.to_document_in(&types).unwrap()), of(&text));
    let made = Drawing {
        models: vec![ImplementorOf::new(&window).unwrap()],
        ..x.clone()
    };
    assert_eq!(
        of(&made.to_document_in(&types).unwrap())["models"],
        json!([{"algorithm": "WIN", "lo": 0, "hi": 1, "label": "a"}])
    );
    // The declarations of `Drawing` hold no trait.
    assert!(!x.to_document().unwrap_err().is_empty());
}

#[test]
fn a_unit_only_enum_is_an_implementor() {
    let types = drawing_types();
    let x = Drawing {
        shape: ImplementorOf::new(&Color::Blue).unwrap(),
        models: vec![],
    };
    let text = x.to_document_in(&types).unwrap();
    let v: Value = serde_json::from_str(&text).unwrap();
    assert_eq!(v["shape"], json!({"$type": "demo::Color", "type": "Blue"}));
    let read = Drawing::from_document_in(&text, &types).unwrap();
    assert_eq!(read, x);
    assert_eq!(read.shape.downcast::<Color>().unwrap(), Some(Color::Blue));
}

#[test]
fn a_type_that_implements_no_trait_is_refused_in_the_document() {
    let types = drawing_types();
    let x = Drawing {
        shape: ImplementorOf::new(&Drawing {
            shape: ImplementorOf::new(&Color::Red).unwrap(),
            models: vec![],
        })
        .unwrap(),
        models: vec![],
    };
    assert_eq!(
        codes(&x.to_document_in(&types).unwrap_err()),
        ["not_implementor"]
    );
}

/// `other::Pane` as another crate compiled it: without the rule `wide` that
/// the declarations of the test give it.
#[derive(R8, Debug, Clone, PartialEq)]
#[r8(namespace = "other", version = 3)]
pub struct Pane {
    #[r8(extends)]
    pub base: Window,
    pub number: i32,
}

#[test]
fn a_held_value_read_under_another_declaration_does_not_downcast() {
    let types = types::<Axis>();
    let x = Axis::from_document_in(&axis_text(), &types).unwrap();
    // `demo::Window` is declared as this crate compiled it.
    assert!(
        x.inset
            .as_ref()
            .unwrap()
            .downcast::<Window>()
            .unwrap()
            .is_some()
    );
    let e = x.range.downcast::<Pane>().unwrap_err();
    assert_eq!(
        e,
        "The value is made under another declaration of `other::Pane` than the one this code is compiled with. [declaration_changed]"
    );
}

#[test]
fn declarations_checked_once_write_and_read_documents() {
    let types = types::<Axis>();
    let x = Axis::from_document_in(&axis_text(), &types).unwrap();
    let snapshot = rtemis_r8::compiled::Snapshot::new(std::sync::Arc::new(types.clone()));
    let checked = Axis::check_in(&snapshot).unwrap();
    let text = checked.to_document(&x).unwrap();
    assert_eq!(text, x.to_document_in(&types).unwrap());
    assert_eq!(checked.from_document(&text).unwrap(), x);
    // Declarations that do not hold the type's own are refused once.
    assert!(Axis::check_in(&rtemis_r8::compiled::Snapshot::default()).is_err());
}

/// Checks the typed holder of `h` under `types` against `h`: the same type,
/// value of `P`, and form in a document, `doc`; a literal that reads back to
/// the holder and that validation accepts.
fn same_subtype<P>(h: &SubtypeOf<P>, doc: &Value, types: &DocumentSet) -> TypedSubtypeOf<P>
where
    P: rtemis_r8::derive::Extensible + PartialEq + std::fmt::Debug,
{
    let t = TypedSubtypeOf::from_holder(h, types).unwrap();
    assert_eq!(t.type_name(), h.type_name());
    assert_eq!(Subtype::<P>::upcast(&t), Subtype::<P>::upcast(h));
    let l = t.to_literal().unwrap();
    let ft = TypedSubtypeOf::<P>::field_type();
    assert!(same_json(&l.to_tree(&ft, types).unwrap().to_value(), doc));
    assert_eq!(TypedSubtypeOf::<P>::from_literal(&l).unwrap(), t);
    assert!(valid(&l, &ft, types));
    t
}

/// [`same_subtype`] of a holder of an implementor of `D`.
fn same_implementor<D>(
    h: &ImplementorOf<D>,
    doc: &Value,
    types: &DocumentSet,
) -> TypedImplementorOf<D>
where
    D: TraitObject + ?Sized,
{
    let t = TypedImplementorOf::from_holder(h, types).unwrap();
    assert_eq!(t.type_name(), h.type_name());
    let l = t.to_literal().unwrap();
    let ft = TypedImplementorOf::<D>::field_type();
    assert!(same_json(&l.to_tree(&ft, types).unwrap().to_value(), doc));
    assert_eq!(TypedImplementorOf::<D>::from_literal(&l).unwrap(), t);
    assert!(valid(&l, &ft, types));
    assert_eq!(t.downcast::<Window>(), h.downcast::<Window>());
    assert_eq!(t.downcast::<Color>(), h.downcast::<Color>());
    t
}

/// Whether `a` and `b` are the same JSON value, numbers by their value: a
/// tree writes a double `1.0` where a document's text reads `1`.
fn same_json(a: &Value, b: &Value) -> bool {
    match (a, b) {
        (Value::Number(x), Value::Number(y)) => x.as_f64() == y.as_f64(),
        (Value::Array(x), Value::Array(y)) => {
            x.len() == y.len() && x.iter().zip(y).all(|(x, y)| same_json(x, y))
        }
        (Value::Object(x), Value::Object(y)) => {
            x.len() == y.len()
                && x.iter()
                    .all(|(k, v)| y.get(k).is_some_and(|w| same_json(v, w)))
        }
        _ => a == b,
    }
}

/// Whether validation accepts the literal `l` of `ft`.
fn valid(l: &rtemis_r8::ir::Literal, ft: &FieldType, types: &DocumentSet) -> bool {
    rtemis_r8::validate::validate_field_access(
        rtemis_r8::ir::LiteralRef::new(l),
        ft,
        types,
        &mut rtemis_r8::validate::RuleCache::new(),
    )
    .is_empty()
}

/// The value that a document of `x` holds under `types`, as JSON.
fn document_of<T: rtemis_r8::derive::R8>(x: &T, types: &DocumentSet) -> Value {
    serde_json::from_str(&x.to_document_in(types).unwrap()).unwrap()
}

#[test]
fn a_typed_subtype_holder_holds_what_the_holder_of_the_json_form_holds() {
    let types = types::<Axis>();
    let window = Window {
        base: Range { lo: 1.0, hi: 2.0 },
        label: "w".into(),
    };
    let read = Axis::from_document_in(&axis_text(), &types).unwrap();
    let made = Axis {
        range: SubtypeOf::new(&window).unwrap(),
        inset: Some(SubtypeOf::new(&window).unwrap()),
        others: vec![SubtypeOf::new(&window.base).unwrap()],
        named: BTreeMap::from([("w".to_string(), SubtypeOf::new(&window).unwrap())]),
    };
    for x in [&read, &made] {
        let doc = document_of(x, &types);
        let range = same_subtype(&x.range, &doc["range"], &types);
        assert_eq!(range.downcast::<Window>(), x.range.downcast::<Window>());
        assert_eq!(range.downcast::<Pane>(), x.range.downcast::<Pane>());
        if let Some(inset) = &x.inset {
            same_subtype(inset, &doc["inset"], &types);
        }
        for (i, h) in x.others.iter().enumerate() {
            same_subtype(h, &doc["others"][i], &types);
        }
        for (k, h) in &x.named {
            same_subtype(h, &doc["named"][k], &types);
        }
        let r = Range { lo: 0.5, hi: 3.0 };
        assert_eq!(
            range.with_upcast(r.clone()).to_literal(),
            TypedSubtypeOf::from_holder(&x.range.with_upcast(r), &types)
                .unwrap()
                .to_literal()
        );
        assert_eq!(range.clone(), range);
    }
    // A holder made in Rust equals the one converted from the JSON form.
    assert_eq!(
        TypedSubtypeOf::<Range>::new(&window).unwrap(),
        TypedSubtypeOf::from_holder(&SubtypeOf::new(&window).unwrap(), &types).unwrap()
    );
}

#[test]
fn a_typed_implementor_holder_holds_what_the_holder_of_the_json_form_holds() {
    let types = drawing_types();
    let text = json!({
        "$type": "demo::Drawing",
        "$types": {"demo::Drawing": 1, "demo::Range": 1, "demo::Window": 1, "other::Pane": 3},
        "shape": {"$type": "demo::Range", "lo": 0, "hi": 1},
        "models": [
            {"algorithm": "WIN", "lo": 0, "hi": 1, "label": "a"},
            {"algorithm": "other::Pane", "lo": 0, "hi": 1, "label": "b", "number": 1},
        ],
    })
    .to_string();
    let window = Window {
        base: Range { lo: 1.0, hi: 2.0 },
        label: "w".into(),
    };
    let read = Drawing::from_document_in(&text, &types).unwrap();
    let made = Drawing {
        shape: ImplementorOf::new(&Color::Blue).unwrap(),
        models: vec![ImplementorOf::new(&window).unwrap()],
    };
    for x in [&read, &made] {
        let doc = document_of(x, &types);
        let shape = same_implementor(&x.shape, &doc["shape"], &types);
        assert_eq!(shape.clone(), shape);
        for (i, h) in x.models.iter().enumerate() {
            same_implementor(h, &doc["models"][i], &types);
        }
    }
    assert_eq!(
        TypedImplementorOf::<dyn Model>::new(&window).unwrap(),
        TypedImplementorOf::from_holder(&made.models[0], &types).unwrap()
    );
}

/// The declarations of `Axis` and `Drawing`, with `other::Sheet` of the
/// fields `fields`, a subtype of `Range` and an implementor of `demo::Shape`.
fn sheet_of(fields: Value) -> DocumentSet {
    let TypeDef::Struct(parent) = Range::type_def() else {
        panic!("a struct")
    };
    let mut sheet: StructDef = common::from_value(
        json!({"name": "Sheet", "version": 1, "fields": fields}),
        &rtemis_r8::rules::NoLookup,
    )
    .unwrap();
    rtemis_r8::ir::extend(&mut sheet, &Range::qualified_name(), &parent, &[]).unwrap();
    let mut set = drawing_types();
    Axis::register(&mut set);
    set.put_type(&Name::new("other").unwrap(), TypeDef::Struct(sheet));
    let more: IrDocument = common::from_value(
        json!({
            "$ir": 1,
            "namespace": "demo",
            "impls": [{"trait": "demo::Shape",
                "target": {"kind": "named", "name": "other::Sheet"}, "methods": ["area"]}],
        }),
        &rtemis_r8::rules::NoLookup,
    )
    .unwrap();
    let d = set.document_position(&more.namespace);
    set.impls_mut(d).extend(more.impls);
    set
}

#[test]
fn a_typed_holder_refuses_a_table_or_a_sparse_matrix_it_holds() {
    use rtemis_r8::derive::read_literal_in;
    let table = json!({"$length": 2, "x": [1.5, 2]});
    let sparse = json!({"data": [1.5, 3], "indices": [0, 1], "indptr": [0, 1, 2], "shape": [2, 2]});
    let matrix = json!({"data": [1, 2, 3, 4], "dimnames": [["a", "b"], null], "shape": [2, 2]});
    let column = json!([{"name": "x", "type": {"kind": "double"}}]);
    let cases = [
        (
            json!({"name": "t", "type": {"kind": "table", "columns": column}}),
            json!({"t": table}),
            Some(("/t", "type_table()")),
        ),
        (
            json!({"name": "s", "type": {"kind": "sparse_matrix", "element": {"kind": "double"}}}),
            json!({"s": sparse}),
            Some(("/s", "type_sparse_matrix()")),
        ),
        (
            json!({"name": "ts", "type": {"kind": "vec",
                "element": {"kind": "table", "columns": column}}}),
            json!({"ts": [table]}),
            Some(("/ts/0", "type_table()")),
        ),
        (
            json!({"name": "m", "type": {"kind": "matrix", "element": {"kind": "double"}}}),
            json!({"m": matrix}),
            None,
        ),
    ];
    let mut messages = Vec::new();
    for (field, members, refused) in cases {
        let types = sheet_of(json!([field]));
        let mut sheet = json!({"$type": "other::Sheet", "lo": 0, "hi": 4});
        sheet
            .as_object_mut()
            .unwrap()
            .extend(members.as_object().unwrap().clone());
        let versions =
            json!({"demo::Axis": 1, "demo::Drawing": 1, "demo::Range": 1, "other::Sheet": 1});
        let axis = json!({"$type": "demo::Axis", "$types": versions,
            "range": {"$type": "demo::Range", "lo": 0, "hi": 1},
            "others": [sheet], "named": {}})
        .to_string();
        let drawing = json!({"$type": "demo::Drawing", "$types": versions,
            "shape": sheet, "models": []})
        .to_string();
        let x = Axis::from_document_in(&axis, &types).unwrap();
        let y = Drawing::from_document_in(&drawing, &types).unwrap();
        let held = [
            TypedSubtypeOf::from_holder(&x.others[0], &types).map(|_| ()),
            TypedImplementorOf::from_holder(&y.shape, &types).map(|_| ()),
        ];
        let Some((at, ty)) = refused else {
            assert_eq!(held, [Ok(()), Ok(())]);
            continue;
        };
        for e in held {
            let e = e.unwrap_err();
            assert_eq!(e.len(), 1);
            let e = &e[0];
            assert_eq!((e.code, e.path.as_str()), ("holder_unsupported", at));
            assert!(e.message.contains(ty), "{}", e.message);
        }
        let read = [
            read_literal_in::<Axis>(&axis, &types).unwrap_err(),
            read_literal_in::<Drawing>(&drawing, &types).unwrap_err(),
        ];
        if at == "/t" {
            messages.push(read[0][0].message.clone());
        }
        for (e, root) in read.iter().zip(["/others/0", "/shape"]) {
            assert_eq!(e.len(), 1);
            assert_eq!(e[0].code, "holder_unsupported");
            assert_eq!(e[0].path, format!("{root}{at}"));
        }
    }
    assert_eq!(
        messages,
        [
            "`/others/0/t`, within the member `t` of `other::Sheet`, is a value of `type_table()`, which a field of `subtype()` or `dyn()` of a type declared in Rust does not hold."
        ]
    );
}

#[path = "baseline/mod.rs"]
mod baseline;

/// The declarations of `Axis` with `other::Sheet`, a subtype of `Range` that
/// holds a table, a matrix, and a sparse matrix.
fn sheet_types() -> DocumentSet {
    let TypeDef::Struct(parent) = Range::type_def() else {
        panic!("a struct")
    };
    let mut sheet: StructDef = common::from_value(json!({
        "name": "Sheet",
        "version": 1,
        "fields": [
            {"name": "t", "type": {"kind": "table", "columns": [{"name": "x", "type": {"kind": "double"}}]}},
            {"name": "m", "type": {"kind": "matrix", "element": {"kind": "double"}}},
            {"name": "s", "type": {"kind": "sparse_matrix", "element": {"kind": "double"}}},
        ],
    }), &rtemis_r8::rules::NoLookup)
    .unwrap();
    rtemis_r8::ir::extend(&mut sheet, &Range::qualified_name(), &parent, &[]).unwrap();
    let mut set = types::<Axis>();
    set.put_type(&Name::new("other").unwrap(), TypeDef::Struct(sheet));
    set
}

fn sheet_text(shape: &str) -> String {
    let text = json!({
        "$type": "demo::Axis",
        "$types": {"demo::Axis": 1, "demo::Range": 1, "demo::Window": 1, "other::Sheet": 1},
        "range": {"$type": "other::Sheet", "lo": 0, "hi": 4,
            "t": {"$length": 2, "x": [1.5, 2]},
            "m": {"data": [1, 2, 3, 4], "dimnames": [["a", "b"], null], "shape": "SHAPE"},
            "s": {"data": [1.5, 3], "indices": [0, 1], "indptr": [0, 1, 2], "shape": [2, 2]}},
        "others": [],
        "named": {},
    })
    .to_string();
    text.replace("\"SHAPE\"", shape)
}

#[test]
fn the_baseline_holds() {
    let mut b = baseline::Baseline::new("derive_open");
    let axis_types = types::<Axis>();
    b.read::<Axis>("axis", &axis_text(), Some(&axis_types));
    b.read::<Axis>("axis without its types", &axis_text(), None);
    b.read::<Axis>(
        "axis without declarations",
        &axis_text(),
        Some(&DocumentSet::default()),
    );
    let x = Axis::from_document_in(&axis_text(), &axis_types).unwrap();
    b.write("axis written without its types", &x, None);
    let narrow = Axis {
        range: x.range.with_range(Range { lo: 2.0, hi: 2.5 }),
        ..x.clone()
    };
    b.write("axis narrow", &narrow, Some(&axis_types));
    let mut changed = types::<Axis>();
    let TypeDef::Struct(mut range) = Range::type_def() else {
        panic!("a struct")
    };
    range.rules.clear();
    changed.put_type(&Name::new("demo").unwrap(), TypeDef::Struct(range));
    b.write("axis under a changed declaration", &x, Some(&changed));
    let window = Window {
        base: Range { lo: 1.0, hi: 2.0 },
        label: "w".into(),
    };
    let made = Axis {
        range: SubtypeOf::new(&window).unwrap(),
        inset: None,
        others: vec![SubtypeOf::new(&window.base).unwrap()],
        named: BTreeMap::new(),
    };
    b.write("axis made in rust", &made, Some(&axis_types));
    let nan = SubtypeOf::<Range>::new(&Range {
        lo: f64::NAN,
        hi: 1.0,
    });
    b.case(
        "holder of nan",
        format!("  {:?}", nan.map(|h| h.type_name().to_string())),
    );
    let sheets = sheet_types();
    b.read::<Axis>("sheet", &sheet_text("[2, 2]"), Some(&sheets));
    b.read::<Axis>(
        "sheet shape of doubles",
        &sheet_text("[2.0, 2.0]"),
        Some(&sheets),
    );
    let drawings = drawing_types();
    let drawing = json!({
        "$type": "demo::Drawing",
        "$types": {"demo::Drawing": 1, "demo::Range": 1, "demo::Window": 1, "other::Pane": 3},
        "shape": {"$type": "demo::Range", "lo": 0, "hi": 1},
        "models": [
            {"algorithm": "WIN", "lo": 0, "hi": 1, "label": "a"},
            {"algorithm": "other::Pane", "lo": 0, "hi": 1, "label": "b", "number": 1},
        ],
    })
    .to_string();
    b.read::<Drawing>("drawing", &drawing, Some(&drawings));
    b.read::<Drawing>(
        "drawing of an unknown tag",
        &drawing.replace("\"WIN\"", "\"NONE\""),
        Some(&drawings),
    );
    let colored = Drawing {
        shape: ImplementorOf::new(&Color::Blue).unwrap(),
        models: vec![],
    };
    b.write("drawing of a unit variant", &colored, Some(&drawings));
    let inner = Drawing {
        shape: ImplementorOf::new(&Drawing {
            shape: ImplementorOf::new(&Color::Red).unwrap(),
            models: vec![],
        })
        .unwrap(),
        models: vec![],
    };
    b.write(
        "drawing of a type that implements no trait",
        &inner,
        Some(&drawings),
    );
    b.check();
}

//! The cases of the cost of a derived type's documents. A case holds a value,
//! its document, and its declarations; it writes and reads the document with
//! the declarations checked on each call (`to_document_in()`,
//! `from_document_in()`) and checked once (`check_in()`).
//! `rtemis_r8_api::Buffer<f64>` is measured through R, which resolves the data
//! symbols of `rtemis-r8-api`, such as `R_NilValue`, when it loads the code.
//! spec: R8/cleanup/log/design-2026-12-20-encode.md, "The oracle", item 7

use std::sync::Arc;

use rtemis_r8::R8;
use rtemis_r8::compiled::Snapshot;
use rtemis_r8::derive::{Bytes, Encode, R8 as Derived, SubtypeOf};
use rtemis_r8::ir::{FieldType, Mirrored, StructDef, TypeDef};
use rtemis_r8::name::Name;
use rtemis_r8::rules::{DocumentSet, NoLookup};
use serde_json::{Value, json};

#[derive(R8, Clone)]
#[r8(namespace = "bench", version = 1)]
pub struct Doubles {
    pub x: Vec<f64>,
}

#[derive(R8, Clone)]
#[r8(namespace = "bench", version = 1)]
pub struct Raw {
    pub x: Bytes,
}

#[derive(R8, Clone)]
#[r8(namespace = "bench", version = 1)]
pub struct Texts {
    pub x: Vec<String>,
}

#[derive(R8, Clone, PartialEq, Debug)]
#[r8(namespace = "bench", version = 1, extensible)]
pub struct Base {
    pub id: i32,
}

#[derive(R8, Clone)]
#[r8(namespace = "bench", version = 1)]
pub struct Held {
    pub x: SubtypeOf<Base>,
}

#[derive(R8, Clone)]
#[r8(namespace = "bench", version = 1)]
pub struct Many {
    pub x: Vec<SubtypeOf<Base>>,
}

#[derive(R8, Clone)]
#[r8(namespace = "bench", version = 1)]
pub struct Node {
    pub v: f64,
    pub inner: Option<Box<Node>>,
}

impl Encode for Box<Node> {
    fn field_type() -> FieldType {
        Node::field_type()
    }
    fn encode(&self) -> Result<Value, String> {
        self.as_ref().encode()
    }
    fn decode(v: &Value) -> Result<Self, String> {
        Node::decode(v).map(Box::new)
    }
    fn to_literal(&self) -> Result<rtemis_r8::ir::Literal, String> {
        self.as_ref().to_literal()
    }
    fn from_literal(l: &rtemis_r8::ir::Literal) -> Result<Self, String> {
        Node::from_literal(l).map(Box::new)
    }
    fn register(set: &mut rtemis_r8::rules::DocumentSet) {
        Node::register(set);
    }
}

/// One case: its name, and its write and read with the declarations checked
/// on each call (`each`) and once (`once`).
pub struct Case {
    pub name: String,
    pub write_each: Box<dyn Fn()>,
    pub read_each: Box<dyn Fn()>,
    pub write_once: Box<dyn Fn()>,
    pub read_once: Box<dyn Fn()>,
}

fn case<T: Derived + 'static>(name: &str, value: T, types: DocumentSet) -> Case {
    let types: &'static DocumentSet = Box::leak(Box::new(types));
    let snapshot: &'static Snapshot = Box::leak(Box::new(Snapshot::new(Arc::new(types.clone()))));
    let text: &'static str = Box::leak(
        value
            .to_document_in(types)
            .expect("the case writes")
            .into_boxed_str(),
    );
    let value: &'static T = Box::leak(Box::new(value));
    let checked: &'static _ = Box::leak(Box::new(
        T::check_in(snapshot).expect("the declarations hold the type"),
    ));
    Case {
        name: name.to_string(),
        write_each: Box::new(move || {
            std::hint::black_box(value.to_document_in(types).unwrap());
        }),
        read_each: Box::new(move || {
            std::hint::black_box(T::from_document_in(text, types).unwrap());
        }),
        write_once: Box::new(move || {
            std::hint::black_box(checked.to_document(value).unwrap());
        }),
        read_once: Box::new(move || {
            std::hint::black_box(checked.from_document(text).unwrap());
        }),
    }
}

/// The declarations of `T` with `other::<child>`, a struct that extends
/// `bench::Base` with `fields`.
fn with_child<T: Derived>(child: &str, fields: Value) -> DocumentSet {
    let TypeDef::Struct(parent) = Base::type_def() else {
        panic!("a struct")
    };
    let form =
        serde_json::from_value(json!({"name": child, "version": 1, "fields": fields})).unwrap();
    let mut def = StructDef::from_form(form, &NoLookup).unwrap();
    rtemis_r8::ir::extend(&mut def, &Base::qualified_name(), &parent, &[]).unwrap();
    let mut set = T::declarations();
    set.put_type(&Name::new("other").unwrap(), TypeDef::Struct(def));
    set
}

/// A value of `T` read from the document of members `x`, held values of
/// `other::<child>`.
fn read<T: Derived>(child: &str, x: Value, types: &DocumentSet) -> T {
    let text = json!({
        "$type": T::NAME,
        "$types": {T::NAME: 1, "bench::Base": 1, format!("other::{child}"): 1},
        "x": x,
    });
    T::from_document_in(&text.to_string(), types).unwrap()
}

/// Every case, in the order of the design's item 7.
pub fn all() -> Vec<Case> {
    let n = 1_000_000;
    let doubles: Vec<f64> = (0..n).map(|i| i as f64 * 0.5).collect();
    let mut out = vec![
        case(
            "vec_f64_1e6",
            Doubles { x: doubles.clone() },
            Doubles::declarations(),
        ),
        case(
            "bytes_1e7",
            Raw {
                x: Bytes((0..10_000_000).map(|i| i as u8).collect()),
            },
            Raw::declarations(),
        ),
        case(
            "text_1e6",
            Texts {
                x: (0..n).map(|i| format!("t{}", i % 1000)).collect(),
            },
            Texts::declarations(),
        ),
    ];
    let grid = with_child::<Held>(
        "Grid",
        json!([{"name": "m", "type": {"kind": "matrix", "element": {"kind": "double"}}}]),
    );
    let m = json!({"$type": "other::Grid", "id": 1, "m": {"data": doubles, "shape": [1000, 1000]}});
    out.push(case("matrix_1e6", read::<Held>("Grid", m, &grid), grid));
    for width in [500, 5_000] {
        let fields: Vec<Value> = (0..width)
            .map(|i| json!({"name": format!("f{i}"), "type": {"kind": "double"}}))
            .collect();
        let types = with_child::<Held>("Wide", Value::Array(fields));
        let mut x = serde_json::Map::new();
        x.insert("$type".into(), json!("other::Wide"));
        x.insert("id".into(), json!(1));
        for i in 0..width {
            x.insert(format!("f{i}"), json!(i as f64 + 0.5));
        }
        out.push(case(
            &format!("record_{width}"),
            read::<Held>("Wide", Value::Object(x), &types),
            types,
        ));
    }
    let mut node = Node {
        v: 0.5,
        inner: None,
    };
    for _ in 1..64 {
        node = Node {
            v: 0.5,
            inner: Some(Box::new(node)),
        };
    }
    out.push(case("node_depth_64", node, Node::declarations()));
    let types = with_child::<Many>(
        "Pane",
        json!([{"name": "label", "type": {"kind": "character"}}, {"name": "w", "type": {"kind": "double"}}]),
    );
    let held: Vec<Value> = (0..10_000)
        .map(|i| json!({"$type": "other::Pane", "id": i, "label": "p", "w": 1.5}))
        .collect();
    out.push(case(
        "holders_1e4",
        read::<Many>("Pane", Value::Array(held), &types),
        types,
    ));
    out
}

use super::*;
use crate::ir::IrDocument;
use crate::rules::{DocumentSet, NoLookup};

/// The documents `docs`, each the members of one namespace.
fn set(docs: &[(&str, &str)]) -> DocumentSet {
    let mut set = DocumentSet::default();
    for (ns, members) in docs {
        let text = format!(r#"{{"$ir": 1, "namespace": "{ns}", {members}}}"#);
        let doc = IrDocument::from_json(&text, &NoLookup).unwrap();
        let ns = Name::new(*ns).unwrap();
        for t in doc.types {
            let _ = set.put_type(&ns, t);
        }
        for t in doc.traits {
            let _ = set.put_trait(&ns, t);
        }
        for f in doc.functions {
            let _ = set.put_function(&ns, f);
        }
    }
    set
}

/// The workflow of the parameters `params` and the steps `steps`.
fn workflow(params: &str, steps: &str) -> WorkflowDef {
    let text = format!(
        r#"{{"$ir": 1, "namespace": "p", "workflows": [
            {{"name": "w", "params": [{params}], "steps": [{steps}]}}]}}"#
    );
    let mut doc = IrDocument::from_json(&text, &NoLookup).unwrap();
    doc.workflows.remove(0)
}

fn call(kind: &str, name: &str, args: &str) -> String {
    format!(
        r#"{{"name": "s", "value": {{"kind": "call",
            "callee": {{"kind": "{kind}", "name": "{name}"}}, "args": [{args}]}}}}"#
    )
}

fn r_of(ns: &Name) -> Provider {
    Provider {
        host: Name::new("r").unwrap(),
        package: Some(ns.as_str().into()),
    }
}

fn walk(w: &WorkflowDef, docs: &DocumentSet) -> Vec<Reached> {
    reached(w, docs, &r_of)
}

/// The kind and the name of each entry, with `?` where no digest is held.
fn names(reached: &[Reached]) -> Vec<String> {
    (reached.iter())
        .map(|r| {
            let gone = if r.digest.is_none() { "?" } else { "" };
            format!("{:?} {}{gone}", r.kind, r.name)
        })
        .collect()
}

fn named(name: &str) -> String {
    format!(r#"{{"kind": "named", "name": "{name}"}}"#)
}

fn structure(name: &str, field: &str) -> String {
    format!(
        r#"{{"kind": "struct", "name": "{name}", "version": 1,
            "fields": [{{"name": "a", "type": {field}}}]}}"#
    )
}

fn function(name: &str, ty: &str) -> String {
    format!(
        r#"{{"name": "{name}", "version": 1, "params": [{{"name": "x", "type": {ty}}}],
            "return_type": {{"kind": "double"}}}}"#
    )
}

const DOUBLE: &str = r#"{"kind": "double"}"#;

fn changed_names<'a>(held: &'a [Reached], current: &[Reached]) -> Vec<&'a QualifiedName> {
    changed(held, current)
        .into_iter()
        .map(|r| &r.name)
        .collect()
}

/// Types come first, then functions, then generics, each in the order of the
/// bytes of the names, whatever the order of the steps and of the declarations.
#[test]
fn what_a_workflow_reaches_has_one_order() {
    let types = [structure("b", DOUBLE), structure("B", DOUBLE)];
    let functions = [function("z", &named("p::b")), function("a", DOUBLE)];
    let generic = r#""traits": [{"name": "g", "generic": true,
        "methods": [{"name": "g", "params": ["x"]}]}]"#;
    let docs = |types: &[String], functions: &[String]| {
        let members = format!(
            r#""types": [{}], "functions": [{}], {generic}"#,
            types.join(","),
            functions.join(",")
        );
        set(&[("p", &members)])
    };
    let param = format!(r#"{{"name": "x", "type": {}}}"#, named("p::B"));
    let steps = [
        call("generic", "p::g", ""),
        call("function", "p::z", ""),
        call("function", "p::a", ""),
    ];
    let one = walk(
        &workflow(&param, &steps.join(",")),
        &docs(&types, &functions),
    );
    assert_eq!(
        names(&one),
        [
            "Type p::B",
            "Type p::b",
            "Function p::a",
            "Function p::z",
            "Generic p::g"
        ]
    );
    let turned = |x: &[String]| x.iter().rev().cloned().collect::<Vec<_>>();
    let other = walk(
        &workflow(&param, &turned(&steps).join(",")),
        &docs(&turned(&types), &turned(&functions)),
    );
    assert_eq!(one, other);
}

/// The walk ends at a type that holds itself, and at two types that hold each
/// other, which a function's type names.
#[test]
fn a_cycle_ends() {
    let option = |name: &str| format!(r#"{{"kind": "option", "inner": {}}}"#, named(name));
    let types = [
        structure("Itself", &option("p::Itself")),
        structure("One", &option("p::Two")),
        structure("Two", &option("p::One")),
    ];
    let functions = [
        function("f", &named("p::Itself")),
        function("g", &named("p::One")),
    ];
    let members = format!(
        r#""types": [{}], "functions": [{}]"#,
        types.join(","),
        functions.join(",")
    );
    let docs = set(&[("p", &members)]);
    let w = workflow("", &call("function", "p::f", ""));
    assert_eq!(names(&walk(&w, &docs)), ["Type p::Itself", "Function p::f"]);
    let w = workflow("", &call("function", "p::g", ""));
    assert_eq!(
        names(&walk(&w, &docs)),
        ["Type p::One", "Type p::Two", "Function p::g"]
    );
}

/// The functions that an expression calls, the function given to a parameter,
/// and the types of a constant and of a question are reached, and a name that
/// is not declared is listed without a digest.
#[test]
fn every_part_of_a_step_is_reached() {
    let docs = set(&[("q", &format!(r#""types": [{}]"#, structure("T", DOUBLE)))]);
    let args = r#"
        {"name": "a", "value": {"kind": "function", "name": "q::given"}},
        {"name": "b", "value": {"kind": "named", "args": [
            {"name": "c", "value": {"kind": "constant", "constant":
                {"kind": "type", "type": {"kind": "named", "name": "q::T"}}}}]}},
        {"name": "d", "value": {"kind": "constant", "constant": {"kind": "list", "items": [
            {"name": "e", "constant": {"kind": "calc",
                "expr": {"call": ["q::inside", {"val": ["x"]}, "x"]}}}]}}}"#;
    let ask = r#"{"name": "t", "value": {"kind": "if", "condition": {"val": ["x"]},
        "then": {"kind": "question", "type": {"kind": "named", "name": "q::Asked"}}}}"#;
    let steps = format!("{},{ask}", call("struct", "q::Made", args));
    assert_eq!(
        names(&walk(&workflow("", &steps), &docs)),
        [
            "Type q::Asked?",
            "Type q::Made?",
            "Type q::T",
            "Function q::given?",
            "Function q::inside?"
        ]
    );
}

/// The hash changes with a declaration that the workflow reaches, and stays
/// where its provider alone differs.
#[test]
fn the_hash_reads_what_is_reached_and_not_who_provides_it() {
    let docs = |field: &str| {
        let f = function("f", &named("p::T"));
        let t = structure("T", field);
        set(&[("p", &format!(r#""types": [{t}], "functions": [{f}]"#))])
    };
    let mut w = workflow("", &call("function", "p::f", ""));
    let digest = workflow_digest(&w);
    let empty = workflow_hash(&w);
    w.reached = walk(&w, &docs(DOUBLE));
    let hash = workflow_hash(&w);
    assert_ne!(hash, empty);
    assert_eq!(workflow_digest(&w), digest);
    let mut elsewhere = w.clone();
    for r in &mut elsewhere.reached {
        r.provider = Provider {
            host: Name::new("python").unwrap(),
            package: None,
        };
    }
    assert_eq!(workflow_hash(&elsewhere), hash);
    // The type changes and the function that names it does not.
    let after = walk(&w, &docs(r#"{"kind": "integer"}"#));
    let t = QualifiedName::parse("p::T").unwrap();
    assert_eq!(changed_names(&w.reached, &after), [&t]);
    w.reached = after;
    assert_ne!(workflow_hash(&w), hash);
}

/// The preimage is the bytes that the module states.
#[test]
fn the_preimage_of_the_hash_is_as_stated() {
    let mut w = workflow("", &call("function", "p::f", ""));
    w.reached = walk(&w, &set(&[]));
    let mut bytes = b"R8WH".to_vec();
    bytes.extend_from_slice(&workflow_digest(&w).0);
    let head = bytes.len();
    let preimage = workflow_hash_preimage(&w);
    assert_eq!(preimage[..head], bytes);
    let mut rest = Form::new(b"R8WH", Strip::Declaration);
    rest.seq(&[()], |f, ()| {
        f.u8(1);
        f.qn(&QualifiedName::parse("p::f").unwrap());
        f.u8(0);
    });
    assert_eq!(preimage[head..], rest.into_bytes()[4..]);
}

/// The digest of a generic reads its own method, and no other of the trait.
#[test]
fn another_method_of_a_trait_changes_no_generic() {
    let docs = |other: &str| {
        let members = format!(
            r#""traits": [{{"name": "T", "methods": [
                {{"name": "m", "params": ["x"]}}, {{"name": "{other}", "params": ["x"]}}]}}]"#
        );
        set(&[("p", &members)])
    };
    let w = workflow("", &call("generic", "p::m", ""));
    let one = walk(&w, &docs("n"));
    assert_eq!(names(&one), ["Generic p::m"]);
    assert_eq!(one, walk(&w, &docs("o")));
}

/// A trait that a type names by `type_dyn()` is reached, inside a vector and an
/// option too, with its supertraits and what its fields and its methods name,
/// and a cycle of a trait and a type ends.
#[test]
fn a_trait_of_a_type_is_reached() {
    let dynamic = |t: &str| format!(r#"{{"kind": "dyn", "trait": "{t}"}}"#);
    let inside = format!(r#"{{"kind": "option", "inner": {}}}"#, dynamic("p::Tr"));
    let vector = format!(r#"{{"kind": "vec", "element": {}}}"#, dynamic("p::Other"));
    let docs = |extra: &str| {
        let members = format!(
            r#""types": [{}, {}], "functions": [{}], "traits": [
                {{"name": "Super", "methods": [{{"name": "s", "params": ["x"]}}]}},
                {{"name": "Other", "methods": [{{"name": "o", "params": ["x"{extra}]}}]}},
                {{"name": "Tr", "supertraits": ["p::Super"],
                  "required_fields": [{{"name": "a", "type": {}}}],
                  "methods": [{{"name": "m", "params": ["x"], "return_type": {}}}]}}]"#,
            structure("Field", DOUBLE),
            structure("Result", &vector),
            function("f", &inside),
            named("p::Field"),
            named("p::Result")
        );
        set(&[("p", &members)])
    };
    let w = workflow("", &call("function", "p::f", ""));
    let one = walk(&w, &docs(""));
    assert_eq!(
        names(&one),
        [
            "Type p::Field",
            "Type p::Result",
            "Function p::f",
            "Trait p::Other",
            "Trait p::Super",
            "Trait p::Tr"
        ]
    );
    let other = QualifiedName::parse("p::Other").unwrap();
    assert_eq!(changed_names(&one, &walk(&w, &docs(r#", "y""#))), [&other]);
}

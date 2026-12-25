use serde_json::json;

use super::*;
use crate::ir::json::test_support::from_value;
use crate::rules::{DocumentSet, NoLookup};

fn type_def(v: serde_json::Value) -> TypeDef {
    from_value(v, &NoLookup).unwrap()
}

fn function(v: serde_json::Value) -> FunctionDef {
    from_value(v, &NoLookup).unwrap()
}

fn set(doc: serde_json::Value) -> DocumentSet {
    DocumentSet::from_json(&[doc.to_string()], &NoLookup).unwrap()
}

fn q(s: &str) -> QualifiedName {
    QualifiedName::parse(s).unwrap()
}

/// The bytes of the form's string: its length as a `u64`, then its bytes.
fn s(text: &str) -> Vec<u8> {
    let mut out = (text.len() as u64).to_le_bytes().to_vec();
    out.extend_from_slice(text.as_bytes());
    out
}

#[test]
fn a_digest_writes_and_reads_as_sha256_and_its_hex() {
    let d = Digest::of(b"abc");
    let text = d.to_string();
    assert_eq!(
        text,
        "sha256:ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
    );
    assert_eq!(Digest::parse(&text), Some(d));
    assert_eq!(
        Digest::parse(&text.to_uppercase().replace("SHA256", "sha256")),
        None
    );
    assert_eq!(Digest::parse(&text[..text.len() - 2]), None);
    assert_eq!(Digest::parse(text.trim_start_matches("sha256:")), None);
    // A pair that `u8::from_str_radix` reads, a sign and a digit, is no digit.
    let signed = format!("sha256:+a{}", &text["sha256:".len() + 2..]);
    assert_eq!(signed.len(), text.len());
    assert_eq!(Digest::parse(&signed), None);
    let spaced = format!("sha256: a{}", &text["sha256:".len() + 2..]);
    assert_eq!(Digest::parse(&spaced), None);
    assert_eq!(hex(&[0, 15, 255]), "000fff");
}

#[test]
fn the_form_of_a_struct_is_its_tagged_bytes() {
    let def = type_def(json!({
        "kind": "struct", "name": "P", "version": 2, "description": "a point",
        "fields": [{"name": "x", "type": {"kind": "integer", "min": 0}, "description": "x"}],
        "rules": [{"invariant": {"<": [{"val": ["x"]}, {"$integer": 10}]}, "id": "X_MAX"}]
    }));
    let mut want = b"R8TD".to_vec();
    want.push(1);
    want.extend(s("P"));
    want.extend(2u32.to_le_bytes());
    want.extend(1u64.to_le_bytes());
    // The field: its name, its type (an integer with `min`), no default, not
    // sensitive, no unit, no policy of resolution.
    want.extend(s("x"));
    want.extend([2, 1]);
    want.extend(0i32.to_le_bytes());
    want.extend([0, 0, 0]);
    want.extend([0, 0, 0, 0]);
    // The rule: `x < 10`, an operation of a path and an integer, no `when`,
    // its ID, no description.
    want.extend(1u64.to_le_bytes());
    want.push(7);
    want.extend(s("<"));
    want.extend(2u64.to_le_bytes());
    want.push(6);
    want.extend(1u64.to_le_bytes());
    want.extend(s("x"));
    want.push(2);
    want.extend(10i32.to_le_bytes());
    want.push(0);
    want.push(1);
    want.extend(s("X_MAX"));
    want.push(0);
    assert_eq!(own_preimage(&def, Strip::Declaration), want);
}

#[test]
fn the_declaration_hash_is_of_the_reached_set() {
    let docs = set(json!({
        "$ir": 1, "namespace": "p",
        "types": [
            {"kind": "struct", "name": "A", "version": 1, "fields": [
                {"name": "b", "type": {"kind": "named", "name": "p::B"}},
                {"name": "c", "type": {"kind": "named", "name": "q::C"}}
            ]},
            {"kind": "struct", "name": "B", "version": 1, "fields": [{"name": "x", "type": {"kind": "logical"}}]}
        ]
    }));
    let b = docs.find(&q("p::B")).unwrap();
    let a = docs.find(&q("p::A")).unwrap();
    let mut want = b"R8DH".to_vec();
    want.extend(3u64.to_le_bytes());
    for (name, def) in [("p::A", Some(a)), ("p::B", Some(b)), ("q::C", None)] {
        want.extend(s(name));
        match def {
            Some(d) => {
                want.push(1);
                want.extend(own_digest(d, Strip::Declaration).bytes());
            }
            None => want.push(0),
        }
    }
    assert_eq!(
        declaration_preimage(&q("p::A"), &docs, Strip::Declaration),
        want
    );
    assert_eq!(declaration_hash(&q("p::A"), &docs), Digest::of(&want));
    // `B` reaches itself alone.
    let mut alone = b"R8DH".to_vec();
    alone.extend(1u64.to_le_bytes());
    alone.extend(s("p::B"));
    alone.push(1);
    alone.extend(own_digest(b, Strip::Declaration).bytes());
    assert_eq!(declaration_hash(&q("p::B"), &docs), Digest::of(&alone));
}

#[test]
fn descriptions_extensions_and_extends_leave_the_hash_unchanged() {
    let plain = type_def(json!({
        "kind": "struct", "name": "P", "version": 1,
        "fields": [{"name": "x", "type": {"kind": "double"}}]
    }));
    let described = type_def(json!({
        "kind": "struct", "name": "P", "version": 1, "description": "a point",
        "extensions": {"lab:unit": "cm"},
        "fields": [{"name": "x", "type": {"kind": "double"}, "description": "x",
                    "extensions": {"lab:shown": true}}]
    }));
    assert_ne!(plain, described);
    assert!(same_declaration(&plain, &described));
    assert_eq!(
        own_digest(&plain, Strip::Declaration),
        own_digest(&described, Strip::Declaration)
    );
}

#[test]
fn the_kind_of_a_constant_is_part_of_a_rules_identity() {
    let rule = |c: serde_json::Value| -> RuleDef {
        serde_json::from_value(json!({"invariant": {"<": [{"val": ["a"]}, c]}})).unwrap()
    };
    let (integer, double) = (rule(json!({"$integer": 10})), rule(json!(10)));
    assert!(!integer.same_condition(&double));
    assert!(!integer.same_rule(&double));
    assert_ne!(rule_digest(&integer), rule_digest(&double));
    assert_ne!(requirement_digest(&integer), requirement_digest(&double));
    let with = |c: serde_json::Value| {
        type_def(json!({
            "kind": "struct", "name": "P", "version": 1,
            "fields": [{"name": "a", "type": {"kind": "double"}}],
            "rules": [{"invariant": {"<": [{"val": ["a"]}, c]}}]
        }))
    };
    let integer = with(json!({"$integer": 10}));
    assert!(!same_declaration(&integer, &with(json!(10))));
    assert_ne!(
        own_digest(&integer, Strip::Declaration),
        own_digest(&with(json!(10)), Strip::Declaration)
    );
    // `10`, `10.0`, and `1e1` are one double, and `{"$integer": 10.0}` the
    // integer.
    assert!(same_declaration(&with(json!(10)), &with(json!(10.0))));
    assert!(same_declaration(&with(json!(10)), &with(json!(1e1))));
    assert!(same_declaration(&integer, &with(json!({"$integer": 10.0}))));
}

#[test]
fn a_rules_requirement_excludes_its_id_and_description() {
    let rule = |id: Option<&str>, d: Option<&str>| -> RuleDef {
        let mut r = json!({"invariant": {"<": [{"val": ["a"]}, 1]}});
        if let Some(id) = id {
            r["id"] = json!(id);
        }
        if let Some(d) = d {
            r["description"] = json!(d);
        }
        serde_json::from_value(r).unwrap()
    };
    let (a, b) = (rule(Some("A"), None), rule(None, Some("a is small")));
    assert_eq!(requirement_digest(&a), requirement_digest(&b));
    assert_ne!(rule_digest(&a), rule_digest(&b));
    assert!(a.same_condition(&b) && !a.same_rule(&b));
}

#[test]
fn the_value_declaration_hash_excludes_defaults_sensitive_and_rule_ids() {
    let doc = |default: serde_json::Value, sensitive: bool, id: &str| {
        set(json!({
            "$ir": 1, "namespace": "p",
            "types": [{"kind": "struct", "name": "P", "version": 1,
                "fields": [{"name": "x", "type": {"kind": "double"}, "default": default,
                            "sensitive": sensitive}],
                "rules": [{"invariant": {">": [{"val": ["x"]}, 0.0]}, "id": id}]}]
        }))
    };
    let (a, b) = (doc(json!(1.0), false, "A"), doc(json!(2.0), true, "B"));
    let p = q("p::P");
    assert_eq!(
        value_declaration_hash(&p, &a),
        value_declaration_hash(&p, &b)
    );
    assert_ne!(declaration_hash(&p, &a), declaration_hash(&p, &b));
    assert_ne!(declaration_hash(&p, &a), value_declaration_hash(&p, &a));
}

#[test]
fn a_negative_zero_bound_and_default_are_zero_in_the_identity() {
    let bound = |min: f64| {
        type_def(json!({"kind": "struct", "name": "P", "version": 1,
            "fields": [{"name": "x", "type": {"kind": "double", "min": min}}]}))
    };
    assert_eq!(bound(-0.0), bound(0.0));
    assert_eq!(
        own_digest(&bound(-0.0), Strip::Declaration),
        own_digest(&bound(0.0), Strip::Declaration)
    );
    // The literal keeps the sign, and the identity reads it as zero, at
    // every depth of the default.
    let default = |d: serde_json::Value| {
        type_def(json!({"kind": "struct", "name": "P", "version": 1,
            "fields": [{"name": "x", "type": {"kind": "vec", "element": {"kind": "double"}},
                "default": d}]}))
    };
    let (negative, positive) = (default(json!([1.5, -0.0])), default(json!([1.5, 0.0])));
    assert_ne!(negative, positive);
    assert!(same_declaration(&negative, &positive));
    for strip in [Strip::Declaration, Strip::Value] {
        assert_eq!(own_digest(&negative, strip), own_digest(&positive, strip));
    }
    assert!(!same_declaration(&negative, &default(json!([1.5, 1.0]))));
}

#[test]
fn a_function_hash_excludes_descriptions_and_reads_its_types() {
    let f = |d: &str| {
        function(json!({"name": "f", "description": d, "params": [
            {"name": "x", "type": {"kind": "named", "name": "p::P"}, "description": d},
            {"name": "y", "description": d}
        ]}))
    };
    let docs = set(json!({"$ir": 1, "namespace": "p", "types": [
        {"kind": "struct", "name": "P", "version": 1,
         "fields": [{"name": "a", "type": {"kind": "logical"}}]}
    ]}));
    assert_eq!(function_hash(&f("a"), &docs), function_hash(&f("b"), &docs));
    let bare = function(json!({"name": "f", "params": [
        {"name": "x", "type": {"kind": "named", "name": "p::P"}}, "y"
    ]}));
    assert_eq!(function_hash(&f("a"), &docs), function_hash(&bare, &docs));
    assert_ne!(function_hash(&bare, &docs), function_hash(&bare, &NoLookup));
}

/// The own digest of a function that sets each kind of member. An installed
/// package holds the digests of its functions, so a change of this value
/// refuses every call of them: it belongs to a new minor version.
#[test]
fn a_functions_own_digest_is_pinned() {
    let f = function(
        json!({"name": "f", "version": 2, "positional": 1, "params": [
        {"name": "x", "type": {"kind": "vec", "element": {"kind": "double", "min": 0}},
         "description": "Values."},
        {"name": "t", "type": {"kind": "table", "columns": [
            {"name": "a", "type": {"kind": "integer"}}],
            "rules": [{"invariant": {">": [{"val": ["a"]}, 0]}, "description": "Positive."}]}},
        {"name": "p", "type": {"kind": "named", "name": "p::P"}},
        {"name": "n", "type": {"kind": "integer", "max": 10}, "default": 1},
        "z"],
        "return_type": {"kind": "double"},
        "rules": [{"invariant": {">": [{"val": ["n"]}, 0]}, "id": "N", "description": "One."}],
        "ensures": [{"invariant": {">=": [{"val": [".result"]}, 0]}}]}),
    );
    assert_eq!(
        function_own_digest(&f).hex(),
        "03b3bf15864366b315dea1cf0b7fc2cceb2eb9d7f711f3ed86b5b78cc158faef"
    );
}

/// A function's own digest leaves out every description, that of a rule and
/// of a rule of a table among its types included, and the declarations of
/// the types that it names; every other member enters it.
#[test]
fn a_functions_own_digest_reads_what_a_call_reads() {
    let f = |d: &str, max: i32, id: &str| {
        let rule = json!({"invariant": {">": [{"val": ["n"]}, 0]}, "id": id, "description": d});
        let column = json!({"name": "n", "type": {"kind": "integer"}, "description": d});
        function_own_digest(&function(json!({"name": "f", "description": d, "params": [
            {"name": "n", "type": {"kind": "integer", "max": max}, "description": d},
            {"name": "t", "type": {"kind": "table", "columns": [column], "rules": [rule]}}
        ], "rules": [rule], "return_type": {"kind": "integer"}, "ensures": [rule]})))
    };
    assert_eq!(f("a", 10, "N"), f("b", 10, "N"));
    assert_ne!(f("a", 10, "N"), f("a", 100, "N"));
    assert_ne!(f("a", 10, "N"), f("a", 10, "M"));
}

/// The digest of a method's formals, which an installed package holds in its
/// generics: names, order, and defaults enter it, and nothing else does.
#[test]
fn the_digest_of_a_methods_formals_is_pinned() {
    let digest = |params: serde_json::Value, rest: serde_json::Value| {
        let mut method = json!({"name": "m", "params": params});
        let members = method.as_object_mut().unwrap();
        members.extend(rest.as_object().unwrap().clone());
        let t: TraitDef = from_value(json!({"name": "T", "methods": [method]}), &NoLookup).unwrap();
        method_formals_digest(&t.methods[0]).hex()
    };
    let k = |max: i32, default: i32| json!({"name": "k", "type": {"kind": "integer", "max": max}, "default": default});
    let x = json!({"name": "x", "dispatch": true});
    let first = digest(json!([x, k(10, 1)]), json!({}));
    assert_eq!(
        first,
        "c11824a85fd1226b1b2b855398c3b0fe271b699f0d51b750908a5c1107d4a5eb"
    );
    let typed = json!({"return_type": {"kind": "double"}, "description": "Text."});
    assert_eq!(first, digest(json!([x, k(100, 1)]), typed));
    assert_ne!(first, digest(json!([x, k(10, 2)]), json!({})));
    assert_ne!(first, digest(json!([k(10, 1), x]), json!({})));
    assert_ne!(first, digest(json!([x, k(10, 1), "z"]), json!({})));
}

/// A guarantee is part of a function's and of a trait's identity, and the
/// same expression as a rule and as a guarantee gives two hashes.
#[test]
fn the_hash_of_a_function_and_of_a_trait_reads_their_guarantees() {
    let list = json!([{"invariant": {">=": [{"val": ["x"]}, 0]}, "id": "X"}]);
    let f = |member: Option<&str>| {
        let mut f = json!({"name": "f", "params": [{"name": "x", "type": {"kind": "double"}}]});
        if let Some(m) = member {
            f[m] = list.clone();
        }
        f
    };
    let hashes = [None, Some("rules"), Some("ensures")].map(|m| {
        let t = json!({"name": "T", "methods": [f(m)]});
        (
            function_hash(&function(f(m)), &NoLookup),
            trait_hash(&from_value(t, &NoLookup).unwrap()),
        )
    });
    for (i, j) in [(0, 1), (0, 2), (1, 2)] {
        assert_ne!(hashes[i].0, hashes[j].0);
        assert_ne!(hashes[i].1, hashes[j].1);
    }
}

/// The types that a value may hold: those that its declaration names, and,
/// through a map, a vector, or an option, those of `type_dyn()` and
/// `type_subtype()`, which it does not name.
#[test]
fn a_types_reach_states_the_types_it_names_and_whether_it_holds_others() {
    use crate::ir::{EnumDef, StructDef, VariantDef};
    struct Types(Vec<TypeDef>);
    impl TypeLookup for Types {
        fn find(&self, name: &QualifiedName) -> Option<&TypeDef> {
            self.0.iter().find(|t| t.name() == &name.name)
        }
    }
    let name = |s: &str| crate::name::Name::new(s).unwrap();
    let structure = |s: &str, ty: FieldType| {
        TypeDef::Struct(StructDef {
            name: name(s),
            description: String::new(),
            version: 1,
            fields: vec![FieldDef::new(name("a"), ty)],
            extends: None,
            rules: Vec::new(),
            extensions: Default::default(),
        })
    };
    let named = |s: &str| FieldType::Named { name: q(s) };
    let map = |ty: FieldType| FieldType::BtreeMap {
        value: Box::new(FieldType::Option {
            inner: Box::new(ty),
        }),
        keys: CharacterType::default(),
    };
    let subtype = FieldType::Subtype { of: q("p::A") };
    let variant = |s: &str, kind: VariantKind| VariantDef {
        name: name(s),
        description: String::new(),
        kind,
    };
    let types = Types(vec![
        structure("A", FieldType::Logical),
        structure("B", map(named("p::A"))),
        structure("C", map(subtype.clone())),
        structure("D", named("p::C")),
        // A type that reaches itself.
        structure("E", map(named("p::E"))),
        TypeDef::Enum(EnumDef {
            name: name("F"),
            description: String::new(),
            tag: name("kind"),
            version: 1,
            variants: vec![
                variant("U", VariantKind::Unit),
                variant("N", VariantKind::Newtype { of: q("p::B") }),
                variant(
                    "S",
                    VariantKind::Struct {
                        fields: vec![FieldDef::new(
                            name("x"),
                            FieldType::Dyn { r#trait: q("p::T") },
                        )],
                        rules: Vec::new(),
                    },
                ),
            ],
            extensions: Default::default(),
        }),
    ]);
    // A field that may hold a value, of a type that it names or not.
    let r#dyn = FieldType::Dyn { r#trait: q("p::T") };
    for (ty, holds, unnamed) in [
        (FieldType::Logical, false, false),
        (map(FieldType::Logical), false, false),
        (map(named("p::A")), true, false),
        (map(subtype), true, true),
        (r#dyn, true, true),
    ] {
        let found = (ty.may_hold_value(), ty.may_hold_unnamed());
        assert_eq!(found, (holds, unnamed), "{ty:?}");
    }
    for (ty, reached, unnamed) in [
        ("p::A", vec!["p::A"], false),
        ("p::B", vec!["p::A", "p::B"], false),
        ("p::C", vec!["p::C"], true),
        ("p::D", vec!["p::C", "p::D"], true),
        ("p::E", vec!["p::E"], false),
        ("p::F", vec!["p::A", "p::B", "p::F"], true),
        // A type outside the lookup is reached by its name.
        ("p::G", vec!["p::G"], false),
    ] {
        let found = reach(&q(ty), &types);
        let names: Vec<String> = found.types.iter().map(ToString::to_string).collect();
        assert_eq!((names, found.unnamed), (own(&reached), unnamed), "{ty}");
    }

    fn own(names: &[&str]) -> Vec<String> {
        names.iter().map(ToString::to_string).collect()
    }
}

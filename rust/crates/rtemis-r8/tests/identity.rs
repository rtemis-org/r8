//! The identity of declarations against `==` over every declaration and
//! rule of the conformance corpus: two declarations of one name have equal
//! preimages exactly where they are equal once stripped, and two rules have
//! equal digests exactly where they are equal.
//! spec: R8/class-system#identity-of-declarations

use std::path::{Path, PathBuf};

use rtemis_r8::identity::{
    Strip, equal_declaration, own_preimage, requirement_digest, rule_digest, same_declaration,
};
use rtemis_r8::ir::{FieldType, RuleDef, TypeDef, VariantKind};
use rtemis_r8::rules::DocumentSet;
use serde_json::Value;

fn suites(dir: &Path, out: &mut Vec<PathBuf>) {
    for entry in std::fs::read_dir(dir).expect("conformance directory") {
        let path = entry.unwrap().path();
        if path.is_dir() {
            suites(&path, out);
        } else if path.extension().is_some_and(|e| e == "json")
            && path
                .file_name()
                .is_some_and(|n| n != "corpus.schema.json" && n != "hosts.json")
        {
            out.push(path);
        }
    }
}

/// Every declaration of the corpus, by suite.
fn declarations() -> Vec<TypeDef> {
    let dir = Path::new(env!("CARGO_MANIFEST_DIR")).join("../../../conformance");
    let mut paths = Vec::new();
    suites(&dir, &mut paths);
    paths.sort();
    let mut out = Vec::new();
    for path in paths {
        let suite: Value = serde_json::from_str(&std::fs::read_to_string(&path).unwrap()).unwrap();
        let Some(ir) = suite.get("ir") else { continue };
        let docs: Vec<&Value> = match ir {
            Value::Array(a) => a.iter().collect(),
            one => vec![one],
        };
        let texts: Vec<String> = docs.iter().map(|d| d.to_string()).collect();
        let set = DocumentSet::from_json(&texts, &rtemis_r8::rules::NoLookup).unwrap();
        for doc in set.documents() {
            out.extend(doc.types.iter().cloned());
        }
    }
    out
}

/// The rules of a declaration, those of its table columns' types included.
fn rules_of(def: &TypeDef, out: &mut Vec<RuleDef>) {
    fn of_type(t: &FieldType, out: &mut Vec<RuleDef>) {
        match t {
            FieldType::Table { columns, rules, .. } => {
                out.extend(rules.iter().cloned());
                columns.iter().for_each(|c| of_type(&c.field.ty, out));
            }
            FieldType::Option { inner } => of_type(inner, out),
            FieldType::Vec { element, .. } => of_type(element, out),
            _ => {}
        }
    }
    match def {
        TypeDef::Struct(s) => {
            out.extend(s.rules.iter().cloned());
            s.fields.iter().for_each(|f| of_type(&f.ty, out));
        }
        TypeDef::Table(t) => {
            out.extend(t.rules.iter().cloned());
            t.columns.iter().for_each(|c| of_type(&c.field.ty, out));
        }
        TypeDef::Enum(e) => {
            for v in &e.variants {
                if let VariantKind::Struct { fields, rules } = &v.kind {
                    out.extend(rules.iter().cloned());
                    fields.iter().for_each(|f| of_type(&f.ty, out));
                }
            }
        }
    }
}

#[test]
fn declarations_of_one_name_have_one_preimage_exactly_where_they_are_equal() {
    let defs = declarations();
    assert!(
        defs.len() > 100,
        "the corpus holds {} declarations",
        defs.len()
    );
    let preimages: Vec<Vec<u8>> = defs
        .iter()
        .map(|d| own_preimage(d, Strip::Declaration))
        .collect();
    let mut same = 0;
    for i in 0..defs.len() {
        for j in i + 1..defs.len() {
            if defs[i].name() != defs[j].name() {
                continue;
            }
            let equal = same_declaration(&defs[i], &defs[j]);
            assert_eq!(
                equal,
                preimages[i] == preimages[j],
                "`{}`: `same_declaration` is {equal}, and the preimages {}",
                defs[i].name(),
                if equal { "differ" } else { "agree" }
            );
            same += usize::from(equal);
        }
    }
    assert!(same > 10, "{same} pairs of equal declarations");
}

#[test]
fn rules_have_one_digest_exactly_where_they_are_equal() {
    let mut rules = Vec::new();
    for def in declarations() {
        rules_of(&def, &mut rules);
    }
    assert!(rules.len() > 50, "the corpus holds {} rules", rules.len());
    let digests: Vec<_> = rules.iter().map(rule_digest).collect();
    let requirements: Vec<_> = rules.iter().map(requirement_digest).collect();
    let (mut same, mut same_condition) = (0, 0);
    for i in 0..rules.len() {
        for j in i + 1..rules.len() {
            let (a, b) = (&rules[i], &rules[j]);
            assert_eq!(a.same_rule(b), digests[i] == digests[j], "{a:?} and {b:?}");
            assert_eq!(
                a.same_condition(b),
                requirements[i] == requirements[j],
                "{a:?} and {b:?}"
            );
            same += usize::from(a.same_rule(b));
            same_condition += usize::from(a.same_condition(b) && !a.same_rule(b));
        }
    }
    assert!(same > 10, "{same} pairs of equal rules");
    assert!(
        same_condition > 0,
        "no pair of rules of one condition and another ID or description"
    );
}

/// A default of `-0` and one of `0` make one declaration under
/// `equal_declaration`, as under `same_declaration`; a description that
/// differs makes two under `equal_declaration` alone.
#[test]
fn equal_declaration_clears_the_sign_of_a_zero_default_alone() {
    let def = |default: &str, description: &str| -> TypeDef {
        let text = format!(
            r#"{{"$ir": 1, "namespace": "z", "types": [{{"kind": "struct", "name": "Zero", "description": "", "version": 1, "fields": [{{"name": "x", "type": {{"kind": "double"}}, "default": {default}, "description": "{description}"}}]}}]}}"#
        );
        let set = DocumentSet::from_json(&[text], &rtemis_r8::rules::NoLookup).unwrap();
        set.documents()[0].types[0].clone()
    };
    let (negative, positive) = (def("-0.0", ""), def("0", ""));
    assert_ne!(negative, positive);
    assert!(equal_declaration(&negative, &positive));
    assert!(same_declaration(&negative, &positive));
    let described = def("0", "A zero.");
    assert!(!equal_declaration(&positive, &described));
    assert!(same_declaration(&positive, &described));
}

//! The values of `sensitive` fields and columns, withheld from every problem
//! that finds one: in a struct's field, in a table's column, and in a value
//! that a host checks alone under `Options::sensitive`.

mod common;

use rtemis_r8::access::Json;
use rtemis_r8::diagnostic::problems::{Context, Item, NoObjects, Site, record};
use rtemis_r8::ir::notation::{column_notation, notation};
use rtemis_r8::ir::{
    FieldDef, FieldType, IrDocument, Literal, LiteralRef, Logic, RuleDef, TypeDef, check_document,
};
use rtemis_r8::name::{Name, QualifiedName};
use rtemis_r8::problem::{Lit, Problem, RSyntax, Segment, ValuesHidden};
use rtemis_r8::report::{Texts, check_rules, check_table};
use rtemis_r8::rules::key_cells::group_shown;
use rtemis_r8::rules::{NoLookup, Shown, evaluate_computed_access};
use rtemis_r8::table::part::withhold_own_levels;
use rtemis_r8::validate::{
    Options, RuleCache, ValueError, check_access, check_field_access, validate,
};
use serde_json::{Value, json};

fn document() -> IrDocument {
    let doc: IrDocument = common::from_value(json!({
        "$ir": 1,
        "namespace": "ns",
        "types": [
            {
                "kind": "struct", "name": "Key", "description": "", "version": 1,
                "fields": [
                    {"name": "token", "type": {"kind": "character", "pattern": "^k-"}, "sensitive": true},
                    {"name": "n", "type": {"kind": "double", "max": 10.0}}
                ]
            },
            {
                "kind": "table", "name": "Keys", "description": "", "version": 1,
                "columns": [
                    {"name": "token", "type": {"kind": "character", "pattern": "^k-"}, "sensitive": true},
                    {"name": "n", "type": {"kind": "double", "max": 10.0}}
                ]
            }
        ]
    }), &rtemis_r8::rules::NoLookup)
    .unwrap();
    assert_eq!(check_document(&doc), vec![]);
    doc
}

/// Each problem's code, path, value found, and whether its message holds
/// `secret`.
fn found(errors: &[ValueError], secret: &str) -> Vec<(&'static str, String, Option<Shown>, bool)> {
    let mut out: Vec<_> = errors
        .iter()
        .map(|e| {
            (
                e.code,
                e.path.clone(),
                e.found.clone(),
                e.message.contains(secret),
            )
        })
        .collect();
    out.sort_by(|a, b| a.1.cmp(&b.1));
    out
}

#[test]
fn a_sensitive_fields_value_is_withheld_and_another_fields_is_shown() {
    let v = json!({"$type": "ns::Key", "token": "SECRET-1", "n": 11.0});
    let errors = validate(&v, &QualifiedName::parse("ns::Key").unwrap(), &document());
    let got = found(&errors, "SECRET");
    assert_eq!(got.len(), 2);
    assert_eq!(got[0].0, "above_max");
    assert_ne!(got[0].2, Some(Shown::Sensitive));
    assert_eq!(
        (got[1].0, got[1].1.as_str(), &got[1].2, got[1].3),
        ("pattern_mismatch", "/token", &Some(Shown::Sensitive), false)
    );
}

#[test]
fn a_sensitive_columns_cells_are_withheld_and_another_columns_are_shown() {
    let v = json!({
        "$type": "ns::Keys",
        "$length": 2,
        "token": ["k-1", "SECRET-2"],
        "n": [1.0, 11.0]
    });
    let errors = validate(&v, &QualifiedName::parse("ns::Keys").unwrap(), &document());
    let got = found(&errors, "SECRET");
    assert_eq!(got.len(), 2);
    let token = got.iter().find(|e| e.0 == "pattern_mismatch").unwrap();
    assert_eq!((&token.2, token.3), (&Some(Shown::Sensitive), false));
    let n = got.iter().find(|e| e.0 == "above_max").unwrap();
    assert_ne!(n.2, Some(Shown::Sensitive));
}

#[test]
fn a_value_checked_alone_as_a_sensitive_fields_is_withheld() {
    let ty: FieldType =
        serde_json::from_value(json!({"kind": "character", "pattern": "^k-"})).unwrap();
    let value = json!("SECRET-3");
    let check = |sensitive: bool| {
        check_field_access(
            Json::new(&value),
            &ty,
            &document(),
            &mut RuleCache::new(),
            Options {
                sensitive,
                ..Options::default()
            },
        )
        .errors
    };
    let withheld = found(&check(true), "SECRET");
    assert_eq!(withheld.len(), 1);
    assert_eq!(
        (&withheld[0].2, withheld[0].3),
        (&Some(Shown::Sensitive), false)
    );
    let shown = found(&check(false), "SECRET");
    assert_eq!(shown.len(), 1);
    assert!(shown[0].3);
}

/// The allowed value nearest to a mistyped one is the value itself, so that a
/// `sensitive` field withholds it with the value: of a set of values, of a
/// factor's levels, and of the database's zones. The allowed values, which the
/// declaration states, stay.
#[test]
fn the_nearest_allowed_value_of_a_sensitive_field_is_withheld() {
    let mistyped = Literal::Character("postive".into());
    let cells = Literal::List(Box::new([mistyped.clone()]));
    let time = Literal::Datetime {
        micros: 0,
        zone: Some("Europe/Pariss".into()),
    };
    for (ty, value, code) in [
        (
            json!({"kind": "character", "values": ["positive", "negative"]}),
            &mistyped,
            "not_in_values",
        ),
        (
            json!({"kind": "factor", "levels": ["positive", "negative"]}),
            &cells,
            "not_a_level",
        ),
        (json!({"kind": "posixct"}), &time, "zone_unknown"),
    ] {
        let ty: FieldType = serde_json::from_value(ty).unwrap();
        for sensitive in [true, false] {
            let options = Options {
                sensitive,
                ..Options::default()
            };
            let mut cache = RuleCache::new();
            let value = LiteralRef::new(value);
            let errors = check_field_access(value, &ty, &document(), &mut cache, options).errors;
            assert_eq!((errors.len(), errors[0].code), (1, code));
            let e = &errors[0];
            assert_eq!(e.message.contains("nearest"), !sensitive, "{}", e.message);
            assert_eq!(e.found == Some(Shown::Sensitive), sensitive, "{code}");
            assert!(e.nearest.is_none() || !sensitive, "{code}");
        }
    }
}

/// A document's text that is no date or date-time is the value found, not a
/// part of the requirement, so that a `sensitive` field withholds it.
#[test]
fn a_text_that_is_no_date_is_withheld_from_a_sensitive_field() {
    let value = json!("SECRET-4");
    for (kind, form) in [
        ("date", "a date of the form YYYY-MM-DD"),
        ("posixct", "a date-time of the form YYYY-MM-DDTHH"),
        (
            "civil_datetime",
            "a civil date-time of the form YYYY-MM-DDTHH",
        ),
    ] {
        let ty: FieldType = serde_json::from_value(json!({"kind": kind})).unwrap();
        for sensitive in [true, false] {
            let options = Options {
                sensitive,
                ..Options::default()
            };
            let mut cache = RuleCache::new();
            let errors =
                check_field_access(Json::new(&value), &ty, &document(), &mut cache, options).errors;
            assert_eq!(errors.len(), 1, "{kind}");
            assert!(errors[0].message.contains(form), "{}", errors[0].message);
            assert_eq!(errors[0].message.contains("SECRET-4"), !sensitive, "{kind}");
        }
    }
}

/// A rule that reads a `sensitive` field and fails to evaluate states the
/// operator and what it takes, and withholds every value it found.
#[test]
fn a_rule_error_over_a_sensitive_field_withholds_its_values() {
    let doc: IrDocument = common::from_value(json!({
        "$ir": 1,
        "namespace": "ns",
        "types": [{
            "kind": "struct", "name": "Note", "description": "", "version": 1,
            "fields": [
                {"name": "meta", "type": {"kind": "semi_structured"}, "sensitive": true},
                {"name": "open", "type": {"kind": "semi_structured"}}
            ],
            "rules": [
                {"id": "hidden", "invariant": {">": [{"val": ["meta"]}, 0]}, "description": "m"},
                {"id": "shown", "invariant": {">": [{"val": ["open"]}, 0]}, "description": "m"}
            ]
        }]
    }), &rtemis_r8::rules::NoLookup)
    .unwrap();
    assert_eq!(check_document(&doc), vec![]);
    let v = json!({"$type": "ns::Note", "meta": "SECRET-3", "open": "OPEN-3"});
    let errors = validate(&v, &QualifiedName::parse("ns::Note").unwrap(), &doc);
    let by_rule = |id: &str| {
        errors
            .iter()
            .find(|e| e.rule.as_ref().is_some_and(|r| r.as_str() == id))
            .unwrap()
    };
    let hidden = by_rule("hidden");
    assert_eq!(hidden.code, "rule_error");
    assert_eq!(hidden.message, "cannot compare <sensitive> and <sensitive>");
    assert_eq!(
        hidden.problem,
        Some(rtemis_r8::problem::Problem::Evaluation(Box::new(
            rtemis_r8::rules::EvalError::Incomparable {
                left: Shown::Sensitive,
                right: Shown::Sensitive,
            }
        )))
    );
    assert!(by_rule("shown").message.contains("OPEN-3"));
}

/// A document of one type `ns::T`, whose field, column, variant's field, or map
/// `x` of the type `ty` is `sensitive` or not and is under `rule`; `None` where
/// the declaration is refused, as a column of a struct is.
fn holder(kind: &str, ty: &Value, rule: Option<&Value>, sensitive: bool) -> Option<IrDocument> {
    let ty = match kind {
        "map" => json!({"kind": "btree_map", "value": ty}),
        _ => ty.clone(),
    };
    let fields = json!([{"name": "x", "type": ty, "sensitive": sensitive}]);
    let rules: Vec<_> = rule.iter().map(|r| json!({"invariant": r})).collect();
    let mut t = json!({"name": "T", "description": "", "version": 1});
    let body = match kind {
        "table" => json!({"kind": "table", "columns": fields, "rules": rules}),
        "enum" => json!({"kind": "enum", "tag": "kind", "variants": [
            {"name": "v", "description": "", "kind": "struct", "fields": fields, "rules": rules}
        ]}),
        _ => json!({"kind": "struct", "fields": fields, "rules": rules}),
    };
    let members = body.as_object().unwrap().clone();
    t.as_object_mut().unwrap().extend(members);
    let doc = json!({"$ir": 1, "namespace": "ns", "types": [t]});
    let doc: IrDocument = common::from_value(doc, &NoLookup).ok()?;
    check_document(&doc).is_empty().then_some(doc)
}

/// Every text of the refusal of `x` as `ns::T` of `doc`, and of its report where
/// it is a table: the fields of each problem and the parts of the record; the
/// texts of the record and of the report alone where values are `hidden`.
fn texts(kind: &str, x: &Value, doc: &IrDocument, hidden: bool) -> Vec<String> {
    let v = match kind {
        "table" => json!({"$type": "ns::T", "$length": 1, "x": [x]}),
        "enum" => json!({"$type": "ns::T", "kind": "v", "x": x}),
        "map" => json!({"$type": "ns::T", "x": {"k": x}}),
        _ => json!({"$type": "ns::T", "x": x}),
    };
    let errors = validate(&v, &QualifiedName::parse("ns::T").unwrap(), doc);
    let mut out: Vec<_> = errors.iter().map(|e| format!("{e:?}")).collect();
    if !errors.is_empty() {
        let mut c = Context::of(Site::Value, "ns::T");
        c.hide_values = hidden;
        let d = record(&errors, &c, &NoObjects, doc, &RSyntax);
        out.extend([format!("{d:?}"), d.render(&RSyntax)]);
    }
    if let TypeDef::Table(t) = &doc.types[0]
        && let Ok((_, lines)) = check_table(
            Json::new(&v),
            Some(&[]),
            &|_| None,
            &t.columns,
            t.open,
            &t.rules,
            doc,
            9,
        )
    {
        let syntax = &RSyntax;
        let syntax = ValuesHidden { syntax, hidden };
        let found = Texts::of(&lines, &t.rules, &t.columns, &syntax);
        out.extend(lines.iter().map(|l| format!("{:?}", l.problems)));
        out.extend(found.problems.iter().map(|p| format!("{p:?}")));
    }
    // The problem itself holds the value, which its wording hides.
    out.retain(|t| !hidden || !(t.starts_with("ValueError") || t.starts_with("[Problem")));
    out
}

/// Every problem that a list of values gives in a `sensitive` field of every
/// kind of type is without the value, its length, and its nearest allowed value,
/// in each part of the record and of a table's report; and the same field that
/// is not `sensitive` shows them, and no text holds the value where values are
/// hidden, whose lengths stay. The values are each given to every type under
/// every rule, so that a new kind of problem is under the test.
#[test]
fn no_part_of_an_error_holds_a_sensitive_value() {
    // 57 characters, and 57 elements.
    let text = format!("id-1234{}", "a".repeat(50));
    let near = text.replace("1234", "1243");
    let inputs = [
        (json!(text), ["1234", "57", "nearest: Some"]),
        (json!(1234), ["1234", "1,234", "nearest: Some"]),
        (json!(-1234.5), ["1234", "1,234", "nearest: Some"]),
        (json!(vec![1.0; 57]), ["= 57", "length 57", "of 57"]),
        (json!({"a": text}), ["1234", "57", "nearest: Some"]),
        // More violations of one rule than have a diagnosis.
        (json!(vec![1234.0; 9]), ["1234", "1,234", "nearest: Some"]),
    ];
    let types = [
        json!({"kind": "logical"}),
        json!({"kind": "integer"}),
        json!({"kind": "integer", "min": 0, "max": 10}),
        json!({"kind": "double"}),
        json!({"kind": "double", "min": 0.0, "max": 10.0}),
        json!({"kind": "character"}),
        json!({"kind": "character", "pattern": "^k-"}),
        json!({"kind": "character", "max_length": 3}),
        json!({"kind": "character", "values": [near, "k"]}),
        json!({"kind": "factor", "levels": [near, "k"]}),
        json!({"kind": "date"}),
        json!({"kind": "posixct"}),
        json!({"kind": "vec", "element": {"kind": "double"}}),
        json!({"kind": "vec", "element": {"kind": "double"}, "max_length": 3}),
        json!({"kind": "semi_structured"}),
    ];
    let x = json!({"val": ["x"]});
    let below = |e: Value| json!({"<": [e, 3]});
    let above = |e: Value| json!({">": [{"+": [e, 1]}, 9999]});
    let item = json!({"element": [".x"]});
    let rules = [
        below(json!({"nchar": [x]})),
        below(json!({"length": [x]})),
        above(x.clone()),
        above(json!({"max": [x]})),
        json!({"all": [x, {"closure": [".x", above(item)]}]}),
        json!({">": [x, 9999]}),
        json!({"starts_with": [x, "z"]}),
        json!({"matches": [x, "^z"]}),
        json!({"===": [{"to_lowercase": [x]}, "z"]}),
    ];
    for kind in ["struct", "table", "enum", "map"] {
        let mut shown = 0;
        for ty in &types {
            for rule in std::iter::once(None).chain(rules.iter().map(Some)) {
                let Some(withheld) = holder(kind, ty, rule, true) else {
                    continue;
                };
                let open = holder(kind, ty, rule, false).unwrap();
                for (value, marks) in &inputs {
                    let holds = |t: &String| marks.iter().any(|m| t.contains(m));
                    for t in texts(kind, value, &withheld, false) {
                        assert!(!holds(&t), "{kind} of {ty} under {rule:?}: {t}");
                    }
                    let found = texts(kind, value, &open, false);
                    assert!(!found.iter().any(|t| t.contains("Sensitive")), "{found:?}");
                    shown += found.iter().filter(|t| holds(t)).count();
                    for t in texts(kind, value, &open, true) {
                        let held = ["1234", "1,234"].iter().any(|m| t.contains(m));
                        assert!(!held, "{kind} of {ty} under {rule:?}: {t}");
                    }
                }
            }
        }
        assert!(shown > 50, "{kind}: {shown}");
    }
}

/// What a rule computes of a nested value is withheld where a field on its path
/// is `sensitive`, and where the path's type does not tell; it is shown where
/// no declaration on the path marks a field.
#[test]
fn a_rule_withholds_what_it_computes_of_a_nested_sensitive_field() {
    let named = |name: &str| json!({"kind": "named", "name": name});
    let n = json!({"name": "n", "type": {"kind": "double"}});
    let mut inherited = n.clone();
    inherited["inherited_from"] = json!("ns::Base");
    let token = json!({"name": "token", "type": {"kind": "character"}, "sensitive": true});
    let record = |name: &str, fields: Value| json!({"kind": "struct", "name": name, "description": "", "version": 1, "fields": fields});
    let mut key = record("Key", json!([inherited, token]));
    key["extends"] = json!("ns::Base");
    // A child that marks the field that it inherits.
    inherited["sensitive"] = json!(true);
    let mut child = record("Child", json!([inherited]));
    child["extends"] = json!("ns::Base");
    let columns = json!([{"name": "id", "type": {"kind": "double"}, "sensitive": true}, n]);
    let visits = json!({
        "kind": "table", "name": "Visits", "description": "", "version": 1, "columns": columns
    });
    let nchar = |x: Value| json!({"<": [{"nchar": [x]}, 3]});
    let next = |x: Value| json!({"<": [{"+": [x, 1]}, 3]});
    let most = |x: Value| json!({"<": [{"max": [x]}, 3]});
    let val = |path: &[&str]| json!({"val": path});
    let cases = [
        (
            json!({"all": [val(&["keys"]), {"closure": [".x", nchar(json!({"element": [".x", "token"]}))]}]}),
            true,
        ),
        (
            json!({"all": [val(&["keys"]), {"closure": [".x", next(json!({"element": [".x", "n"]}))]}]}),
            false,
        ),
        (nchar(val(&["by", "k", "token"])), true),
        (next(val(&["by", "k", "n"])), false),
        (nchar(val(&["shape", "token"])), true),
        (next(val(&["shape", "n"])), false),
        // A member that the declared type of a `subtype()` does not hold.
        (nchar(val(&["one", "token"])), true),
        // An inherited member, which a child of the declared type marks.
        (next(val(&["child", "n"])), true),
        (
            json!({"all": [val(&["children"]), {"closure": [".x", next(json!({"element": [".x", "n"]}))]}]}),
            true,
        ),
        (next(val(&["child_by", "k", "n"])), true),
        // The columns of a named table type, one of them marked.
        (most(val(&["visits", "id"])), true),
        (most(val(&["visits", "n"])), false),
        (nchar(val(&["note", "a"])), false),
    ];
    let rules: Vec<_> = cases.iter().map(|(r, _)| json!({"invariant": r})).collect();
    let base = json!({"kind": "subtype", "of": "ns::Base"});
    let mut outer = record(
        "Outer",
        json!([
            {"name": "keys", "type": {"kind": "vec", "element": named("ns::Key")}},
            {"name": "by", "type": {"kind": "btree_map", "value": named("ns::Key")}},
            {"name": "shape", "type": named("ns::Shape")},
            {"name": "one", "type": base},
            {"name": "child", "type": base},
            {"name": "children", "type": {"kind": "vec", "element": base}},
            {"name": "child_by", "type": {"kind": "btree_map", "value": base}},
            {"name": "visits", "type": named("ns::Visits")},
            {"name": "note", "type": {"kind": "semi_structured"}}
        ]),
    );
    outer["rules"] = json!(rules);
    let shape = json!({
        "kind": "enum", "name": "Shape", "description": "", "tag": "kind", "version": 1,
        "variants": [{"name": "key", "description": "", "kind": "newtype", "of": "ns::Key"}]
    });
    let types = [record("Base", json!([n])), key, child, visits, shape, outer];
    let doc = json!({"$ir": 1, "namespace": "ns", "types": types});
    let doc: IrDocument = common::from_value(doc, &NoLookup).unwrap();
    assert_eq!(check_document(&doc), vec![]);
    let v = json!({
        "$type": "ns::Outer",
        "keys": [{"n": 1233.0, "token": "SECRET"}],
        "by": {"k": {"n": 1233.0, "token": "SECRET"}},
        "shape": {"kind": "key", "n": 1233.0, "token": "SECRET"},
        "one": {"$type": "ns::Key", "n": 1233.0, "token": "SECRET"},
        "child": {"$type": "ns::Child", "n": 1233.0},
        "children": [{"$type": "ns::Child", "n": 1233.0}],
        "child_by": {"k": {"$type": "ns::Child", "n": 1233.0}},
        "visits": {"$length": 1, "id": [1233.0], "n": [1233.0]},
        "note": {"a": "OPEN"}
    });
    let errors = validate(&v, &QualifiedName::parse("ns::Outer").unwrap(), &doc);
    assert_eq!(errors.len(), cases.len(), "{errors:?}");
    for (i, (rule, sensitive)) in cases.iter().enumerate() {
        let e = errors.iter().find(|e| e.rule_index == Some(i)).unwrap();
        let d = e.diagnosis.as_deref().unwrap();
        assert_eq!(d.reads_sensitive, *sensitive, "{rule}");
        assert_eq!(d.operands.len(), 1, "{rule}");
        assert_eq!(d.operands[0].1 == Shown::Sensitive, *sensitive, "{rule}");
        assert!(!format!("{e:?}").contains("SECRET"), "{e:?}");
    }
}

/// A table held against rules alone, or against another type, withholds the
/// columns that its own type marks, whose declaration the report takes apart;
/// every column where that declaration is not found; and none of a table of no
/// type.
#[test]
fn a_report_withholds_the_columns_that_the_tables_own_type_marks() {
    let doc = document();
    let Some(TypeDef::Table(own)) = doc.types.get(1) else {
        unreachable!("the second type is a table");
    };
    let mut other = own.columns.to_vec();
    other[0].field.sensitive = false;
    let rules: Vec<RuleDef> = serde_json::from_value(json!([
        {"invariant": {"<": [{"nchar": [{"val": ["token"]}]}, 3]}},
        {"invariant": {"<": [{"val": ["n"]}, 3]}}
    ]))
    .unwrap();
    let v = json!({
        "$length": 1, "token": ["SECRET-5"], "n": [77.0],
        "$columns": {"token": {"kind": "character"}, "n": {"kind": "double"}}
    });
    for (own, token, n) in [
        (Some(&own.columns[..]), false, true),
        (None, false, false),
        (Some(&[][..]), true, true),
    ] {
        let x = Json::new(&v);
        let (_, alone) = check_rules(x, own, &rules, &doc, 9).unwrap();
        let (_, typed) = check_table(x, own, &|_| None, &other, true, &rules, &doc, 9).unwrap();
        for lines in [alone, typed] {
            let texts = Texts::of(&lines, &rules, &other, &RSyntax);
            let all = format!("{lines:?} {texts:?}");
            // The value and the number of its characters.
            for mark in ["SECRET-5", "nchar(token) = 8"] {
                assert_eq!(all.contains(mark), token, "{mark}: {all}");
            }
            assert_eq!(all.contains("n = 77"), n, "{all}");
            // Under `options(r8.show_values = FALSE)`, no value of any column.
            let hidden = ValuesHidden {
                syntax: &RSyntax,
                hidden: true,
            };
            let texts = format!("{:?}", Texts::of(&lines, &rules, &other, &hidden));
            for mark in ["SECRET-5", "= 8", "77"] {
                assert!(!texts.contains(mark), "{mark}: {texts}");
            }
        }
    }
}

/// The keys of a group, and with them the rows that a refusal of a join or of a
/// pivot names, withhold the cell of a `sensitive` column.
#[test]
fn a_group_withholds_the_cell_of_a_sensitive_key() {
    let doc = document();
    let Some(TypeDef::Table(def)) = doc.types.get(1) else {
        unreachable!("the second type is a table");
    };
    let v = json!({"$length": 1, "token": ["k-SECRET"], "n": [7.0]});
    let group = group_shown(Json::new(&v), def, &["token", "n"], 0, &RSyntax);
    assert_eq!(group.as_deref(), Some("`token` = <sensitive>, `n` = 7"));
}

/// The levels of a factor in a refusal of a join and of an unpivot are a count
/// where values are hidden or the column is `sensitive`, and no suggestion writes
/// them in a call.
#[test]
fn the_levels_in_the_refusal_of_a_table_are_a_count_where_values_are_withheld() {
    use rtemis_r8::diagnostic::{Diagnostic, Refusal};
    use rtemis_r8::table::join::{How, JoinRefusal};
    use rtemis_r8::table::reshape::unpivot::UnpivotRefusal;
    let ty = json!({"kind": "factor", "levels": ["SECRET-8", "SECRET-9"], "ordered": true});
    let ty: FieldType = serde_json::from_value(ty).unwrap();
    let levels = || vec!["SECRET-9".to_string(), "SECRET-8".to_string()];
    for (sensitive, hidden) in [(false, false), (false, true), (true, false)] {
        let join = JoinRefusal::OuterLevels {
            how: How::Full,
            x: "f".to_string(),
            y: "f".to_string(),
            y_levels: levels(),
            y_ordered: true,
            x_type: Box::new(ty.clone()),
            sensitive,
        };
        let unpivot = UnpivotRefusal::Levels {
            entry: None,
            declared: false,
            column: "b".to_string(),
            levels: levels(),
            sensitive,
            ordered: true,
            columns: vec!["a".to_string(), "b".to_string()],
            to: Box::new(ty.clone()),
        };
        let syntax = &RSyntax;
        let syntax = ValuesHidden { syntax, hidden };
        for r in [&join as &dyn Refusal, &unpivot] {
            let text = Diagnostic::refusal(r, &syntax).render(&syntax);
            let shown = !(sensitive || hidden);
            for (part, there) in [
                ("SECRET-8", shown),
                ("SECRET-9", shown),
                ("2 levels", !shown),
            ] {
                assert_eq!(text.contains(part), there, "{part}: {text}");
            }
        }
    }
}

/// A column that a pivot makes is named by a cell: where values are withheld, its
/// refusal names the column of the cells in place of the name.
#[test]
fn the_name_that_a_pivot_makes_from_a_cell_is_withheld_with_it() {
    use rtemis_r8::diagnostic::{Diagnostic, Refusal};
    use rtemis_r8::table::reshape::pivot::{NameProblem, PivotRefusal};
    let secret = || "SECRET-10".to_string();
    let levels = json!({"kind": "factor", "levels": [secret()]});
    for (sensitive, hidden) in [(false, false), (false, true), (true, false)] {
        // A sensitive column gives no names, so no mark reaches these refusals.
        let name = |why| PivotRefusal::Name {
            name: secret(),
            value: None,
            label: secret(),
            why,
            names_from: "test".to_string(),
        };
        let refusals = [
            (name(NameProblem::Invalid), !hidden),
            (name(NameProblem::InBy), !hidden),
            (name(NameProblem::Repeated), !hidden),
            (
                PivotRefusal::Fill {
                    column: secret(),
                    ty: Box::new(serde_json::from_value(levels.clone()).unwrap()),
                    why: secret(),
                    found: Some(Shown::String {
                        text: secret(),
                        cut: false,
                    }),
                    sensitive,
                },
                !(sensitive || hidden),
            ),
        ];
        let syntax = &RSyntax;
        let syntax = ValuesHidden { syntax, hidden };
        for (r, shown) in &refusals {
            let text = Diagnostic::refusal(r as &dyn Refusal, &syntax).render(&syntax);
            assert_eq!(text.contains("SECRET"), *shown, "{text}");
        }
    }
}

/// The levels that a factor holds beyond its type's come from the data: they are
/// withheld in a `sensitive` field, and their number stands in their place where
/// values are hidden.
#[test]
fn the_further_levels_of_a_factor_are_content() {
    let ty = json!({"kind": "factor", "levels": ["a", "b"]});
    let ty: FieldType = serde_json::from_value(ty).unwrap();
    let factor = Literal::Factor {
        levels: ["a", "b", "SECRET-6"].map(Into::into).into(),
        codes: [1, 2].into(),
    };
    let sentence = |sensitive: bool, hidden: bool| {
        let options = Options {
            sensitive,
            ..Options::default()
        };
        let x = LiteralRef::new(&factor);
        let errors = check_field_access(x, &ty, &document(), &mut RuleCache::new(), options).errors;
        assert_eq!((errors.len(), errors[0].code), (1, "levels_undeclared"));
        let syntax = &RSyntax;
        errors[0]
            .sentence(&ValuesHidden { syntax, hidden })
            .unwrap()
    };
    assert!(sentence(false, false).contains("the further level \"SECRET-6\""));
    let kind = "1 further level, which no cell holds";
    assert!(sentence(false, true).contains(kind));
    assert!(!sentence(true, false).contains("further"));
}

/// The error of a computed field withholds the values that its expression found
/// where it reads a `sensitive` field.
#[test]
fn the_error_of_a_computed_field_withholds_a_sensitive_fields_value() {
    let field = |name: &str, ty: FieldType| FieldDef::new(Name::new(name).unwrap(), ty);
    let target = field("y", FieldType::Logical);
    let logic: Logic = serde_json::from_value(json!({">": [{"val": ["meta"]}, 0]})).unwrap();
    let value = json!({"meta": "SECRET-7"});
    for sensitive in [true, false] {
        let meta = FieldDef {
            sensitive,
            ..field("meta", FieldType::SemiStructured)
        };
        let x = Json::new(&value);
        let found = evaluate_computed_access(&logic, &[meta], &NoLookup, &target, x);
        let Err(e) = found else {
            panic!("a text and a number do not compare");
        };
        let errors = ValueError::computed_error("/y", e);
        assert_eq!(errors.len(), 1);
        assert_eq!(errors[0].message.contains("SECRET-7"), !sensitive);
    }
}

/// The notation of a column's type in a message of a table writes the number of
/// a factor's levels where values are withheld.
#[test]
fn the_notation_of_a_column_withholds_levels() {
    let ty = json!({"kind": "factor", "levels": ["SECRET-8", "SECRET-9"], "ordered": true, "missing": true});
    let ty: FieldType = serde_json::from_value(ty).unwrap();
    let text = |sensitive: bool, hidden: bool| {
        let syntax = &RSyntax;
        column_notation(&ty, sensitive, &ValuesHidden { syntax, hidden })
    };
    assert_eq!(text(false, false), notation(&ty, &RSyntax));
    for withheld in [text(true, false), text(false, true)] {
        assert_eq!(withheld, "ordered factor of 2 levels or NA");
    }
    // Levels whose texts are those of the notation, of a name, and of each
    // other, under each form of a missing value.
    let levels = [
        "or NA",
        "a`b",
        "x, y",
        "x",
        "\"x\", \"y\"}",
        "factor {\"x\"}",
    ];
    for n in 1..=levels.len() {
        let factor =
            |missing: bool| json!({"kind": "factor", "levels": levels[..n], "missing": missing});
        let count = format!("factor of {n} level{}", if n == 1 { "" } else { "s" });
        for (ty, want) in [
            (factor(false), count.clone()),
            (factor(true), format!("{count} or NA")),
            (
                json!({"kind": "option", "inner": factor(false)}),
                format!("optional {count}"),
            ),
            (
                json!({"kind": "option", "inner": factor(true)}),
                format!("optional {count} or NA"),
            ),
        ] {
            let ty: FieldType = serde_json::from_value(ty).unwrap();
            assert_eq!(column_notation(&ty, true, &RSyntax), want);
        }
    }
}

/// A refusal of a factor column whose levels are the table's own states their
/// number once they are withheld, and that of a column whose type states them
/// the levels.
#[test]
fn a_refusal_withholds_the_levels_of_a_tables_own_column() {
    let levels = || vec![Lit::Str("SECRET1".into()), Lit::Str("SECRET2".into())];
    let level = Problem::Level {
        levels: levels(),
        total: 2,
    };
    let all = |ordered| Problem::Levels {
        levels: levels(),
        total: 2,
        ordered,
    };
    for (code, problem, want) in [
        ("not_a_level", level, "one of the column's 2 levels"),
        (
            "levels_order",
            all(false),
            "a factor of the column's 2 levels, in their order",
        ),
        (
            "levels_absent",
            all(true),
            "an ordered factor of the column's 2 levels, in their order",
        ),
        (
            "levels_undeclared",
            all(false),
            "a factor of the column's 2 levels, in their order",
        ),
    ] {
        let of = |k: &str| ValueError {
            code,
            segments: vec![Segment::Column(k.into())],
            problem: Some(problem.clone()),
            found: Some(Shown::Kind("levels without SECRET1".into())),
            ..Default::default()
        };
        let mut errors = [of("own"), of("declared")];
        withhold_own_levels(&mut errors, &|k| k == "declared");
        let texts = |e: &ValueError| {
            let item = Item::of(e, &RSyntax);
            (item.expected, item.fix.unwrap_or_default() + &e.message)
        };
        let ((own, rest), (declared, _)) = (texts(&errors[0]), texts(&errors[1]));
        assert_eq!(own, want);
        assert!(!rest.contains("SECRET2"), "{rest}");
        assert!(declared.contains("SECRET2"), "{declared}");
    }
}

/// A map's names are its content: the path of a problem in a `sensitive` map
/// ends at the map, a rule over its entries included, and where values are
/// hidden an entry is at its position.
#[test]
fn the_names_of_a_map_are_content() {
    let map = |entries: &[(&str, i32)]| {
        let entry = |e: &(&str, i32)| (Box::from(e.0), Literal::Integer(e.1));
        Literal::Map(entries.iter().map(entry).collect())
    };
    let nested = |entries| Literal::Map([(Box::from("SECRET"), map(entries))].into());
    let twice = [("kSECRET", 0), ("kSECRET", 0)];
    let cases = [
        ("m", map(&[("SECRET", 0)]), "pattern_mismatch", "/m/0"),
        ("m", map(&[("k", 0), ("kSECRET", 2)]), "above_max", "/m/1"),
        (
            "m",
            map(&[("k", 0), ("kSECRET", -1)]),
            "rule_violation",
            "/m/1",
        ),
        ("m", map(&twice), "duplicate_key", "/m/1"),
        ("j", nested(&[("", 0)]), "invalid_key", "/j/0/0"),
        ("j", nested(&twice), "duplicate_key", "/j/0"),
    ];
    for sensitive in [false, true] {
        let field = |name: &str, ty: Value| json!({"name": name, "sensitive": sensitive, "type": {"kind": "option", "inner": ty}});
        let keys = json!({"pattern": "^k"});
        let m = json!({"kind": "btree_map", "value": {"kind": "integer", "max": 1}, "keys": keys});
        let rule =
            json!({"all": [{"val": ["m"]}, {"closure": [".x", {">=": [{"element": [".x"]}, 0]}]}]});
        let doc: IrDocument = common::from_value(
            json!({"$ir": 1, "namespace": "ns", "types": [{
                "kind": "struct", "name": "S", "description": "", "version": 1,
                "fields": [field("m", m), field("j", json!({"kind": "semi_structured"}))],
                "rules": [{"invariant": rule, "description": "p"}]
            }]}),
            &NoLookup,
        )
        .unwrap();
        for (field, value, code, hidden) in &cases {
            let record = Literal::Record([(Box::from(*field), value.clone())].into());
            let (x, name) = (
                LiteralRef::new(&record),
                QualifiedName::parse("ns::S").unwrap(),
            );
            let e = check_access(x, &name, &doc, &mut RuleCache::new(), Options::default()).errors;
            assert_eq!((e.len(), e[0].code), (1, *code));
            let s = ValuesHidden {
                syntax: &RSyntax,
                hidden: !sensitive,
            };
            let text = e[0].path_in(&s) + &e[0].sentence(&s).unwrap_or_default();
            assert!(!text.contains("SECRET"), "{text}");
            let at = if sensitive { &hidden[..2] } else { *hidden };
            assert_eq!(e[0].path_in(&s), at);
        }
    }
}

/// The path of a problem in a `sensitive` map ends at that map alone: the names of
/// the maps outside the `sensitive` field stay.
#[test]
fn a_path_keeps_the_names_outside_a_sensitive_field() {
    let integers = json!({"kind": "btree_map", "value": {"kind": "integer", "max": 1}});
    let maps = json!({"kind": "btree_map", "value": integers});
    let doc: IrDocument = common::from_value(
        json!({"$ir": 1, "namespace": "ns", "types": [
            {"kind": "struct", "name": "In", "description": "", "version": 1,
             "fields": [{"name": "m", "sensitive": true, "type": maps}]},
            {"kind": "struct", "name": "Out", "description": "", "version": 1,
             "fields": [{"name": "of", "type": {
                "kind": "btree_map", "value": {"kind": "named", "name": "ns::In"}}}]}
        ]}),
        &NoLookup,
    )
    .unwrap();
    let one = |k: &str, x: Literal| Literal::Map([(Box::from(k), x)].into());
    let field = |k: &str, x: Literal| Literal::Record([(Box::from(k), x)].into());
    let inner = field("m", one("SECRET", one("SECRET", Literal::Integer(2))));
    let value = field("of", one("ward", inner));
    let name = QualifiedName::parse("ns::Out").unwrap();
    let (x, mut cache) = (LiteralRef::new(&value), RuleCache::new());
    let e = check_access(x, &name, &doc, &mut cache, Options::default()).errors;
    let found: Vec<_> = e.iter().map(|e| (e.code, e.path.as_str())).collect();
    assert_eq!(found, [("above_max", "/of/ward/m")]);
    assert_eq!(
        rtemis_r8::problem::r::r_path(&e[0].segments),
        "of[[\"ward\"]]$m"
    );
    // A map that a host checks alone, as the value of a write to the field.
    let ty: FieldType = common::from_value(
        json!({"kind": "btree_map",
        "value": {"kind": "integer", "max": 1}}),
        &NoLookup,
    )
    .unwrap();
    let value = one("SECRET", Literal::Integer(2));
    let sensitive = Options {
        sensitive: true,
        ..Options::default()
    };
    let x = LiteralRef::new(&value);
    let e = check_field_access(x, &ty, &doc, &mut cache, sensitive).errors;
    assert_eq!((e[0].path.as_str(), e[0].segments.len()), ("", 0));
}

/// The element that `disjoint()` names within an element of `all()` is withheld
/// where either member is `sensitive`, since the other member holds it too.
#[test]
fn an_element_within_an_element_is_withheld_with_either_member() {
    let received = |train: bool, test: bool| {
        let doc: IrDocument = common::from_value(
            json!({"$ir": 1, "namespace": "ns", "types": [
                {"kind": "struct", "name": "Fold", "description": "", "version": 1, "fields": [
                    {"name": "train", "type": {"kind": "vec", "element": {"kind": "character"}},
                     "sensitive": train},
                    {"name": "test", "type": {"kind": "vec", "element": {"kind": "character"}},
                     "sensitive": test}
                ]},
                {"kind": "struct", "name": "Folds", "description": "", "version": 1, "fields": [
                    {"name": "folds",
                     "type": {"kind": "vec", "element": {"kind": "named", "name": "ns::Fold"}}}
                ], "rules": [{"invariant": {"all": [{"val": ["folds"]},
                    {"closure": [".x", {"disjoint": [{"element": [".x", "train"]}, {"element": [".x", "test"]}]}]}]}}]}
            ]}),
            &NoLookup,
        )
        .unwrap();
        let v = json!({"$type": "ns::Folds", "folds": [{"train": ["a", "SECRET"], "test": ["SECRET"]}]});
        let errors = validate(&v, &QualifiedName::parse("ns::Folds").unwrap(), &doc);
        assert_eq!(errors.len(), 1);
        let d = errors[0].diagnosis.as_deref().unwrap();
        let inner = d.inner.as_deref().unwrap();
        // The message names the element at its place in the value, and a hidden
        // element at the place of the element of the `all()` alone.
        let item = Item::of(&errors[0], &RSyntax);
        let (place, received) = match train || test {
            true => ("`folds[[1]]`", None),
            false => (
                "`folds[[1]]$train[2]`",
                Some("\"SECRET\", which is also in `.x$test`"),
            ),
        };
        assert_eq!(item.place.as_deref(), Some(place));
        assert_eq!(item.received.as_deref(), received);
        inner.text(d.invariant.as_ref(), &RSyntax)
    };
    let shown = "\"SECRET\" at `.x$train[2]`, which is also in `.x$test`";
    assert_eq!(received(false, false).as_deref(), Some(shown));
    assert_eq!(received(true, false), None);
    assert_eq!(received(false, true), None);
}

/// A failed `==` of two vectors states the first element where they differ, by
/// its position and both elements, and names the second vector; the two sizes
/// where one ends before a difference; and neither element where a field is
/// `sensitive` or values are hidden, nor a size of a `sensitive` one.
#[test]
fn a_failed_comparison_of_two_vectors_states_their_first_difference() {
    let val = |n: &str| json!({"val": [n]});
    let names = |op: &str| json!({"===": [{op: [val("a")]}, {op: [val("b")]}]});
    let texts = json!({"kind": "vec", "element": {"kind": "character"}, "min_length": 1});
    let vec = |e: Value| json!({"kind": "vec", "element": e});
    let matrix = json!({"kind": "matrix", "element": {"kind": "double"}});
    let m = |rows: [&str; 2]| json!({"shape": [2, 1], "data": [1, 2], "dimnames": [rows, null]});
    let double = json!({"kind": "option", "inner": {"kind": "double"}});
    let factor = |levels: Value| json!({"levels": levels, "codes": [1]});
    let received = |ty: &Value, rule: &Value, a: &Value, b: &Value, sensitive, hidden| {
        let doc = json!({"$ir": 1, "namespace": "ns", "types": [{
            "kind": "struct", "name": "T", "description": "", "version": 1,
            "fields": [
                {"name": "a", "type": ty, "sensitive": sensitive}, {"name": "b", "type": ty}
            ],
            "rules": [{"invariant": rule}]
        }]});
        let doc: IrDocument = common::from_value(doc, &NoLookup).unwrap();
        let v = json!({"$type": "ns::T", "a": a, "b": b});
        let errors = validate(&v, &QualifiedName::parse("ns::T").unwrap(), &doc);
        assert_eq!(errors.len(), 1, "{errors:?}");
        let mut c = Context::of(Site::Value, "ns::T");
        c.hide_values = hidden;
        record(&errors, &c, &NoObjects, &doc, &RSyntax).render(&RSyntax)
    };
    let equal = json!({"===": [val("a"), val("b")]});
    let two = |a: &str, b: &str| json!({"===": [{a: [val("a")]}, {b: [val("b")]}]});
    let position = |n: u64| format!("position {n} differs from ");
    // Each with the text shown, and the one without a value.
    for (ty, rule, a, b, shown, withheld) in [
        (
            &matrix,
            names("rownames"),
            m(["r1", "r2"]),
            m(["r1", "x"]),
            r#""r2" at position 2, where `b` has "x""#,
            position(2) + "`b`",
        ),
        (
            &vec(double.clone()),
            equal.clone(),
            json!([1, 2, null]),
            json!([1, 2, 3]),
            "NA at position 3, where `b` has 3",
            position(3) + "`b`",
        ),
        (
            &vec(double),
            equal.clone(),
            json!([1, 2, 3]),
            json!([1, 2, null]),
            "3 at position 3, where `b` has NA",
            position(3) + "`b`",
        ),
        (
            &json!({"kind": "factor_open"}),
            names("levels"),
            factor(json!(["u", "v"])),
            factor(json!(["w", "v"])),
            r#""u" at position 1, where `b` has "w""#,
            position(1) + "`b`",
        ),
        // The vectors differ before the shorter one ends.
        (
            &texts,
            equal.clone(),
            json!(["p", "q", "r"]),
            json!(["p", "x"]),
            r#""q" at position 2, where `b` has "x""#,
            position(2) + "`b`",
        ),
        // A side that no field alone gives is named as the rule writes it.
        (
            &texts,
            json!({"===": [val("a"), {"if": [true, val("b"), val("a")]}]}),
            json!(["p"]),
            json!(["q"]),
            r#""p" at position 1, where `if (TRUE) b else a` has "q""#,
            position(1) + "`if (TRUE) b else a`",
        ),
        (
            &texts,
            json!({"===": [val("a"), ["p", "q"]]}),
            json!(["p", "x"]),
            json!(["p"]),
            r#""x" at position 2, where `c("p", "q")` has "q""#,
            position(2) + r#"`c("p", "q")`"#,
        ),
        // Two sides of one field.
        (
            &matrix,
            json!({"===": [{"rownames": [val("b")]}, {"colnames": [val("b")]}]}),
            m(["r1", "r2"]),
            json!({"shape": [1, 1], "data": [1], "dimnames": [["r1"], ["c1"]]}),
            r#""r1" at position 1, where `colnames(b)` has "c1""#,
            String::new(),
        ),
        (
            &matrix,
            two("rownames", "colnames"),
            m(["r1", "r2"]),
            json!({"shape": [1, 1], "data": [1], "dimnames": [["r1"], ["c1"]]}),
            r#""r1" at position 1, where `b` has "c1""#,
            position(1) + "`b`",
        ),
    ] {
        let line = |d: String| find_text(&d, "Received: ").unwrap_or_default();
        let ends = |d: String, text: &str| {
            let found = line(d);
            assert!(found.ends_with(text), "{found}\n{text}");
        };
        ends(received(ty, &rule, &a, &b, false, false), shown);
        if withheld.is_empty() {
            continue;
        }
        ends(received(ty, &rule, &a, &b, true, false), &withheld);
        ends(received(ty, &rule, &a, &b, false, true), &withheld);
    }
    // One vector ends where the other goes on.
    let (a, b) = (json!(["p", "q"]), json!(["p"]));
    let sizes = "2 elements, where `b` has 1";
    for (sensitive, hidden, text) in [
        (false, false, sizes),
        (false, true, sizes),
        (true, false, "the length differs from `b`"),
    ] {
        let d = received(&texts, &equal, &a, &b, sensitive, hidden);
        let found = find_text(&d, "Received: ").unwrap_or_else(|| panic!("{d}"));
        assert!(found.ends_with(text), "{found}");
    }
}

/// A failed `==` of the types of two tables' columns states the first column
/// that differs by both types, and a factor's levels by their number where the
/// column is `sensitive` or values are hidden.
#[test]
fn a_failed_comparison_of_column_types_states_both_types() {
    let received = |sensitive: bool, hidden: bool| {
        let table = |name: &str, levels: Value, sensitive: bool| {
            let ty = json!({"kind": "factor", "levels": levels});
            json!({"kind": "table", "name": name, "description": "", "version": 1, "columns": [
                {"name": "n", "type": {"kind": "integer"}},
                {"name": "arm", "type": ty, "sensitive": sensitive}
            ]})
        };
        let types = |x: &str| json!({"column_types": [{"val": [x]}]});
        let named = |name: &str| json!({"kind": "named", "name": name});
        let doc = json!({"$ir": 1, "namespace": "ns", "types": [
            table("A", json!(["u", "v"]), sensitive),
            table("B", json!(["u", "v", "w"]), false),
            {"kind": "struct", "name": "T", "description": "", "version": 1,
             "fields": [{"name": "a", "type": named("ns::A")}, {"name": "b", "type": named("ns::B")}],
             "rules": [{"invariant": {"===": [types("a"), types("b")]}}]}
        ]});
        let doc: IrDocument = common::from_value(doc, &NoLookup).unwrap();
        let rows = json!({"$length": 1, "n": [1], "arm": ["u"]});
        let v = json!({"$type": "ns::T", "a": rows, "b": rows});
        let errors = validate(&v, &QualifiedName::parse("ns::T").unwrap(), &doc);
        assert_eq!(errors.len(), 1, "{errors:?}");
        let mut c = Context::of(Site::Value, "ns::T");
        c.hide_values = hidden;
        let d = record(&errors, &c, &NoObjects, &doc, &RSyntax).render(&RSyntax);
        find_text(&d, "Received: ").unwrap_or_else(|| panic!("{d}"))
    };
    let place = "at column 2, `arm`, where `b` has factor";
    let text = received(false, false);
    let levels = format!(r#"factor {{"u", "v"}} {place} {{"u", "v", "w"}}"#);
    assert!(text.ends_with(&levels), "{text}");
    for (sensitive, hidden) in [(true, false), (false, true)] {
        let text = received(sensitive, hidden);
        let counts = format!("factor of 2 levels {place} of 3 levels");
        assert!(text.ends_with(&counts), "{text}");
    }
}

/// The first line of the message `d` that holds `text`.
fn find_text(d: &str, text: &str) -> Option<String> {
    d.lines().find(|l| l.contains(text)).map(str::to_string)
}

/// `{"kind": "table"}` with the sensitive column `crp`.
fn labs() -> Value {
    json!({"kind": "table", "columns": [
        {"name": "term", "type": {"kind": "character"}},
        {"name": "crp", "type": {"kind": "double"}, "sensitive": true}
    ]})
}

/// The problems of the struct `Fit` whose one field `labs` is `field`, beside
/// the struct `Patient` with the sensitive field `crp` and the table type
/// `Labs` with the sensitive column `crp`.
fn problems_of(field: Value) -> Vec<(&'static str, String)> {
    let mut field = field;
    field["name"] = json!("labs");
    let doc: IrDocument = common::from_value(
        json!({"$ir": 1, "namespace": "ns", "types": [
            {"kind": "struct", "name": "Patient", "version": 1, "fields": [labs()["columns"][1]]},
            {"kind": "table", "name": "Labs", "version": 1, "columns": labs()["columns"]},
            {"kind": "struct", "name": "Fit", "version": 1, "fields": [field.clone()]},
            {"kind": "enum", "name": "Any", "version": 1, "tag": "kind", "variants": [
                {"name": "One", "kind": "struct", "fields": [field]}
            ]}
        ]}),
        &NoLookup,
    )
    .unwrap();
    let found = check_document(&doc);
    found.into_iter().map(|e| (e.code, e.path)).collect()
}

/// A field stores `type_table()` as a data frame and `type_matrix()` as a
/// matrix, which keep no mark of a sensitive column, so its declaration is refused at every depth, in a
/// struct and in a variant.
#[test]
fn a_field_of_a_data_frame_or_a_matrix_declares_no_sensitive_column() {
    let paths = [
        "/types/2/fields/0/type".to_string(),
        "/types/3/variants/0/fields/0/type".to_string(),
    ];
    let of = json!({"kind": "table_of", "of": "ns::Patient"});
    let matrix = json!({"kind": "matrix_of", "of": "ns::Patient"});
    for (table, code) in [
        (labs(), "field_table_sensitive"),
        (of, "field_table_sensitive"),
        (matrix, "field_matrix_sensitive"),
    ] {
        let refused = paths.clone().map(|path| (code, path));
        for ty in [
            table.clone(),
            json!({"kind": "option", "inner": table}),
            json!({"kind": "vec", "element": table}),
            json!({"kind": "btree_map", "value": table}),
            json!({"kind": "index_map", "value": table}),
            json!({"kind": "option", "inner": {"kind": "vec", "element": table}}),
        ] {
            assert_eq!(problems_of(json!({"type": ty})), refused, "{ty}");
            // The mark of the whole field covers the column.
            assert_eq!(problems_of(json!({"type": ty, "sensitive": true})), []);
        }
    }
}

/// A table type with a name holds its marks, and a table without a sensitive
/// column needs none.
#[test]
fn a_field_of_a_named_table_type_declares_a_sensitive_column() {
    let named = json!({"kind": "named", "name": "ns::Labs"});
    assert_eq!(problems_of(json!({"type": named})), []);
    let vec = json!({"kind": "vec", "element": named});
    assert_eq!(problems_of(json!({"type": vec})), []);
    let mut plain = labs();
    plain["columns"][1]["sensitive"] = json!(false);
    assert_eq!(problems_of(json!({"type": plain})), []);
}

/// The messages of a refused field name the column and the two forms that
/// hold the mark.
#[test]
fn a_refused_field_names_the_forms_that_hold_the_mark() {
    let texts = |ty: Value| {
        let doc: IrDocument = common::from_value(
            json!({"$ir": 1, "namespace": "ns", "types": [
                {"kind": "struct", "name": "Patient", "version": 1,
                 "fields": [labs()["columns"][1]]},
                {"kind": "struct", "name": "Fit", "version": 1,
                 "fields": [{"name": "labs", "type": ty}]}
            ]}),
            &NoLookup,
        )
        .unwrap();
        check_document(&doc)[0].message_in(&RSyntax)
    };
    assert_eq!(
        texts(labs()),
        "the column `crp` of the field `labs` must not be sensitive, since `labs` stores a data frame, which prints every value, those of a sensitive column too; give the table type a name with new_table_type() and declare the field with it, or mark the whole field, `field(type_table(...), sensitive = TRUE)`"
    );
    assert_eq!(
        texts(json!({"kind": "table_of", "of": "ns::Patient"})),
        "the field `labs` must be sensitive as a whole, since it stores a table of `ns::Patient`, whose field `crp` is sensitive, and a data frame prints every value; write `field(type_table(...), sensitive = TRUE)`, or declare the field with a table type of new_table_type()"
    );
    assert_eq!(
        texts(json!({"kind": "matrix_of", "of": "ns::Patient"})),
        "the field `labs` must be sensitive as a whole, since it stores a matrix of `ns::Patient`, whose field `crp` is sensitive, and a matrix prints every value; write `field(type_matrix(...), sensitive = TRUE)`"
    );
}

/// The registry refuses a field that holds a table of a struct of another
/// namespace with a sensitive field. A struct declared again with one after
/// the field's type is found at the next value of that type, and at the check
/// of its namespace.
#[test]
fn a_struct_of_another_namespace_with_a_sensitive_field_is_found() {
    use rtemis_r8::registry::Registry;
    let ty = |v: Value| -> TypeDef {
        let doc = json!({"$ir": 1, "namespace": "ns", "types": [v]});
        let doc: IrDocument = common::from_value(doc, &NoLookup).unwrap();
        doc.types.into_iter().next().unwrap()
    };
    let patient = |sensitive: bool| {
        ty(
            json!({"kind": "struct", "name": "Patient", "version": 1, "fields": [
                {"name": "crp", "type": {"kind": "double"}, "sensitive": sensitive}
            ]}),
        )
    };
    let of = json!({"kind": "table_of", "of": "base::Patient"});
    let fit = |sensitive: bool| {
        ty(
            json!({"kind": "struct", "name": "Fit", "version": 1, "fields": [
                {"name": "labs", "type": of, "sensitive": sensitive}
            ]}),
        )
    };
    let (base, ns) = (Name::new("base").unwrap(), Name::new("ns").unwrap());
    let codes = |e: Vec<rtemis_r8::ir::DeclError>| e.iter().map(|e| e.code).collect::<Vec<_>>();

    let r = Registry::new();
    r.declare_type(&base, patient(true)).unwrap();
    let out = r.type_outcome(&ns, fit(false)).unwrap();
    assert_eq!(codes(out.problems), ["field_table_sensitive"]);
    let out = r.declare_type(&ns, fit(true)).unwrap();
    assert!(out.problems.is_empty());

    let r = Registry::new();
    r.declare_type(&base, patient(false)).unwrap();
    assert!(r.declare_type(&ns, fit(false)).unwrap().problems.is_empty());
    let value = json!({"labs": {"$length": 1, "crp": [7319.5]}});
    let q = QualifiedName::parse("ns::Fit").unwrap();
    let check = || {
        let docs = r.snapshot();
        validate(&value, &q, &*docs)
    };
    assert_eq!(check(), []);
    let namespaces = ["ns".to_string()];
    assert!(r.check_namespaces(&namespaces).is_empty());

    r.declare_type(&base, patient(true)).unwrap();
    let found = check();
    assert_eq!(found.len(), 1, "{found:?}");
    assert_eq!(
        (found[0].code, &*found[0].path),
        ("declaration_changed", "/labs")
    );
    let message = &found[0].message;
    assert!(
        message.contains("whose field `crp` is sensitive since `base::Patient` was declared again"),
        "{message}"
    );
    assert!(!message.contains("7319"));
    let problems = r.check_namespaces(&namespaces);
    assert_eq!(
        codes(problems.into_iter().map(|(_, e)| e).collect()),
        ["field_table_sensitive"]
    );
    // An argument of the same type is no field, and stays accepted.
    let of = FieldType::TableOf {
        of: QualifiedName::parse("base::Patient").unwrap(),
    };
    let docs = r.snapshot();
    let found = check_field_access(
        Json::new(&value["labs"]),
        &of,
        &*docs,
        &mut RuleCache::new(),
        Options::default(),
    );
    assert!(found.errors.is_empty(), "{:?}", found.errors);
}

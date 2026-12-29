//! `struct`, the declaration of a type with its fields and its rules.

use rtemis_r8::problem::Neutral;
use rtemis_r8_lang::{
    AttributeValue, SourceSpan, StatementKind, Struct, format, parse, statements,
};

const SVM: &str = "\
/// The fit of the pilot.
#[version(2)]
#[extension(\"lab:owner\", \"biomarkers\")]
struct Svm {
  /// Linear unless the data ask for more.
  kernel: string = \"linear\",
  #[extension(\"lab:search\", {min: 0.01, steps: 10})]
  #[extension(\"lab:tunable\", true)]
  cost: double(exclusive_min = 0) = 1,
  optional class_weights: Array<double(min = 0)>,

  #[sensitive]
  #[unit(\"years\")]
  #[description(\"The age at the first visit.\")]
  age: integer,
  #[resolve(context)]
  optional n_features: integer(min = 1),
  #[resolve(compute = 1 / cost)]
  optional scale: double(allow_missing = true),

  rules {
    @adult
    /// Above it, the solver does not converge.
    bounded = rule(cost < 1000)
    # Both sides.
    rule(n_features > 0, when = cost > 1)
  }
}
";

fn at(text: &str, span: SourceSpan) -> &str {
    &text[span.start as usize..span.end as usize]
}

fn declared(text: &str) -> Struct {
    let script = parse(text).unwrap_or_else(|e| panic!("{text}: {e}"));
    match script.statements()[0].kind() {
        StatementKind::Struct(s) => s.clone(),
        k => panic!("{k:?}"),
    }
}

#[test]
fn a_struct_holds_its_fields_and_its_rules() {
    let svm = declared(SVM);
    assert_eq!(svm.name().name(), "Svm");
    let [version, owner] = svm.attributes() else {
        panic!("{svm:?}")
    };
    assert_eq!(version.value(), &AttributeValue::Version(2));
    assert_eq!(at(SVM, version.span()), "#[version(2)]");
    let AttributeValue::Extension { key, value } = owner.value() else {
        panic!("{owner:?}")
    };
    assert_eq!(
        (&**key, at(SVM, value.span())),
        ("lab:owner", "\"biomarkers\"")
    );

    let names = svm.fields().iter().map(|f| f.name().name());
    let names: Vec<_> = names.collect();
    let expected = [
        "kernel",
        "cost",
        "class_weights",
        "age",
        "n_features",
        "scale",
    ];
    assert_eq!(names, expected);
    let optional = svm.fields().iter().filter(|f| f.is_optional());
    let optional: Vec<_> = optional.map(|f| f.name().name()).collect();
    assert_eq!(optional, ["class_weights", "n_features", "scale"]);
    let kernel = &svm.fields()[0];
    let rationale = kernel.rationale().map(|r| r.text());
    assert_eq!(rationale, Some("Linear unless the data ask for more."));
    let default = kernel.default().map(|v| at(SVM, v.span()));
    assert_eq!(default, Some("\"linear\""));
    assert_eq!(at(SVM, svm.fields()[2].ty().span), "Array<double(min = 0)>");
    let of = |n: usize| -> Vec<&AttributeValue> {
        let attributes = svm.fields()[n].attributes().iter();
        attributes.map(|a| a.value()).collect()
    };
    assert_eq!(of(1).len(), 2);
    let described = AttributeValue::String("The age at the first visit.".into());
    let years = AttributeValue::String("years".into());
    assert_eq!(of(3), [&AttributeValue::Flag, &years, &described]);
    assert_eq!(of(4), [&AttributeValue::Context]);
    assert!(matches!(of(5)[..], [AttributeValue::Compute(e)] if at(SVM, e.span()) == "1 / cost"));

    let rules: Vec<_> = svm
        .rules()
        .iter()
        .map(|r| (r.name().map(|n| n.name()), at(SVM, r.value().span())))
        .collect();
    let expected = [
        (Some("adult"), "@adult"),
        (Some("bounded"), "rule(cost < 1000)"),
        (None, "rule(n_features > 0, when = cost > 1)"),
    ];
    assert_eq!(rules, expected);
    let rationale = svm.rules()[1].rationale().map(|r| r.text());
    assert_eq!(rationale, Some("Above it, the solver does not converge."));
    let script = parse(SVM).expect("a script");
    let rationale = script.statements()[0].rationale().map(|r| r.text());
    assert_eq!(rationale, Some("The fit of the pilot."));
}

#[test]
fn a_struct_can_hold_little() {
    assert!(declared("struct Linear {}").fields().is_empty());
    let one = declared("struct A { rules { rule(1 > 0) } }");
    assert_eq!((one.fields().len(), one.rules().len()), (0, 1));
    assert!(
        declared("struct A { a: double, rules {} }")
            .rules()
            .is_empty()
    );
    // The words of a declaration name a field where a type follows them.
    let words = declared("struct A { optional: double, rules: double, struct: B }");
    let names: Vec<_> = words.fields().iter().map(|f| f.name().name()).collect();
    assert_eq!(names, ["optional", "rules", "struct"]);
    assert!(declared("struct A { optional optional: B }").fields()[0].is_optional());
}

#[test]
fn a_struct_has_one_layout() {
    assert_eq!(format(SVM).as_deref(), Ok(SVM));
    let typed = "#[ version(2) ] # a\n#[extension(\"k:a\",{a:[1,2],b:-1})]struct A{ # b\n\
                 # c\na:double=1, optional b:B, # d\n\n\nrules{ # e\n\n@f\n\n\n# g\nh=rule( a>1 )\n# i\n}\n}\nb=1";
    let expected = "#[version(2)]  # a\n#[extension(\"k:a\", {a: [1, 2], b: -1})]\nstruct A {  # b\n  \
                    # c\n  a: double = 1,\n  optional b: B,  # d\n\n  rules {  # e\n    @f\n\n    \
                    # g\n    h = rule(a > 1)\n    # i\n  }\n}\nb = 1\n";
    assert_eq!(format(typed).as_deref(), Ok(expected));
    assert_eq!(format("struct A { }").as_deref(), Ok("struct A {}\n"));
    assert_eq!(
        format("struct A { rules { } }").as_deref(),
        Ok("struct A {\n  rules {}\n}\n")
    );
    let long = format!(
        "#[extension(\"lab:search\", {{first: \"{0}\", second: \"{0}\"}})]\nstruct A {{}}\n",
        "x".repeat(30)
    );
    let new = format(&long).expect("a layout");
    assert!(new.lines().all(|l| l.chars().count() <= 80), "{new}");
}

/// The refusal of each text: its code and the part that it marks.
#[test]
fn a_wrong_struct_is_refused_at_its_place() {
    for (text, code, place) in [
        ("struct { a: double }", "token_unexpected", "{"),
        ("struct A", "token_unexpected", ""),
        ("struct A(a: double)", "token_unexpected", "("),
        ("struct if { a: double }", "name_not_identifier", "if"),
        ("struct A { a }", "token_unexpected", "a"),
        ("struct A { 1: double }", "token_unexpected", "1"),
        ("struct A { a: double b: double }", "token_unexpected", "b"),
        ("struct A { a: double, a: File }", "entry_repeated", "a"),
        (
            "struct A { true: double }",
            "entry_backticks_required",
            "true",
        ),
        (
            "struct A { a: Option<B> }",
            "field_type_optional",
            "Option<B>",
        ),
        (
            "struct A { a: optional(B) }",
            "field_type_optional",
            "optional(B)",
        ),
        (
            "struct A { optional a: B = 1 }",
            "field_optional_default",
            "=",
        ),
        (
            "struct A { a: double rules {} }",
            "token_unexpected",
            "rules",
        ),
        ("struct A { rules {}, a: double }", "token_unexpected", ","),
        ("struct A { rules { a > 1 } }", "rule_form", "a > 1"),
        ("struct A { rules { @a.b } }", "rule_form", "@a.b"),
        ("struct A { rules { a = @b } }", "rule_form", "@b"),
        ("struct A { rules { a = b(c) } }", "rule_form", "b(c)"),
        (
            "struct A { rules { rule(a), rule(b) } }",
            "token_unexpected",
            ",",
        ),
        (
            "struct A { rules { rule(a) rule(b) } }",
            "token_unexpected",
            "rule",
        ),
        (
            "struct A { rules {\n@a\na = rule(b)\n} }",
            "entry_repeated",
            "a",
        ),
        (
            "struct A { #[version(1)] a: B }",
            "attribute_unknown",
            "version",
        ),
        ("#[unit(\"mg\")]\nstruct A {}", "attribute_unknown", "unit"),
        (
            "#[version(1)]\n#[version(2)]\nstruct A {}",
            "attribute_repeated",
            "version",
        ),
        (
            "#[extension(\"a:b\", 1)] #[extension(\"a:b\", 2)] struct A {}",
            "attribute_repeated",
            "extension",
        ),
        ("#[version(0)] struct A {}", "attribute_value", "version"),
        ("#[version(1.0)] struct A {}", "attribute_value", "version"),
        ("#[version] struct A {}", "attribute_value", "version"),
        (
            "#[extension(\"a:b\")] struct A {}",
            "attribute_value",
            "extension",
        ),
        (
            "#[extension(a, 1)] struct A {}",
            "attribute_value",
            "extension",
        ),
        (
            "struct A { #[sensitive(true)] a: B }",
            "attribute_value",
            "sensitive",
        ),
        (
            "struct A { #[resolve] optional a: B }",
            "attribute_value",
            "resolve",
        ),
        (
            "struct A { #[resolve(b)] optional a: B }",
            "attribute_value",
            "resolve",
        ),
        (
            "struct A { #[resolve(compute)] optional a: B }",
            "attribute_value",
            "resolve",
        ),
        (
            "struct A { #[resolve(compute = )] optional a: B }",
            "rule_syntax",
            ")",
        ),
        ("#[version(1)]\na = 1", "attribute_misplaced", "#["),
        (
            "#[version(1)]\nworkflow w(x: File) -> File { f(x) }",
            "attribute_misplaced",
            "#[",
        ),
        (
            "#[version(1)]\n/// a\nstruct A {}",
            "triple_slash_misplaced",
            "/// a",
        ),
        ("/// a\n\nstruct A {}", "triple_slash_misplaced", "/// a"),
        (
            "struct A { /// a\nb: B }",
            "triple_slash_misplaced",
            "/// a",
        ),
        (
            "struct A { b: B /// a\n}",
            "triple_slash_misplaced",
            "/// a",
        ),
        (
            "struct A {\n/// a\nrules {} }",
            "triple_slash_misplaced",
            "/// a",
        ),
        (
            "struct A { rules {\n/// a\nrule(b)\n} }",
            "triple_slash_misplaced",
            "/// a",
        ),
        (
            "struct A { rules {\n/// a\n} }",
            "triple_slash_misplaced",
            "/// a",
        ),
        (
            "struct A { rules {\nrule(b) /// a\n} }",
            "triple_slash_misplaced",
            "/// a",
        ),
        ("const A = 1\nstruct A {}", "constant_repeated", "A"),
        (
            "workflow w(x: File) -> File { struct A {} }",
            "declaration_in_workflow",
            "struct",
        ),
    ] {
        let e = parse(text).expect_err(text);
        let record = e.record(text, &Neutral);
        assert_eq!(record.code, code, "{text}\n{}", record.render(&Neutral));
        assert_eq!(at(text, e.span()), place, "{text}");
        // An editor refuses the same part and leaves the statements around it.
        if code != "constant_repeated" {
            let read = statements(text);
            let refused = read.iter().filter(|s| s.error().is_some()).count();
            assert_eq!(refused, 1, "{text}: {read:?}");
        }
    }
}

/// A refused struct below its attributes is one statement.
#[test]
fn a_refused_struct_leaves_the_statements_around_it() {
    let text = "a = 1\n#[version(2)]\n#[version(3)]\nstruct A {\n  b: C,\n}\nd = 2";
    let read = statements(text);
    let places: Vec<_> = read.iter().map(|s| at(text, s.span())).collect();
    let refused = "#[version(2)]\n#[version(3)]\nstruct A {\n  b: C,\n}";
    assert_eq!(places, ["a = 1", refused, "d = 2"]);
}

#[test]
fn a_refusal_states_what_to_write() {
    for (text, stated) in [
        (
            "struct A { a }",
            "The field `a` must have a type after its name. [token_unexpected]",
        ),
        (
            "struct A { a: optional(B) }",
            "The field `a` must have the word `optional` before its name, not in its type. \
             [field_type_optional]",
        ),
        (
            "struct A { optional a: B = 1 }",
            "The field `a` must have either the word `optional` or a default. \
             [field_optional_default]",
        ),
        (
            "struct A { rules { a > 1 } }",
            "Each line of the block `rules` must hold one rule, written with `rule()`. [rule_form]",
        ),
        (
            "struct A { rules {}, a: B }",
            "The block `rules` must stand below every field, without a comma after it. \
             [token_unexpected]",
        ),
        (
            "struct A\n{\n  a: B,\n}",
            "`{` must stand on the line of the name of the struct, after the name. \
             [token_unexpected]",
        ),
        (
            "#[unit(\"mg\")]\na = 1",
            "An attribute must stand directly above a `struct`, a `table`, or an `enum`, above \
             a field, a column, or a variant, or above an argument of the block `args`. [attribute_misplaced]",
        ),
        (
            "#[extension(\"a:b\", 1)] #[extension(\"a:b\", 2)] struct A {}",
            "The extension `a:b` must be written once above a name. [attribute_repeated]",
        ),
        (
            "struct A { #[sensitive(true)] a: B }",
            "The attribute `sensitive` must be written without parentheses. [attribute_value]",
        ),
        (
            "struct A { #[resolve] a: B }",
            "The attribute `resolve` must state in parentheses where the value of the field comes \
             from. [attribute_value]",
        ),
        (
            "#[unit(\"mg\")] struct A {}",
            "The attribute `unit` must stand above a field, a column, or an argument of the \
             block `args`. [attribute_unknown]",
        ),
        (
            "struct A { #[version(1)] a: B }",
            "The attribute `version` must stand above a `struct`, a `table`, or an `enum`. \
             [attribute_unknown]",
        ),
        (
            "args { #[sensitive] a: B }",
            "The attribute `sensitive` must stand above a field of a `struct` or a column of a \
             `table`. [attribute_unknown]",
        ),
        (
            "args { #[extension(\"a:b\", 1)] a: B }",
            "The attribute `extension` must stand above a `struct`, a `table`, or an `enum`, or \
             above a field or a column. [attribute_unknown]",
        ),
        ("#[version(1)]", "such as `struct Visit { day: integer }`"),
    ] {
        let e = parse(text).expect_err(text);
        let message = e.record(text, &Neutral).render(&Neutral);
        assert!(message.contains(stated), "{message}");
    }
}

#[test]
fn an_open_struct_is_incomplete() {
    for text in [
        "#[version(2)]",
        "#[version(2)]\n#[extension(\"a:b\",",
        "struct A {",
        "struct A {\n  a: B,",
        "struct A {\n  /// a",
        "struct A {\n  #[sensitive]",
        "struct A {\n  rules {",
        "struct A {\n  rules {\n    a = rule(b)",
        "struct A {\n  rules {\n    /// a",
        "struct A {\n  rules {\n  }",
    ] {
        assert!(parse(text).expect_err(text).is_incomplete(), "{text}");
    }
}

/// The lines of `///` make no difference between two structs, and each other part does.
#[test]
fn a_struct_is_the_same_wherever_it_stands() {
    let is_same = |a: &str, b: &str| {
        let [a, b] = [a, b].map(|t| parse(t).expect(t).statements()[0].clone());
        a.is_same(&b)
    };
    let one =
        "#[version(2)] struct A { #[extension(\"a:b\", 1)] a: B = 1, rules { c = rule(a > 1) } }";
    let apart = "/// d\n#[version(2)]\nstruct A {\n  /// e\n  #[extension(\"a:b\", 1)]\n  a: B = 1, # f\n\n  \
                 rules {\n    /// g\n    c = rule(a > 1)\n  }\n}";
    assert!(is_same(one, apart));
    for (from, to) in [
        ("version(2)", "version(3)"),
        ("struct A", "struct D"),
        ("a:b", "a:c"),
        ("\", 1)", "\", 2)"),
        ("a: B = 1", "optional a: B"),
        ("a: B = 1", "a: B = 2"),
        ("c = rule", "d = rule"),
        ("a > 1", "a > 2"),
    ] {
        let other = one.replacen(from, to, 1);
        assert!(!is_same(one, &other), "{other}");
    }
}

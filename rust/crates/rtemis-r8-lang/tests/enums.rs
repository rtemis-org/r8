//! `enum`, the declaration of a type of variants; `struct` with a parent; `type`, a name of a
//! type; and a variant as a value.

use rtemis_r8::problem::Neutral;
use rtemis_r8_lang::{
    SourceSpan, StatementKind, ValueKind, VariantKind, format, parse, statements,
};

const KERNEL: &str = "\
/// The kernels that the pilot compared.
#[tag(\"kind\")]
#[version(2)]
enum Kernel {
  /// The default of most packages.
  #[description(\"No parameters\")]
  Linear,
  Polynomial {
    degree: integer(min = 1) = 3,

    rules {
      low = rule(degree < 10)
    }
  },
  Rbf(RbfKernel),
  Custom(kernels::Custom),
}
";

const FITTED: &str = "\
struct Fitted extends models::Svm {
  /// Ten times the default converged.
  override cost = 10,
  #[sensitive]
  override class_weights,
  folds: Table {
    #[unit(\"s\")]
    time: double,
  },
  #[description(\"The kernel of the fit\")]
  override kernel = Kernel::Linear,
  override scale = nothing,

  rules {
    rule(cost > 1)
  }
}
";

fn at(text: &str, span: SourceSpan) -> &str {
    &text[span.start as usize..span.end as usize]
}

fn first(text: &str) -> StatementKind {
    let script = parse(text).unwrap_or_else(|e| panic!("{text}: {e}"));
    script.statements()[0].kind().clone()
}

#[test]
fn an_enum_holds_its_variants() {
    let StatementKind::Enum(kernel) = first(KERNEL) else {
        panic!("no enum")
    };
    assert_eq!(kernel.name().name(), "Kernel");
    assert_eq!((kernel.tag(), kernel.attributes().len()), (Some("kind"), 2));
    let [linear, polynomial, rbf, custom] = kernel.variants() else {
        panic!("{kernel:?}")
    };
    assert_eq!(
        (linear.name().name(), linear.kind()),
        ("Linear", &VariantKind::Unit)
    );
    assert_eq!(linear.attributes().len(), 1);
    let rationale = linear.rationale().map(|r| r.text());
    assert_eq!(rationale, Some("The default of most packages."));
    let VariantKind::Fields(of) = polynomial.kind() else {
        panic!("{polynomial:?}")
    };
    assert_eq!((of.fields().len(), of.rules().len()), (1, 1));
    assert!(of.fields()[0].default().is_some());
    for (variant, name) in [(rbf, "RbfKernel"), (custom, "kernels::Custom")] {
        let VariantKind::Struct(of) = variant.kind() else {
            panic!("{variant:?}")
        };
        assert_eq!(of.to_string(), name);
    }
}

#[test]
fn a_struct_changes_the_fields_of_its_parent() {
    let StatementKind::Struct(fitted) = first(FITTED) else {
        panic!("no struct")
    };
    let parent = fitted.parent().map(ToString::to_string);
    assert_eq!(parent.as_deref(), Some("models::Svm"));
    assert_eq!((fitted.fields().len(), fitted.rules().len()), (1, 1));
    let changes: Vec<_> = fitted
        .overrides()
        .iter()
        .map(|o| {
            let default = o.default().map(|v| at(FITTED, v.span()));
            (o.name().name(), default, o.attributes().len())
        })
        .collect();
    let expected = [
        ("cost", Some("10"), 0),
        ("class_weights", None, 1),
        ("kernel", Some("Kernel::Linear"), 1),
        ("scale", Some("nothing"), 0),
    ];
    assert_eq!(changes, expected);
    assert!(fitted.overrides()[0].rationale().is_some());
}

#[test]
fn a_type_has_a_name() {
    let text = "type Dose =\n  Array<double(min = 0)>";
    let StatementKind::Type(dose) = first(text) else {
        panic!("no type")
    };
    assert_eq!(dose.name().name(), "Dose");
    assert_eq!(at(text, dose.ty().span), "Array<double(min = 0)>");
    let StatementKind::Type(folds) = first("type Folds = open Table { fold: integer }") else {
        panic!("no type")
    };
    assert_eq!(folds.tables()[0].columns().len(), 1);
}

/// The words of the declarations stay names of values and of fields.
#[test]
fn the_words_of_declarations_are_names() {
    for text in [
        "type = 1",
        "type |> f()",
        "type(a)",
        "extends = 1",
        "override = 1",
    ] {
        let kind = first(text);
        assert!(
            matches!(
                kind,
                StatementKind::Binding { .. } | StatementKind::Value(_)
            ),
            "{kind:?}"
        );
    }
    let text = "struct A { override: B, extends: B, enum: B, type: B }";
    let StatementKind::Struct(words) = first(text) else {
        panic!("no struct")
    };
    assert_eq!((words.fields().len(), words.overrides().len()), (4, 0));
}

#[test]
fn a_variant_is_a_value() {
    for (text, of, name) in [
        ("Kernel::Linear", "Kernel", "Linear"),
        ("trial::Kernel::Linear", "trial::Kernel", "Linear"),
    ] {
        let StatementKind::Value(v) = first(text) else {
            panic!("{text}")
        };
        assert_eq!(at(text, v.span()), text);
        let ValueKind::Variant { of: read, name: n } = v.kind() else {
            panic!("{v:?}")
        };
        assert_eq!((&*read.to_string(), n.name()), (of, name));
    }
    // The namespace of a function begins with a small letter.
    assert!(parse("stats::scaled").is_err());
    let is_call = |text| matches!(first(text), StatementKind::Value(v) if matches!(v.kind(), ValueKind::Call(_)));
    assert!(is_call("Kernel::Polynomial(degree = 3)"));
    for text in [
        "f(kernel = Kernel::Linear)",
        "[Kernel::Linear, Kernel::Other]",
    ] {
        parse(text).unwrap_or_else(|e| panic!("{text}: {e}"));
    }
}

#[test]
fn the_declarations_have_one_layout() {
    let named = "type Dose = double(min = 0)\n\ntype Folds = Table {\n  fold: integer,\n}\n";
    for text in [KERNEL, FITTED, named] {
        assert_eq!(format(text).as_deref(), Ok(text));
    }
    for (typed, expected) in [
        (
            "enum  A{B,C{a:D=1},E( f ::G )}",
            "enum A {\n  B,\n  C {\n    a: D = 1,\n  },\n  E(f::G),\n}\n",
        ),
        ("enum A{}", "enum A {}\n"),
        (
            "struct A extends  b :: C{override a=B :: D,#[sensitive]override c}",
            "struct A extends b::C {\n  override a = B::D,\n  #[sensitive]\n  override c,\n}\n",
        ),
        ("type A=\nArray<B>", "type A = Array<B>\n"),
    ] {
        assert_eq!(format(typed).as_deref(), Ok(expected));
        let [a, b] = [typed, expected].map(|t| parse(t).expect(t).statements()[0].clone());
        assert!(a.is_same(&b), "{typed}");
    }
}

/// The refusal of each text: its code and the part that it marks.
#[test]
fn a_wrong_declaration_is_refused_at_its_place() {
    for (text, code, place) in [
        ("enum { A }", "token_unexpected", "{"),
        ("enum A", "token_unexpected", ""),
        ("enum A { 1 }", "token_unexpected", "1"),
        ("enum A { B C }", "token_unexpected", "C"),
        ("enum A { B, B }", "entry_repeated", "B"),
        ("enum A { B() }", "variant_form", ")"),
        ("enum A { B(C, D) }", "variant_form", ","),
        ("enum A { B(c: D) }", "variant_form", ":"),
        ("enum A { B { c } }", "token_unexpected", "c"),
        ("enum A { B { unique c: D } }", "field_unique", "unique"),
        (
            "enum A { B { override c = 1 } }",
            "override_without_parent",
            "c",
        ),
        ("enum A { #[unit(\"mg\")] B }", "attribute_unknown", "unit"),
        ("#[tag(\"kind\")]\nstruct A {}", "attribute_unknown", "tag"),
        ("#[tag]\nenum A {}", "attribute_value", "tag"),
        ("struct A extends { b: C }", "token_unexpected", "{"),
        ("struct A extends B", "token_unexpected", ""),
        (
            "struct A { override b = 1 }",
            "override_without_parent",
            "b",
        ),
        ("table A { override b = 1 }", "override_without_parent", "b"),
        (
            "struct A extends B { override c: D = 1 }",
            "override_with_type",
            ":",
        ),
        (
            "struct A extends B { override c }",
            "override_without_change",
            "c",
        ),
        (
            "struct A extends B { override c = 1, c: D }",
            "entry_repeated",
            "c",
        ),
        (
            "struct A extends B { c: D, override c = 1 }",
            "entry_repeated",
            "c",
        ),
        (
            "struct A extends B { override c = 1, override c = 2 }",
            "entry_repeated",
            "c",
        ),
        (
            "struct A extends B { #[unit(\"mg\")] override c = 1 }",
            "attribute_unknown",
            "unit",
        ),
        ("type Dose", "token_unexpected", ""),
        ("type Dose { a: B }", "token_unexpected", "{"),
        (
            "#[version(1)]\ntype Dose = double",
            "attribute_misplaced",
            "#[",
        ),
        ("const A = 1\nenum A { B }", "constant_repeated", "A"),
        ("const A = 1\ntype A = B", "constant_repeated", "A"),
        (
            "workflow w(x: File) -> File { enum A { B } }",
            "declaration_in_workflow",
            "enum",
        ),
        (
            "workflow w(x: File) -> File { type A = B }",
            "declaration_in_workflow",
            "type",
        ),
        ("enum A { /// b\nB }", "triple_slash_misplaced", "/// b"),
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

#[test]
fn a_refusal_states_what_to_write() {
    for (text, stated) in [
        (
            "struct A { override b = 1 }",
            "`override` must stand in a `struct` that extends another struct, as in \
             `struct Fitted extends Svm`. [override_without_parent]",
        ),
        (
            "struct A extends B { override c: D }",
            "The field `c` must keep the type that it has in the struct after `extends`. \
             [override_with_type]",
        ),
        (
            "struct A extends B { override c }",
            "`override` before `c` must state what changes in the field. \
             [override_without_change]",
        ),
        (
            "enum A { B(C, D) }",
            "The variant `B` must have the name of one struct in its parentheses. [variant_form]",
        ),
        (
            "#[tag(\"kind\")]\nstruct A {}",
            "The attribute `tag` must stand above an `enum`. [attribute_unknown]",
        ),
        (
            "#[tag]\nenum A {}",
            "The attribute `tag` must have one string of one line in parentheses after it. \
             [attribute_value]",
        ),
        ("metadata {title: Kernel::Linear}", "`Kernel::Linear`"),
    ] {
        let e = parse(text).expect_err(text);
        let message = e.record(text, &Neutral).render(&Neutral);
        assert!(message.contains(stated), "{message}");
    }
}

#[test]
fn an_open_declaration_is_incomplete() {
    for text in [
        "enum A {",
        "#[tag(\"kind\")]\nenum A {\n  B,",
        "enum A {\n  B {",
        "enum A {\n  B(",
        "enum A {\n  B(C",
        "struct A extends B {\n  override c",
        "struct A extends B {\n  override c =",
        "type A =",
    ] {
        assert!(parse(text).expect_err(text).is_incomplete(), "{text}");
    }
}

/// The lines of `///` make no difference between two declarations, and each other part does.
#[test]
fn a_declaration_is_the_same_wherever_it_stands() {
    let is_same = |a: &str, b: &str| {
        let [a, b] = [a, b].map(|t| parse(t).expect(t).statements()[0].clone());
        a.is_same(&b)
    };
    let of_enum = "#[tag(\"a\")] enum B { #[description(\"c\")] D, E { f: G }, H(I) }";
    let apart = "#[tag(\"a\")]\nenum B {\n  /// j\n  #[description(\"c\")]\n  D,\n  E { f: G },\n  H(I),\n}";
    assert!(is_same(of_enum, apart));
    let of_struct = "struct A extends b::C { #[sensitive] override d = E::F, override g = 1 }";
    for (one, from, to) in [
        (of_enum, "\"a\"", "\"b\""),
        (of_enum, "enum B", "enum C"),
        (of_enum, "\"c\"", "\"d\""),
        (of_enum, "D,", "J,"),
        (of_enum, "E { f: G }", "E"),
        (of_enum, "f: G", "f: J"),
        (of_enum, "H(I)", "H(J)"),
        (of_struct, " extends b::C", " extends C"),
        (of_struct, "b::C", "b::D"),
        (of_struct, "#[sensitive] ", ""),
        (of_struct, "E::F", "E::G"),
        (of_struct, "g = 1", "g = nothing"),
        ("type A = B", "A", "C"),
        ("type A = B", "B", "C"),
        ("type A = Table { b: C }", "C", "D"),
    ] {
        let other = one.replacen(from, to, 1);
        assert!(!is_same(one, &other), "{other}");
    }
}

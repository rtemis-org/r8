//! `#[r8(extends)]` and `#[r8(extensible)]`: a derived child declares what
//! the lowering of the same child gives, encodes flat, validates with its
//! ancestors' rules, and implements the interface traits of its ancestors.
//! spec: R8/class-system#types-declared-in-rust
#![cfg(feature = "macros")]

use rtemis_r8::R8;
use rtemis_r8::derive::{FieldValue, R8 as _, Subtype};
use rtemis_r8::ir::{
    FieldDef, InheritedChange, Literal, StructDef, TypeDef, check_document, extend,
};
use rtemis_r8::name::{Name, QualifiedName};
use rtemis_r8::registry::Registry;
use rtemis_r8::rules::TypeLookup;
use serde_json::json;

/// A numeric range.
#[derive(R8, Debug, Clone, PartialEq)]
#[r8(namespace = "demo", version = 1, extensible)]
#[r8(rule(
    id = "ordered",
    invariant = r#"{"<=": [{"val": ["lo"]}, {"val": ["hi"]}]}"#
))]
pub struct Range {
    /// The lower end.
    pub lo: f64,
    /// The upper end.
    #[r8(default = "10")]
    pub hi: f64,
    pub unit: Option<String>,
}

/// A labeled range.
#[derive(R8, Debug, Clone, PartialEq)]
#[r8(namespace = "demo", version = 2, extensible)]
#[r8(rule(id = "labeled", invariant = r#"{"!==": [{"val": ["label"]}, ""]}"#))]
pub struct Window {
    #[r8(
        extends,
        inherited(
            lo(default = "0"),
            hi(sensitive, description = "The upper end of the window."),
            unit(default = r#""s""#),
        )
    )]
    pub base: Range,
    /// The label.
    pub label: String,
}

/// A numbered window.
#[derive(R8, Debug, Clone, PartialEq)]
#[r8(namespace = "demo", version = 1)]
pub struct Pane {
    #[r8(extends, inherited(unit(default = "null")))]
    pub window: Window,
    #[r8(min = 1, default = "1")]
    pub number: i32,
}

fn pane() -> Pane {
    Pane {
        window: Window {
            base: Range {
                lo: 1.0,
                hi: 4.0,
                unit: None,
            },
            label: "w".into(),
        },
        number: 3,
    }
}

fn struct_of<T: rtemis_r8::derive::R8>() -> StructDef {
    match T::type_def() {
        TypeDef::Struct(s) => s,
        _ => panic!("a struct"),
    }
}

/// The members a child adds, as a declaration of its own.
fn own(s: &StructDef) -> StructDef {
    let mut out = s.clone();
    out.fields.retain(|f| f.inherited_from.is_none());
    out.rules.retain(|r| r.inherited_from.is_none());
    out.extends = None;
    out
}

fn change(name: &str, default: Option<Option<Literal>>) -> InheritedChange {
    InheritedChange {
        name: Name::new(name).unwrap(),
        default: default.map(|d| d.map(Box::new)),
        sensitive: false,
        description: None,
    }
}

#[test]
fn a_derived_child_is_the_lowering_of_its_own_members() {
    let (range, window, pane) = (
        struct_of::<Range>(),
        struct_of::<Window>(),
        struct_of::<Pane>(),
    );
    let mut lowered = own(&window);
    let hi = InheritedChange {
        sensitive: true,
        description: Some("The upper end of the window.".into()),
        ..change("hi", None)
    };
    extend(
        &mut lowered,
        &Range::qualified_name(),
        &range,
        &[
            change("lo", Some(Some(Literal::double(0.0)))),
            hi,
            change("unit", Some(Some(Literal::Character("s".into())))),
        ],
    )
    .unwrap();
    assert_eq!(window, lowered);
    let mut lowered = own(&pane);
    extend(
        &mut lowered,
        &Window::qualified_name(),
        &window,
        &[change("unit", Some(None))],
    )
    .unwrap();
    assert_eq!(pane, lowered);
    let names: Vec<_> = pane.fields.iter().map(|f| f.name.as_str()).collect();
    assert_eq!(names, ["lo", "hi", "unit", "label", "number"]);
    let from: Vec<_> = pane
        .fields
        .iter()
        .map(|f| f.inherited_from.as_ref().map(|q| q.to_string()))
        .collect();
    let of = |s: &str| Some(s.to_string());
    assert_eq!(
        from,
        [
            of("demo::Range"),
            of("demo::Range"),
            of("demo::Range"),
            of("demo::Window"),
            None
        ]
    );
    let field =
        |n: &str| -> &FieldDef { pane.fields.iter().find(|f| f.name.as_str() == n).unwrap() };
    assert_eq!(field("lo").default.as_deref(), Some(&Literal::double(0.0)));
    assert_eq!(field("unit").default, None);
    assert!(field("hi").sensitive);
    assert_eq!(&*field("hi").description, "The upper end of the window.");
    assert_eq!(pane.rules.len(), 2);
}

#[test]
fn a_childs_declarations_hold_its_ancestors_and_pass_the_checks() {
    let set = Pane::declarations();
    assert_eq!(set.documents().len(), 1);
    assert_eq!(set.documents()[0].types.len(), 3);
    assert!(check_document(&set.documents()[0]).is_empty());
    assert!(set.is_subtype(&Pane::qualified_name(), &Range::qualified_name()));
    // The registry accepts them in the order of the chain.
    let r = Registry::new();
    for t in [Range::type_def(), Window::type_def(), Pane::type_def()] {
        let out = r.declare_type(&Name::new("demo").unwrap(), t).unwrap();
        assert!(out.problems.is_empty(), "{:?}", out.problems);
    }
}

/// The members of the document of `x`, without its envelope.
fn body<T: rtemis_r8::derive::R8>(x: &T) -> serde_json::Value {
    let mut v: serde_json::Value = serde_json::from_str(&x.to_document().unwrap()).unwrap();
    let m = v.as_object_mut().unwrap();
    for k in ["$type", "$types", "$declarations"] {
        m.shift_remove(k);
    }
    v
}

#[test]
fn a_child_writes_one_object_and_reads_with_its_own_defaults() {
    let p = pane();
    assert_eq!(
        body(&p),
        json!({"lo": 1, "hi": 4, "unit": null, "label": "w", "number": 3})
    );
    let text = p.to_document().unwrap();
    assert!(
        text.starts_with(r#"{"$type":"demo::Pane","$types":{"demo::Pane":1},"$declarations":{"demo::Pane":"sha256:"#),
        "{text}"
    );
    assert_eq!(Pane::from_document(&text).unwrap(), p);
    // `lo` and `unit` take the defaults of Window, `hi` that of Range.
    let w = Window::from_document(
        r#"{"$type": "demo::Window", "$types": {"demo::Window": 2}, "label": "w"}"#,
    )
    .unwrap();
    assert_eq!(
        w.base,
        Range {
            lo: 0.0,
            hi: 10.0,
            unit: Some("s".into())
        }
    );
    // Pane removed the default of `unit`.
    let p = Pane::from_document(
        r#"{"$type": "demo::Pane", "$types": {"demo::Pane": 1}, "label": "w"}"#,
    )
    .unwrap();
    assert_eq!((p.window.base.unit, p.number), (None, 1));
    let e = Pane::from_document(
        r#"{"$type": "demo::Pane", "$types": {"demo::Pane": 1}, "label": "w", "label": "x"}"#,
    )
    .unwrap_err();
    assert_eq!(e[0].code, "document_json");
}

#[test]
fn the_rules_of_ancestors_apply_to_a_child() {
    let mut p = pane();
    p.window.base.lo = 5.0;
    p.window.label = String::new();
    let rules: Vec<_> = p
        .to_document()
        .unwrap_err()
        .into_iter()
        .map(|e| e.rule.unwrap().to_string())
        .collect();
    assert_eq!(rules, ["ordered", "labeled"]);
}

#[test]
fn a_struct_is_a_subtype_of_itself_and_of_its_ancestors() {
    let p = pane();
    let range: &Range = p.upcast();
    let window: &Window = p.upcast();
    assert_eq!((range, window), (&p.window.base, &p.window));
    assert_eq!(Subtype::<Range>::upcast(range), range);
    // The ancestors' values are the child's own, not copies.
    assert!(std::ptr::eq(range, &p.window.base));
}

fn width<T: RangeLike>(x: &T) -> f64 {
    x.hi() - x.lo()
}

fn text(x: &dyn WindowLike) -> String {
    format!("{}: {} to {}", x.label(), x.lo(), x.hi())
}

#[test]
fn the_interface_trait_of_a_struct_serves_every_struct_that_extends_it() {
    let p = pane();
    assert_eq!(
        (width(&p), width(&p.window), width(&p.window.base)),
        (3.0, 3.0, 3.0)
    );
    assert_eq!(text(&p), "w: 1 to 4");
    assert_eq!(p.to_range(), p.window.base);
    assert_eq!(p.to_window(), p.window);
    let all: Vec<Box<dyn RangeLike>> = vec![
        Box::new(p.clone()),
        Box::new(p.window.clone()),
        Box::new(p.window.base.clone()),
    ];
    assert_eq!(all.iter().map(|x| *x.hi()).sum::<f64>(), 12.0);
}

/// A function that keeps the type of its argument.
fn shifted<T: RangeLike>(x: &T, by: f64) -> T {
    let range = x.to_range();
    x.with_range(Range {
        lo: range.lo + by,
        hi: range.hi + by,
        ..range
    })
}

#[test]
fn a_child_takes_another_value_of_an_ancestor() {
    let p = pane();
    let moved = shifted(&p, 2.0);
    assert_eq!((*moved.lo(), *moved.hi(), moved.number), (3.0, 6.0, 3));
    assert_eq!(moved.window.label, p.window.label);
    assert_eq!(shifted(&p.window, 2.0), moved.window);
    assert_eq!(shifted(&p.window.base, 2.0), moved.window.base);
    let window = Window {
        label: "other".into(),
        ..p.window.clone()
    };
    let renamed = p.with_window(window.clone());
    assert_eq!((renamed.window, renamed.number), (window.clone(), 3));
    assert_eq!(Subtype::<Window>::with_upcast(&p, window.clone()).number, 3);
    // A value with another value of its own type is that value.
    assert_eq!(p.window.with_window(window.clone()), window);
}

#[derive(R8, Debug, Clone, PartialEq)]
#[r8(namespace = "demo", version = 1)]
struct Twice {
    #[r8(extends)]
    base: Range,
    lo: f64,
}

#[derive(R8, Debug, Clone, PartialEq)]
#[r8(namespace = "demo", version = 1)]
struct Unknown {
    #[r8(extends, inherited(width(default = "1"), lo(default = "null")))]
    base: Range,
}

#[test]
fn a_declaration_that_cannot_extend_its_parent_panics_at_registration() {
    let message = |f: fn() -> TypeDef| {
        let p = std::panic::catch_unwind(f).unwrap_err();
        p.downcast_ref::<String>().unwrap().clone()
    };
    let twice = message(Twice::type_def);
    assert!(
        twice.starts_with("`Twice` does not extend `demo::Range`:")
            && twice.contains("field `lo` is inherited")
            && twice.contains("[duplicate_field]"),
        "{twice}"
    );
    let unknown = message(Unknown::type_def);
    assert!(
        unknown.contains("`width` is not a field of `demo::Range`")
            && unknown.contains("[inherited_unknown]")
            && unknown.contains("[default_removed]"),
        "{unknown}"
    );
    let _ = (
        Twice {
            base: pane().window.base,
            lo: 1.0,
        },
        Unknown {
            base: pane().window.base,
        },
    );
}

/// A struct of the parent's module, named by its path.
mod inner {
    use rtemis_r8::R8;

    #[derive(R8, Debug, Clone, PartialEq)]
    #[r8(namespace = "demo", version = 1, extensible)]
    pub struct Tile {
        #[r8(extends)]
        pub base: super::Range,
        /// The row.
        pub row: i32,
    }
}

/// A child of a struct whose interface trait is in another module.
#[derive(R8, Debug, Clone, PartialEq)]
#[r8(namespace = "demo", version = 1, extensible)]
struct Corner {
    #[r8(extends)]
    base: inner::Tile,
    column: i32,
}

#[test]
fn the_interface_trait_is_found_by_the_parents_path() {
    use inner::TileLike;
    let c = Corner {
        base: inner::Tile {
            base: pane().window.base,
            row: 2,
        },
        column: 3,
    };
    assert_eq!((*c.lo(), *c.row(), *c.column()), (1.0, 2, 3));
    assert_eq!(c.to_tile().base, c.to_range());
    assert_eq!(c.to_corner(), c);
}

/// Fields whose names the derive's generated code could bind.
#[derive(R8, Debug, Clone, PartialEq)]
#[r8(namespace = "demo", version = 1, extensible)]
struct Names {
    m: i32,
    v: i32,
    e: i32,
    set: i32,
    r#type: i32,
}

#[derive(R8, Debug, Clone, PartialEq)]
#[r8(namespace = "demo", version = 1)]
enum NamedVariants {
    Fields { m: i32, v: i32, e: i32, inner: i32 },
}

#[test]
fn a_field_takes_any_name() {
    let x = Names {
        m: 1,
        v: 2,
        e: 3,
        set: 4,
        r#type: 5,
    };
    assert_eq!(
        body(&x),
        json!({"m": 1, "v": 2, "e": 3, "set": 4, "type": 5})
    );
    assert_eq!(Names::from_document(&x.to_document().unwrap()).unwrap(), x);
    assert_eq!(*NamesLike::r#type(&x), 5);
    let y = NamedVariants::Fields {
        m: 1,
        v: 2,
        e: 3,
        inner: 4,
    };
    assert_eq!(
        NamedVariants::from_document(&y.to_document().unwrap()).unwrap(),
        y
    );
}

#[test]
fn a_newtype_variant_holds_a_child() {
    #[derive(R8, Debug, Clone, PartialEq)]
    #[r8(namespace = "demo", version = 1)]
    enum Figure {
        Flat(Window),
    }
    let f = Figure::Flat(pane().window);
    assert_eq!(
        body(&f),
        json!({"lo": 1, "hi": 4, "unit": null, "label": "w", "type": "Flat"})
    );
    assert_eq!(Figure::from_document(&f.to_document().unwrap()).unwrap(), f);
    let set = Figure::declarations();
    assert!(
        set.find(&QualifiedName::parse("demo::Range").unwrap())
            .is_some()
    );
}

#[path = "baseline/mod.rs"]
mod baseline;

#[test]
fn the_baseline_holds() {
    let mut b = baseline::Baseline::new("derive_extends");
    let text = b.write("pane", &pane(), None).unwrap();
    b.read::<Pane>("pane read", &text, None);
    let mut wrong = pane();
    wrong.window.base.lo = 9.0;
    wrong.window.label = String::new();
    wrong.number = 0;
    b.write("pane invalid", &wrong, None);
    wrong.number = 2;
    b.write("pane rules", &wrong, None);
    for (name, members) in [
        ("window defaults", r#""label": "w""#),
        ("window hi below lo", r#""label": "w", "lo": 3, "hi": 1"#),
        ("window unit null", r#""label": "w", "unit": null"#),
    ] {
        b.read::<Window>(
            name,
            &format!(r#"{{"$type": "demo::Window", "$types": {{"demo::Window": 2}}, {members}}}"#),
            None,
        );
    }
    for (name, members) in [
        ("pane defaults", r#""label": "w""#),
        ("pane label repeated", r#""label": "w", "label": "x""#),
        ("pane number 2.0", r#""label": "w", "number": 2.0"#),
    ] {
        b.read::<Pane>(
            name,
            &format!(r#"{{"$type": "demo::Pane", "$types": {{"demo::Pane": 1}}, {members}}}"#),
            None,
        );
    }
    let names = Names {
        m: 1,
        v: 2,
        e: 3,
        set: 4,
        r#type: 5,
    };
    let text = b.write("names", &names, None).unwrap();
    b.read::<Names>("names read", &text, None);
    let fields = NamedVariants::Fields {
        m: 1,
        v: 2,
        e: 3,
        inner: 4,
    };
    let text = b.write("named variants", &fields, None).unwrap();
    b.read::<NamedVariants>("named variants read", &text, None);
    b.check();
}

#[test]
fn a_none_field_is_a_null_member_and_an_omitted_one_reads_as_none() {
    use rtemis_r8::ir::Literal;
    let w = Window {
        base: Range {
            lo: 0.0,
            hi: 4.0,
            unit: None,
        },
        label: "w".into(),
    };
    let Ok(Literal::Record(m)) = w.to_literal() else {
        panic!("a struct's literal is a record")
    };
    let names: Vec<&str> = m.iter().map(|(k, _)| &**k).collect();
    assert_eq!(
        names,
        ["lo", "hi", "unit", "label"],
        "the base's members first"
    );
    assert_eq!(m[2].1, Literal::Null);
    assert_eq!(
        Window::from_literal(Literal::Record(m.clone())),
        Ok(w.clone())
    );
    // `from_literal()` reads an omitted member as null; the read of a
    // document fills the default first.
    let omitted: Vec<_> = m.iter().filter(|(k, _)| &**k != "unit").cloned().collect();
    assert_eq!(
        Window::from_literal(Literal::Record(omitted.into())),
        Ok(w.clone())
    );
    // A base reads its members from the members of a struct that extends it.
    let p = Pane {
        window: w.clone(),
        number: 2,
    };
    let Ok(Literal::Record(m)) = p.to_literal() else {
        panic!("a struct's literal is a record")
    };
    assert_eq!(m.last().map(|(k, _)| &**k), Some("number"));
    assert_eq!(Window::from_literal(Literal::Record(m.clone())), Ok(w));
    assert_eq!(Pane::from_literal(Literal::Record(m)), Ok(p));
}

/// A count, whose refusals quote the value.
#[derive(R8, Debug, Clone, PartialEq)]
#[r8(namespace = "demo", version = 1, extensible)]
pub struct Tally {
    pub total: i64,
}

/// A count that it marks sensitive.
#[derive(R8, Debug, Clone, PartialEq)]
#[r8(namespace = "demo", version = 1, extensible)]
pub struct Secret {
    #[r8(extends, inherited(total(sensitive)))]
    pub base: Tally,
}

/// A secret count, two levels below the count.
#[derive(R8, Debug, Clone, PartialEq)]
#[r8(namespace = "demo", version = 1)]
pub struct Deeper {
    #[r8(extends)]
    pub secret: Secret,
    pub n: i32,
}

/// A count that it does not mark.
#[derive(R8, Debug, Clone, PartialEq)]
#[r8(namespace = "demo", version = 1, extensible)]
pub struct Open {
    #[r8(extends)]
    pub base: Tally,
}

/// A count that it marks sensitive two levels below it.
#[derive(R8, Debug, Clone, PartialEq)]
#[r8(namespace = "demo", version = 1)]
pub struct Marked {
    #[r8(extends, inherited(total(sensitive)))]
    pub open: Open,
}

#[test]
fn a_field_marked_sensitive_in_inherited_withholds_its_value_at_every_level() {
    use rtemis_r8::ir::{Double, Literal};
    let big = 1_i64 << 60;
    let quoted = "1152921504606846976";
    let withheld = rtemis_r8::derive::refusal::field_refusal("total", true, "");
    let tally = Tally { total: big };
    let open = Open {
        base: tally.clone(),
    };
    assert!(tally.to_literal().unwrap_err().contains(quoted));
    assert!(open.to_literal().unwrap_err().contains(quoted));
    let secret = Secret {
        base: tally.clone(),
    };
    assert_eq!(secret.to_literal(), Err(withheld.clone()));
    let deeper = Deeper { secret, n: 1 };
    assert_eq!(deeper.to_literal(), Err(withheld.clone()));
    assert_eq!(Marked { open }.to_literal(), Err(withheld.clone()));
    // A read withholds the value as well.
    let half = Literal::Record(Box::new([(
        "total".into(),
        Literal::Double(Double::value(1.5)),
    )]));
    assert!(
        Tally::from_literal(half.clone())
            .unwrap_err()
            .contains("1.5")
    );
    assert!(
        Open::from_literal(half.clone())
            .unwrap_err()
            .contains("1.5")
    );
    assert_eq!(Secret::from_literal(half.clone()), Err(withheld.clone()));
    assert_eq!(Marked::from_literal(half), Err(withheld));
}

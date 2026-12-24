//! The words of every expectation of a value's problem, under R's syntax and
//! the host-neutral syntax: `tests/fixtures/expectations.txt` holds, for each
//! row, its label, the requirement under each syntax, and the expected noun
//! under each syntax. With `R8_UPDATE_EXPECTATIONS=1`, the test writes it.
//! spec: R8/cleanup#typed-messages

use rtemis_r8::ir::FieldType;
use rtemis_r8::name::QualifiedName;
use rtemis_r8::problem::{
    Neutral, Problem, RSyntax, StoredForm, Syntax, ValueForm, ValueKind as K, ValueRelation,
};

fn q(s: &str) -> QualifiedName {
    QualifiedName::parse(s).unwrap()
}

fn rows() -> Vec<(&'static str, Problem)> {
    let in_form = |form: Option<ValueForm>| move |kind: K| Problem::Kind { kind, form };
    let r = in_form(Some(ValueForm::R));
    let py = in_form(Some(ValueForm::Python));
    let json = in_form(Some(ValueForm::Json));
    let lit = in_form(Some(ValueForm::Literal));
    let r8 = in_form(None);
    let value_of = |of: &str, form: ValueForm, relation: Option<ValueRelation>| Problem::ValueOf {
        of: q(of),
        form: Some(form),
        relation,
    };
    let point = |relation| value_of("pkg::Point", ValueForm::R, Some(relation));
    let datetime = K::Datetime { civil_given: false };
    let civil = K::CivilDatetime {
        instant_given: false,
    };
    let factor = |ordered| K::Factor { ordered };
    vec![
        ("r.logical", r(K::Logical)),
        ("r.integer", r(K::Integer)),
        ("r.position", r(K::Position)),
        ("r.double", r(K::Double)),
        ("r.character", r(K::Character)),
        ("r.date", r(K::Date)),
        ("r.datetime", r(datetime)),
        (
            "r.datetime.civil_given",
            r(K::Datetime { civil_given: true }),
        ),
        ("r.civil_datetime", r(civil)),
        (
            "r.civil_datetime.instant_given",
            r(K::CivilDatetime {
                instant_given: true,
            }),
        ),
        ("r.atomic", r(K::Atomic)),
        ("r.zone_attribute", r(K::ZoneAttribute)),
        ("r.raw", r(K::Raw)),
        ("r.unnamed_list", r(K::UnnamedList)),
        ("r.factor", r(factor(None))),
        ("r.factor.ordered", r(factor(Some(true)))),
        ("r.factor.unordered", r(factor(Some(false)))),
        ("r.dense", r(K::Dense)),
        ("r.sparse", r(K::Sparse)),
        ("r.table", r(K::Table)),
        ("r.value", r(K::Value)),
        ("r.vec", r(K::Vec)),
        ("r.map", r(K::Map { ordered: false })),
        ("r.named_list", r(K::NamedList)),
        ("r.value_of", value_of("pkg::Point", ValueForm::R, None)),
        (
            "r.value_of.other_declaration",
            point(ValueRelation::OtherDeclaration(Box::new(
                rtemis_r8::update::OtherDeclaration {
                    name: QualifiedName::parse("pkg::Point").unwrap(),
                    changes: Vec::new(),
                    read: false,
                },
            ))),
        ),
        (
            "r.value_of.descendant",
            point(ValueRelation::Descendant("pkg::Point3".to_string())),
        ),
        (
            "r.value_of.table_for_raven",
            value_of(
                "R8::Raven",
                ValueForm::R,
                Some(ValueRelation::TableForRaven("pkg::Visits".to_string())),
            ),
        ),
        ("r.value_of.class_alone", point(ValueRelation::ClassAlone)),
        (
            "r.host_class",
            Problem::HostClass {
                class: "lm".to_string(),
                package: None,
            },
        ),
        ("python.logical", py(K::Logical)),
        ("python.integer", py(K::Integer)),
        ("python.double", py(K::Double)),
        ("python.character", py(K::Character)),
        ("python.date", py(K::Date)),
        ("python.datetime", py(datetime)),
        ("python.civil_datetime", py(civil)),
        ("python.raw", py(K::Raw)),
        ("python.vec", py(K::Vec)),
        ("python.map", py(K::Map { ordered: false })),
        ("python.dense_items", py(K::DenseItems)),
        ("python.dense_dims.1", py(K::DenseDims(1))),
        ("python.dense_dims.3", py(K::DenseDims(3))),
        ("json.logical", json(K::Logical)),
        ("json.integer", json(K::Integer)),
        ("json.double", json(K::Double)),
        ("json.character", json(K::Character)),
        ("json.date", json(K::Date)),
        ("json.datetime", json(datetime)),
        ("json.civil_datetime", json(civil)),
        ("json.raw", json(K::Raw)),
        ("json.semi_structured", json(K::SemiStructured)),
        ("json.vec", json(K::Vec)),
        ("json.map", json(K::Map { ordered: false })),
        ("json.map.ordered", json(K::Map { ordered: true })),
        ("json.map_key", json(K::MapKey)),
        ("json.level", json(K::Level)),
        ("json.dense", json(K::Dense)),
        ("json.sparse", json(K::Sparse)),
        ("json.table", json(K::Table)),
        ("json.record", json(K::Record)),
        ("json.variant_name", Problem::VariantName(q("pkg::Color"))),
        (
            "json.value_of",
            value_of("pkg::Shape", ValueForm::Json, None),
        ),
        ("literal.logical", lit(K::Logical)),
        ("literal.integer", lit(K::Integer)),
        ("literal.double", lit(K::Double)),
        ("literal.character", lit(K::Character)),
        ("literal.date", lit(K::Date)),
        ("literal.datetime", lit(datetime)),
        ("literal.civil_datetime", lit(civil)),
        ("literal.raw", lit(K::Raw)),
        ("literal.vec", lit(K::Vec)),
        ("literal.map", lit(K::Map { ordered: false })),
        ("literal.level", lit(K::Level)),
        ("literal.factor", lit(factor(None))),
        ("literal.dense", lit(K::Dense)),
        ("literal.sparse", lit(K::Sparse)),
        ("literal.table", lit(K::Table)),
        ("literal.record", lit(K::Record)),
        (
            "literal.value_of",
            value_of("pkg::Shape", ValueForm::Literal, None),
        ),
        ("r8.date", r8(K::Date)),
        ("r8.datetime", r8(datetime)),
        ("r8.civil_datetime", r8(civil)),
        ("r8.factor", r8(factor(None))),
        ("r8.factor.ordered", r8(factor(Some(true)))),
        ("r8.factor.unordered", r8(factor(Some(false)))),
        ("r8.extensions", r8(K::Extensions)),
        ("whole_number", Problem::WholeNumber),
        ("whole_days", Problem::WholeDays),
        ("whole_microseconds", Problem::WholeMicroseconds),
        ("type.logical", Problem::Type(Box::new(FieldType::Logical))),
        ("type.date", Problem::Type(Box::new(FieldType::Date))),
        ("implementor.table", Problem::Implementor(q("R8::Table"))),
        (
            "implementor.tabular",
            Problem::Implementor(q("pkg::Tabular")),
        ),
        ("subtype_of", Problem::SubtypeOf(q("pkg::Point"))),
        ("stored.integers", Problem::Stored(StoredForm::Integers)),
        ("stored.doubles", Problem::Stored(StoredForm::Doubles)),
        ("stored.factor", Problem::Stored(StoredForm::Factor)),
        ("at_least_one_level", Problem::AtLeastOneLevel),
        ("one_zone", Problem::OneZone),
    ]
}

/// Each row's label, its requirement under R's syntax and under the
/// host-neutral syntax, and its expected noun under each.
fn table() -> String {
    let syntaxes: [&dyn Syntax; 2] = [&RSyntax, &Neutral];
    let mut out = String::new();
    for (label, p) in rows() {
        out.push_str(label);
        for s in syntaxes {
            out.push('\t');
            out.push_str(&p.requirement(s).unwrap_or_default());
        }
        for s in syntaxes {
            out.push('\t');
            out.push_str(&p.expected(None, s).unwrap_or_default());
        }
        out.push('\n');
    }
    out
}

#[test]
fn every_expectation_words_as_the_fixture_records() {
    let path =
        std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/fixtures/expectations.txt");
    let words = table();
    if std::env::var_os("R8_UPDATE_EXPECTATIONS").is_some() {
        std::fs::write(&path, &words).unwrap();
    }
    let recorded = std::fs::read_to_string(&path).unwrap();
    assert_eq!(
        words, recorded,
        "set R8_UPDATE_EXPECTATIONS=1 only for an intended change of the words"
    );
}

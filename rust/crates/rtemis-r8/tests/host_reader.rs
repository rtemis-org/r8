//! The refusals of the core's functions that a host's reader of its own
//! objects calls: a column's fill policy, a required field's form, `like` of
//! a table type, the parent that `extends` names, and the host's null as a
//! parameter's default, each with its code, its path, and its sentence.
//! spec: R8/cleanup#typed-messages

use std::collections::BTreeMap;

use rtemis_r8::ir::build::BuildError;
use rtemis_r8::ir::{
    ColumnDef, DeclError, EnumDef, FieldDef, FieldType, IR_VERSION, IrDocument, Literal,
    RequiredField, Resolve, StructDef, TableDef, TypeDef, find_parent, like_columns, null_default,
};
use rtemis_r8::name::{Name, QualifiedName};
use rtemis_r8::problem::{Neutral, RSyntax};

fn name(s: &str) -> Name {
    Name::new(s).expect("a name")
}

fn field(n: &str) -> FieldDef {
    FieldDef::new(name(n), FieldType::Logical)
}

fn fact(e: &DeclError) -> (&str, &str, String) {
    (e.code, e.path.as_str(), e.message_in(&RSyntax))
}

/// `pkg::S`, a struct; `pkg::E`, an enum; `pkg::T`, a table of one column.
fn document() -> IrDocument {
    IrDocument {
        ir_version: IR_VERSION,
        namespace: name("pkg"),
        types: vec![
            TypeDef::Struct(StructDef {
                name: name("S"),
                description: String::new(),
                version: 1,
                fields: vec![field("a")],
                extends: None,
                rules: Vec::new(),
                extensions: BTreeMap::new(),
            }),
            TypeDef::Enum(EnumDef {
                name: name("E"),
                description: String::new(),
                tag: name("kind"),
                version: 1,
                variants: Vec::new(),
                extensions: BTreeMap::new(),
            }),
            TypeDef::Table(TableDef {
                name: name("T"),
                description: String::new(),
                version: 1,
                columns: vec![ColumnDef::new(field("c"))],
                open: false,
                rules: Vec::new(),
                extensions: BTreeMap::new(),
            }),
        ],
        traits: Vec::new(),
        impls: Vec::new(),
        functions: Vec::new(),
    }
}

fn named(q: &str) -> FieldType {
    FieldType::Named {
        name: QualifiedName::parse(q).expect("a qualified name"),
    }
}

#[test]
fn a_column_takes_no_fill_policy_and_a_required_field_its_type_and_description() {
    let column = ColumnDef::from_field(field("c"), true, false, "/columns/0").expect("a column");
    assert!(column.unique && !column.required);
    let mut filled = field("c");
    filled.resolve = Some(Resolve::Context);
    let e = ColumnDef::from_field(filled, false, true, "/columns/0").expect_err("a fill policy");
    assert_eq!(
        fact(&e),
        (
            "resolve_position",
            "/columns/0/resolve",
            "column `c` has a fill policy, which the fields of a struct or a struct variant take"
                .to_string()
        )
    );

    let mut described = field("a");
    described.description = "What a holds.".into();
    let r = RequiredField::from_field(described, "/required_fields/0").expect("a required field");
    assert_eq!(&*r.description, "What a holds.");
    let mut with_unit = field("a");
    with_unit.unit = Some("cm".into());
    let e = RequiredField::from_field(with_unit, "/required_fields/0").expect_err("a unit");
    assert_eq!(e.code, "required_field_form");
    assert_eq!(e.path, "/required_fields/0");
}

#[test]
fn like_takes_a_table_type_and_extends_a_registered_struct() {
    let doc = document();
    let columns = like_columns(Some(&named("pkg::T")), &doc, "/columns").expect("a table");
    assert_eq!(columns.len(), 1);
    for (like, sentence) in [
        (
            Some(named("pkg::S")),
            "`pkg::S` is not a table type; `like` takes a table type",
        ),
        (
            Some(FieldType::Logical),
            "the field type is not a table; `like` takes a table type",
        ),
        (None, "`like` takes a table type"),
    ] {
        let e = like_columns(like.as_ref(), &doc, "/columns").expect_err("no table");
        assert_eq!(fact(&e), ("field_type", "/columns", sentence.to_string()));
    }

    let (parent, s) = find_parent("pkg::S", &doc).expect("a struct");
    assert_eq!(
        (parent.to_string(), s.fields.len()),
        ("pkg::S".to_string(), 1)
    );
    for (given, code, sentence) in [
        (
            "pkg::E",
            "extends_not_struct",
            "`pkg::E` is an enum; `extends` names a struct",
        ),
        (
            "pkg::T",
            "extends_not_struct",
            "`pkg::T` is a table; `extends` names a struct",
        ),
        (
            "pkg::P",
            "extends_unknown",
            "`pkg::P` is not a registered type",
        ),
    ] {
        let e = find_parent(given, &doc).expect_err("no struct");
        assert_eq!(fact(&e), (code, "/extends", sentence.to_string()));
    }
    let e = find_parent("P", &doc).expect_err("no qualified name");
    assert_eq!((e.code, e.path.as_str()), ("extends_unknown", "/extends"));
}

#[test]
fn the_host_s_null_is_the_default_of_an_option_that_its_null_spells() {
    let scalar = FieldType::Option {
        inner: Box::new(FieldType::Logical),
    };
    let list = FieldType::Option {
        inner: Box::new(named("pkg::S")),
    };
    assert_eq!(
        null_default(&list, false, "n", "/params/0/default").expect("a null"),
        Some(Literal::Null)
    );
    assert_eq!(
        null_default(&scalar, true, "n", "/params/0/default").expect("a null"),
        Some(Literal::Null)
    );
    assert_eq!(
        null_default(&FieldType::Logical, false, "n", "/params/0/default").expect("decided"),
        None
    );
    let e = null_default(&scalar, false, "n", "/params/0/default").expect_err("R's NULL");
    assert_eq!(
        (e.code, e.path.as_str()),
        ("default_null", "/params/0/default")
    );
    assert!(
        e.message_in(&RSyntax)
            .starts_with("the default of `n` is `NULL`, which is no value of the type ")
    );
}

#[test]
fn a_build_error_is_worded_in_the_syntax_of_the_host() {
    let e = DeclError::of_build("/fields/0/type", BuildError::NotFieldType);
    assert_eq!(e.code, "field_type");
    assert!(
        e.message_in(&RSyntax)
            .contains(" type_vec(), type_option(), ")
    );
    assert!(
        e.message_in(&Neutral)
            .contains(" R8::vec(), R8::option(), ")
    );
    let e = DeclError::of_name("/fields/0/name", Name::new("if").expect_err("reserved"));
    assert_eq!(
        fact(&e),
        (
            "name_reserved",
            "/fields/0/name",
            "`if` is a reserved word in R or Rust; choose another name".to_string()
        )
    );
}

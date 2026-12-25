//! The refusals of the core's functions that a host's reader of its own
//! objects calls: a column's fill policy, a required field's form, `like` of
//! a table type, the parent that `extends` names, and the host's null as a
//! parameter's default, each with its code, its path, and its sentence.
//! spec: R8/cleanup#typed-messages

use std::collections::BTreeMap;

use rtemis_r8::ir::build::BuildError;
use rtemis_r8::ir::{
    ColumnDef, CopySource, DeclError, EnumDef, FieldDef, FieldType, IR_VERSION, IrDocument,
    Literal, Logic, RequiredField, Resolve, RuleDef, StructDef, TableDef, TypeDef, copy_refusal,
    find_parent, like_columns, null_default,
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
            "column `c` must have no `compute` and no `context`, which a field of a struct takes"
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

/// A factor column with missing cells is the factor type with its member
/// `missing`, as a field of the type is, and an atomic column with missing
/// cells is `option()` of its type; `optional()` of a factor type is no column
/// type. spec: R8/class-system#ir-document
#[test]
fn a_factor_column_with_missing_cells_is_the_factor_type() {
    use rtemis_r8::ir::build::{factor, factor_open, with_na};
    use rtemis_r8::ir::{check_column_type, is_column_type};
    let stated = factor(vec!["a".to_string(), "b".to_string()], true, false).expect("a factor");
    for plain in [stated, factor_open(false, false)] {
        let missing = with_na(plain.clone(), true);
        assert!(missing.admits_missing() && !plain.admits_missing());
        assert_eq!(*missing.split_missing().0, plain);
        for ty in [&plain, &missing] {
            let mut f = field("c");
            f.ty = ty.clone();
            let c = ColumnDef::from_field(f, false, true, "/columns/0").expect("a column");
            assert_eq!(c.field.ty, *ty);
            assert!(check_column_type(ty).is_empty());
        }
        let absent = FieldType::Option {
            inner: Box::new(missing),
        };
        assert!(!is_column_type(&absent) && !absent.admits_missing());
        assert_eq!(check_column_type(&absent)[0].code, "column_type");
    }
    let number = with_na(FieldType::Logical, true);
    assert!(matches!(&number, FieldType::Option { inner } if **inner == FieldType::Logical));
    assert!(number.admits_missing() && is_column_type(&number));
    assert_eq!(with_na(number.clone(), true), number);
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
            .starts_with("the default of `n` must be a value of its type, not `NULL`; ")
    );
}

#[test]
fn a_build_error_is_worded_in_the_syntax_of_the_host() {
    let e = DeclError::of_build("/fields/0/type", BuildError::NotFieldType);
    assert_eq!(e.code, "field_type");
    let text = |f: &str| format!("The type must be a field type, such as {f}, or an R8 type.");
    assert_eq!(e.message_in(&RSyntax), text("type_double()"));
    assert_eq!(e.message_in(&Neutral), text("R8::double()"));
    // A member whose name the host gives is the subject of the sentence.
    let e = e.of_member("a");
    let text = |f: &str| format!("field `a` must have a field type, such as {f}, or an R8 type");
    assert_eq!(e.message_in(&RSyntax), text("type_double()"));
    assert_eq!(e.message_in(&Neutral), text("R8::double()"));
    let e = DeclError::of_name("/fields/0/name", Name::new("if").expect_err("reserved"));
    assert_eq!(
        fact(&e),
        (
            "name_reserved",
            "/fields/0/name",
            "the field name `if` must not be a reserved word of R or Rust".to_string()
        )
    );
}

/// The headline and code of `copy_refusal()` for `source` given as `arg` to
/// the declaration of `N` with `columns`, or `None`.
fn copy(
    source: &CopySource<'_>,
    arg: &str,
    no_rules: bool,
    no_open: bool,
    columns: &[&str],
) -> Option<(String, String)> {
    copy_refusal(source, arg, no_rules, no_open, "N", columns, &RSyntax)
        .map(|d| (d.code, d.headline))
}

/// `type_table()` of the columns `c` and `d`, open, with one rule.
fn table_type() -> FieldType {
    FieldType::Table {
        columns: vec![ColumnDef::new(field("c")), ColumnDef::new(field("d"))].into(),
        open: true,
        rules: vec![RuleDef {
            id: None,
            invariant: Logic::Bool(true),
            when: None,
            description: None,
            inherited_from: None,
        }]
        .into(),
    }
}

#[test]
fn a_copy_refuses_another_kind_first_then_rules_then_openness_then_columns_declared_twice() {
    let doc = document();
    let table = table_type();
    let source = CopySource::field_type(&table);
    // Every check fails: the kind of the argument refuses first.
    let kind = copy(&source, "columns", true, true, &["c"]).expect("a refusal");
    assert_eq!(kind.0, "copy_source_kind");
    let rules = copy(&source, "like", true, true, &["c"]).expect("a refusal");
    assert_eq!(rules.0, "copy_omits_rules");
    let open = copy(&source, "like", false, true, &["c"]).expect("a refusal");
    assert_eq!(open.0, "copy_omits_open");
    let twice = copy(&source, "like", false, false, &["e", "d", "c"]).expect("a refusal");
    assert_eq!(twice.0, "column_declared_twice");
    assert!(
        twice.1.find("`d`").expect("d") < twice.1.find("`c`").expect("c"),
        "the names in the order of `columns`: {}",
        twice.1
    );
    assert_eq!(copy(&source, "like", false, false, &["e"]), None);
    assert_eq!(copy(&source, "like", false, false, &[]), None);

    // A registered table without rules or openness; a struct, an enum, and a
    // field type of another kind as `like`; a struct as `fields`.
    let q = |s: &str| QualifiedName::parse(s).expect("a qualified name");
    let (t, s, e) = (q("pkg::T"), q("pkg::S"), q("pkg::E"));
    let registered = CopySource::registered(&t, &doc).expect("a type");
    assert_eq!(copy(&registered, "like", true, true, &["x"]), None);
    let twice = copy(&registered, "like", true, true, &["c"]).expect("a refusal");
    assert_eq!(twice.0, "column_declared_twice");
    assert!(twice.1.contains("`pkg::T`"), "{}", twice.1);
    for (source, arg) in [
        (CopySource::registered(&s, &doc).expect("a type"), "like"),
        (CopySource::registered(&e, &doc).expect("a type"), "like"),
        (CopySource::field_type(&FieldType::Logical), "like"),
        (CopySource::registered(&s, &doc).expect("a type"), "fields"),
        (registered, "columns"),
    ] {
        let refused = copy(&source, arg, true, true, &[]).expect("a refusal");
        assert_eq!(refused.0, "copy_source_kind", "{}", refused.1);
    }
    assert!(CopySource::registered(&q("pkg::P"), &doc).is_none());
    // A named field type is a field type of kind `named`, not the type it names.
    let named_t = named("pkg::T");
    let refused = copy(&CopySource::field_type(&named_t), "like", true, true, &[]);
    assert_eq!(refused.map(|r| r.0).as_deref(), Some("copy_source_kind"));
    // `like_columns()` reads the same source: a table field type's columns.
    let columns = like_columns(Some(&table), &doc, "/columns").expect("a table");
    assert_eq!(columns.len(), 2);
}

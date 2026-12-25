//! The tables of a type that is declared again.

use std::sync::Arc;

use super::{
    ColumnNames, ConvertOptions, FactorColumn, LogicalColumn, OwnedColumn, Settings, Table,
    TableError,
};
use crate::access::ColumnFacts;
use crate::ir::{ColumnDef, FieldDef, StructDef, TableDef, TypeDef, build};
use crate::layout::LayoutOptions;
use crate::memory::MemoryRefusal;
use crate::metadata::TableMetadata;
use crate::name::{Name, QualifiedName};
use crate::problem::{Neutral, R8Syntax, RSyntax};
use crate::registry::Registry;
use crate::rules::fault::ExprPlace;
use crate::rules::parse::parse;
use crate::rules::session::NoSession;
use crate::table::join::{How, Join, MustMatch, Relationship};
use crate::table_type::TableType;
use crate::text::encode_plain;
use crate::update::OtherDeclaration;

const LOW: &str = "dose >= 0";
const HIGH: &str = "dose <= 9";

/// The type `Visits` with the column `dose`, a double in `mg` that `facts` changes,
/// and the `rules`.
fn visits(facts: impl Fn(&mut ColumnDef), open: bool, rules: &[&str]) -> TypeDef {
    let every = build::DoubleSpec {
        infinite: true,
        nan: true,
        ..Default::default()
    };
    let double = build::double(every).unwrap();
    let mut dose = ColumnDef::new(FieldDef::new(Name::new("dose").unwrap(), double));
    dose.field.unit = Some("mg".into());
    facts(&mut dose);
    let rule = |text: &&str| {
        let invariant = parse(text, ExprPlace::Rule, &NoSession).unwrap();
        build::rule(invariant, None, None, None).unwrap()
    };
    TypeDef::from(TableDef {
        name: Name::new("Visits").unwrap(),
        description: String::new(),
        version: 1,
        columns: vec![dose],
        open,
        rules: rules.iter().map(rule).collect(),
        extensions: Default::default(),
    })
}

/// A struct type `name` without fields.
fn structure(name: &str) -> TypeDef {
    TypeDef::Struct(StructDef {
        name: Name::new(name).unwrap(),
        description: String::new(),
        version: 1,
        fields: Vec::new(),
        extends: None,
        rules: Vec::new(),
        extensions: Default::default(),
    })
}

/// The column as [`visits()`] gives it.
fn plain(_: &mut ColumnDef) {}

fn in_grams(c: &mut ColumnDef) {
    c.field.unit = Some("g".into());
}

fn hidden(c: &mut ColumnDef) {
    c.field.sensitive = true;
}

fn declare(registry: &Registry, def: TypeDef) {
    let made = registry.declare_type(&Name::new("t").unwrap(), def);
    assert_eq!(made.unwrap().problems, []);
}

/// A registry that holds the type `def`.
fn registered(def: TypeDef) -> Registry {
    let registry = Registry::new();
    declare(&registry, def);
    registry
}

fn name() -> QualifiedName {
    QualifiedName::parse("t::Visits").unwrap()
}

/// A table of one row of the type `t::Visits` of `registry`.
fn table(registry: &Registry) -> Table {
    let names = Arc::new(ColumnNames::from_iter(["dose"]));
    let columns = vec![OwnedColumn::Double(vec![7.0].into())];
    let raven = Table::new(1, names, columns, Arc::new(TableMetadata::empty(1))).unwrap();
    let to = registry.table_type(&name()).unwrap();
    // The conversion states no unit of the column, which has none.
    raven
        .convert(&to, &ConvertOptions::default(), &Settings::default())
        .unwrap()
        .0
}

fn def_of(x: &TableType) -> *const TableDef {
    x.def()
}

/// The declaration of another type copies the declarations and no definition, so a
/// table's own is still the registered one by its address.
#[test]
fn a_definition_is_shared_across_other_declarations() {
    let registry = registered(visits(plain, false, &[LOW]));
    let x = table(&registry);
    let held = registry.snapshot();
    let mut other = visits(plain, true, &[]);
    if let TypeDef::Table(t) = &mut other {
        Arc::make_mut(t).name = Name::new("Other").unwrap();
    }
    declare(&registry, other);
    let now = registry.snapshot();
    assert!(!Arc::ptr_eq(&held, &now));
    let own = def_of(x.table_type());
    assert_eq!(own, def_of(&now.table_type(&name()).unwrap()));
    assert_eq!(
        own,
        def_of(x.with_registered_type(&now).unwrap().table_type())
    );
}

/// A table keeps its definition where the registered one is equal, and where the
/// type is not registered; a raven is of its one type.
#[test]
fn a_table_of_an_equal_or_no_other_definition_is_unchanged() {
    let own = || visits(plain, false, &[LOW]);
    let x = table(&registered(own()));
    for docs in [registered(own()), Registry::new()] {
        let y = x.with_registered_type(&docs.snapshot()).unwrap();
        assert_eq!(def_of(y.table_type()), def_of(x.table_type()));
    }
    let names = Arc::new(ColumnNames::from_iter([""; 0]));
    let raven = Table::new(2, names, Vec::new(), Arc::new(TableMetadata::empty(0))).unwrap();
    let y = raven.with_registered_type(&Registry::new().snapshot());
    assert!(y.unwrap().table_type().is_raven() && !x.table_type().is_raven());
}

/// The type of a table: a declared column with its whole type and its unit, and any
/// other by the cells that it holds.
#[test]
fn the_type_of_a_table_states_each_column() {
    let bounded = |c: &mut ColumnDef| {
        let low = build::DoubleSpec {
            min: Some(0.0),
            ..Default::default()
        };
        c.field.ty = build::double(low).unwrap();
    };
    let options = LayoutOptions::default().syntax(&R8Syntax);
    let lines = |x: &Table, options: &LayoutOptions| encode_plain(&x.type_layout(options));
    let x = table(&registered(visits(bounded, false, &[])));
    assert_eq!(
        lines(&x, &options),
        "<t::Visits table>\n  dose  double [0, Inf) [mg]"
    );
    let names = Arc::new(ColumnNames::from_iter(["site", "x"]));
    let levels: Arc<[Box<str>]> = ["a".into(), "b".into()].into();
    let columns = vec![
        OwnedColumn::Factor(FactorColumn::new(vec![1, 2].into(), levels, false).unwrap()),
        OwnedColumn::Double(vec![7.0, 1.0].into()),
    ];
    let mut metadata = TableMetadata::builder(2);
    for c in &columns {
        metadata.push(c.stored_type(), ColumnFacts::default());
    }
    let raven = Table::new(2, names, columns, Arc::new(metadata.finish())).unwrap();
    assert_eq!(
        lines(&raven, &options),
        "<raven table>\n  site  factor {\"a\", \"b\"}\n  x     double"
    );
    let mut one = options.clone();
    one.max_lines = 1;
    assert_eq!(
        lines(&raven, &one),
        "<raven table>\n  site  factor {\"a\", \"b\"}\n  1 more column"
    );
}

/// A difference that a value does not hold gives the registered definition: a
/// column marked `sensitive`, rules in another order, and a type opened.
#[test]
fn a_table_takes_a_definition_that_changes_no_value() {
    let x = table(&registered(visits(plain, false, &[LOW, HIGH])));
    for now in [
        visits(hidden, false, &[LOW, HIGH]),
        visits(plain, false, &[HIGH, LOW]),
        visits(plain, true, &[LOW, HIGH]),
    ] {
        let docs = registered(now.clone());
        let y = x.with_registered_type(&docs.snapshot()).unwrap();
        assert_eq!(TypeDef::from(y.table_type().def().clone()), now);
        assert_ne!(y.table_type().hash(), x.table_type().hash());
    }
}

/// The codes of what differs where the table `x` meets `now`.
fn differs(x: &Table, now: &Registry) -> OtherDeclaration {
    let refused = x.with_registered_type(&now.snapshot()).unwrap_err();
    assert_eq!(refused.code(), "declaration_changed");
    match refused.into() {
        TableError::Other(e) => e.difference(&RSyntax),
        other => panic!("{other:?}"),
    }
}

#[test]
fn a_table_of_another_definition_is_refused_with_what_differs() {
    let codes = |d: &OtherDeclaration| d.changes.iter().map(|c| c.code).collect::<Vec<_>>();
    let x = table(&registered(visits(plain, false, &[LOW, HIGH])));
    let grams = registered(visits(in_grams, false, &[LOW]));
    let found = differs(&x, &grams);
    assert_eq!(codes(&found), ["unit_changed", "rules_changed"]);
    assert!(!found.keeps_meaning());
    // Open for the table, and closed where it is registered.
    let open = table(&registered(visits(plain, true, &[])));
    let found = differs(&open, &registered(visits(plain, false, &[])));
    assert_eq!(codes(&found), ["constraint_changed"]);
    assert!(found.keeps_meaning());
    let found = differs(&x, &registered(structure("Visits")));
    assert_eq!(codes(&found), ["type_changed"]);
}

/// A table computes, prints its type, and refuses a value under its own definition,
/// whatever is registered.
#[test]
fn an_operation_reads_the_definition_of_the_table() {
    let registry = registered(visits(plain, false, &[LOW]));
    let x = table(&registry);
    declare(&registry, visits(in_grams, false, &[]));
    let minus = OwnedColumn::Double(vec![-1.0].into());
    match x
        .write_cells(&[0], &[("dose", &minus)], &Settings::default())
        .map_err(TableError::from)
    {
        Err(TableError::Invalid(e)) => assert_eq!(e[0].code, "rule_violation"),
        other => panic!("{other:?}"),
    }
    let made = x.sort(&["dose"], &[], &Default::default()).unwrap().0;
    assert_eq!(def_of(made.table_type()), def_of(x.table_type()));
}

/// Two tables of one type name are held to one definition, also where only what
/// is shown differs: the result would show the cells of a `sensitive` column.
#[test]
fn two_tables_of_two_definitions_of_a_type_are_refused() {
    let x = table(&registered(visits(plain, false, &[])));
    let now = registered(visits(hidden, false, &[]));
    let y = table(&now);
    let settings = Settings::default();
    let call = Join {
        by: Some(&["dose"]),
        by_y: None,
        how: How::Left,
        relationship: Relationship::ManyToMany,
        must_match: MustMatch::None,
        suffix_y: None,
        memory_limit: settings.memory_limit,
        threads: settings.threads,
        ordered: None,
    };
    let refused = [
        Table::bind(&[&x, &y], &settings),
        x.join(&y, &call, &settings),
        x.convert(y.table_type(), &ConvertOptions::default(), &settings),
    ];
    let texts = refused.map(|r| r.unwrap_err().diagnostic(&RSyntax).render(&RSyntax));
    let update =
        "\n  Suggestion: r8update(x) gives each table the registered declaration of its type";
    for (text, first) in texts.iter().zip(["Table 2", "`y`", "The table"]) {
        assert!(
            text.starts_with(&format!("{first} was made under another")),
            "{text}"
        );
        assert!(text.ends_with(update), "{text}");
    }
    let differs = "than table 1: `dose` was marked sensitive and no longer is.";
    assert!(texts[0].contains(differs), "{}", texts[0]);
    let x = x.with_registered_type(&now.snapshot()).unwrap();
    assert!(Table::bind(&[&x, &y], &settings).is_ok());
}

/// A name that no table type has is refused with the nearest one, and a name of
/// another type as such.
#[test]
fn a_name_of_no_table_type_is_refused() {
    let registry = registered(visits(plain, false, &[]));
    let of = |name: &str| registry.table_type(&QualifiedName::parse(name).unwrap());
    let unknown = of("t::Visit").unwrap_err();
    assert_eq!(unknown.code(), "unknown_type");
    let text = format!("{unknown:#}");
    assert!(text.contains("use the type `t::Visits`"), "{text}");
    declare(&registry, structure("One"));
    let other = of("t::One").unwrap_err();
    assert_eq!(other.code(), "value_problems_argument");
    let text = "`t::One` must be a table type, not a struct type.";
    assert!(format!("{other}").starts_with(text), "{other}");
}

/// An error is printed by `{}` as its first line and by `{:?}` as its whole
/// message, and the notes of a call without a message are empty.
#[test]
fn an_error_prints_itself_and_empty_notes_say_so() {
    let x = table(&registered(visits(plain, false, &[LOW])));
    let minus = OwnedColumn::Double(vec![-1.0].into());
    let refused = x.write_cells(&[0], &[("dose", &minus)], &Settings::default());
    let refused = refused.unwrap_err();
    let whole = refused.diagnostic(&Neutral).render(&Neutral);
    assert_eq!(format!("{refused:?}"), whole);
    assert_eq!(format!("{refused}"), whole.lines().next().unwrap());
    assert!(
        whole.lines().count() > 1 && whole.contains("dose >= 0"),
        "{whole}"
    );
    assert!(!refused.is_out_of_memory());
    let (_, notes) = x.take(&[0], &Settings::default()).unwrap();
    assert!(notes.is_empty() && notes.diagnostics(&Neutral).is_empty());
    let whole = OwnedColumn::Integer(vec![3].into());
    let (_, notes) = x
        .write_cells(&[0], &[("dose", &whole)], &Settings::default())
        .unwrap();
    assert!(!notes.is_empty());
    let said = notes.diagnostics(&Neutral);
    assert!(said[0].headline.contains("t::Visits"), "{:?}", said[0]);
}

/// The refusal of the memory of a result has the code of its function, or
/// `table_memory` for a function without one.
#[test]
fn a_refusal_of_memory_has_the_code_of_its_function() {
    let x = table(&registered(visits(plain, false, &[])));
    let failed = |function| {
        let part = "columns";
        TableError::Memory(MemoryRefusal::Failed {
            part,
            bytes: 1 << 40,
        })
        .of_call(function, &x)
    };
    for (function, code, subject) in [
        ("R8::join", "join_memory", "The join"),
        ("R8::set", "set_memory", "The computation"),
        ("R8::sort", "table_memory", "The result"),
    ] {
        let refused = failed(function);
        assert!(refused.is_out_of_memory());
        assert_eq!(refused.code(), code);
        assert_eq!(refused.diagnostic(&Neutral).code, code);
        let text = format!("{subject} could not allocate 1.00 TiB for columns.");
        assert!(refused.to_string().starts_with(&text), "{refused}");
    }
}

/// The rows that a print shows: every row up to the number asked, and otherwise as
/// many at each end, at least one, with the count of the others.
#[test]
fn a_print_takes_a_width_and_a_number_of_rows() {
    let names = Arc::new(ColumnNames::from_iter(["row", "text"]));
    let columns = vec![
        OwnedColumn::Integer((101..=130).collect::<Vec<_>>().into()),
        OwnedColumn::Character(
            (0..30)
                .map(|_| Some("a text of fifty characters, which a print can narrow"))
                .collect(),
        ),
    ];
    let x = Table::new(30, names, columns, Arc::new(TableMetadata::empty(2))).unwrap();
    let options = LayoutOptions::default().unicode(false);
    let shown = |rows: usize| {
        let text = x.layout(&options.clone().rows(rows)).to_string();
        let cells = text.split_whitespace();
        let rows: Vec<i32> = (cells.filter_map(|c| c.parse().ok()))
            .filter(|i| (101..=130).contains(i))
            .collect();
        (rows, text.contains("not shown"))
    };
    assert_eq!(x.layout(&options), x.layout(&options.clone().rows(12)));
    assert_eq!(shown(30), ((101..=130).collect(), false));
    assert_eq!(shown(8), (vec![101, 102, 103, 128, 129, 130], true));
    for few in [0, 1, 4] {
        assert_eq!(shown(few), (vec![101, 130], true), "{few}");
    }
    let widest = |width: usize| {
        let text = x.layout(&options.clone().width(width));
        let lines = text.plain_lines().into_iter().map(|l| l.chars().count());
        lines.max().unwrap()
    };
    assert!(widest(80) > 50 && widest(40) <= 40);
}

/// The names of a type's columns are hashed once for all its tables and calls.
#[test]
fn the_tables_of_a_type_share_the_index_of_its_names() {
    let registry = registered(visits(plain, false, &[]));
    let of = |x: &Table| std::ptr::from_ref(x.table_type().declared_names());
    let x = table(&registry);
    let (y, _) = x.take(&[0], &Settings::default()).unwrap();
    assert_eq!(of(&x), of(&table(&registry)));
    assert_eq!(of(&x), of(&y));
}

/// The words of a print are those of the syntax's notation, and a text that reads
/// as the missing cell of its column differs from it: by brackets around R's
/// missing cell, and by quotes around the text in r8.
#[test]
fn a_print_takes_its_words_from_the_syntax() {
    let names = Arc::new(ColumnNames::from_iter(["ok", "n", "text"]));
    let texts = [None, Some("NA"), Some("missing"), Some("\"missing\"")];
    let columns = vec![
        OwnedColumn::Logical(LogicalColumn::new(vec![1, 0, i32::MIN, 1].into()).unwrap()),
        OwnedColumn::Integer(vec![1, i32::MIN, 3, 4].into()),
        OwnedColumn::Character(texts.into_iter().collect()),
    ];
    let x = Table::new(4, names, columns, Arc::new(TableMetadata::empty(3))).unwrap();
    let options = LayoutOptions::default().unicode(false).base(1);
    let rows = |options: LayoutOptions| -> Vec<String> {
        let lines = x.layout(&options).plain_lines().into_iter().skip(3);
        lines
            .map(|l| l.split_whitespace().collect::<Vec<_>>().join(" "))
            .collect()
    };
    let r = [
        "1 NA 1 NA 1 NA",
        "1 TRUE 1 <NA>",
        "2 FALSE NA NA",
        "3 NA 3 missing",
        "4 TRUE 4 \"missing\"",
    ];
    assert_eq!(rows(options.clone().syntax(&RSyntax)), r);
    let r8 = [
        "1 missing 1 missing 1 missing",
        "1 true 1 missing",
        "2 false missing NA",
        "3 missing 3 \"missing\"",
        "4 true 4 \"\\\"missing\\\"\"",
    ];
    assert_eq!(rows(options.clone().syntax(&Neutral)), r8);
    let listed = |options: LayoutOptions| x.layout(&options.inspect(true)).to_string();
    let (r, r8) = (
        listed(options.clone().syntax(&RSyntax)),
        listed(options.clone()),
    );
    assert!(r.contains("TRUE FALSE NA TRUE"), "{r}");
    assert!(r8.contains("true false missing true"), "{r8}");
}

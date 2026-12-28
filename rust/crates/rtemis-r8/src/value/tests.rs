use std::io::Cursor;
use std::sync::Arc;

use super::*;
use crate::access::{Access, Json};
use crate::compiled::Snapshot;
use crate::hash::SensitiveMode;
use crate::layout::LayoutOptions;
use crate::layout::declaration::type_text;
use crate::name::QualifiedName;
use crate::problem::PythonSyntax;
use crate::r8d::{Reader, write};
use crate::rules::{DocumentSet, NoLookup};
use crate::table::owned::{LogicalColumn, OwnedColumn, OwnedView, Settings};
use crate::text::notebook_html;
use crate::validate::{MAX_NESTING, Options};

/// The types of the tests, where `limit` is the greatest `size` of a `t::Box`.
fn docs(limit: i32) -> Snapshot {
    let named = |n: &str| serde_json::json!({"kind": "named", "name": n});
    let optional = |t: serde_json::Value| serde_json::json!({"kind": "option", "inner": t});
    let vec = |t: serde_json::Value| serde_json::json!({"kind": "vec", "element": t});
    let types = serde_json::json!([
        {"kind": "struct", "name": "Box", "version": 1, "fields": [
            {"name": "size", "type": {"kind": "integer", "max": limit}},
        ]},
        {"kind": "struct", "name": "Crate", "version": 1, "extends": "t::Box", "fields": [
            {"name": "size", "type": {"kind": "integer", "max": limit}},
            {"name": "weight", "type": {"kind": "integer", "max": limit}},
        ]},
        {"kind": "struct", "name": "Fit", "version": 1, "fields": [
            {"name": "rate", "type": {"kind": "double", "min": 0}, "default": 0.5},
            {"name": "steps", "type": vec(serde_json::json!({"kind": "double"}))},
            {"name": "note", "type": optional(serde_json::json!({"kind": "character"}))},
            {"name": "held", "type": optional(named("t::Box"))},
        ], "rules": [
            {"id": "low", "invariant": {"<": [{"val": ["rate"]}, 1]}, "description": "`rate` is below 1"},
        ]},
        {"kind": "struct", "name": "Node", "version": 1, "fields": [
            {"name": "node", "type": optional(named("t::Node"))},
            {"name": "list", "type": optional(vec(named("t::Node")))},
            {"name": "map", "type": optional(serde_json::json!(
                {"kind": "btree_map", "value": named("t::Node")}
            ))},
        ]},
        {"kind": "struct", "name": "Times", "version": 1, "fields": [
            {"name": "at", "type": vec(serde_json::json!({"kind": "posixct_open"}))},
        ]},
        {"kind": "struct", "name": "Any", "version": 1, "fields": [
            {"name": "x", "type": {"kind": "subtype", "of": "t::Box"}},
            {"name": "secret", "type": named("t::Box"), "sensitive": true},
        ]},
        {"kind": "struct", "name": "Reads", "version": 1, "fields": [
            {"name": "bam", "type": {"kind": "file", "format": "bam", "secondary_files": [".bai"]}},
            {"name": "notes", "type": optional(vec(serde_json::json!({"kind": "file"})))},
            {"name": "once", "type": optional(serde_json::json!(
                {"kind": "vec", "element": {"kind": "file"}, "unique": true}
            ))},
            {"name": "by_name", "type": optional(serde_json::json!(
                {"kind": "btree_map", "value": {"kind": "file"}}
            ))},
        ]},
        {"kind": "struct", "name": "Run", "version": 1, "fields": [
            {"name": "out", "type": {"kind": "directory", "must_contain": ["quant.sf"]}},
        ]},
        {"kind": "table", "name": "Visits", "version": 1, "columns": [
            {"name": "mean sbp", "type": {"kind": "integer"}},
        ]},
        {"kind": "struct", "name": "Study", "version": 1, "fields": [
            {"name": "visits", "type": named("t::Visits")},
        ]},
    ]);
    let text = serde_json::json!({"$ir": 1, "namespace": "t", "types": types});
    let set = DocumentSet::from_json(&[text.to_string()], &NoLookup).unwrap();
    Snapshot::new(Arc::new(set))
}

fn ty(name: &str, docs: &Snapshot) -> ValueType {
    docs.value_type(&QualifiedName::parse(name).unwrap())
        .unwrap()
}

type Made = Result<(OwnedValue, Vec<crate::validate::Change>), Refused>;

fn make(name: &str, cells: Vec<Cell>, docs: &Snapshot) -> Made {
    OwnedValue::construct(&ty(name, docs), 0, cells, docs, Options::default())
}

fn codes(made: Made) -> Vec<&'static str> {
    match made {
        Err(Refused::Invalid(e)) => e.iter().map(|e| e.code).collect(),
        other => panic!("{other:?}"),
    }
}

fn doubles(x: &[f64]) -> Cell {
    Cell::column(OwnedColumn::Double(x.to_vec().into())).unwrap()
}

fn boxed(size: i32, docs: &Snapshot) -> Cell {
    Cell::Value(make("t::Box", vec![Cell::integer(size)], docs).unwrap().0)
}

fn fit(docs: &Snapshot) -> OwnedValue {
    let cells = vec![
        Cell::Omitted,
        doubles(&[1.0, 2.0]),
        Cell::Omitted,
        boxed(3, docs),
    ];
    make("t::Fit", cells, docs).unwrap().0
}

/// The bytes of the file of `x`, and the value that they hold.
fn file(x: &OwnedValue, docs: &Snapshot) -> (Vec<u8>, OwnedValue) {
    let view = OwnedView::of_value(x);
    let bytes = write(Vec::new(), view, x.value_type().name(), &x.definitions()).unwrap();
    let mut reader = Reader::open(Cursor::new(bytes.clone())).unwrap();
    match Cell::from_file(&mut reader, docs).unwrap().0 {
        Cell::Value(x) => (bytes, x),
        other => panic!("{other:?}"),
    }
}

/// The name of a column can hold a space, also in a table within a value.
#[test]
fn a_file_holds_a_table_whose_column_has_any_name() {
    let docs = docs(10);
    let name = QualifiedName::parse("t::Study").unwrap();
    let text = r#"{"$type": "t::Study", "$types": {"t::Study": 1, "t::Visits": 1},
        "visits": {"$length": 2, "mean sbp": [120, 118]}}"#;
    let x = Cell::from_document(text, &name, true, &Within::session(&docs)).unwrap();
    let Cell::Value(x) = x else { panic!("{x:?}") };
    assert_eq!(file(&x, &docs).1, x);
}

#[test]
fn a_cell_and_a_handle_take_few_bytes() {
    assert_eq!(size_of::<Cell>(), 24);
    assert_eq!(size_of::<OwnedView<'_>>(), 16);
    assert_eq!(size_of::<OwnedValue>(), 8);
}

#[test]
fn a_missing_number_has_one_form() {
    let missing = [
        Cell::integer(i32::MIN),
        Cell::position(i32::MIN),
        Cell::date(i32::MIN),
        Cell::double(f64::from_bits(crate::abi::NA_DOUBLE_BITS)),
        Cell::civil_datetime(i64::MIN),
        Cell::datetime(i64::MIN, None),
    ];
    assert!(missing.iter().all(|x| matches!(x, Cell::Missing)));
    assert!(matches!(Cell::double(f64::NAN), Cell::Double(x) if x.is_nan()));
}

#[test]
fn a_vector_has_at_most_the_rows_of_a_table() {
    assert!(check_length(2_147_483_647).is_ok());
    assert_eq!(
        check_length(2_147_483_648).unwrap_err().code,
        "length_above_max"
    );
}

#[test]
fn a_construction_fills_the_fields_not_given() {
    let docs = docs(10);
    let x = fit(&docs);
    assert!(matches!(x.cells()[0], Cell::Double(0.5)));
    assert!(matches!(x.cells()[2], Cell::Absent));
    assert_eq!(
        codes(make("t::Fit", vec![Cell::Omitted; 4], &docs)),
        ["missing_field"]
    );
    assert_eq!(
        codes(make("t::Fit", vec![Cell::Omitted; 3], &docs)),
        ["type_mismatch"]
    );
    let low = vec![
        Cell::double(-1.0),
        doubles(&[]),
        Cell::Omitted,
        Cell::Omitted,
    ];
    assert_eq!(codes(make("t::Fit", low, &docs)).len(), 1);
    let rule = vec![
        Cell::double(2.0),
        doubles(&[]),
        Cell::Omitted,
        Cell::Omitted,
    ];
    let Err(Refused::Invalid(e)) = make("t::Fit", rule, &docs) else {
        panic!("a rule fails")
    };
    assert_eq!(e[0].code, "rule_violation");
}

#[test]
fn a_construction_stores_each_field_in_the_form_of_its_type() {
    let docs = docs(10);
    let list = OwnedList::new(vec![Cell::double(1.0), Cell::integer(2)]).unwrap();
    let integers = Cell::column(OwnedColumn::Integer(vec![1, 2].into())).unwrap();
    for steps in [Cell::List(Arc::new(list)), integers] {
        let cells = vec![Cell::integer(0), steps, Cell::Omitted, Cell::Omitted];
        let (x, changes) = make("t::Fit", cells, &docs).unwrap();
        assert!(matches!(x.cells()[0], Cell::Double(0.0)));
        assert!(matches!(&x.cells()[1], Cell::Column(x)
            if matches!(&**x, OwnedColumn::Double(x) if **x == [1.0, 2.0])));
        assert!(
            changes.iter().any(|c| c.code == "stored_as_double"),
            "{changes:?}"
        );
    }
    // An empty list has the kind of its field.
    let empty = Cell::List(Arc::new(OwnedList::new(Vec::new()).unwrap()));
    let (x, _) = make(
        "t::Fit",
        vec![Cell::Omitted, empty, Cell::Omitted, Cell::Omitted],
        &docs,
    )
    .unwrap();
    assert!(matches!(&x.cells()[1], Cell::Column(x) if matches!(**x, OwnedColumn::Double(_))));
    // A vector of missing logicals alone is one of missing values, and refused here.
    let missing = LogicalColumn::new(vec![i32::MIN].into()).unwrap();
    let missing = Cell::column(OwnedColumn::Logical(missing)).unwrap();
    let cells = vec![Cell::Omitted, missing, Cell::Omitted, Cell::Omitted];
    assert_eq!(codes(make("t::Fit", cells, &docs)), ["missing_value"]);
}

#[test]
fn the_date_times_of_a_list_have_one_zone() {
    let docs = docs(10);
    let at = |zones: [&str; 2]| {
        let items = zones.map(|z| Cell::datetime(0, Some(z.into())));
        let list = OwnedList::new(items.to_vec()).unwrap();
        make("t::Times", vec![Cell::List(Arc::new(list))], &docs)
    };
    let (x, _) = at(["Asia/Tokyo", "Asia/Tokyo"]).unwrap();
    assert!(matches!(&x.cells()[0], Cell::Column(x)
        if matches!(&**x, OwnedColumn::DateTime(x) if x.zone() == Some("Asia/Tokyo"))));
    assert_eq!(codes(at(["Asia/Tokyo", "UTC"])), ["zones_differ"]);
}

#[test]
fn a_change_shares_the_other_fields() {
    let docs = docs(10);
    let x = fit(&docs);
    let change = |cells| x.with_fields(cells, &docs, Options::default());
    let (y, _) = change(vec![(0, Cell::double(0.25))]).unwrap();
    assert!(x != y && matches!(y.cells()[0], Cell::Double(0.25)));
    let (Cell::Column(a), Cell::Column(b)) = (&x.cells()[1], &y.cells()[1]) else {
        panic!("a vector")
    };
    assert!(Arc::ptr_eq(a, b));
    // An omitted field returns to its default.
    let back = y.with_fields(vec![(0, Cell::Omitted)], &docs, Options::default());
    let back = back.unwrap().0;
    assert_eq!(back, x);
    assert_eq!(
        back.content_hash(SensitiveMode::Include, &Settings::default())
            .unwrap(),
        x.content_hash(SensitiveMode::Include, &Settings::default())
            .unwrap()
    );
    assert_eq!(
        codes(change(vec![(0, Cell::double(2.0))])),
        ["rule_violation"]
    );
    assert_eq!(codes(change(vec![(1, Cell::Omitted)])), ["missing_field"]);
    assert_eq!(codes(change(vec![(9, Cell::Absent)])), ["type_mismatch"]);
}

#[test]
fn a_value_keeps_the_type_that_it_was_checked_under() {
    let (wide, narrow) = (docs(10), docs(2));
    let x = fit(&wide);
    let hash = x
        .content_hash(SensitiveMode::Include, &Settings::default())
        .unwrap();
    // A change of another field reads the value under its own definition.
    let change = vec![(0, Cell::double(0.25))];
    let (y, _) = x.with_fields(change, &narrow, Options::default()).unwrap();
    assert!(y.value_type().is_same(x.value_type()));
    assert!(!ty("t::Fit", &narrow).is_same(x.value_type()));
    // Its file states that definition, which a session that declares another reads.
    let (_, read) = file(&x, &narrow);
    assert_eq!(read, x);
    assert_eq!(
        read.content_hash(SensitiveMode::Include, &Settings::default())
            .unwrap(),
        hash
    );
    // A value given for a field is one of the definition in force there.
    let cells = vec![Cell::Omitted, doubles(&[]), Cell::Omitted, boxed(3, &wide)];
    assert_eq!(codes(make("t::Fit", cells, &narrow)).len(), 1);
    let cells = vec![Cell::Omitted, doubles(&[]), Cell::Omitted, boxed(1, &wide)];
    let (z, _) = make("t::Fit", cells, &narrow).unwrap();
    let Cell::Value(held) = &z.cells()[3] else {
        panic!("a value")
    };
    assert!(held.value_type().is_same(&ty("t::Box", &narrow)));
}

/// The definition of `t::Any` does not name `t::Crate`, so a change reads a value of it
/// under the declaration in force.
#[test]
fn a_value_of_an_unnamed_type_is_read_again_after_its_type_changes() {
    let (wide, narrow) = (docs(10), docs(2));
    let any = |weight| {
        let cells = vec![Cell::integer(1), Cell::integer(weight)];
        let held = Cell::Value(make("t::Crate", cells, &wide).unwrap().0);
        make("t::Any", vec![held, boxed(1, &wide)], &wide)
            .unwrap()
            .0
    };
    let change =
        |x: &OwnedValue, docs| x.with_fields(vec![(1, boxed(2, &wide))], docs, Options::default());
    let x = any(3);
    assert!(change(&x, &wide).is_ok());
    assert_eq!(codes(change(&x, &narrow)).len(), 1);
    let (y, _) = change(&any(1), &narrow).unwrap();
    let Cell::Value(held) = &y.cells()[0] else {
        panic!("a value")
    };
    assert!(held.value_type().is_same(&ty("t::Crate", &narrow)));
    // Its file and its hash read the type that the definition does not name.
    assert_eq!(file(&x, &narrow).1, x);
    assert_ne!(
        x.content_hash(SensitiveMode::Include, &Settings::default())
            .unwrap(),
        y.content_hash(SensitiveMode::Include, &Settings::default())
            .unwrap()
    );
}

#[test]
fn a_path_leads_to_a_field_and_states_whether_it_is_sensitive() {
    let docs = docs(10);
    let x = make("t::Any", vec![boxed(3, &docs), boxed(4, &docs)], &docs);
    let x = x.unwrap().0;
    let open = x.at(&["x", "size"]).unwrap();
    assert!(!open.sensitive && open.view.integer().unwrap() == 3);
    let secret = x.at(&["secret", "size"]).unwrap();
    assert!(secret.sensitive && secret.view.integer().unwrap() == 4);
    assert!(x.at(&["secret", "width"]).is_none() && x.at(&[]).is_none());
    assert_eq!(format!("{x:?}"), "a value of `t::Any`");
}

/// `x` within a `t::Node`, at the field `at`: directly, in a list, or in a map.
fn within(x: Cell, at: usize, docs: &Snapshot) -> Result<Cell, Refused> {
    let held = match at {
        0 => x,
        1 => Cell::List(Arc::new(OwnedList::new(vec![x])?)),
        _ => {
            let values = Cell::List(Arc::new(OwnedList::new(vec![x])?));
            Cell::Map(Arc::new(OwnedMap::new(vec!["a".into()], values)?))
        }
    };
    let mut cells = vec![Cell::Omitted; 3];
    cells[at] = held;
    Ok(Cell::Value(make("t::Node", cells, docs)?.0))
}

/// Runs `f` on a thread of `kb` KB of stack.
fn on_stack<T: Send + 'static>(kb: usize, f: impl FnOnce() -> T + Send + 'static) -> T {
    let thread = std::thread::Builder::new().stack_size(kb * 1024);
    thread.spawn(f).unwrap().join().unwrap()
}

/// The deepest `t::Node` of the steps `steps`, repeated.
fn deepest(steps: &[usize], docs: &Snapshot) -> OwnedValue {
    let leaf = make("t::Node", vec![Cell::Omitted; 3], docs).unwrap().0;
    let (mut x, mut levels) = (Cell::Value(leaf), 1);
    for &at in steps.iter().cycle() {
        // A list and a map are a level of their own.
        match within(x.clone(), at, docs) {
            Ok(made) => (x, levels) = (made, levels + 1 + u32::from(at > 0)),
            Err(e) => {
                assert_eq!(codes(Err(e)), ["too_deep"]);
                break;
            }
        }
    }
    assert!(
        levels <= MAX_NESTING && levels + 2 > MAX_NESTING,
        "{steps:?}: {levels}"
    );
    let Cell::Value(x) = x else { panic!("a node") };
    x
}

/// Every walk of the deepest value ends within the stack of a thread of Rust, 2 MB, in a
/// debug build, whose frames are the largest, and its drop within an eighth of it.
#[test]
fn a_value_made_in_steps_nests_as_deep_as_every_walk_goes() {
    for steps in [&[0][..], &[1], &[2], &[0, 1, 2]] {
        let held = on_stack(2048, move || {
            let docs = docs(10);
            let (x, y) = (deepest(steps, &docs), deepest(steps, &docs));
            assert_eq!(x, y);
            let settings = Settings::default();
            assert_eq!(
                x.content_hash(SensitiveMode::Include, &settings).unwrap(),
                y.content_hash(SensitiveMode::Include, &settings).unwrap()
            );
            let (bytes, read) = file(&x, &docs);
            assert_eq!(read, x);
            assert_eq!(file(&read, &docs).0, bytes);
            assert_eq!(format!("{x:?}"), "a value of `t::Node`");
            [x, y, read]
        });
        on_stack(256, move || drop(held));
    }
}

#[test]
fn a_host_s_value_becomes_cells() {
    let docs = docs(10);
    let input = serde_json::json!({"steps": [1.0, 2.0], "held": {"size": 3}});
    let within = Within::session(&docs);
    let name = QualifiedName::parse("t::Fit").unwrap();
    let Ok(Cell::Value(x)) = Cell::of_named(Json::new(&input), &name, &within) else {
        panic!("a value")
    };
    assert_eq!(x, fit(&docs));
}

/// `t::Shape`, of a unit variant, a variant with a field, and one that holds a `t::Box`.
fn shapes() -> Snapshot {
    let types = serde_json::json!([
        {"kind": "struct", "name": "Box", "version": 1, "fields": [
            {"name": "size", "type": {"kind": "integer"}},
        ]},
        {"kind": "enum", "name": "Shape", "version": 1, "tag": "type", "variants": [
            {"kind": "unit", "name": "Point"},
            {"kind": "struct", "name": "Round", "fields": [{"name": "r", "type": {"kind": "double", "min": 0}}]},
            {"kind": "newtype", "name": "Held", "of": "t::Box"},
        ]},
        {"kind": "struct", "name": "Drawn", "version": 1, "fields": [
            {"name": "shape", "type": {"kind": "named", "name": "t::Shape"}},
        ]},
    ]);
    let text = serde_json::json!({"$ir": 1, "namespace": "t", "types": types});
    let set = DocumentSet::from_json(&[text.to_string()], &NoLookup).unwrap();
    Snapshot::new(Arc::new(set))
}

#[test]
fn a_value_of_an_enum_names_its_variant() {
    let docs = shapes();
    let shape = ty("t::Shape", &docs);
    let make = |variant, cells| {
        OwnedValue::construct(&shape, variant, cells, &docs, Options::default()).map(|made| made.0)
    };
    let round = make(1, vec![Cell::double(2.0)]).unwrap();
    assert_eq!((round.variant(), round.variant_index()), (Some("Round"), 1));
    assert!(round.newtype_content().is_none());
    assert!(make(1, vec![Cell::double(-1.0)]).is_err());
    assert_eq!(make(0, vec![]).unwrap().variant(), Some("Point"));
    assert_eq!(shape.variants(), 3);
    assert!(shape.newtype(0).is_none() && shape.newtype(3).is_none());
    assert_eq!(shape.newtype(2).unwrap().name(), ty("t::Box", &docs).name());
}

#[test]
fn a_value_of_a_struct_is_one_of_the_newtype_variant_that_holds_it() {
    let docs = shapes();
    let held = boxed(3, &docs);
    let (drawn, _) = make("t::Drawn", vec![held.clone()], &docs).unwrap();
    let (_, back) = file(&drawn, &docs);
    assert_eq!(back, drawn);
    let Some(Cell::Value(shape)) = back.cells().first() else {
        panic!("a value")
    };
    let content = shape.newtype_content();
    let Cell::Value(held) = held else {
        panic!("a value")
    };
    assert_eq!(content.as_ref().unwrap_or(shape), &held);
}

fn _is_shared_between_threads(x: OwnedValue) -> impl Send + Sync {
    x
}

/// A text in the form of an element of a page.
const FORGED: &str = "<script>alert(1)</script>";

#[test]
fn a_notebook_shows_each_text_escaped_and_no_sensitive_content() {
    let text = serde_json::json!({"kind": "character"});
    let types = serde_json::json!([
        {"kind": "struct", "name": "Key", "version": 1, "description": FORGED, "fields": [
            {"name": "label", "type": text},
            {"name": "token", "type": text, "sensitive": true},
        ]},
    ]);
    let set = serde_json::json!({"$ir": 1, "namespace": "t", "types": types});
    let set = DocumentSet::from_json(&[set.to_string()], &NoLookup).unwrap();
    let docs = Snapshot::new(Arc::new(set));
    let ty = ty("t::Key", &docs);
    let given = vec![Cell::Text(FORGED.into()), Cell::Text("hunter2".into())];
    let x = make("t::Key", given, &docs).unwrap().0;
    let options = LayoutOptions::default().syntax(&PythonSyntax);
    let of_value = notebook_html(&x.layout(&options));
    let of_type = notebook_html(&type_text("t::Key", ty.def(), &ty, &PythonSyntax));
    assert!(of_value.contains("&lt;sensitive&gt;"), "{of_value}");
    // The content of `label`, and the description of the type.
    for html in [of_value, of_type] {
        assert!(html.starts_with("<pre class=\"r8\""), "{html}");
        assert!(
            html.contains("&lt;script&gt;alert(1)&lt;/script&gt;"),
            "{html}"
        );
        assert!(!html.contains("<script"), "{html}");
        assert!(!html.contains("hunter2"), "{html}");
    }
}

/// The file `name` of the contents `text`, with the secondary file `.bai` where `is_indexed`.
fn read(name: &str, text: &str, is_indexed: bool) -> OwnedFile {
    let contents = |name: &str, text: &str| FileContents {
        basename: name.into(),
        digest: crate::identity::Digest::of(text.as_bytes()),
        size: text.len() as u64,
    };
    let beside = is_indexed.then(|| (".bai".into(), contents(&format!("{name}.bai"), "index")));
    let path = Some(format!("/data/{name}").into());
    let beside = Vec::from_iter(beside);
    OwnedFile::new(
        contents(name, text),
        path,
        Some(crate::file_format::FileFormat::Bam),
        beside,
    )
    .unwrap()
}

fn held(x: OwnedFile) -> Cell {
    Cell::File(Arc::new(x))
}

/// A list of files, each given by its name and its contents.
fn files(of: &[(&str, &str)]) -> Cell {
    let of = of.iter().map(|(name, text)| held(read(name, text, false)));
    Cell::List(Arc::new(OwnedList::new(of.collect()).unwrap()))
}

fn reads(bam: Cell, notes: Cell, docs: &Snapshot) -> OwnedValue {
    let cells = vec![bam, notes, Cell::Omitted, Cell::Omitted];
    make("t::Reads", cells, docs).unwrap().0
}

/// Two files of the same contents are one value, whatever their names, on every path.
#[test]
fn a_file_is_known_by_its_contents() {
    let docs = docs(10);
    let bam = |name: &str, text: &str| held(read(name, text, true));
    let of =
        |name: &str, text: &str, note: &str| reads(bam(name, text), files(&[(note, "a")]), &docs);
    let x = of("s1.bam", "contents", "n.txt");
    let (renamed, other) = (
        of("s2.bam", "contents", "m.txt"),
        of("s1.bam", "more", "n.txt"),
    );
    let hash = |x: &OwnedValue| {
        x.content_hash(SensitiveMode::Refuse, &Settings::default())
            .unwrap()
    };
    assert_eq!(x, renamed);
    assert_eq!(hash(&x), hash(&renamed));
    assert_ne!(x, other);
    assert_ne!(hash(&x), hash(&other));

    let list = |x: &OwnedValue| x.cells().to_vec();
    assert!(equal_cells(&list(&x), &list(&renamed)));
    assert!(!equal_cells(&list(&x), &list(&other)));
    let in_process = |x: &OwnedValue| {
        let mut h = std::hash::DefaultHasher::new();
        hash_cells(&list(x), &mut h);
        std::hash::Hasher::finish(&h)
    };
    assert_eq!(in_process(&x), in_process(&renamed));

    // A file with its index is another value than the file alone.
    assert_ne!(
        read("s1.bam", "contents", true),
        read("s1.bam", "contents", false)
    );

    // The hash that a step of a workflow reads tells the names apart.
    let named = |x: &OwnedValue| {
        let options = crate::hash::HashOptions {
            file_names: true,
            ..Default::default()
        };
        let name = x.value_type().name();
        crate::hash::content_hash(OwnedView::of_value(x), name, &docs, &options).unwrap()
    };
    assert_ne!(named(&x), named(&renamed));
    assert_ne!(named(&x), hash(&x));
    assert_eq!(named(&x), named(&of("s1.bam", "contents", "n.txt")));
}

/// The bytes that the hash reads of a file: `R8V2`, the type, its declaration, and the
/// tag 22.
#[test]
fn the_hash_of_a_file_reads_its_digests() {
    let docs = docs(10);
    let x = reads(held(read("s1.bam", "contents", true)), Cell::Absent, &docs);
    let digest = |t: &str| *crate::identity::Digest::of(t.as_bytes()).bytes();
    let text = |out: &mut Vec<u8>, t: &str| {
        out.extend((t.len() as u64).to_le_bytes());
        out.extend(t.as_bytes());
    };
    let mut bytes = b"R8V2".to_vec();
    text(&mut bytes, "t::Reads");
    let declared = crate::identity::declaration_hash(x.value_type().name(), &docs);
    bytes.extend(declared.bytes());
    bytes.push(17);
    bytes.extend(4_u32.to_le_bytes());
    bytes.extend([22, 0]);
    bytes.extend(digest("contents"));
    bytes.extend(1_u32.to_le_bytes());
    text(&mut bytes, ".bai");
    bytes.extend(digest("index"));
    bytes.extend([0, 0, 0]);
    let hash = x.content_hash(SensitiveMode::Refuse, &Settings::default());
    assert_eq!(
        hash.unwrap(),
        crate::identity::Digest::of(&bytes).to_string()
    );
}

/// The construction and each write of a field refuse a file that the type does not take,
/// and a string.
#[test]
fn a_file_is_checked_at_construction_and_at_a_write() {
    let docs = docs(10);
    let good = || held(read("s1.bam", "contents", true));
    let x = reads(good(), Cell::Omitted, &docs);
    let text = || Cell::Text("s1.bam".into());
    let one = |x: Cell| Cell::List(Arc::new(OwnedList::new(vec![x]).unwrap()));
    let map = |x: Cell| {
        Cell::Map(Arc::new(
            OwnedMap::new(
                vec!["a".into()],
                Cell::List(Arc::new(OwnedList::new(vec![x]).unwrap())),
            )
            .unwrap(),
        ))
    };
    let twice = files(&[("a.txt", "a"), ("b.txt", "a")]);
    for (field, cell, code) in [
        (
            0,
            held(read("s1.bam", "contents", false)),
            "secondary_file_missing",
        ),
        (0, text(), "type_mismatch"),
        (0, Cell::integer(1), "type_mismatch"),
        (0, Cell::Absent, "missing_value"),
        (1, one(text()), "type_mismatch"),
        (2, twice, "not_unique"),
        (3, map(text()), "type_mismatch"),
    ] {
        let mut cells = vec![good(), Cell::Omitted, Cell::Omitted, Cell::Omitted];
        cells[field] = cell.clone();
        assert_eq!(
            codes(make("t::Reads", cells, &docs)),
            [code],
            "{field}: {cell:?}"
        );
        let written = x.with_fields(vec![(field, cell.clone())], &docs, Options::default());
        assert_eq!(codes(written), [code], "{field}: {cell:?}");
    }
    let named = map(held(read("n.txt", "a", false)));
    let cells = vec![
        good(),
        Cell::Absent,
        files(&[("a", "a"), ("b", "b")]),
        named,
    ];
    let x = make("t::Reads", cells, &docs).unwrap().0;
    // A conversion shares the file that the core holds.
    let again = Cell::of_named(
        OwnedView::of_value(&x),
        x.value_type().name(),
        &Within::session(&docs),
    );
    assert!(matches!(again.unwrap(), Cell::Value(y) if y == x));
}

#[test]
fn a_file_prints_its_name_and_its_size() {
    let docs = docs(10);
    let x = reads(
        held(read("s1.bam", "contents", true)),
        files(&[("n.txt", "a")]),
        &docs,
    );
    let shown = x.layout(&LayoutOptions::default()).to_string();
    assert!(shown.contains("file s1.bam (8 B, with .bai)"), "{shown}");
    assert!(!shown.contains("/data"), "{shown}");
}

/// The endings of the secondary files stand in the order in which the value holds them.
#[test]
fn a_file_prints_the_endings_of_its_secondary_files() {
    let docs = docs(10);
    for (endings, note) in [
        (&[][..], "(8 B)"),
        (&[".fai"], "(8 B, with .fai)"),
        (&[".gzi", ".fai"], "(8 B, with .fai and .gzi)"),
        (
            &[".fai", ".gzi", "^.dict"],
            "(8 B, with .fai, .gzi, and ^.dict)",
        ),
        (&[".a", ".b", ".c", ".d"], "(8 B, with .a, .b, and 2 more)"),
    ] {
        let beside = endings.iter().map(|e| {
            let name = crate::value::secondary_name("s1.fa", e);
            let digest = crate::identity::Digest::of(e.as_bytes());
            let basename = name.into();
            let size = 1;
            (
                (*e).into(),
                FileContents {
                    basename,
                    digest,
                    size,
                },
            )
        });
        let contents = read("s1.fa", "contents", false).contents().clone();
        let x = OwnedFile::new(contents, None, None, beside.collect()).unwrap();
        let ty = crate::ir::build::file(None, Vec::new()).unwrap();
        let options = LayoutOptions::default();
        let cell = held(x);
        let x = OwnedView::of(&cell);
        let shown = crate::layout::layout_field(&ty, x, &docs, &options, &mut |_, _, _| None);
        assert_eq!(shown.to_string(), format!("file s1.fa {note}"));
    }
}

/// The directory `name`, of a directory `logs` and of the files `of`, each its path and its
/// contents.
fn directory(name: &str, of: &[(&str, &str)]) -> Cell {
    let entries = of.iter().map(|(path, text)| {
        let entry = DirectoryEntry::File {
            digest: crate::identity::Digest::of(text.as_bytes()),
            size: text.len() as u64,
        };
        ((*path).into(), entry)
    });
    let logs = [("logs".into(), DirectoryEntry::Directory)];
    let path = Some(format!("/data/{name}").into());
    let x = OwnedDirectory::new(name.into(), path, entries.chain(logs).collect());
    Cell::Directory(Arc::new(x.unwrap()))
}

/// A directory is known by its entries, at construction, at a write, in equality, and in
/// the hash.
#[test]
fn a_directory_is_known_by_its_entries() {
    let docs = docs(10);
    let of = |name: &str, text: &str| {
        let cells = vec![directory(name, &[("quant.sf", text), ("logs/a", "a")])];
        make("t::Run", cells, &docs).unwrap().0
    };
    let (x, renamed, other) = (of("run", "q"), of("run2", "q"), of("run", "r"));
    let hash = |x: &OwnedValue, file_names: bool| {
        let options = crate::hash::HashOptions {
            file_names,
            ..Default::default()
        };
        let name = x.value_type().name();
        crate::hash::content_hash(OwnedView::of_value(x), name, &docs, &options).unwrap()
    };
    assert_eq!(x, renamed);
    assert_eq!(hash(&x, false), hash(&renamed, false));
    assert_ne!(hash(&x, true), hash(&renamed, true));
    assert_ne!(x, other);
    assert_ne!(hash(&x, false), hash(&other, false));
    let in_process = |x: &OwnedValue| {
        let mut h = std::hash::DefaultHasher::new();
        hash_cells(x.cells(), &mut h);
        std::hash::Hasher::finish(&h)
    };
    assert!(equal_cells(x.cells(), renamed.cells()));
    assert_eq!(in_process(&x), in_process(&renamed));

    for (cell, code) in [
        (directory("run", &[]), "directory_entry_missing"),
        (held(read("s1.bam", "a", false)), "type_mismatch"),
        (Cell::Text("run".into()), "type_mismatch"),
        (Cell::Absent, "missing_value"),
    ] {
        assert_eq!(codes(make("t::Run", vec![cell.clone()], &docs)), [code]);
        let written = x.with_fields(vec![(0, cell.clone())], &docs, Options::default());
        assert_eq!(codes(written), [code], "{cell:?}");
    }
    let shown = x.layout(&LayoutOptions::default()).to_string();
    assert!(shown.contains("directory run (2 files, 2 B)"), "{shown}");
    let again = Cell::of_named(
        OwnedView::of_value(&x),
        x.value_type().name(),
        &Within::session(&docs),
    );
    assert!(matches!(again.unwrap(), Cell::Value(y) if y == x));
}

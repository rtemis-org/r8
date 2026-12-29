use std::fs;
use std::sync::Arc;

use rtemis_r8::ir::{Callee, FieldPath, FieldType, Logic, Operator, RuleDef, WorkflowDef};
use rtemis_r8::name::{Name, QualifiedName};
use rtemis_r8::registry::Registry;
use rtemis_r8::rules::TypeLookup;
use rtemis_r8_io::SessionHashes;

use super::*;
use crate::calls::WRITE_TABLE;
use crate::prepare::WorkflowCall;
use crate::tables::TABLE_FUNCTIONS;
use crate::values::{Held, Values};

/// A folder with the file `a.csv`, removed at its end.
struct Folder(PathBuf);

impl Folder {
    fn new(name: &str) -> Folder {
        let own = format!("r8-keys-{name}-{}", std::process::id());
        let path = std::env::temp_dir().join(own);
        let _ = fs::remove_dir_all(&path);
        fs::create_dir_all(&path).expect("a folder");
        let folder = Folder(path);
        folder.write("a.csv", "crp\n4\n");
        folder
    }

    fn write(&self, name: &str, text: &str) {
        fs::write(self.0.join(name), text).expect("a file");
    }

    fn file(&self, name: &str) -> Held {
        let mut hashes = SessionHashes::default();
        let read = read_file(name, &self.0, &[], &mut hashes, &mut |_| {});
        held(Given::One(Cell::File(Arc::new(read.expect("a file").0))))
    }
}

impl Drop for Folder {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}

fn held(given: Given) -> Held {
    Held {
        given,
        ..Held::undecided()
    }
}

fn text(x: &str) -> Held {
    held(Given::One(Cell::Text(x.into())))
}

fn source(name: &str) -> Argument {
    Argument::Source(FieldPath::new(&[name]).expect("a path"))
}

fn logical(x: bool) -> Argument {
    Argument::Constant(Constant::Value {
        ty: FieldType::Logical,
        value: Literal::Logical(x),
    })
}

fn call(function: &str, args: Vec<(&str, Argument)>) -> StepCall {
    let name = QualifiedName::parse(&format!("R8::{function}")).expect("a name");
    StepCall {
        callee: Callee::Function(name),
        args: args.into_iter().map(|(n, a)| (n.into(), a)).collect(),
    }
}

/// `read_table(file, delimiter = mark)`.
fn read() -> StepCall {
    call(
        "read_table",
        vec![("file", source("file")), ("delimiter", source("mark"))],
    )
}

/// The key of `call` in a run of the build `build` whose values are `values`.
fn key_in(
    build: Option<&str>,
    settings: Vec<(String, String)>,
    call: &StepCall,
    values: Vec<(&str, Held)>,
) -> Option<Digest> {
    let def = WorkflowDef {
        name: Name::new("w").expect("a name"),
        description: String::new(),
        params: Vec::new(),
        positional: None,
        return_type: None,
        rules: Vec::new(),
        steps: Vec::new(),
        reached: Vec::new(),
    };
    let mut held = Values::default();
    for (name, x) in values {
        held.add(Name::new(name).expect("a name"), x);
    }
    let call_of_run = WorkflowCall {
        name: QualifiedName::parse("pa::w").expect("a name"),
        def: &def,
        arguments: Vec::new(),
        script: None,
        runs: Path::new("/"),
        directory: Path::new("/"),
        environment: Vec::new(),
        docs: Registry::new().snapshot(),
        rerun_all: false,
        build,
        hash_tables: false,
        zone: None,
    };
    let mut preparing = Preparing {
        call: &call_of_run,
        programs: Vec::new(),
        values: held,
        hashes: &mut SessionHashes::default(),
        report: &mut |_| {},
        on_code_change: None,
        settings,
    };
    preparing.function_key(call).expect("the files read")
}

fn key(call: &StepCall, values: Vec<(&str, Held)>) -> Option<Digest> {
    key_in(Some("1.0.0"), settings(), call, values)
}

#[test]
fn what_can_change_a_table_changes_its_key() {
    let folder = Folder::new("read");
    let mark = |x: &str| vec![("file", folder.file("a.csv")), ("mark", text(x))];
    let own = key(&read(), mark(","));
    assert!(own.is_some());
    assert_eq!(key(&read(), mark(",")), own);
    // The same contents under the same name in another folder.
    fs::create_dir(folder.0.join("moved")).expect("a folder");
    folder.write("moved/a.csv", "crp\n4\n");
    let at = |name: &str| vec![("file", folder.file(name)), ("mark", text(","))];
    assert_eq!(key(&read(), at("moved/a.csv")), own);

    let mut keys = vec![own];
    keys.push(key(&read(), mark(";")));
    keys.push(key_in(Some("1.0.1"), settings(), &read(), mark(",")));
    let portable = vec![("math_library".to_string(), "portable".to_string())];
    keys.push(key_in(Some("1.0.0"), portable, &read(), mark(",")));
    // The ending of a name can state the format.
    folder.write("a.tsv", "crp\n4\n");
    keys.push(key(&read(), at("a.tsv")));
    // An argument without a value counts as left out.
    let absent = vec![
        ("file", folder.file("a.csv")),
        ("mark", held(Given::Absent)),
    ];
    let left_out = key(
        &call("read_table", vec![("file", source("file"))]),
        at("a.csv"),
    );
    assert_eq!(key(&read(), absent), left_out);
    keys.push(left_out);
    folder.write("a.csv", "crp\n5\n");
    keys.push(key(&read(), mark(",")));
    folder.write("a.csv.r8h", "one");
    keys.push(key(&read(), mark(",")));
    folder.write("a.csv.r8h", "other");
    keys.push(key(&read(), mark(",")));
    for (i, a) in keys.iter().enumerate() {
        assert!(a.is_some() && !keys[i + 1..].contains(a), "{i}");
    }
}

#[test]
fn a_descriptor_that_the_call_leaves_out_changes_no_key() {
    let folder = Folder::new("descriptor");
    let values = || {
        vec![
            ("file", folder.file("a.csv")),
            ("is_read", held(Given::One(Cell::Logical(false)))),
        ]
    };
    for argument in [logical(false), source("is_read")] {
        let call = call(
            "read_table",
            vec![("file", source("file")), ("descriptor", argument)],
        );
        let _ = fs::remove_file(folder.0.join("a.csv.r8h"));
        let own = key(&call, values());
        folder.write("a.csv.r8h", "one");
        assert_eq!(key(&call, values()), own);
    }
}

#[test]
fn a_table_is_known_by_the_key_of_its_step() {
    let made = |of: &str| Held::table(Some(Digest::of(of.as_bytes())));
    let sort = |x: Vec<(&str, Argument)>| {
        let mut args = vec![("x", source("x"))];
        args.extend(x);
        call("sort", args)
    };
    let own = key(&sort(vec![]), vec![("x", made("labs"))]);
    assert!(own.is_some());
    assert_ne!(key(&sort(vec![]), vec![("x", made("other"))]), own);
    // A sensitive table keeps its key, which reads no cell.
    let sensitive = Held {
        sensitive: true,
        ..made("labs")
    };
    assert_eq!(key(&sort(vec![]), vec![("x", sensitive)]), own);
    // The threads and the messages change no table.
    let quiet = sort(vec![
        ("verbosity", logical(false)),
        ("n_threads", logical(true)),
    ]);
    assert_eq!(key(&quiet, vec![("x", made("labs"))]), own);
}

/// `filter(x, rule = crp > of)`.
fn above(of: Logic) -> StepCall {
    let crp = Logic::Path(FieldPath::new(&["crp"]).expect("a path"));
    let rule = Constant::Rule(RuleDef {
        id: None,
        invariant: rtemis_r8::ir::build::call(Operator::Gt, vec![crp, of]),
        when: None,
        description: None,
        inherited_from: None,
    });
    let args = vec![("x", source("x")), ("rule", Argument::Constant(rule))];
    call("filter", args)
}

/// A value of the workflow in a condition gives the key of the value written there, and none
/// where it is sensitive or not known yet.
#[test]
fn a_value_in_a_condition_is_part_of_the_key() {
    let least = || Logic::Source(FieldPath::new(&["least"]).expect("a path"));
    let of = |l: Logic, least: Held| {
        let labs = Held::table(Some(Digest::of(b"labs")));
        key(&above(l), vec![("x", labs), ("least", least)])
    };
    let cell = |x: Cell| held(Given::One(x));
    let five = of(least(), cell(Cell::Integer(5)));
    assert!(five.is_some());
    assert_eq!(of(Logic::Integer(5), cell(Cell::Integer(5))), five);
    assert_ne!(of(least(), cell(Cell::Integer(6))), five);
    let day = Logic::String("2024-01-31".into());
    let none = || held(Given::Absent);
    assert_eq!(of(least(), cell(Cell::Date(19_753))), of(day, none()));
    let sensitive = Held {
        sensitive: true,
        ..cell(Cell::Integer(5))
    };
    assert_eq!(of(least(), sensitive), None);
    assert_eq!(of(least(), held(Given::Later)), None);
}

#[test]
fn a_step_without_an_identity_of_each_value_has_no_key() {
    let folder = Folder::new("none");
    let of = |file: Held, mark: Held| key(&read(), vec![("file", file), ("mark", mark)]);
    let file = || folder.file("a.csv");
    assert!(of(file(), text(",")).is_some());
    let sensitive = |x: Held| Held {
        sensitive: true,
        ..x
    };
    assert_eq!(of(file(), sensitive(text(","))), None);
    assert_eq!(of(sensitive(file()), text(",")), None);
    assert_eq!(of(Held::undecided(), text(",")), None);
    // A table whose step has no key.
    let sort = call("sort", vec![("x", source("x"))]);
    assert_eq!(key(&sort, vec![("x", Held::table(None))]), None);
    // A build that states no identity.
    let values = vec![("file", file()), ("mark", text(","))];
    assert_eq!(key_in(None, settings(), &read(), values), None);
}

/// A key states each value that a table depends on, so none of these functions draws a number
/// that its call does not state: none is declared to draw one, and none takes a seed that the
/// call could leave out.
#[test]
fn no_function_of_a_step_draws_random_numbers() {
    let docs = Registry::new().snapshot();
    for function in TABLE_FUNCTIONS.into_iter().chain([WRITE_TABLE]) {
        let name = QualifiedName::parse(&format!("R8::{function}")).expect("a name");
        let (is_random, params) = match (docs.function_of(&name), docs.trait_of(&name)) {
            (Some(f), _) => (f.stochastic, &f.params),
            (None, Some(t)) => (t.methods[0].stochastic, &t.methods[0].params),
            (None, None) => panic!("`{function}` is not declared"),
        };
        let has_seed = params.iter().any(|p| p.name() == "seed");
        assert!(!is_random && !has_seed, "{function}");
    }
}

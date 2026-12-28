//! The types of a file and of a directory in a value: an absent one is written
//! to a `.r8d` file and read back, and every reader and writer refuses another
//! with one code.

use rtemis_r8::access::Json;
use rtemis_r8::compiled::Snapshot;
use rtemis_r8::ir::IrDocument;
use rtemis_r8::name::QualifiedName;
use rtemis_r8::r8d;
use rtemis_r8::rules::{DocumentSet, NoLookup};
use rtemis_r8::validate::validate_with_cache;
use rtemis_r8::value::{Cell, Within};
use serde_json::json;

#[test]
fn no_value_is_a_file_or_a_directory() {
    let optional = |inner| json!({"kind": "option", "inner": inner});
    let doc = json!({
        "$ir": 1, "namespace": "ns",
        "types": [{"kind": "struct", "name": "T", "version": 1, "fields": [
            {"name": "f", "type": optional(json!({"kind": "file", "format": "bam"}))},
            {"name": "d", "type": optional(json!({"kind": "directory"}))}
        ]}]
    });
    let q = || QualifiedName::parse("ns::T").unwrap();
    let doc = IrDocument::from_json(&doc.to_string(), &NoLookup).unwrap();
    let docs = Snapshot::new(std::sync::Arc::new(DocumentSet::from(vec![doc])));
    let validate =
        |v: &serde_json::Value| validate_with_cache(v, &q(), &docs, &mut Default::default());
    let write = |v: &serde_json::Value| r8d::write(Vec::new(), Json::new(v), &q(), &docs);

    let absent = json!({"f": null, "d": null});
    assert_eq!(validate(&absent), []);
    assert!(Cell::of_named(Json::new(&absent), &q(), &Within::session(&docs)).is_ok());
    let bytes = write(&absent).unwrap();
    assert!(r8d::Reader::open(std::io::Cursor::new(bytes)).is_ok());

    for (v, path, what) in [
        (json!({"f": "s1.bam", "d": null}), "/f", "a file"),
        (json!({"f": null, "d": "runs"}), "/d", "a directory"),
    ] {
        let found = validate(&v);
        let found: Vec<_> = found.iter().map(|e| (e.code, e.path.as_str())).collect();
        assert_eq!(found, [("file_value_not_held", path)]);
        let Err(e) = Cell::of_named(Json::new(&v), &q(), &Within::session(&docs)) else {
            panic!("{what} is held");
        };
        let e = format!("{e:?}");
        assert!(e.contains(&format!("cannot hold {what}")), "{e}");
        assert_eq!(write(&v).unwrap_err().code(), "file_value_not_held");
    }
}

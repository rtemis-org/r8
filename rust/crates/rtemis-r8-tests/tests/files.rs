//! The values of a file and of a directory in each stored form: a JSON document and a
//! `.r8d` file, which hold the digests of the contents and open none of them.

use std::io::Cursor;
use std::path::Path;
use std::sync::Arc;

use rtemis_r8::access::Json;
use rtemis_r8::compiled::Snapshot;
use rtemis_r8::file_format::FileFormat;
use rtemis_r8::identity::Digest;
use rtemis_r8::ir::IrDocument;
use rtemis_r8::name::QualifiedName;
use rtemis_r8::r8d;
use rtemis_r8::rules::{DocumentSet, NoLookup};
use rtemis_r8::table::owned::OwnedView;
use rtemis_r8::validate::{Options, validate_with_cache};
use rtemis_r8::value::{
    Cell, DirectoryEntry, FileContents, JsonContent, OwnedDirectory, OwnedFile, OwnedList,
    OwnedValue, Within,
};
use serde_json::{Value, json};

fn name() -> QualifiedName {
    QualifiedName::parse("ns::T").unwrap()
}

fn docs() -> Snapshot {
    let optional = |inner| json!({"kind": "option", "inner": inner});
    let doc = json!({
        "$ir": 1, "namespace": "ns",
        "types": [{"kind": "struct", "name": "T", "version": 1, "fields": [
            {"name": "f", "type": optional(
                json!({"kind": "file", "format": "bam", "secondary_files": [".bai"]})
            )},
            {"name": "d", "type": optional(json!({"kind": "directory"}))},
            {"name": "fs", "type": optional(json!({"kind": "vec", "element": {"kind": "file"}}))}
        ]}]
    });
    let doc = IrDocument::from_json(&doc.to_string(), &NoLookup).unwrap();
    Snapshot::new(Arc::new(DocumentSet::from(vec![doc])))
}

fn contents(basename: &str, text: &str) -> FileContents {
    FileContents {
        basename: basename.into(),
        digest: Digest::of(text.as_bytes()),
        size: text.len() as u64,
    }
}

/// A value of `ns::T`: a BAM file with its index and a directory below `folder`, and a file
/// without a path.
fn value(folder: &str, docs: &Snapshot) -> OwnedValue {
    let beside = [".bai", ".csi"].map(|e| (e.into(), contents(&format!("s1.bam{e}"), "index")));
    let bam = OwnedFile::new(
        contents("s1.bam", "reads"),
        Some(format!("{folder}/raw/s1.bam").into()),
        Some(FileFormat::Bam),
        beside.to_vec(),
    );
    let of = contents("quant.sf", "q");
    let entries = vec![
        ("logs/caf\u{e9}".into(), file(&contents("", ""))),
        ("quant.sf".into(), file(&of)),
        ("logs".into(), DirectoryEntry::Directory),
    ];
    let run = OwnedDirectory::new("run".into(), Some(format!("{folder}/run").into()), entries);
    let note = OwnedFile::new(contents("n.txt", "note"), None, None, Vec::new());
    let notes = OwnedList::new(vec![Cell::File(Arc::new(note.unwrap()))]).unwrap();
    let cells = vec![
        Cell::File(Arc::new(bam.unwrap())),
        Cell::Directory(Arc::new(run.unwrap())),
        Cell::List(Arc::new(notes)),
    ];
    made(cells, docs)
}

fn made(cells: Vec<Cell>, docs: &Snapshot) -> OwnedValue {
    let ty = docs.value_type(&name()).unwrap();
    let made = OwnedValue::construct(&ty, 0, cells, docs, Options::default());
    made.unwrap().0
}

fn file(x: &FileContents) -> DirectoryEntry {
    DirectoryEntry::File {
        digest: x.digest,
        size: x.size,
    }
}

/// The paths of the BAM file and of the directory of a value of `ns::T`.
fn paths(x: &OwnedValue) -> [Option<String>; 2] {
    let (Cell::File(f), Cell::Directory(d)) = (&x.cells()[0], &x.cells()[1]) else {
        panic!("{x:?}");
    };
    [f.path().map(Into::into), d.path().map(Into::into)]
}

fn of_cell(x: Cell) -> OwnedValue {
    match x {
        Cell::Value(x) => x,
        x => panic!("{x:?}"),
    }
}

#[test]
fn a_document_holds_the_digests_and_a_path_on_request_alone() {
    let docs = docs();
    let x = value("/data", &docs);
    let write = |paths| {
        let holds = JsonContent {
            paths,
            ..JsonContent::default()
        };
        x.to_document(holds).unwrap()
    };
    let read = |text: &str| Cell::from_document(text, &name(), false, &Within::session(&docs));
    let text = write(false);
    let doc: Value = serde_json::from_str(&text).unwrap();
    let sha = |t: &str| Digest::of(t.as_bytes()).to_string();
    assert_eq!(
        doc["f"],
        json!({
            "basename": "s1.bam", "size": 5, "digest": sha("reads"), "format": "bam",
            "secondary_files": {
                ".bai": {"basename": "s1.bam.bai", "size": 5, "digest": sha("index")},
                ".csi": {"basename": "s1.bam.csi", "size": 5, "digest": sha("index")}
            }
        })
    );
    assert_eq!(
        doc["d"]["entries"],
        json!({
            "logs": {"kind": "directory"},
            "logs/caf\u{e9}": {"kind": "file", "size": 0, "digest": sha("")},
            "quant.sf": {"kind": "file", "size": 1, "digest": sha("q")}
        })
    );
    let back = of_cell(read(&text).unwrap());
    assert_eq!(back, x);
    assert_eq!(paths(&back), [None, None]);

    let with_paths = write(true);
    let back = of_cell(read(&with_paths).unwrap());
    assert_eq!((&back, paths(&back)), (&x, paths(&x)));
    // The reader of a document as JSON gives the value as the document writes it.
    for text in [text, with_paths] {
        let doc: Value = serde_json::from_str(&text).unwrap();
        let read = rtemis_r8::canonical::read_document(&text, &name(), &docs).unwrap();
        assert_eq!((&read["f"], &read["d"]), (&doc["f"], &doc["d"]));
    }
}

/// The digest of a directory follows from its entries, and a document that states another
/// one is refused, as is one whose entries are those of no directory.
#[test]
fn a_document_that_was_changed_is_refused() {
    let docs = docs();
    let text = value("/data", &docs).to_document(JsonContent::default());
    let doc: Value = serde_json::from_str(&text.unwrap()).unwrap();
    let mut plain = json!({"f": doc["f"], "d": doc["d"], "fs": doc["fs"]});
    let problems = |x: &Value| {
        let found = validate_with_cache(x, &name(), &docs, &mut Default::default());
        let found = found.into_iter().map(|e| (e.code, e.path));
        found.collect::<Vec<_>>()
    };
    assert_eq!(problems(&plain), []);
    let invalid = |at: &str| vec![("file_document_invalid", at.to_string())];
    let entry = plain["d"]["entries"]["quant.sf"].take();
    assert_eq!(problems(&plain), invalid("/d/entries/quant.sf/kind"));
    plain["d"]["entries"]["quant.sf"] = json!({"kind": "directory"});
    assert_eq!(problems(&plain), invalid("/d/digest"));
    plain["d"]["entries"]["other/quant.sf"] = entry;
    assert_eq!(problems(&plain), invalid("/d/entries"));
    plain["d"]["path"] = json!("run");
    plain["d"]["entries"] = json!({});
    assert_eq!(problems(&plain), invalid("/d/path"));
}

#[test]
fn a_file_of_r8_keeps_every_part() {
    let docs = docs();
    let x = value("/data", &docs);
    let view = OwnedView::of_value(&x);
    let bytes = r8d::write(Vec::new(), view, &name(), &docs).unwrap();
    let read = |bytes: &[u8], folder: Option<&str>| {
        let mut reader = r8d::Reader::open(Cursor::new(bytes.to_vec())).unwrap();
        if let Some(f) = folder {
            reader.set_folder(Path::new(f));
        }
        of_cell(Cell::from_file(&mut reader, &docs).unwrap().0)
    };
    let write = |x: &OwnedValue| r8d::write(Vec::new(), OwnedView::of_value(x), &name(), &docs);
    let back = read(&bytes, Some("/other"));
    assert_eq!((&back, paths(&back)), (&x, paths(&x)));
    assert_eq!(write(&back).unwrap(), bytes);
    let whole = JsonContent {
        paths: true,
        ..JsonContent::default()
    };
    assert_eq!(
        back.to_document(whole).unwrap(),
        x.to_document(whole).unwrap()
    );
    let absent = made(vec![Cell::Absent, Cell::Absent, Cell::Absent], &docs);
    assert_eq!(read(&write(&absent).unwrap(), None), absent);

    // A copy of the folder of the file finds the files beside it.
    let beside = |folder: &str| {
        r8d::write_beside(Vec::new(), view, &name(), &docs, Path::new(folder)).unwrap()
    };
    let relative = beside("/data");
    let text = String::from_utf8_lossy(&relative).into_owned();
    assert!(
        text.contains("raw/s1.bam") && !text.contains("/data"),
        "{text}"
    );
    let back = read(&relative, Some("/copy"));
    assert_eq!((&back, paths(&back)), (&x, paths(&value("/copy", &docs))));
    assert_eq!(paths(&read(&relative, None)), [None, None]);
    // A path outside the folder stays absolute.
    assert_eq!(beside("/dat"), bytes);
}

/// Each kind of damage of a node is refused by its own rule, and any other change of a byte
/// gives a refusal or a value. The checksum of the footer is made again after each change.
#[test]
fn a_damaged_node_is_refused() {
    let docs = docs();
    let x = value("/data", &docs);
    let view = OwnedView::of_value(&x);
    let bytes = r8d::write_beside(Vec::new(), view, &name(), &docs, Path::new("/data")).unwrap();
    let trailer = bytes.len() - 20;
    let length = u64::from_le_bytes(bytes[trailer..trailer + 8].try_into().unwrap()) as usize;
    let with = |at: usize, byte: u8| -> Result<Cell, String> {
        let mut bytes = bytes.clone();
        bytes[at] = byte;
        let crc = rtemis_r8::record::crc32c(&bytes[trailer - length..trailer]);
        bytes[trailer + 8..trailer + 12].copy_from_slice(&crc.to_le_bytes());
        let mut reader = r8d::Reader::open(Cursor::new(bytes)).map_err(|e| e.to_string())?;
        let read = Cell::from_file(&mut reader, &docs);
        read.map(|x| x.0).map_err(|e| format!("{e:?}"))
    };
    // The path of the BAM file, before which stand its kind and its length, and after which
    // stand the name, the size, the digest, and the format.
    let from = |at: usize, part: &[u8]| {
        let found = bytes[at..].windows(part.len()).position(|w| w == part);
        at + found.unwrap()
    };
    let path = from(0, b"raw/s1.bam");
    // The declarations before the description hold the endings too.
    let find = |part: &[u8]| from(path, part);
    for (at, byte, why) in [
        (path - 2, 3, "a path of an unknown kind"),
        (path - 2, 1, "a path that is not absolute"),
        (path, b'/', "leaves the folder"),
        (path + 11, b'/', "a name of a file that is no name"),
        (path + 50, 14, "a format that is unknown"),
        (
            find(b".bai"),
            b'x',
            "endings do not read or are out of order",
        ),
        (
            find(b".csi") + 1,
            b'a',
            "endings do not read or are out of order",
        ),
        (find(b"\x04logs\x01") + 5, 2, "an entry of an unknown kind"),
        (
            find(b"\x04logs\x01") + 1,
            b'z',
            "entries that are those of no directory",
        ),
        (
            find(b"\x08quant.sf") + 1,
            b'a',
            "entries out of their order",
        ),
        // The number of the entries, of more than the bytes that remain.
        (find(b"\x04logs\x01") - 1, 127, "does not decode"),
    ] {
        let e = with(at, byte).unwrap_err();
        assert!(e.contains(why), "{at}: {e}");
    }
    for (at, own) in bytes.iter().enumerate().take(trailer).skip(path - 2) {
        for byte in [0, 1, 2, b'/', 255, own ^ 1] {
            let _ = with(at, byte);
        }
    }
    assert!(with(path, b'r').is_ok());
}

/// A string is no file in a document, and the refusal is that of every other host.
#[test]
fn a_string_is_no_file() {
    let docs = docs();
    for (v, path, what) in [
        (json!({"f": "s1.bam", "d": null}), "/f", "a file"),
        (json!({"f": null, "d": "runs"}), "/d", "a directory"),
        (json!({"f": 1, "d": null}), "/f", "a file"),
    ] {
        let found = validate_with_cache(&v, &name(), &docs, &mut Default::default());
        let codes: Vec<_> = found.iter().map(|e| (e.code, e.path.as_str())).collect();
        assert_eq!(codes, [("type_mismatch", path)]);
        assert!(found[0].message.contains(what), "{}", found[0].message);
        let write = r8d::write(Vec::new(), Json::new(&v), &name(), &docs);
        assert_eq!(write.unwrap_err().code(), "type_mismatch");
    }
}

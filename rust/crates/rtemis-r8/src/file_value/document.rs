//! The JSON documents of a file and of a directory, and the JSON Schema of each. A document
//! holds the digests that the value holds, and its read opens no file.

use serde_json::{Value, json};

use super::directory::{DirectoryEntry, OwnedDirectory};
use super::{FileContents, OwnedFile, is_absolute, is_basename, not_a_file};
use crate::access::{Form, Node, Read};
use crate::emit::Sink;
use crate::file_format::{FileFormat, contents_admit};
use crate::identity::Digest;
use crate::ir::FieldType;
use crate::problem::{and_list, pointer_token};
use crate::rules::Shown;
use crate::tree::member_order;

/// The largest size that a number of JSON holds exactly, 2^53 - 1 bytes.
const SIZE_MAX: u64 = (1 << 53) - 1;

const DIGEST: &str = "`digest` must be the SHA-256 of the contents, written as `sha256:` and 64 digits of `0-9` and `a-f`";

/// `file_document_invalid`: the member at `at` below the document is `why`.
fn invalid(at: String, why: impl Into<String>) -> Form {
    Form::new("file_document_invalid", why).at(at)
}

/// The members of the object `x`, each of them one of `known`.
fn members<'a, N: Node<'a>>(x: N, known: &[&str], at: &str) -> Read<()> {
    let Some(members) = x.entries() else {
        return Err(invalid(at.to_string(), "this must be a JSON object"));
    };
    let Some((k, _)) = members.iter().find(|(k, _)| !known.contains(k)) else {
        return Ok(());
    };
    let known: Vec<String> = known.iter().map(|k| format!("`{k}`")).collect();
    let why = format!("`{k}` is not one of {}", and_list(&known));
    Err(invalid(format!("{at}/{}", pointer_token(k)), why))
}

/// The string of the member `key` of `x`, where `is_valid` admits it.
fn string<'a, N: Node<'a>, T>(
    x: N,
    key: &str,
    at: &str,
    why: &str,
    read: impl Fn(&'a str) -> Option<T>,
) -> Read<T> {
    let found = x.get(key).and_then(Node::as_str).and_then(read);
    found.ok_or_else(|| invalid(format!("{at}/{key}"), why))
}

fn basename<'a, N: Node<'a>>(x: N, at: &str) -> Read<Box<str>> {
    let why = "`basename` must be a name without a folder, such as `s1.bam`";
    string(x, "basename", at, why, |t| is_basename(t).then(|| t.into()))
}

fn digest<'a, N: Node<'a>>(x: N, at: &str) -> Read<Digest> {
    string(x, "digest", at, DIGEST, Digest::parse)
}

fn size<'a, N: Node<'a>>(x: N, at: &str) -> Read<u64> {
    let found = x.get("size").and_then(Node::as_u64);
    found.filter(|n| *n <= SIZE_MAX).ok_or_else(|| {
        let why = "`size` must be the size of the contents in bytes, a whole number from 0";
        invalid(format!("{at}/size"), why)
    })
}

/// The member `key` of `x` that a document can leave out, or state as `null`.
fn optional<'a, N: Node<'a>>(x: N, key: &str) -> Option<N> {
    x.get(key).filter(|x| !x.is_null())
}

fn path<'a, N: Node<'a>>(x: N) -> Read<Option<Box<str>>> {
    let why = "`path` must be an absolute path";
    let read = |t: &'a str| is_absolute(t).then(|| t.into());
    match optional(x, "path") {
        Some(_) => string(x, "path", "", why, read).map(Some),
        None => Ok(None),
    }
}

fn contents<'a, N: Node<'a>>(x: N, at: &str) -> Read<FileContents> {
    Ok(FileContents {
        basename: basename(x, at)?,
        digest: digest(x, at)?,
        size: size(x, at)?,
    })
}

/// The object `x`, or `type_mismatch` for a document of another value or of none.
fn object<'a, N: Node<'a>>(x: Option<N>, ty: &FieldType) -> Read<N> {
    x.filter(|x| x.object_len().is_some()).ok_or_else(|| {
        let text = x.and_then(Node::as_str);
        let kind = || Shown::Kind(x.map_or("null", Node::kind).to_string());
        not_a_file(ty, text, text.map_or_else(kind, Shown::string))
    })
}

/// `(document, type) -> file`: the file that the document `x` holds. A document without the
/// digest of a file is refused.
pub(crate) fn read_file<'a, N: Node<'a>>(x: Option<N>, ty: &FieldType) -> Read<OwnedFile> {
    let x = object(x, ty)?;
    const FILE: [&str; 3] = ["basename", "digest", "size"];
    let known = [&FILE[..], &["format", "path", "secondary_files"]].concat();
    members(x, &known, "")?;
    let own = contents(x, "")?;
    let format = match optional(x, "format") {
        Some(_) => {
            let why = "`format` must be null or a format that the contents of a file state, such as `bam`";
            Some(string(x, "format", "", why, FileFormat::of_name)?)
        }
        None => None,
    };
    let mut beside = Vec::new();
    if let Some(of) = optional(x, "secondary_files") {
        let at = "/secondary_files";
        let Some(of) = of.entries() else {
            return Err(invalid(at.into(), "this must be a JSON object"));
        };
        for (ending, x) in of {
            let at = format!("{at}/{}", pointer_token(ending));
            members(x, &FILE, &at)?;
            beside.push((ending.into(), contents(x, &at)?));
        }
    }
    OwnedFile::new(own, path(x)?, format, beside).map_err(|_| {
        let why = "each name in `secondary_files` must be an ending of a file name, such as `.bai`, and appear once";
        invalid("/secondary_files".into(), why)
    })
}

/// `(document, type) -> directory`: the directory that the document `x` holds. Its digest
/// is computed again from its entries, and another one stated is refused.
pub(crate) fn read_directory<'a, N: Node<'a>>(
    x: Option<N>,
    ty: &FieldType,
) -> Read<OwnedDirectory> {
    let x = object(x, ty)?;
    members(x, &["basename", "digest", "entries", "path"], "")?;
    let stated = digest(x, "")?;
    let Some(of) = x.get("entries").and_then(Node::entries) else {
        let why = "`entries` must be a JSON object with a member for each file and directory";
        return Err(invalid("/entries".into(), why));
    };
    let mut entries = Vec::with_capacity(of.len());
    for (name, x) in of {
        let at = format!("/entries/{}", pointer_token(name));
        let entry = match x.get("kind").and_then(Node::as_str) {
            Some("file") => {
                members(x, &["digest", "kind", "size"], &at)?;
                DirectoryEntry::File {
                    digest: digest(x, &at)?,
                    size: size(x, &at)?,
                }
            }
            Some("directory") => {
                members(x, &["kind"], &at)?;
                DirectoryEntry::Directory
            }
            _ => {
                let why = "`kind` must be \"file\" or \"directory\"";
                return Err(invalid(format!("{at}/kind"), why));
            }
        };
        entries.push((name.into(), entry));
    }
    let made = OwnedDirectory::new(basename(x, "")?, path(x)?, entries).map_err(|_| {
        let why = "each name in `entries` must be a path inside the directory, such as `logs/run.txt`, and appear once; the directory of such a path, here `logs`, must have an entry too";
        invalid("/entries".into(), why)
    })?;
    match made.digest() == stated {
        true => Ok(made),
        false => Err(invalid(
            "/digest".into(),
            "`digest` is not the digest of the entries, so the document was changed after r8 wrote it",
        )),
    }
}

/// The members `items` in the order of `w`.
fn ordered<'x, T, S: Sink>(w: &S, items: &'x [(Box<str>, T)]) -> Vec<&'x (Box<str>, T)> {
    let mut out: Vec<_> = items.iter().collect();
    if w.writes_sorted_members() {
        out.sort_by(|a, b| member_order(&a.0, &b.0));
    }
    out
}

fn text<S: Sink>(w: &mut S, key: &str, x: &str) {
    w.key(key);
    w.string(x);
}

/// The size as the number of a JSON document, which is exact below 2^53.
fn write_size<S: Sink>(w: &mut S, size: u64) {
    w.key("size");
    w.number(size as f64);
}

impl crate::record::FileValue {
    /// The document of the value, with its path.
    pub fn document(&self) -> Value {
        let mut w = crate::emit::Writer::new(String::new(), false);
        match self {
            Self::File(x) => write_file(&mut w, x, true),
            Self::Directory(x) => write_directory(&mut w, x, true),
        }
        serde_json::from_str(&w.out).expect("the writer writes JSON")
    }
}

/// Writes the document of a file, its members in the order of their names, with its path
/// where `paths` allows it, since a path can hold the name of a user.
pub(crate) fn write_file<S: Sink>(w: &mut S, x: &OwnedFile, paths: bool) {
    let own = x.contents();
    w.begin_object();
    text(w, "basename", &own.basename);
    text(w, "digest", &own.digest.to_string());
    w.key("format");
    match x.format() {
        Some(f) => w.string(f.name()),
        None => w.null(),
    }
    if let Some(path) = x.path().filter(|_| paths) {
        text(w, "path", path);
    }
    w.key("secondary_files");
    w.begin_object();
    for (ending, x) in ordered(w, x.secondary_files()) {
        w.key(ending);
        w.begin_object();
        text(w, "basename", &x.basename);
        text(w, "digest", &x.digest.to_string());
        write_size(w, x.size);
        w.end_object();
    }
    w.end_object();
    write_size(w, own.size);
    w.end_object();
}

/// Writes the document of a directory, as [`write_file()`] writes that of a file.
pub(crate) fn write_directory<S: Sink>(w: &mut S, x: &OwnedDirectory, paths: bool) {
    w.begin_object();
    text(w, "basename", x.basename());
    text(w, "digest", &x.digest().to_string());
    w.key("entries");
    w.begin_object();
    for (path, entry) in ordered(w, x.entries()) {
        w.key(path);
        w.begin_object();
        match entry {
            DirectoryEntry::File { digest, size } => {
                text(w, "digest", &digest.to_string());
                text(w, "kind", "file");
                write_size(w, *size);
            }
            DirectoryEntry::Directory => text(w, "kind", "directory"),
        }
        w.end_object();
    }
    w.end_object();
    if let Some(path) = x.path().filter(|_| paths) {
        text(w, "path", path);
    }
    w.end_object();
}

/// The JSON Schema of the documents of the values of `ty`, a type of a file or of a
/// directory. A format that the name of the file states is left to R8's validation.
pub(crate) fn schema(ty: &FieldType) -> Value {
    let name = json!({"type": "string", "minLength": 1, "pattern": "^[^/]+$"});
    let digest = json!({"type": "string", "pattern": "^sha256:[0-9a-f]{64}$"});
    let size = json!({"type": "integer", "minimum": 0, "maximum": SIZE_MAX});
    let path = json!({"type": ["string", "null"]});
    let object = |properties: Value, required: Value| {
        json!({
            "type": "object",
            "properties": properties,
            "required": required,
            "additionalProperties": false
        })
    };
    match ty {
        FieldType::File {
            format,
            secondary_files,
        } => {
            let beside = object(
                json!({"basename": name, "size": size, "digest": digest}),
                json!(["basename", "size", "digest"]),
            );
            let admits = |f| format.as_deref().is_none_or(|w| contents_admit(f, w));
            let formats = FileFormat::ALL.into_iter().filter(|f| admits(Some(*f)));
            let mut formats: Vec<Value> = formats.map(|f| json!(f.name())).collect();
            let mut required = vec!["basename", "size", "digest"];
            if admits(None) {
                formats.push(Value::Null);
            } else {
                required.push("format");
            }
            if !secondary_files.is_empty() {
                required.push("secondary_files");
            }
            let mut endings = json!({
                "type": "object",
                "propertyNames": {"pattern": "^\\^*(\\.[^./\\\\^*]+)+$"},
                "additionalProperties": beside,
                "required": secondary_files
            });
            if secondary_files.is_empty() {
                endings["type"] = json!(["object", "null"]);
            }
            let properties = json!({
                "basename": name, "size": size, "digest": digest, "format": {"enum": formats},
                "path": path, "secondary_files": endings
            });
            object(properties, json!(required))
        }
        _ => {
            let must_contain = match ty {
                FieldType::Directory { must_contain } => &must_contain[..],
                _ => &[],
            };
            // An entry can hold another normalization form of a path that is not ASCII.
            let required: Vec<&str> = (must_contain.iter())
                .map(|p| &**p)
                .filter(|p| p.is_ascii())
                .collect();
            let file = object(
                json!({"kind": {"const": "file"}, "size": size, "digest": digest}),
                json!(["kind", "size", "digest"]),
            );
            let directory = object(json!({"kind": {"const": "directory"}}), json!(["kind"]));
            let entries = json!({
                "type": "object",
                "additionalProperties": {"anyOf": [file, directory]},
                "required": required
            });
            let properties =
                json!({"basename": name, "digest": digest, "entries": entries, "path": path});
            object(properties, json!(["basename", "digest", "entries"]))
        }
    }
}

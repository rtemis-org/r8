//! The imports of the module `table`: outside `src/table/`, the crate names
//! `table::keys` and `table::sets` alone, so that every other module of
//! `table` imports the rest of the crate and the rest of the crate imports
//! none of them. The names that the crate's root exports are no import.
//!
//! The module `value` lies above the crate beside `table`: the rule keeps the
//! operations on tables apart, and a struct that holds a table needs the
//! table's storage, not its operations. So `src/value/` imports
//! `table::owned`, and the greatest number of rows, `table::join::MAX_ROWS`.
//! `value` is imported by `table::owned`, whose view reads both, and below them
//! by the files of [`READ_VALUE`] alone.

use std::path::{Path, PathBuf};

use regex::Regex;

/// The modules of `table` that the rest of the crate imports.
const LEAVES: [&str; 2] = ["keys", "sets"];

/// The files below `table` and `value` that import `value`: a snapshot keeps the
/// type that the values of each struct hold, a host's handle gives the cell of
/// the core that it names, and R8's own types take the declarations of the record of a
/// workflow run from the structs that hold its values.
const READ_VALUE: [&str; 3] = ["compiled.rs", "access.rs", "registry/base/types.rs"];

/// The text of `src` with each comment and each literal of a string or a
/// character replaced by a space, so that a path in a comment or a string is
/// no import.
fn code(src: &str) -> String {
    let b = src.as_bytes();
    let ident = |i: usize| b[i].is_ascii_alphanumeric() || b[i] == b'_';
    let mut out = String::with_capacity(src.len());
    let mut i = 0;
    while i < b.len() {
        if b[i..].starts_with(b"//") {
            while i < b.len() && b[i] != b'\n' {
                i += 1;
            }
        } else if b[i..].starts_with(b"/*") {
            let mut depth = 0;
            while i < b.len() {
                if b[i..].starts_with(b"/*") {
                    depth += 1;
                    i += 2;
                } else if b[i..].starts_with(b"*/") {
                    depth -= 1;
                    i += 2;
                    if depth == 0 {
                        break;
                    }
                } else {
                    i += 1;
                }
            }
            out.push(' ');
        } else if b[i] == b'r'
            && (i == 0 || !ident(i - 1) || (b[i - 1] == b'b' && (i < 2 || !ident(i - 2))))
            && {
                let h = b[i + 1..].iter().take_while(|&&c| c == b'#').count();
                b.get(i + 1 + h) == Some(&b'"')
            }
        {
            // A raw string: `r"..."`, `r#"..."#`, and so on.
            let h = b[i + 1..].iter().take_while(|&&c| c == b'#').count();
            let close: Vec<u8> = std::iter::once(b'"')
                .chain(std::iter::repeat_n(b'#', h))
                .collect();
            i += h + 2;
            while i < b.len() && !b[i..].starts_with(&close) {
                i += 1;
            }
            i += close.len();
            out.push(' ');
        } else if b[i] == b'"' {
            i += 1;
            while i < b.len() && b[i] != b'"' {
                i += if b[i] == b'\\' { 2 } else { 1 };
            }
            i += 1;
            out.push(' ');
        } else if b[i] == b'\'' && b.get(i + 1) == Some(&b'\\') {
            // A character by an escape: `'\''`, `'\n'`, `'\u{e9}'`.
            i += 2;
            while i < b.len() && b[i] != b'\'' {
                i += 1;
            }
            i += 1;
            out.push(' ');
        } else if b[i] == b'\'' && b.get(i + 2) == Some(&b'\'') {
            i += 3;
            out.push(' ');
        } else {
            let c = src[i..].chars().next().expect("a character");
            out.push(c);
            i += c.len_utf8();
        }
    }
    out
}

/// The Rust files under `dir`, `src/table/` excepted.
fn files(dir: &Path, table: &Path, out: &mut Vec<PathBuf>) {
    for entry in std::fs::read_dir(dir).expect("a directory") {
        let path = entry.expect("an entry").path();
        if path.is_dir() {
            if path != table {
                files(&path, table, out);
            }
        } else if path.extension().is_some_and(|e| e == "rs") {
            out.push(path);
        }
    }
}

/// The names that `text` imports from `table`, other than [`LEAVES`]: each
/// path `table::name` and each name of a group `table::{...}`, and `table`
/// itself where a `use` names the module.
fn imports(text: &str) -> Vec<String> {
    let path = Regex::new(r"(?:^|[^\w.])table\s*::\s*(\w+|\{)").unwrap();
    let module = Regex::new(r"(?:::|\{|,)\s*table\s*(?:;|,|\}|\bas\b)").unwrap();
    let uses = Regex::new(r"\buse\s[^;]*;").unwrap();
    let mut found = Vec::new();
    for m in path.captures_iter(text) {
        let at = m.get(1).unwrap();
        let names: Vec<&str> = if at.as_str() == "{" {
            // The first segment of each item of the group.
            let mut depth = 0;
            let mut end = at.end();
            for (k, c) in text[at.end()..].char_indices() {
                match c {
                    '{' => depth += 1,
                    '}' if depth == 0 => {
                        end = at.end() + k;
                        break;
                    }
                    '}' => depth -= 1,
                    _ => {}
                }
            }
            let group = &text[at.end()..end];
            let mut items = Vec::new();
            let (mut depth, mut from) = (0, 0);
            for (k, c) in group.char_indices() {
                match c {
                    '{' => depth += 1,
                    '}' => depth -= 1,
                    ',' if depth == 0 => {
                        items.push(&group[from..k]);
                        from = k + 1;
                    }
                    _ => {}
                }
            }
            items.push(&group[from..]);
            items
                .into_iter()
                .filter_map(|s| s.split("::").next().map(str::trim))
                .filter(|s| !s.is_empty())
                .collect()
        } else {
            vec![at.as_str()]
        };
        found.extend(
            names
                .into_iter()
                .filter(|n| !LEAVES.contains(n))
                .map(str::to_string),
        );
    }
    for u in uses.find_iter(text) {
        if module.is_match(u.as_str()) {
            found.push("table".to_string());
        }
    }
    found
}

#[test]
fn the_crate_imports_the_leaves_of_table_alone() {
    let src = Path::new(env!("CARGO_MANIFEST_DIR")).join("../rtemis-r8/src");
    let mut paths = Vec::new();
    files(&src, &src.join("table"), &mut paths);
    assert!(paths.len() > 30, "the files of src/: {}", paths.len());
    let exports = Regex::new(r"\bpub use\s[^;]*;").unwrap();
    let mut refused = Vec::new();
    let value = Regex::new(r"\bcrate\s*::\s*value\b").unwrap();
    for p in &paths {
        let text = std::fs::read_to_string(p).expect("a file");
        let text = code(&text);
        let text = match p.ends_with("src/lib.rs") {
            true => exports.replace_all(&text, "").into_owned(),
            false => text,
        };
        let within = p.strip_prefix(&src).expect("a file of src/");
        let is_value = within.starts_with("value");
        let text = match is_value {
            true => text.replace("table::join::MAX_ROWS", ""),
            false => text,
        };
        if value.is_match(&text) && !is_value && !READ_VALUE.iter().any(|f| within == Path::new(f))
        {
            refused.push(format!("{}: value", p.display()));
        }
        for name in imports(&text) {
            if is_value && name == "owned" {
                continue;
            }
            refused.push(format!("{}: table::{name}", p.display()));
        }
    }
    assert!(
        refused.is_empty(),
        "outside src/table/, the crate imports `table::keys` and `table::sets` alone, \
         and `value` in {READ_VALUE:?} alone:\n{}",
        refused.join("\n")
    );
    let mut operations = Vec::new();
    files(
        &src.join("table"),
        &src.join("table/owned"),
        &mut operations,
    );
    for p in &operations {
        let text = code(&std::fs::read_to_string(p).expect("a file"));
        assert!(!value.is_match(&text), "{}: value", p.display());
    }
}

#[test]
fn the_check_finds_each_form_of_an_import() {
    let found = |s: &str| imports(&code(s));
    assert!(found("use crate::table::keys::double_key;").is_empty());
    assert!(found("use crate::table::{keys, sets::distinct_doubles};").is_empty());
    assert!(found("let t = table.table::<ColumnDef>(&[], true)?;").is_empty());
    assert!(found("// data.table::setkey()\n").is_empty());
    assert!(found("let s = \"table::join\";").is_empty());
    assert!(found("let s = r#\"table::join\"#;").is_empty());
    assert_eq!(found("use crate::table::join::pairs;"), ["join"]);
    assert_eq!(found("use crate::table::{keys, sort::order};"), ["sort"]);
    assert_eq!(
        found("use crate::{access::Access, table::{reshape, sets}};"),
        ["reshape"]
    );
    assert_eq!(found("crate::table::index::positions(x)"), ["index"]);
    assert_eq!(found("use crate::table;"), ["table"]);
    assert_eq!(found("use crate::{table, rules};"), ["table"]);
    assert_eq!(found("let c = '\"'; crate::table::join::f();"), ["join"]);
}

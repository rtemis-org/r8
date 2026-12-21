//! The frozen baseline of the derive's values, documents, and errors: each
//! case's outcome written as text and compared with `tests/baseline/<file>.expected`.
//! The candidate paths of the typed `Encode` (`write_literal`, `read_literal`,
//! their `_in` forms, and those of `Checked`) are compared with these
//! outcomes: each outcome of a candidate path that differs from the frozen
//! one is written, with its case and its path, to
//! `tests/baseline/<file>.differences`, the list of changes of result. After
//! the switch the texts are the tests. `R8_UPDATE_BASELINE=1` writes the
//! files from the current code.
//! spec: R8/cleanup/log/design-2026-12-20-encode.md, "The module's order", part 0

// Each test file uses the methods its cases need.
#![allow(dead_code)]

use std::fmt::{Debug, Write as _};
use std::sync::Arc;

use rtemis_r8::compiled::Snapshot;
use rtemis_r8::derive::{Encode, R8};
use rtemis_r8::rules::{DocumentSet, TypeLookup};
use rtemis_r8::validate::ValueError;

/// The outcomes of one test file's cases, in order, and the outcomes of the
/// candidate paths that differ from them.
pub struct Baseline {
    file: &'static str,
    out: String,
    differences: String,
}

/// The candidate paths, by the name that a difference records.
const PATHS: [&str; 2] = ["typed", "typed checked"];

/// The outcome of a write: the document, or the errors.
fn written(w: Result<String, Vec<ValueError>>) -> String {
    match w {
        Ok(text) => format!("  document {text}"),
        Err(e) => errors(&e),
    }
}

/// Whether `T` reaches a holder: its declarations hold a field of
/// `type_subtype()` or `dyn()`, which the derive gives a [`SubtypeOf`] or an
/// [`ImplementorOf`]. The candidate paths of such a type are compared in part
/// 3b, with the typed holders.
///
/// [`SubtypeOf`]: rtemis_r8::derive::SubtypeOf
/// [`ImplementorOf`]: rtemis_r8::derive::ImplementorOf
fn holds_holder<T: R8>() -> bool {
    let d = format!("{:?}", T::declarations());
    d.contains("Subtype {") || d.contains("Dyn {")
}

/// Each error whole: its code, path, rule, and rule index, its message, and
/// its sentence and suggestion in the neutral syntax.
pub fn errors(e: &[ValueError]) -> String {
    let neutral = rtemis_r8::problem::Neutral;
    let mut s = String::new();
    for e in e {
        let rule = e.rule.as_ref().map(|r| r.to_string());
        // A message is written after a space, so that an empty one ends the
        // line with no trailing space.
        let message = if e.message.is_empty() {
            String::new()
        } else {
            format!(" {}", e.message)
        };
        writeln!(
            s,
            "  error {} at {:?} rule {:?} index {:?}:{}\n    sentence {:?}\n    fix {:?}",
            e.code,
            e.path,
            rule,
            e.rule_index,
            message,
            e.sentence(&neutral),
            e.fix(&neutral)
        )
        .unwrap();
        if let Some(d) = &e.diagnosis {
            writeln!(s, "    diagnosis {d:?}").unwrap();
        }
    }
    s
}

impl Baseline {
    pub fn new(file: &'static str) -> Baseline {
        Baseline {
            file,
            out: String::new(),
            differences: String::new(),
        }
    }

    /// Records a case by its name and its outcome.
    pub fn case(&mut self, name: &str, outcome: impl AsRef<str>) {
        let outcome = outcome.as_ref().trim_end();
        writeln!(self.out, "== {name}\n{outcome}").unwrap();
    }

    /// Records the document that `value` writes, or its errors; the
    /// declarations are `types`, or the type's own. Each candidate path
    /// writes the value as well.
    pub fn write<T: R8>(
        &mut self,
        name: &str,
        value: &T,
        types: Option<&DocumentSet>,
    ) -> Option<String> {
        let written_json = match types {
            Some(t) => value.to_document_in(t),
            None => value.to_document(),
        };
        match types {
            Some(t) => typed(name, value, t),
            None => typed(name, value, &T::declarations()),
        }
        let text = written_json.as_ref().ok().cloned();
        let frozen = written(written_json);
        if holds_holder::<T>() {
            self.case(name, frozen);
            return text;
        }
        let snapshot = snapshot::<T>(types);
        let candidates = [
            match types {
                Some(t) => rtemis_r8::derive::write_literal_in(value, t),
                None => rtemis_r8::derive::write_literal(value),
            },
            T::check_in(&snapshot).and_then(|c| c.write_literal(value)),
        ];
        for (path, c) in PATHS.iter().zip(candidates) {
            self.compare(name, path, &frozen, written(c));
        }
        self.case(name, frozen);
        text
    }

    /// Records the value that `text` reads, by `Debug`, and the document it
    /// writes back, or the errors of the read. Each candidate path reads the
    /// text and writes its value back as well.
    pub fn read<T: R8 + Debug>(&mut self, name: &str, text: &str, types: Option<&DocumentSet>) {
        let read = match types {
            Some(t) => T::from_document_in(text, t),
            None => T::from_document(text),
        };
        let outcome = match read {
            Ok(v) => {
                match types {
                    Some(t) => typed(name, &v, t),
                    None => typed(name, &v, &T::declarations()),
                }
                let back = match types {
                    Some(t) => v.to_document_in(t),
                    None => v.to_document(),
                };
                format!("  value {v:?}\n{}", written(back))
            }
            Err(e) => errors(&e),
        };
        if holds_holder::<T>() {
            self.case(name, outcome);
            return;
        }
        let snapshot = snapshot::<T>(types);
        let candidate =
            |read: Result<T, Vec<ValueError>>,
             back: &dyn Fn(&T) -> Result<String, Vec<ValueError>>| {
                match read {
                    Ok(v) => format!("  value {v:?}\n{}", written(back(&v))),
                    Err(e) => errors(&e),
                }
            };
        let candidates = [
            match types {
                Some(t) => candidate(rtemis_r8::derive::read_literal_in(text, t), &|v: &T| {
                    rtemis_r8::derive::write_literal_in(v, t)
                }),
                None => candidate(rtemis_r8::derive::read_literal(text), &|v: &T| {
                    rtemis_r8::derive::write_literal(v)
                }),
            },
            match T::check_in(&snapshot) {
                Ok(c) => candidate(c.read_literal(text), &|v: &T| c.write_literal(v)),
                Err(e) => errors(&e),
            },
        ];
        for (path, c) in PATHS.iter().zip(candidates) {
            self.compare(name, path, &outcome, c);
        }
        self.case(name, outcome);
    }

    /// Records the outcome of the candidate path `path` where it differs
    /// from the frozen outcome.
    fn compare(&mut self, name: &str, path: &str, frozen: &str, candidate: String) {
        if candidate != frozen {
            writeln!(
                self.differences,
                "== {name} ({path})\nfrozen:\n{}\ncandidate:\n{}",
                frozen.trim_end(),
                candidate.trim_end()
            )
            .unwrap();
        }
    }

    /// Records the JSON form that `value` encodes to, its refusal, or its
    /// panic: `i64::MIN`'s `abs()` overflows in a test build.
    pub fn encode<T: Encode + Debug>(&mut self, value: T) {
        let encoded = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| value.encode()));
        let outcome = match encoded {
            Ok(Ok(v)) => format!("  encode {v}"),
            Ok(Err(e)) => format!("  refused {e}"),
            Err(_) => "  panicked".to_string(),
        };
        self.case(
            &format!("{} {value:?}", std::any::type_name::<T>()),
            outcome,
        );
    }

    /// Records the value that the JSON text `json` decodes to, or its refusal.
    pub fn decode<T: Encode + Debug>(&mut self, json: &str) {
        let v: serde_json::Value = serde_json::from_str(json).unwrap();
        let outcome = match T::decode(&v) {
            Ok(x) => format!("  decode {x:?}"),
            Err(e) => format!("  refused {e}"),
        };
        self.case(
            &format!("{} from {json}", std::any::type_name::<T>()),
            outcome,
        );
    }

    /// Compares the outcomes with the file, or writes the file under
    /// `R8_UPDATE_BASELINE=1`.
    pub fn check(self) {
        let path = format!(
            "{}/tests/baseline/{}.expected",
            env!("CARGO_MANIFEST_DIR"),
            self.file
        );
        let differences = format!(
            "{}/tests/baseline/{}.differences",
            env!("CARGO_MANIFEST_DIR"),
            self.file
        );
        if std::env::var_os("R8_UPDATE_BASELINE").is_some() {
            std::fs::write(&path, &self.out).unwrap();
            if self.differences.is_empty() {
                let _ = std::fs::remove_file(&differences);
            } else {
                std::fs::write(&differences, &self.differences).unwrap();
            }
            return;
        }
        let frozen = std::fs::read_to_string(&path).unwrap_or_default();
        if frozen != self.out {
            let line = frozen
                .lines()
                .zip(self.out.lines())
                .position(|(a, b)| a != b)
                .unwrap_or(frozen.lines().count().min(self.out.lines().count()));
            panic!(
                "{path} differs from the outcomes at line {}:\nfrozen: {:?}\nnow:    {:?}",
                line + 1,
                frozen.lines().nth(line),
                self.out.lines().nth(line)
            );
        }
        let listed = std::fs::read_to_string(&differences).unwrap_or_default();
        assert!(
            listed == self.differences,
            "{differences} differs from the candidate paths' differences:\n{}",
            self.differences
        );
    }
}

/// The declarations `types`, or the type's own, as a snapshot for
/// [`R8::check_in`].
fn snapshot<T: R8>(types: Option<&DocumentSet>) -> Snapshot {
    Snapshot::new(Arc::new(types.cloned().unwrap_or_else(T::declarations)))
}

/// Checks the typed form of `value` against its JSON form under `types`:
/// where the JSON form writes, the typed form is the literal of the JSON
/// form, reads back to itself, and validates with the same errors, by code
/// and path. A type without a typed form, such as a holder, is skipped.
fn typed<T: R8>(name: &str, value: &T, types: &dyn TypeLookup) {
    use rtemis_r8::access::Json;
    use rtemis_r8::ir::{Literal, LiteralRef};
    use rtemis_r8::validate::{RuleCache, validate_field_access};
    let Ok(json) = value.encode() else { return };
    let l = match value.to_literal() {
        Ok(l) => l,
        Err(e) if e.contains("implements no typed form") => return,
        Err(e) => panic!("{name}: the JSON form writes, and the typed form refuses: {e}"),
    };
    let ty = T::field_type();
    // A JSON form that has no literal, such as one too deep, is one that
    // validation refuses; the typed form's validation refuses it as well.
    if let Ok(of) = Literal::of(Json::new(&json), &ty, types) {
        assert_eq!(
            l, of,
            "{name}: the typed form differs from the JSON form's literal"
        );
        let back = T::from_literal(&l).unwrap_or_else(|e| panic!("{name}: {e}"));
        assert_eq!(
            back.to_literal().as_ref(),
            Ok(&l),
            "{name}: the literal reads back"
        );
    }
    let places = |e: Vec<ValueError>| -> Vec<(&'static str, String)> {
        e.into_iter().map(|e| (e.code, e.path)).collect()
    };
    assert_eq!(
        places(validate_field_access(
            LiteralRef::new(&l),
            &ty,
            types,
            &mut RuleCache::new()
        )),
        places(validate_field_access(
            Json::new(&json),
            &ty,
            types,
            &mut RuleCache::new()
        )),
        "{name}: the typed form validates as the JSON form"
    );
}

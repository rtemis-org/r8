//! The baseline of the derive's values, documents, and errors: each case's
//! outcome written as text and compared with `tests/baseline/<file>.expected`.
//! Each write and read runs through the type's own declarations or those
//! given (`to_document()`, `to_document_in()`) and through [`R8::check_in`],
//! whose outcome is the same. `R8_UPDATE_BASELINE=1` writes the files from
//! the current code.
//! spec: R8/class-system#types-declared-in-rust

// Each test file uses the methods its cases need.
#![allow(dead_code)]

use std::fmt::{Debug, Write as _};
use std::sync::Arc;

use rtemis_r8::compiled::Snapshot;
use rtemis_r8::derive::{FieldValue, R8};
use rtemis_r8::rules::DocumentSet;
use rtemis_r8::validate::ValueError;

/// The outcomes of one test file's cases, in order.
pub struct Baseline {
    file: &'static str,
    out: String,
}

/// The outcome of a write: the document, or the errors.
fn written(w: Result<String, Vec<ValueError>>) -> String {
    match w {
        Ok(text) => format!("  document {text}"),
        Err(e) => errors(&e),
    }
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

/// The declarations `types`, or the type's own, as a snapshot for
/// [`R8::check_in`].
fn snapshot<T: R8>(types: Option<&DocumentSet>) -> Snapshot {
    Snapshot::new(Arc::new(types.cloned().unwrap_or_else(T::declarations)))
}

impl Baseline {
    pub fn new(file: &'static str) -> Baseline {
        Baseline {
            file,
            out: String::new(),
        }
    }

    /// Records a case by its name and its outcome.
    pub fn case(&mut self, name: &str, outcome: impl AsRef<str>) {
        let outcome = outcome.as_ref().trim_end();
        writeln!(self.out, "== {name}\n{outcome}").unwrap();
    }

    /// Records the document that `value` writes, or its errors; the
    /// declarations are `types`, or the type's own. The write through
    /// [`R8::check_in`] gives the same outcome.
    pub fn write<T: R8>(
        &mut self,
        name: &str,
        value: &T,
        types: Option<&DocumentSet>,
    ) -> Option<String> {
        let w = match types {
            Some(t) => value.to_document_in(t),
            None => value.to_document(),
        };
        let text = w.as_ref().ok().cloned();
        let outcome = written(w);
        let snapshot = snapshot::<T>(types);
        let checked = written(T::check_in(&snapshot).and_then(|c| c.to_document(value)));
        assert_eq!(checked, outcome, "{name}: the write through `check_in()`");
        self.case(name, outcome);
        text
    }

    /// Records the value that `text` reads, by `Debug`, and the document it
    /// writes back, or the errors of the read. The read through
    /// [`R8::check_in`] gives the same outcome.
    pub fn read<T: R8 + Debug>(&mut self, name: &str, text: &str, types: Option<&DocumentSet>) {
        let read = match types {
            Some(t) => T::from_document_in(text, t),
            None => T::from_document(text),
        };
        let outcome = match read {
            Ok(v) => {
                let back = match types {
                    Some(t) => v.to_document_in(t),
                    None => v.to_document(),
                };
                format!("  value {v:?}\n{}", written(back))
            }
            Err(e) => errors(&e),
        };
        let snapshot = snapshot::<T>(types);
        let checked = match T::check_in(&snapshot) {
            Ok(c) => match c.from_document(text) {
                Ok(v) => format!("  value {v:?}\n{}", written(c.to_document(&v))),
                Err(e) => errors(&e),
            },
            Err(e) => errors(&e),
        };
        assert_eq!(checked, outcome, "{name}: the read through `check_in()`");
        self.case(name, outcome);
    }

    /// Records the literal of `value`, its refusal, or its panic.
    pub fn encode<T: FieldValue + Debug>(&mut self, value: T) {
        let l = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| value.to_literal()));
        let outcome = match l {
            Ok(Ok(l)) => format!("  literal {l:?}"),
            Ok(Err(e)) => format!("  refused {e}"),
            Err(_) => "  panicked".to_string(),
        };
        self.case(
            &format!("{} {value:?}", std::any::type_name::<T>()),
            outcome,
        );
    }

    /// Records the value that `json`, a value's form in a document, reads
    /// as, or its refusal: the literal of its tree, then the value of the
    /// literal.
    pub fn decode<T: FieldValue + Debug>(&mut self, json: &str) {
        let v: serde_json::Value = serde_json::from_str(json).unwrap();
        let outcome = rtemis_r8::ir::Literal::of(
            rtemis_r8::access::Json::new(&v),
            &T::field_type(),
            &rtemis_r8::rules::NoLookup,
        )
        .map_err(|e| e.to_string())
        .and_then(|l| T::from_literal(&l));
        let outcome = match outcome {
            Ok(x) => format!("  read {x:?}"),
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
        if std::env::var_os("R8_UPDATE_BASELINE").is_some() {
            std::fs::write(&path, &self.out).unwrap();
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
    }
}

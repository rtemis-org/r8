//! A cell as a file stores it, and its canonical text.
//!
//! spec: R8/io#the-crate

use std::borrow::Cow;

use rtemis_r8::canonical::{date_text, datetime_text};
use rtemis_r8::rules::Shown;

/// A cell as a file stores it: a text, as a delimited file gives it, or a typed
/// value, as Parquet gives it.
#[derive(Debug, Clone, PartialEq)]
pub enum Stored<'a> {
    /// A cell without a value: a Parquet null.
    Missing,
    /// A text. A quoted one is a text of its own, and the string of a typed format
    /// is one: in a column of text, `""` and `"NA"` are texts.
    Text {
        /// The characters.
        text: Cow<'a, str>,
        /// Whether the text is quoted.
        quoted: bool,
    },
    /// A logical.
    Logical(bool),
    /// A whole number.
    Integer(i64),
    /// A double.
    Double(f64),
    /// The days since 1970-01-01.
    Date(i32),
    /// The microseconds since 1970-01-01T00:00:00Z.
    DateTime(i64),
    /// A civil date-time, a clock reading without a time zone, as the
    /// microseconds since the civil reading 1970-01-01 00:00:00
    /// (`rtemis_r8::civil`).
    Clock(i64),
}

impl Stored<'_> {
    /// The text that `write()` writes for the value in a delimited file, which the
    /// report lists, `recode` names, and the missing codes match; `None` for a
    /// missing cell.
    pub fn text(&self) -> Option<Cow<'_, str>> {
        Some(match self {
            Stored::Missing => return None,
            Stored::Text { text, .. } => Cow::Borrowed(text.as_ref()),
            Stored::Logical(b) => Cow::Borrowed(if *b { "TRUE" } else { "FALSE" }),
            Stored::Integer(i) => Cow::Owned(i.to_string()),
            Stored::Double(d) => Cow::Owned(number_text(*d)),
            Stored::Date(d) => Cow::Owned(date_text(i64::from(*d))),
            Stored::DateTime(m) => Cow::Owned(datetime_text(*m)),
            Stored::Clock(m) => {
                let mut t = datetime_text(*m);
                t.pop();
                Cow::Owned(t)
            }
        })
    }
}

/// A double in its shortest decimal form that reads back exactly, and `NaN`, `Inf`,
/// and `-Inf`.
pub fn number_text(x: f64) -> String {
    match Shown::number(x) {
        Shown::Number(t) => t,
        _ => x.to_string(),
    }
}

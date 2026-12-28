//! The factors that a writer of Parquet files marks: arrow, pandas, and Polars store a
//! factor as a column of texts, and state in the file's key [`KEY`] which columns are
//! factors, and whether each is ordered.
//!
//! The value of the key is the Schema message of Arrow's IPC format, a FlatBuffers table in
//! base64 (<https://arrow.apache.org/docs/format/Columnar.html>, `Message.fbs` and
//! `Schema.fbs`). Every offset is checked, so that a damaged message gives `None`.

use std::collections::HashMap;

use rtemis_r8::access::base64_decode;

/// The key of the file's key-value metadata.
pub(crate) const KEY: &str = "ARROW:schema";

/// The bytes before a message of a stream.
const CONTINUATION: [u8; 4] = [0xff; 4];

/// The header `Schema` of a message.
const SCHEMA: u8 = 1;

/// The types `Utf8`, `LargeUtf8`, and `Utf8View` of the values of a dictionary.
const TEXTS: [u8; 3] = [5, 20, 24];

/// `(value of the key) -> factors`: the columns of the top level that the schema states as
/// dictionaries of texts, by name, each with whether its levels are ordered; `None` for a
/// value that is no schema.
pub(crate) fn marked_factors(value: &str) -> Option<HashMap<String, bool>> {
    let bytes = base64_decode(checked(value)?);
    let message = Buffer(
        bytes
            .strip_prefix(&CONTINUATION)
            .unwrap_or(&bytes)
            .get(4..)?,
    );
    let root = message.target(0)?;
    if message.byte(message.field(root, 1)?)? != SCHEMA {
        return None;
    }
    let schema = message.target(message.field(root, 2)?)?;
    let fields = message.target(message.field(schema, 1)?)?;
    let count = message.length(fields)?;
    if count > message.0.len() / 4 {
        return None;
    }
    let mut factors = HashMap::new();
    // The names lie apart from one another, so that they take at most the bytes of the message.
    let mut left = message.0.len();
    for k in 0..count {
        let field = message.target(fields + 4 + 4 * k)?;
        let dictionary = message.field(field, 4)?;
        if dictionary == ABSENT || !TEXTS.contains(&message.byte(message.field(field, 2)?)?) {
            continue;
        }
        let name = message.target(message.field(field, 0)?)?;
        let name = message.0.get(name + 4..)?.get(..message.length(name)?)?;
        left = left.checked_sub(name.len())?;
        let ordered = message.field(message.target(dictionary)?, 2)?;
        let is_ordered = ordered != ABSENT && message.byte(ordered)? != 0;
        factors.insert(std::str::from_utf8(name).ok()?.to_string(), is_ordered);
    }
    Some(factors)
}

/// The text `value` where it is padded base64, which [`base64_decode()`] takes as given.
fn checked(value: &str) -> Option<&str> {
    let digits = value.trim_end_matches('=');
    let is_digit = |b: u8| b.is_ascii_alphanumeric() || b == b'+' || b == b'/';
    let is_padded = value.len().is_multiple_of(4) && value.len() - digits.len() <= 2;
    (is_padded && digits.bytes().all(is_digit)).then_some(value)
}

/// The place of a field that a table leaves out, which has the default of its type.
const ABSENT: usize = 0;

/// A FlatBuffers buffer, read with every place checked.
struct Buffer<'a>(&'a [u8]);

impl Buffer<'_> {
    fn byte(&self, at: usize) -> Option<u8> {
        self.0.get(at).copied()
    }

    fn short(&self, at: usize) -> Option<usize> {
        let bytes = self.0.get(at..at.checked_add(2)?)?;
        Some(usize::from(u16::from_le_bytes(bytes.try_into().ok()?)))
    }

    /// The length of the vector or the string at `at`.
    fn length(&self, at: usize) -> Option<usize> {
        let bytes = self.0.get(at..at.checked_add(4)?)?;
        usize::try_from(u32::from_le_bytes(bytes.try_into().ok()?)).ok()
    }

    /// The place to which the offset at `at` leads.
    fn target(&self, at: usize) -> Option<usize> {
        let to = at.checked_add(self.length(at)?)?;
        (to < self.0.len()).then_some(to)
    }

    /// The place of the field `k` of the table at `table`, [`ABSENT`] where it has none.
    fn field(&self, table: usize, k: usize) -> Option<usize> {
        let back = self.0.get(table..table.checked_add(4)?)?;
        let back = i32::from_le_bytes(back.try_into().ok()?);
        let vtable = usize::try_from(i64::try_from(table).ok()? - i64::from(back)).ok()?;
        let slot = 4 + 2 * k;
        if slot + 2 > self.short(vtable)? {
            return Some(ABSENT);
        }
        Some(match self.short(vtable + slot)? {
            0 => ABSENT,
            offset => table + offset,
        })
    }
}

/// The key of a file that pyarrow wrote, of the columns `id` (integers), `site` (an ordered
/// dictionary of texts), and `arm` (an unordered one).
#[cfg(test)]
pub(crate) const VALUE: &str = "/////zABAAAQAAAAAAAKAAwABgAFAAgACgAAAAABBAAMAAAACAAIAAAABAAIAAAABAAAAAMAAADMAAAAaAAAAAQAAACw////AAABFBQAAABAAAAAHAAAAAQAAAAAAAAAAwAAAGFybQAIABQACAAEAAgAAAAQAAAAAQAAAAAAAAAAAAAAYP///wAAAAEgAAAApP///xAAGAAIAAYABwAMABAAFAAQAAAAAAABBRQAAABAAAAAIAAAAAQAAAAAAAAABAAAAHNpdGUAAAoADAAAAAgABwAKAAAAAAAAAQQAAAC8////AAAAASAAAAAEAAQABAAAABAAFAAIAAYABwAMAAAAEAAQAAAAAAABAhAAAAAcAAAABAAAAAAAAAACAAAAaWQAAAgADAAIAAcACAAAAAAAAAEgAAAA";

#[cfg(test)]
mod tests {
    use super::*;
    use rtemis_r8::access::base64_encode;

    #[test]
    fn a_schema_gives_its_factors() {
        let factors = marked_factors(VALUE).unwrap();
        let expected = [("site".to_string(), true), ("arm".to_string(), false)];
        assert_eq!(factors, HashMap::from(expected));
    }

    /// A value cut at any place, or with any byte changed, gives factors or none, and ends.
    #[test]
    fn a_damaged_schema_is_no_failure() {
        for text in ["", "=", "====", "QQ=", "not base64", "QUJD", "/////w=="] {
            assert_eq!(marked_factors(text), None, "{text}");
        }
        let bytes = base64_decode(VALUE);
        for k in 0..bytes.len() {
            assert_eq!(marked_factors(&base64_encode(&bytes[..k.min(40)])), None);
            marked_factors(&base64_encode(&bytes[..k]));
            for changed in [0, 1, 0x7f, 0x80, 0xff] {
                let mut bytes = bytes.clone();
                bytes[k] = changed;
                marked_factors(&base64_encode(&bytes));
            }
        }
    }
}

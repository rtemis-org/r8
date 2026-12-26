//! The values that `parse_double()` reads from a string, by the grammar of a declared
//! column of a file ([`crate::cell_text`]).

use super::eval_error::Undefined;
use crate::cell_text;

/// The number that `text` writes, without the spaces around it: `+5`, `007`, `1e3`,
/// `NaN`, and `-Inf` are numbers. A decimal comma, a unit, and a whole number that a
/// double cannot hold are none.
pub(super) fn double(text: &str) -> Result<f64, Undefined> {
    let read = cell_text::double(cell_text::trim(text), true);
    read.ok_or_else(|| cause(text, Undefined::NotNumber))
}

/// Why `text` does not read: it is empty or holds white space alone, or `other`.
fn cause(text: &str, other: Undefined) -> Undefined {
    match text.trim().is_empty() {
        true => Undefined::EmptyText,
        false => other,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_number_reads_as_a_declared_column_reads_it() {
        let numbers = [
            (" 5.4\t", 5.4),
            ("+5", 5.0),
            ("007", 7.0),
            ("-.5", -0.5),
            ("1e3", 1000.0),
            ("-Inf", f64::NEG_INFINITY),
        ];
        for (text, x) in numbers {
            assert_eq!(double(text), Ok(x), "{text}");
        }
        assert!(double("NaN").is_ok_and(f64::is_nan));
        for text in ["<0.3", "NA", "1,5", "5 mg", "0x10", "9007199254740993", "٣"] {
            assert_eq!(double(text), Err(Undefined::NotNumber), "{text}");
        }
        for text in ["", "  ", "\u{a0}"] {
            assert_eq!(double(text), Err(Undefined::EmptyText), "{text:?}");
        }
    }
}

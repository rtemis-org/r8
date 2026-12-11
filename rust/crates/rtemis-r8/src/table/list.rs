//! A list given as the columns of a table: `r8convert(x, Raven)` of a named
//! list in R, R8's impl of `From` of a list for `R8::Raven`, and a `dict` of
//! sequences in Python. [`shape()`] checks that the list holds columns, each
//! named once, before the columns are checked as the columns of a
//! constructor's call are: their lengths (`column_length`), their names
//! repeated (`duplicate_column`), and their kinds (`column_type`). A list of
//! vectors of several lengths is refused, and no vector is recycled.
//!
//! spec: R8/raven#values

use crate::diagnostic::facts::ListFault;

/// Whether a list of `n` elements holds columns by name: `names` gives the
/// name of each element, `None` for a list without names and an element
/// `None` or empty for an element without one; `is_list(i)` is whether element
/// `i` is a list. A list whose elements are all lists is a list of records
/// ([`ListFault::Records`]); otherwise each element has a name
/// ([`ListFault::Unnamed`]). A list of no elements holds no columns and no
/// rows.
pub fn shape(
    n: usize,
    names: Option<&[Option<&str>]>,
    is_list: impl Fn(usize) -> bool,
) -> Result<(), ListFault> {
    if n > 0 && (0..n).all(&is_list) {
        return Err(ListFault::Records);
    }
    let at: Vec<usize> = match names {
        None => (0..n).collect(),
        Some(names) => (0..n)
            .filter(|&i| names.get(i).copied().flatten().is_none_or(str::is_empty))
            .collect(),
    };
    if at.is_empty() {
        Ok(())
    } else {
        Err(ListFault::Unnamed { at, n })
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::diagnostic::facts::ListColumns;
    use crate::diagnostic::{Diagnostic, Object, Received};
    use crate::problem::Neutral;

    fn refusal(fault: ListFault) -> String {
        let f = ListColumns {
            argument: "x".into(),
            fault,
            received: Received {
                length: Some(3),
                ..Received::of(Object::List)
            },
        };
        Diagnostic::refusal(&f, &Neutral).render(&Neutral)
    }

    #[test]
    fn a_list_of_named_vectors_holds_columns() {
        let names = [Some("a"), Some("b")];
        assert_eq!(shape(2, Some(&names), |_| false), Ok(()));
        // A list of no elements is a table of no columns.
        assert_eq!(shape(0, None, |_| true), Ok(()));
        // One list among vectors is a column of the wrong kind, which the
        // check of the columns refuses.
        assert_eq!(shape(2, Some(&names), |i| i == 0), Ok(()));
    }

    #[test]
    fn a_list_of_lists_is_records() {
        assert_eq!(shape(3, None, |_| true), Err(ListFault::Records));
        let names = [Some("r1"), Some("r2")];
        assert_eq!(shape(2, Some(&names), |_| true), Err(ListFault::Records));
        assert_eq!(
            refusal(ListFault::Records),
            "`x` is a list of records, not a list of columns. [list_of_records]\n    \
             Expected: a list of columns, each named once, such as {a: [1, 2], b: [\"x\", \"y\"]}\n    \
             Received: a list of 3 elements\n  \
             Suggestion: give one column for each field, the vector of its values in every record"
        );
    }

    #[test]
    fn every_element_has_a_name() {
        assert_eq!(
            shape(2, None, |_| false),
            Err(ListFault::Unnamed {
                at: vec![0, 1],
                n: 2
            })
        );
        let names = [Some("a"), Some(""), None];
        assert_eq!(
            shape(3, Some(&names), |_| false),
            Err(ListFault::Unnamed {
                at: vec![1, 2],
                n: 3
            })
        );
        assert_eq!(
            refusal(ListFault::Unnamed {
                at: vec![0, 1],
                n: 2
            }),
            "The elements of `x` have no names. [list_without_names]\n    \
             Expected: a list of columns, each named once, such as {a: [1, 2], b: [\"x\", \"y\"]}\n    \
             Received: a list of 3 elements"
        );
        assert!(
            refusal(ListFault::Unnamed { at: vec![1], n: 3 })
                .starts_with("Element 1 of `x` has no name. [list_without_names]")
        );
        assert!(
            refusal(ListFault::Unnamed {
                at: (0..8).collect(),
                n: 9
            })
            .starts_with("Elements 0, 1, 2, 3, 4, and 3 more of `x` have no name.")
        );
    }
}

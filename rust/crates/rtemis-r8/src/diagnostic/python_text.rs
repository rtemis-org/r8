//! The text of Python's objects of R8, as `repr()` gives it.

use crate::message::more_items;

/// The items that a longer vector shows.
const SHOWN: usize = 6;

/// `count -> shown`: the number of items that the text of a vector of `n` items shows
/// ([`vec_text()`]).
pub fn items_shown(n: usize) -> usize {
    if n > SHOWN + 1 { SHOWN } else { n }
}

/// `(items, count) -> text`: `Vec([1.0, 2.0])`, of the texts of the first
/// [`items_shown()`] of `n` items. A longer one ends with the count of the others, in a
/// text that is no code: `Vec([1.0, ... 994 more])`.
pub fn vec_text(items: &[String], n: usize) -> String {
    let mut items = items.join(", ");
    if n > items_shown(n) {
        items += &format!(", ... {}", more_items((n - items_shown(n)) as u64));
    }
    format!("Vec([{items}])")
}

/// `(class, fields) -> text`: `GBM(n_trees=500, learning_rate=0.1)`, the call that makes
/// a value, of each field's attribute and text, `None` for the content of a `sensitive`
/// field, which is withheld.
pub fn value_text(class: &str, fields: &[(String, Option<String>)]) -> String {
    let field = |(name, x): &(String, Option<String>)| {
        format!("{name}={}", x.as_deref().unwrap_or("<sensitive>"))
    };
    let fields: Vec<String> = fields.iter().map(field).collect();
    format!("{class}({})", fields.join(", "))
}

/// `(class, attribute) -> text`: the attribute by which a class reads a field.
pub fn member_text(class: &str, attribute: &str) -> String {
    format!("<field {class}.{attribute}>")
}

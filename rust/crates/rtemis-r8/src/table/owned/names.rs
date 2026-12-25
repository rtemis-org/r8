//! The names of the columns of a table that the core owns.

use super::{TextBuilder, TextColumn};
use crate::name_index::{Found, NameIndex};

/// The names of a table's columns, by position, stored as one text and the
/// place of each name in it, with the index that finds a name
/// ([`NameIndex`]). A name may repeat, as in a file that a reader reads;
/// [`ColumnNames::find()`] tells it.
#[derive(Debug)]
pub struct ColumnNames {
    names: TextColumn,
    index: NameIndex,
}

impl ColumnNames {
    /// The number of names.
    pub fn len(&self) -> usize {
        self.names.len()
    }

    /// Whether there is no name.
    pub fn is_empty(&self) -> bool {
        self.names.is_empty()
    }

    /// The name of the column `i`.
    ///
    /// # Panics
    ///
    /// Panics where `i` is no position of a column.
    pub fn get(&self, i: usize) -> &str {
        self.names.get(i).unwrap_or_default()
    }

    /// The names in order.
    pub fn iter(&self) -> impl ExactSizeIterator<Item = &str> {
        self.names.iter().map(Option::unwrap_or_default)
    }

    /// Where the column `name` is.
    pub fn find(&self, name: &str) -> Found {
        self.index.find(name, |i| self.get(i))
    }
}

impl<S: AsRef<str>> FromIterator<S> for ColumnNames {
    fn from_iter<I: IntoIterator<Item = S>>(names: I) -> Self {
        let mut texts = TextBuilder::default();
        names.into_iter().for_each(|n| texts.push(n.as_ref()));
        ColumnNames {
            index: NameIndex::new(texts.len()),
            names: texts.finish().expect("the memory of the names"),
        }
    }
}

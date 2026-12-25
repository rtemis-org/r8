//! A table of many columns whose declarations count their readings, for the tests
//! that a walk of a table's columns takes time linear in them, without a clock.

use std::cell::Cell;

use crate::access::JsonOf;
use crate::ir::{Column, FieldDef, build};
use crate::name::Name;
use crate::tree::{Tree, TreeRef};

thread_local! {
    /// The readings of the declared columns by this thread.
    static READ: Cell<usize> = const { Cell::new(0) };
}

/// A declared column that counts each reading of its field.
pub(crate) struct Counted(FieldDef);

impl Column for Counted {
    fn field(&self) -> &FieldDef {
        READ.set(READ.get() + 1);
        &self.0
    }
}

/// The columns `c0` to `c<n - 1>` of doubles, and a table of them of two rows.
fn table(n: usize) -> (Vec<Counted>, Tree) {
    let double = build::double(Default::default(), true, true, None, false).unwrap();
    let names = || (0..n).map(|i| format!("c{i}"));
    let column = |n: String| Counted(FieldDef::new(Name::new(&n).unwrap(), double.clone()));
    let rows = ("$length".into(), Tree::Num(crate::ir::Number::I64(2)));
    let cells = |n: String| (n.into(), Tree::Doubles([1.0, 2.0].into()));
    let members = std::iter::once(rows).chain(names().map(cells));
    (
        names().map(column).collect(),
        Tree::Object(members.collect()),
    )
}

/// Asserts that `walk`, over the declared columns and a table of them, reads the
/// declarations in proportion to their number: a scan of them for each column of
/// the table reads each of 1,000 some hundred times.
pub(crate) fn assert_linear(walk: impl Fn(&[Counted], JsonOf<TreeRef<'_>>)) {
    let read = |n: usize| {
        let (columns, t) = table(n);
        READ.set(0);
        walk(&columns, JsonOf::of(TreeRef::new(&t)));
        READ.get()
    };
    let (few, many) = (read(100), read(1000));
    assert!(few >= 100, "the walk reads {few} of 100 declarations");
    assert!(
        many <= 11 * few,
        "{few} readings of 100 columns, {many} of 1,000"
    );
}

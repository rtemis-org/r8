//! The reader of a call of `r8set()`: the kind of each argument as the host
//! gives it ([`SetArgs`]), read in the call's order of refusals
//! ([`SetCall::of()`]); then the columns of `x` that `types` converts
//! ([`SetCall::add_converted()`]) and the columns that the `calc()` entries
//! compute ([`SetCall::add_computed()`]), each in its place among the
//! columns of the call ([`SetCall::columns`]).
//!
//! The host converts each argument to its kind and refuses an argument that
//! converts to none, such as a `values` that is no list, with the record of
//! [`WrongKind`].

use std::collections::HashSet;

use crate::diagnostic::facts::{Takes, WrongKind};
use crate::diagnostic::messages::rules::{TypesWithoutVector, ValuesUnnamed};
use crate::diagnostic::relations::Relation;
use crate::diagnostic::{Diagnostic, Received};
use crate::ir::FieldType;
use crate::name_index::NameIndex;
use crate::problem::Syntax;
use crate::table::facts::{Fact, Statement, statements};

/// An entry of `values`, by its kind.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ValueEntry {
    /// The host's null, which sets no column (`column_null`).
    Null,
    /// A vector, the cells of one column, named by its entry.
    Vector,
    /// A `calc()` value, whose columns the computation names
    /// ([`SetCall::add_computed()`]).
    Calc,
    /// Another object (`not_values`).
    Other,
}

/// An argument that states a fact of columns: `unit`, `description`, `of`,
/// `sensitive`, or `unique`.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub enum StatementArg<'a> {
    /// The host's null, which states nothing.
    #[default]
    Null,
    /// Texts, each with the name of its column, `None` for a missing name; a
    /// missing text removes the fact.
    Texts(Vec<(Option<&'a str>, Option<&'a str>)>),
    /// Marks, each with the name of its column, `None` for a missing name: `true` gives
    /// the column the mark, and `false` removes it; a missing mark, `None`, is refused.
    Marks(Vec<(Option<&'a str>, Option<bool>)>),
    /// Another object (`not_column_facts`, or `not_column_marks` for a mark).
    Other,
}

/// An element of `types`.
#[derive(Debug, Clone, PartialEq)]
pub enum TypeArg {
    /// A column type.
    Type(FieldType),
    /// Another object (`not_column_types`).
    Other,
}

/// The arguments of a call of `r8set()`, each by its kind.
#[derive(Debug, Clone, Default)]
pub struct SetArgs<'a> {
    /// The entries of `values`, each with its name, `None` or empty for none.
    pub values: Vec<(Option<&'a str>, ValueEntry)>,
    /// Whether `by` names a column.
    pub by: bool,
    /// The elements of `types`, each with its name, empty for none.
    pub types: Vec<(&'a str, TypeArg)>,
    /// `unit`.
    pub units: StatementArg<'a>,
    /// `description`.
    pub descriptions: StatementArg<'a>,
    /// `of`.
    pub of: StatementArg<'a>,
    /// `sensitive`.
    pub sensitive: StatementArg<'a>,
    /// `unique`.
    pub unique: StatementArg<'a>,
}

impl SetArgs<'_> {
    /// The position of the first element of `types` that is no column type,
    /// from 0, where each element has a name of its own, by which a refusal
    /// states it; `None` otherwise.
    pub fn wrong_type(&self) -> Option<usize> {
        let names = self.types.iter().map(|(k, _)| *k);
        if names.clone().any(str::is_empty) || repeated(names).is_some() {
            return None;
        }
        self.types
            .iter()
            .position(|(_, t)| matches!(t, TypeArg::Other))
    }
}

/// A column that a call of `r8set()` gives.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SetColumn {
    /// The vector of the entry at this position of `values`; a position at or
    /// beyond the entries is a column of `x` that `types` converts, in the
    /// order that [`SetCall::add_converted()`] gives.
    Vector(usize),
    /// A computed column: the position of its `calc()` entry among the
    /// entries of `values`, and its position among the computed columns of
    /// the call.
    Computed {
        /// The entry's position among the entries of `values`.
        entry: usize,
        /// The column's position among the computed columns.
        column: usize,
    },
}

/// A call of `r8set()` that its reader refuses.
#[derive(Debug, Clone, PartialEq, Eq)]
#[non_exhaustive]
pub enum SetFault {
    /// An entry of `values` of another kind than a vector, a `calc()`, or
    /// the host's null (`not_values`).
    NotValues,
    /// An entry of `values` that is the host's null (`column_null`): its
    /// name, or its position where it has none.
    ColumnNull {
        /// The entry's name.
        name: Option<String>,
        /// The entry's position among the entries, from 0.
        at: usize,
    },
    /// A vector of `values` without a name (`values_unnamed`), at this
    /// position among the entries, from 0.
    ValuesUnnamed {
        /// The entry's position, from 0.
        at: usize,
    },
    /// A name that two columns of the call take (`name_repeated`).
    NameRepeated {
        /// The name.
        name: String,
    },
    /// `by` in a call whose entries compute nothing (`by_without_aggregate`).
    ByWithoutAggregate,
    /// A fact argument that is no texts named by distinct columns
    /// (`not_column_facts`), or `sensitive` or `unique` that is no marks named so
    /// (`not_column_marks`).
    NotColumnFacts {
        /// The fact of the argument.
        fact: Fact,
    },
    /// `types` with an element that is no column type, or a name that is
    /// missing or repeated (`not_column_types`).
    NotColumnTypes,
    /// A name of `types` that names neither a vector of `values` nor a
    /// column of `x` that no entry sets (`types_without_vector`).
    TypesWithoutVector {
        /// The name.
        name: String,
    },
}

impl SetFault {
    /// The record of the fault in the syntax `s`, with `received`, the host's
    /// description of the argument that the fault names: the entry for
    /// `column_null`, the name for `name_repeated`, `by` for
    /// `by_without_aggregate`, and the argument for `not_values`,
    /// `not_column_facts`, `not_column_marks`, and `not_column_types`, whose wrong element
    /// [`SetArgs::wrong_type()`] gives. `values_unnamed` and
    /// `types_without_vector` state no object.
    pub fn record(&self, received: Received, s: &dyn Syntax) -> Diagnostic {
        let wrong_kind = |argument: &str, takes: Takes| {
            WrongKind {
                argument: argument.to_string(),
                takes,
                received: received.clone(),
            }
            .record(s)
        };
        match self {
            SetFault::NotValues => wrong_kind("values", Takes::Values),
            SetFault::NotColumnFacts { fact } => wrong_kind(
                fact.name(),
                match fact.is_mark() {
                    true => Takes::ColumnMarks,
                    false => Takes::ColumnFacts,
                },
            ),
            SetFault::NotColumnTypes => wrong_kind("types", Takes::ColumnTypes),
            SetFault::ColumnNull { name, at } => Diagnostic::refusal(
                &Relation::ColumnNull {
                    name: name
                        .clone()
                        .unwrap_or_else(|| (*at as u64 + s.base()).to_string()),
                    received,
                },
                s,
            ),
            SetFault::NameRepeated { name } => Diagnostic::refusal(
                &Relation::NameRepeated {
                    argument: "values".to_string(),
                    name: name.clone(),
                    received,
                },
                s,
            ),
            SetFault::ByWithoutAggregate => {
                Diagnostic::refusal(&Relation::ByWithoutAggregate { received }, s)
            }
            SetFault::ValuesUnnamed { at } => Diagnostic::message(
                &ValuesUnnamed {
                    i: *at as i64 + s.base() as i64,
                },
                s,
            ),
            SetFault::TypesWithoutVector { name } => {
                Diagnostic::message(&TypesWithoutVector { name: name.clone() }, s)
            }
        }
    }
}

/// A call of `r8set()` as its reader reads it: the columns that it gives, in
/// order, and the facts that it states.
#[derive(Debug, Clone, PartialEq)]
pub struct SetCall {
    /// The columns of the call: the entries' vectors and computed columns in
    /// the order of the entries, then the columns that `types` converts.
    pub columns: Vec<SetColumn>,
    /// The facts that `unit`, `description`, `of`, `sensitive`, and `unique` state, in
    /// that order.
    pub statements: Vec<Statement>,
    /// Each entry of `values`: its name, empty for none, and whether it is a
    /// vector, else a `calc()`.
    entries: Vec<(String, bool)>,
    /// The names of `types`, in the caller's order.
    types: Vec<String>,
    /// The names of the columns of `x` that `types` converts, in the order of
    /// `x`.
    converted: Vec<String>,
    /// The names of the computed columns.
    computed: Vec<String>,
}

impl SetCall {
    /// The call of the arguments `args`, or the first fault in the call's
    /// order: an entry of `values` that is the host's null (`column_null`),
    /// another object (`not_values`), or a vector without a name
    /// (`values_unnamed`), each at its first entry; a name that two vectors
    /// take (`name_repeated`); `by` in a call with entries none of which
    /// computes (`by_without_aggregate`); `unit`, `description`, then `of`
    /// that is no texts named by distinct columns (`not_column_facts`); `sensitive`, then
    /// `unique` that is no marks named so (`not_column_marks`); and
    /// `types` with an element that is no column type or a name missing or
    /// repeated (`not_column_types`). A call without entries reads no `by`.
    /// The columns are the vectors; the computed columns join them in
    /// [`SetCall::add_computed()`].
    pub fn of(args: &SetArgs<'_>) -> Result<SetCall, SetFault> {
        fn name(n: Option<&str>) -> Option<&str> {
            n.filter(|k| !k.is_empty())
        }
        if let Some(at) = args.values.iter().position(|v| v.1 == ValueEntry::Null) {
            let n = name(args.values[at].0).map(str::to_string);
            return Err(SetFault::ColumnNull { name: n, at });
        }
        if args.values.iter().any(|v| v.1 == ValueEntry::Other) {
            return Err(SetFault::NotValues);
        }
        let vector = |v: &(Option<&str>, ValueEntry)| v.1 == ValueEntry::Vector;
        if let Some(at) = args
            .values
            .iter()
            .position(|v| vector(v) && name(v.0).is_none())
        {
            return Err(SetFault::ValuesUnnamed { at });
        }
        let vectors = args.values.iter().filter(|v| vector(v));
        if let Some(n) = repeated(vectors.map(|v| name(v.0).unwrap_or_default())) {
            return Err(SetFault::NameRepeated {
                name: n.to_string(),
            });
        }
        let computes = args.values.iter().any(|v| v.1 == ValueEntry::Calc);
        if !args.values.is_empty() && args.by && !computes {
            return Err(SetFault::ByWithoutAggregate);
        }
        let mut stated = Vec::new();
        for (fact, arg) in [
            (Fact::Unit, &args.units),
            (Fact::Description, &args.descriptions),
            (Fact::Of, &args.of),
            (Fact::Sensitive, &args.sensitive),
            (Fact::Unique, &args.unique),
        ] {
            stated.extend(statements(fact, arg).ok_or(SetFault::NotColumnFacts { fact })?);
        }
        if repeated(args.types.iter().map(|(k, _)| *k)).is_some()
            || args
                .types
                .iter()
                .any(|(k, t)| k.is_empty() || matches!(t, TypeArg::Other))
        {
            return Err(SetFault::NotColumnTypes);
        }
        Ok(SetCall {
            columns: (0..args.values.len())
                .filter(|&i| vector(&args.values[i]))
                .map(SetColumn::Vector)
                .collect(),
            statements: stated,
            entries: args
                .values
                .iter()
                .map(|v| (name(v.0).unwrap_or_default().to_string(), vector(v)))
                .collect(),
            types: args.types.iter().map(|(k, _)| k.to_string()).collect(),
            converted: Vec::new(),
            computed: Vec::new(),
        })
    }

    /// Adds the columns of `x` that `types` converts, each a name of `types`
    /// that names no entry and names a column of `x`, which `position` gives;
    /// returns their positions in `x`, in the order of `x`, which the host
    /// gives as the vectors at the positions that follow the entries
    /// ([`SetColumn::Vector`]). A name of a vector states the vector's type.
    /// A name of a `calc()` entry, and a name of neither an entry nor a
    /// column, is refused (`types_without_vector`), the first such name in the
    /// caller's order.
    pub fn add_converted(
        &mut self,
        position: &dyn Fn(&str) -> Option<usize>,
    ) -> Result<Vec<usize>, SetFault> {
        let entry = |i: usize| self.entries[i].0.as_str();
        let vector = |i: usize| self.entries[i].1;
        let at = converted(&self.types, self.entries.len(), entry, vector, position)?;
        let first = self.entries.len() + self.converted.len();
        for (j, &(_, k)) in at.iter().enumerate() {
            self.columns.push(SetColumn::Vector(first + j));
            self.converted.push(k.to_string());
        }
        Ok(at.into_iter().map(|(i, _)| i).collect())
    }

    /// Whether the column `c` of the call is a column of `x` that `types`
    /// converts ([`SetCall::add_converted()`]).
    pub fn converts(&self, c: SetColumn) -> bool {
        matches!(c, SetColumn::Vector(at) if at >= self.entries.len())
    }

    /// Adds the columns that the `calc()` entries compute, each named
    /// `names[k]` and computed by the `calc()` entry `entry[k]`, counted
    /// among the `calc()` entries from 0, in their place among the columns:
    /// the columns of each entry in the place of its entry, in the order of
    /// `names`. A name that two columns of the call take is refused
    /// (`name_repeated`), the first at its second place.
    pub fn add_computed(
        &mut self,
        names: &[impl AsRef<str>],
        entry: &[usize],
    ) -> Result<(), SetFault> {
        let converted = self.converted.len();
        let mut columns = Vec::with_capacity(self.columns.len() + names.len());
        let mut k = 0;
        let mut calc = 0;
        for (i, (_, is_vector)) in self.entries.iter().enumerate() {
            if *is_vector {
                columns.push(SetColumn::Vector(i));
                continue;
            }
            while k < names.len() && entry[k] == calc {
                columns.push(SetColumn::Computed {
                    entry: i,
                    column: k,
                });
                k += 1;
            }
            calc += 1;
        }
        // The converted columns follow the entries.
        columns.extend_from_slice(&self.columns[self.columns.len() - converted..]);
        let computed: Vec<String> = names.iter().map(|n| n.as_ref().to_string()).collect();
        let name = |c: &SetColumn| self.name_of(c, &computed);
        if let Some(n) = repeated(columns.iter().map(name)) {
            return Err(SetFault::NameRepeated {
                name: n.to_string(),
            });
        }
        self.columns = columns;
        self.computed = computed;
        Ok(())
    }

    /// The name of the column at `i` of [`SetCall::columns`].
    pub fn name(&self, i: usize) -> &str {
        self.name_of(&self.columns[i], &self.computed)
    }

    /// The name of the column `c`, whose computed columns are named
    /// `computed`.
    fn name_of<'s>(&'s self, c: &SetColumn, computed: &'s [String]) -> &'s str {
        match *c {
            SetColumn::Vector(j) => match self.entries.get(j) {
                Some((name, _)) => name,
                None => &self.converted[j - self.entries.len()],
            },
            SetColumn::Computed { column, .. } => &computed[column],
        }
    }
}

/// The names of `types` that name none of the `len` entries of a call, each
/// with the position that `position` gives it in the table, in the order of the
/// table; `entry(i)` is the name of the entry `i`, and `vector(i)` whether it is
/// a vector. The first name of an entry that is no vector, or of neither an
/// entry nor a column, is refused ([`SetCall::add_converted()`]).
fn converted<'t, 'n>(
    types: &'t [String],
    len: usize,
    entry: impl Fn(usize) -> &'n str,
    vector: impl Fn(usize) -> bool,
    position: &dyn Fn(&str) -> Option<usize>,
) -> Result<Vec<(usize, &'t str)>, SetFault> {
    let index = NameIndex::new(len);
    let mut at = Vec::new();
    for k in types {
        match (index.find(k, &entry).first(), position(k)) {
            (Some(i), _) if vector(i) => {}
            (None, Some(i)) => at.push((i, k.as_str())),
            _ => return Err(SetFault::TypesWithoutVector { name: k.clone() }),
        }
    }
    at.sort_unstable_by_key(|&(i, _)| i);
    Ok(at)
}

/// The first name that `names` holds twice, at its second place. A call
/// gives few names, which a scan compares without allocating; more go
/// through a set.
fn repeated<'n>(names: impl Iterator<Item = &'n str> + Clone) -> Option<&'n str> {
    const SCANNED: usize = 16;
    if names.clone().nth(SCANNED).is_none() {
        let mut seen: [&str; SCANNED] = [""; SCANNED];
        for (i, k) in names.enumerate() {
            if seen[..i].contains(&k) {
                return Some(k);
            }
            seen[i] = k;
        }
        return None;
    }
    let mut seen = HashSet::new();
    names.into_iter().find(|k| !seen.insert(*k))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::problem::RSyntax;

    fn args<'a>(values: &[(Option<&'a str>, ValueEntry)]) -> SetArgs<'a> {
        SetArgs {
            values: values.to_vec(),
            ..SetArgs::default()
        }
    }

    fn received() -> Received {
        Received::of(crate::diagnostic::Object::Null)
    }

    #[test]
    fn the_vectors_are_the_columns_in_the_order_of_the_entries() {
        let a = args(&[
            (Some("a"), ValueEntry::Vector),
            (Some("m"), ValueEntry::Calc),
            (Some("b"), ValueEntry::Vector),
        ]);
        let c = SetCall::of(&a).unwrap();
        assert_eq!(c.columns, [SetColumn::Vector(0), SetColumn::Vector(2)]);
        assert_eq!((c.name(0), c.name(1)), ("a", "b"));
    }

    #[test]
    fn each_refusal_is_the_first_in_the_order_of_the_call() {
        let null = args(&[(None, ValueEntry::Vector), (Some("z"), ValueEntry::Null)]);
        assert_eq!(
            SetCall::of(&null),
            Err(SetFault::ColumnNull {
                name: Some("z".to_string()),
                at: 1
            })
        );
        let unnamed = args(&[
            (Some("a"), ValueEntry::Vector),
            (Some(""), ValueEntry::Vector),
        ]);
        assert_eq!(
            SetCall::of(&unnamed),
            Err(SetFault::ValuesUnnamed { at: 1 })
        );
        let twice = args(&[
            (Some("a"), ValueEntry::Vector),
            (Some("a"), ValueEntry::Vector),
        ]);
        assert_eq!(
            SetCall::of(&twice),
            Err(SetFault::NameRepeated {
                name: "a".to_string()
            })
        );
        let mut by = args(&[(Some("a"), ValueEntry::Vector)]);
        by.by = true;
        by.units = StatementArg::Other;
        assert_eq!(SetCall::of(&by), Err(SetFault::ByWithoutAggregate));
        by.by = false;
        by.types = vec![("a", TypeArg::Other)];
        assert_eq!(
            SetCall::of(&by),
            Err(SetFault::NotColumnFacts { fact: Fact::Unit })
        );
        by.units = StatementArg::Null;
        assert_eq!(SetCall::of(&by), Err(SetFault::NotColumnTypes));
        let other = args(&[(Some("a"), ValueEntry::Other)]);
        assert_eq!(SetCall::of(&other), Err(SetFault::NotValues));
    }

    #[test]
    fn by_without_entries_is_read_by_no_check() {
        let mut a = args(&[]);
        a.by = true;
        assert!(SetCall::of(&a).is_ok());
    }

    #[test]
    fn the_fact_arguments_state_their_texts_by_column() {
        let mut a = args(&[]);
        a.units = StatementArg::Texts(vec![(Some("a"), Some("kg")), (Some("b"), None)]);
        a.of = StatementArg::Texts(vec![(Some("c"), Some("a"))]);
        let c = SetCall::of(&a).unwrap();
        let s: Vec<_> = c
            .statements
            .iter()
            .map(|s| (s.column.as_str(), s.fact, s.text.as_deref()))
            .collect();
        assert_eq!(
            s,
            [
                ("a", Fact::Unit, Some("kg")),
                ("b", Fact::Unit, None),
                ("c", Fact::Of, Some("a"))
            ]
        );
        for texts in [
            vec![(None, Some("kg"))],
            vec![(Some(""), Some("kg"))],
            vec![(Some("a"), Some("kg")), (Some("a"), Some("g"))],
        ] {
            a.descriptions = StatementArg::Texts(texts);
            assert_eq!(
                SetCall::of(&a),
                Err(SetFault::NotColumnFacts {
                    fact: Fact::Description
                })
            );
        }
    }

    #[test]
    fn types_names_must_be_present_and_distinct() {
        let dbl = || TypeArg::Type(FieldType::Double(Default::default()));
        for types in [vec![("", dbl())], vec![("a", dbl()), ("a", dbl())]] {
            let a = SetArgs {
                types,
                ..SetArgs::default()
            };
            assert_eq!(SetCall::of(&a), Err(SetFault::NotColumnTypes));
            assert_eq!(a.wrong_type(), None);
        }
        // One name for each element: the first that is no column type.
        let a = SetArgs {
            types: vec![("a", dbl()), ("b", TypeArg::Other)],
            ..SetArgs::default()
        };
        assert_eq!(SetCall::of(&a), Err(SetFault::NotColumnTypes));
        assert_eq!(a.wrong_type(), Some(1));
    }

    #[test]
    fn a_name_of_types_converts_a_column_that_no_entry_sets() {
        let dbl = || TypeArg::Type(FieldType::Double(Default::default()));
        let held = ["a", "b", "c"];
        let position = |k: &str| held.iter().position(|h| *h == k);
        let mut a = args(&[
            (Some("a"), ValueEntry::Vector),
            (Some("d"), ValueEntry::Calc),
        ]);
        a.types = vec![("c", dbl()), ("a", dbl()), ("b", dbl())];
        let mut c = SetCall::of(&a).unwrap();
        assert_eq!(c.add_converted(&position), Ok(vec![1, 2]));
        assert!(!c.converts(SetColumn::Vector(0)) && c.converts(SetColumn::Vector(2)));
        assert_eq!(
            c.columns,
            [
                SetColumn::Vector(0),
                SetColumn::Vector(2),
                SetColumn::Vector(3)
            ]
        );
        assert_eq!((c.name(1), c.name(2)), ("b", "c"));
        // The first name without a vector, in the caller's order.
        a.types = vec![("e", dbl()), ("d", dbl())];
        let mut c = SetCall::of(&a).unwrap();
        assert_eq!(
            c.add_converted(&position),
            Err(SetFault::TypesWithoutVector {
                name: "e".to_string()
            })
        );
    }

    #[test]
    fn the_names_of_types_are_found_in_time_linear_in_the_entries() {
        crate::wide::assert_names_linear(|names| {
            let types: Vec<String> = (0..names.len()).map(|i| format!("c{i}")).collect();
            let at = converted(&types, names.len(), |i| names.at(i), |_| true, &|_| None);
            assert_eq!(at, Ok(vec![]));
        });
    }

    #[test]
    fn the_computed_columns_take_the_place_of_their_entries() {
        let dbl = || TypeArg::Type(FieldType::Double(Default::default()));
        let held = ["a", "k"];
        let position = |k: &str| held.iter().position(|h| *h == k);
        let mut a = args(&[
            (Some(""), ValueEntry::Calc),
            (Some("b"), ValueEntry::Vector),
            (Some("m"), ValueEntry::Calc),
        ]);
        a.types = vec![("k", dbl())];
        let mut c = SetCall::of(&a).unwrap();
        c.add_converted(&position).unwrap();
        c.add_computed(&["x", "y", "m"], &[0, 0, 1]).unwrap();
        assert_eq!(
            c.columns,
            [
                SetColumn::Computed {
                    entry: 0,
                    column: 0
                },
                SetColumn::Computed {
                    entry: 0,
                    column: 1
                },
                SetColumn::Vector(1),
                SetColumn::Computed {
                    entry: 2,
                    column: 2
                },
                SetColumn::Vector(3),
            ]
        );
        let names: Vec<_> = (0..5).map(|i| c.name(i)).collect();
        assert_eq!(names, ["x", "y", "b", "m", "k"]);
        let mut c = SetCall::of(&a).unwrap();
        c.add_converted(&position).unwrap();
        assert_eq!(
            c.add_computed(&["k", "y", "m"], &[0, 0, 1]),
            Err(SetFault::NameRepeated {
                name: "k".to_string()
            })
        );
    }

    #[test]
    fn each_fault_has_its_code() {
        let s = RSyntax;
        let codes: Vec<String> = [
            SetFault::NotValues,
            SetFault::ColumnNull { name: None, at: 0 },
            SetFault::ValuesUnnamed { at: 0 },
            SetFault::NameRepeated {
                name: "a".to_string(),
            },
            SetFault::ByWithoutAggregate,
            SetFault::NotColumnFacts { fact: Fact::Of },
            SetFault::NotColumnFacts {
                fact: Fact::Sensitive,
            },
            SetFault::NotColumnTypes,
            SetFault::TypesWithoutVector {
                name: "a".to_string(),
            },
        ]
        .iter()
        .map(|f| f.record(received(), &s).code)
        .collect();
        assert_eq!(
            codes,
            [
                "not_values",
                "column_null",
                "values_unnamed",
                "name_repeated",
                "by_without_aggregate",
                "not_column_facts",
                "not_column_marks",
                "not_column_types",
                "types_without_vector"
            ]
        );
        let null = SetFault::ColumnNull { name: None, at: 1 }.record(received(), &s);
        assert!(null.render(&s).contains('2'), "{}", null.render(&s));
    }
}

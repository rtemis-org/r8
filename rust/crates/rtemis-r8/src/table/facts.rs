//! The facts of the columns of a table that a call sets, such as `r8set()`:
//! the units, the descriptions, and the `of` that it states ([`Statement`]), the
//! facts of each column of its result ([`Facts`]), and the refusals of a
//! statement. A column that the table's type declares has the facts of its
//! declaration, which no call states; [`Facts`] holds none for it.
//!
//! A call sets the cells of its columns first. A column whose cells are new has
//! the unit of its expression alone, and the statements then apply to the
//! result, so that a statement names a column that the call adds as it names one
//! that the table has.

use std::collections::{HashMap, HashSet};
use std::fmt::Display;

use crate::access::{ColumnFacts, FactColumn};
use crate::diagnostic::call::{CallExpr, call, reference};
use crate::diagnostic::facts::UnknownColumn;
use crate::diagnostic::tables::TableRefusal;
use crate::diagnostic::{Diagnostic, Object, Received, Suggestion};
use crate::ir::ColumnDef;
use crate::metadata::{TableMetadata, differing_units};
use crate::name_index::{NameIndex, places};
use crate::problem::{Segment, Syntax};
use crate::table::text_marks::TextMarks;
use crate::validate::ValueError;

/// A fact of a column ([`ColumnFacts`]).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Fact {
    /// The unit of the cells.
    Unit,
    /// The description.
    Description,
    /// The column whose original texts the column holds.
    Of,
    /// The name that the column had before a cleaning of names.
    SourceName,
    /// The mark of a sensitive column, whose text is [`MARKED`]: a column without it
    /// is not sensitive.
    Sensitive,
    /// The mark of a unique column, whose text is [`MARKED`]: no two of its present
    /// cells are equal. The metadata of a table holds it apart from the
    /// [`ColumnFacts`] ([`Fact::held()`]), since it holds of the rows of one table.
    Unique,
}

/// The text of a mark that a column has, such as [`Fact::Sensitive`].
pub const MARKED: &str = "true";

impl Fact {
    /// Every fact, in the order in which a table holds them.
    pub const ALL: [Fact; 6] = [
        Fact::Unit,
        Fact::Description,
        Fact::Of,
        Fact::SourceName,
        Fact::Sensitive,
        Fact::Unique,
    ];

    /// The fact's name: `"unit"`, `"description"`, `"of"`, `"source_name"`,
    /// `"sensitive"`, or `"unique"`.
    pub fn name(self) -> &'static str {
        match self {
            Fact::Unit => "unit",
            Fact::Description => "description",
            Fact::Of => "of",
            Fact::SourceName => "source_name",
            Fact::Sensitive => "sensitive",
            Fact::Unique => "unique",
        }
    }

    /// The fact as a sentence names it, such as `the unit`.
    pub fn noun(self) -> &'static str {
        match self {
            Fact::Unit => "the unit",
            Fact::Description => "the description",
            Fact::Of => "`of`",
            Fact::SourceName => "the source name",
            Fact::Sensitive => "the mark `sensitive`",
            Fact::Unique => "the mark `unique`",
        }
    }

    /// Whether the fact is a mark, which a column has or lacks.
    pub fn is_mark(self) -> bool {
        matches!(self, Fact::Sensitive | Fact::Unique)
    }

    /// The fact that `meta` holds of the column at `i`.
    pub fn held(self, meta: &TableMetadata, i: usize) -> Option<&str> {
        match self {
            Fact::Unique => meta.is_unique(i).then_some(MARKED),
            _ => self.of(meta.facts(i)?),
        }
    }

    /// The fact in `facts`, which hold no [`Fact::Unique`].
    pub fn of(self, facts: &ColumnFacts) -> Option<&str> {
        match self {
            Fact::Unit => &facts.unit,
            Fact::Description => &facts.description,
            Fact::Of => &facts.of,
            Fact::SourceName => &facts.source_name,
            Fact::Sensitive => return facts.sensitive.then_some(MARKED),
            Fact::Unique => return None,
        }
        .as_deref()
    }

    /// Gives `facts` the fact `text`, or removes it where `text` is `None`;
    /// [`Fact::Unique`] changes nothing in them.
    pub fn set(self, facts: &mut ColumnFacts, text: Option<String>) {
        let held = match self {
            Fact::Unit => &mut facts.unit,
            Fact::Description => &mut facts.description,
            Fact::Of => &mut facts.of,
            Fact::SourceName => &mut facts.source_name,
            Fact::Sensitive => {
                facts.sensitive = text.is_some();
                return;
            }
            Fact::Unique => return,
        };
        *held = text;
    }
}

/// A fact that a call states of a column.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Statement {
    /// The column.
    pub column: String,
    /// The fact.
    pub fact: Fact,
    /// Its text; `None` removes the fact.
    pub text: Option<String>,
}

/// The statements of the fact `fact` that the argument `arg` of a call
/// states: each text of `StatementArg::Texts` under the name of its column, a
/// missing text removing the fact, and each mark of `StatementArg::Marks`, `false`
/// removing it; none for `StatementArg::Null`. `None` for another object, for a
/// missing mark, and for names that are missing, empty, or repeated, which the caller
/// refuses as `not_column_facts` or `not_column_marks`.
pub(crate) fn statements(
    fact: Fact,
    arg: &crate::table::assign::StatementArg<'_>,
) -> Option<Vec<Statement>> {
    use crate::table::assign::StatementArg;
    let texts = match arg {
        StatementArg::Null => return Some(Vec::new()),
        StatementArg::Other => return None,
        StatementArg::Texts(t) => t,
        StatementArg::Marks(m) => {
            let text = |on: bool| on.then_some(MARKED);
            let marks = m.iter().map(|&(k, on)| Some((k, text(on?))));
            return statements(fact, &StatementArg::Texts(marks.collect::<Option<_>>()?));
        }
    };
    let mut seen = HashSet::with_capacity(texts.len());
    texts
        .iter()
        .map(|&(column, text)| {
            let column = column.filter(|k| !k.is_empty() && seen.insert(*k))?;
            Some(Statement {
                column: column.to_string(),
                fact,
                text: text.map(str::to_string),
            })
        })
        .collect()
}

/// A fact of a column of a result that differs from the table's.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct ChangedFact<'f> {
    /// The column, by its name in the result.
    pub column: &'f str,
    /// The fact.
    pub fact: Fact,
    /// Its text in the table, `None` where the column is new or has none.
    pub before: Option<&'f str>,
    /// Its text in the result.
    pub after: Option<&'f str>,
}

/// The facts of the column at `i` that differ between `before` and `after`, the
/// metadata of a table and of a result that has the column at that position, in the
/// order of [`Fact::ALL`].
pub(crate) fn changed_facts<'f>(
    column: &'f str,
    i: usize,
    before: &'f TableMetadata,
    after: &'f TableMetadata,
) -> impl Iterator<Item = ChangedFact<'f>> {
    Fact::ALL.into_iter().filter_map(move |fact| {
        let (before, after) = (fact.held(before, i), fact.held(after, i));
        (before != after).then_some(ChangedFact {
            column,
            fact,
            before,
            after,
        })
    })
}

/// Gives each problem of `errors` of a repeated value of a column whose name `marked`
/// admits, a column that the table marks `unique`, the call that removes the mark.
pub fn suggest_unmarking(errors: &mut [ValueError], marked: impl Fn(&str) -> bool) {
    for e in errors.iter_mut().filter(|e| e.code == "not_unique") {
        if let Some(Segment::Column(name)) = e.segments.first()
            && marked(name)
        {
            let marks = CallExpr::record([(name.as_str(), CallExpr::from(false))]);
            let of = [("x", reference("x")), (Fact::Unique.name(), marks)];
            e.suggestion = Some(Suggestion::call(
                call("R8::set", &of),
                "removes the mark, and its values may then repeat",
            ));
        }
    }
}

/// Why a call states no facts of a column.
#[derive(Debug)]
pub(crate) enum StatementFault {
    /// The table has no column of the name.
    Unknown(UnknownColumn),
    /// The table's type declares the column.
    Refused(TableRefusal),
}

impl StatementFault {
    /// The refusal in the words of `s`.
    fn diagnostic(&self, s: &dyn Syntax) -> Diagnostic {
        match self {
            StatementFault::Unknown(r) => Diagnostic::refusal(r, s),
            StatementFault::Refused(r) => Diagnostic::refusal(r, s),
        }
    }
}

/// The columns of a table, in order, each with its facts, which a call changes.
#[derive(Debug)]
pub struct Facts<'n> {
    names: Vec<&'n str>,
    facts: Vec<ColumnFacts>,
    /// Whether each column is marked `unique`; the columns after its end are not.
    unique: Vec<bool>,
    text_marks: TextMarks,
}

impl<'n> Facts<'n> {
    /// The columns `names` with their `facts`, one for each.
    pub fn new(names: Vec<&'n str>, mut facts: Vec<ColumnFacts>) -> Facts<'n> {
        facts.resize(names.len(), ColumnFacts::default());
        Facts {
            names,
            facts,
            unique: Vec::new(),
            text_marks: TextMarks::default(),
        }
    }

    /// The columns `names` with the facts and the marks that `meta` holds of them, by
    /// position.
    pub fn held(names: Vec<&'n str>, meta: &TableMetadata) -> Facts<'n> {
        let facts = (0..names.len()).map(|i| meta.facts(i).cloned().unwrap_or_default());
        let facts = facts.collect();
        let unique = match meta.has_unique() {
            true => (0..names.len()).map(|i| meta.is_unique(i)).collect(),
            false => Vec::new(),
        };
        Facts {
            unique,
            ..Facts::new(names, facts)
        }
    }

    /// Marks the column at `i` as `unique`, or removes the mark.
    fn mark_unique(&mut self, i: usize, unique: bool) {
        if unique && self.unique.len() <= i {
            self.unique.resize(i + 1, false);
        }
        if let Some(mark) = self.unique.get_mut(i) {
            *mark = unique;
        }
    }

    /// The names of the columns, in order.
    pub fn names(&self) -> &[&'n str] {
        &self.names
    }

    /// Gives the columns `columns`, each its name, the unit of its expression, and
    /// whether the expression reads a sensitive column, new cells: each replaces the
    /// column of its name, or follows the others. Its unit is its one text, it is
    /// sensitive where its expression or the column that it replaces is, and a column
    /// that `declared` holds has no fact. A column `of` one of them loses `of`, and a
    /// column that is replaced its mark `unique`.
    pub fn set_cells<'u>(
        &mut self,
        columns: impl IntoIterator<Item = (&'n str, Option<&'u str>, bool)>,
        declared: &[ColumnDef],
    ) {
        let types = NameIndex::new(declared.len());
        let held = self.names.len();
        let index = NameIndex::new(held);
        let mut changed = HashSet::new();
        for (name, unit, sensitive) in columns {
            let at = index.find(name, |i| self.names[i]).first();
            let mut facts = ColumnFacts::default();
            if types
                .find(name, |j| declared[j].name.as_str())
                .first()
                .is_none()
            {
                facts.unit = unit.map(str::to_string);
                facts.sensitive = sensitive || at.is_some_and(|i| self.facts[i].sensitive);
            }
            match at {
                Some(i) => {
                    self.facts[i] = facts;
                    self.mark_unique(i, false);
                }
                None => {
                    self.names.push(name);
                    self.facts.push(facts);
                }
            }
            changed.insert(name);
        }
        for f in &mut self.facts {
            if f.of.as_deref().is_some_and(|of| changed.contains(of)) {
                f.of = None;
            }
        }
    }

    /// Gives each of `columns`, a name and whether its cells become texts, the
    /// storage of another type: it keeps its facts, and `of`, which a column of
    /// texts alone has, only where its cells are texts. It loses the mark `unique`.
    pub fn convert<'c>(&mut self, columns: impl IntoIterator<Item = (&'c str, bool)>) {
        let columns: Vec<_> = columns.into_iter().collect();
        let asked = columns.iter().map(|c| c.0);
        let at = places(self.names.len(), |i| self.names[i], asked);
        for (i, (_, text)) in at.into_iter().zip(columns) {
            let Some(i) = i else {
                continue;
            };
            if !text {
                self.facts[i].of = None;
            }
            self.mark_unique(i, false);
        }
    }

    /// The refusal of the first of `columns`, the columns that a call states
    /// facts of, that is no column (`unknown_column`), or that the table type
    /// `type_name`, with the columns `declared`, declares
    /// (`facts_of_declared`).
    pub fn columns_refusal<'c>(
        &self,
        columns: impl IntoIterator<Item = &'c str>,
        declared: &[ColumnDef],
        type_name: impl Display,
        s: &dyn Syntax,
    ) -> Option<Diagnostic> {
        self.columns_fault(columns, declared, type_name)
            .map(|f| f.diagnostic(s))
    }

    /// Why a call states no facts of the first of `columns` that it cannot, as
    /// [`Facts::columns_refusal()`] words it.
    pub(crate) fn columns_fault<'c>(
        &self,
        columns: impl IntoIterator<Item = &'c str>,
        declared: &[ColumnDef],
        type_name: impl Display,
    ) -> Option<StatementFault> {
        let index = NameIndex::new(self.names.len());
        let types = NameIndex::new(declared.len());
        columns.into_iter().find_map(|column| {
            if index.find(column, |i| self.names[i]).first().is_none() {
                let unknown = unknown_column(column, &self.names);
                return Some(StatementFault::Unknown(unknown));
            }
            types
                .find(column, |j| declared[j].name.as_str())
                .first()
                .map(|_| {
                    StatementFault::Refused(TableRefusal::FactsOfDeclared {
                        column: column.to_string(),
                        type_name: type_name.to_string(),
                    })
                })
        })
    }

    /// Gives each of `columns`, a name and its facts, those facts in place of
    /// its own, except that a sensitive column stays one, and that a column which
    /// holds the original texts of a sensitive one, among the columns of the table and
    /// those that `declared` holds, is one; a name that is no column changes nothing.
    pub fn replace(
        &mut self,
        columns: impl IntoIterator<Item = (impl AsRef<str>, ColumnFacts)>,
        declared: &[ColumnDef],
    ) {
        let columns: Vec<_> = columns.into_iter().collect();
        let asked = columns.iter().map(|c| c.0.as_ref());
        let at = places(self.names.len(), |i| self.names[i], asked);
        for (i, (_, facts)) in at.iter().zip(columns) {
            if let Some(i) = *i {
                let sensitive = self.facts[i].sensitive || facts.sensitive;
                self.facts[i] = ColumnFacts { sensitive, ..facts };
            }
        }
        self.mark_texts(at.into_iter().flatten(), declared);
    }

    /// Applies `statements`, in their order; a statement of a name that is no
    /// column, which [`Facts::columns_refusal`] refuses, changes nothing. A column
    /// that the call states to hold the original texts of a sensitive column, among
    /// the columns of the table and those that `declared` holds, is sensitive, unless
    /// the call states its mark too. A mark that the call gives a column extends to the
    /// column of its original texts in the same way; one that the call removes stays on
    /// the column of the texts ([`Facts::text_marks()`]).
    pub fn state(&mut self, statements: &[Statement], declared: &[ColumnDef]) {
        let index = NameIndex::new(self.names.len());
        let mut texts = Vec::new();
        let mut marks = HashMap::new();
        for s in statements {
            if let Some(i) = index.find(&s.column, |i| self.names[i]).first() {
                s.fact.set(&mut self.facts[i], s.text.clone());
                match s.fact {
                    Fact::Of => texts.push(i),
                    Fact::Sensitive => _ = marks.insert(self.names[i], s.text.is_some()),
                    Fact::Unique => self.mark_unique(i, s.text.is_some()),
                    _ => {}
                }
            }
        }
        if !marks.is_empty() {
            for (name, facts) in self.names.iter().zip(&mut self.facts) {
                let Some(of) = facts.of.as_deref().filter(|_| !marks.contains_key(name)) else {
                    continue;
                };
                let pair = || (name.to_string(), of.to_string());
                match marks.get(of) {
                    Some(true) if !facts.sensitive => {
                        self.text_marks.marked.push(pair());
                        facts.sensitive = true;
                    }
                    Some(false) if facts.sensitive => self.text_marks.kept.push(pair()),
                    _ => {}
                }
            }
        }
        texts.retain(|&i| !marks.contains_key(self.names[i]));
        self.mark_texts(texts.into_iter(), declared);
    }

    /// The columns of original texts whose marks the statements decide without naming
    /// them.
    pub fn text_marks(&self) -> &TextMarks {
        &self.text_marks
    }

    /// Marks as sensitive each column at `at` that holds the original texts of a
    /// sensitive column.
    fn mark_texts(&mut self, at: impl Iterator<Item = usize>, declared: &[ColumnDef]) {
        let index = NameIndex::new(self.names.len());
        let types = NameIndex::new(declared.len());
        for i in at {
            let Some(of) = self.facts[i].of.as_deref() else {
                continue;
            };
            let typed = types.find(of, |j| declared[j].name.as_str()).first();
            let sensitive = match typed {
                Some(j) => declared[j].sensitive,
                None => (index.find(of, |k| self.names[k]).first())
                    .is_some_and(|k| self.facts[k].sensitive),
            };
            self.facts[i].sensitive |= sensitive;
        }
    }

    /// The refusal of the first column, in the table's order, with a fact that
    /// does not hold ([`ColumnFacts::fault`]), where `text` gives whether the
    /// cells of the column at a position are texts.
    pub fn refusal(&self, text: impl Fn(usize) -> bool, s: &dyn Syntax) -> Option<Diagnostic> {
        self.fault(text).map(|r| Diagnostic::refusal(&r, s))
    }

    /// The refusal of [`Facts::refusal()`] before a host's syntax words it.
    pub(crate) fn fault(&self, text: impl Fn(usize) -> bool) -> Option<TableRefusal> {
        let index = NameIndex::new(self.names.len());
        let column = |name: &str| {
            let i = index.find(name, |i| self.names[i]).first()?;
            Some(FactColumn {
                text: text(i),
                of: self.facts[i].of.as_deref(),
            })
        };
        self.names.iter().zip(&self.facts).find_map(|(name, f)| {
            Some(TableRefusal::Fact {
                column: name.to_string(),
                fault: f.fault(name, column)?,
            })
        })
    }

    /// The facts that differ from those of the table of the metadata `before`, whose
    /// columns are the first of the result: by column, in order.
    pub fn changes<'f>(&'f self, before: &'f TableMetadata) -> Vec<ChangedFact<'f>> {
        let columns = self.names.iter().zip(&self.facts).enumerate();
        columns
            .flat_map(|(i, (column, f))| {
                let mark = self.unique.get(i).is_some_and(|&u| u).then_some(MARKED);
                Fact::ALL.into_iter().filter_map(move |fact| {
                    let after = match fact {
                        Fact::Unique => mark,
                        _ => fact.of(f),
                    };
                    let before = fact.held(before, i);
                    (before != after).then_some(ChangedFact {
                        column,
                        fact,
                        before,
                        after,
                    })
                })
            })
            .collect()
    }

    /// The facts of each column, in order.
    pub fn into_facts(self) -> Vec<ColumnFacts> {
        self.facts
    }
}

/// The refusal of the first unit of `statements` that differs from the unit of
/// the expression of its column, where `computed` gives the columns that the
/// same call computes, each its name and the unit of its expression
/// (`unit_differs`). An expression without a unit takes the unit stated, and a
/// statement may remove the unit of an expression.
pub fn stated_unit_refusal<'c, 'u>(
    statements: &[Statement],
    computed: impl IntoIterator<Item = (&'c str, Option<&'u str>)>,
) -> Option<TableRefusal> {
    let units: Vec<(&str, Option<&str>)> = computed.into_iter().collect();
    let index = NameIndex::new(units.len());
    statements
        .iter()
        .filter(|s| s.fact == Fact::Unit)
        .find_map(|s| {
            let i = index.find(&s.column, |i| units[i].0).first()?;
            let (unit, stated) = differing_units(units[i].1, s.text.as_deref())?;
            Some(TableRefusal::UnitStated {
                column: s.column.clone(),
                unit: unit.to_string(),
                stated: stated.to_string(),
            })
        })
}

/// The refusal of the first of `asked`, the columns that a call names, such as
/// those whose types it states, that is none of `columns`, the names of the
/// table's columns (`unknown_column`).
pub fn unknown_column_refusal<'c, S: AsRef<str>>(
    asked: impl IntoIterator<Item = &'c str>,
    columns: &[S],
    s: &dyn Syntax,
) -> Option<Diagnostic> {
    let index = NameIndex::new(columns.len());
    asked
        .into_iter()
        .find(|name| index.find(name, |i| columns[i].as_ref()).first().is_none())
        .map(|name| Diagnostic::refusal(&unknown_column(name, columns), s))
}

/// The refusal of `name`, which is none of `columns`.
pub(crate) fn unknown_column<S: AsRef<str>>(name: &str, columns: &[S]) -> UnknownColumn {
    UnknownColumn {
        name: name.to_string(),
        columns: columns.iter().map(|n| n.as_ref().to_string()).collect(),
        received: Received {
            text: Some(name.to_string()),
            ..Received::of(Object::Text)
        },
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::diagnostic::Refusal;
    use crate::problem::RSyntax;

    fn unit(unit: &str) -> ColumnFacts {
        ColumnFacts {
            unit: Some(unit.into()),
            ..Default::default()
        }
    }

    fn states(column: &str, fact: Fact, text: Option<&str>) -> Statement {
        Statement {
            column: column.into(),
            fact,
            text: text.map(str::to_string),
        }
    }

    fn declared(name: &str) -> ColumnDef {
        crate::ir::json::test_support::from_value(
            serde_json::json!({"name": name, "type": {"kind": "double"}, "description": ""}),
            &crate::rules::NoLookup,
        )
        .expect("a column")
    }

    /// A table of `weight` in kg, `crp`, and `note`, the original texts of `crp`.
    fn lab() -> (Vec<&'static str>, Vec<ColumnFacts>) {
        let note = ColumnFacts {
            of: Some("crp".into()),
            ..Default::default()
        };
        (
            vec!["weight", "crp", "note"],
            vec![unit("kg"), ColumnFacts::default(), note],
        )
    }

    /// The refusals of a bind word the marks by their names.
    #[test]
    fn the_names_of_the_marks_are_those_that_a_bind_words() {
        for fact in Fact::ALL {
            let named = crate::diagnostic::tables::is_mark(fact.name());
            assert_eq!(named, fact.is_mark(), "{}", fact.name());
        }
    }

    #[test]
    fn new_cells_have_the_unit_of_their_expression_alone() {
        let (names, before) = lab();
        let mut f = Facts::new(names, before.clone());
        f.set_cells(
            [
                ("weight", None, false),
                ("crp", Some("mg/L"), false),
                ("bmi", None, false),
            ],
            &[],
        );
        assert_eq!(f.names(), ["weight", "crp", "note", "bmi"]);
        // The cells that `note` is of are other cells.
        let mut held = TableMetadata::builder(before.len());
        before.iter().for_each(|f| held.push(None, f.clone()));
        let held = held.finish();
        let changes: Vec<_> = f
            .changes(&held)
            .iter()
            .map(|c| (c.column, c.fact.name(), c.before, c.after))
            .collect();
        assert_eq!(
            changes,
            [
                ("weight", "unit", Some("kg"), None),
                ("crp", "unit", None, Some("mg/L")),
                ("note", "of", Some("crp"), None),
            ]
        );
    }

    #[test]
    fn a_conversion_to_another_kind_than_texts_drops_of() {
        let after = |text| {
            let (names, before) = lab();
            let mut f = Facts::new(names, before);
            f.convert([("weight", false), ("note", text), ("none", false)]);
            f.into_facts()
        };
        assert_eq!(after(true), lab().1);
        assert_eq!(after(false)[2], ColumnFacts::default());
        assert_eq!(after(false)[0], unit("kg"));
    }

    #[test]
    fn a_column_takes_the_facts_given_in_place_of_its_own() {
        let (names, before) = lab();
        let mut f = Facts::new(names, before.clone());
        f.replace([("none", unit("s")), ("weight", unit("g"))], &[]);
        let after = f.into_facts();
        assert_eq!((&after[0], &after[1..]), (&unit("g"), &before[1..]));
    }

    #[test]
    fn the_check_of_a_fact_looks_up_two_columns() {
        let asked = std::cell::Cell::new(0);
        let facts = lab().1[2].clone();
        let fault = facts.fault("note", |name| {
            asked.set(asked.get() + 1);
            let text = name == "note";
            Some(FactColumn { text, of: None })
        });
        assert_eq!((fault, asked.get()), (None, 2));
    }

    #[test]
    fn a_statement_applies_to_the_result() {
        let (names, before) = lab();
        let mut f = Facts::new(names, before.clone());
        f.set_cells([("weight", None, false), ("bmi", None, false)], &[]);
        f.state(
            &[
                states("weight", Fact::Unit, Some("mg")),
                states("bmi", Fact::Description, Some("Body mass index")),
                states("note", Fact::Of, None),
            ],
            &[],
        );
        assert!(f.refusal(|i| i == 2, &RSyntax).is_none());
        let after = f.into_facts();
        assert_eq!(after[0], unit("mg"));
        assert_eq!(after[2], ColumnFacts::default());
        assert_eq!(after[3].description.as_deref(), Some("Body mass index"));
    }

    /// The column `texts` stated to hold the original texts of `crp`, or of `dose`,
    /// which the type declares.
    #[test]
    fn a_column_of_the_texts_of_a_sensitive_column_is_sensitive() {
        let marks = |statements: &[Statement], declared: &[ColumnDef]| {
            let names = vec!["dose", "crp", "texts"];
            let held = [ColumnFacts::default(), ColumnFacts::SENSITIVE];
            let mut f = Facts::new(names, held.into());
            f.state(statements, declared);
            f.into_facts()[2].sensitive
        };
        let of = |of| states("texts", Fact::Of, Some(of));
        let mark = |column, on: bool| states(column, Fact::Sensitive, on.then_some(MARKED));
        let dose = declared("dose");
        assert!(marks(&[of("crp")], &[]));
        assert!(!marks(&[of("dose")], std::slice::from_ref(&dose)));
        let marked = ColumnDef::new(crate::ir::FieldDef {
            sensitive: true,
            ..(*dose).clone()
        });
        assert!(marks(&[of("dose")], &[marked]));
        // The marks that the same call states hold, whatever their order.
        assert!(!marks(&[of("crp"), mark("texts", false)], &[]));
        assert!(!marks(&[mark("texts", false), of("crp")], &[]));
        assert!(!marks(&[of("crp"), mark("crp", false)], &[]));
        assert!(marks(&[of("dose"), mark("dose", true)], &[]));
        // The facts that a read gives its columns, those of the texts first.
        let mut f = Facts::new(vec!["texts", "crp"], Vec::new());
        let texts = ColumnFacts {
            of: Some("crp".into()),
            ..Default::default()
        };
        let facts = [("texts", texts), ("crp", ColumnFacts::SENSITIVE)];
        f.replace(facts, &[]);
        assert!(f.into_facts().iter().all(|f| f.sensitive));
    }

    #[test]
    fn a_mark_extends_to_the_original_texts_of_its_column() {
        let state = |held: [bool; 2], statements: &[(&str, bool)]| {
            let facts = |sensitive, of: Option<&str>| ColumnFacts {
                sensitive,
                of: of.map(str::to_string),
                ..Default::default()
            };
            let held = vec![facts(held[0], None), facts(held[1], Some("crp"))];
            let mut f = Facts::new(vec!["crp", "crp.text"], held);
            let mark = |&(c, on): &(&str, bool)| states(c, Fact::Sensitive, on.then_some(MARKED));
            f.state(&statements.iter().map(mark).collect::<Vec<_>>(), &[]);
            let TextMarks { marked, kept } = f.text_marks().clone();
            let facts = f.into_facts();
            let marks = [facts[0].sensitive, facts[1].sensitive];
            (marks, marked.len(), kept.len())
        };
        let (crp, text) = ("crp", "crp.text");
        assert_eq!(state([false; 2], &[(crp, true)]), ([true, true], 1, 0));
        // The mark that the call states for the texts holds, and no message names it.
        let both = [(text, false), (crp, true)];
        assert_eq!(state([false; 2], &both), ([true, false], 0, 0));
        assert_eq!(state([true; 2], &[(crp, false)]), ([false, true], 0, 1));
        let both = [(crp, false), (text, false)];
        assert_eq!(state([true; 2], &both), ([false, false], 0, 0));
        assert_eq!(state([true; 2], &[(crp, true)]), ([true, true], 0, 0));
        assert_eq!(state([false; 2], &[(crp, false)]), ([false, false], 0, 0));
        assert_eq!(state([true, false], &[(text, true)]), ([true, true], 0, 0));
    }

    #[test]
    fn a_column_that_the_type_declares_holds_no_facts() {
        let types = [declared("dose")];
        let mut f = Facts::new(vec!["dose"], vec![ColumnFacts::default()]);
        f.set_cells(
            [("dose", Some("mg"), false), ("n", Some("1"), false)],
            &types,
        );
        let code = |columns: &[&str]| {
            f.columns_refusal(columns.iter().copied(), &types, "ns::Doses", &RSyntax)
                .map(|d| d.code)
        };
        assert_eq!(code(&["dose"]).as_deref(), Some("facts_of_declared"));
        assert_eq!(code(&["n", "m"]).as_deref(), Some("unknown_column"));
        assert_eq!(code(&["n"]), None);
        assert_eq!(f.into_facts(), [ColumnFacts::default(), unit("1")]);
    }

    #[test]
    fn the_first_name_that_is_no_column_is_refused() {
        let refused = |asked: &[&str]| {
            unknown_column_refusal(asked.iter().copied(), &["age", "sex"], &RSyntax)
        };
        assert!(refused(&[]).is_none());
        assert!(refused(&["sex", "age"]).is_none());
        let d = refused(&["sex", "agee", "zz"]).unwrap();
        assert_eq!(d.code, "unknown_column");
        assert_eq!(d.headline, "`agee` is not a column of the table.");
        let none: [&str; 0] = [];
        assert!(unknown_column_refusal(["age"], &none, &RSyntax).is_some());
    }

    #[test]
    fn a_fact_that_does_not_hold_is_refused() {
        let code = |s: Statement, text: usize| {
            let (names, before) = lab();
            let mut f = Facts::new(names, before);
            f.state(&[s], &[]);
            f.refusal(|i| i == text, &RSyntax).map(|d| d.code)
        };
        let of = |column, of| states(column, Fact::Of, Some(of));
        assert_eq!(
            code(states("crp", Fact::Unit, Some(" mg")), 2).as_deref(),
            Some("unit_blank")
        );
        assert_eq!(
            code(states("crp", Fact::Description, Some("")), 2).as_deref(),
            Some("description_blank")
        );
        // A column that holds no texts, and a chain that a statement closes
        // from its other end.
        assert_eq!(code(of("weight", "crp"), 2).as_deref(), Some("column_of"));
        assert_eq!(code(of("crp", "weight"), 1).as_deref(), Some("column_of"));
        assert_eq!(code(of("note", "weight"), 2), None);
    }

    #[test]
    fn a_unit_stated_against_the_expression_is_refused() {
        let refused = |stated: Option<&str>, unit: Option<&str>| {
            stated_unit_refusal(&[states("total", Fact::Unit, stated)], [("total", unit)])
        };
        let r = refused(Some("mg"), Some("kg")).expect("a refusal");
        assert_eq!(r.code(), "unit_differs");
        let text = Diagnostic::refusal(&r, &RSyntax).render(&RSyntax);
        assert_eq!(
            text,
            "The expression of `total` is in \"kg\", and `unit` states \"mg\". [unit_differs]\n    \
             Expected: the unit of the expression, \"kg\"\n    \
             Received: the unit \"mg\"\n  \
             Suggestion: multiply the expression by the number of \"mg\" in one \"kg\""
        );
        assert!(refused(Some("kg"), Some("kg")).is_none());
        assert!(refused(Some("mg"), None).is_none());
        assert!(refused(None, Some("kg")).is_none());
        assert!(
            stated_unit_refusal(
                &[states("weight", Fact::Unit, Some("mg"))],
                [("total", Some("kg"))]
            )
            .is_none()
        );
    }
}

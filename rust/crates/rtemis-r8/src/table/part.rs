//! What a call checks of the columns that it changes, and of a column that
//! takes a column that a table's type declares, beside their cells: the unit
//! of the column ([`units_refusal`]; a check that reports gives
//! [`crate::metadata::unit_problem`]) and whether it is sensitive
//! ([`sensitive_refusal`]), the rules and the columns that a check of
//! changed columns reads ([`scope`]), and the place of a violated rule among
//! the table's rules where the call checks the rules that read its columns alone
//! ([`number_rules`]). [`Part`] is the part of a result that a call changes, and
//! `check_part()` its check over any host's columns.

use std::fmt::Display;

use crate::access::Access;
use crate::diagnostic::call::{CallExpr, field_type};
use crate::diagnostic::tables::{TableRefusal, Taking};
use crate::diagnostic::{Diagnostic, Kind, Severity, Suggestion};
use crate::ir::{ColumnDef, RuleDef};
use crate::metadata::{TableMetadata, differing_units};
use crate::name_index::NameIndex;
use crate::problem::{Segment, pointer};
use crate::rules::{TypeLookup, rule_reads};
use crate::table::facts::suggest_unmarking;
use crate::validate::{Change, Options, RuleCache, ValueError, check_table_access};

/// The part of the result of a call that its check reads: the columns that an
/// assignment gives, that a rename gives a declared name, or whose types a
/// conversion changes; the rules that read them; and the columns that those
/// rules read. The other columns are valid and are not read.
#[derive(Debug, Clone, PartialEq)]
pub struct Part {
    /// The positions of the columns, in order: in the result of an assignment,
    /// and in the table that a call renames or converts.
    pub columns: Vec<usize>,
    /// The declarations against which their cells are checked: those of the
    /// table's type among them, and, after those, one for each given column of a
    /// type that the table's type does not declare, in the order of the given
    /// columns.
    pub declared: Vec<ColumnDef>,
    /// The rules of the table's type that the check reads.
    pub rules: Vec<RuleDef>,
    /// The metadata of the part's columns, in their order, with the table's own
    /// rules that the check reads as its own; `None` where it reads no own rule.
    /// A column that `declared` declares stores no type, a column of the table
    /// keeps its type, and a given column takes the type of its vector.
    pub meta: Option<TableMetadata>,
    /// The rows that the check reads, from 0, in increasing order and each
    /// once; `None` for every row. A write of cells
    /// ([`crate::table::assign::AssignCall::WriteCells`]) gives the rows that it
    /// writes where the value's identity is current and no column of `declared`
    /// is `unique`: the other rows satisfied the same declarations and rules, and
    /// every rule of a table reads one row (`rule_aggregate`, `rule_call`), so a
    /// unique column's distinct cells are the one constraint of the part that
    /// reads another row.
    pub rows: Option<Vec<u32>>,
    /// The place of each rule of `rules`, then of each own rule of `meta`, among
    /// the rules of the table's type and then its own rules.
    pub places: Vec<usize>,
    /// The columns that a write gives new cells and that the table marks `unique`,
    /// whose problems name the call that removes the mark ([`suggest_unmarking()`]).
    pub marked: Vec<String>,
}

impl Part {
    /// Whether the part holds nothing to check.
    pub fn is_empty(&self) -> bool {
        self.columns.is_empty() && self.places.is_empty()
    }

    /// Places the problems `errors` of a check of the part in the table: a cell
    /// at its row where the check read [`Part::rows`] alone, and a rule at its
    /// place among the table's rules. A repeated value of a column of
    /// [`Part::marked`] takes the call that removes the mark.
    pub fn place(&self, errors: &mut [ValueError]) {
        if let Some(rows) = &self.rows {
            number_rows(errors, rows, rows.len());
        }
        suggest_unmarking(errors, |name| self.marked.iter().any(|m| m == name));
        for e in errors {
            e.rule_index = e
                .rule_index
                .map(|i| self.places.get(i).copied().unwrap_or(i));
        }
    }
}

/// The refusal of the first of `columns`, each its name in the result and its
/// unit, whose unit differs from the one that the table type `type_name`, with
/// the columns `declared`, declares for that name. `taking` gives how the column
/// at a position of `columns` takes its declaration. `None` where every column
/// has the declared unit, or where either states none.
pub fn units_refusal<'n>(
    columns: impl IntoIterator<Item = (&'n str, Option<&'n str>)>,
    declared: &[ColumnDef],
    type_name: impl Display,
    taking: impl Fn(usize) -> Taking,
) -> Option<TableRefusal> {
    let index = NameIndex::new(declared.len());
    columns
        .into_iter()
        .enumerate()
        .find_map(|(i, (name, unit))| {
            unit?;
            let at = index.find(name, |j| declared[j].name.as_str()).first()?;
            let (held, stated) = differing_units(unit, declared[at].unit.as_deref())?;
            Some(TableRefusal::UnitDiffers {
                column: name.to_string(),
                taking: taking(i),
                unit: held.to_string(),
                declared: stated.to_string(),
                type_name: type_name.to_string(),
            })
        })
}

/// The refusal of the first of `columns`, each its name in the result and whether it is
/// sensitive, that is sensitive and takes a column that the table type `type_name`, with
/// the columns `declared`, declares without `sensitive`: the declaration decides what a
/// print of the table shows, so the table would show the cells. `taking` gives how the
/// column at a position of `columns` takes its declaration.
pub fn sensitive_refusal<'n>(
    columns: impl IntoIterator<Item = (&'n str, bool)>,
    declared: &[ColumnDef],
    type_name: impl Display,
    taking: impl Fn(usize) -> Taking,
) -> Option<TableRefusal> {
    let index = NameIndex::new(declared.len());
    let mut columns = columns.into_iter().enumerate().filter(|(_, (_, s))| *s);
    let (i, name, column) = columns.find_map(|(i, (name, _))| {
        let at = index.find(name, |j| declared[j].name.as_str()).first()?;
        (!declared[at].sensitive).then_some((i, name, &declared[at]))
    })?;
    Some(TableRefusal::SensitiveUndeclared {
        column: name.to_string(),
        ty: Box::new(column.ty.clone()),
        taking: taking(i),
        type_name: type_name.to_string(),
    })
}

/// The rules and the columns that a check of the changed columns of a table
/// reads ([`scope`]).
#[derive(Debug, PartialEq, Eq)]
pub struct Scope {
    /// The positions of the rules to check, in their order.
    pub rules: Vec<usize>,
    /// The positions of the columns to check, in their order.
    pub columns: Vec<usize>,
}

/// The scope of a check of the columns of a table, named `names`, of which
/// `changed` marks those whose cells or types change, against the table's
/// rules `rules`: each rule that reads a changed column, or every rule where
/// `every_rule`, and the changed columns with each column that a checked rule
/// reads. A checked rule that reads a name of no column takes every column, so
/// that its problem names the columns of the table. Each name is found through
/// an index, and each rule's names are read once.
pub fn scope(names: &[&str], changed: &[bool], rules: &[RuleDef], every_rule: bool) -> Scope {
    let index = NameIndex::new(names.len());
    let mut read = changed.to_vec();
    let mut checked = Vec::new();
    for (k, r) in rules.iter().enumerate() {
        let at: Vec<Option<usize>> = (rule_reads(r).iter())
            .map(|n| index.find(n, |j| names[j]).first())
            .collect();
        if every_rule || at.iter().any(|i| i.is_some_and(|i| changed[i])) {
            for i in at {
                match i {
                    Some(i) => read[i] = true,
                    None => read.fill(true),
                }
            }
            checked.push(k);
        }
    }
    Scope {
        rules: checked,
        columns: (0..names.len()).filter(|&i| read[i]).collect(),
    }
}

/// Gives each problem of a rule in `errors` the rule's place among the rules of
/// the table, those of its type `of_type` and then its own rules `own`, where
/// the check that found the problems evaluated the rules that `checked` admits
/// alone, in the same order, and numbered those.
pub fn number_rules(
    errors: &mut [ValueError],
    of_type: &[RuleDef],
    own: &[RuleDef],
    checked: &dyn Fn(&RuleDef) -> bool,
) {
    if errors.iter().all(|e| e.rule_index.is_none()) {
        return;
    }
    let at: Vec<usize> = of_type
        .iter()
        .chain(own)
        .enumerate()
        .filter(|(_, r)| checked(r))
        .map(|(i, _)| i)
        .collect();
    for e in errors {
        e.rule_index = e.rule_index.map(|i| at.get(i).copied().unwrap_or(i));
    }
}

/// The result of a check of a part that found no problem ([`check_part()`]),
/// which alone makes one, with the changes of storage that the declarations make
/// to the cells given.
#[derive(Debug)]
pub(crate) struct PartChecked(Vec<Change>);

impl PartChecked {
    /// The changes of storage.
    pub(crate) fn into_changes(self) -> Vec<Change> {
        self.0
    }
}

/// `(columns, part) -> checked part`: the check of the columns `v`, those of
/// `part` in its order with its metadata, at its rows alone where it names them,
/// against its declarations and its rules, in a table that admits columns that
/// `part` does not declare where `open`, with the conversions that `options`
/// asks for; or the problems, each at its place in the table ([`Part::place()`]).
pub(crate) fn check_part<'a, A: Access<'a>>(
    v: A,
    part: &Part,
    open: bool,
    lookup: &dyn TypeLookup,
    options: Options,
) -> Result<PartChecked, Vec<ValueError>> {
    let cache = &mut RuleCache::new();
    let found = check_table_access(v, &part.declared, open, &part.rules, lookup, cache, options);
    let mut errors = found.errors;
    if errors.is_empty() {
        return Ok(PartChecked(found.changes));
    }
    part.place(&mut errors);
    Err(errors)
}

/// Places the problems `errors` of a value checked alone at the rows of the
/// table that its cells write: the element `e` of a value of one cell for each
/// row of `at` is the row `at[e]`, and the one cell of a value of length
/// `len` 1 is the first row that it writes, `at[0]`. A problem without an
/// element, such as one of a value of another kind, keeps its path.
pub fn number_rows(errors: &mut [ValueError], at: &[u32], len: usize) {
    for e in errors {
        let row = e.segments.iter_mut().find_map(|s| match s {
            Segment::Element(i, _) => Some(i),
            _ => None,
        });
        if let Some(i) = row {
            let k = if len == 1 { 0 } else { *i as usize };
            if let Some(&r) = at.get(k) {
                *i = u64::from(r);
                e.path = pointer(&e.segments);
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::diagnostic::{Diagnostic, Refusal};
    use crate::metadata::unit_problem;
    use crate::problem::RSyntax;

    fn column(unit: Option<&str>) -> ColumnDef {
        let mut c =
            serde_json::json!({"name": "dose", "type": {"kind": "double"}, "description": ""});
        if let Some(u) = unit {
            c["unit"] = u.into();
        }
        crate::ir::json::test_support::from_value(c, &crate::rules::NoLookup).expect("a column")
    }

    fn renamed() -> Taking {
        Taking::Renamed {
            from: "weight".into(),
            declared: false,
        }
    }

    #[test]
    fn units_that_differ_are_refused_and_others_are_not() {
        let refused = |unit, declared| {
            let c = column(declared);
            let refused = units_refusal(
                [("dose", unit)],
                std::slice::from_ref(&c),
                "ns::Doses",
                |_| renamed(),
            );
            // A check reports what a call refuses.
            let reported = unit_problem(unit, &c).map(|e| e.code.to_string());
            assert_eq!(refused.as_ref().map(|r| r.code().to_string()), reported);
            reported
        };
        assert_eq!(
            refused(Some("kg"), Some("mg")).as_deref(),
            Some("unit_differs")
        );
        // Units are compared as texts, so a case or a spelling differs.
        assert_eq!(
            refused(Some("MG"), Some("mg")).as_deref(),
            Some("unit_differs")
        );
        assert_eq!(refused(Some("mg"), Some("mg")), None);
        assert_eq!(refused(None, Some("mg")), None);
        assert_eq!(refused(Some("kg"), None), None);
        assert_eq!(refused(None, None), None);
    }

    #[test]
    fn a_column_that_the_type_does_not_declare_keeps_its_unit() {
        let declared = [column(Some("mg"))];
        let columns = [("weight", Some("kg")), ("dose", Some("g"))];
        let refused = units_refusal(columns, &declared, "ns::Doses", |i| {
            assert_eq!(i, 1);
            Taking::Converted { declared: false }
        });
        assert_eq!(
            refused.map(|r| r.code().to_string()).as_deref(),
            Some("unit_differs")
        );
        assert!(
            units_refusal([("weight", Some("kg"))], &declared, "ns::Doses", |_| {
                renamed()
            })
            .is_none()
        );
    }

    #[test]
    fn a_check_names_the_column_and_both_units() {
        let e = unit_problem(Some("kg"), &column(Some("mg"))).expect("a problem");
        assert_eq!(e.path, "/dose");
        assert_eq!(
            e.message,
            "`/dose` must be in \"mg\", or have no unit; found a column in \"kg\"."
        );
    }

    #[test]
    fn the_refusal_names_both_units_and_the_ways_forward() {
        let text = |taking: Taking| {
            let declared = [column(Some("mg"))];
            let r = units_refusal([("dose", Some("kg"))], &declared, "ns::Doses", |_| {
                taking.clone()
            })
            .expect("a refusal");
            Diagnostic::refusal(&r, &RSyntax).render(&RSyntax)
        };
        assert_eq!(
            text(renamed()),
            "`weight` is in \"kg\", and `ns::Doses` declares `dose` in \"mg\". [unit_differs]\n    \
             Expected: a column in \"mg\", or a column without a unit\n    \
             Received: a column in \"kg\"\n  \
             Suggestion: r8set(x, values = calcs(dose = weight * factor)) gives `dose` in \"mg\", \
             where `factor` is the number of \"mg\" in one \"kg\";\n  \
             \x20           r8set(x, unit = c(\"weight\" = \"mg\")) corrects the unit of `weight`, \
             where its numbers are in \"mg\""
        );
    }

    #[test]
    fn the_ways_forward_fit_the_column_that_takes_the_declared_one() {
        let suggestions = |taking: Taking, declared: &str| {
            let mut c = column(Some("mg"));
            c.field.name = crate::name::Name::column(declared).expect("a name");
            let r = units_refusal([(declared, Some("kg"))], &[c], "ns::Doses", |_| {
                taking.clone()
            })
            .expect("a refusal");
            r.suggestions(&RSyntax)
                .iter()
                .map(|t| t.text(&RSyntax))
                .collect::<Vec<_>>()
        };
        // A column of the table's type has the unit of its declaration, which no
        // call sets.
        let from_declared = Taking::Renamed {
            from: "weight".into(),
            declared: true,
        };
        assert_eq!(suggestions(from_declared, "dose").len(), 1);
        // A column named as the subject of R8's functions keeps its name.
        assert!(
            suggestions(Taking::Converted { declared: false }, "x")[0]
                .contains("calcs(x = x * factor)")
        );
        // The type of the table converted states the unit, so the ways forward
        // start from its raven.
        assert_eq!(
            suggestions(Taking::Converted { declared: true }, "dose"),
            [
                "r8set(r8to_raven(x), values = calcs(dose = dose * factor), unit = c(\"dose\" = \"mg\")) \
                 gives `dose` in \"mg\", where `factor` is the number of \"mg\" in one \"kg\"",
                "r8set(r8to_raven(x), unit = c(\"dose\" = \"mg\")) corrects the unit of `dose`, \
                 where its numbers are in \"mg\"",
            ]
        );
        assert_eq!(
            suggestions(Taking::Computed, "dose"),
            ["multiply the expression by the number of \"mg\" in one \"kg\""]
        );
    }

    #[test]
    fn a_rule_has_its_place_among_the_rules_of_the_table() {
        let rule = |column: &str| -> RuleDef {
            serde_json::from_value(serde_json::json!({"invariant": {">": [{"val": [column]}, 0]}}))
                .expect("a rule")
        };
        let (of_type, own) = (
            [rule("a"), rule("b"), rule("c")],
            [rule("d"), rule("b"), rule("c")],
        );
        let problem = |i: Option<usize>| ValueError {
            code: "rule_violation",
            rule_index: i,
            ..Default::default()
        };
        // The check evaluated the rules that read `c`: the third of the type and
        // the third of the table's own, which it numbered 0 and 1.
        let mut errors = [problem(Some(0)), problem(None), problem(Some(1))];
        number_rules(&mut errors, &of_type, &own, &|r| {
            rule_reads(r).iter().any(|n| n == "c")
        });
        let places: Vec<Option<usize>> = errors.iter().map(|e| e.rule_index).collect();
        assert_eq!(places, [Some(2), None, Some(5)]);
    }

    #[test]
    fn a_check_of_changed_columns_reads_the_rules_that_read_them() {
        let rule = |a: &str, b: &str| -> RuleDef {
            serde_json::from_value(serde_json::json!(
                {"invariant": {"<": [{"val": [a]}, {"val": [b]}]}}
            ))
            .expect("a rule")
        };
        // 20 columns, past the names that an index scans.
        let names: Vec<String> = (0..20).map(|i| format!("c{i}")).collect();
        let names: Vec<&str> = names.iter().map(String::as_str).collect();
        let mut changed = vec![false; 20];
        changed[17] = true;
        let rules = [rule("c1", "c2"), rule("c3", "c17"), rule("c19", "c4")];
        let found = scope(&names, &changed, &rules, false);
        assert_eq!(
            found,
            Scope {
                rules: vec![1],
                columns: vec![3, 17]
            }
        );
        // Every rule where the call gives the rules.
        let found = scope(&names, &changed, &rules, true);
        assert_eq!(found.rules, [0, 1, 2]);
        assert_eq!(found.columns, [1, 2, 3, 4, 17, 19]);
        // A checked rule that reads a name of no column takes every column.
        let rules = [rule("c17", "x")];
        let found = scope(&names, &changed, &rules, false);
        assert_eq!(found.columns, (0..20).collect::<Vec<_>>());
        assert!(
            scope(&names, &[false; 20], &rules, false)
                .columns
                .is_empty()
        );
    }
}

/// Where the numbers of a computed column come from, which decides whether a
/// column of the other kind of number stores them.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub enum Numbers {
    /// The rows: `dose`, `dose / 2`, and `n()`, and an `if` with such a result.
    #[default]
    Data,
    /// Whole constants that mark no kind: R's `1`, and r8's and Python's `1` and
    /// `1.0`; also an `if` whose results are all such constants.
    Whole,
    /// One integer constant that marks its kind, R's `1L`.
    Integer(i32),
    /// Other constants, such as `1.5` and an `if` of R's `1L` and `0L`.
    Fixed,
}

impl Numbers {
    /// Where the numbers of `expr` come from. `marks_integers` states whether an
    /// integer constant of the host marks its kind, as R's `1L` does beside `1`.
    pub fn of(expr: &crate::ir::Logic, marks_integers: bool) -> Numbers {
        use crate::ir::{Logic, Operator};
        let all = |args: &mut dyn Iterator<Item = &Logic>| {
            args.map(|e| Numbers::of(e, marks_integers))
                .reduce(|a, b| match (a, b) {
                    (Numbers::Data, _) | (_, Numbers::Data) => Numbers::Data,
                    (Numbers::Whole, Numbers::Whole) => Numbers::Whole,
                    _ => Numbers::Fixed,
                })
                .unwrap_or_default()
        };
        match expr {
            // Each condition, then its result; the last operand is the result
            // where none holds.
            Logic::Call {
                op: Operator::If,
                args,
            } => {
                let results = args.iter().enumerate();
                let results = results.filter(|(i, _)| i % 2 == 1 || i + 1 == args.len());
                all(&mut results.map(|(_, e)| e))
            }
            _ if !expr.is_constant() => Numbers::Data,
            Logic::Null => Numbers::Whole,
            Logic::Integer(i) if marks_integers => Numbers::Integer(*i),
            Logic::Integer(_) => Numbers::Whole,
            Logic::Double(x) if x.get().fract() == 0.0 => Numbers::Whole,
            Logic::Call {
                op: Operator::Sub,
                args,
            } if args.len() == 1 => match Numbers::of(&args[0], marks_integers) {
                Numbers::Integer(i) => i.checked_neg().map_or(Numbers::Fixed, Numbers::Integer),
                other => other,
            },
            // Whole numbers give a whole number.
            Logic::Call {
                op:
                    Operator::Add
                    | Operator::Sub
                    | Operator::Mul
                    | Operator::FloorDiv
                    | Operator::FloorMod,
                args,
            } => all(&mut args.iter()),
            _ => Numbers::Fixed,
        }
    }
}

/// The type of the cells of a column that are not missing, for a column declared as the
/// option of a type; the type itself for another.
pub(crate) fn without_option(ty: &crate::ir::FieldType) -> &crate::ir::FieldType {
    ty.present()
}

/// The problem of a computed column named `name` of the type `computed` that
/// replaces a column of the type `held`, where the two differ in kind, such
/// as a double that replaces an integer: a replaced column keeps its type, and
/// an expression of another kind states its new type with `calc(type = )`.
/// The kind of a computed column is static, so `numbers`, where its numbers come
/// from, decides whether the column stores them, and their values do not: a
/// double column stores integers of the rows and constants that mark no kind, and
/// an integer column stores whole constants that mark no kind. A column whose type
/// states its levels stores each computed text as the level that it names, and the check
/// of its cells refuses another text; a column of any levels takes no text. The levels
/// of either type are withheld where the column is `sensitive`. `None` where the
/// kinds are the same or the column stores the numbers.
pub fn computed_type_problem(
    name: &str,
    held: &crate::ir::FieldType,
    computed: &crate::ir::FieldType,
    numbers: Numbers,
    sensitive: bool,
) -> Option<ValueError> {
    use crate::metadata::ColumnKind;
    let (a, b) = (ColumnKind::of(held), ColumnKind::of(computed));
    if a.is_none() || b.is_none() || a == b {
        return None;
    }
    let states_levels = matches!(without_option(held), crate::ir::FieldType::Factor { .. });
    match (a, b, numbers) {
        (Some(ColumnKind::Factor { .. }), Some(ColumnKind::Character), _) if states_levels => {
            return None;
        }
        (Some(ColumnKind::Double), Some(ColumnKind::Integer), Numbers::Data | Numbers::Whole)
        | (Some(ColumnKind::Integer), Some(ColumnKind::Double), Numbers::Whole) => return None,
        _ => {}
    }
    let kind = b.map_or("a value", ColumnKind::noun);
    // The types as a declaration writes them, without the missing cells that
    // every column of a raven admits.
    let plain = |t: &crate::ir::FieldType| t.split_missing().0.clone();
    let (held, computed) = (
        &plain(held),
        &match b {
            Some(ColumnKind::Double) => crate::ir::FieldType::Double(Default::default()),
            _ => plain(computed),
        },
    );
    Some(ValueError {
        code: "column_type_changed",
        path: format!("/{name}"),
        message: format!(
            "{}, the column's type",
            crate::ir::notation::column_notation(held, sensitive, &crate::problem::Neutral)
        ),
        segments: vec![crate::problem::Segment::Column(name.to_string())],
        problem: Some(crate::problem::Problem::ColumnType {
            held: Box::new(held.clone()),
            computed: Box::new(computed.clone()),
            integer: match (a, numbers) {
                (Some(ColumnKind::Double), Numbers::Integer(i)) => Some(i),
                _ => None,
            },
            sensitive,
        }),
        found: Some(crate::rules::Shown::Kind(format!(
            "{kind} computed by the expression"
        ))),
        ..Default::default()
    })
}

/// `(name, held, given, syntax) -> column_type_changed`: the refusal of the cells of the type
/// `given` that a call sets as the column `name` of the type `held`, which the table's type
/// does not declare. The suggestion is the argument `types` that gives the column their type;
/// it admits missing values where `given` does.
pub fn cells_type_problem(
    name: &str,
    held: &crate::ir::FieldType,
    given: &crate::ir::FieldType,
    s: &dyn crate::problem::Syntax,
) -> Diagnostic {
    let kind = |t: &crate::ir::FieldType| {
        crate::ir::notation::column_notation(t.split_missing().0, true, s)
    };
    let headline = format!(
        "{} must be {}, the type of its column, not {}.",
        s.name(name),
        kind(held),
        kind(given)
    );
    let code = "column_type_changed";
    let mut d = Diagnostic::new(code, Kind::Value, Severity::Error, headline);
    d.suggestions = field_type(given)
        .map(|ty| s.argument("types", &CallExpr::record([(name, ty)])))
        .map(|types| Suggestion::words(format!("to change the column's type, add `{types}`")))
        .into_iter()
        .collect();
    d
}

#[cfg(test)]
mod computed_type_tests {
    use super::*;
    use crate::ir::FieldType;

    #[test]
    fn a_double_computed_for_an_integer_column_is_a_problem() {
        let int = FieldType::Integer(Default::default());
        let dbl = FieldType::Double(Default::default());
        let p = computed_type_problem("age", &int, &dbl, Numbers::Data, false).expect("a problem");
        assert_eq!(p.code, "column_type_changed");
        assert!(computed_type_problem("age", &int, &int, Numbers::Data, false).is_none());
    }

    /// The refusal of cells of another type, and its suggestion, in the syntax of each host.
    #[test]
    fn cells_of_another_type_name_the_argument_that_gives_it() {
        use crate::problem::{PythonSyntax, RSyntax, Syntax};
        let double = FieldType::Double(Default::default());
        let missing = crate::ir::build::with_missing(double.clone(), true);
        let text = |given: &FieldType, s: &dyn Syntax| {
            cells_type_problem("bmi", &FieldType::Logical, given, s).render(s)
        };
        assert_eq!(
            text(&double, &PythonSyntax),
            "`bmi` must be logical, the type of its column, not double. [column_type_changed]\n  \
             Suggestion: to change the column's type, add `types={\"bmi\": r8.type_double()}`"
        );
        assert!(
            text(&missing, &RSyntax)
                .ends_with("add `types = list(bmi = type_double(allow_missing = TRUE))`")
        );
    }

    /// The suggestion for an integer constant that marks its kind writes it as a
    /// double.
    #[test]
    fn a_marked_integer_is_suggested_as_a_double() {
        use crate::ir::Logic;
        let (int, dbl) = (
            FieldType::Integer(Default::default()),
            FieldType::Double(Default::default()),
        );
        let fix = |i: i32| {
            let numbers = Numbers::of(&Logic::Integer(i), true);
            let p = computed_type_problem("dose", &dbl, &int, numbers, false).expect("a problem");
            crate::diagnostic::problems::Item::of(&p, &crate::problem::RSyntax)
                .fix
                .expect("a fix")
        };
        assert!(fix(1).contains("such as `calc(1)`"), "{}", fix(1));
        assert!(fix(-2).contains("such as `calc(-2)`"), "{}", fix(-2));
        assert_eq!(Numbers::of(&Logic::Integer(1), false), Numbers::Whole);
    }
}

/// Where the user's call states the types of a table's columns, which the
/// suggestion of [`with_stated_types()`] corrects.
pub enum Stated<'a> {
    /// The argument `types` of a call of this function with the table `x`,
    /// `R8::set`, `R8::set_types`, or `R8::to_raven`.
    Types(&'a str),
    /// The argument `type` of a call of `function` with the file `file`, which
    /// the user wrote as a table type; `ty` is that code with `allow_missing = TRUE` in
    /// the type of each column with a missing value.
    TableType {
        /// The function, `R8::read_table`.
        function: &'a str,
        /// The corrected code of the argument.
        ty: crate::diagnostic::call::CallExpr,
    },
    /// The argument of this name, whose code the host does not correct.
    Argument(&'a str),
    /// No argument of the call.
    Nowhere,
}

/// The problems `errors` of the columns whose types `types` the user's call
/// states at `at`, each missing value of such a column with the suggestion that
/// admits it, the type with the argument `allow_missing`. For [`Stated::Types`] it is the
/// user's call with the caller's own call of the type's constructor and the
/// argument, which the host gives (`stated`:
/// `r8set(x, types = list(k = type_factor(levels = lv, allow_missing = TRUE)))` in R)
/// where the column's element of `types` is such a call; else the type written
/// in full, `r8set(x, types = list(k = type_double(allow_missing = TRUE)))`, where it
/// holds at most [`crate::problem::SUGGESTED`] values
/// ([`crate::diagnostic::call::suggested`]). For [`Stated::TableType`] it is
/// the user's call with the corrected table type. Otherwise it is the action in
/// the words of the syntax `s`: "in `type`, give `k` the type
/// type_double(allow_missing = TRUE), which admits the missing values", or, without an
/// argument or for a longer type, "state the type of `k` with `allow_missing = TRUE`,
/// which admits the missing values".
pub fn with_stated_types(
    at: &Stated<'_>,
    errors: &[ValueError],
    types: &std::collections::HashMap<String, crate::ir::FieldType>,
    stated: &dyn Fn(&str) -> Option<crate::diagnostic::call::CallExpr>,
    s: &dyn crate::problem::Syntax,
) -> Vec<ValueError> {
    use crate::diagnostic::Suggestion;
    use crate::diagnostic::call::{call, field_type, logical, reference, suggested};
    let admitting = |name: &str| {
        let ty = match types.get(name)? {
            t if t.admits_missing() => return None,
            t => field_type(&crate::ir::build::with_missing(t.clone(), true)),
        };
        let words = |place: String| {
            Suggestion::words(format!(
                "{place}state the type of {} with `{}`, which admits the missing values",
                s.name(name),
                crate::diagnostic::messages::named_argument(s, "allow_missing", &logical(true))
            ))
        };
        let corrected = match at {
            Stated::Types(function) => {
                let list = call("base::list", &[(name, stated(name).or(ty)?)]);
                suggested(call(function, &[("x", reference("x")), ("types", list)]))
            }
            Stated::TableType { function, ty } => Some(call(
                function,
                &[("file", reference("file")), ("type", ty.clone())],
            )),
            Stated::Argument(a) => {
                return Some(match suggested(ty?) {
                    Some(ty) => Suggestion::words(format!(
                        "in {}, give {} the type {}, which admits the missing values",
                        s.name(a),
                        s.name(name),
                        s.call(&ty)
                    )),
                    None => words(format!("in {}, ", s.name(a))),
                });
            }
            Stated::Nowhere => None,
        };
        Some(match corrected {
            Some(c) => Suggestion::call(c, "admits the missing values"),
            None => words(String::new()),
        })
    };
    errors
        .iter()
        .map(|e| match e.segments.first() {
            Some(crate::problem::Segment::Column(name)) if e.code == "missing_value" => {
                ValueError {
                    suggestion: admitting(name).or_else(|| e.suggestion.clone()),
                    ..e.clone()
                }
            }
            _ => e.clone(),
        })
        .collect()
}

/// Withholds, in the problems `errors` of a write, the levels of each factor
/// column whose type `declared` does not name: neither the table's type nor the
/// call states them ([`ValueError::withhold_levels()`]). The host calls it where
/// it hides values.
pub fn withhold_own_levels(errors: &mut [ValueError], declared: &dyn Fn(&str) -> bool) {
    for e in errors {
        if matches!(e.segments.first(), Some(crate::problem::Segment::Column(k)) if !declared(k)) {
            e.withhold_levels();
        }
    }
}

#[cfg(test)]
mod set_types_tests {
    use super::*;
    use crate::ir::FieldType;
    use crate::problem::{RSyntax, Segment};

    #[test]
    fn a_missing_value_of_a_stated_type_suggests_the_argument_na() {
        let types = std::collections::HashMap::from([(
            "n".to_string(),
            FieldType::Double(Default::default()),
        )]);
        let e = ValueError {
            code: "missing_value",
            segments: vec![Segment::Column("n".to_string())],
            ..Default::default()
        };
        let out = with_stated_types(&Stated::Types("R8::set"), &[e], &types, &|_| None, &RSyntax);
        assert_eq!(
            out[0]
                .suggestion
                .as_ref()
                .map(|s| s.text(&RSyntax))
                .as_deref(),
            Some(
                "r8set(x, types = list(n = type_double(allow_missing = TRUE))) admits the missing values"
            )
        );
        // The call of `r8set_types()`, which sets the columns by `r8set()`.
        let out = with_stated_types(
            &Stated::Types("R8::set_types"),
            &out,
            &types,
            &|_| None,
            &RSyntax,
        );
        assert_eq!(
            out[0].suggestion.as_ref().unwrap().text(&RSyntax),
            "r8set_types(x, types = list(n = type_double(allow_missing = TRUE))) admits the missing values"
        );
        // A call that takes no argument `types`.
        let text = |at: Stated<'_>| {
            let out = with_stated_types(&at, &out, &types, &|_| None, &RSyntax);
            out[0].suggestion.as_ref().unwrap().text(&RSyntax)
        };
        assert_eq!(
            text(Stated::Nowhere),
            "state the type of `n` with `allow_missing = TRUE`, which admits the missing values"
        );
        assert_eq!(
            text(Stated::Argument("type")),
            "in `type`, give `n` the type type_double(allow_missing = TRUE), which admits the missing values"
        );
        assert_eq!(
            text(Stated::TableType {
                function: "R8::read_table",
                ty: crate::diagnostic::call::source("corrected"),
            }),
            "r8read_table(file, type = corrected) admits the missing values"
        );
    }

    /// The caller's own call of the type's constructor, with the argument
    /// `allow_missing`, is the type that the suggestion writes, whatever its length, and
    /// the caller's expression of `x` names the table; without such a call, a
    /// type of more than `SUGGESTED` values takes the action in words.
    #[test]
    fn the_caller_s_call_of_the_type_takes_the_argument_na() {
        use crate::diagnostic::call::{source, variable};
        use crate::problem::Syntax;
        let types = std::collections::HashMap::from([(
            "site".to_string(),
            FieldType::Factor {
                levels: (1..=200).map(|i| format!("L{i:03}").into()).collect(),
                ordered: false,
            },
        )]);
        let e = ValueError {
            code: "missing_value",
            segments: vec![Segment::Column("site".to_string())],
            ..Default::default()
        };
        let stated = |n: &str| {
            (n == "site").then(|| source("type_factor(levels = lv, allow_missing = TRUE)"))
        };
        let out = with_stated_types(&Stated::Types("R8::set"), &[e], &types, &stated, &RSyntax);
        let call = out[0].suggestion.as_ref().unwrap().call.clone().unwrap();
        assert_eq!(
            RSyntax.call(&call.with_arguments(&|n| (n == "x").then(|| variable("dat")))),
            "r8set(dat, types = list(site = type_factor(levels = lv, allow_missing = TRUE)))"
        );
        let out = with_stated_types(&Stated::Types("R8::set"), &out, &types, &|_| None, &RSyntax);
        assert_eq!(
            out[0].suggestion.as_ref().unwrap().text(&RSyntax),
            "state the type of `site` with `allow_missing = TRUE`, which admits the missing values"
        );
    }

    /// The suggestion's call names its table `x`, so that the caller's
    /// expression of `x` takes its place, and the call is written in each
    /// syntax.
    #[test]
    fn the_suggestion_is_written_in_each_syntax() {
        use crate::diagnostic::call::variable;
        use crate::problem::{Neutral, Syntax};
        let types = std::collections::HashMap::from([(
            "site".to_string(),
            FieldType::Character(Default::default()),
        )]);
        let e = ValueError {
            code: "missing_value",
            segments: vec![Segment::Column("site".to_string())],
            ..Default::default()
        };
        let out = with_stated_types(&Stated::Types("R8::set"), &[e], &types, &|_| None, &RSyntax);
        let call = out[0].suggestion.as_ref().unwrap().call.clone().unwrap();
        let call = call.with_arguments(&|n| (n == "x").then(|| variable("my table")));
        assert_eq!(
            RSyntax.call(&call),
            "r8set(`my table`, types = list(site = type_character(allow_missing = TRUE)))"
        );
        assert_eq!(
            Neutral.call(&call),
            "set(`my table`, types = list(site = character(allow_missing = true)))"
        );
    }

    /// A suggestion holds the whole call of a factor of 49 levels, which holds
    /// 50 values with its argument `allow_missing`, and a factor of 50 takes the action in words, so that no suggestion grows
    /// with the levels.
    #[test]
    fn a_type_of_more_than_suggested_values_is_stated_in_words() {
        let suggestion = |n: usize| {
            let levels = (1..=n).map(|i| format!("L{i:02}").into()).collect();
            let types = std::collections::HashMap::from([(
                "site".to_string(),
                FieldType::Factor {
                    levels,
                    ordered: false,
                },
            )]);
            let e = ValueError {
                code: "missing_value",
                segments: vec![Segment::Column("site".to_string())],
                ..Default::default()
            };
            let out =
                with_stated_types(&Stated::Types("R8::set"), &[e], &types, &|_| None, &RSyntax);
            out[0].suggestion.as_ref().unwrap().text(&RSyntax)
        };
        let full = suggestion(crate::problem::SUGGESTED - 1);
        assert!(full.starts_with("r8set(x, types = list(site = type_factor(levels = c(\"L01\", "));
        assert!(
            full.ends_with("\"L49\"), allow_missing = TRUE))) admits the missing values"),
            "{full}"
        );
        assert_eq!(
            suggestion(crate::problem::SUGGESTED),
            "state the type of `site` with `allow_missing = TRUE`, which admits the missing values"
        );
    }

    #[test]
    fn number_rows_places_a_lone_values_problems_at_the_rows_it_writes() {
        use crate::problem::Held;
        let at_element = |i: u64| ValueError {
            code: "not_integer",
            segments: vec![
                Segment::Field("a".into()),
                Segment::Element(i, Held::Unboxed),
            ],
            ..Default::default()
        };
        let mut errors = vec![
            at_element(1),
            ValueError {
                code: "not_a_level",
                path: "/a".into(),
                segments: vec![Segment::Field("a".into())],
                ..Default::default()
            },
        ];
        number_rows(&mut errors, &[4, 7, 9], 3);
        assert_eq!(errors[0].segments[1], Segment::Element(7, Held::Unboxed));
        assert_eq!(errors[0].path, pointer(&errors[0].segments));
        assert_eq!(errors[1].path, "/a");
        let mut one = vec![at_element(0)];
        number_rows(&mut one, &[5, 6], 1);
        assert_eq!(one[0].segments[1], Segment::Element(5, Held::Unboxed));
    }
}

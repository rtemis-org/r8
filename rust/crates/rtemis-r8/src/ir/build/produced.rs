//! What a step of a typed workflow gives, as the declaration alone states it:
//! its type, whether it may be absent, and the columns of a table.
//!
//! A call gives the declared return type of its function, or what the rule of
//! the result of one of R8's own verbs ([`ResultRule`]) computes from the
//! arguments. A fact that the declaration does not decide is unknown, and an
//! unknown fact refuses nothing: the run decides it.

use std::borrow::Cow;
use std::cell::{LazyCell, RefCell};
use std::collections::{HashMap, HashSet};
use std::sync::Arc;

use crate::ir::dispatch::{RAVEN, TABLE};
use crate::ir::{
    Action, Argument, Branch, Callee, ColumnDef, Constant, FieldDef, FieldPath, FieldType, Literal,
    Logic, Output, ProgramResult, ReturnType, StepCall, StepValue, TableDef, TypeDef, WorkflowDef,
    written_table,
};
use crate::metadata::{ColumnKind, satisfies};
use crate::name::{Name, QualifiedName};
use crate::name_index::NameIndex;
use crate::rules::calc::Kind;
use crate::rules::declared_cell;
use crate::rules::each::{Column as Selectable, SelectItem, map_signature, select, select_items};
use crate::rules::{Cell, RowRule, RowScope, RuleError, TableNotRead, TypeLookup, rule_reads};

use super::body::generic_method;
use super::source_fit::{Unfit, no_flag, samples, unfit};

/// The rule of the result of one of R8's own functions and generics, stated
/// beside its declaration.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum ResultRule {
    /// The declared return type.
    Declared,
    /// The type and the columns of `x`.
    OfX,
    /// The columns of `x` that `columns` selects, in the type of `x` where
    /// they hold each required column, and in a raven otherwise.
    Selected,
    /// The columns of `x` that `columns` does not select, in a type as for
    /// [`ResultRule::Selected`].
    Dropped,
    /// Over a table, a raven of the keys `by` and a value of `f` for each other
    /// column; over a list or a vector, a sequence of the return type of `f`.
    Mapped,
    /// The type of `x`, whatever value it is, with its columns.
    SameAsX,
    /// The type that `type` states.
    OfType,
    /// The table that a file holds: a value of the table type that `type`
    /// names, and a raven where `type` is a type of columns or where the call
    /// reads no descriptor, which may state another table type.
    Read,
    /// The file that `file` names, and the declared return type where a run alone knows the
    /// name.
    Written,
    /// A raven of the columns of `x`.
    AsRaven,
}

/// The number of values that a step may have, one for each side of its
/// conditions, above which the facts of the step are unknown: the number
/// doubles with each `if` whose sides both read the step before it.
const MAX_SIDES: usize = 16;

/// What a step or a parameter gives.
#[derive(Debug, Clone, PartialEq, Default)]
pub struct Produced<'a> {
    /// The distinct values that it may have, one for each side of an `if`.
    pub sides: Vec<Side<'a>>,
    /// Whether a run may leave the step out.
    pub absent: bool,
}

/// One value that a step may have.
#[derive(Debug, Clone, PartialEq, Default)]
pub struct Side<'a> {
    /// Its type, `None` where the declaration does not decide it.
    pub ty: Option<FieldType>,
    /// Its columns, unknown for a value that is no table.
    pub columns: Columns<'a>,
    /// The results by name of a step of programs that gives several, which has
    /// no type as a whole.
    pub results: Option<&'a [(Name, Output)]>,
    /// Whether it is the value of a `sensitive` field, or lies in one.
    pub sensitive: bool,
}

/// The columns of a table: known where it has no others, open where it holds
/// at least those listed, and unknown where none is listed.
#[derive(Debug, Clone, PartialEq, Default)]
pub struct Columns<'a> {
    /// The steps that keep the columns of a table share its list, since a type
    /// may declare thousands.
    listed: Arc<List<'a>>,
    /// The table has no column that is not listed.
    known: bool,
}

/// A column that a table has, or may have where it is not `required`.
#[derive(Debug, Clone, PartialEq)]
struct Listed<'a> {
    name: Cow<'a, str>,
    /// Its type, its unit, and its other facts, `None` where they are unknown.
    field: Option<Cow<'a, FieldDef>>,
    required: bool,
}

/// The columns listed, found by their names.
#[derive(Debug, Default)]
struct List<'a> {
    items: Vec<Listed<'a>>,
    index: NameIndex,
}

impl PartialEq for List<'_> {
    fn eq(&self, other: &Self) -> bool {
        std::ptr::eq(self, other) || self.items == other.items
    }
}

/// Why a constant does not fit the columns of a table.
#[derive(Debug, Clone, PartialEq)]
pub(crate) enum Misfit {
    /// It names a column that the table does not have.
    Unknown { name: String, columns: Vec<String> },
    /// An expression over the columns, at the path below the constant.
    Expression { path: String, error: RuleError },
    /// The part `of` of a condition takes no value of the type of `source`, a value of the
    /// workflow.
    Source { source: FieldPath, of: Logic },
}

impl<'a> Columns<'a> {
    fn declared(columns: &'a [ColumnDef], open: bool) -> Columns<'a> {
        let listed = columns.iter().map(|c| Listed {
            name: Cow::Borrowed(c.field.name.as_str()),
            field: Some(Cow::Borrowed(&c.field)),
            required: c.required,
        });
        Columns::new(listed.collect(), !open)
    }

    fn new(items: Vec<Listed<'a>>, known: bool) -> Columns<'a> {
        let index = NameIndex::new(items.len());
        let listed = Arc::new(List { items, index });
        Columns { listed, known }
    }

    /// Each column with its type, where it is known, and whether every value
    /// has it.
    pub fn listed(&self) -> impl Iterator<Item = (&str, Option<&FieldType>, bool)> {
        (self.listed.items.iter()).map(|c| (&*c.name, c.field.as_ref().map(|f| &f.ty), c.required))
    }

    /// Whether the table has no other column.
    pub fn is_known(&self) -> bool {
        self.known
    }

    fn names(&self) -> impl Iterator<Item = &str> {
        self.listed.items.iter().map(|c| &*c.name)
    }

    #[inline]
    fn position(&self, name: &str) -> Option<usize> {
        let List { items, index } = &*self.listed;
        index.find(name, |i| &*items[i].name).first()
    }

    #[inline]
    fn find(&self, name: &str) -> Option<&Listed<'a>> {
        self.position(name).map(|i| &self.listed.items[i])
    }

    /// The columns `names` of the table, each of which a result has.
    fn named(&self, names: Vec<String>) -> Vec<Listed<'a>> {
        let asked = |n: String| {
            let position = self.position(&n);
            self.asked(n, position)
        };
        names.into_iter().map(asked).collect()
    }

    fn asked(&self, name: String, position: Option<usize>) -> Listed<'a> {
        Listed {
            name: Cow::Owned(name),
            field: position.and_then(|i| self.listed.items[i].field.clone()),
            required: true,
        }
    }

    /// [`Columns::named`] for a table of a declared type: the declared columns
    /// in declared order, and then the others, in the order of `names`. The list
    /// of such a table holds its declared columns in declared order, each with
    /// its field, so that the position of a column there is its place; a column
    /// that the type does not declare has no field.
    fn named_in_order(&self, names: Vec<String>) -> Vec<Listed<'a>> {
        let mut places: Vec<(usize, String)> = Vec::with_capacity(names.len());
        for n in names {
            let declared = (self.position(&n)).filter(|i| self.listed.items[*i].field.is_some());
            places.push((declared.unwrap_or(usize::MAX), n));
        }
        places.sort_by_key(|(i, _)| *i);
        (places.into_iter())
            .map(|(i, n)| self.asked(n, (i != usize::MAX).then_some(i)))
            .collect()
    }

    /// The first of `names` that the table does not have.
    fn lacks<'n>(&self, names: impl IntoIterator<Item = &'n str>) -> Option<Misfit> {
        if !self.known {
            return None;
        }
        let name = names.into_iter().find(|n| self.find(n).is_none())?;
        Some(Misfit::Unknown {
            name: name.to_string(),
            columns: self.names().map(String::from).collect(),
        })
    }

    /// The names that the `each()` value `each` selects, or its error; `None`
    /// where a column or its type is unknown.
    fn selected(&self, each: &Logic) -> Option<Result<Vec<String>, Vec<RuleError>>> {
        Some(select(each, &self.selectable()?, &[]).map(|(names, _)| names))
    }

    /// The names that a list of names and `each()` values gives; `None` where
    /// an item is another constant or does not fit the table, and where a
    /// column or its type is unknown.
    fn selected_by_items(&self, list: &[(Option<Box<str>>, Constant)]) -> Option<Vec<String>> {
        let items: Option<Vec<SelectItem<'_>>> = (list.iter())
            .map(|(name, c)| match c {
                _ if name.is_some() => None,
                Constant::Each(e) => Some(SelectItem::Each(e)),
                Constant::Value { value, .. } => match texts(value)?[..] {
                    [name] => Some(SelectItem::Name(name)),
                    _ => None,
                },
                _ => None,
            })
            .collect();
        let selected = select_items(&items?, &self.selectable()?);
        selected.ok().map(|s| s.columns)
    }

    /// The columns as `each()` selects among them; `None` where one of them or
    /// its type is unknown.
    fn selectable(&self) -> Option<Vec<Selectable>> {
        if !self.known {
            return None;
        }
        (self.listed.items.iter())
            .map(|c| {
                let field = c.field.as_ref().filter(|_| c.required)?;
                Some(Selectable {
                    name: c.name.to_string(),
                    base_type: ColumnKind::of(&field.ty).map(ColumnKind::base_type),
                })
            })
            .collect()
    }

    /// Why the constant `c`, which names columns of the table, does not fit
    /// it: a text or texts, a `rule()`, an `each()`, or a list of these. The values of the
    /// workflow that a rule reads are those of `facts`.
    pub(crate) fn misfit(
        &self,
        c: &Constant,
        facts: &Facts<'_>,
        lookup: &dyn TypeLookup,
    ) -> Option<Misfit> {
        match c {
            Constant::Value { value, .. } => self.lacks(texts(value)?),
            Constant::Rule(rule) => {
                let reads = rule_reads(rule);
                if let Some(lacks) = self.lacks(reads.iter().map(String::as_str)) {
                    return Some(lacks);
                }
                let typed = |n: &String| self.find(n).is_some_and(|c| c.field.is_some());
                if !reads.iter().all(typed) {
                    return None;
                }
                let levels: Vec<Box<str>> = (reads.iter())
                    .filter_map(|n| match &self.find(n)?.field.as_ref()?.ty.present() {
                        FieldType::Factor { levels, .. } => levels.first().cloned(),
                        _ => None,
                    })
                    .collect();
                let mut given = Vec::new();
                for source in rule.invariant.sources() {
                    let mut all = Vec::new();
                    let skipping = rule.invariant.skipping_by(source);
                    for side in facts.source(source).sides {
                        // `Steps::read()` refuses it.
                        if skipping.is_some_and(|of| no_flag(&side, of).is_some()) {
                            return None;
                        }
                        // A value of an unknown type is checked at the run.
                        all.extend(samples(&side.ty?, &levels)?);
                    }
                    given.push((source, all));
                }
                let check = |l: &Logic| RowRule::filter(l, self, lookup).err().unwrap_or_default();
                let error = match unfit(&rule.invariant, &given, &check)? {
                    Unfit::Source { source, of } => return Some(Misfit::Source { source, of }),
                    Unfit::Expression(error) => error,
                };
                let path = format!("/rule{}", error.path);
                Some(Misfit::Expression { path, error })
            }
            Constant::Each(each) => {
                let error = self.selected(each)?.err()?.into_iter().next()?;
                let path = format!("/expr/each{}", error.path);
                Some(Misfit::Expression { path, error })
            }
            Constant::List(items) => {
                (items.iter()).find_map(|(_, c)| self.misfit(c, facts, lookup))
            }
            Constant::Calc(_) | Constant::Type(_) => None,
        }
    }
}

impl RowScope for Columns<'_> {
    fn column(&self, name: &str) -> Option<Result<(Cell, Option<String>), TableNotRead>> {
        let field = self.find(name)?.field.as_ref()?;
        Some(Ok(declared_cell(field)))
    }

    fn names(&self) -> Box<dyn Iterator<Item = &str> + '_> {
        Box::new(Columns::names(self))
    }
}

/// The texts of a constant that holds nothing else.
fn texts(value: &Literal) -> Option<Vec<&str>> {
    match value {
        Literal::Character(t) => Some(vec![t]),
        Literal::List(items) => (items.iter())
            .map(|t| match t {
                Literal::Character(t) => Some(&**t),
                _ => None,
            })
            .collect(),
        _ => None,
    }
}

/// The texts that an argument states as a constant.
fn constant_texts(a: &Argument) -> Option<Vec<String>> {
    let Argument::Constant(Constant::Value { value, .. }) = a else {
        return None;
    };
    Some(texts(value)?.into_iter().map(String::from).collect())
}

/// The type through `option()`: that of the value that a call takes.
pub(super) fn present(ty: &FieldType) -> &FieldType {
    match ty {
        FieldType::Option { inner } | FieldType::AllowMissing { inner } => present(inner),
        ty => ty,
    }
}

fn r8_type(name: &str) -> QualifiedName {
    QualifiedName::parse(name).expect("a qualified name")
}

/// What `x` of a map is, by its type.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum MapOver {
    Table,
    Items,
    Unknown,
}

impl<'a> Side<'a> {
    /// The declaration of its type, for a value of a declared table type.
    fn table(&self, lookup: &'a dyn TypeLookup) -> Option<&'a TableDef> {
        table_def(present(self.ty.as_ref()?), lookup)
    }

    /// The type of a table made from this one: its own where `keeps` admits
    /// each column that the type requires, and `or` otherwise; any table where
    /// its type is not known.
    fn kept(
        &self,
        lookup: &'a dyn TypeLookup,
        keeps: &dyn Fn(&str) -> bool,
        or: FieldType,
    ) -> Option<FieldType> {
        Some(match (&self.ty, self.table(lookup)) {
            (Some(ty), Some(def)) if satisfies(def, keeps) => present(ty).clone(),
            (_, Some(_)) => or,
            (_, None) => any_table(),
        })
    }

    pub(crate) fn mapped_over(&self, lookup: &'a dyn TypeLookup) -> MapOver {
        use FieldType as T;
        match self.ty.as_ref().map(present) {
            Some(t) if *t == any_table() || self.table(lookup).is_some() => MapOver::Table,
            None | Some(T::Dyn { .. } | T::SemiStructured | T::HostClass { .. }) => {
                MapOver::Unknown
            }
            Some(_) => MapOver::Items,
        }
    }
}

fn table_def<'a>(ty: &FieldType, lookup: &'a dyn TypeLookup) -> Option<&'a TableDef> {
    match ty {
        FieldType::Named { name } => match lookup.find(name)? {
            TypeDef::Table(t) => Some(t),
            _ => None,
        },
        _ => None,
    }
}

fn any_table() -> FieldType {
    FieldType::Dyn {
        r#trait: r8_type(TABLE),
    }
}

fn raven() -> FieldType {
    FieldType::Named {
        name: r8_type(RAVEN),
    }
}

/// The parameters and the steps of a workflow with what each gives, filled in
/// the order of the lines, since a step reads those before it alone.
pub(crate) struct Facts<'a> {
    lookup: &'a dyn TypeLookup,
    known: Vec<(&'a str, Produced<'a>)>,
    /// The columns of each table type met, which its values share.
    types: RefCell<HashMap<*const TableDef, Columns<'a>>>,
}

impl<'a> Facts<'a> {
    /// The facts of the parameters of `def`.
    pub(crate) fn of_params(def: &'a WorkflowDef, lookup: &'a dyn TypeLookup) -> Facts<'a> {
        let mut facts = Facts {
            lookup,
            known: Vec::new(),
            types: RefCell::default(),
        };
        for p in &def.params {
            let side = p.ty().map_or_else(Side::default, |t| facts.side(t));
            let sides = vec![side];
            let absent = false;
            facts.known.push((p.name(), Produced { sides, absent }));
        }
        facts
    }

    /// A value of the type `ty`.
    fn side(&self, ty: &FieldType) -> Side<'a> {
        let columns = table_def(present(ty), self.lookup).map(|t| {
            let mut types = self.types.borrow_mut();
            let columns = types.entry(std::ptr::from_ref(t));
            columns
                .or_insert_with(|| Columns::declared(&t.columns, t.open))
                .clone()
        });
        Side {
            ty: Some(ty.clone()),
            columns: columns.unwrap_or_default(),
            results: None,
            sensitive: false,
        }
    }

    /// Adds what the step `name` of the value `value` gives.
    pub(crate) fn add(&mut self, name: &'a str, value: &'a StepValue) {
        let mut all = match value {
            StepValue::Always(a) => Produced {
                sides: self.action(a),
                absent: false,
            },
            StepValue::If {
                then, otherwise, ..
            } => {
                let mut all = Produced {
                    sides: Vec::new(),
                    absent: otherwise.is_none(),
                };
                for side in std::iter::once(then).chain(otherwise) {
                    let given = self.branch(side);
                    all.sides.extend(given.sides);
                    all.absent |= given.absent;
                }
                all
            }
        };
        let mut sides: Vec<Side<'a>> = Vec::new();
        for side in all.sides {
            if !sides.contains(&side) {
                sides.push(side);
            }
        }
        if sides.len() > MAX_SIDES {
            sides = vec![Side::default()];
        }
        all.sides = sides;
        self.known.push((name, all));
    }

    /// What the side `branch` of a condition gives.
    pub(crate) fn branch(&self, branch: &'a Branch) -> Produced<'a> {
        match branch {
            Branch::Action(a) => Produced {
                sides: self.action(a),
                absent: false,
            },
            Branch::Earlier(p) => self.source(p),
        }
    }

    /// The names of the fields or the columns of the value `of`, where none is
    /// `name`; `None` where one is, and where its type does not decide it: an open
    /// table, a value of a subtype, and one of an enum may have others.
    pub(crate) fn without(&self, of: &Side<'a>, name: &str) -> Option<Vec<String>> {
        let ty = present(of.ty.as_ref()?);
        if of.columns.is_known() {
            let missing = of.columns.find(name).is_none();
            return missing.then(|| of.columns.names().map(String::from).collect());
        }
        let fields = match ty {
            FieldType::Named { name } => match self.lookup.find(name)? {
                TypeDef::Struct(s) => &s.fields[..],
                _ => return None,
            },
            t if t.is_scalar() => &[],
            _ => return None,
        };
        let names = || fields.iter().map(|f| f.name.as_str());
        (names().all(|n| n != name)).then(|| names().map(String::from).collect())
    }

    /// What the parameter or the step that `path` names gives, or the field of
    /// it.
    pub(crate) fn source(&self, path: &FieldPath) -> Produced<'a> {
        let Some((_, of)) = self.known.iter().find(|(n, _)| *n == path.first()) else {
            return Produced {
                sides: vec![Side::default()],
                absent: false,
            };
        };
        let mut out = of.clone();
        for name in &path.names()[1..] {
            for side in &mut out.sides {
                *side = self.member(side, name);
            }
        }
        out
    }

    /// The field, the column, or the result `name` of a value.
    fn member(&self, of: &Side<'a>, name: &str) -> Side<'a> {
        if let Some(outputs) = of.results {
            let output = outputs.iter().find(|(label, _)| label.as_str() == name);
            return output.map_or_else(Side::default, |(_, o)| self.side(&o.ty));
        }
        if let Some(c) = of.columns.find(name) {
            return c.field.as_ref().map_or_else(Side::default, |f| Side {
                ty: Some(sequence(f.ty.clone())),
                ..Side::default()
            });
        }
        let def = match of.ty.as_ref().map(present) {
            Some(FieldType::Named { name } | FieldType::Subtype { of: name }) => {
                self.lookup.find(name)
            }
            _ => None,
        };
        let field = match def {
            Some(TypeDef::Struct(s)) => s.fields.iter().find(|f| f.name.as_str() == name),
            _ => None,
        };
        field.map_or_else(Side::default, |f| Side {
            sensitive: of.sensitive || f.sensitive,
            ..self.side(&f.ty)
        })
    }

    fn action(&self, action: &'a Action) -> Vec<Side<'a>> {
        match action {
            Action::Question(q) => vec![self.side(&q.ty)],
            Action::Call(c) => self.call(c),
            Action::Program(p) => vec![match &p.result {
                ProgramResult::Written(o) | ProgramResult::Printed(o) => self.side(&o.ty),
                ProgramResult::Several(outputs) => Side {
                    results: Some(outputs),
                    ..Side::default()
                },
            }],
        }
    }

    fn call(&self, c: &'a StepCall) -> Vec<Side<'a>> {
        let own = crate::registry::result_rule(c.callee.qualified_name());
        let of_x = |f: &dyn Fn(&Side<'a>) -> Side<'a>| -> Vec<Side<'a>> {
            self.argument(c, "x").iter().map(f).collect()
        };
        match (&c.callee, own) {
            (Callee::Struct(q) | Callee::Variant(q, _), _) => {
                let ty = FieldType::Named { name: q.clone() };
                vec![self.side(&ty)]
            }
            (_, ResultRule::OfX) => of_x(&|x| Side {
                ty: x.kept(self.lookup, &|_| true, raven()),
                columns: x.columns.clone(),
                results: None,
                sensitive: x.sensitive,
            }),
            (_, ResultRule::Selected) => of_x(&|x| self.selected(x, c, false)),
            (_, ResultRule::Dropped) => of_x(&|x| self.selected(x, c, true)),
            (_, ResultRule::Mapped) => of_x(&|x| self.mapped(x, c)),
            (_, ResultRule::SameAsX) => of_x(&|x| Side {
                ty: x.ty.as_ref().map(|t| present(t).clone()),
                columns: x.columns.clone(),
                results: None,
                sensitive: x.sensitive,
            }),
            (_, ResultRule::OfType) => vec![match given(c, "type") {
                Some(Argument::Constant(Constant::Type(t))) => self.side(t),
                _ => Side::default(),
            }],
            (_, ResultRule::Read) => vec![match given(c, "type") {
                Some(Argument::Constant(Constant::Type(t))) => match table_def(t, self.lookup) {
                    Some(_) => self.side(t),
                    None => self.side(&raven()),
                },
                None if is_false(given(c, "descriptor")) => self.side(&raven()),
                _ => self.side(&any_table()),
            }],
            (_, ResultRule::AsRaven) => of_x(&|x| {
                // `types` states other types of columns, and `rownames_to` adds
                // a column.
                let same = ["types", "rownames_to"]
                    .iter()
                    .all(|p| given(c, p).is_none());
                let columns = if same {
                    x.columns.clone()
                } else {
                    Columns::default()
                };
                Side {
                    ty: Some(raven()),
                    columns,
                    results: None,
                    sensitive: false,
                }
            }),
            (Callee::Function(q), ResultRule::Declared | ResultRule::Written) => {
                if let Some(o) = written(c).filter(|_| own == ResultRule::Written) {
                    return vec![self.side(&o.ty)];
                }
                let f = self.lookup.function_of(q);
                self.returned(c, f.and_then(|f| f.return_type.as_ref()), None)
            }
            (Callee::Generic(q), ResultRule::Declared | ResultRule::Written) => {
                let m = generic_method(q, self.lookup);
                let on = m.and_then(|m| m.params.iter().find(|p| p.is_dispatch()));
                let returns = m.and_then(|m| m.return_type.as_ref());
                self.returned(c, returns, on.map(|p| p.name()))
            }
        }
    }

    /// The declared return type; for `Self`, the type of the argument of the
    /// parameter `on`.
    fn returned(
        &self,
        c: &'a StepCall,
        returns: Option<&'a ReturnType>,
        on: Option<&str>,
    ) -> Vec<Side<'a>> {
        match (returns, on) {
            (Some(ReturnType::Type(t)), _) => vec![self.side(t)],
            (Some(ReturnType::SelfType(_)), Some(on)) => (self.argument(c, on).into_iter())
                .map(|s| (s.ty).map_or_else(Side::default, |t| self.side(&t)))
                .collect(),
            _ => vec![Side::default()],
        }
    }

    /// The values that the argument `param` of `c` may have.
    pub(crate) fn argument(&self, c: &StepCall, param: &str) -> Vec<Side<'a>> {
        match given(c, param) {
            Some(Argument::Source(p)) => self.source(p).sides,
            _ => vec![Side::default()],
        }
    }

    /// The columns of `x` that the argument `columns` of `c` selects, or, where
    /// `drops` holds, the others.
    fn selected(&self, x: &Side<'a>, c: &StepCall, drops: bool) -> Side<'a> {
        let names = match given(c, "columns") {
            Some(Argument::Constant(Constant::Each(e))) => {
                x.columns.selected(e).and_then(Result::ok)
            }
            Some(Argument::Constant(Constant::List(items))) => x.columns.selected_by_items(items),
            a => a.and_then(constant_texts),
        };
        let Some(names) = names else {
            // The columns are known at the run: a type that requires a column
            // may or may not be kept.
            return Side {
                ty: x.kept(self.lookup, &|_| false, any_table()),
                ..Side::default()
            };
        };
        // Only a required column and a drop read the set.
        let set = LazyCell::new(|| names.iter().map(String::as_str).collect::<HashSet<&str>>());
        let ty = x.kept(self.lookup, &|n| set.contains(n) != drops, raven());
        let columns = if drops {
            let all = x.columns.listed.items.iter();
            let left = all.filter(|c| !set.contains(&*c.name)).cloned();
            Columns::new(left.collect(), x.columns.known)
        } else {
            // A table that keeps its type has the declared columns in declared
            // order, and then the others, in the order asked.
            let keeps = x.table(self.lookup).is_some() && ty.as_ref() == x.ty.as_ref().map(present);
            let named = if keeps {
                x.columns.named_in_order(names)
            } else {
                x.columns.named(names)
            };
            Columns::new(named, true)
        };
        Side {
            ty,
            columns,
            results: None,
            sensitive: false,
        }
    }

    /// The map of `f` over `x`.
    fn mapped(&self, x: &Side<'a>, c: &StepCall) -> Side<'a> {
        let f = match given(c, "f") {
            Some(Argument::Function(q)) => self.lookup.function_of(q),
            _ => None,
        };
        let signature = map_signature(f).ok();
        match x.mapped_over(self.lookup) {
            MapOver::Unknown => Side::default(),
            MapOver::Items => match signature.map(|s| s.returns) {
                Some(ReturnType::Type(t)) => Side {
                    ty: Some(sequence((**t).clone())),
                    ..Side::default()
                },
                _ => Side::default(),
            },
            MapOver::Table => {
                let keys = match given(c, "by") {
                    None => Some(Vec::new()),
                    Some(a) => constant_texts(a),
                };
                let columns = keys.map_or_else(Columns::default, |keys| {
                    let mut out = x.columns.named(keys.clone());
                    let Some(kind) = signature.as_ref().map(|s| s.kind()) else {
                        // The names that a calc() value gives are its own.
                        return Columns::new(out, false);
                    };
                    // The zone of a date-time is the run's.
                    let ty = kind.filter(|k| *k != Kind::DateTime).map(Kind::column_type);
                    let keys: HashSet<&str> = keys.iter().map(String::as_str).collect();
                    let all = x.columns.listed.items.iter();
                    out.extend(all.filter(|c| !keys.contains(&*c.name)).map(|c| {
                        Listed {
                            name: c.name.clone(),
                            field: (ty.clone().zip(Name::new(&*c.name).ok()))
                                .map(|(ty, name)| Cow::Owned(FieldDef::new(name, ty))),
                            required: c.required,
                        }
                    }));
                    Columns::new(out, x.columns.known)
                });
                Side {
                    ty: Some(raven()),
                    columns,
                    results: None,
                    sensitive: false,
                }
            }
        }
    }
}

/// `(workflow, lookup) -> facts`: each step of `def` with what it gives, in the
/// order of the lines, for a runner of the corpus. `def` passes the check of its
/// steps against `lookup`.
pub fn step_facts<'a>(
    def: &'a WorkflowDef,
    lookup: &'a dyn TypeLookup,
) -> Vec<(&'a str, Produced<'a>)> {
    let mut facts = Facts::of_params(def, lookup);
    for s in &def.steps {
        facts.add(s.name.as_str(), &s.value);
    }
    facts.known.split_off(def.params.len())
}

/// The argument `param` of the call `c`.
pub(crate) fn given<'c>(c: &'c StepCall, param: &str) -> Option<&'c Argument> {
    c.args.iter().find(|(n, _)| &**n == param).map(|(_, a)| a)
}

/// The constant that the argument is.
fn literal(a: Option<&Argument>) -> Option<&Literal> {
    match a {
        Some(Argument::Constant(Constant::Value { value, .. })) => Some(value),
        _ => None,
    }
}

/// Whether the argument is the constant false.
fn is_false(a: Option<&Argument>) -> bool {
    literal(a) == Some(&Literal::Logical(false))
}

/// The file that the call `c` of `write_table()` writes, where its name is a constant.
fn written(c: &StepCall) -> Option<Output> {
    let string = |param| match literal(given(c, param)) {
        Some(Literal::Character(x)) => Some(&**x),
        _ => None,
    };
    let is_described = literal(given(c, "descriptor")) == Some(&Literal::Logical(true));
    written_table(string("file")?, string("format"), is_described)
}

/// A sequence of values of the type `element`, of any length.
fn sequence(element: FieldType) -> FieldType {
    FieldType::Vec {
        element: Box::new(element),
        min_length: None,
        max_length: None,
        unique: false,
    }
}

#[cfg(test)]
mod tests;

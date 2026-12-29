//! The steps of a workflow that call one of r8's functions of tables: what each reads, and its
//! computation over the core's tables.

use std::borrow::Cow;
use std::collections::HashSet;
use std::path::Path;
use std::sync::Arc;

use rtemis_r8::Error;
use rtemis_r8::canonical::{civil_datetime_text, date_text, datetime_text};
use rtemis_r8::compiled::Snapshot;
use rtemis_r8::diagnostic::tables::select_items_problem;
use rtemis_r8::ir::{
    Action, Argument, Callee, Constant, ConstantError, Double, FieldPath, FieldType, Literal,
    Logic, Output, ParamDef, StepCall, written_table,
};
use rtemis_r8::rules::ItemsMissing;
use rtemis_r8::rules::TypeLookup;
use rtemis_r8::rules::calc::selection_of_items;
use rtemis_r8::rules::each::SelectItem;
use rtemis_r8::table::owned::{ArrayValue, Notes, OwnedColumn, OwnedView, Settings, Table, Worded};
use rtemis_r8::value::Cell;
use rtemis_r8_io::write_table;

use crate::tables::{
    Entries, MadeTable, TABLE_FUNCTIONS, TableArguments, compute, constant_of_cell, read_cells,
    with_summaries, write_options,
};
use crate::values::{Given, Values};

/// The name of the function of tables that `callee` is; `None` for any other function.
pub(crate) fn table_function(callee: &Callee) -> Option<&'static str> {
    let (Callee::Function(q) | Callee::Generic(q)) = callee else {
        return None;
    };
    let is_own = q.namespace.as_str() == "R8";
    let mut all = TABLE_FUNCTIONS.into_iter().filter(|_| is_own);
    all.find(|f| *f == q.name.as_str())
}

/// The function whose step writes the table that it reads to a file, which the step gives.
pub(crate) const WRITE_TABLE: &str = "write_table";

/// Whether `call` is one of r8's own `write_table()`.
pub(crate) fn is_write(call: &StepCall) -> bool {
    matches!(&call.callee, Callee::Function(q)
        if q.namespace.as_str() == "R8" && q.name.as_str() == WRITE_TABLE)
}

/// `(call, values) -> file`: the file that `call`, one of `write_table()`, writes, by its name
/// in the folder of the step. `None` where the name is no constant, or holds a folder.
pub(crate) fn output_of(call: &StepCall, values: &Values) -> Option<Output> {
    let argument = |name: &str| {
        let (_, a) = call.args.iter().find(|(n, _)| **n == *name)?;
        match a {
            Argument::Constant(Constant::Value { value, .. }) => Some(value.clone()),
            Argument::Source(path) if name != "file" => match values.read(path).given {
                Given::One(cell) => Some(literal(&cell)),
                _ => None,
            },
            _ => None,
        }
    };
    let Some(Literal::Character(name)) = argument("file") else {
        return None;
    };
    let format = match argument("format") {
        Some(Literal::Character(f)) => Some(f),
        _ => None,
    };
    let is_described = argument("descriptor") == Some(Literal::Logical(true));
    written_table(&name, format.as_deref(), is_described)
}

/// `(call, values, declarations, path) -> messages`: writes the table that `call`, one of
/// `write_table()`, reads to the file `path`.
pub(crate) fn write_to(
    call: &StepCall,
    values: &Values,
    docs: &Snapshot,
    path: &Path,
) -> Result<Notes, Error> {
    let a = StepArguments::of(WRITE_TABLE, call, values, docs, &mut Vec::new())?;
    let notes = write_table(a.table("x"), path, &write_options(&a))?;
    Ok(match a.integer("verbosity") {
        Some(0) => Notes::default(),
        _ => notes,
    })
}

/// The parameters and the steps that the arguments of `call` read, each with the name of the
/// argument: its value, or those within its expression.
pub(crate) fn sources(call: &StepCall) -> impl Iterator<Item = (&str, &FieldPath)> {
    call.args.iter().flat_map(|(name, argument)| {
        let paths = match argument {
            Argument::Source(path) => vec![path],
            Argument::Constant(c) => c.sources(),
            _ => Vec::new(),
        };
        paths.into_iter().map(|path| (&**name, path))
    })
}

/// The value of a workflow that no expression holds: its path, and what it is in words, such
/// as `a missing value`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct NoConstant {
    /// The path.
    pub path: FieldPath,
    /// What it is.
    pub found: &'static str,
}

/// `(constant, values) -> constant`: `c` with the value of each parameter and each step that its
/// expressions read, each of which is known.
pub(crate) fn with_given<'c>(
    c: &'c Constant,
    values: &Values,
) -> Result<Cow<'c, Constant>, NoConstant> {
    if c.sources().is_empty() {
        return Ok(Cow::Borrowed(c));
    }
    let read = |path: &FieldPath| {
        let found = match values.read(path).given {
            Given::One(cell) => match constant_of(&cell) {
                Ok(l) => return Ok(l),
                Err(found) => found,
            },
            _ => Cell::Missing.noun(),
        };
        let path = path.clone();
        Err(NoConstant { path, found })
    };
    c.with_sources(&mut { read }).map(Cow::Owned)
}

/// The first value within an expression of `call` that no expression holds. A value that no
/// step has given yet is left out.
pub(crate) fn no_constant(call: &StepCall, values: &Values) -> Option<NoConstant> {
    call.args.iter().find_map(|(_, argument)| {
        let Argument::Constant(c) = argument else {
            return None;
        };
        let is_later = |p: &&FieldPath| matches!(values.read(p).given, Given::Later);
        match c.sources().iter().any(is_later) {
            true => None,
            false => with_given(c, values).err(),
        }
    })
}

/// The constant of an expression that holds the value `cell`, a date as its text, or what the
/// value is in words.
fn constant_of(cell: &Cell) -> Result<Logic, &'static str> {
    fn list(items: impl Iterator<Item = Cell>) -> Result<Logic, &'static str> {
        let items = items.map(|x| match constant_of(&x)? {
            Logic::Array(_) => Err("a list of lists"),
            x => Ok(x),
        });
        match items.collect::<Result<_, _>>() {
            Ok(items) => Ok(Logic::array(items)),
            Err("a missing value") => Err("a list with a missing value"),
            Err("`NaN`" | "`Inf`" | "`-Inf`") => Err("a list with a number that is not finite"),
            Err(_) => Err("a list of other values"),
        }
    }
    let string = |x: String| Ok(Logic::String(x.into()));
    match cell {
        Cell::Logical(x) => Ok(Logic::Bool(*x)),
        Cell::Integer(x) => Ok(Logic::Integer(*x)),
        Cell::Double(x) => match Double::constant(*x) {
            Ok(x) => Ok(Logic::Double(x)),
            Err(ConstantError::Nan) => Err("`NaN`"),
            Err(ConstantError::Infinite(true)) => Err("`Inf`"),
            Err(_) => Err("`-Inf`"),
        },
        Cell::Text(x) => Ok(Logic::String(x.as_ref().into())),
        Cell::Date(x) => string(date_text(i64::from(*x))),
        Cell::CivilDatetime(x) => string(civil_datetime_text(*x)),
        Cell::Datetime(x) => string(datetime_text(x.micros)),
        Cell::Column(x) if !matches!(**x, OwnedColumn::Factor(_)) => {
            list((0..x.len()).map(|i| Cell::item_of(x, i)))
        }
        Cell::List(x) => list(x.items().iter().cloned()),
        cell => Err(cell.noun()),
    }
}

/// The parameters and the steps that `action` reads, by their names.
pub(crate) fn action_reads(action: &Action) -> HashSet<String> {
    let of = |path: &FieldPath| path.first().to_string();
    match action {
        Action::Program(p) => p.sources().into_iter().map(|(.., path)| of(path)).collect(),
        Action::Call(call) => sources(call).map(|(_, path)| of(path)).collect(),
        Action::Question(q) => q.show.iter().map(of).collect(),
    }
}

/// The first parameter or step without a value that `call` gives a parameter which must have
/// one. Any other argument without a value counts as left out.
pub(crate) fn absent_source<'c>(
    call: &'c StepCall,
    values: &Values,
    docs: &Snapshot,
) -> Option<&'c FieldPath> {
    let params = parameters(call, docs);
    let is_value = |name: &str| {
        let of = |(n, a): &(Box<str>, Argument)| **n == *name && matches!(a, Argument::Source(_));
        call.args.iter().any(of)
    };
    let is_absent = |(name, path): &(&str, &FieldPath)| {
        let p = params.iter().find(|p| p.name() == *name);
        let is_optional =
            is_value(name) && matches!(p, Some(ParamDef::Full(d)) if d.default.is_some());
        !is_optional && matches!(values.read(path).given, Given::Absent | Given::Several(_))
    };
    sources(call).find(is_absent).map(|(_, path)| path)
}

/// The declared parameters of the function that `call` calls.
pub(crate) fn parameters<'d>(call: &StepCall, docs: &'d Snapshot) -> &'d [ParamDef] {
    let name = call.callee.qualified_name();
    let found = match &call.callee {
        Callee::Generic(_) => (docs.trait_of(name))
            .and_then(|t| t.methods.first())
            .map(|m| &*m.params),
        _ => docs.function_of(name).map(|f| &*f.params),
    };
    found.unwrap_or_default()
}

/// `(call, values, declarations) -> (table, messages)`: the table that the function of `call`
/// gives, each of whose sources has a value or is absent.
pub(crate) fn table_of(call: &StepCall, values: &Values, docs: &Snapshot) -> MadeTable {
    let name = table_function(&call.callee).expect("a function that the plan takes");
    let mut items_missing = Vec::new();
    let a = StepArguments::of(name, call, values, docs, &mut items_missing)?;
    let made = match name {
        "read_table" => read_cells(a.string("file").expect("a file"), None, &a),
        name => compute(name, &a).expect("a function of tables"),
    };
    let (table, mut notes) = made?;
    if a.integer("verbosity") == Some(0) {
        return Ok((table, Notes::default()));
    }
    notes.items_missing.extend(items_missing);
    Ok((table, notes))
}

/// An argument as the functions of tables read it.
enum Read {
    Table(Arc<Table>),
    Literal(Literal),
    Condition(Logic),
    Entries(Vec<(Option<Box<str>>, Logic)>),
}

/// The arguments of a step's call, each with whether the call writes it.
struct StepArguments(Vec<(Box<str>, Read, bool)>);

impl StepArguments {
    fn of(
        function: &str,
        call: &StepCall,
        values: &Values,
        docs: &Snapshot,
        items_missing: &mut Vec<ItemsMissing>,
    ) -> Result<StepArguments, Error> {
        let params = parameters(call, docs);
        let mut out = StepArguments(Vec::with_capacity(params.len()));
        for p in params {
            let given = call.args.iter().find(|(n, _)| **n == *p.name());
            let read = match given.map(|(_, a)| a) {
                Some(Argument::Source(path)) => match values.read(path).given {
                    Given::One(cell) => Some(of_cell(&cell, p.ty())),
                    _ => None,
                },
                Some(Argument::Constant(c)) => {
                    let c = with_given(c, values).expect("a value that the check took");
                    Some(out.of_constant(function, p, &c, items_missing)?)
                }
                Some(Argument::Function(_) | Argument::Named(_)) => {
                    unreachable!("`{function}` calls no function")
                }
                None => None,
            };
            let is_written = read.is_some();
            let default = || match p {
                ParamDef::Full(d) => d.default.as_deref().filter(|l| **l != Literal::Null),
                _ => None,
            };
            if let Some(read) = read.or_else(|| Some(Read::Literal(default()?.clone()))) {
                out.0.push((p.name().into(), read, is_written));
            }
        }
        Ok(out)
    }

    /// The constant `c` of the parameter `p`, whose table is read before it.
    fn of_constant(
        &self,
        function: &str,
        p: &ParamDef,
        c: &Constant,
        items_missing: &mut Vec<ItemsMissing>,
    ) -> Result<Read, Error> {
        let mut computed = |l: &Logic| with_values(l, items_missing);
        Ok(match c {
            Constant::Value { value, .. } => match value {
                Literal::Map(entries) | Literal::Record(entries) => {
                    let entry = |(n, x): &(Box<str>, Literal)| Some((Some(n.clone()), logic(x)?));
                    Read::Entries(entries.iter().filter_map(entry).collect())
                }
                value => Read::Literal(as_list(value.clone(), p.ty())),
            },
            Constant::Rule(r) => Read::Condition(computed(&r.invariant)?),
            Constant::Calc(c) => Read::Entries(vec![(None, computed(&c.expr)?)]),
            Constant::Each(_) => {
                self.selected(function, std::slice::from_ref(&(None, c.clone())))?
            }
            Constant::List(items) if items.iter().any(|(_, c)| matches!(c, Constant::Each(_))) => {
                self.selected(function, items)?
            }
            Constant::List(items) => {
                let mut entries = Vec::with_capacity(items.len());
                for (name, item) in items {
                    let x = match item {
                        Constant::Calc(c) => Some(computed(&c.expr)?),
                        Constant::Value { value, .. } => logic(value),
                        _ => None,
                    };
                    entries.extend(x.map(|x| (name.clone(), x)));
                }
                Read::Entries(entries)
            }
            Constant::Type(_) => unreachable!("`{function}` takes no type"),
        })
    }

    /// The names of the columns that `items`, names and calls of `each()`, select in the table.
    fn selected(
        &self,
        function: &str,
        items: &[(Option<Box<str>>, Constant)],
    ) -> Result<Read, Error> {
        enum Item {
            Name(Box<str>),
            Each(Logic),
        }
        fn names(x: &Literal, out: &mut Vec<Item>) {
            match x {
                Literal::Character(n) => out.push(Item::Name(n.clone())),
                Literal::List(items) => items.iter().for_each(|x| names(x, out)),
                _ => {}
            }
        }
        fn of(items: &[Item]) -> Vec<SelectItem<'_>> {
            let mut out = Vec::with_capacity(items.len());
            for item in items {
                out.push(match item {
                    Item::Name(n) => SelectItem::Name(n),
                    Item::Each(e) => SelectItem::Each(e),
                });
            }
            out
        }
        let mut read = Vec::with_capacity(items.len());
        for (_, item) in items {
            match item {
                Constant::Each(e) => read.push(Item::Each(e.clone())),
                Constant::Value { value, .. } => names(value, &mut read),
                _ => {}
            }
        }
        let x = self.table("x");
        let found = selection_of_items(OwnedView::new(x), x.table_type().def(), &of(&read));
        match found.expect("a table of the core reads") {
            Ok((positions, _)) => {
                let name = |i: usize| Literal::Character(x.names().get(i).into());
                Ok(Read::Literal(Literal::List(
                    positions.into_iter().map(name).collect(),
                )))
            }
            Err(fault) => {
                let columns: Vec<_> = x.names().iter().map(ToString::to_string).collect();
                let word =
                    Worded::new(move |s| select_items_problem(&fault, &of(&read), &columns, s));
                Err(word.error(match function {
                    "drop" => "R8::drop",
                    "pairwise_cor" => "R8::pairwise_cor",
                    _ => "R8::select",
                }))
            }
        }
    }

    fn get(&self, name: &str) -> Option<&Read> {
        let found = self.0.iter().find(|(n, ..)| **n == *name);
        found.map(|(_, x, _)| x)
    }
}

impl TableArguments for StepArguments {
    fn table(&self, name: &str) -> &Table {
        match self.get(name) {
            Some(Read::Table(x)) => x,
            _ => unreachable!("`{name}` is a table"),
        }
    }

    fn is_written(&self, name: &str) -> bool {
        self.0.iter().any(|(n, _, is)| *is && **n == *name)
    }

    fn literal(&self, name: &str) -> Option<&Literal> {
        match self.get(name)? {
            Read::Literal(l) => Some(l),
            _ => None,
        }
    }

    fn condition(&self, name: &str) -> Option<(&Logic, Option<&str>)> {
        match self.get(name)? {
            Read::Condition(l) => Some((l, None)),
            _ => None,
        }
    }

    fn entries(&self, name: &str) -> &Entries {
        match self.get(name) {
            Some(Read::Entries(items)) => items,
            _ => &[],
        }
    }
}

/// `l` with the value of each summary of an array in its place.
fn with_values(l: &Logic, items_missing: &mut Vec<ItemsMissing>) -> Result<Logic, Error> {
    with_summaries(l.clone(), &mut |l| {
        let (made, missing) = ArrayValue::calculate(l, &[], &Settings::default())?;
        items_missing.extend(missing);
        Ok(match &made {
            ArrayValue::Single(x) => constant_of_cell(x, 0),
            ArrayValue::Array(_) => None,
        })
    })
}

/// The value `cell` of a parameter or of a step as an argument of the type `ty`: a file is its
/// path.
fn of_cell(cell: &Cell, ty: Option<&FieldType>) -> Read {
    match cell {
        Cell::Table(x) => Read::Table(x.clone()),
        cell => Read::Literal(as_list(literal(cell), ty)),
    }
}

/// One string that a list of them takes is the list of it.
fn as_list(l: Literal, ty: Option<&FieldType>) -> Literal {
    match (&l, ty) {
        (Literal::Character(_), Some(FieldType::Vec { .. })) => Literal::List([l].into()),
        _ => l,
    }
}

/// The constant of a cell of the types that a parameter of these functions takes.
pub(crate) fn literal(cell: &Cell) -> Literal {
    match cell {
        Cell::Logical(x) => Literal::Logical(*x),
        Cell::Integer(x) => Literal::Integer(*x),
        Cell::Double(x) => Double::constant(*x).map_or(Literal::Null, Literal::Double),
        Cell::Text(x) => Literal::Character(x.as_ref().into()),
        Cell::File(x) => Literal::Character(x.path().unwrap_or(&x.contents().basename).into()),
        Cell::Column(x) => Literal::List(
            (0..x.len())
                .map(|i| literal(&Cell::item_of(x, i)))
                .collect(),
        ),
        Cell::List(x) => Literal::List(x.items().iter().map(literal).collect()),
        _ => Literal::Null,
    }
}

/// The constant `l` in an expression; `None` for one that no expression holds.
fn logic(l: &Literal) -> Option<Logic> {
    Some(match l {
        Literal::Null => Logic::Null,
        Literal::Logical(x) => Logic::Bool(*x),
        Literal::Integer(x) => Logic::Integer(*x),
        Literal::Double(x) => Logic::Double(*x),
        Literal::Character(x) => Logic::String(x.as_ref().into()),
        Literal::List(items) => Logic::Array(items.iter().map(logic).collect::<Option<_>>()?),
        _ => return None,
    })
}

//! r8's functions of tables, by the name of a function and its arguments: each call of the
//! core's operation or of the reader of table files.
//!
//! A host gives the arguments of a call by [`TableArguments`], and the steps of a workflow give
//! theirs alike, so that a function does the same in both.

use std::borrow::Cow;

use rtemis_r8::Error;
use rtemis_r8::access::is_na_real;
use rtemis_r8::ir::{Double, FieldType, Literal, Logic, Operator};
use rtemis_r8::table::correlation::Coefficient;
use rtemis_r8::table::facts::{Fact, MARKED, Statement};
use rtemis_r8::table::join::{How, Join, MustMatch, Relationship};
use rtemis_r8::table::owned::{
    Assignment, ConvertOptions, Notes, OwnedColumn, Settings, Table, Values,
};
use rtemis_r8::table::reshape::pivot::Aggregate;
use rtemis_r8_io::arguments::InferTypes;
use rtemis_r8_io::format::Format;
use rtemis_r8_io::{Categoricals, Encoding, ReadTableOptions, WriteTableOptions, read_table};

/// What a function of tables gives.
pub type MadeTable = Result<(Table, Notes), Error>;

/// The functions of tables that a step of a workflow can call: those that give a table from
/// tables or from a file.
pub const TABLE_FUNCTIONS: [&str; 16] = [
    "deduplicate",
    "drop",
    "filter",
    "join",
    "nan_to_missing",
    "omit_missing",
    "pairwise_cor",
    "read_table",
    "rename",
    "rename_levels",
    "require_nonmissing",
    "select",
    "set",
    "set_levels",
    "sort",
    "summarize",
];

/// `arguments -> options`: how a call of `write_table()` writes its file.
pub fn write_options(a: &dyn TableArguments) -> WriteTableOptions {
    let mut options = WriteTableOptions::default()
        .descriptor(a.flag("descriptor"))
        .overwrite(a.flag("overwrite"));
    if let Some(f) = a.string("format").and_then(Format::from_name) {
        options = options.format(f);
    }
    match a.string("delimiter") {
        Some(d) => options.delimiter(d),
        None => options,
    }
}

/// The entries of an argument, each with its name where the call writes one.
pub type Entries = [(Option<Box<str>>, Logic)];

/// The arguments of a call of a function of tables, by the names of its parameters. The call
/// has checked each against its declaration, and one that it leaves out has its default.
pub trait TableArguments {
    /// The table of the parameter `name`.
    fn table(&self, name: &str) -> &Table;

    /// Whether the call writes the argument `name`, whose value is the default otherwise.
    fn is_written(&self, name: &str) -> bool;

    /// The constant of the parameter `name`; `None` where the call leaves it out.
    fn literal(&self, name: &str) -> Option<&Literal>;

    /// The condition of the parameter `name`, and its text in the call; `None` where the call
    /// leaves it out.
    fn condition(&self, name: &str) -> Option<(&Logic, Option<&str>)>;

    /// The entries of the parameter `name`, none where the call leaves it out.
    fn entries(&self, name: &str) -> &Entries;

    /// The type of each column that the parameter `name` states, none where the call leaves
    /// it out or its host reads no types.
    fn types(&self, _name: &str) -> &[(Box<str>, FieldType)] {
        &[]
    }

    /// Whether the parameter `name` is `true`.
    fn flag(&self, name: &str) -> bool {
        self.logical(name) == Some(true)
    }

    /// The logical of the parameter `name`; `None` where the call leaves it out.
    fn logical(&self, name: &str) -> Option<bool> {
        match self.literal(name) {
            Some(Literal::Logical(b)) => Some(*b),
            _ => None,
        }
    }

    /// The strings of the parameter `name`, none where the call leaves it out.
    fn strings(&self, name: &str) -> Vec<&str> {
        self.strings_given(name).unwrap_or_default()
    }

    /// The strings of the parameter `name`; `None` where the call leaves it out.
    fn strings_given(&self, name: &str) -> Option<Vec<&str>> {
        let Some(Literal::List(items)) = self.literal(name) else {
            return None;
        };
        let strings = items.iter().filter_map(|l| match l {
            Literal::Character(s) => Some(&**s),
            _ => None,
        });
        Some(strings.collect())
    }

    /// The string of the parameter `name`; `None` where the call leaves it out.
    fn string(&self, name: &str) -> Option<&str> {
        match self.literal(name) {
            Some(Literal::Character(s)) => Some(s),
            _ => None,
        }
    }

    /// The whole number of the parameter `name`, which its type has checked.
    fn integer(&self, name: &str) -> Option<i64> {
        match self.literal(name) {
            Some(Literal::Integer(i)) => Some(i64::from(*i)),
            Some(Literal::Double(x)) => Some(x.get() as i64),
            _ => None,
        }
    }
}

/// `(function, arguments) -> table`: the result of the function `name` of tables; `None` for
/// any other function, and for `read_table()`, whose file [`read_cells()`] takes.
pub fn compute(name: &str, a: &dyn TableArguments) -> Option<MadeTable> {
    let x = || a.table("x");
    Some(match name {
        "filter" => {
            let (rule, written) = a.condition("rule").expect("a condition");
            let made = x().filter(rule, &settings(a));
            made.map_err(|e| as_written(e, written))
        }
        "set" => set(x(), a),
        "sort" => x().sort(&a.strings("by"), &a.strings("descending"), &settings(a)),
        "summarize" => named(x(), a, "aggregates", "R8::summarize").and_then(|entries| {
            let entries: Vec<_> = (entries.iter())
                .map(|(name, expr)| Aggregate {
                    name,
                    expr,
                    ty: None,
                })
                .collect();
            x().summarize(&entries, &a.strings("by"), &settings(a))
        }),
        "deduplicate" => x().deduplicate(a.strings_given("by").as_deref(), &settings(a)),
        "pairwise_cor" => {
            let coefficient = a.string("coefficient").map(Coefficient::parse);
            x().pairwise_cor(
                &a.strings("columns"),
                coefficient.and_then(Result::ok).unwrap_or_default(),
                a.flag("skip_missing"),
                &settings(a),
            )
        }
        "select" => x().select(&a.strings("columns"), &settings(a)),
        "drop" => x().drop(&a.strings("columns"), &settings(a)),
        "rename" => x().rename(&a.strings("from"), &a.strings("to"), &settings(a)),
        "set_levels" => {
            let levels = a.strings_given("levels");
            let column = a.string("column").unwrap_or_default();
            x().set_levels(column, levels.as_deref(), &settings(a))
        }
        "nan_to_missing" => x().nan_to_missing(a.strings_given("columns").as_deref(), &settings(a)),
        "omit_missing" => x().omit_missing(a.strings_given("columns").as_deref(), &settings(a)),
        "require_nonmissing" => {
            x().require_nonmissing(a.strings_given("columns").as_deref(), &settings(a))
        }
        "rename_levels" => {
            let column = a.string("column").unwrap_or_default();
            x().rename_levels(column, &a.strings("from"), &a.strings("to"), &settings(a))
        }
        "join" => join(x(), a),
        _ => return None,
    })
}

/// `error` with the condition as the call wrote it.
pub fn as_written(error: Error, written: Option<&str>) -> Error {
    error.map_undecided(|e| e.written = written.map(str::to_string))
}

/// The join of `x` and the call's `y`. The declaration has checked each word.
fn join(x: &Table, a: &dyn TableArguments) -> MadeTable {
    let (by, by_y) = (a.strings_given("by"), a.strings_given("by_y"));
    let settings = settings(a);
    let mut call = Join::default();
    call.by = by.as_deref();
    call.by_y = by_y.as_deref();
    call.suffix_y = a.string("suffix_y");
    if let Some(how) = a.string("how").and_then(How::parse) {
        call = call.how(how);
    }
    if let Some(r) = a.string("relationship").and_then(Relationship::parse) {
        call = call.relationship(r);
    }
    if let Some(m) = a.string("must_match").and_then(MustMatch::parse) {
        call = call.must_match(m);
    }
    x.join(a.table("y"), &call, &settings)
}

/// The settings of a call: the threads that it names, and the built-in values.
pub fn settings(a: &dyn TableArguments) -> Settings {
    let mut settings = Settings::default();
    if let Some(n) = a.integer("n_threads") {
        settings.threads = usize::try_from(n).map_or(1, |n| n.max(1));
    }
    // At 0 the core counts no row for a message.
    match a.integer("verbosity") {
        Some(n) => settings.with_verbosity(u32::try_from(n).unwrap_or(0)),
        None => settings,
    }
}

/// `x` with the columns of the call's record, those of the table that the call converts to
/// a type, and the facts that it states.
fn set(x: &Table, a: &dyn TableArguments) -> MadeTable {
    let columns = named(x, a, "values", "R8::set")?;
    let computed = columns.iter().map(|(column, expr)| Assignment {
        column,
        values: Values::Expr(expr),
        ty: None,
    });
    let converted = a.types("types").iter().map(|(column, ty)| Assignment {
        column,
        values: Values::Held,
        ty: Some(ty),
    });
    let columns: Vec<_> = computed.chain(converted).collect();
    let options = ConvertOptions::default()
        .with_reorder_levels(a.flag("reorder_levels"))
        .with_convert_zones(a.flag("convert_zones"));
    let facts = [
        Fact::Unit,
        Fact::Description,
        Fact::Of,
        Fact::Sensitive,
        Fact::Unique,
    ];
    let statements = facts.into_iter().flat_map(|fact| {
        let entries = a.entries(fact.name()).iter();
        entries.filter_map(move |(column, text)| {
            Some(Statement {
                column: column.as_ref()?.to_string(),
                fact,
                text: match text {
                    Logic::String(text) => Some(text.to_string()),
                    Logic::Bool(true) => Some(MARKED.to_string()),
                    _ => None,
                },
            })
        })
    });
    let statements: Vec<_> = statements.collect();
    let by = a.strings("by");
    x.assign_with_options(&columns, &statements, &by, &options, &settings(a))
}

/// The calculations of the parameter `parameter`, each with the name that the call
/// writes or that the core gives it.
fn named<'a>(
    x: &Table,
    a: &'a dyn TableArguments,
    parameter: &str,
    function: &'static str,
) -> Result<Vec<(Cow<'a, str>, &'a Logic)>, Error> {
    let by = a.strings("by");
    let entries = a.entries(parameter).iter();
    let entries = entries.map(|(name, expr)| {
        let name = match name {
            Some(name) => Cow::Borrowed(&**name),
            None => Cow::Owned(x.calculation_name(expr, &by, function)?),
        };
        Ok((name, expr))
    });
    entries.collect()
}

/// `(path, descriptor's path, arguments) -> table`: the table of the file `path`: the one that
/// its descriptor describes, or a raven whose column types are those of its cells.
/// `descriptor` is the path that the call gives, where it names a file.
pub fn read_cells(path: &str, descriptor: Option<&str>, a: &dyn TableArguments) -> MadeTable {
    let options = ReadTableOptions::default();
    let options = match descriptor {
        Some(path) => options.descriptor_file(path),
        None => options.descriptor(!a.is_written("descriptor") || a.flag("descriptor")),
    };
    let options = cell_options(options, a);
    let options = match a.strings_given("columns") {
        Some(columns) => options.columns(columns),
        None => options,
    };
    let (options, written) = match a.condition("filter") {
        Some((rule, written)) => (options.filter(rule.clone()), written),
        None => (options, None),
    };
    read_table(path, None, &options, &settings(a)).map_err(|e| as_written(e, written))
}

/// `options` with those of the call that state how the file reads, but its descriptor.
pub fn cell_options(mut options: ReadTableOptions, a: &dyn TableArguments) -> ReadTableOptions {
    if let Some(f) = a.string("format").and_then(Format::from_name) {
        options = options.format(f);
    }
    if let Some(h) = a.logical("header") {
        options = options.header(h);
    }
    if let Some(d) = a.string("delimiter") {
        options = options.delimiter(d);
    }
    if let Some(e) = a.string("encoding").and_then(Encoding::from_name) {
        options = options.encoding(e);
    }
    // An option that the call writes is refused where a descriptor states the types.
    let infer = a
        .string("infer_types")
        .filter(|_| a.is_written("infer_types"));
    if let Some(i) = infer.and_then(InferTypes::from_name) {
        options = options.infer_types(i);
    }
    let most = |name| a.integer(name).map_or(0, |n| n as usize);
    options = options.categoricals(Categoricals::new(
        most("categorical_text_max_levels"),
        most("categorical_integer_max_levels"),
    ));
    // A read states the texts `NA` that it made missing where no call names them.
    if a.is_written("missing_strings") {
        options = options.missing_strings(a.strings("missing_strings"));
    }
    for (column, texts) in a.entries("missing_strings_in") {
        let (Some(column), Logic::Array(texts)) = (column, texts) else {
            continue;
        };
        let texts = texts.iter().filter_map(|t| match t {
            Logic::String(t) => Some(&**t),
            _ => None,
        });
        options = options.missing_strings_in(&**column, texts);
    }
    if a.is_written("missing_if_quoted") {
        options = options.missing_if_quoted(a.flag("missing_if_quoted"));
    }
    options = options.keep_text_in(a.strings_given("keep_text_in").unwrap_or_default());
    if let Some(z) = a.string("time_zone") {
        options = options.time_zone(z);
    }
    options
}

/// `(expression of a table, value of a summary) -> expression`: `l` with the value of each
/// summary of an array in its place, as `compute` gives it: `mean([1, 3])` in
/// `age - mean([1, 3])`. A summary of a column stays, and one for which `compute` gives `None`.
pub fn with_summaries<E>(
    l: Logic,
    compute: &mut dyn FnMut(&Logic) -> Result<Option<Logic>, E>,
) -> Result<Logic, E> {
    let Logic::Call { op, args } = l else {
        return Ok(l);
    };
    let args = args.into_vec().into_iter();
    let args = args.map(|x| with_summaries(x, compute));
    let l = Logic::Call {
        op,
        args: args.collect::<Result<_, _>>()?,
    };
    if !is_summary(op) || !has(&l, &|x| matches!(x, Logic::Array(_))) {
        return Ok(l);
    }
    // `each()` holds the names of columns in an array.
    let of_columns = |x: &Logic| {
        matches!(
            x,
            Logic::Path(_)
                | Logic::Call {
                    op: Operator::Each,
                    ..
                }
        )
    };
    if has(&l, &of_columns) {
        return Ok(l);
    }
    Ok(compute(&l)?.unwrap_or(l))
}

/// Whether `op` summarizes the cells of a column.
pub fn is_summary(op: Operator) -> bool {
    use Operator as O;
    matches!(
        op,
        O::Sum
            | O::Mean
            | O::Median
            | O::Sd
            | O::Variance
            | O::Quantile
            | O::NDistinct
            | O::NaCount
            | O::NNonmissing
            | O::First
            | O::Last
            | O::Min
            | O::Max
            | O::Cor
    )
}

/// Whether a part of `l` passes `test`.
fn has(l: &Logic, test: &dyn Fn(&Logic) -> bool) -> bool {
    test(l)
        || match l {
            Logic::Call { args, .. } => args.iter().any(|x| has(x, test)),
            Logic::Closure(c) => has(c.body(), test),
            _ => false,
        }
}

/// The constant of the cell `i` of `x`; `None` for one that no expression of constants gives:
/// a date, a date-time, a level of a factor, or a number that is not finite.
pub fn constant_of_cell(x: &OwnedColumn, i: usize) -> Option<Logic> {
    let integer = |x: i32| (x != i32::MIN).then_some(x);
    Some(match x {
        OwnedColumn::Logical(x) => {
            integer(x.cells()[i]).map_or(Logic::Null, |b| Logic::Bool(b != 0))
        }
        OwnedColumn::Integer(x) => integer(x[i]).map_or(Logic::Null, Logic::Integer),
        OwnedColumn::Double(x) if is_na_real(x[i]) => Logic::Null,
        OwnedColumn::Double(x) => Logic::Double(Double::constant(x[i]).ok()?),
        OwnedColumn::Character(x) => x.get(i).map_or(Logic::Null, |s| Logic::String(s.into())),
        _ => return None,
    })
}

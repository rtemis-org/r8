//! A call of one of r8's functions: its arguments matched to the parameters
//! that the core declares, and each read as its parameter takes it.
//!
//! The declaration gives the names, the order, the types, and the defaults.
//! The parameter decides what a bare name means: a value of the session for a
//! table, and a column in a condition or a calculation.

use std::sync::{Arc, LazyLock};

use rtemis_r8::Error;
use rtemis_r8::chart::ChartKind;
use rtemis_r8::diagnostic::call::CallExpr;
use rtemis_r8::diagnostic::problems::{Context, NoObjects, Site, record};
use rtemis_r8::diagnostic::relations::{Relation, Unmatched, unmatched_received};
use rtemis_r8::diagnostic::{Diagnostic, Object, Suggestion};
use rtemis_r8::ir::build::{self, integer};
use rtemis_r8::ir::type_text::{self, TypeFault};
use rtemis_r8::ir::{
    CharacterType, Double, FieldPath, FieldType, Literal, LiteralRef, Logic, Operator, Param,
    ParamDef, is_column_type,
};
use rtemis_r8::name::{
    Name, QualifiedName, is_identifier, is_one_edit, nearest, nearest_column, sharing_word,
};
use rtemis_r8::name_index::Found;
use rtemis_r8::registry::Registry;
use rtemis_r8::rules::calc::NotComputed;
use rtemis_r8::rules::each::repeated_entry;
use rtemis_r8::rules::{
    ExprPlace, NoColumnRead, ParseFault, RuleError, TypeLookup, call_with_function,
    conditional_rule, from_parsed,
};
use rtemis_r8::table::argument_missing;
use rtemis_r8::table::join::How;
use rtemis_r8::table::owned::{Assignment, OwnedColumn, Settings, TableError, Values};
use rtemis_r8::table::reshape::pivot::Aggregate;
use rtemis_r8::validate::{Options, RuleCache, check_argument_access};
use rtemis_r8_lang::{
    Call, Correction, SourceSpan, Statement, Value as Written, ValueKind, corrected,
};
use rtemis_r8_parser::{ParsedExpr, ParsedExprKind};
use rtemis_r8_run::tables::{Entries, TableArguments};

use crate::arrays::{arguments_of, expression_of, function_written};
use crate::assert::ASSERT;
use crate::calculation::{bare_names, over_rows, with_names, with_summaries};
use crate::complete::bare;
use crate::file_values::{self, DIRECTORY, FILE, makes_file};
use crate::files;
use crate::habits::{
    Habit, all_left_out, gathered, habit, is_descending, leaving, makes_table, starting,
};
use crate::help::first_example;
use crate::known::{FileRead, KnownFiles};
use crate::log::{FileUse, place_of};
use crate::output::message_text;
use crate::refusal::{self as refuse, Refusal};
use crate::remove::{REMOVE, example};
use crate::select::{a_pair_matched, with_each};
use crate::session::{Run, SYNTAX, Session};
use crate::tables;
use crate::value::{Table, Value, literal, type_of};
use crate::workflow::DeclaredWorkflow;
use crate::workflow::{FORMAT_SHELL, declared_type, is_of_program};

/// Whether `error` states nothing but a column that a table lacks. The columns of a file
/// are known before a run, and their types, which the first cells of a file can give, are
/// not.
fn is_of_names(error: &Diagnostic) -> bool {
    let lacks = |code: &str| {
        matches!(
            code,
            "unknown_column" | "join_key_unknown" | "rule_field" | "each_column"
        )
    };
    match &*error.code {
        "expression_problems" | "selection_problems" => {
            !error.problems.is_empty() && error.problems.iter().all(|p| lacks(&p.code))
        }
        code => lacks(code),
    }
}

/// Whether the names of the columns decide `error`, or their types, where the types are
/// known.
fn is_of_columns(error: &Diagnostic, are_types_known: bool) -> bool {
    is_of_names(error) || are_types_known && matches!(&*error.code, "chart_column_type")
}

/// States the column that `error` refuses as a name where `written`, the names at its
/// place, holds it without quotes.
pub(crate) fn name_received(error: &mut Diagnostic, written: &str) {
    let Some(received) = &mut error.received else {
        return;
    };
    let mut items = written.split(['[', ',', ']']).map(str::trim);
    if let (Object::Text, Some(name)) = (received.object, &mut received.text)
        && items.any(|w| w == name || w == bare(name))
    {
        *name = format!("the name `{name}`");
        received.object = Object::Other;
    }
}

/// The column that `error` suggests for the one at `at` of `text`, a name or a string,
/// as the text writes it.
fn near_column(error: &Diagnostic, a: &Arguments, at: SourceSpan, text: &str) -> Option<String> {
    let written = &text[at.start as usize..at.end as usize];
    let is_string = written.starts_with('"');
    let name = written.trim_matches(['"', '`']);
    let near = ["x", "y", "data"].iter().find_map(|table| {
        let Some(Given::Value(Value::Table(t))) = a.get(table) else {
            return None;
        };
        let near = nearest_column(name, t.names().iter())?;
        let is_told = |s: &Suggestion| s.text(SYNTAX).contains(&format!("`{near}`"));
        (is_of_names(error) && error.suggestions.iter().any(is_told)).then_some(near)
    })?;
    match is_string {
        true => Some(SYNTAX.string(near)),
        false => Some(bare(near)),
    }
}

/// The distributions of the columns of a call of `text`, whose arguments are `a`.
fn distribution(a: &Arguments, text: &str) -> tables::Made {
    // The print writes the table as the call does, where that is a name.
    let written = a
        .place("x")
        .map(|at| &text[at.start as usize..at.end as usize]);
    let is_name = |t: &&str| t.chars().all(|c| c.is_alphanumeric() || c == '_');
    let table = written.filter(is_name).unwrap_or("x");
    let columns = a.strings_given("columns");
    let settings = tables::settings(a);
    let made = (a.table("x")).distributions(columns.as_deref(), None, &settings)?;
    let value = Value::Distributions(Box::new(made), table.to_string());
    Ok((value, Default::default()))
}

/// The chart of the kind `kind` that the arguments `a` state.
fn chart(kind: ChartKind, a: &Arguments) -> tables::Made {
    let options = a.given.iter().filter_map(|(name, given, _)| match given {
        Given::Literal(l) => Some((&**name, l.clone())),
        _ => None,
    });
    let (made, notes) = a.table(DATA).draw(kind, &options.collect::<Vec<_>>())?;
    Ok((Value::Chart(made), notes))
}

/// The edit of `text` that puts the name at each of two places in the other, without the
/// brackets of a list of one, which not every argument takes.
fn exchanged(places: [Option<SourceSpan>; 2], text: &str) -> Option<Correction> {
    let [Some(one), Some(other)] = places else {
        return None;
    };
    let (first, second) = match one.start < other.start {
        true => (one, other),
        false => (other, one),
    };
    let part = |from: u32, to: u32| &text[from as usize..to as usize];
    let name = |at: SourceSpan| part(at.start, at.end).trim_matches(['[', ']', ' ']);
    let new: String = [name(second), part(first.end, second.start), name(first)]
        .into_iter()
        .collect();
    corrected(text, first.start as usize..second.end as usize, &new)
}

/// The example of the help of `function`, where it draws a chart.
fn chart_example(function: &str) -> Option<String> {
    ChartKind::of_function(function).and_then(|_| crate::help::example(function))
}

/// The columns of the table that `pairwise_cor()` gives, and the call that draws them.
const CORRELATIONS: [&str; 3] = ["column_x", "column_y", "correlation"];
const HEATMAP_OF_CORRELATIONS: &str =
    "draw_heatmap(column_x, column_y, correlation, symmetric = true)";

/// The call of `function` for a table with the columns `columns`, where they are those of the
/// correlations that a heatmap draws.
fn heatmap_of_correlations(function: &str, columns: &[String]) -> Option<&'static str> {
    let is_heatmap = function == ChartKind::Heatmap.function();
    let has = |name: &&str| columns.iter().any(|c| c == name);
    (is_heatmap && CORRELATIONS.iter().all(has)).then_some(HEATMAP_OF_CORRELATIONS)
}

/// The parameter that takes the table of a chart, by `|>` or by its name.
pub(crate) const DATA: &str = "data";

/// The place among `params` of the parameter that takes the first argument without a name:
/// the second where `|>` gives the first, and after the table of a chart, which no argument
/// without a name gives.
pub(crate) fn first_position(params: &[ParamDef], is_piped: bool) -> usize {
    let is_data = |p: &ParamDef| p.name() == DATA && p.ty().is_none();
    usize::from(is_piped || params.first().is_some_and(is_data))
}

/// Whether the call `c` of `text` selects columns by their types, as
/// `each(base_type = "double")` does.
fn selects_by_type(c: &Call, text: &str) -> bool {
    let SourceSpan { start, end } = c.span();
    text[start as usize..end as usize].contains("base_type")
}

/// The name of the function that gives each item of an array, or each column of a table, to
/// a function.
pub(crate) const MAP: &str = "map";

/// The name of the function that keeps a condition for later.
pub(crate) const RULE: &str = "rule";

/// The name of the function that keeps named calculations for later.
pub(crate) const CALCS: &str = "calcs";

/// The name of the function that counts the cells of columns.
pub(crate) const DISTRIBUTION: &str = "distribution";

/// r8's functions that the shell has, in code-point order.
pub(crate) const FUNCTIONS: [&str; 38] = [
    DIRECTORY,
    FILE,
    CALCS,
    "deduplicate",
    DISTRIBUTION,
    ChartKind::Bars.function(),
    ChartKind::Boxes.function(),
    ChartKind::Density.function(),
    ChartKind::Heatmap.function(),
    ChartKind::Histogram.function(),
    ChartKind::Lines.function(),
    ChartKind::Scatter.function(),
    ChartKind::Survival.function(),
    ChartKind::Violins.function(),
    "drop",
    "filter",
    FORMAT_SHELL,
    "inspect",
    "join",
    MAP,
    "nan_to_missing",
    "omit_missing",
    "pairwise_cor",
    "read",
    "read_table",
    REMOVE,
    "rename",
    "rename_levels",
    "require_nonmissing",
    RULE,
    "select",
    "set",
    "set_levels",
    "sort",
    "summarize",
    "type_of",
    "write",
    "write_table",
];

/// The functions whose table has the rows of `x`.
const KEEP_ROWS: [&str; 9] = [
    "drop",
    "nan_to_missing",
    "rename",
    "rename_levels",
    "require_nonmissing",
    "select",
    "set",
    "set_levels",
    "sort",
];

/// The parameters of `inspect()`, of which `type_of()` takes the first, functions of
/// the shell alone: any value, and the number of its values that a line shows.
static OF_ANY_VALUE: LazyLock<[ParamDef; 2]> = LazyLock::new(|| {
    let x = parameter("x", "A value, such as a table.");
    let count = integer(Some(0.0), None, None, true).expect("the type of a count");
    let head = Param {
        ty: Some(count),
        default: Some(Box::new(Literal::Integer(8))),
        ..parameter("head", "The number of values that a line shows.")
    };
    [ParamDef::Full(x), ParamDef::Full(head)]
});

/// The parameters of `read()` and of `write()`, whose bodies read and write a `.r8d`
/// file: those of `read_table()` and `write_table()` that such a file has too, and the
/// columns that a read takes.
static OF_FILE: LazyLock<[Vec<ParamDef>; 2]> = LazyLock::new(|| {
    let declarations = Registry::new().snapshot();
    let of = |function: &str, names: &[&str]| -> Vec<ParamDef> {
        let q = QualifiedName::parse(function).expect("a name");
        let params = &declarations.function_of(&q).expect("a function").params;
        let shared = params.iter().filter(|p| names.contains(&p.name()));
        shared.cloned().collect()
    };
    let columns = Param {
        default: Some(Box::new(Literal::Null)),
        ..parameter("columns", "The columns to read; every column if left out.")
    };
    let mut read = of("R8::read_table", &["file", "verbosity"]);
    read.insert(1, ParamDef::Full(columns));
    let write = of("R8::write_table", &["x", "file", "overwrite", "verbosity"]);
    [read, write]
});

/// The parameters of `remove()`: the names, of which a call gives any number, and
/// `verbosity` as every function has it.
static OF_REMOVE: LazyLock<[ParamDef; 2]> = LazyLock::new(|| {
    let names = parameter("names", "The names to remove, with their values.");
    let verbosity = OF_FILE[0].iter().find(|p| p.name() == "verbosity");
    [
        ParamDef::Full(names),
        verbosity.expect("a parameter").clone(),
    ]
});

/// The parameter of `format_shell()`, a call that the function reads and does not run.
static OF_FORMAT_SHELL: LazyLock<[ParamDef; 1]> = LazyLock::new(|| {
    let call = parameter("call", "A call of `program()`.");
    [ParamDef::Full(call)]
});

/// The parameters of `rule()`: the condition, that of the rows in which it must hold, the
/// text for a reader, and the name in a report.
static OF_RULE: LazyLock<[ParamDef; 4]> = LazyLock::new(|| {
    let left_out = || Some(Box::new(Literal::Null));
    let string = |name, description| Param {
        ty: Some(FieldType::Character(CharacterType::default())),
        default: left_out(),
        ..parameter(name, description)
    };
    let when = Param {
        default: left_out(),
        ..parameter("when", "The rows in which the condition must hold.")
    };
    [
        ParamDef::Full(parameter("condition", "A condition on the columns.")),
        ParamDef::Full(when),
        ParamDef::Full(string("description", "What the rule means, for a reader.")),
        ParamDef::Full(string("id", "The name of the rule in a report.")),
    ]
});

/// The parameter of `calcs()`: names and calculations, as `summarize()` takes them.
static OF_CALCS: LazyLock<[ParamDef; 1]> = LazyLock::new(|| {
    let of = parameter("calculations", "Names and calculations in braces.");
    [ParamDef::Full(of)]
});

/// The parameters of `map()`: a table or an array, the function of each column or item, and
/// those that `filter()` has too.
static OF_MAP: LazyLock<Vec<ParamDef>> = LazyLock::new(|| {
    let declarations = Registry::new().snapshot();
    let filter = declarations
        .function_of(&of_r8("filter"))
        .expect("declared");
    let shared = |p: &&ParamDef| matches!(p.name(), "n_threads" | "verbosity");
    let x = Param {
        dispatch: true,
        ..parameter("x", "A table or an array.")
    };
    let f = parameter("f", "The function of a column of the table or of an item.");
    let mut params = vec![ParamDef::Full(x), ParamDef::Full(f)];
    params.extend(filter.params.iter().filter(shared).cloned());
    params
});

/// The parameters of `distribution()`: a table and the names of its columns.
static OF_DISTRIBUTION: LazyLock<[ParamDef; 2]> = LazyLock::new(|| {
    let x = Param {
        dispatch: true,
        ..parameter("x", "A table.")
    };
    let columns = Param {
        default: Some(Box::new(Literal::Null)),
        ..parameter("columns", "The columns to count; every column if left out.")
    };
    [ParamDef::Full(x), ParamDef::Full(columns)]
});

/// The qualified name of r8's function `function`.
pub(crate) fn of_r8(function: &str) -> QualifiedName {
    QualifiedName::parse(&format!("R8::{function}")).expect("a name")
}

/// The parameter `name` of a function of the shell alone, which takes any value.
pub(crate) fn parameter(name: &str, description: &str) -> Param {
    Param {
        name: name.into(),
        dispatch: false,
        ty: None,
        default: None,
        host_default: None,
        compute: None,
        description: description.into(),
        columns_of: None,
    }
}

/// An argument as the function takes it.
#[derive(Debug, Clone)]
pub(crate) enum Given {
    /// A value of the session or of a call, for a parameter that takes a table.
    Value(Value),
    /// A condition on the rows, and its text where the call writes it on one
    /// line.
    Condition(Logic, Option<Box<str>>),
    /// The entries of a record: the name of each, where it has one, and its
    /// calculation, its strings, or its string, `Logic::Null` for `missing`.
    Entries(Vec<(Option<Box<str>>, Logic)>),
    /// The type of each column that a record names.
    Types(Vec<(Box<str>, FieldType)>),
    /// A constant or a list of constants, of the parameter's type.
    Literal(Literal),
}

/// The arguments of a call, each with its parameter's name and its place, in
/// the order of the parameters: those given, and the constant defaults, whose
/// place is the call's. A parameter that decides its own default is absent.
#[derive(Debug)]
pub(crate) struct Arguments {
    pub given: Vec<(String, Given, SourceSpan)>,
    /// The place of the call.
    pub at: SourceSpan,
}

impl Arguments {
    fn get(&self, name: &str) -> Option<&Given> {
        let found = self.given.iter().find(|(n, ..)| n == name);
        found.map(|(_, given, _)| given)
    }

    /// The place of the argument `name`, where the call writes it.
    pub fn place(&self, name: &str) -> Option<SourceSpan> {
        let found = self.given.iter().find(|(n, ..)| n == name);
        found.map(|(_, _, at)| *at).filter(|at| *at != self.at)
    }
}

impl TableArguments for Arguments {
    fn table(&self, name: &str) -> &Table {
        match self.get(name) {
            Some(Given::Value(Value::Table(t))) => t,
            other => unreachable!("`{name}` is a table, not {other:?}"),
        }
    }

    fn is_written(&self, name: &str) -> bool {
        self.place(name).is_some()
    }

    fn literal(&self, name: &str) -> Option<&Literal> {
        match self.get(name) {
            Some(Given::Literal(l)) => Some(l),
            _ => None,
        }
    }

    fn condition(&self, name: &str) -> Option<(&Logic, Option<&str>)> {
        match self.get(name) {
            Some(Given::Condition(l, text)) => Some((l, text.as_deref())),
            _ => None,
        }
    }

    fn entries(&self, name: &str) -> &Entries {
        match self.get(name) {
            Some(Given::Entries(items)) => items,
            _ => &[],
        }
    }

    fn types(&self, name: &str) -> &[(Box<str>, FieldType)] {
        match self.get(name) {
            Some(Given::Types(items)) => items,
            _ => &[],
        }
    }
}

/// The file that the argument `name` of a call that ran names; `None` where the call writes
/// no path there.
fn file_use(a: &Arguments, name: &str, is_written: bool) -> Option<FileUse> {
    let path = a.string(name)?;
    Some(FileUse {
        path: path.into(),
        from: std::env::current_dir().unwrap_or_default(),
        place: place_of(&*files::expanded(path)),
        at: a.place(name)?,
        is_written,
        is_replaced: a.flag("overwrite"),
    })
}

/// What a parameter takes, by its declaration.
pub(crate) enum Takes {
    Table,
    /// Any value, a table among them.
    Value,
    Condition,
    /// A function of one column.
    Function,
    Entries,
    /// A list of strings for each column that a record names.
    Texts,
    /// A string for each column that a record names, or `missing`: a fact of the
    /// column, or its removal.
    Facts,
    /// `true` or `false` for each column that a record names: whether the column has a
    /// mark.
    Marks,
    /// A type for each column that a record names.
    Types,
    /// A list of strings.
    Strings,
    /// The name of a column, or a list of them where `many`: each bare or as a string,
    /// and `@names` for those that a value of the session holds.
    Column {
        many: bool,
    },
    Constant,
    /// A call of `program()`, which nothing runs.
    Program,
    /// An argument that the shell does not read.
    Unread,
}

impl Takes {
    pub(crate) fn of(p: &ParamDef) -> Takes {
        // `rule` reads the columns of a table and has no type.
        let of_columns = matches!(p, ParamDef::Full(p) if p.columns_of.is_some() && p.ty.is_some());
        match (p.ty().map(FieldType::present), p.name()) {
            // The names that `rename()` replaces are strings, as the new ones are.
            (_, "from") => Takes::Strings,
            (ty, name) if of_columns || matches!(name, "columns" | "keep_text_in") => {
                Takes::Column {
                    many: matches!(ty, None | Some(FieldType::Vec { .. })),
                }
            }
            // `dyn(Table)`, or the trait of every tabular value.
            (Some(FieldType::Dyn { .. }), _) => Takes::Table,
            (Some(FieldType::Vec { .. }), _) => Takes::Strings,
            (Some(_), _) => Takes::Constant,
            (None, "x") if matches!(p, ParamDef::Full(p) if !p.dispatch) => Takes::Value,
            // The first parameter of a generic has the type of its dispatch.
            (None, "x" | DATA) => Takes::Table,
            (None, "names") => Takes::Value,
            (None, "rule" | "filter" | "condition" | "when") => Takes::Condition,
            (None, "f") => Takes::Function,
            (None, "values" | "aggregates" | "calculations") => Takes::Entries,
            (None, "descriptor" | "xlim" | "ylim" | "value_limits" | "landmarks") => {
                Takes::Constant
            }
            (None, "missing_strings_in") => Takes::Texts,
            (None, "unit" | "description" | "of") => Takes::Facts,
            (None, "sensitive" | "unique") => Takes::Marks,
            (None, "types") => Takes::Types,
            (None, "call") => Takes::Program,
            (None, _) => Takes::Unread,
        }
    }

    /// What the parameter `name` takes in words, and an example of it, where its
    /// declaration has no type that says so.
    pub(crate) fn form(&self, name: &str) -> Option<(&'static str, &'static str)> {
        let calculations = "names and calculations in braces";
        Some(match (self, name) {
            (Takes::Table, DATA) => (
                "a table, which `|>` can give",
                "labs |> draw_scatter(age, crp)",
            ),
            (Takes::Column { many: false }, _) => {
                ("a name of a column", "labs |> draw_scatter(age, crp)")
            }
            (Takes::Column { many: true }, name) => (
                "a name of a column or a list of names",
                match name {
                    "by" => "by = site",
                    "by_y" => "by_y = site",
                    "columns" => "columns = crp",
                    "descending" => "descending = crp",
                    "keep_text_in" => "keep_text_in = crp",
                    _ => "labs |> draw_scatter(age, crp)",
                },
            ),
            (Takes::Constant, "xlim" | "ylim") => (
                "a list of two numbers, or of two dates in double quotes",
                "xlim = [0, 100]",
            ),
            (Takes::Constant, "value_limits") => (
                "a list of two numbers, the lower first",
                "value_limits = [0, 100]",
            ),
            (Takes::Constant, "landmarks") => (
                "a number or a list of numbers, from 0 up",
                "landmarks = [12, 24]",
            ),
            (Takes::Table, _) => ("a table, which `|>` can give", "labs |> filter(crp > 10)"),
            (Takes::Value, _) => ("a value, such as a table or a list", "type_of(labs)"),
            (Takes::Condition, "condition") => ("a condition on the columns", "rule(crp > 10)"),
            (Takes::Condition, "when") => ("a condition on the columns", "when = crp > 200"),
            (Takes::Condition, "filter") => ("a condition on the columns", "filter = crp > 10"),
            (Takes::Condition, _) => ("a condition on the columns", "filter(crp > 10)"),
            (Takes::Function, _) => (
                "a function of a column",
                "labs |> select([age, crp]) |> map(mean)",
            ),
            (Takes::Entries, "values") => (calculations, "set({log_crp: log(crp)})"),
            (Takes::Entries, "calculations") => (calculations, "calcs({mean_crp: mean(crp)})"),
            (Takes::Entries, _) => (calculations, "summarize({mean_crp: mean(crp)})"),
            (Takes::Texts, _) => (
                "names of columns, each with a string or a list of strings, in braces",
                "missing_strings_in = {country: \"NA\"}",
            ),
            (Takes::Facts, "of") => (
                "names of columns, each with the name of another column, in braces",
                "of = {crp_text: crp}",
            ),
            (Takes::Facts, name) => (
                "names of columns, each with a string in double quotes, in braces",
                match name {
                    "unit" => "unit = {crp: \"mg/L\"}",
                    _ => "description = {crp: \"C-reactive protein\"}",
                },
            ),
            (Takes::Marks, name) => (
                "names of columns, each with true or false, in braces",
                match name {
                    "unique" => "unique = {id: true}",
                    _ => "sensitive = {crp: true}",
                },
            ),
            (Takes::Types, _) => (
                "names of columns, each with a type, in braces",
                "labs |> set(types = {crp: double(allow_missing = true)})",
            ),
            (Takes::Program, _) => (
                "a call of `program()`",
                "format_shell(program(\"ls\", [\"-l\"], stdout = output_file(\"files.txt\")))",
            ),
            (Takes::Constant, "file") => (
                "the path of a file, in double quotes",
                "read_table(\"labs.csv\")",
            ),
            (Takes::Constant, "path") => ("a path, in double quotes", "File(\"labs.csv\")"),
            _ => return None,
        })
    }
}

/// An argument before it is read: written in the call, or the value before
/// `|>`.
pub(crate) enum Source<'a> {
    Written(&'a Written),
    Piped(Value),
}

impl Session {
    /// The value of the call `c`, a part of the text, whose first argument is
    /// `piped` where a pipeline gives it.
    pub(crate) fn call(
        &self,
        c: &Call,
        piped: Option<(Value, SourceSpan)>,
        run: &mut Run<'_>,
    ) -> Result<Value, Refusal> {
        let input = piped.as_ref().map(|(_, at)| *at);
        if c.name().name() == REMOVE {
            return Err(self.misused(c, input, c.name().span(), run));
        }
        if c.name().name() == FORMAT_SHELL {
            return self.format_shell(c, piped, run);
        }
        if c.namespace().is_none()
            && let Some(w) = self.workflow(c.name().name())
        {
            return self.workflow_value(w, c, piped, run);
        }
        let params = self.declaration(c.name().name());
        let params = params.map(|(p, ..)| p).unwrap_or_default();
        let text = run.text;
        let words = |d: &mut Diagnostic| {
            self.keep_runnable(d, &|name| written(c, input, params, name, text));
        };
        let (value, notes) = self.called(c, piped, run).map_err(|mut refused| {
            if let Some(error) = refused.record() {
                words(error);
            }
            self.without_sensitive(refused, c.span(), text)
        })?;
        for mut note in notes {
            words(&mut note);
            run.sink.message(&note, run.at);
        }
        // A quiet call has dropped its own.
        run.tell_notes();
        Ok(value)
    }

    /// The workflow that a call of `name` starts. A call of a function of r8 never reaches
    /// one that a binding gave its name.
    pub(crate) fn workflow(&self, name: &str) -> Option<&DeclaredWorkflow> {
        if FUNCTIONS.contains(&name) {
            return None;
        }
        match self.get(name)? {
            Value::Workflow(w) => Some(w),
            _ => None,
        }
    }

    /// The parameters of the shell's function `function`, as [`Session::declared()`] gives
    /// them, or those of a workflow of the session.
    pub(crate) fn declaration(
        &self,
        function: &str,
    ) -> Option<(&[ParamDef], Option<usize>, Option<&str>)> {
        if let Some(w) = self.workflow(function) {
            return Some((&w.held.def().params, None, None));
        }
        let namespace = Name::new("R8").ok()?;
        self.declared(&QualifiedName::new(namespace, Name::new(function).ok()?))
    }

    /// The parameters of r8's function `q`, or of the one method of the generic
    /// `q`, how many of them take an argument by position, and the method's
    /// name.
    pub(crate) fn declared(
        &self,
        q: &QualifiedName,
    ) -> Option<(&[ParamDef], Option<usize>, Option<&str>)> {
        let drawn = ChartKind::of_function(q.name.as_str());
        if let Some(kind) = drawn.filter(|_| q.namespace.as_str() == "R8") {
            return Some((kind.parameters(), Some(kind.positional()), None));
        }
        match (q.namespace.as_str(), q.name.as_str()) {
            ("R8", "type_of") => return Some((&OF_ANY_VALUE[..1], None, None)),
            ("R8", "inspect") => return Some((&*OF_ANY_VALUE, Some(1), None)),
            ("R8", DISTRIBUTION) => return Some((&*OF_DISTRIBUTION, Some(2), None)),
            ("R8", MAP) => return Some((&OF_MAP[..], Some(2), None)),
            ("R8", FORMAT_SHELL) => return Some((&*OF_FORMAT_SHELL, None, None)),
            ("R8", REMOVE) => return Some((&*OF_REMOVE, Some(1), None)),
            ("R8", CALCS) => return Some((&*OF_CALCS, Some(1), None)),
            ("R8", RULE) => return Some((&*OF_RULE, Some(1), None)),
            ("R8", f) if makes_file(f) => return Some((file_values::parameters(f), None, None)),
            ("R8", "read") => return Some((&OF_FILE[0], Some(1), None)),
            ("R8", "write") => return Some((&OF_FILE[1], Some(2), None)),
            _ => {}
        }
        if let Some(f) = self.declarations.function_of(q) {
            return Some((&f.params, f.positional, None));
        }
        let method = self.declarations.trait_of(q)?.methods.first()?;
        Some((
            &method.params,
            method.positional,
            Some(method.name.as_str()),
        ))
    }

    /// The value of the call `c` and the notes of its operation, with the
    /// suggestions of each and of a refusal as the core gives them.
    fn called(
        &self,
        c: &Call,
        piped: Option<(Value, SourceSpan)>,
        run: &mut Run<'_>,
    ) -> Result<(Value, Vec<Diagnostic>), Refusal> {
        let arguments = self.arguments(c, piped, run);
        if !KEEP_ROWS.contains(&c.name().name()) {
            run.rows = None;
        }
        // Types that the first cells of a file gave select other columns than a run.
        let by_guess = self.follows && !run.guessed.is_empty() && selects_by_type(c, run.text);
        let arguments =
            arguments.map_err(|refused| if by_guess { Refusal::NotKnown } else { refused })?;
        if c.name().name() == RULE {
            return Ok((rule(&arguments)?, Vec::new()));
        }
        if c.name().name() == CALCS {
            let kept = arguments.entries("calculations");
            return Ok((Value::Calculations(kept.into()), Vec::new()));
        }
        let mut given = arguments.given.iter();
        let is_unknown = given.any(|(_, g, _)| matches!(g, Given::Value(Value::Unknown)));
        if let Some(Given::Value(x)) = arguments.get("x") {
            let value = match c.name().name() {
                "inspect" if is_unknown => Some(Value::Unknown),
                "type_of" => Some(Value::Type(type_of(x))),
                "inspect" => {
                    let head = arguments.integer("head").unwrap_or_default();
                    Some(Value::Structure(Box::new(x.clone()), head as usize))
                }
                _ => None,
            };
            if let Some(value) = value {
                return Ok((value, Vec::new()));
            }
        }
        let drawn = match arguments.get("x") {
            Some(Given::Value(Value::Chart(chart))) if c.name().name() == "write" => Some(chart),
            _ => None,
        };
        if drawn.is_some()
            && let Some(file) = arguments.string("file")
            && !files::is_page(file)
        {
            let at = arguments.place("file").unwrap_or(c.name().span());
            return Err(refuse::not_a_page(at, file));
        }
        #[cfg(not(feature = "program"))]
        if drawn.is_some() {
            return Err(refuse::no_page(arguments.place("x").unwrap_or(c.span())));
        }
        if let Some(Given::Value(x @ (Value::File(_) | Value::Directory(_)))) = arguments.get("x")
            && c.name().name() == "write"
        {
            if self.follows {
                return Ok((Value::Unknown, Vec::new()));
            }
            let made = self.write_value(x, &arguments, run)?;
            run.files.extend(file_use(&arguments, "file", true));
            return Ok(made);
        }
        for (name, given, at) in &arguments.given {
            if let Given::Value(v) = given
                && drawn.is_none()
                && !matches!(v, Value::Table(_) | Value::Unknown)
            {
                return Err(refuse::not_a_table(
                    name,
                    at.end <= c.span().start,
                    *at,
                    v.printed_kind().ok_or_else(|| v.text()),
                    self.names()
                        .find(|n| matches!(self.get(n), Some(Value::Table(_)))),
                ));
            }
        }
        if is_unknown || by_guess {
            run.is_table = (run.is_table || by_guess) && !c.name().name().starts_with("write");
            return Ok((Value::Unknown, Vec::new()));
        }
        if makes_file(c.name().name()) {
            if self.follows {
                return Ok((Value::Unknown, Vec::new()));
            }
            let made = self.file_value(c.name().name(), &arguments, run)?;
            run.files.extend(file_use(&arguments, "path", false));
            return Ok(made);
        }
        // A text that is followed reads and writes no file.
        if self.follows && arguments.string("file").is_some() {
            let read = |k: &Arc<dyn KnownFiles>| {
                k.columns(&FileRead::of(c.name().name(), &arguments, k.folder())?)
            };
            let Some(found) = self.known.as_ref().and_then(read) else {
                return Ok((Value::Unknown, Vec::new()));
            };
            if found.is_guessed {
                run.guessed.extend(arguments.string("file").map(Into::into));
            }
            return Ok((Value::Table(found.table), Vec::new()));
        }
        let at = c.name().span();
        let made = match c.name().name() {
            DISTRIBUTION => Some(distribution(&arguments, run.text)),
            MAP => Some(self.map_columns(&arguments, run)),
            #[cfg(feature = "program")]
            "write" if drawn.is_some() => drawn.map(|chart| files::write_page(chart, &arguments)),
            name => match (ChartKind::of_function(name), &mut run.positions) {
                (Some(kind), _) => Some(chart(kind, &arguments)),
                (None, Some(found)) => tables::positions(name, &arguments, found),
                (None, None) => tables::run(name, &arguments),
            },
        };
        let Some(made) = made else {
            return Err(refuse::not_run(c.name().name(), at));
        };
        let (value, notes) = made.map_err(|why| {
            let mut refused = tables::refused(&why, at);
            // The argument that the refusal names, or the file of a read or a write.
            if let Refusal::Record { error, at } = &mut refused {
                let named = error.argument.as_deref().and_then(|p| arguments.place(p));
                let of = match arguments.get("x") {
                    Some(Given::Value(Value::Table(x))) => {
                        faulty(c, x, &arguments, &why, error, self)
                    }
                    _ => None,
                };
                let rule = || arguments.place("rule");
                // The condition of a read has no table that explains it.
                let is_of_filter = error.code.starts_with("expression_");
                let of_filter = || arguments.place("filter").filter(|_| is_of_filter);
                let named = of.or(named).or_else(of_filter);
                let named = named.or_else(|| arguments.place("file"));
                if let Some(place) = named.or_else(rule) {
                    *at = place;
                }
            }
            if let Refusal::Record { error, .. } = &mut refused
                && matches!(&*error.code, "file_missing" | "r8d_not_file")
                && let of = error.argument.as_deref().unwrap_or("file")
                && let Some(near) = arguments.string(of).and_then(files::nearest_file)
                && (of == "file" || near.ends_with(".r8h"))
            {
                let near = SYNTAX.call(&CallExpr::Expression(Logic::String(near.into())));
                let hint = format!("write `{near}`, the nearest name of a file there");
                error.suggestions.push(Suggestion::words(hint));
            }
            if let Refusal::Record { error, .. } = &mut refused
                && let Some(second) = second_step(c, run.text)
                && let Some(Given::Value(Value::Table(x))) = arguments.get("x")
                && !x.names().iter().any(|n| n == second.1)
            {
                error.suggestions = vec![Suggestion::words(refuse::in_a_second_step(
                    second.0, second.1, second.2,
                ))];
            }
            if let (Refusal::Record { error, at }, TableError::NotComputed { why, .. }) =
                (&mut refused, why.why())
                && let NotComputed::Entry { errors, at: entry } = &**why
                && errors.iter().any(|e| e.code.starts_with("calc_name"))
                // The suggestion for an entry that has a name is the core's.
                && (arguments.entries("values").iter())
                    .chain(arguments.entries("aggregates"))
                    .nth(*entry)
                    .is_none_or(|(name, _)| name.is_none())
                && let Some(Given::Value(Value::Table(x))) = arguments.get("x")
            {
                let named = (self.unmarked(*at, run.text))
                    .or_else(|| self.named_entry(x, &arguments, *at, run.text));
                error.suggestions = named.into_iter().map(Suggestion::words).collect();
            }
            if let Refusal::Record { error, .. } = &mut refused
                && error.suggestions.is_empty()
                && error.code == "expression_problems"
                && let Some(date) = subtracted_date(c, run.text)
            {
                let write = format!("write the date in double quotes, `\"{date}\"`");
                error.suggestions = vec![Suggestion::words(write)];
            }
            if let Refusal::Record { error, .. } = &mut refused {
                files::advise(error);
            }
            if let Refusal::Record { error, .. } = &mut refused
                && let Some((call, name)) = match arguments.get("x") {
                    Some(Given::Value(Value::Table(x))) => {
                        let find = |n: &str| x.names().find(n) != Found::Absent;
                        self.marked(c, &find, Some(x), &arguments, run.text)
                    }
                    // The refusal of a read gives a name that its file lacks.
                    None if arguments.is_written("filter") => {
                        let absent = error.received.as_ref().and_then(|r| r.text.clone());
                        let find =
                            |n: &str| absent.as_deref().map(|a| a.trim_matches('`')) != Some(n);
                        self.marked(c, &find, None, &arguments, run.text)
                    }
                    _ => None,
                }
            {
                // The core suggests the mark for its name alone as well.
                error
                    .suggestions
                    .retain(|s| !s.text(SYNTAX).starts_with('@'));
                // `@cutoff > @cutoff` runs and is a mistake as well.
                if !self.is_warned(&call) {
                    error
                        .suggestions
                        .insert(0, refuse::for_the_value(&call, &name));
                }
            }
            match refused {
                Refusal::Record { error, .. }
                    if self.follows && !is_of_columns(&error, run.guessed.is_empty()) =>
                {
                    Refusal::NotKnown
                }
                Refusal::Record { mut error, at } => {
                    name_received(&mut error, &run.text[at.start as usize..at.end as usize]);
                    of_a_column(&mut error, c, &arguments, run.text);
                    let near = near_column(&error, &arguments, at, run.text);
                    let of_rows = count_of_rows(c).filter(|_| near.is_none());
                    let of_rows = of_rows.and_then(|at| {
                        corrected(run.text, at.start as usize..at.end as usize, "n()")
                    });
                    let swapped = (why.swapped_arguments())
                        .and_then(|of| exchanged(of.map(|name| arguments.place(name)), run.text));
                    // The corrected line says more than the words of the core.
                    if let Some(c) = swapped.as_ref().filter(|c| !c.line.contains('\n')) {
                        error.suggestions = vec![Suggestion::words(&c.line)];
                    }
                    Refusal::Record { error, at }
                        .renamed(near)
                        .corrected_by(of_rows.or(swapped))
                }
                refused => refused,
            }
        })?;
        for name in ["file", "descriptor"] {
            let is_written = c.name().name().starts_with("write");
            run.files.extend(file_use(&arguments, name, is_written));
        }
        let mut notes = match arguments.integer("verbosity") {
            Some(0) => Vec::new(),
            _ => notes.diagnostics(SYNTAX),
        };
        for note in &mut notes {
            of_a_column(note, c, &arguments, run.text);
        }
        if arguments.integer("verbosity") == Some(0) {
            run.notes.take();
        }
        Ok((value, notes))
    }

    /// Whether a statement of `text` has a warning.
    fn is_warned(&self, text: &str) -> bool {
        let is_warned = |s: &Statement| !self.warnings(s, text).is_empty();
        rtemis_r8_lang::parse(text).is_ok_and(|script| script.statements().iter().any(is_warned))
    }

    /// The text of the call `c` with `@` before each name that is no column by
    /// `is_column` and that the session holds a constant under, or under a near name,
    /// `filter(crp > @cutoff)`; and the first of these names. A name that is near a
    /// column of `table`, that of the call where it has one, is written as that column.
    fn marked(
        &self,
        c: &Call,
        is_column: &dyn Fn(&str) -> bool,
        table: Option<&Table>,
        a: &Arguments,
        text: &str,
    ) -> Option<(String, String)> {
        let reads_columns = |p: &&ParamDef| {
            matches!(
                Takes::of(p),
                Takes::Condition | Takes::Entries | Takes::Column { .. }
            )
        };
        let (params, ..) = self.declaration(c.name().name())?;
        let params = params.iter().filter(reads_columns);
        let places: Vec<_> = params.filter_map(|p| a.place(p.name())).collect();
        let is_read = |at: SourceSpan| {
            let holds = |p: &SourceSpan| p.start <= at.start && at.end <= p.end;
            places.iter().any(holds)
        };
        let held = |n: &&str| self.get(n).is_some_and(Value::is_constant);
        let mut first = None;
        let mut sought = 0;
        let mut names = Vec::new();
        for (n, at) in names_in(c).into_iter().filter(|(_, at)| is_read(*at)) {
            if is_column(&n) {
                continue;
            }
            // The value of the name, or a typing error in the name of a column beside
            // the value's, or in the value's.
            let value = if held(&&*n) {
                &*n
            } else {
                sought += 1;
                // Each search reads every name of the table.
                if sought > 10 {
                    return None;
                }
                if let Some(column) = table.and_then(|x| nearest(&n, x.names().iter())) {
                    names.push((column.to_string(), at));
                    continue;
                }
                nearest(&n, self.names().filter(held))?
            };
            first.get_or_insert_with(|| value.to_string());
            names.push((format!("@{value}"), at));
        }
        Some((with_names(c.span(), &names, text), first?))
    }

    /// What to write in place of `c`, a call of a function that r8 lacks: what r8
    /// has for that function, then the function that a typing error leaves near,
    /// then those that share a word with its name, and else every function.
    fn instead(&self, c: &Call, piped: bool, run: &Run<'_>) -> String {
        let name = c.name().name();
        if name == ASSERT && c.namespace().is_none() {
            return self.assertion_of(c, piped, run);
        }
        if makes_table(c, piped) {
            return self.habitual(c, Habit::Table, piped, run);
        }
        if let Some(habit) = habit(name) {
            return self.habitual(c, habit, piped, run);
        }
        let near = self.near(c, piped, run.text);
        match &near[..] {
            [] => refuse::write_any(&FUNCTIONS).text(SYNTAX),
            [one] => match self.rewritten(c, *one, piped, run.text) {
                Some(call) => self.corrected(c, &call, run),
                None => refuse::write(one.0).text(SYNTAX),
            },
            some => {
                let names: Vec<_> = some.iter().map(|(f, _)| *f).collect();
                refuse::write_any(&names).text(SYNTAX)
            }
        }
    }

    /// The functions that `c`, a call of one that r8 lacks, may mean, each with the
    /// argument that the name of `c` states: r8's own for a function of another
    /// language, then the one of which its name is a typing error, then those near
    /// it or with a word of it that take the arguments of `c`.
    pub(crate) fn near(
        &self,
        c: &Call,
        piped: bool,
        text: &str,
    ) -> Vec<(&'static str, Option<&'static str>)> {
        let name = c.name().name();
        if let Some(Habit::Function { name, argument, .. }) = habit(name) {
            return vec![(name, argument)];
        }
        let near = match nearest(name, self.candidates(c, piped)) {
            Some(near) => vec![near],
            None => sharing_word(name, self.candidates(c, piped)),
        };
        let near = near.into_iter().map(|f| (f, None));
        near.filter(|f| self.takes_file(c, f.0, piped))
            .filter(|f| {
                is_one_edit(name, f.0)
                    || self.rewritten(c, *f, piped, text).is_some()
                    || self
                        .placed(c, f.0, piped)
                        .is_some_and(|p| self.is_enough(&p))
            })
            .collect()
    }

    /// The functions that a wrong name in `c` may mean. `File()` and `Directory()` are among
    /// them where the first argument is a string: `filer(labs, crp > 10)` is near `File` too.
    fn candidates(&self, c: &Call, piped: bool) -> impl Iterator<Item = &'static str> {
        let first = c.arguments().first();
        let has_path = !piped && first.is_some_and(|a| self.is_string(a.value()));
        let functions = FUNCTIONS.into_iter();
        functions.filter(move |f| has_path || !makes_file(f))
    }

    /// The statement that runs with `call` in place of its call `c`, or, where it
    /// has several lines or does not run then, the suggestion to write `call`.
    fn corrected(&self, c: &Call, call: &str, run: &Run<'_>) -> String {
        self.corrected_at(c.span(), call, run)
    }

    /// The statement that runs with `new` in the place of its part `at`, as
    /// [`Session::corrected()`] gives it.
    pub(crate) fn corrected_at(&self, at: SourceSpan, new: &str, run: &Run<'_>) -> String {
        let before = &run.text[run.at.start as usize..at.start as usize];
        let after = &run.text[at.end as usize..run.at.end as usize];
        let line = [before, new, after].concat();
        match !line.contains('\n') && self.runs(&line) {
            true => line,
            false => refuse::write(new).text(SYNTAX),
        }
    }

    /// The statement of `c` with the call as r8 writes it, by what r8 has in place
    /// of its function, or an example.
    fn habitual(&self, c: &Call, habit: Habit, piped: bool, run: &Run<'_>) -> String {
        let text = run.text;
        let phrase = match habit {
            Habit::Function {
                name,
                argument,
                example,
            } => match self.rewritten(c, (name, argument), piped, text) {
                Some(call) => return self.corrected(c, &call, run),
                None => {
                    let argument = match how(c) {
                        Some(how) if argument.is_some_and(|a| a.starts_with("how")) => how,
                        _ => argument.map(str::to_string),
                    };
                    let end = argument.map_or(")".to_string(), |a| format!(", {a})"));
                    let example = example.strip_suffix(')').expect("a call");
                    refuse::write_as_in("write it as in ", &format!("{example}{end}"))
                }
            },
            Habit::Groups => refuse::write_as_in(
                "name the groups in the function that uses them, as in ",
                "labs |> summarize({mean_crp: mean(crp)}, by = site)",
            ),
            Habit::List => match self.as_list(c, text) {
                Some(list) => return self.corrected(c, &list, run),
                None => refuse::write_as_in("write a list in brackets, as in ", "[1, 2]"),
            },
            Habit::Values => refuse::write_as_in("list the names at the prompt with ", ":values"),
            Habit::View => {
                let before = &text[run.at.start as usize..c.span().start as usize];
                match crate::view::command_of(before, c, text) {
                    Some(command) => refuse::write_as_in(
                        "show the table in VS Code at the prompt with ",
                        &command,
                    ),
                    None => refuse::write_as_in(
                        "show the table in VS Code at the prompt, as in ",
                        ":view labs",
                    ),
                }
            }
            Habit::Remove => self.removal_of(c, None, run).unwrap_or_else(example),
            Habit::Quit => leaving(self.is_of_file),
            Habit::System => {
                let line = c.arguments().first().and_then(|a| match a.value().kind() {
                    ValueKind::Expression(e) => match e.kind() {
                        ParsedExprKind::String(line) => Some(&**line),
                        _ => None,
                    },
                    _ => None,
                });
                starting(line.filter(|_| c.arguments().len() == 1), self.is_of_file)
            }
            Habit::Table => refuse::write_as_in(
                "r8 makes no table from values yet; read one from a file, as in ",
                "labs = read_table(\"labs.csv\")",
            ),
            Habit::Loading => "leave this line out, since r8's functions need no loading".into(),
        };
        phrase.text(SYNTAX)
    }

    /// The columns of the table that `c` takes, from a pipeline or by its name.
    fn columns_of(&self, c: &Call, piped: Option<&Value>) -> Vec<String> {
        let named = || {
            let first = c.arguments().first().filter(|a| a.name().is_none())?;
            let ValueKind::Expression(e) = first.value().kind() else {
                return None;
            };
            match e.kind() {
                ParsedExprKind::Path(names) => self.get(&names[0].0),
                _ => None,
            }
        };
        match piped.or_else(named) {
            Some(Value::Table(x)) => x.names().iter().map(str::to_string).collect(),
            _ => Vec::new(),
        }
    }

    /// Gives `error`, of an argument that `function` lacks, the call that `c`
    /// means, or an example of the function's own form.
    #[allow(clippy::too_many_arguments)]
    fn own_form(
        &self,
        c: &Call,
        function: &str,
        params: &[ParamDef],
        columns: &[String],
        piped: bool,
        text: &str,
        error: &mut Diagnostic,
    ) {
        let is_param = |n: &str| params.iter().any(|p| p.name() == n);
        let other = c.arguments().iter().filter_map(|a| a.name());
        let mut other = other.map(|n| n.name()).filter(|n| !is_param(n)).peekable();
        // `filter(crp = 10)` compares a column, and `na_rm = true` names none.
        let is_column = |n: &str| columns.iter().any(|c| c == n);
        let is_meant = function != "filter" || other.clone().all(is_column);
        let call = match function {
            "rename" => renamed(c, columns, piped, text),
            _ if is_meant => self.rewritten(c, (function, None), piped, text),
            _ => None,
        };
        if let Some(call) = call {
            error.suggestions = vec![Suggestion::words(format!("write `{call}`"))];
            return;
        }
        // The core's nearest name is that of a typing error alone.
        let is_typed = |n: &&str| params.iter().any(|p| is_one_edit(n, p.name()));
        if other.peek().is_some() && !other.all(|n| is_typed(&n)) {
            let example = match crate::help::example(function) {
                Some(example) if function == "sort" => format!(
                    "write it as in `{example}`, where `descending` lists the columns that go from high to low; "
                ),
                Some(example) => format!("write it as in `{example}`; "),
                None => String::new(),
            };
            let help = format!("{example}`:help {function}` at the prompt explains each argument");
            error.suggestions = vec![Suggestion::words(help)];
        }
    }

    /// The arguments of the call `c`, each read as its parameter takes it, or
    /// the refusal of the first that does not match or does not read.
    pub(crate) fn arguments(
        &self,
        c: &Call,
        piped: Option<(Value, SourceSpan)>,
        run: &mut Run<'_>,
    ) -> Result<Arguments, Refusal> {
        let name = c.name().name();
        let function = FUNCTIONS.iter().find(|f| **f == name);
        let (Some(function), None) = (function, c.namespace()) else {
            if c.namespace().is_none() && is_of_program(name) {
                return Err(refuse::program_outside(name, c.name().span()));
            }
            if piped.is_some()
                && c.namespace().is_none()
                && let Some(refused) =
                    self.unknown_piped(name, c.name().span(), arguments_of(c, run.text))
            {
                return Err(refused);
            }
            let written = match c.namespace() {
                Some(n) => format!("{}::{name}", n.name()),
                None => name.to_string(),
            };
            let at = c.namespace().map_or(c.name().span(), |n| n.span());
            let refused = refuse::unknown_function(
                &written,
                join(at, c.name().span()),
                self.instead(c, piped.is_some(), run),
            );
            let near = nearest(&written, self.candidates(c, piped.is_some()))
                .filter(|f| is_one_edit(&written, f));
            return Err(refused.renamed(near.map(str::to_string)));
        };
        let declarations = &*self.declarations;
        let qualified = of_r8(function);
        let (params, positional, method) = self.declared(&qualified).expect("a declaration");
        let is_piped = piped.is_some();
        if ChartKind::of_function(function).is_some() {
            let has_table = is_piped || {
                let mut names = c.arguments().iter().filter_map(|a| a.name());
                names.any(|n| n.name() == DATA)
            };
            if !has_table {
                return Err(self.without_table(c, function, run.text));
            }
        }
        if !is_piped && let Some(refused) = self.table_left_out(c, function, params, run) {
            return Err(refused);
        }
        let columns = self.columns_of(c, piped.as_ref().map(|(v, _)| v));
        let mut given = matched(
            c,
            piped,
            params,
            positional,
            &qualified.to_string(),
            run.text,
        )
        .map_err(|mut refused| {
            if let Refusal::Record { error, .. } = &mut refused {
                self.own_form(c, function, params, &columns, is_piped, run.text, error);
            }
            refused
        })?;
        let mut read: Vec<(String, Given, SourceSpan)> = Vec::with_capacity(params.len());
        for (i, p) in params.iter().enumerate() {
            // The table is the first argument, and the others name its columns.
            if i == 1
                && let Some(x) = table(&read)
                && let Some(refused) = self.dotted_columns(x, params, &given, run)
            {
                return Err(refused);
            }
            // `nothing` is an argument left out.
            let left_out = |s: &Source| matches!(s, Source::Written(v) if matches!(v.kind(), ValueKind::Nothing));
            if let Some((source, at)) = given[i].take_if(|(s, _)| !left_out(s)) {
                if !files::is_carried(function, p) {
                    return Err(refuse::unread(p.name(), at));
                }
                let given = match &source {
                    Source::Written(v) => Some(*v),
                    Source::Piped(_) => None,
                };
                let argument =
                    self.argument(function, p, source, at, &read, run)
                        .map_err(|refused| {
                            let is_list =
                                matches!(Takes::of(p), Takes::Strings | Takes::Column { .. });
                            let down = given.filter(|v| is_list && is_descending(v, run.text));
                            // `select(-visit)` leaves the column out.
                            if let Some(v) = given
                                && *function == "select"
                                && let Some(names) = all_left_out(v, run.text)
                            {
                                return refuse::descending(p.name(), at, &format!("drop({names})"));
                            }
                            // `rename({patient: id})` gives both lists as one.
                            if given.is_some_and(|v| matches!(v.kind(), ValueKind::Record(_)))
                                && *function == "rename"
                                && let Some(call) = renamed(c, &columns, is_piped, run.text)
                            {
                                return refuse::descending(p.name(), at, &call);
                            }
                            down.and_then(|_| {
                                self.rewritten(c, (function, None), is_piped, run.text)
                            })
                            .map_or(refused, |call| refuse::descending(p.name(), at, &call))
                        })?;
                read.push((p.name().to_string(), argument, at));
            } else if let ParamDef::Full(d) = p
                && let Some(l) = &d.default
            {
                if l.is_value() {
                    read.push((d.name.clone(), Given::Literal((**l).clone()), c.span()));
                }
            } else if is_required(p) {
                let missing = argument_missing(declarations, &qualified, method, p.name(), SYNTAX);
                let mut error = missing.unwrap_or_else(|| {
                    let relation = Relation::CallArgumentMissing {
                        function: qualified.to_string(),
                        parameter: p.name().to_string(),
                        notation: None,
                        description: String::new(),
                    };
                    Diagnostic::refusal(&relation, SYNTAX)
                });
                if let Some((expected, example)) = Takes::of(p).form(p.name()) {
                    error.expected = Some(expected.to_string());
                    let example = match p.name() {
                        "file" | "path" => first_example(function).unwrap_or(example).to_string(),
                        _ => (matches!(Takes::of(p), Takes::Column { .. } | Takes::Table)
                            .then_some(*function))
                        .and_then(crate::help::example)
                        .or_else(|| chart_example(function))
                        .unwrap_or_else(|| example.to_string()),
                    };
                    let words = match heatmap_of_correlations(function, &columns) {
                        Some(call) => self.corrected(c, call, run),
                        None => format!("write it as in `{example}`"),
                    };
                    error.suggestions = vec![Suggestion::words(words)];
                }
                return Err(Refusal::Record {
                    error: Box::new(error),
                    at: c.name().span(),
                });
            }
        }
        Ok(Arguments {
            given: read,
            at: c.span(),
        })
    }

    /// The function of the call `c` of `map()` or `filter()` over an array, which `|>` gives
    /// at `piped`, and the arguments after it.
    pub(crate) fn of_array(
        &self,
        c: &Call,
        piped: Option<SourceSpan>,
        run: &mut Run<'_>,
    ) -> Result<(Arguments, ParsedExpr), Refusal> {
        let function = c.name().name();
        let qualified = of_r8(function);
        let (params, positional, _) = self.declared(&qualified).expect("declared");
        let piped = piped.map(|at| (Value::Unknown, at));
        let matched = matched(
            c,
            piped,
            params,
            positional,
            &qualified.to_string(),
            run.text,
        )?;
        let example = match function {
            MAP => "map([1, 4], sqrt)",
            _ => "filter([1, 4], .x > 2)",
        };
        let wrong = |at| refuse::argument(params[1].name(), at, "a function of an item", example);
        let (mut f, mut given) = (None, Vec::new());
        for (i, (p, source)) in params.iter().zip(matched).enumerate() {
            match (i, source) {
                (1, Some((Source::Written(v), at))) => {
                    f = Some(function_written(v, run.text)?.ok_or_else(|| wrong(at))?);
                }
                (2.., Some((source, at))) => {
                    let value = self.argument(function, p, source, at, &[], run)?;
                    given.push((p.name().to_string(), value, at));
                }
                _ => {}
            }
        }
        let at = c.span();
        let f = f.ok_or_else(|| wrong(c.name().span()))?;
        Ok((Arguments { given, at }, f))
    }

    /// The refusal of the first column of `x` whose name has a dot, such as
    /// `Sepal.Length`, and that the arguments `given` of `params` write as a bare name,
    /// which reads as the field `Length` of `Sepal`. No column has fields. The edit
    /// writes each such name in backticks.
    fn dotted_columns(
        &self,
        x: &Table,
        params: &[ParamDef],
        given: &[Option<(Source, SourceSpan)>],
        run: &Run<'_>,
    ) -> Option<Refusal> {
        let written = |at: SourceSpan| &run.text[at.start as usize..at.end as usize];
        let is_column = |n: &str| matches!(x.names().find(n), Found::One(_));
        let is_dotted = |(name, at): &(String, SourceSpan)| {
            name.contains('.') && written(*at) == name && is_column(name)
        };
        let mut names = Vec::new();
        for (p, given) in params.iter().zip(given) {
            let Some((Source::Written(v), _)) = given else {
                continue;
            };
            if let Takes::Condition | Takes::Function | Takes::Entries | Takes::Column { .. } =
                Takes::of(p)
            {
                names_of_value(v, &mut names);
            }
        }
        names.retain(is_dotted);
        names.sort_by_key(|(_, at)| at.start);
        let edits: Vec<_> = names.iter().map(|(n, at)| (bare(n), *at)).collect();
        let (name, place) = names.first()?;
        let of = join(*place, names.last()?.1);
        let new = with_names(of, &edits, run.text);
        let before = &run.text[run.at.start as usize..of.start as usize];
        let after = &run.text[of.end as usize..run.at.end as usize];
        let correction = self
            .runs(&[before, &new, after].concat())
            .then(|| corrected(run.text, of.start as usize..of.end as usize, &new))
            .flatten();
        let refusal = refuse::name_without_backticks(name, *place, correction.as_ref());
        Some(refusal.corrected_by(correction))
    }

    /// The refusal of the call `c` of `function`, which draws a chart, without a table: it
    /// suggests the call with the table before `|>` where its first argument is one.
    fn without_table(&self, c: &Call, function: &str, text: &str) -> Refusal {
        let first = c.arguments().first().filter(|a| a.name().is_none());
        let table = first.map(|a| a.value()).filter(|v| match v.kind() {
            ValueKind::Expression(e) => matches!(e.kind(), ParsedExprKind::Path(names)
                if names.len() == 1 && matches!(self.get(&names[0].0), Some(Value::Table(_)))),
            v => matches!(v, ValueKind::Call(_) | ValueKind::Pipeline { .. }),
        });
        let call = table.map(|v| {
            let of = |at: SourceSpan| &text[at.start as usize..at.end as usize];
            format!("{} |> {}", of(v.span()), without(text, c.span(), v.span()))
        });
        refuse::chart_without_table(function, c.name().span(), call)
    }

    /// The refusal of the call `c` of `function` whose first argument is meant for the
    /// second parameter: `set({a: 1})`, `select(crp)`, and `filter(crp > 1)`.
    fn table_left_out(
        &self,
        c: &Call,
        function: &str,
        params: &[ParamDef],
        run: &Run<'_>,
    ) -> Option<Refusal> {
        let [x, second, ..] = params else {
            return None;
        };
        let is_named = |p: &ParamDef| {
            let mut names = c.arguments().iter().filter_map(|a| a.name());
            names.any(|n| n.name() == p.name())
        };
        if !matches!(Takes::of(x), Takes::Table) || is_named(x) {
            return None;
        }
        let is_table = |n: &&str| matches!(self.get(n), Some(Value::Table(_)));
        let mut tables = self.names().filter(is_table);
        let (table, others) = (tables.next(), tables.count());
        let columns = match table.and_then(|n| self.get(n)) {
            Some(Value::Table(x)) => x.names().iter().map(str::to_string).collect(),
            _ => Vec::new(),
        };
        let unnamed = c.arguments().iter().filter(|a| a.name().is_none());
        let unnamed: Vec<&Written> = unnamed.map(|a| a.value()).collect();
        let first = *unnamed.first()?;
        let is_alone = unnamed.len() == 1 && is_required(second) && !is_named(second);
        let is_meant = match first.kind() {
            ValueKind::Record(_) | ValueKind::List(_) => true,
            ValueKind::Expression(e) => match e.kind() {
                // A name near one of the session is a table with a mistake in its name.
                ParsedExprKind::Path(names) => {
                    let name = &*names[0].0;
                    let is_column = columns.iter().any(|c| c == name);
                    self.get(name).is_none()
                        && (is_column || (is_alone && nearest(name, self.names()).is_none()))
                }
                // `write(3, "x.r8d")` gives a value that is no table.
                _ => {
                    let mut names = Vec::new();
                    bare_names(e, &mut names);
                    !names.is_empty()
                }
            },
            _ => false,
        };
        // A column is no condition unless it is logical: `filter(crp)`.
        let is_name = |v: &&Written| {
            matches!(v.kind(), ValueKind::Expression(e)
                if matches!(e.kind(), ParsedExprKind::Path(_)))
        };
        let is_column_alone =
            matches!(Takes::of(second), Takes::Condition) && unnamed.iter().any(is_name);
        if !is_meant || is_column_alone {
            return None;
        }
        let call = match function {
            "rename" => renamed(c, &columns, true, run.text),
            // `select(crp, age)` and `filter(crp > 1, age > 50)` give the one argument as
            // several.
            _ if unnamed.len() > 1
                && matches!(
                    Takes::of(second),
                    Takes::Condition | Takes::Column { many: true }
                ) =>
            {
                let given: Vec<_> = unnamed.iter().map(|v| (None, *v)).collect();
                let one = gathered(second, &given, run.text, &mut Vec::new())?;
                let all = join(first.span(), unnamed[unnamed.len() - 1].span());
                let before = &run.text[c.span().start as usize..all.start as usize];
                let after = &run.text[all.end as usize..c.span().end as usize];
                Some([before, &one, after].concat())
            }
            _ => None,
        };
        let (start, end) = (c.span().start as usize, c.span().end as usize);
        let call = call.unwrap_or_else(|| run.text[start..end].to_string());
        let table_name = table.map_or("labs".into(), bare);
        let arguments = &call[call.find('(')? + 1..];
        let calls = [
            format!("{table_name} |> {call}"),
            format!("{function}({table_name}, {arguments}"),
        ];
        let is_held = table.is_some() && others == 0;
        let at = c.name().span();
        Some(refuse::without_table(function, at, &calls, is_held))
    }

    /// The names of columns that `v` gives for the parameter `name`: one, or a list of
    /// them where `many`. `before` holds the arguments of the parameters before it.
    fn column_names(
        &self,
        function: &str,
        name: &str,
        v: &Written,
        many: bool,
        before: &[(String, Given, SourceSpan)],
        run: &mut Run<'_>,
    ) -> Result<Value, Refusal> {
        let is_chart = ChartKind::of_function(function).is_some();
        let refused = |found: Option<String>| {
            let (expected, example) = Takes::Column { many }.form(name).expect("a form");
            let example = match name {
                "descending" => one_key(before),
                _ if is_chart => chart_example(function).unwrap_or_else(|| example.to_string()),
                _ => example.to_string(),
            };
            refuse::not_columns(name, v.span(), expected, found, &example)
        };
        let items = match v.kind() {
            ValueKind::List(items) if many => &**items,
            _ => std::slice::from_ref(v),
        };
        let mut names = Vec::with_capacity(items.len());
        for item in items {
            match self.columns_of_item(item, table(before).is_none(), run)? {
                Ok(given) => names.extend(given),
                Err(found) => return Err(refused(found)),
            }
        }
        let mut names = names.into_iter().map(|n| Logic::String(n.into()));
        Ok(Value::Constant(match many {
            true if is_chart && names.len() == 0 => return Err(refused(None)),
            true => Logic::Array(names.collect()),
            false => match (names.next(), names.next()) {
                (Some(one), None) => one,
                _ => return Err(refused(None)),
            },
        }))
    }

    /// The names of columns that `v`, an argument or an item of its list, gives: a bare
    /// name or a string is one, and `@names` and a call give those that they hold. `Err`
    /// holds the text of another value, where it has one. `is_unread` states that the
    /// table is still to be read, so that no column can be found.
    pub(crate) fn columns_of_item(
        &self,
        v: &Written,
        is_unread: bool,
        run: &mut Run<'_>,
    ) -> Result<Result<Vec<String>, Option<String>>, Refusal> {
        let held = match v.kind() {
            ValueKind::Expression(e) => match e.kind() {
                ParsedExprKind::Path(names) => {
                    let names: Vec<_> = names.iter().map(|(n, _)| &**n).collect();
                    return match &names[..] {
                        [name] => Ok(Ok(vec![name.to_string()])),
                        // The name of a column with a dot, `Sepal.Length`, stands bare in no
                        // call, and one that the table lacks is refused as every other.
                        _ if is_unread => {
                            let name = names.join(".");
                            Err(refuse::name_without_backticks(&name, v.span(), None))
                        }
                        names => Ok(Ok(vec![names.join(".")])),
                    };
                }
                ParsedExprKind::Call { .. } => return Ok(Err(None)),
                ParsedExprKind::SessionValue(_) => self.logic(e, ExprPlace::Calculation)?,
                _ => match self.value(v, run)? {
                    Value::Constant(l) => l,
                    other => return Ok(Err(Some(other.text()))),
                },
            },
            ValueKind::Call(c) if c.expression().is_some() => return Ok(Err(None)),
            ValueKind::Record(_) | ValueKind::List(_) => return Ok(Err(None)),
            _ => match self.value(v, run)? {
                Value::Constant(l) => l,
                other => return Ok(Err(Some(other.text()))),
            },
        };
        let string = |l: &Logic| match l {
            Logic::String(s) => Some(s.to_string()),
            _ => None,
        };
        let names = match &held {
            Logic::Array(items) => items.iter().map(string).collect(),
            one => string(one).map(|n| vec![n]),
        };
        Ok(names.ok_or_else(|| Some(Value::Constant(held).text())))
    }

    /// The calculations that `name` holds, which `v` reads, `@name`; `None` where it holds
    /// another value.
    fn kept(&self, name: &str, v: &Written) -> Result<Option<&Entries>, Refusal> {
        match self.get(name) {
            Some(Value::Calculations(kept)) => Ok(Some(kept)),
            Some(Value::Unknown) => Err(Refusal::NotKnown),
            Some(_) => Ok(None),
            None => Err(refuse::unknown_value(
                &format!("@{name}"),
                v.span(),
                true,
                self,
            )),
        }
    }

    /// The argument `source` at `at` as the parameter `p` takes it; `before`
    /// holds the arguments of the parameters before it.
    fn argument(
        &self,
        function: &str,
        p: &ParamDef,
        source: Source,
        at: SourceSpan,
        before: &[(String, Given, SourceSpan)],
        run: &mut Run<'_>,
    ) -> Result<Given, Refusal> {
        let name = p.name();
        let takes = Takes::of(p);
        let form = || {
            let (expected, example) = takes.form(name).expect("a form");
            refuse::argument(name, at, expected, example)
        };
        // `filter(labs, rule(crp > 10, id = "high"))` reads the rule as a name of it does.
        if let (Takes::Condition, Source::Written(v)) = (&takes, &source)
            && is_rule(v)
            && condition_of_rule(v).is_none()
            && let Value::Rule(rule) = self.any_value(v, run)?
        {
            let Some(when) = rule.when else {
                return Ok(Given::Condition(rule.invariant, None));
            };
            let fault = conditional_rule(None, when, rule.invariant);
            return Err(Refusal::Fault(Box::new(ParseFault {
                code: "session_rule_conditional",
                at: v.span(),
                fault: Box::new(fault),
            })));
        }
        let is_filter = matches!(takes, Takes::Condition) && function != RULE;
        let logic = |e: &ParsedExpr, place| match is_filter {
            true => self.condition(e),
            false => self.logic(e, place),
        };
        // The reader of expressions words the refusal of a function that has no meaning in
        // one, at its place in the text.
        let alone = |v: &Written, place| {
            let read = expression_of(v, run.text, place)?;
            logic(&read, place)
        };
        let read = |v: &Written, place| match v.kind() {
            ValueKind::Expression(e) => Some(logic(e, place)),
            ValueKind::Call(c) => Some(match c.expression() {
                // The call of a typed function on columns.
                Some(e) => logic(e, place),
                None => alone(v, place),
            }),
            ValueKind::Pipeline { input, .. } if !self.is_table(input) => Some(alone(v, place)),
            _ => None,
        };
        let summarized = |l: Logic, at: SourceSpan| {
            let notes = &mut run.notes.borrow_mut();
            with_summaries(l, &run.text[at.start as usize..at.end as usize], at, notes)
        };
        let expression =
            |v: &Written, place| Some(read(v, place)?.and_then(|l| summarized(l, v.span())));
        // `all(crp > 0)` over a column, which `all()` of a list does not read.
        let over = |v: &Written| {
            let e = match v.kind() {
                ValueKind::Expression(e) => e,
                ValueKind::Call(c) => c.expression()?,
                _ => return None,
            };
            let (op, at, of) = over_rows(e)?;
            let of = &run.text[of.start as usize..of.end as usize];
            let column = table(before).and_then(|x| match x.names().find(of) {
                Found::One(k) => x.columns().get(k),
                _ => None,
            });
            let is_condition = column.is_none_or(|c| matches!(c, OwnedColumn::Logical(_)));
            Some(refuse::every_row(op, of, is_condition, name, at))
        };
        let value = match (&takes, source) {
            (Takes::Unread, _) => return Err(refuse::unread(name, at)),
            (Takes::Condition, Source::Written(v)) => {
                let v = condition_of_rule(v).unwrap_or(v);
                if let Some(refused) = over(v) {
                    return Err(refused);
                }
                let read = expression(v, ExprPlace::Filter).ok_or_else(form)??;
                // A constant is a condition where it is `true` or `false`.
                let is_condition =
                    matches!(read, Logic::Bool(_) | Logic::Path(_) | Logic::Call { .. });
                if function == RULE && !is_condition {
                    return Err(form());
                }
                let at = v.span();
                let text = &run.text[at.start as usize..at.end as usize];
                let text = (!text.contains('\n')).then(|| text.into());
                return Ok(Given::Condition(read, text));
            }
            (
                Takes::Condition
                | Takes::Function
                | Takes::Entries
                | Takes::Texts
                | Takes::Facts
                | Takes::Marks
                | Takes::Types,
                Source::Piped(_),
            ) => {
                return Err(form());
            }
            (Takes::Function, Source::Written(v)) => {
                let f = function_written(v, run.text)?.ok_or_else(form)?;
                let x = FieldPath::new(&["x"]).map_or(Logic::Null, Logic::Path);
                let place = ExprPlace::Calculation;
                let read = call_with_function(Operator::Map, x, &f, place, self)?;
                return Ok(Given::Condition(summarized(read, v.span())?, None));
            }
            (Takes::Entries, Source::Written(v)) => {
                let v = entries_of_calcs(v).unwrap_or(v);
                let ValueKind::Record(items) = v.kind() else {
                    // `summarize(labs, @summaries)`.
                    let Some(name) = marked_name(v) else {
                        // `summarize(labs, summaries)`, without the mark `@`.
                        let name = name_alone(v);
                        let is_kept =
                            |n: &String| matches!(self.get(n), Some(Value::Calculations(_)));
                        return Err(match name.filter(is_kept) {
                            Some(name) => refuse::hinted(form(), refuse::with_mark(&name)),
                            None => form(),
                        });
                    };
                    return Ok(Given::Entries(
                        self.kept(name, v)?.ok_or_else(form)?.to_vec(),
                    ));
                };
                if items.is_empty() && function == CALCS {
                    return Err(form());
                }
                let mut read = Vec::with_capacity(items.len());
                let mut places = Vec::with_capacity(items.len());
                for e in items {
                    if let Some(name) = marked_name(e.value()).filter(|_| e.name().is_none())
                        && let Some(kept) = self.kept(name, e.value())?
                    {
                        read.extend_from_slice(kept);
                        places.resize(read.len(), e.value().span());
                        continue;
                    }
                    if let Some(refused) = over(e.value()) {
                        return Err(refused);
                    }
                    let of = expression(e.value(), ExprPlace::Calculation);
                    let written = e.name().map(rtemis_r8_lang::Identifier::name);
                    // `set({age: double})`, a type in place of a calculation.
                    let word = name_alone(e.value());
                    let is_column =
                        |n: &str| table(before).is_some_and(|x| x.names().iter().any(|c| c == n));
                    if let (Some(column), Some(ty)) = (written, word)
                        && type_text::NAMES.contains(&&*ty)
                        && function == "set"
                        && !is_column(&ty)
                    {
                        return Err(refuse::type_as_calculation(column, &ty, e.value().span()));
                    }
                    let of = of.ok_or_else(|| {
                        let Some(name) = written else {
                            return form();
                        };
                        if let ValueKind::Nothing = e.value().kind() {
                            let held =
                                table(before).is_some_and(|x| x.names().iter().any(|c| c == name));
                            return refuse::no_calculation(name, e.value().span(), held);
                        }
                        refuse::argument(name, e.value().span(), "a calculation", "{n: n()}")
                    })??;
                    read.push((written.map(Into::into), of));
                    places.push(e.value().span());
                }
                // A call with a table refuses a name of two calculations with the columns.
                if function == CALCS
                    && let Some((i, RuleError { code, fault, .. })) = repeated_entry(&read)
                {
                    let at = places[i];
                    return Err(Refusal::Fault(Box::new(ParseFault { code, at, fault })));
                }
                return Ok(Given::Entries(read));
            }
            (Takes::Texts, Source::Written(v)) => {
                let ValueKind::Record(items) = v.kind() else {
                    return Err(form());
                };
                let mut read = Vec::with_capacity(items.len());
                for e in items {
                    let argument = name;
                    let name = e.name().ok_or_else(form)?.name();
                    if is_bare(e.value()) {
                        return Err(self.bare_text(argument, at, e.value(), run.text));
                    }
                    match self.strings(name, e.value(), e.value().span(), run)? {
                        Value::Constant(l) => read.push((Some(name.into()), l)),
                        other => unreachable!("strings, not {}", other.text()),
                    }
                }
                return Ok(Given::Entries(read));
            }
            (Takes::Facts, Source::Written(v)) => {
                let ValueKind::Record(items) = v.kind() else {
                    return Err(form());
                };
                let mut read = Vec::with_capacity(items.len());
                for e in items {
                    let column = e.name().ok_or_else(form)?.name();
                    let text = match e.value().kind() {
                        ValueKind::Expression(e) if matches!(e.kind(), ParsedExprKind::Missing) => {
                            Logic::Null
                        }
                        // The name of a column stands bare.
                        ValueKind::Expression(e)
                            if name == "of"
                                && matches!(e.kind(), ParsedExprKind::Path(n) if n.len() == 1) =>
                        {
                            let ParsedExprKind::Path(n) = e.kind() else {
                                return Err(form());
                            };
                            Logic::String(n[0].0.clone())
                        }
                        _ => match self.value(e.value(), run) {
                            Ok(Value::Constant(text @ Logic::String(_))) => text,
                            Err(Refusal::NotKnown) => return Err(Refusal::NotKnown),
                            // `unit = {crp: mg/L}`, a text without its quotes.
                            Err(_) if is_bare(e.value()) => {
                                return Err(self.bare_text(name, at, e.value(), run.text));
                            }
                            Err(why) => return Err(why),
                            Ok(_) => return Err(form()),
                        },
                    };
                    read.push((Some(column.into()), text));
                }
                return Ok(Given::Entries(read));
            }
            (Takes::Marks, Source::Written(v)) => {
                let ValueKind::Record(items) = v.kind() else {
                    return Err(form());
                };
                let mut read = Vec::with_capacity(items.len());
                for e in items {
                    let column = e.name().ok_or_else(form)?.name();
                    match self.value(e.value(), run) {
                        Ok(Value::Constant(on @ Logic::Bool(_))) => {
                            read.push((Some(column.into()), on));
                        }
                        Err(Refusal::NotKnown) => return Err(Refusal::NotKnown),
                        _ => return Err(form()),
                    }
                }
                return Ok(Given::Entries(read));
            }
            (Takes::Types, Source::Written(v)) => {
                let ValueKind::Record(items) = v.kind() else {
                    return Err(form());
                };
                let computed = before.iter().find_map(|(n, given, _)| match given {
                    Given::Entries(items) if n == "values" => Some(&**items),
                    _ => None,
                });
                let mut read: Vec<(Box<str>, FieldType)> = Vec::with_capacity(items.len());
                for e in items {
                    let written = e.name().ok_or_else(form)?;
                    let (column, at) = (written.name(), written.span());
                    let is_computed = |(n, _): &(Option<Box<str>>, _)| n.as_deref() == Some(column);
                    if computed.is_some_and(|items| items.iter().any(is_computed)) {
                        return Err(refuse::type_of_a_calculation(column, at));
                    }
                    read.push((
                        column.into(),
                        self.column_type(column, e.value(), run.text)?,
                    ));
                }
                return Ok(Given::Types(read));
            }
            (Takes::Constant, Source::Written(v)) if files::is_path(name) => {
                // `read_table(labs.csv)`, and a name whose value is no string. A name near
                // that of a string is a typing error in it.
                match self.value(v, run) {
                    Ok(value @ Value::Constant(Logic::String(_))) => value,
                    Ok(value @ (Value::File(_) | Value::Directory(_) | Value::Unknown))
                        if files::is_reader(function) =>
                    {
                        value
                    }
                    Err(why)
                        if !is_bare(v)
                            || matches!(why, Refusal::NotKnown)
                            || self.is_near_text(v) =>
                    {
                        return Err(why);
                    }
                    _ => {
                        let text = &run.text[at.start as usize..at.end as usize];
                        let example = match function {
                            "read" | "write" => "labs.r8d",
                            DIRECTORY => "runs/",
                            _ => "labs.csv",
                        };
                        return Err(refuse::not_a_path(name, at, text, example));
                    }
                }
            }
            (Takes::Column { many }, Source::Written(v)) => {
                // `select()` and `drop()`, whose declaration leaves the type open, and
                // `pairwise_cor()`, which takes the names selected.
                let selects = p.ty().is_none() || function == "pairwise_cor";
                let items = with_each(v).filter(|_| selects);
                match (items, table(before)) {
                    (Some(items), Some(x)) => {
                        let names = self.selected(items, x, run)?;
                        if let ([each], "pairwise_cor") = (items, function) {
                            a_pair_matched(each.span(), &names, run)?;
                        }
                        names
                    }
                    // The call refuses its `x`.
                    (Some(_), None) => Value::Constant(Logic::Array([].into())),
                    (None, _) => self.column_names(function, name, v, *many, before, run)?,
                }
            }
            (Takes::Strings, Source::Written(v)) => self.strings(name, v, at, run)?,
            (Takes::Table | Takes::Value, Source::Written(v)) => self.any_value(v, run)?,
            (_, Source::Written(v)) => self.value(v, run)?,
            (Takes::Table | Takes::Value, Source::Piped(v)) => v,
            (_, Source::Piped(v)) if v.is_sensitive() => {
                let written = &run.text[at.start as usize..at.end as usize];
                return Err(self.sensitive(written, at));
            }
            (_, Source::Piped(v)) => v.into_constant(),
        };
        if let Takes::Table | Takes::Value = takes {
            return Ok(Given::Value(value));
        }
        // A reader takes the value of a file as its path.
        if files::is_reader(function) && files::is_path(name) {
            match value {
                Value::Unknown => return Ok(Given::Value(value)),
                Value::File(_) | Value::Directory(_) => {
                    let path = self.path_to_read(function, &value, at, run)?;
                    return Ok(Given::Literal(Literal::Character(path)));
                }
                _ => {}
            }
        }
        let Value::Constant(l) = &value else {
            return Err(refuse::argument(name, at, "a constant", "10"));
        };
        let mut l = literal(l).expect("a constant");
        let Some(ty) = p.ty() else {
            // The one constant whose declaration states no type.
            let is_choice = matches!(l, Literal::Logical(_) | Literal::Character(_));
            if name == "descriptor" && !is_choice {
                return Err(refuse::not_a_descriptor(at, value.text()));
            }
            return Ok(Given::Literal(l));
        };
        let declarations = &*self.declarations;
        let mut cache = RuleCache::default();
        let options = Options::default();
        // A number written without a point is a double where the parameter takes one.
        if takes_doubles(ty) {
            to_doubles(&mut l);
        }
        let checked = check_argument_access(
            LiteralRef::new(&l),
            name,
            ty,
            declarations,
            &mut cache,
            options,
        );
        if checked.errors.is_empty() {
            return Ok(Given::Literal(l));
        }
        let context = Context::of(Site::Argument, "");
        let error = record(&checked.errors, &context, &NoObjects, declarations, SYNTAX);
        Err(Refusal::Record {
            error: Box::new(error),
            at,
        })
    }

    /// `(column, value, text) -> type`: the type that `v`, a value of `text`, states for the
    /// column `column`, or the refusal of its text, or of a type that no column has.
    fn column_type(&self, column: &str, v: &Written, text: &str) -> Result<FieldType, Refusal> {
        let at = v.span();
        // The spaces keep each place of a refusal that of the whole text.
        let alone = " ".repeat(at.start as usize) + &text[at.start as usize..at.end as usize];
        let ty = match rtemis_r8_parser::parse_type(&alone) {
            Ok(ty) => declared_type(&ty, self)?,
            Err(e) => match type_text::refused(&e) {
                TypeFault::Text(f) => return Err(Refusal::Fault(f)),
                TypeFault::Limit { .. } => unreachable!("limit"),
            },
        };
        match is_column_type(&ty) {
            true => Ok(ty),
            false => Err(refuse::not_a_column_type(column, at)),
        }
    }

    /// Whether `v` is a name that holds no value and is near one that holds a string.
    fn is_near_text(&self, v: &Written) -> bool {
        let ValueKind::Expression(e) = v.kind() else {
            return false;
        };
        let ParsedExprKind::Path(names) = e.kind() else {
            return false;
        };
        let [(name, _)] = &**names else { return false };
        let near = nearest(name, self.names()).and_then(|n| self.get(n));
        self.get(name).is_none() && matches!(near, Some(Value::Constant(Logic::String(_))))
    }

    /// The refusal of `v`, a text without its quotes in the record at `at` of the
    /// argument `name`, which suggests the record with the quotes.
    fn bare_text(&self, name: &str, at: SourceSpan, v: &Written, text: &str) -> Refusal {
        let part = |from: u32, to: u32| &text[from as usize..to as usize];
        let written = part(v.span().start, v.span().end);
        let value = SYNTAX.string(written);
        let (before, after) = (part(at.start, v.span().start), part(v.span().end, at.end));
        let (expected, _) = Takes::Facts.form(name).expect("a form");
        refuse::bare_text(name, at, expected, &format!("{before}{value}{after}"))
    }

    /// The suggestion to write the mark `@` before the name at `at`, an entry of a call, where
    /// the name holds calculations.
    fn unmarked(&self, at: SourceSpan, text: &str) -> Option<String> {
        let name = &text[at.start as usize..at.end as usize];
        let is_kept = matches!(self.get(name), Some(Value::Calculations(_)));
        is_kept.then(|| refuse::with_mark(name).text(SYNTAX))
    }

    /// The suggestion to name the calculation at `at`, an entry of the call of
    /// `a` over `x`, where the function computes it once it has a name.
    fn named_entry(&self, x: &Table, a: &Arguments, at: SourceSpan, text: &str) -> Option<String> {
        const NAME: &str = "new_name";
        let written = &text[at.start as usize..at.end as usize];
        let e = rtemis_r8_parser::parse(written).ok()?;
        let expr = from_parsed(&e, ExprPlace::Calculation, self).ok()?;
        let (by, settings) = (a.strings("by"), Settings::default());
        // No row decides whether the expression computes a column.
        let x = x.slice(0..0);
        let made = match a.entries("aggregates") {
            [] => x.assign(
                &[Assignment {
                    column: NAME,
                    values: Values::Expr(&expr),
                    ty: None,
                }],
                &by,
                &settings,
            ),
            _ => x.summarize(
                &[Aggregate {
                    name: NAME,
                    expr: &expr,
                    ty: None,
                }],
                &by,
                &settings,
            ),
        };
        made.ok()?;
        Some(format!(
            "write `{NAME}: {written}`, with a name that says what it holds"
        ))
    }

    /// The list of strings `v`, or of the one string `v`, for the parameter `name`.
    /// A bare name that the session does not hold and another constant are refused with
    /// what the call means.
    fn strings(
        &self,
        name: &str,
        v: &Written,
        at: SourceSpan,
        run: &mut Run<'_>,
    ) -> Result<Value, Refusal> {
        let refused = |found, write: &[&str]| Err(refuse::not_a_list(name, at, found, write));
        if let ValueKind::Expression(e) = v.kind()
            && let ParsedExprKind::Path(names) = e.kind()
        {
            let names: Vec<_> = names.iter().map(|(n, _)| &**n).collect();
            let bare = names.join(".");
            if self.get(&bare).is_none() {
                return refused(None, &[&bare]);
            }
        }
        // `[site]`, whose names the session does not hold, and a function of
        // columns, such as `each()`, which gives no list of names.
        if let Some(names) = names_of(v)
            && (names.iter()).any(|(n, is_name)| *is_name && self.get(n).is_none())
        {
            return refused(None, &names.iter().map(|(n, _)| &**n).collect::<Vec<_>>());
        }
        if matches!(v.kind(), ValueKind::Call(c) if c.expression().is_some())
            || with_each(v).is_some()
            || matches!(v.kind(), ValueKind::Expression(e) if matches!(e.kind(), ParsedExprKind::Call { .. }))
            || matches!(v.kind(), ValueKind::Record(_))
        {
            return refused(None, &["a"]);
        }
        let value = self.value(v, run)?;
        match &value {
            Value::Constant(Logic::Array(items))
                if items.iter().all(|l| matches!(l, Logic::String(_))) =>
            {
                Ok(value)
            }
            // One string is the list of it, for every parameter that takes a list.
            Value::Constant(one @ Logic::String(_)) => {
                Ok(Value::Constant(Logic::Array([one.clone()].into())))
            }
            _ => refused(Some(value.text()), &["a"]),
        }
    }
}

/// The text that the call `c` of `text` gives for the parameter `name` of
/// `params`: the argument of that name or of its position, and for the first
/// parameter the value before `|>`, `input`, where that is a name.
fn written(
    c: &Call,
    input: Option<SourceSpan>,
    params: &[ParamDef],
    name: &str,
    text: &str,
) -> Option<String> {
    let of = |at: SourceSpan| text[at.start as usize..at.end as usize].to_string();
    let named = |a: &&rtemis_r8_lang::Argument| a.name().is_some_and(|n| n.name() == name);
    if let Some(a) = c.arguments().iter().find(named) {
        return Some(of(a.value().span()));
    }
    let position = params.iter().position(|p| p.name() == name)?;
    let position = match input {
        Some(at) if position == 0 => return Some(of(at)).filter(|t| is_identifier(t)),
        Some(_) => position - 1,
        None => position.checked_sub(first_position(params, false))?,
    };
    let mut unnamed = c.arguments().iter().filter(|a| a.name().is_none());
    unnamed.nth(position).map(|a| of(a.value().span()))
}

/// Whether a call must give the parameter `p`.
pub(crate) fn is_required(p: &ParamDef) -> bool {
    !matches!(p, ParamDef::Full(d)
        if d.default.is_some() || d.host_default.is_some())
}

/// Whether the type `ty` of a parameter is that of a double or of several.
pub(crate) fn takes_doubles(ty: &FieldType) -> bool {
    match ty {
        FieldType::Double(_) => true,
        FieldType::Option { inner } | FieldType::AllowMissing { inner } => takes_doubles(inner),
        FieldType::Vec { element, .. } => takes_doubles(element),
        _ => false,
    }
}

/// Writes each integer of `l`, a constant or a list of them, as the double of its value.
pub(crate) fn to_doubles(l: &mut Literal) {
    match l {
        Literal::Integer(i) => *l = Literal::Double(Double::value(f64::from(*i))),
        Literal::List(items) => items.iter_mut().for_each(to_doubles),
        _ => {}
    }
}

/// The table of the first argument among `before`.
fn table(before: &[(String, Given, SourceSpan)]) -> Option<&Table> {
    match before.first() {
        Some((_, Given::Value(Value::Table(x)), _)) => Some(x),
        _ => None,
    }
}

/// The argument `how` of `c` where it writes one: `Some(None)` for a kind of
/// join that r8 names otherwise.
fn how(c: &Call) -> Option<Option<String>> {
    let named = |a: &&rtemis_r8_lang::Argument| a.name().is_some_and(|n| n.name() == "how");
    let a = c.arguments().iter().find(named)?;
    let ValueKind::Expression(e) = a.value().kind() else {
        return Some(None);
    };
    Some(match e.kind() {
        ParsedExprKind::String(s) if How::parse(s).is_some() => Some(format!("how = \"{s}\"")),
        _ => None,
    })
}

/// The items of the list `v`, each a string or a name, and whether it is a
/// name; `None` for another value.
fn names_of(v: &Written) -> Option<Vec<(String, bool)>> {
    let ValueKind::List(items) = v.kind() else {
        return None;
    };
    let item = |v: &Written| match v.kind() {
        ValueKind::Expression(e) => match e.kind() {
            ParsedExprKind::String(s) => Some((s.to_string(), false)),
            ParsedExprKind::Path(names) if names.len() == 1 => Some((names[0].0.to_string(), true)),
            _ => None,
        },
        _ => None,
    };
    items.iter().map(item).collect()
}

/// The bare names of `c`, each with its place.
fn names_in(c: &Call) -> Vec<(String, SourceSpan)> {
    let mut names = Vec::new();
    for a in c.arguments() {
        names_of_value(a.value(), &mut names);
    }
    names
}

/// Adds the names that the expressions of `v` read without `@` to `out`.
fn names_of_value(v: &Written, out: &mut Vec<(String, SourceSpan)>) {
    match v.kind() {
        ValueKind::Expression(e) => bare_names(e, out),
        ValueKind::Call(c) => c.expression().iter().for_each(|e| bare_names(e, out)),
        ValueKind::Record(entries) => entries.iter().for_each(|e| names_of_value(e.value(), out)),
        ValueKind::List(items) => items.iter().for_each(|v| names_of_value(v, out)),
        _ => {}
    }
}

/// The rule of a call of `rule()` with the arguments `a`. An empty description and an ID that
/// is no name of r8 are refused.
fn rule(a: &Arguments) -> Result<Value, Refusal> {
    let condition = |name| a.condition(name).map(|(l, _)| l.clone());
    let invariant = condition("condition").expect("a required argument");
    let made = build::rule(
        invariant,
        condition("when"),
        a.string("description"),
        a.string("id"),
    );
    let made = made.map_err(|why| Refusal::Record {
        at: why.argument().and_then(|n| a.place(n)).unwrap_or(a.at),
        error: Box::new(Diagnostic::message(&why, SYNTAX)),
    })?;
    Ok(Value::Rule(Box::new(made)))
}

/// Words the suggestion of `said`, a message or a refusal of the call `c` over a condition that
/// reads no column, for the condition as it is written.
fn of_a_column(said: &mut Diagnostic, c: &Call, arguments: &Arguments, text: &str) {
    if said.suggestions == [Suggestion::words(NoColumnRead::SUGGESTION)]
        && let (Some(Given::Value(Value::Table(x))), Some(at)) =
            (arguments.get("x"), arguments.place("rule"))
        && let Some(better) = of_no_column(c, x, at, text)
    {
        said.suggestions = vec![better];
    }
}

/// The suggestion for a condition at `at` of `text` that reads no column. `@age >= 18` over a
/// table `x` with the column `age` is written with the column, and for `@adult` alone, whose
/// comparison ran at the binding of the name, `rule()` keeps the condition itself; `None` for
/// another condition.
fn of_no_column(c: &Call, x: &Table, at: SourceSpan, text: &str) -> Option<Suggestion> {
    fn values(e: &ParsedExpr, out: &mut Vec<(String, SourceSpan)>) {
        match e.kind() {
            ParsedExprKind::SessionValue(names) => out.push((names[0].0.to_string(), e.span())),
            _ => e.operands().iter().for_each(|e| values(e, out)),
        }
    }
    let within = |v: &&Written| at.start <= v.span().start && v.span().end <= at.end;
    let mut written = c.arguments().iter().map(rtemis_r8_lang::Argument::value);
    let condition = written.find(within)?;
    let condition = condition_of_rule(condition).unwrap_or(condition);
    let mut names = Vec::new();
    values(condition.expression()?, &mut names);
    let written = &text[at.start as usize..at.end as usize];
    let alone = matches!(&names[..], [(_, of)] if *of == condition.span());
    let alone = alone.then(|| names[0].0.clone());
    names.retain(|(n, _)| x.names().iter().any(|c| c == n));
    let words = match (names.first(), alone) {
        (Some((name, _)), _) => {
            let name = name.clone();
            let of_columns = with_names(at, &names, text);
            format!("`{written}` reads the value `{name}`; write `{of_columns}` to read the column")
        }
        (None, Some(name)) => format!(
            "`@{name}` is one value for every row; save the condition itself, as in `{name} = rule(age >= 18)`"
        ),
        (None, None) => return None,
    };
    Some(Suggestion::words(words))
}

/// Whether `v` is a call of `rule()`.
pub(crate) fn is_rule(v: &Written) -> bool {
    matches!(v.kind(), ValueKind::Call(c) if c.namespace().is_none() && c.name().name() == RULE)
}

/// `value -> condition`: that of `rule(condition)` without another argument, which stands in
/// a call as the condition alone does: `filter(labs, rule(crp > 10))`.
pub(crate) fn condition_of_rule(v: &Written) -> Option<&Written> {
    let ValueKind::Call(c) = v.kind() else {
        return None;
    };
    match c.arguments() {
        [a] if is_rule(v) && a.name().is_none_or(|n| n.name() == "condition") => Some(a.value()),
        _ => None,
    }
}

/// `value -> braces`: those of `calcs({...})`, which stand in a call as the braces alone do.
pub(crate) fn entries_of_calcs(v: &Written) -> Option<&Written> {
    let ValueKind::Call(c) = v.kind() else {
        return None;
    };
    let is_calcs = c.namespace().is_none() && c.name().name() == CALCS;
    match c.arguments() {
        [a] if is_calcs && a.name().is_none_or(|n| n.name() == "calculations") => Some(a.value()),
        _ => None,
    }
}

/// `value -> name`: the name that `v` alone is, `summaries`.
fn name_alone(v: &Written) -> Option<String> {
    let mut names = Vec::new();
    names_of_value(v, &mut names);
    let (name, at) = names.pop()?;
    (at == v.span()).then_some(name)
}

/// `value -> name`: the name of the session that `v` alone reads, `summaries` of
/// `@summaries`.
fn marked_name(v: &Written) -> Option<&str> {
    let ValueKind::Expression(e) = v.kind() else {
        return None;
    };
    match e.kind() {
        ParsedExprKind::SessionValue(names) if names.len() == 1 => Some(&names[0].0),
        _ => None,
    }
}

/// The place of the first `count()` of `c` without an argument, for which `n()` stands.
fn count_of_rows(c: &Call) -> Option<SourceSpan> {
    fn of(e: &ParsedExpr) -> Option<SourceSpan> {
        let is_empty = matches!(e.kind(), ParsedExprKind::Call { op: Operator::Count, args } if args.is_empty());
        let inside = || e.operands().iter().find_map(of);
        is_empty.then(|| e.span()).or_else(inside)
    }
    fn of_value(v: &Written) -> Option<SourceSpan> {
        match v.kind() {
            ValueKind::Expression(e) => of(e),
            ValueKind::Call(c) => c.expression().as_ref().and_then(|e| of(e)),
            ValueKind::Record(entries) => entries.iter().find_map(|e| of_value(e.value())),
            _ => None,
        }
    }
    c.arguments().iter().find_map(|a| of_value(a.value()))
}

/// The place in `c` of what the refusal `error` of its operation on `x`, whose record is
/// `record`, is about: the name of `by` or the first other name that is no column and that
/// the record names, or the calculation that is refused.
fn faulty(
    c: &Call,
    x: &Table,
    a: &Arguments,
    error: &Error,
    record: &Diagnostic,
    session: &Session,
) -> Option<SourceSpan> {
    let is_computed = matches!(
        error.why(),
        TableError::NotComputed { .. } | TableError::NotChosen(_)
    );
    if !is_computed && !is_of_names(record) {
        return None;
    }
    if let TableError::NotComputed { why, .. } = error.why()
        && let NotComputed::Key(_) = &**why
    {
        return key_place(c, a, record);
    }
    let is_column = |n: &str| x.names().iter().any(|c| c == n);
    // `labs` of `filter(labs, crpp > 10)` names the table.
    let table = a.place("x");
    let mut names = names_in(c).into_iter();
    let text = message_text(record);
    let is_named = |n: &str| text.split('`').any(|t| t == n);
    let is_wrong =
        |(n, at): &(String, SourceSpan)| !is_column(n) && is_named(n) && Some(*at) != table;
    if let Some((_, at)) = names.find(is_wrong) {
        return Some(at);
    }
    let TableError::NotComputed { columns, why, .. } = error.why() else {
        return None;
    };
    // The calculations of `@summaries` stand at the place of its name.
    let times = |v: &Written| {
        let kept = marked_name(v).and_then(|n| session.get(n));
        let count = match kept {
            Some(Value::Calculations(kept)) => kept.len(),
            _ => 1,
        };
        std::iter::repeat_n(v.span(), count)
    };
    let mut entries = c.arguments().iter().flat_map(|a| {
        let v = entries_of_calcs(a.value()).unwrap_or(a.value());
        let items: Vec<_> = match v.kind() {
            ValueKind::Record(entries) => entries.iter().flat_map(|e| times(e.value())).collect(),
            _ if marked_name(v).is_some() => times(v).collect(),
            _ => Vec::new(),
        };
        items
    });
    let column = match &**why {
        NotComputed::Rule { at, .. } | NotComputed::Row { at, .. } => Some(columns.get(*at)?),
        // An entry without a name, which the core cannot name.
        NotComputed::Entry { .. } if columns.is_empty() => None,
        NotComputed::Entry { at, .. } => return entries.nth(*at),
        _ => return None,
    };
    let given = a.entries("values").iter().chain(a.entries("aggregates"));
    let by = a.strings("by");
    let mut of = entries.zip(given).filter(|(_, (name, expr))| {
        let own = || x.calculation_name(expr, &by, "R8::set").ok();
        let name = name.as_ref().map(ToString::to_string).or_else(own);
        name.as_ref() == column
    });
    of.next().map(|(at, _)| at)
}

/// The place in `c` of the key of its argument `by` that `record` received, and otherwise
/// that of the argument.
fn key_place(c: &Call, a: &Arguments, record: &Diagnostic) -> Option<SourceSpan> {
    let by = a.place("by")?;
    let received = record.received.as_ref().and_then(|r| r.text.as_deref());
    let mut keys = c.arguments().iter().filter(|v| v.value().span() == by);
    let ValueKind::List(items) = keys.next()?.value().kind() else {
        return Some(by);
    };
    let is_received = |v: &&Written| {
        matches!(v.kind(), ValueKind::Expression(e)
        if match e.kind() {
            ParsedExprKind::String(s) => Some(&**s) == received,
            ParsedExprKind::Path(names) => names.len() == 1 && Some(&*names[0].0) == received,
            _ => false,
        })
    };
    Some(items.iter().find(is_received).map_or(by, Written::span))
}

/// The date in the call `c` that stands without quotes, `2026-12-15`, which reads
/// as two subtractions.
fn subtracted_date<'a>(c: &Call, text: &'a str) -> Option<&'a str> {
    let call = &text[c.span().start as usize..c.span().end as usize];
    let is_part = |c: char| c.is_ascii_digit() || c == '-';
    // Every second part of a split at the quotes is outside a string.
    let outside = call.split('"').step_by(2);
    let mut words = outside.flat_map(|t| t.split(|c| !is_part(c)));
    words.find(|w| {
        let digits = |(i, c): (usize, char)| matches!(i, 4 | 7) == (c == '-');
        w.len() == 10 && w.char_indices().all(digits)
    })
}

/// The first entry of `c` that reads the column of an entry before it, that
/// column, and, for a `set()` of the entries alone, the call in two steps.
fn second_step<'a>(c: &'a Call, text: &str) -> Option<(&'a str, &'a str, Option<String>)> {
    let of = |a: SourceSpan, b: SourceSpan| &text[a.start as usize..b.end as usize];
    for a in c.arguments() {
        let ValueKind::Record(entries) = a.value().kind() else {
            continue;
        };
        for (i, e) in entries.iter().enumerate() {
            let mut names = Vec::new();
            match e.value().kind() {
                ValueKind::Expression(e) => bare_names(e, &mut names),
                ValueKind::Call(c) => c
                    .expression()
                    .iter()
                    .for_each(|e| bare_names(e, &mut names)),
                _ => {}
            }
            let Some(name) = e.name() else { continue };
            let before = entries[..i].iter().filter_map(|b| Some(b.name()?.name()));
            let mut before = before.filter(|b| names.iter().any(|(n, _)| n == b));
            let Some(read) = before.next() else { continue };
            let alone = c.name().name() == "set"
                && c.arguments()
                    .last()
                    .is_some_and(|l| l.value().span() == a.value().span());
            let steps = alone.then(|| {
                let first =
                    &text[c.span().start as usize..entries[i - 1].value().span().end as usize];
                let last = entries.last().expect("an entry");
                format!(
                    "{first}}}) |> set({{{}}})",
                    of(name.span(), last.value().span())
                )
            });
            return Some((name.name(), read, steps));
        }
    }
    None
}

/// `rename(patient = id)`, `rename(id = "patient")`, or `rename({patient: id})` as
/// r8 writes it, where one of the two names is a column.
fn renamed(c: &Call, columns: &[String], piped: bool, text: &str) -> Option<String> {
    let is_column = |n: &str| columns.iter().any(|c| c == n);
    let mut arguments = c.arguments().iter();
    let table = match piped {
        true => String::new(),
        false => {
            let at = arguments.next()?.value().span();
            format!("{}, ", &text[at.start as usize..at.end as usize])
        }
    };
    let mut pairs = Vec::new();
    for a in arguments {
        match (a.name(), a.value().kind()) {
            (Some(n), _) => pairs.push((n.name(), a.value())),
            (None, ValueKind::Record(entries)) => {
                for e in entries {
                    pairs.push((e.name()?.name(), e.value()));
                }
            }
            _ => return None,
        }
    }
    let (mut from, mut to) = (Vec::new(), Vec::new());
    for (given, v) in pairs {
        let ValueKind::Expression(e) = v.kind() else {
            return None;
        };
        let value = match e.kind() {
            ParsedExprKind::String(s) => s.to_string(),
            ParsedExprKind::Path(names) if names.len() == 1 => names[0].0.to_string(),
            _ => return None,
        };
        match (is_column(given), is_column(&value)) {
            (true, false) => (from.push(given.to_string()), to.push(value)),
            (false, true) => (from.push(value), to.push(given.to_string())),
            _ => return None,
        };
    }
    let list = |names: &[String]| {
        let names: Vec<&str> = names.iter().map(|n| &**n).collect();
        SYNTAX.call(&refuse::list(&names))
    };
    Some(format!("rename({table}{}, {})", list(&from), list(&to)))
}

/// The span from the start of `a` to the end of `b`.
fn join(a: SourceSpan, b: SourceSpan) -> SourceSpan {
    SourceSpan {
        start: a.start,
        end: b.end,
    }
}

/// The call at `call` of `text` without its argument at `argument`, and
/// without the comma beside it.
fn without(text: &str, call: SourceSpan, argument: SourceSpan) -> String {
    let before = text[call.start as usize..argument.start as usize].trim_end();
    let after = text[argument.end as usize..call.end as usize].trim_start();
    match before.strip_suffix(',') {
        Some(before) => format!("{before}{after}"),
        None => format!("{before}{}", after.trim_start_matches(',').trim_start()),
    }
}

/// The call `c` of `text` whose first argument is `table`, the value of the argument at
/// `argument`, before the others.
fn table_first(text: &str, c: &Call, argument: SourceSpan, table: SourceSpan) -> String {
    let of = |at: SourceSpan| &text[at.start as usize..at.end as usize];
    let others = without(text, c.span(), argument);
    let (function, others) = others.split_once('(').unwrap_or((&others, ")"));
    format!("{function}({}, {}", of(table), others.trim_start())
}

/// Whether `v` can be a table: a name, a call, or a pipeline.
fn is_value_of_name(v: &Written) -> bool {
    match v.kind() {
        ValueKind::Expression(e) => {
            matches!(
                e.kind(),
                ParsedExprKind::Path(_) | ParsedExprKind::SessionValue(_)
            )
        }
        v => matches!(v, ValueKind::Call(_) | ValueKind::Pipeline { .. }),
    }
}

/// The argument `descending` with the one column of `by` among `before`, or an example.
fn one_key(before: &[(String, Given, SourceSpan)]) -> String {
    let by = before.iter().find(|(n, ..)| n == "by");
    let one = match by {
        Some((_, Given::Literal(Literal::List(items)), _)) => match &**items {
            [Literal::Character(one)] => bare(one),
            _ => "crp".to_string(),
        },
        _ => "crp".to_string(),
    };
    format!("descending = {one}")
}

/// The arguments of `c` by the positions of `params`: the piped value and the
/// arguments by position in their order, then those by name. The record of
/// each argument that matches no parameter is that of a typed function's call.
pub(crate) fn matched<'a>(
    c: &'a Call,
    piped: Option<(Value, SourceSpan)>,
    params: &[ParamDef],
    positional: Option<usize>,
    function: &str,
    text: &str,
) -> Result<Vec<Option<(Source<'a>, SourceSpan)>>, Refusal> {
    let is_ours = function.starts_with("R8::");
    let positional = positional.unwrap_or(params.len());
    let mut given: Vec<Option<(Source, SourceSpan)>> = params.iter().map(|_| None).collect();
    let mut unmatched: Vec<(Unmatched, SourceSpan)> = Vec::new();
    // `select(age, x = labs)`, whose one argument by position names a column.
    let is_column = |first: &Written, x: &Written| {
        let written = |v: &Written| &text[v.span().start as usize..v.span().end as usize];
        let takes = params.get(1).map(Takes::of);
        matches!(takes, Some(Takes::Column { .. }))
            && c.arguments().iter().filter(|a| a.name().is_none()).count() == 1
            && written(first) != written(x)
    };
    // No parameter that an argument takes by name alone takes a calculation.
    let mut calculates = false;
    let mut next = first_position(params, piped.is_some());
    if let Some((value, at)) = piped {
        given[0] = Some((Source::Piped(value), at));
    }
    for a in c.arguments() {
        let v = a.value();
        let place = match a.name() {
            None if next < positional => {
                next += 1;
                Some(next - 1)
            }
            None => None,
            Some(n) => params.iter().position(|p| p.name() == n.name()),
        };
        let at = a.name().map_or(v.span(), |n| join(n.span(), v.span()));
        match place {
            Some(i) if given[i].is_some() => {
                let call = match &given[i] {
                    // The first argument by position was meant for the next one.
                    Some((Source::Written(first), _))
                        if i == 0
                            && is_ours
                            && (!is_value_of_name(first) || is_column(first, v)) =>
                    {
                        table_first(text, c, at, v.span())
                    }
                    _ => without(text, c.span(), at),
                };
                return Err(refuse::given_twice(params[i].name(), at, &call));
            }
            Some(i) => given[i] = Some((Source::Written(v), v.span())),
            None => {
                let text = &text[v.span().start as usize..v.span().end as usize];
                let argument = Unmatched {
                    name: a.name().map(|n| n.name().to_string()),
                    text: text.to_string(),
                };
                calculates |= a.name().is_none() && is_calculation(v);
                unmatched.push((argument, at));
            }
        }
    }
    let Some(&(_, at)) = unmatched.first() else {
        return Ok(given);
    };
    // The refusal lists the parameters that the shell reads.
    let is_read = |p: &&ParamDef| {
        files::is_carried(c.name().name(), p) && !matches!(Takes::of(p), Takes::Unread)
    };
    let names = |of: &[ParamDef]| {
        let read = of.iter().filter(is_read);
        read.map(|p| p.name().to_string()).collect::<Vec<_>>()
    };
    let (parameters, keyword) = params.split_at(positional);
    let is_given = |p: &&ParamDef| {
        let i = params.iter().position(|q| q.name() == p.name());
        i.is_some_and(|i| given[i].is_some())
    };
    let arguments: Vec<Unmatched> = unmatched.into_iter().map(|(a, _)| a).collect();
    let relation = Relation::CallArgumentsUnmatched {
        function: function.to_string(),
        parameters: names(parameters),
        keyword: names(keyword),
        given: (keyword.iter().filter(is_given))
            .map(|p| p.name().to_string())
            .collect(),
        received: unmatched_received(&arguments, SYNTAX),
        arguments,
    };
    let mut error = Diagnostic::refusal(&relation, SYNTAX);
    if calculates {
        error.suggestions.clear();
    }
    Err(Refusal::Record {
        error: Box::new(error),
        at,
    })
}

/// Whether `v` reads a column or calculates.
pub(crate) fn is_calculation(v: &Written) -> bool {
    match v.kind() {
        ValueKind::Expression(e) => matches!(
            e.kind(),
            ParsedExprKind::Path(_) | ParsedExprKind::Call { .. }
        ),
        ValueKind::Call(_) => true,
        _ => false,
    }
}

/// Whether `v` is a name or a path without its quotes, such as `labs.csv` or
/// `data/labs.csv`, which reads as a division.
fn is_bare(v: &Written) -> bool {
    fn names(e: &ParsedExpr) -> bool {
        match e.kind() {
            ParsedExprKind::Path(_) => true,
            ParsedExprKind::Call { op, args } => *op == Operator::Div && args.iter().all(names),
            _ => false,
        }
    }
    matches!(v.kind(), ValueKind::Expression(e) if names(e))
}

#[cfg(test)]
mod tests {
    use super::*;
    use rtemis_r8::rules::text::text as rule_text;
    use rtemis_r8_lang::{StatementKind, parse};

    /// A session in which a constant stands for the table `labs`: the arguments
    /// are read before a call takes its table.
    fn session() -> Session {
        let mut session = Session::new();
        let text = "labs = 0\nsites = 0\ncutoff = 10\nkeys = [\"site\"]\nkey = \"site\"";
        let mut out = crate::Transcript::default();
        session.run(text, &mut out).expect("a session");
        session
    }

    /// The arguments of the call `text`.
    fn arguments(text: &str) -> Arguments {
        let script = parse(text).expect(text);
        let StatementKind::Value(v) = script.statements()[0].kind() else {
            panic!("{text}")
        };
        let session = session();
        let sink = &mut crate::Transcript::default();
        let at = script.statements()[0].span();
        let run = &mut Run::new(text, at, sink);
        let arguments = match v.kind() {
            ValueKind::Call(c) => session.arguments(c, None, run),
            ValueKind::Pipeline { input, calls, .. } => {
                let value = session.value(input, run).expect(text);
                session.arguments(&calls[0], Some((value, input.span())), run)
            }
            _ => panic!("{text}"),
        };
        arguments.unwrap_or_else(|r| panic!("{}", r.failure(text).error.headline))
    }

    /// The core counts no row for a message that the call does not print.
    #[test]
    fn a_call_gives_the_core_its_verbosity() {
        let of = |text: &str| crate::tables::settings(&arguments(text)).verbosity;
        assert_eq!(of("labs |> filter(crp > 10, verbosity = 0)"), 0);
        assert_eq!(of("labs |> filter(crp > 10)"), 1);
    }

    /// The arguments of the call `text`, each as `name = value`.
    fn read(text: &str) -> Vec<String> {
        let given = arguments(text);
        let written = |(name, given, _): (String, Given, _)| {
            let value = match given {
                Given::Value(v) => v.text(),
                Given::Condition(l, _) => rule_text(&l),
                Given::Entries(items) => {
                    let items = items.iter().map(|(n, l)| {
                        let name = n.as_ref().map(|n| format!("{n}: "));
                        name.unwrap_or_default() + &rule_text(l)
                    });
                    items.collect::<Vec<_>>().join(", ")
                }
                Given::Types(items) => format!("{items:?}"),
                Given::Literal(l) => format!("{l:?}"),
            };
            format!("{name} = {value}")
        };
        given.given.into_iter().map(written).collect()
    }

    /// An argument by position, by name, and before `|>` is one argument, a
    /// constant default is given, and `nothing` leaves an argument out.
    #[test]
    fn arguments_match_the_declared_parameters() {
        let filter = ["x = 0", "rule = crp > 10", "verbosity = Integer(1)"];
        for text in [
            "filter(labs, crp > 10)",
            "labs |> filter(crp > @cutoff)",
            "labs |> filter(rule(crp > 10), n_threads = nothing)",
            "filter(rule = crp > 10, x = labs)",
        ] {
            assert_eq!(read(text), filter, "{text}");
        }
        let set = read("labs |> set({log_crp: log(crp), n: 1}, by = @keys)");
        assert_eq!(set[1], "values = log_crp: log(crp), n: 1");
        assert_eq!(set[2], "by = List([Character(\"site\")])");
        let join = read("labs |> join(sites, by = [site])");
        assert_eq!(join[1], "y = 0");
        assert!(
            join.contains(&"how = Character(\"left\")".to_string()),
            "{join:?}"
        );
        // One string is the list of it, as a session's value is.
        for text in [
            "[\"site\"]",
            "\"site\"",
            "@keys",
            "@key",
            "site",
            "[site]",
            "[@key]",
        ] {
            let select = read(&format!("labs |> select({text})"));
            assert_eq!(select[1], "columns = List([Character(\"site\")])");
        }
    }

    #[test]
    fn a_suggestion_takes_the_text_that_the_call_gives() {
        for (text, name, expected) in [
            ("labs |> drop([a])", "x", Some("labs")),
            ("filter(labs, a > 1) |> drop([a])", "x", None),
            ("drop(labs, [a])", "x", Some("labs")),
            ("drop(columns = [a], x = labs)", "x", Some("labs")),
            ("drop(labs, columns = [a])", "columns", Some("[a]")),
            ("drop(labs, [a])", "columns", Some("[a]")),
            ("labs |> drop([a])", "columns", Some("[a]")),
            ("drop(labs)", "columns", None),
        ] {
            let params = ["x", "columns"].map(|n| ParamDef::Name(n.to_string()));
            let script = parse(text).expect(text);
            let StatementKind::Value(v) = script.statements()[0].kind() else {
                panic!("{text}")
            };
            let found = match v.kind() {
                ValueKind::Call(c) => written(c, None, &params, name, text),
                ValueKind::Pipeline { input, calls, .. } => {
                    written(&calls[0], Some(input.span()), &params, name, text)
                }
                _ => panic!("{text}"),
            };
            assert_eq!(found.as_deref(), expected, "{text}");
        }
    }

    /// Every function that the shell names is declared, and the shell reads
    /// each of its required parameters.
    #[test]
    fn each_function_is_declared() {
        assert!(FUNCTIONS.is_sorted());
        let session = session();
        for f in FUNCTIONS {
            let (params, ..) = session.declaration(f).expect(f);
            for p in params {
                let required = matches!(p, ParamDef::Name(_))
                    || matches!(p, ParamDef::Full(p) if p.default.is_none()
                        && p.host_default.is_none());
                assert!(
                    !required || !matches!(Takes::of(p), Takes::Unread),
                    "{f}: {}",
                    p.name()
                );
            }
        }
    }
}

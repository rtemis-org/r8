//! The records of an argument related to another argument, to the table, or
//! to a function ([`Relation`]); of an operation of another interface that R8
//! provides through its own function ([`Operation`]); and of an error of a
//! function that R8 called for the user ([`Called`]).
//!
//! A relation's Received is the one object at fault, usually a name; a
//! conflict of arguments that each pass their types is a rule over the call's
//! arguments ([`crate::arguments::rules`]). An operation and a called function
//! are errors of state, without Expected and Received.

use super::call::{CallExpr, call, hole, reference, source};
use super::messages::declaration::StaleNames;
use super::messages::{FactError, FactProblem, FactSource, string_literal};
use super::{Condition, Object, PairKind, Received, Refusal, Severity, StateKind, Suggestion};
use crate::ir::{ImplKey, TypeRef};
use crate::problem::{Lit, Notation, Syntax, and_list, or_list};

/// The names `names`, each written by the syntax `s`.
fn names(names: &[String], s: &dyn Syntax) -> Vec<String> {
    names.iter().map(|n| s.name(n)).collect()
}

/// Whether each of the `arguments` without a parameter stands by position after
/// the names of columns that R8's function `function` takes last, as in
/// `select(x, "a", "b")` and `sort(x, "a", "b")`, so that it is one of them.
fn are_columns(function: &str, parameters: &[String], arguments: &[Unmatched]) -> bool {
    if arguments.is_empty() || arguments.iter().any(|a| a.name.is_some()) {
        return false;
    }
    let last = parameters.last().map(String::as_str);
    match function {
        "R8::sort" => last == Some("by"),
        _ => function.starts_with("R8::") && last == Some("columns"),
    }
}

/// What the host calls a sequence of names.
fn sequence(s: &dyn Syntax) -> &'static str {
    match s.notation() {
        Notation::R => "vector",
        Notation::R8 => "list",
    }
}

/// An argument of a call that matches no parameter, as the host gives it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Unmatched {
    /// Its name, where the call names it.
    pub name: Option<String>,
    /// The text of its value, as the host writes it.
    pub text: String,
}

impl Unmatched {
    /// The text of its value, cut at 40 characters.
    fn shown_text(&self) -> String {
        crate::message::cut_text(&self.text, 40)
    }

    /// The argument as a call of the host writes it: `name = value`, or the value.
    fn call_text(&self, s: &dyn Syntax) -> String {
        match &self.name {
            Some(n) => self.given_as(n, s),
            None => self.shown_text(),
        }
    }

    /// Its value as the argument of the parameter `parameter`.
    fn given_as(&self, parameter: &str, s: &dyn Syntax) -> String {
        s.argument(parameter, &source(&self.shown_text()))
    }
}

/// An argument of a call of one of R8's functions, given by its name, of a host that
/// hands over values and not the caller's code.
pub struct NamedArgument {
    /// Its name.
    pub name: String,
    /// Its value, where it is a text, a number, a logical value, nothing, or a list of
    /// texts.
    pub value: Option<CallExpr>,
    /// The class of its value, as the host names it.
    pub class: String,
}

impl NamedArgument {
    /// The argument with the text of its value: the value itself, and the class of an
    /// object or of a list of more than [`crate::problem::LISTED`] texts.
    fn unmatched(self, s: &dyn Syntax) -> Unmatched {
        let text = match self.value {
            Some(CallExpr::Vector(items)) if items.len() > crate::problem::LISTED => None,
            value => value.map(|v| s.call(&v)),
        };
        Unmatched {
            name: Some(self.name),
            text: text.unwrap_or_else(|| crate::diagnostic::call::data_object(&self.class)),
        }
    }
}

/// `(function, parameters, keyword, named, s) -> relation`: the
/// [`Relation::CallArgumentsUnmatched`] of a call of R8's function `function`, whose
/// arguments `named` hold one or more that match no parameter. `parameters` take an
/// argument by position or by name, and `keyword` by name alone.
pub fn arguments_unmatched(
    function: &str,
    parameters: Vec<String>,
    keyword: Vec<String>,
    named: Vec<NamedArgument>,
    s: &dyn Syntax,
) -> Relation {
    let (known, unknown): (Vec<_>, Vec<_>) = named
        .into_iter()
        .partition(|a| parameters.contains(&a.name) || keyword.contains(&a.name));
    let arguments: Vec<Unmatched> = unknown.into_iter().map(|a| a.unmatched(s)).collect();
    Relation::CallArgumentsUnmatched {
        function: format!("R8::{function}"),
        parameters,
        keyword,
        given: known.into_iter().map(|a| a.name).collect(),
        received: unmatched_received(&arguments, s),
        arguments,
    }
}

/// The description of the arguments `arguments` that match no parameter, the
/// Received of [`Relation::CallArgumentsUnmatched`]: each as the call writes
/// it in the syntax `s`.
pub fn unmatched_received(arguments: &[Unmatched], s: &dyn Syntax) -> Received {
    let written: Vec<String> = arguments
        .iter()
        .map(|a| format!("`{}`", a.call_text(s)))
        .collect();
    let text = match written.as_slice() {
        [one] => format!("the argument {one}"),
        _ => format!("the arguments {}", and_list(&written)),
    };
    Received {
        text: Some(text),
        ..Received::of(super::Object::Other)
    }
}

/// The refusal of a call of the typed function `function`, or of the method
/// `method` of the trait `function`, that does not give the argument of its
/// required parameter `parameter` ([`crate::ir::ParamDef::is_required`]):
/// [`Relation::CallArgumentMissing`], which names the parameter's type and
/// description. `None` where `docs` declares no such parameter. A host raises
/// the refusal of [`crate::table::argument_missing`], which words some of
/// R8's own parameters apart.
pub fn argument_missing(
    docs: &impl crate::rules::TypeLookup,
    function: &crate::name::QualifiedName,
    method: Option<&str>,
    parameter: &str,
    s: &dyn Syntax,
) -> Option<super::Diagnostic> {
    let (params, generic) = match method {
        None => (&docs.function_of(function)?.params, function.to_string()),
        Some(m) => (
            &docs
                .trait_of(function)?
                .methods
                .iter()
                .find(|d| d.name.as_str() == m)?
                .params,
            format!("{}::{m}", function.namespace),
        ),
    };
    let (ty, description) = match params.iter().find(|p| p.name() == parameter)? {
        crate::ir::ParamDef::Full(p) => (p.ty.as_ref(), &*p.description),
        crate::ir::ParamDef::Name(_) => (None, ""),
    };
    let relation = Relation::CallArgumentMissing {
        function: generic,
        parameter: parameter.to_string(),
        notation: ty.map(|t| crate::ir::notation::notation(t, s)),
        description: description.to_string(),
    };
    Some(super::Diagnostic::refusal(&relation, s))
}

/// `(function, argument) -> parameter`: the parameter of R8's function `function` that
/// means what the argument `argument` means in other software: `method` of R's `cor()` and
/// of pandas' `corr()` is the `coefficient` of `pairwise_cor()`, `on` of pandas' `merge()`
/// the `by` of `join()`, `subset` of its `drop_duplicates()` that of `deduplicate()`, and
/// `na.strings` of R's `read.csv()` and `na_values` of pandas' `read_csv()` the
/// `missing_strings` of `read_table()`.
pub fn argument_elsewhere(function: &str, argument: &str) -> Option<&'static str> {
    match (function, argument) {
        ("R8::pairwise_cor", "method") => Some("coefficient"),
        ("R8::pairwise_cor", "na.rm" | "na_rm") => Some("skip_missing"),
        ("R8::join", "on") | ("R8::deduplicate", "subset") => Some("by"),
        ("R8::read_table", "na.strings" | "na_strings" | "na_values" | "na") => {
            Some("missing_strings")
        }
        _ => None,
    }
}

/// `(function, argument, text) -> whether rows are left out`: what `use` of R's `cor()`,
/// whose value has the text `text`, asks of `pairwise_cor()`, whose `skip_missing` leaves
/// out the rows where a cell is missing; `None` for another argument.
pub fn skips_missing_elsewhere(function: &str, argument: &str, text: &str) -> Option<bool> {
    let rows = text.trim_matches(['"', '\'']);
    let is_use = (function, argument) == ("R8::pairwise_cor", "use");
    is_use.then(|| rtemis_r8_parser::is_of_complete_rows(rows))
}

/// What fixes an argument that matches no parameter.
#[derive(Debug, Clone, PartialEq, Eq)]
enum Fix {
    /// The full name of the one parameter after the positional ones, not
    /// given, that the argument's name begins.
    Full(String),
    /// The parameters that the argument's name begins, of which it names none.
    Prefix(Vec<String>),
    /// The parameter that means what the argument means in other software
    /// ([`argument_elsewhere()`]).
    Elsewhere(String),
    /// `skip_missing`, which is true, or left out, for the `use` of R's `cor()`
    /// ([`skips_missing_elsewhere()`]).
    SkipMissing(bool),
    /// The parameter whose name is nearest the argument's.
    Nearest(String),
    /// The inclusive bound `param` of a function whose bounds are inclusive,
    /// such as `type_integer()`, for the argument `exclusive_min` or
    /// `exclusive_max`; `value` is the bound one step inside, written as the
    /// argument writes its number (`1L` for `exclusive_min = 0L`), where the
    /// argument is one whole number, and `k + 1` or `k - 1` of its text `k`
    /// otherwise.
    Inclusive {
        /// `min` or `max`.
        param: String,
        /// The inclusive bound.
        value: Option<String>,
    },
    /// The parameter, after the positional ones and not given, that an
    /// argument without a name takes: the k-th such argument takes the k-th
    /// such parameter that no other argument's name begins.
    Name(String),
    /// None.
    None,
}

/// The inclusive bound for the argument `a`, named `exclusive_min` or
/// `exclusive_max`, of a function that takes `min` or `max` alone.
fn inclusive_fix(a: &Unmatched, keyword: &[String]) -> Option<Fix> {
    let (param, step) = match a.name.as_deref()? {
        "exclusive_min" => ("min", 1),
        "exclusive_max" => ("max", -1),
        _ => return None,
    };
    if !keyword.iter().any(|k| k == param) {
        return None;
    }
    let text = a.text.trim();
    let (digits, suffix) = text.strip_suffix('L').map_or((text, ""), |d| (d, "L"));
    let value = digits
        .parse::<i64>()
        .ok()
        .map(|k| format!("{}{suffix}", k + step));
    Some(Fix::Inclusive {
        param: param.to_string(),
        value,
    })
}

/// The fix of each argument of `arguments`, in order: `exclusive_min` or
/// `exclusive_max` of a function that takes `min` or `max` alone is the
/// inclusive bound one step inside; a name that begins the name of exactly
/// one parameter after the positional ones and not given is that parameter's
/// prefix; a name that begins several names them; another name has the
/// nearest parameter, if any; an argument without a name takes the next
/// parameter after the positional ones that the call leaves free, but a text
/// given to `rule()` takes `description`, its only argument of prose, and a list
/// given to `new_table_type()` takes `columns`.
fn unmatched_fixes(
    function: &str,
    parameters: &[String],
    keyword: &[String],
    given: &[String],
    arguments: &[Unmatched],
) -> Vec<Fix> {
    let mut free: Vec<&String> = keyword.iter().filter(|k| !given.contains(k)).collect();
    let mut fixes: Vec<Fix> = arguments
        .iter()
        .map(|a| {
            let Some(n) = &a.name else {
                return Fix::None;
            };
            if let Some(fix) = inclusive_fix(a, keyword) {
                return fix;
            }
            if let Some(p) = argument_elsewhere(function, n) {
                return Fix::Elsewhere(p.to_string());
            }
            if let Some(skips) = skips_missing_elsewhere(function, n, &a.text) {
                return Fix::SkipMissing(skips);
            }
            let begun: Vec<&String> = free
                .iter()
                .copied()
                .filter(|k| k.starts_with(n.as_str()))
                .collect();
            match begun.as_slice() {
                [one] => Fix::Full((*one).clone()),
                [] => crate::name::nearest(n, keyword.iter().chain(parameters).map(String::as_str))
                    .map_or(Fix::None, |p| Fix::Nearest(p.to_string())),
                many => Fix::Prefix(many.iter().map(|k| (*k).clone()).collect()),
            }
        })
        .collect();
    for fix in &fixes {
        if let Fix::Full(p) = fix {
            free.retain(|k| *k != p);
        }
    }
    for (fix, a) in fixes.iter_mut().zip(arguments) {
        if a.name.is_none() {
            // A text of `rule()`, and a list of `new_table_type()`, whose first
            // free parameter takes a type.
            let text = a.shown_text();
            let takes = match function {
                "R8::rule" if text.starts_with('"') => "description",
                "R8::new_table_type" if text.starts_with("list(") || text.starts_with('{') => {
                    "columns"
                }
                _ => "",
            };
            let at = free.iter().position(|p| *p == takes).unwrap_or(0);
            *fix = match at < free.len() {
                true => Fix::Name(free.remove(at).clone()),
                false => Fix::None,
            };
        }
    }
    fixes
}

/// What a typed function lacks that `map()` needs.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum MapNeed {
    /// A first parameter that declares its type, which takes each item.
    ItemType,
    /// A return type, whose container collects the results.
    ReturnType,
    /// `args` without the parameter that takes each item.
    ItemNotInArgs,
    /// A return type of one value of a column, over the columns of a table.
    ScalarReturn,
}

/// An argument that is a list by column: each element holds what the call takes
/// for the column that names it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ColumnArgument {
    /// `missing_strings_in`, the texts of the missing cells of each column.
    NaStringsIn,
    /// `recode_in`, the values that the texts of each column read as.
    RecodeIn,
    /// `limits_in`, the factors of the limits of each column.
    LimitsIn,
    /// `types`, the type of each column.
    Types,
}

impl ColumnArgument {
    /// Every argument.
    pub const ALL: [ColumnArgument; 4] = [
        ColumnArgument::NaStringsIn,
        ColumnArgument::RecodeIn,
        ColumnArgument::LimitsIn,
        ColumnArgument::Types,
    ];

    /// The argument's name.
    pub fn name(self) -> &'static str {
        match self {
            ColumnArgument::NaStringsIn => "missing_strings_in",
            ColumnArgument::RecodeIn => "recode_in",
            ColumnArgument::LimitsIn => "limits_in",
            ColumnArgument::Types => "types",
        }
    }

    /// The argument of the name `name`.
    pub fn from_name(name: &str) -> Option<ColumnArgument> {
        ColumnArgument::ALL.into_iter().find(|a| a.name() == name)
    }

    /// Whether an element holds one value, so that two elements of one column
    /// do not join into one.
    fn is_one_value(self) -> bool {
        matches!(self, ColumnArgument::LimitsIn | ColumnArgument::Types)
    }

    /// A value of the argument, which a suggestion shows.
    fn example(self) -> CallExpr {
        let (column, value) = match self {
            ColumnArgument::NaStringsIn => ("age", CallExpr::from("-99")),
            ColumnArgument::RecodeIn => ("crp", call("c", &[("<0.1", CallExpr::Double(0.1))])),
            ColumnArgument::LimitsIn => {
                let above = [("above", CallExpr::Double(1.0))];
                ("ferritin", call("R8::limits", &above))
            }
            ColumnArgument::Types => ("age", call("R8::integer", &[])),
        };
        call("list", &[(column, value)])
    }
}

/// Whose column a new name takes.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ColumnOf {
    /// A column of the table.
    Table,
    /// A key column of a summary.
    Keys,
}

/// The form of an index that the caller means, where the index reads a column
/// of the table as a variable of the host ([`Relation::IndexReadsColumn`]), by
/// what the caller wrote: a condition on rows, or the names of columns in
/// `x[i]` or in `x[, j]`. List-style and matrix-style indexing are R's
/// terms for `x[i]` and `x[i, j]` of a data frame (R's `` ?`[.data.frame` ``).
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum IndexForm {
    /// A condition on rows, which the rule of the index states.
    Rule {
        /// The index's code: the host's text of the expression that the
        /// caller wrote, converted by the host (`deparse()` in R), which the
        /// core writes unchanged inside the rule.
        code: String,
    },
    /// The names of columns in `x[i]`, list-style indexing.
    OneIndex,
    /// The names of columns in `x[, j]`, matrix-style indexing.
    ColumnIndex,
}

impl IndexForm {
    /// The form that the facts `f` give: `form`, one of `rule`,
    /// `list`, and `matrix`, and for `rule` the index's `code`.
    pub fn of_facts(f: &dyn FactSource) -> Result<IndexForm, FactError> {
        match f.string("form")?.as_str() {
            "rule" => Ok(IndexForm::Rule {
                code: f.string("code")?,
            }),
            "list" => Ok(IndexForm::OneIndex),
            "matrix" => Ok(IndexForm::ColumnIndex),
            _ => Err(FactError {
                key: f.key().to_string(),
                fact: "form".to_string(),
                problem: FactProblem::Unknown,
            }),
        }
    }

    /// The Expected of the index that reads the columns `names`, in the
    /// syntax `s`: the rule of a condition on rows, or the names as a vector
    /// of strings, inside the host's `x[i]` or `x[, j]` where `s` writes one
    /// ([`HostAction::IndexByNames`](crate::problem::action::HostAction)) and
    /// alone otherwise.
    fn expected(&self, names: &[String], s: &dyn Syntax) -> String {
        use crate::problem::action::HostAction;
        let matrix = match self {
            IndexForm::Rule { code } => {
                let rule = call("R8::rule", &[("", source(code))]);
                return format!("a rule for a condition on columns, {}", s.call(&rule));
            }
            IndexForm::OneIndex => false,
            IndexForm::ColumnIndex => true,
        };
        let indexed = s.action(&HostAction::IndexByNames {
            names: names.to_vec(),
            matrix,
        });
        let written = indexed.unwrap_or_else(|| s.call(&CallExpr::from(names)));
        format!("the names of columns, {written}")
    }
}

/// An argument related to another argument, to the table, or to a function.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Relation {
    /// A new name that a column has: `rownames_to`, or a summary named as a
    /// key column.
    ColumnExists {
        /// The argument that names it.
        argument: String,
        /// The name.
        name: String,
        /// Whose column has it.
        of: ColumnOf,
        /// The name, as the host describes it.
        received: Received,
    },
    /// A name that an argument holds twice.
    NameRepeated {
        /// The argument.
        argument: String,
        /// The name.
        name: String,
        /// The name, as the host describes it.
        received: Received,
    },
    /// Two or more elements of an argument that is a list by column, named by
    /// one column.
    ColumnNamedTwice {
        /// The argument.
        argument: ColumnArgument,
        /// The column.
        name: String,
        /// The number of these elements.
        count: u64,
        /// The texts of these elements, in order, where each holds texts,
        /// which one element holds together.
        texts: Option<Vec<String>>,
    },
    /// An element without a name of an argument that is a list by column.
    ElementUnnamed {
        /// The argument.
        argument: ColumnArgument,
        /// The element's position, from 0.
        position: u64,
        /// The element, as the host describes it.
        received: Received,
    },
    /// An entry of `values` that is null.
    ColumnNull {
        /// The column.
        name: String,
        /// The entry, as the host describes it.
        received: Received,
    },
    /// `by` without an entry that aggregates the rows of its groups.
    ByWithoutAggregate {
        /// `by`, as the host describes it.
        received: Received,
    },
    /// `by` for a map over a list or a vector.
    ByOfItems {
        /// `x`, as the host describes it.
        received: Received,
    },
    /// `by` for a map over a table's columns of a function that returns a column.
    ByOfColumns {
        /// The typed function, by its qualified name.
        function: String,
        /// The key columns.
        keys: Vec<String>,
        /// `by`, as the host describes it.
        received: Received,
    },
    /// The columns that a mapped function returned differ in length.
    MapLengths {
        /// The typed function, by its qualified name.
        function: String,
        /// The first column, and the number of the values returned for it.
        first: (String, u64),
        /// The first column of another number of values.
        other: (String, u64),
    },
    /// `columns` of a read of a `.r8d` file whose value is not a table.
    ColumnsOfNoTable {
        /// The type of the file's value, qualified.
        type_name: String,
        /// `columns`, as the host describes it.
        received: Received,
    },
    /// `args` of a map over a table's columns, whose expression holds its
    /// arguments.
    ArgsOfTable {
        /// `args`, as the host describes it.
        received: Received,
    },
    /// An argument without a name, of a function whose arguments in `...` are
    /// taken by their names, such as `r8theme()`.
    ArgumentUnnamed {
        /// The function, by its qualified name.
        function: String,
        /// The argument's position, from 1.
        position: u64,
        /// What the names of the arguments are, such as `a role`.
        named_by: String,
        /// The argument, as the host describes it.
        received: Received,
    },
    /// A regular expression that does not compile, of the argument
    /// `argument`.
    PatternInvalid {
        /// The argument, such as `pattern`.
        argument: String,
        /// The pattern.
        pattern: String,
        /// The pattern, as the host describes it.
        received: Received,
    },
    /// A time zone that the IANA database bundled in R8 does not name,
    /// spelled as that database spells it, of the argument `argument` of
    /// `function`, or of the values `argument` where `of_values` is set.
    ZoneUnknown {
        /// The function, by its qualified name, such as `R8::type_posixct`.
        function: String,
        /// The argument, such as `zone`.
        argument: String,
        /// Whether the zone is that of the values `argument`, such as the
        /// `tzone` of an R `POSIXct`, in place of an argument that names one.
        of_values: bool,
        /// The zone as given.
        zone: String,
        /// The database's name nearest to `zone` (`zone::nearest()`).
        nearest: Option<String>,
        /// The zone, as the host describes it.
        received: Received,
    },
    /// `type_factor()` without its levels: a factor's levels are part of its
    /// type.
    FactorLevelsMissing {
        /// The levels, as the host describes them: its null.
        received: Received,
    },
    /// A name in `args` that is no parameter of the function mapped.
    UnknownParameter {
        /// The typed function, by its qualified name.
        function: String,
        /// The name.
        name: String,
        /// The function's parameters after the first.
        parameters: Vec<String>,
        /// The name, as the host describes it.
        received: Received,
    },
    /// A typed function that `map()` cannot call on each item.
    NotMappable {
        /// The typed function, by its qualified name.
        function: String,
        /// What it lacks.
        need: MapNeed,
        /// The parameter that takes each item, for [`MapNeed::ItemNotInArgs`].
        item: Option<String>,
        /// The declared return type in notation, for
        /// [`MapNeed::ScalarReturn`], which Received states.
        returns: Option<String>,
        /// The function, as the host describes it.
        received: Received,
    },
    /// Neither `type` nor `rules` given to a check.
    TypeAndRulesNull {
        /// The function, by its qualified name, such as `R8::check`.
        function: String,
        /// `type`, as the host describes it.
        received: Received,
    },
    /// An ID of a rule given that a rule of the type has.
    RuleIdRepeated {
        /// The ID.
        id: String,
        /// The ID, as the host describes it.
        received: Received,
    },
    /// The name of a rule in a list of rules that is not an R8 name.
    RuleNameInvalid {
        /// The argument.
        argument: String,
        /// The name.
        name: String,
        /// Why it is not an R8 name.
        why: String,
        /// The name, as the host describes it.
        received: Received,
    },
    /// A rule named in a list of rules that has an ID of its own.
    RuleNamedWithId {
        /// The argument.
        argument: String,
        /// The name.
        name: String,
        /// The rule's ID.
        id: String,
        /// The name, as the host describes it.
        received: Received,
    },
    /// A rule with `when` combined with another.
    RuleWithWhen {
        /// The operator, such as `&`.
        operator: String,
        /// Whether the rule stands after the operator.
        is_after: bool,
        /// The rule, as the host describes it.
        received: Received,
    },
    /// An operand of R's `%??%` outside `calc()` and `rule()` that it does not take.
    CoalesceOutsideRule {
        /// Whether the operand is the replacement, after the operator.
        is_replacement: bool,
        /// The operand, as the host describes it.
        received: Received,
    },
    /// A package of `load` that is not installed.
    PackageNotInstalled {
        /// The package.
        package: String,
        /// The name, as the host describes it.
        received: Received,
    },
    /// The text of a document that is not valid UTF-8.
    JsonNotUtf8 {
        /// The text, as the host describes it.
        received: Received,
    },
    /// A type that is not an ancestor of a value's type.
    NotAncestor {
        /// The type, by its qualified name.
        target: String,
        /// The value's type, by its qualified name.
        source: String,
        /// The ancestors of the value's type.
        ancestors: Vec<String>,
        /// The type, as the host describes it.
        received: Received,
    },
    /// A stale type.
    TypeStale {
        /// The type, by its qualified name.
        type_name: String,
        /// The ancestor that changed, by its qualified name.
        parent: String,
        /// The stale types between them, the type's parent first.
        through: Vec<String>,
        /// The type or the value, as the host describes it.
        received: Received,
    },
    /// A type that the lookup consulted does not hold.
    UnknownType {
        /// The type, by its qualified name, or an enum's variant as
        /// `ns::Enum@Variant`.
        type_name: String,
        /// The kind of the lookup consulted, which the headline, Expected,
        /// and the suggestion state.
        lookup: LookupKind,
        /// The loaded package that declares the type and did not register it,
        /// where the host has one.
        package: Option<String>,
        /// The type object, as the host describes it.
        received: Received,
    },
    /// A value whose type object is in no loaded namespace.
    TypeObjectNotLoaded {
        /// The type, by its qualified name.
        type_name: String,
        /// As in [`Relation::UnknownType`].
        package: Option<String>,
        /// The value, as the host describes it.
        received: Received,
    },
    /// An object of the class of an R8 value that is not one.
    ValueWithoutIdentity {
        /// The object, as the host describes it.
        received: Received,
    },
    /// An argument of `explain()` that is not a call of a table function that
    /// it explains.
    ExplainCall {
        /// The argument, as the host describes it.
        received: Received,
    },
    /// A typed function with parameters that a document cannot hold.
    FunctionNotDocumented {
        /// The function, by its qualified name.
        function: String,
        /// The parameters.
        parameters: Vec<String>,
        /// The function, as the host describes it.
        received: Received,
    },
    /// The arguments of a call that match no parameter: of a call document,
    /// or of a call whose arguments after the positional parameters match
    /// their parameters by full name alone.
    CallArgumentsUnmatched {
        /// The function, by its qualified name, of R8's functions by their
        /// names in the namespace `R8`, such as `R8::set`.
        function: String,
        /// Its parameters that take an argument by position or by name; of a
        /// call document, all of them.
        parameters: Vec<String>,
        /// Its parameters after the positional ones, which take an argument by
        /// its full name alone.
        keyword: Vec<String>,
        /// The parameters of `keyword` that the call gives.
        given: Vec<String>,
        /// The arguments that match no parameter, in the order of the call;
        /// empty for a call document, whose `received` describes them.
        arguments: Vec<Unmatched>,
        /// The arguments, as the host describes them ([`unmatched_received`]
        /// where `arguments` holds them).
        received: Received,
    },
    /// A parameter without a default whose argument a call of a typed function
    /// or method does not give ([`argument_missing`]).
    CallArgumentMissing {
        /// The function, by its qualified name, of R8's functions by their
        /// names in the namespace `R8`, such as `R8::join_asof`; of a method,
        /// its generic in the namespace of its trait.
        function: String,
        /// The parameter.
        parameter: String,
        /// Its type, in notation ([`crate::ir::notation::notation`]); `None`
        /// for a parameter without a type.
        notation: Option<String>,
        /// Its description; empty where it has none.
        description: String,
    },
    /// A rule after the comma of an index of a table.
    RuleAfterComma {
        /// The rule, as the host describes it.
        received: Received,
    },
    /// A condition of an index of rows that is missing in rows.
    ConditionMissing {
        /// The rows where it is missing.
        rows: u64,
        /// The condition, as the host writes it.
        condition: String,
        /// The condition's values, as the host describes them.
        received: Received,
    },
    /// A name of `context` that is no pending context field.
    ContextUnknown {
        /// The value's type, by its qualified name.
        type_name: String,
        /// The name.
        name: String,
        /// The pending context fields.
        pending: Vec<String>,
        /// The name, as the host describes it.
        received: Received,
    },
    /// A name that is no field of a value's type.
    UnknownField {
        /// The type, by its qualified name, and its variant after `@`.
        type_name: String,
        /// The name.
        name: String,
        /// The type's fields.
        fields: Vec<String>,
        /// The name, as the host describes it.
        received: Received,
    },
    /// New values of fields whose number differs from the fields'.
    ValuesCount {
        /// The fields of the index.
        fields: u64,
        /// The values.
        values: u64,
        /// The values, as the host describes them.
        received: Received,
    },
    /// New values of fields named otherwise than the fields of the index.
    ValuesNames {
        /// The fields of the index.
        fields: Vec<String>,
        /// The values, as the host describes them.
        received: Received,
    },
    /// The result of a From impl that is no value of its target.
    FromImplResult {
        /// The source that the impl names: a qualified type name, a class, or
        /// a base kind.
        source: String,
        /// The target, by its qualified name.
        target: String,
        /// The result, as the host describes it.
        received: Received,
    },
    /// An index that reads a column of the table as a variable of the host.
    IndexReadsColumn {
        /// The columns that the index reads, the first named in the headline.
        names: Vec<String>,
        /// The form of the index that the caller means.
        form: IndexForm,
        /// The index, as the host describes it.
        received: Received,
    },
    /// A name that is no variant of an enum.
    UnknownVariant {
        /// The enum, by its qualified name.
        type_name: String,
        /// The name.
        name: String,
        /// The variants.
        variants: Vec<String>,
        /// The name, as the host describes it.
        received: Received,
    },
    /// An enum given where a function reads the rules of one declaration: the
    /// rules of an enum belong to its variants.
    RulesOfEnum {
        /// The enum, by its qualified name.
        type_name: String,
        /// The variants.
        variants: Vec<String>,
        /// The enum, as the host describes it.
        received: Received,
    },
    /// A value with fields that `resolve()` has not filled.
    PendingFields {
        /// The value's type, by its qualified name.
        type_name: String,
        /// The fields and who fills each, `context` or `computed`.
        fields: Vec<(String, String)>,
        /// The value, as the host describes it.
        received: Received,
    },
    /// The result of a `PartialOrd` impl other than an ordering.
    PartialCmpResult {
        /// The type, by its qualified name.
        type_name: String,
        /// The result, as the host describes it.
        received: Received,
    },
    /// The result of a replacement method that is no value of its argument's
    /// type.
    ReplacementType {
        /// The method, as the host writes it, such as ``method `lo<-` of
        /// `demo::Bounds` ``.
        what: String,
        /// The argument's type, by its qualified name.
        type_name: String,
        /// The result, as the host describes it.
        received: Received,
    },
    /// A table that breaks its type or its rules, at a validation.
    ReportInvalid {
        /// The table, as the call names it.
        name: String,
        /// The table, as the host describes it.
        received: Received,
    },
    /// A data frame with row names other than 1 to n.
    RownamesRefused {
        /// The data frame, as the host describes it.
        received: Received,
    },
    /// A column of a table constructor without a name.
    ColumnWithoutName {
        /// The constructor, by its qualified name.
        constructor: String,
        /// The columns, as the host describes them.
        received: Received,
    },
    /// The result of an impl of `format_line` that is no one-line text: not
    /// one string, or a string with a line break.
    FormatLineResult {
        /// The type of the impl, by its qualified name.
        type_name: String,
        /// The result, as the host describes it.
        received: Received,
    },
    /// The columns of an impl of `Tabular` that are no named list.
    TabularColumnsResult {
        /// The classes of the object.
        classes: Vec<String>,
        /// The result, as the host describes it.
        received: Received,
    },
    /// A conversion between instants and civil date-times that the zone
    /// refuses for values of `x`: a civil date-time that the zone's clocks
    /// skip or show twice, or a result outside the range of a date-time
    /// (`civil::Refusal`).
    ReadingRefused {
        /// The function, by its qualified name, such as `R8::as_instant`.
        function: String,
        /// The zone.
        zone: String,
        /// The position of the first value refused, from 0.
        index: usize,
        /// The first value refused, as text.
        value: String,
        /// Why the zone refuses it.
        refusal: crate::civil::Refusal,
        /// The number of values refused.
        count: usize,
        /// `x`, as the host describes it.
        received: Received,
    },
    /// Texts of `x` that read as no civil date-time (`civil::parse()`).
    CivilTextInvalid {
        /// The function, by its qualified name, such as `R8::as_civil`.
        function: String,
        /// The position of the first text refused, from 0.
        index: usize,
        /// The first text refused.
        text: String,
        /// The number of texts refused.
        count: usize,
        /// `x`, as the host describes it.
        received: Received,
    },
    /// A conversion between instants and civil date-times given no zone,
    /// where the instants state none (`instants`) or the values are civil
    /// date-times.
    ZoneRequired {
        /// The function, by its qualified name, such as `R8::as_civil`.
        function: String,
        /// Whether `x` holds instants whose zone is unset; civil date-times
        /// otherwise.
        instants: bool,
        /// `x`, as the host describes it.
        received: Received,
    },
    /// A zone given for values that read the same in every zone: the texts
    /// of civil date-times, or civil date-times.
    ZoneNotApplicable {
        /// The function, by its qualified name, such as `R8::as_civil`.
        function: String,
        /// `x`, as the host describes it.
        received: Received,
    },
}

/// The element `index`, from 0, of the vector of scalars `argument`, as the
/// host writes it: `` `x[3]` `` in R.
fn element(argument: &str, index: usize, s: &dyn Syntax) -> String {
    use crate::problem::{Held, Segment};
    s.path(&[
        Segment::Field(argument.to_string()),
        Segment::Element(index as u64, Held::Unboxed),
    ])
}

/// The sentence that counts the values refused beyond the first: empty for
/// one, ` 3 values of `x` are refused.` for three.
fn more_refused_sentence(count: usize, nouns: &str, s: &dyn Syntax) -> String {
    if count > 1 {
        format!(" {count} {nouns} of {} are refused.", s.name("x"))
    } else {
        String::new()
    }
}

/// The kind of a [`crate::rules::TypeLookup`] that a refusal of an unknown
/// type consulted, as the message states it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum LookupKind {
    /// The registry of a host's session, which its packages fill.
    Registry,
    /// The declarations of IR documents that the call gives.
    Documents,
    /// The declarations that a `.r8d` file holds.
    File,
}

impl Relation {
    /// The refusal of `received`, the result of the impl of `R8::From` that
    /// `key` names.
    pub fn from_impl_result(key: &ImplKey, received: Received) -> Relation {
        Relation::FromImplResult {
            source: key.type_args.first().map_or_else(String::new, |t| match t {
                TypeRef::HostClass { class, .. } => class.clone(),
                other => other.to_string(),
            }),
            target: key.target.to_string(),
            received,
        }
    }

    /// The refusal `unknown_type` of the type object of `type_name`, a
    /// qualified name or `ns::Enum@Variant`, whose type the registry does not
    /// hold.
    pub fn unknown_type(type_name: &str) -> Relation {
        Relation::unknown_type_in(type_name, LookupKind::Registry)
    }

    /// `(type_name, lookup) -> Relation`: the refusal `unknown_type` of the
    /// type `type_name`, which the lookup of the kind `lookup` does not hold.
    pub fn unknown_type_in(type_name: &str, lookup: LookupKind) -> Relation {
        Relation::UnknownType {
            type_name: type_name.to_string(),
            lookup,
            package: None,
            received: Received {
                class: Some(type_name.to_string()),
                ..Received::of(Object::Type)
            },
        }
    }

    /// The refusal `unknown_type` of `type_name`, with the loaded package
    /// that declares it and did not register it, where one does.
    pub fn unregistered_type(type_name: &str, package: Option<String>) -> Relation {
        let mut r = Relation::unknown_type(type_name);
        if let Relation::UnknownType { package: held, .. } = &mut r {
            *held = package;
        }
        r
    }

    /// The code `unknown_type` and the message of [`Relation::unknown_type`]
    /// in the syntax `s`, its headline and its suggestion as one clause, for
    /// a fault that the binding reports as a code and a message: a C service
    /// of a Rust-stored type, or the build of a value that a stream gave.
    pub fn unknown_type_fault(type_name: &str, s: &dyn Syntax) -> (&'static str, String) {
        let r = Relation::unknown_type(type_name);
        let fix: Vec<String> = r.suggestions(s).iter().map(|x| x.text(s)).collect();
        let head = r.headline(s);
        let head = head.trim_end_matches('.');
        ("unknown_type", format!("{head}; {}", fix.join("; ")))
    }
}

/// The suggestion for a type that neither a loaded package nor the session
/// declares.
fn load_or_declare(type_name: &str) -> Suggestion {
    Suggestion::words(format!(
        "load the package that declares `{type_name}`, or declare it"
    ))
}

/// The lengths of two columns, `3 for `crp` and 2 for `age``.
fn lengths_text(first: &(String, u64), other: &(String, u64), s: &dyn Syntax) -> String {
    let [first, other] = [first, other]
        .map(|(name, n)| format!("{} for {}", crate::message::group_digits(*n), s.name(name)));
    format!("{first} and {other}")
}

impl Refusal for Relation {
    fn code(&self) -> String {
        match self {
            Relation::ColumnExists { .. } => "column_exists",
            Relation::NameRepeated { .. } | Relation::ColumnNamedTwice { .. } => "name_repeated",
            Relation::ColumnNull { .. } => "column_null",
            Relation::ByWithoutAggregate { .. } => "by_without_aggregate",
            Relation::ByOfItems { .. } => "by_of_items",
            Relation::ByOfColumns { .. } => "by_of_columns",
            Relation::MapLengths { .. } => "map_lengths",
            Relation::ColumnsOfNoTable { .. } => "columns_of_no_table",
            Relation::ArgsOfTable { .. } => "args_of_table",
            Relation::ArgumentUnnamed { .. } | Relation::ElementUnnamed { .. } => {
                "argument_unnamed"
            }
            Relation::PatternInvalid { .. } => "pattern_invalid",
            Relation::ZoneUnknown { .. } => "zone_unknown",
            Relation::FactorLevelsMissing { .. } => "factor_levels_missing",
            Relation::UnknownParameter { .. } => "unknown_parameter",
            Relation::NotMappable { .. } => "not_mappable_function",
            Relation::TypeAndRulesNull { .. } => "type_and_rules_null",
            Relation::RuleIdRepeated { .. } => "rule_id_repeated",
            Relation::RuleNameInvalid { .. } => "rule_name_invalid",
            Relation::RuleNamedWithId { .. } => "rule_named_with_id",
            Relation::RuleWithWhen { .. } => "rule_with_when",
            Relation::CoalesceOutsideRule { .. } => "coalesce_outside_rule",
            Relation::PackageNotInstalled { .. } => "package_not_installed",
            Relation::JsonNotUtf8 { .. } => "json_not_utf8",
            Relation::NotAncestor { .. } => "not_ancestor",
            Relation::TypeStale { .. } => "type_stale",
            Relation::UnknownType { .. } => "unknown_type",
            Relation::TypeObjectNotLoaded { .. } => "type_object_not_loaded",
            Relation::ValueWithoutIdentity { .. } => "value_without_identity",
            Relation::ExplainCall { .. } => "explain_call",
            Relation::FunctionNotDocumented { .. } => "function_not_documented",
            Relation::CallArgumentsUnmatched { .. } => "call_arguments_unmatched",
            Relation::CallArgumentMissing { .. } => "call_argument_missing",
            Relation::RuleAfterComma { .. } => "rule_after_comma",
            Relation::ConditionMissing { .. } => "condition_missing",
            Relation::ContextUnknown { .. } => "context_unknown",
            Relation::UnknownField { .. } => "unknown_field",
            Relation::ValuesCount { .. } => "values_count",
            Relation::ValuesNames { .. } => "values_names",
            Relation::FromImplResult { .. } => "from_impl_result",
            Relation::IndexReadsColumn { .. } => "column_name_unquoted",
            Relation::UnknownVariant { .. } => "unknown_variant",
            Relation::RulesOfEnum { .. } => "rules_of_enum",
            Relation::PendingFields { .. } => "pending_fields",
            Relation::PartialCmpResult { .. } => "partial_cmp_result",
            Relation::ReplacementType { .. } => "replacement_type",
            Relation::ReportInvalid { .. } => "report_invalid",
            Relation::RownamesRefused { .. } => "rownames_refused",
            Relation::ColumnWithoutName { .. } => "column_without_name",
            Relation::TabularColumnsResult { .. } => "tabular_columns_result",
            Relation::FormatLineResult { .. } => "format_line_result",
            Relation::ReadingRefused { refusal, .. } => match refusal {
                crate::civil::Refusal::Skipped { .. } => "reading_skipped",
                crate::civil::Refusal::Repeated { .. } => "reading_repeated",
                crate::civil::Refusal::OutOfRange => "reading_out_of_range",
                crate::civil::Refusal::UnknownZone => "zone_unknown",
            },
            Relation::CivilTextInvalid { .. } => "civil_text_invalid",
            Relation::ZoneRequired { .. } => "zone_required",
            Relation::ZoneNotApplicable { .. } => "zone_not_applicable",
        }
        .to_string()
    }

    fn kind(&self) -> PairKind {
        match self {
            Relation::NotAncestor { .. }
            | Relation::TypeStale { .. }
            | Relation::UnknownType { .. }
            | Relation::TypeObjectNotLoaded { .. }
            | Relation::ValueWithoutIdentity { .. }
            | Relation::RuleWithWhen { .. }
            | Relation::CoalesceOutsideRule { .. }
            | Relation::JsonNotUtf8 { .. }
            | Relation::PackageNotInstalled { .. }
            | Relation::FunctionNotDocumented { .. } => PairKind::Type,
            Relation::FromImplResult { .. }
            | Relation::MapLengths { .. }
            | Relation::PartialCmpResult { .. }
            | Relation::ReplacementType { .. }
            | Relation::TabularColumnsResult { .. }
            | Relation::FormatLineResult { .. } => PairKind::Result,
            Relation::RuleAfterComma { .. }
            | Relation::ConditionMissing { .. }
            | Relation::ContextUnknown { .. }
            | Relation::UnknownField { .. }
            | Relation::ValuesCount { .. }
            | Relation::ValuesNames { .. }
            | Relation::UnknownVariant { .. }
            | Relation::PendingFields { .. }
            | Relation::ReportInvalid { .. }
            | Relation::RownamesRefused { .. }
            | Relation::ColumnWithoutName { .. } => PairKind::Value,
            _ => PairKind::Argument,
        }
    }

    fn headline(&self, s: &dyn Syntax) -> String {
        match self {
            Relation::ColumnExists {
                argument, name, of, ..
            } => format!(
                "{} names {}, a {} of the table.",
                s.name(argument),
                s.name(name),
                match of {
                    ColumnOf::Table => "column",
                    ColumnOf::Keys => "key column",
                }
            ),
            Relation::NameRepeated { argument, name, .. } => {
                format!("{} names {} twice.", s.name(argument), s.name(name))
            }
            Relation::ColumnNamedTwice {
                argument,
                name,
                count,
                ..
            } => {
                let times = match count {
                    2 => "twice".to_string(),
                    n => format!("{} times", crate::message::group_digits(*n)),
                };
                format!(
                    "{} names the column {} {times}.",
                    s.name(argument.name()),
                    s.name(name)
                )
            }
            Relation::ElementUnnamed {
                argument, position, ..
            } => format!(
                "Element {} of {} has no name.",
                position + s.base(),
                s.name(argument.name())
            ),
            Relation::ColumnNull { name, .. } => {
                format!("The entry {} of `values` is null.", s.name(name))
            }
            Relation::ByWithoutAggregate { .. } => {
                "`by` groups rows for no entry that aggregates them.".to_string()
            }
            Relation::ByOfItems { .. } => {
                "`by` groups the rows of a table, and `x` is a list or a vector.".to_string()
            }
            Relation::ByOfColumns { function, .. } => format!(
                "`by` must be left out for `{function}()`, which returns a vector of values."
            ),
            Relation::MapLengths { function, first, other } => format!(
                "`{function}()` must return as many values for each column, not {}.",
                lengths_text(first, other, s)
            ),
            Relation::ColumnsOfNoTable { type_name, .. } => format!(
                "`columns` chooses columns of a table, and `file` holds {}.",
                super::facts::value_words(type_name)
            ),
            Relation::ArgsOfTable { .. } => {
                "`args` must be left out for a function that returns one value for a column of a table."
                    .to_string()
            }
            Relation::ArgumentUnnamed {
                function, position, ..
            } => format!("Argument {position} of `{function}` has no name."),
            Relation::PatternInvalid { argument, .. } => {
                format!("{} is not a regular expression.", s.name(argument))
            }
            Relation::ZoneUnknown {
                argument,
                zone,
                of_values: true,
                ..
            } => format!(
                "The zone of {}, {}, names no time zone of {}.",
                s.name(argument),
                s.lit(&Lit::Str(zone.clone())),
                crate::zone::database_text()
            ),
            Relation::ZoneUnknown { argument, zone, .. } => format!(
                "{} is {}, which names no time zone of {}.",
                s.name(argument),
                s.lit(&Lit::Str(zone.clone())),
                crate::zone::database_text()
            ),
            Relation::FactorLevelsMissing { .. } => format!(
                "{} is missing: a factor's levels are part of its type.",
                s.name("levels")
            ),
            Relation::UnknownParameter { function, name, .. } => {
                format!("{} is not a parameter of `{function}`.", s.name(name))
            }
            Relation::NotMappable { function, need, .. } => match need {
                MapNeed::ItemType => format!(
                    "The first parameter of `{function}`, which takes each item, declares no type."
                ),
                MapNeed::ReturnType => format!("`{function}` declares no return type."),
                MapNeed::ItemNotInArgs => {
                    format!("`args` gives the parameter of `{function}` that takes each item.")
                }
                MapNeed::ScalarReturn => {
                    format!("`{function}` returns neither one value nor a vector of values.")
                }
            },
            Relation::TypeAndRulesNull { .. } => "`type` and `rules` are both null.".to_string(),
            Relation::RuleIdRepeated { id, .. } => format!(
                "A rule of `rules` and a rule of the type have the ID {}.",
                s.name(id)
            ),
            Relation::RuleNameInvalid { argument, name, .. } => format!(
                "The name {} of a rule in {} is not an R8 name.",
                s.name(name),
                s.name(argument)
            ),
            Relation::RuleNamedWithId {
                argument, name, id, ..
            } => format!(
                "The rule named {} in {} has the ID {}.",
                s.name(name),
                s.name(argument),
                s.name(id)
            ),
            Relation::RuleWithWhen {
                operator, is_after, ..
            } => format!(
                "The rule {} `{operator}` must have no `when`.",
                if *is_after { "after" } else { "before" }
            ),
            Relation::CoalesceOutsideRule {
                is_replacement,
                received,
            } => {
                let must = match is_replacement {
                    true => "After a rule, `%??%` must be followed by TRUE, FALSE, or a rule",
                    false => "Outside `rule()` and `calc()`, `%??%` must follow a rule",
                };
                format!("{must}, not {}.", received.words(s))
            }
            Relation::PackageNotInstalled { package, .. } => {
                format!("The package {} is not installed.", s.name(package))
            }
            Relation::JsonNotUtf8 { .. } => "`json` is not valid UTF-8.".to_string(),
            Relation::NotAncestor { target, source, .. } => {
                format!("`{target}` is not an ancestor of `{source}`.")
            }
            Relation::TypeStale {
                type_name,
                parent,
                through,
                ..
            } => {
                let changed = parent;
                format!("{}.", StaleNames { type_name, changed, through }.fact())
            }
            Relation::UnknownType {
                type_name,
                package: Some(p),
                ..
            }
            | Relation::TypeObjectNotLoaded {
                type_name,
                package: Some(p),
                ..
            } => format!(
                "`{type_name}` is not registered: package '{p}' is loaded and did not register its types with R8."
            ),
            Relation::UnknownType {
                type_name, lookup, ..
            } => match lookup {
                LookupKind::Registry => format!("`{type_name}` is not registered."),
                LookupKind::Documents => {
                    format!("`{type_name}` is not declared in the IR documents given.")
                }
                LookupKind::File => format!("`{type_name}` is not declared in the file."),
            },
            Relation::TypeObjectNotLoaded { type_name, .. } => {
                format!("Neither a loaded package nor this session declares `{type_name}`.")
            }
            Relation::ValueWithoutIdentity { .. } => {
                "`x` has the class of an R8 value and is not one.".to_string()
            }
            Relation::ExplainCall { .. } => format!(
                "{} takes a call of a table function.",
                s.call(&call("R8::explain", &[]))
            ),
            Relation::FunctionNotDocumented {
                function,
                parameters,
                ..
            } => format!(
                "`{function}` has parameters that a document cannot hold: {}.",
                and_list(&names(parameters, s))
            ),
            Relation::CallArgumentsUnmatched {
                function,
                parameters,
                arguments,
                ..
            } => match arguments.as_slice() {
                [] => format!("An argument of the call matches no parameter of `{function}`."),
                [a] => match &a.name {
                    Some(n) => format!(
                        "{} is not a parameter of `{}`.",
                        s.name(n),
                        s.call(&call(function, &[]))
                    ),
                    None if are_columns(function, parameters, arguments) => format!(
                        "`{}` must take its columns as one {}, not `{}` apart.",
                        s.call(&call(function, &[])),
                        sequence(s),
                        a.call_text(s)
                    ),
                    None => match parameters.last() {
                        Some(last) => format!(
                            "The argument `{}` follows {}, the last parameter of `{}` that takes an argument by position.",
                            a.call_text(s),
                            s.name(last),
                            s.call(&call(function, &[]))
                        ),
                        None => format!(
                            "The argument `{}` has no name, and `{}` takes each argument by its name.",
                            a.call_text(s),
                            s.call(&call(function, &[]))
                        ),
                    },
                },
                _ => format!(
                    "{} arguments of the call match no parameter of `{}`.",
                    arguments.len(),
                    s.call(&call(function, &[]))
                ),
            },
            Relation::CallArgumentMissing {
                function,
                parameter,
                ..
            } => format!(
                "{} is not given, and `{}` takes no default for it.",
                s.name(parameter),
                s.call(&call(function, &[]))
            ),
            Relation::RuleAfterComma { .. } => {
                "A rule chooses rows, which an index takes before its comma.".to_string()
            }
            Relation::ConditionMissing {
                rows, condition, ..
            } => format!(
                "The condition {} is missing in {}.",
                crate::message::in_backticks(condition),
                crate::message::pluralize(*rows, "row", "rows")
            ),
            Relation::ContextUnknown {
                type_name, name, ..
            } => format!(
                "`context` names {}, which is not a pending context field of `{type_name}`.",
                s.name(name)
            ),
            Relation::UnknownField {
                type_name, name, ..
            } => format!("{} is not a field of `{type_name}`.", s.name(name)),
            Relation::ValuesCount { fields, values, .. } => format!(
                "`value` holds {} for {}.",
                crate::message::pluralize(*values, "value", "values"),
                crate::message::pluralize(*fields, "field", "fields")
            ),
            Relation::ValuesNames { .. } => {
                "The names of `value` differ from the fields of the index.".to_string()
            }
            Relation::FromImplResult { source, target, .. } => {
                // A name with its package takes backticks.
                let source = if source.contains("::") {
                    format!("`{source}`")
                } else {
                    string_literal(s, source)
                };
                format!("The From impl of `{target}` for {source} returned no value of `{target}`.")
            }
            Relation::IndexReadsColumn { names, .. } => format!(
                "The index reads {} as a variable, and it is a column of the table.",
                names.first().map_or_else(|| "a name".to_string(), |n| s.name(n))
            ),
            Relation::UnknownVariant {
                type_name, name, ..
            } => format!("{} is not a variant of `{type_name}`.", s.name(name)),
            Relation::RulesOfEnum { type_name, .. } => {
                format!("The rules of the enum `{type_name}` belong to its variants.")
            }
            Relation::PendingFields {
                type_name, fields, ..
            } => {
                let shown: Vec<String> = fields
                    .iter()
                    .map(|(f, p)| format!("{} ({p})", s.name(f)))
                    .collect();
                format!("`{type_name}` has pending fields: {}.", and_list(&shown))
            }
            Relation::PartialCmpResult { type_name, .. } => {
                format!("The PartialOrd impl of `{type_name}` returned no ordering.")
            }
            Relation::ReplacementType {
                what, type_name, ..
            } => format!("The replacement {what} returned no value of `{type_name}`."),
            Relation::ReportInvalid { name, .. } => {
                format!("{} breaks its type or its rules.", s.name(name))
            }
            Relation::RownamesRefused { .. } => {
                "The data frame has row names other than 1 to n.".to_string()
            }
            Relation::ColumnWithoutName { constructor, .. } => format!(
                "A column of {} has no name.",
                s.call(&call(constructor, &[]))
            ),
            Relation::FormatLineResult { type_name, .. } => format!(
                "The impl of `format_line` for `{type_name}` gives no text on one line."
            ),
            Relation::TabularColumnsResult { classes, .. } => {
                let c: Vec<String> = classes.iter().map(|c| format!("`{c}`")).collect();
                format!(
                    "The impl of `R8::Tabular` for {} gives no named list of columns.",
                    and_list(&c)
                )
            }
            Relation::ReadingRefused {
                zone,
                index,
                value,
                refusal,
                count,
                ..
            } => {
                use crate::civil::{Refusal as R, offset_text};
                let at = element("x", *index, s);
                let what = match refusal {
                    R::Skipped { before, after } => format!(
                        "a time that the clocks of {zone} skipped, from UTC{} to UTC{}",
                        offset_text(*before),
                        offset_text(*after)
                    ),
                    R::Repeated { first, second } => format!(
                        "a time that the clocks of {zone} showed twice, at UTC{} and at UTC{}",
                        offset_text(*first),
                        offset_text(*second)
                    ),
                    R::OutOfRange => {
                        format!("which reads in {zone} outside the range of a date-time")
                    }
                    R::UnknownZone => format!("which {zone} does not read"),
                };
                format!(
                    "{at} is {value}, {what}.{}",
                    more_refused_sentence(*count, "values", s)
                )
            }
            Relation::CivilTextInvalid {
                index, text, count, ..
            } => format!(
                "{} is {}, which reads as no civil date-time.{}",
                element("x", *index, s),
                s.lit(&Lit::Str(text.clone())),
                more_refused_sentence(*count, "texts", s)
            ),
            Relation::ZoneRequired { instants: true, .. } => format!(
                "{} is NULL, and the instants of {} state no zone.",
                s.name("zone"),
                s.name("x")
            ),
            Relation::ZoneRequired { .. } => format!(
                "{} is NULL: civil date-times read as instants only in a zone.",
                s.name("zone")
            ),
            Relation::ZoneNotApplicable { .. } => format!(
                "{} is given, and {} holds civil date-times, which read the same in every zone.",
                s.name("zone"),
                s.name("x")
            ),
        }
    }

    fn expected(&self, s: &dyn Syntax) -> String {
        match self {
            Relation::ColumnExists { of, .. } => match of {
                ColumnOf::Table => "the name of a new column".to_string(),
                ColumnOf::Keys => "a name that no key column has".to_string(),
            },
            Relation::NameRepeated { .. } => "names that differ".to_string(),
            Relation::ColumnNamedTwice { .. } | Relation::ElementUnnamed { .. } => {
                super::facts::Takes::ByColumn.phrase(s)
            }
            Relation::ColumnNull { .. } => {
                "a column for each name: a vector, or a calc()".to_string()
            }
            Relation::ByWithoutAggregate { .. } => {
                "a calc() entry that aggregates, such as calc(n())".to_string()
            }
            Relation::ByOfItems { .. } => "a table where `by` is given".to_string(),
            Relation::ByOfColumns { .. } => {
                "a function that returns one value where `by` is given".to_string()
            }
            Relation::MapLengths { .. } => "the same number of values for each column".to_string(),
            Relation::ColumnsOfNoTable { .. } => {
                "a file of a table where `columns` is given".to_string()
            }
            Relation::ArgsOfTable { .. } => {
                "each argument written in the expression of calc(), such as calc(f(each(), trim = 0.2))"
                    .to_string()
            }
            Relation::ArgumentUnnamed { named_by, .. } => {
                format!("each argument named by {named_by}")
            }
            Relation::PatternInvalid { .. } => {
                "a regular expression in Rust regex syntax".to_string()
            }
            // What `NULL` gives differs by function: an unset zone for a
            // type and for `with_zone`, the zone of the values for
            // `as_civil`, and nothing for `as_instant`, which needs a zone.
            Relation::ZoneUnknown {
                function,
                of_values,
                ..
            } => {
                let named = format!(
                    "a name of the IANA time zone database, spelled as it spells it, such as {}",
                    s.lit(&Lit::Str("America/New_York".to_string()))
                );
                let null = s.call(&CallExpr::Nothing);
                match (function.as_str(), of_values) {
                    (_, true) | ("R8::as_instant", _) => named,
                    ("R8::as_civil", _) => {
                        format!("{named}, or {null} for the zone of {}", s.name("x"))
                    }
                    _ => format!("{named}, or {null} for a zone that is unset"),
                }
            }
            Relation::FactorLevelsMissing { .. } => format!(
                "the levels in order, such as {}",
                s.call(&call(
                    "R8::factor",
                    &[("levels", CallExpr::from(vec!["low", "high"]))]
                ))
            ),
            Relation::UnknownParameter { parameters, .. } => {
                if parameters.is_empty() {
                    "no constant argument; the function has one parameter".to_string()
                } else {
                    format!("one of the parameters {}", or_list(&names(parameters, s)))
                }
            }
            Relation::NotMappable { need, item, .. } => match need {
                MapNeed::ItemType => {
                    "a typed function whose first parameter declares its type, such as function(x = arg(type_double()), ...)".to_string()
                }
                MapNeed::ReturnType => {
                    "a typed function with a return type, whose container collects the results".to_string()
                }
                MapNeed::ItemNotInArgs => format!(
                    "`args` for the parameters other than {}",
                    s.name(item.as_deref().unwrap_or("x"))
                ),
                MapNeed::ScalarReturn => {
                    "a typed function that returns one logical, integer, double, character, date, date-time, or civil date-time value, or a vector of them".to_string()
                }
            },
            Relation::TypeAndRulesNull { .. } => "`type`, `rules`, or both".to_string(),
            Relation::RuleIdRepeated { .. } => {
                "IDs other than those of the type's rules".to_string()
            }
            Relation::RuleNameInvalid { why, .. } => {
                format!("an R8 name, the rule's ID{why}")
            }
            Relation::RuleNamedWithId { .. } => {
                "the name in the list or the `id` of rule(), one of the two".to_string()
            }
            Relation::RuleWithWhen { .. } => "a rule without `when`".to_string(),
            Relation::CoalesceOutsideRule { is_replacement, .. } => match is_replacement {
                true => "TRUE, FALSE, or a rule",
                false => "a rule, such as rule(age >= 18)",
            }
            .to_string(),
            Relation::PackageNotInstalled { .. } => "an installed package".to_string(),
            Relation::JsonNotUtf8 { .. } => "text in UTF-8".to_string(),
            Relation::NotAncestor { ancestors, .. } => {
                if ancestors.is_empty() {
                    "an ancestor; the type extends none".to_string()
                } else {
                    let a: Vec<String> = ancestors.iter().map(|x| format!("`{x}`")).collect();
                    format!("one of the ancestors {}", or_list(&a))
                }
            }
            Relation::TypeStale { parent, .. } => {
                format!("a type declared since `{parent}` last changed")
            }
            Relation::UnknownType { lookup, .. } => match lookup {
                LookupKind::Registry => "a type that a loaded package or this session declares",
                LookupKind::Documents => "a type of the IR documents given",
                LookupKind::File => "a type of the file's declarations",
            }
            .to_string(),
            Relation::TypeObjectNotLoaded { .. } => {
                "a value of a type that a loaded package or this session declares".to_string()
            }
            Relation::ValueWithoutIdentity { .. } => {
                "an R8 value, constructed by its type".to_string()
            }
            Relation::ExplainCall { .. } => {
                let calls: Vec<String> = [
                    "R8::map",
                    "R8::summarize",
                    "R8::set",
                    "R8::join",
                    "R8::join_asof",
                    "R8::join_overlap",
                    "R8::unpivot",
                    "R8::pivot",
                ]
                    .iter()
                    .map(|f| s.call(&call(f, &[])))
                    .collect();
                format!("a call of {}, unevaluated", or_list(&calls))
            }
            Relation::FunctionNotDocumented { .. } => {
                "a typed function whose parameters have a JSON form".to_string()
            }
            Relation::CallArgumentsUnmatched {
                function,
                parameters,
                arguments,
                ..
            } if are_columns(function, parameters, arguments) =>
            {
                format!("one {} of the names of columns", sequence(s))
            }
            Relation::CallArgumentsUnmatched {
                parameters,
                keyword,
                ..
            } => match (parameters.is_empty(), keyword.is_empty()) {
                (_, true) => format!(
                    "arguments of the parameters {}",
                    and_list(&names(parameters, s))
                ),
                (true, false) => format!(
                    "arguments of {} by their full names",
                    and_list(&names(keyword, s))
                ),
                (false, false) => format!(
                    "arguments of {} by position or by name, and of {} by their full names",
                    and_list(&names(parameters, s)),
                    and_list(&names(keyword, s))
                ),
            },
            Relation::CallArgumentMissing {
                notation,
                description,
                ..
            } => match (notation, description.is_empty()) {
                (Some(n), true) => n.clone(),
                (Some(n), false) => format!("{n}: {description}"),
                (None, true) => "any value".to_string(),
                (None, false) => description.clone(),
            },
            Relation::RuleAfterComma { .. } => "a rule before the comma, x[rule, ]".to_string(),
            Relation::ConditionMissing { .. } => "TRUE or FALSE in each row".to_string(),
            Relation::ContextUnknown {
                type_name, pending, ..
            } => {
                if pending.is_empty() {
                    format!("no context; `{type_name}` has no pending context field")
                } else {
                    format!(
                        "a pending context field: {}",
                        or_list(&names(pending, s))
                    )
                }
            }
            Relation::UnknownField {
                type_name, fields, ..
            } => {
                if fields.is_empty() {
                    format!("no field; `{type_name}` has none")
                } else {
                    format!("one of the fields {}", or_list(&names(fields, s)))
                }
            }
            Relation::ValuesCount { fields, .. } => format!(
                "one new value for each field of the index, {}",
                crate::message::pluralize(*fields, "value", "values")
            ),
            Relation::ValuesNames { fields, .. } => format!(
                "the names {}, or no names",
                and_list(&names(fields, s))
            ),
            Relation::FromImplResult { target, .. } => super::facts::value_words(target),
            Relation::IndexReadsColumn { names, form, .. } => form.expected(names, s),
            Relation::UnknownVariant { variants, .. } => {
                format!("one of the variants {}", or_list(&names(variants, s)))
            }
            Relation::RulesOfEnum {
                type_name,
                variants,
                ..
            } => {
                let short = super::call::short_name(type_name);
                let shown: Vec<String> =
                    variants.iter().map(|v| format!("`{short}@{v}`")).collect();
                match shown.as_slice() {
                    [one] => format!("the variant {one}"),
                    _ => format!("one of the variants {}", or_list(&shown)),
                }
            }
            Relation::PendingFields { .. } => "a value without pending fields".to_string(),
            Relation::PartialCmpResult { .. } => {
                "-1L, 0L, or 1L, or NA where the values have no order".to_string()
            }
            Relation::ReplacementType { type_name, .. } => {
                format!("a value of `{type_name}`, such as x after x$field <- value")
            }
            Relation::ReportInvalid { .. } => {
                "a table that holds its type and its rules".to_string()
            }
            Relation::RownamesRefused { .. } => {
                "a data frame whose row names are 1 to n".to_string()
            }
            Relation::ColumnWithoutName { constructor, .. } => format!(
                "columns by name, such as {}",
                s.call(&call(
                    constructor,
                    &[("a", CallExpr::from(vec![1, 2])), ("b", CallExpr::from(vec!["x", "y"]))]
                ))
            ),
            Relation::TabularColumnsResult { .. } => {
                "a named list of columns, such as list(a = 1:2, b = c(\"x\", \"y\"))".to_string()
            }
            Relation::FormatLineResult { .. } => {
                "one string without a line break".to_string()
            }
            Relation::ReadingRefused {
                refusal: crate::civil::Refusal::OutOfRange,
                ..
            } => format!(
                "date-times from {} to {}",
                crate::access::POSIXCT_MIN,
                crate::access::POSIXCT_MAX
            ),
            Relation::ReadingRefused { zone, .. } => {
                format!("times that the clocks of {zone} show once")
            }
            Relation::CivilTextInvalid { .. } => format!(
                "a date YYYY-MM-DD, `T` or a space, and a time HH:MM, with seconds :SS and a fraction of at most six digits optional, without an offset, such as {}, from {} to {}",
                s.lit(&Lit::Str("2026-01-31 10:00".to_string())),
                crate::civil::display(-crate::access::POSIXCT_MICROS),
                crate::civil::display(crate::access::POSIXCT_MICROS)
            ),
            Relation::ZoneRequired { .. } => format!(
                "a name of the IANA time zone database, spelled as it spells it, such as {}",
                s.lit(&Lit::Str("America/New_York".to_string()))
            ),
            Relation::ZoneNotApplicable { .. } => {
                format!("{} for civil date-times", s.call(&CallExpr::Nothing))
            }
        }
    }

    fn received(&self, s: &dyn Syntax) -> Received {
        match self {
            Relation::ColumnNamedTwice { name, count, .. } => Received {
                text: Some(format!(
                    "{} elements named {}",
                    crate::message::group_digits(*count),
                    s.name(name)
                )),
                ..Received::of(super::Object::Other)
            },
            Relation::NotMappable {
                returns: Some(r), ..
            } => Received {
                text: Some(format!("a typed function that returns {r}")),
                ..Received::of(super::Object::Other)
            },
            Relation::MapLengths { first, other, .. } => Received {
                text: Some(lengths_text(first, other, s)),
                ..Received::of(super::Object::Other)
            },
            Relation::CallArgumentMissing { .. } => Received {
                text: Some("none".to_string()),
                ..Received::of(super::Object::Other)
            },
            Relation::ColumnExists { received, .. }
            | Relation::NameRepeated { received, .. }
            | Relation::ElementUnnamed { received, .. }
            | Relation::ColumnNull { received, .. }
            | Relation::ByWithoutAggregate { received }
            | Relation::ByOfItems { received }
            | Relation::ByOfColumns { received, .. }
            | Relation::ColumnsOfNoTable { received, .. }
            | Relation::ArgsOfTable { received }
            | Relation::ArgumentUnnamed { received, .. }
            | Relation::PatternInvalid { received, .. }
            | Relation::ZoneUnknown { received, .. }
            | Relation::FactorLevelsMissing { received }
            | Relation::UnknownParameter { received, .. }
            | Relation::NotMappable {
                returns: None,
                received,
                ..
            }
            | Relation::TypeAndRulesNull { received, .. }
            | Relation::RuleIdRepeated { received, .. }
            | Relation::RuleNameInvalid { received, .. }
            | Relation::RuleNamedWithId { received, .. }
            | Relation::RuleWithWhen { received, .. }
            | Relation::CoalesceOutsideRule { received, .. }
            | Relation::PackageNotInstalled { received, .. }
            | Relation::JsonNotUtf8 { received }
            | Relation::NotAncestor { received, .. }
            | Relation::TypeStale { received, .. }
            | Relation::UnknownType { received, .. }
            | Relation::TypeObjectNotLoaded { received, .. }
            | Relation::ValueWithoutIdentity { received }
            | Relation::ExplainCall { received }
            | Relation::FunctionNotDocumented { received, .. }
            | Relation::CallArgumentsUnmatched { received, .. }
            | Relation::RuleAfterComma { received }
            | Relation::ConditionMissing { received, .. }
            | Relation::ContextUnknown { received, .. }
            | Relation::UnknownField { received, .. }
            | Relation::ValuesCount { received, .. }
            | Relation::ValuesNames { received, .. }
            | Relation::FromImplResult { received, .. }
            | Relation::IndexReadsColumn { received, .. }
            | Relation::UnknownVariant { received, .. }
            | Relation::RulesOfEnum { received, .. }
            | Relation::PendingFields { received, .. }
            | Relation::PartialCmpResult { received, .. }
            | Relation::ReplacementType { received, .. }
            | Relation::ReportInvalid { received, .. }
            | Relation::RownamesRefused { received }
            | Relation::ColumnWithoutName { received, .. }
            | Relation::TabularColumnsResult { received, .. }
            | Relation::FormatLineResult { received, .. }
            | Relation::CivilTextInvalid { received, .. }
            | Relation::ZoneRequired { received, .. }
            | Relation::ZoneNotApplicable { received, .. } => received.clone(),
            // The first value refused, at its place; the object's class stays.
            Relation::ReadingRefused {
                index,
                value,
                received,
                ..
            } => Received {
                object: Object::Value,
                text: Some(format!("{value} at {}", element("x", *index, s))),
                ..received.clone()
            },
        }
    }

    fn suggestions(&self, s: &dyn Syntax) -> Vec<Suggestion> {
        let both = |count: u64| if count == 2 { "both" } else { "all" };
        match self {
            Relation::ColumnNamedTwice {
                argument,
                name,
                count,
                texts,
            } => vec![Suggestion::words(match (argument.is_one_value(), texts) {
                (true, _) => format!("keep one entry for {}", s.name(name)),
                (false, Some(texts)) if texts.len() <= crate::problem::LISTED => {
                    let texts: Vec<CallExpr> =
                        texts.iter().map(|t| CallExpr::from(t.as_str())).collect();
                    let entry = call("list", &[(name.as_str(), CallExpr::Vector(texts))]);
                    format!(
                        "put {} in one entry: {} = {}",
                        both(*count),
                        argument.name(),
                        s.call(&entry)
                    )
                }
                (false, _) => format!("put {} in one entry for {}", both(*count), s.name(name)),
            })],
            Relation::ElementUnnamed { argument, .. } => vec![Suggestion::words(format!(
                "name each element by its column, such as {} = {}",
                argument.name(),
                s.call(&argument.example())
            ))],
            Relation::RuleWithWhen { .. } => vec![Suggestion::words(
                "write the condition of `when` in the rule itself, as in \
                 `rule(!(sex == \"f\") || age >= 18)`, which requires `age >= 18` where \
                 `sex == \"f\"`",
            )],
            Relation::CoalesceOutsideRule {
                is_replacement: false,
                ..
            } => vec![Suggestion::words(
                "to replace the missing values of a column, write `%??%` within `calc()`, as in \
                 `r8set(x, list(crp = calc(crp %??% 0)))`",
            )],
            Relation::ConditionMissing { condition, .. } => vec![Suggestion::words(format!(
                "index by which({condition}), which leaves out the rows where it is missing"
            ))],
            Relation::FormatLineResult { .. } => vec![Suggestion::words(
                "give a text of several lines through the impl of `format`",
            )],
            Relation::UnknownField { name, fields, .. }
            | Relation::UnknownVariant {
                name,
                variants: fields,
                ..
            } => crate::name::nearest(name, fields.iter().map(String::as_str))
                .map(|n| {
                    vec![Suggestion::words(format!(
                        "use {}, {}",
                        s.name(n),
                        crate::name::nearest_clause(name, n)
                    ))]
                })
                .unwrap_or_default(),
            Relation::PendingFields { .. } => vec![Suggestion::call(
                call("R8::resolve", &[("x", reference("x"))]),
                "fills them",
            )],
            Relation::RownamesRefused { .. } => vec![
                Suggestion::call(
                    call(
                        "R8::to_raven",
                        &[
                            ("x", reference("x")),
                            ("drop_rownames", CallExpr::Logical(true)),
                        ],
                    ),
                    "drops them",
                ),
                Suggestion::call(
                    call(
                        "R8::to_raven",
                        &[
                            ("x", reference("x")),
                            ("rownames_to", CallExpr::from("rowname")),
                        ],
                    ),
                    "keeps them in a column",
                ),
            ],
            Relation::NotMappable {
                need: MapNeed::ScalarReturn,
                ..
            } => vec![Suggestion::action(
                crate::problem::action::HostAction::MapOverGroups,
            )],
            Relation::ColumnNull { name, .. } => vec![Suggestion::call(
                call(
                    "R8::drop",
                    &[
                        ("x", reference("x")),
                        ("columns", CallExpr::from(name.as_str())),
                    ],
                ),
                "gives the table without the column",
            )],
            Relation::ByWithoutAggregate { .. } => vec![Suggestion::words(
                "give `by` with a calc() entry that aggregates, such as calc(n()), or leave it out",
            )],
            Relation::ByOfItems { .. } => vec![Suggestion::words(
                "leave out `by`, and the map calls `f` on each element",
            )],
            // The columns that group are not mapped, as `by` leaves them out.
            Relation::ByOfColumns { keys, .. } => vec![Suggestion::words(match &keys[..] {
                [key] => format!(
                    "map over the table of each group, as `lapply(split(r8drop(x, {0}), x[[{0}]]), r8map, f)`",
                    s.string(key)
                ),
                _ => "map over the table of each group, which `split()` gives".to_string(),
            })],
            Relation::MapLengths { .. } => vec![Suggestion::words(
                "return one value for each cell of the column, which keeps the rows of the table",
            )],
            Relation::ArgsOfTable { .. } => vec![Suggestion::words(
                "write each argument in the expression, as r8map(x, calc(f(each(), trim = 0.2)))",
            )],
            Relation::ColumnsOfNoTable { .. } => vec![Suggestion::call(
                call("R8::read", &[("file", reference("file"))]),
                "reads the whole value",
            )],
            // The values' own zone: the repairs of the values, before the
            // conversion.
            Relation::ZoneUnknown {
                of_values: true,
                nearest,
                ..
            } => zone_repairs(nearest.as_deref()),
            Relation::ZoneUnknown {
                function,
                argument,
                nearest: Some(n),
                ..
            } => {
                let zone = CallExpr::from(n.as_str());
                // A conversion such as `R8::as_civil(x, zone)` names its
                // values and its argument `zone`, also where the zone came
                // from the values' own (`attr(x, "tzone")`).
                let c = if function.starts_with("R8::type_") {
                    call(
                        &function.replacen("R8::type_", "R8::", 1),
                        &[(argument.as_str(), zone)],
                    )
                } else {
                    call(function, &[("x", reference("x")), ("zone", zone)])
                };
                vec![Suggestion::call(c, "names the zone nearest to it")]
            }
            Relation::FactorLevelsMissing { .. } => vec![
                Suggestion::call(
                    call("R8::factor_open", &[]),
                    "declares a factor whose levels each value carries",
                ),
                Suggestion::call(call("R8::character", &[]), "declares text of any value"),
            ],
            // Rust's regex syntax has no lookaround and no backreferences,
            // which R's PCRE patterns use.
            Relation::PatternInvalid { pattern, .. }
                if ["(?=", "(?!", "(?<=", "(?<!"]
                    .iter()
                    .any(|l| pattern.contains(l))
                    || (1..=9).any(|d| pattern.contains(&format!("\\{d}"))) =>
            {
                vec![Suggestion::words(
                    "write the pattern without lookaround and backreferences, which Rust's regex syntax does not have",
                )]
            }
            Relation::CallArgumentsUnmatched {
                function,
                parameters,
                keyword,
                given,
                arguments,
                ..
            } if !are_columns(function, parameters, arguments) => unmatched_fixes(
                function, parameters, keyword, given, arguments,
            )
            .into_iter()
            .zip(arguments)
            .filter_map(|(fix, a)| {
                let n = a.name.as_deref().map(|n| s.name(n)).unwrap_or_default();
                let text = match fix {
                    Fix::Full(p) => format!(
                        "write `{}`, the parameter whose name begins with {n}",
                        a.given_as(&p, s)
                    ),
                    Fix::Prefix(ps) => format!(
                        "write the full name of {}, which {} begin with {n}",
                        or_list(&names(&ps, s)),
                        if ps.len() == 2 { "both" } else { "all" }
                    ),
                    Fix::Elsewhere(p) => format!("write `{}`", a.given_as(&p, s)),
                    Fix::SkipMissing(true) => {
                        let yes = CallExpr::Logical(true);
                        format!("write `{}`", s.argument("skip_missing", &yes))
                    }
                    Fix::SkipMissing(false) => format!("leave {n} out"),
                    Fix::Nearest(p) => format!(
                        "use the parameter {}, {}",
                        s.name(&p),
                        crate::name::nearest_clause(a.name.as_deref().unwrap_or_default(), &p)
                    ),
                    Fix::Inclusive { param, value } => format!(
                        "write `{}`: the bounds {} and {} are inclusive",
                        s.argument(
                            &param,
                            &source(&value.unwrap_or_else(|| format!(
                                "{} {} 1",
                                a.shown_text(),
                                if param == "min" { "+" } else { "-" }
                            )))
                        ),
                        s.name("min"),
                        s.name("max")
                    ),
                    Fix::Name(p) => match parameters.last() {
                        Some(last) => format!(
                            "write `{}`: the parameters after {} take their arguments by name",
                            a.given_as(&p, s),
                            s.name(last)
                        ),
                        None => format!(
                            "write `{}`: each parameter takes its argument by name",
                            a.given_as(&p, s)
                        ),
                    },
                    Fix::None => return None,
                };
                Some(Suggestion::words(text))
            })
            .collect(),
            // The columns given apart, each after the first.
            Relation::CallArgumentsUnmatched { parameters, .. } => {
                let items = ["a", "b"].map(|n| crate::ir::Logic::String(n.into()));
                let names = CallExpr::Expression(crate::ir::Logic::Array(items.into()));
                let last = parameters.last().map_or("columns", String::as_str);
                vec![Suggestion::words(format!(
                    "write their names in one {}, such as `{last} = {}`",
                    sequence(s),
                    s.call(&names)
                ))]
            }
            Relation::UnknownParameter {
                name, parameters, ..
            } => crate::name::nearest(name, parameters.iter().map(String::as_str))
                .map(|n| {
                    vec![Suggestion::words(format!(
                        "use the parameter {}, {}",
                        s.name(n),
                        crate::name::nearest_clause(name, n)
                    ))]
                })
                .unwrap_or_default(),
            Relation::TypeAndRulesNull { function, .. } => vec![Suggestion::call(
                call(
                    function,
                    &[
                        ("x", reference("x")),
                        (
                            "rules",
                            CallExpr::Vector(vec![call(
                                "R8::rule",
                                &[("x", hole("a condition, such as age >= 0"))],
                            )]),
                        ),
                    ],
                ),
                "checks the table against rules",
            )],
            Relation::PackageNotInstalled { .. } => {
                vec![Suggestion::words("install the package, then call again")]
            }
            Relation::JsonNotUtf8 { .. } => vec![Suggestion::words(
                "read the file in its encoding, and convert the text to UTF-8",
            )],
            Relation::TypeStale {
                type_name,
                parent,
                through,
                ..
            } => {
                let changed = parent;
                let repair = StaleNames {
                    type_name,
                    changed,
                    through,
                }
                .repair();
                vec![Suggestion::words(repair)]
            }
            Relation::UnknownType {
                package: Some(p), ..
            }
            | Relation::TypeObjectNotLoaded {
                package: Some(p), ..
            } => vec![Suggestion::words(format!(
                "if package '{p}' is yours, call R8::r8register() in its .onLoad(); otherwise, ask its author to add that call"
            ))],
            Relation::UnknownType {
                type_name, lookup, ..
            } => match lookup {
                LookupKind::Registry => vec![load_or_declare(type_name)],
                LookupKind::Documents => vec![Suggestion::words(format!(
                    "give the IR document that declares `{type_name}`"
                ))],
                // A file's declarations are those it was written with.
                LookupKind::File => Vec::new(),
            },
            Relation::TypeObjectNotLoaded { type_name, .. } => vec![load_or_declare(type_name)],
            Relation::ValueWithoutIdentity { .. } => vec![Suggestion::words(
                "construct the value with its type; `dput()`, copied attributes, and a write of its elements in C give a list",
            )],
            Relation::ZoneRequired { function, .. } => vec![Suggestion::call(
                call(
                    function,
                    &[("x", reference("x")), ("zone", CallExpr::from("UTC"))],
                ),
                "reads them in the zone UTC",
            )],
            Relation::ZoneNotApplicable { function, .. } => vec![Suggestion::call(
                call(function, &[("x", reference("x"))]),
                "reads them without a zone",
            )],
            _ => Vec::new(),
        }
    }
    fn argument(&self) -> Option<&str> {
        match self {
            Relation::ColumnExists { argument, .. }
            | Relation::NameRepeated { argument, .. }
            | Relation::PatternInvalid { argument, .. }
            | Relation::RuleNameInvalid { argument, .. }
            | Relation::RuleNamedWithId { argument, .. }
            | Relation::ZoneUnknown {
                argument,
                of_values: false,
                ..
            } => Some(argument),
            _ => None,
        }
    }
}

/// An operation of another interface on a table or an R8 value, which R8
/// provides through its own function.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Operation {
    /// `cbind()` of a table.
    CbindOfTable,
    /// `rbind()` of a table with another value.
    RbindOfTable,
    /// `transform()` of a table.
    TransformOfTable,
    /// `aggregate()` of a table.
    AggregateOfTable,
    /// `sort()` of a table.
    SortOfTable,
    /// `subset()` of a table.
    SubsetOfTable,
    /// `merge()` of a table.
    MergeOfTable,
    /// `stack()` of a table.
    StackOfTable,
    /// `unstack()` of a table.
    UnstackOfTable,
    /// A replacement of a table's cells by an index other than rows and named
    /// columns, `x[i, j] <- value`: of every column, `x[i, ] <- value`, or by
    /// a matrix, `x[m] <- value`.
    CellsSetOfTable,
    /// `x[i, j] <- value` with a `value` of another length than one or the
    /// rows that `i` names.
    CellsValueLength {
        /// The elements of `value`.
        values: u64,
        /// The rows that `i` names.
        rows: u64,
    },
    /// Cells for the column [`OperationRefused::name`] in a call of the core, whose
    /// number is neither one nor that of the rows (`cells_value_length`).
    CellsOfColumn {
        /// The cells given.
        cells: u64,
        /// The rows of the call.
        rows: u64,
    },
    /// A write (`$<-`, `[[<-`, `[<-`) of a column that the table lacks.
    ColumnAddedByWrite,
    /// A write of `NULL` for a column that the table has.
    ColumnRemovedByWrite,
    /// An index of a table with `drop` or further arguments.
    DropOfTable,
    /// `x@name` of a value.
    AtOfValue,
    /// A replacement function that would change a value without validation.
    AttrSetOfValue,
    /// `c()` of a value, and `append()` through it, which would give its
    /// fields as a plain list.
    CombineOfValue,
    /// `unlist()` of a value, which would give its fields as a plain vector.
    FlattenOfValue,
    /// A write into the vector of a field in place, such as a package's C
    /// code's `SET_STRING_ELT()` on the vector that `x$name` gives, which
    /// R8's view of the field refuses (`r/src/field.c`).
    InPlaceWriteOfField,
    /// An operator other than `!`, `&`, and `|` on rules.
    OperatorOfRule,
    /// An operator other than a comparison on civil date-times.
    OperatorOfCivil,
    /// An operator other than `==` and `!=` on files and directories.
    OperatorOfFile,
    /// `bench()` inside another.
    BenchNested,
}

impl Operation {
    /// Every operation without facts of its own.
    const PLAIN: [Operation; 22] = [
        Operation::CbindOfTable,
        Operation::RbindOfTable,
        Operation::TransformOfTable,
        Operation::AggregateOfTable,
        Operation::SortOfTable,
        Operation::SubsetOfTable,
        Operation::MergeOfTable,
        Operation::StackOfTable,
        Operation::UnstackOfTable,
        Operation::CellsSetOfTable,
        Operation::ColumnAddedByWrite,
        Operation::ColumnRemovedByWrite,
        Operation::DropOfTable,
        Operation::AtOfValue,
        Operation::AttrSetOfValue,
        Operation::CombineOfValue,
        Operation::FlattenOfValue,
        Operation::InPlaceWriteOfField,
        Operation::OperatorOfRule,
        Operation::OperatorOfCivil,
        Operation::OperatorOfFile,
        Operation::BenchNested,
    ];

    /// The operation whose refusal has the code `code`, which a host names
    /// for a record of the catalog; `None` for a code outside the family and
    /// for `cells_value_length`, whose counts a code does not give.
    pub fn from_code(code: &str) -> Option<Operation> {
        Operation::PLAIN.into_iter().find(|&operation| {
            OperationRefused {
                operation,
                what: None,
                name: None,
            }
            .code()
                == code
        })
    }
}

/// An operation of [`Operation`] and the function or the operator that the
/// call used.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct OperationRefused {
    /// The operation.
    pub operation: Operation,
    /// The function or the operator, such as `attr<-` or `+`.
    pub what: Option<String>,
    /// A name that the call reads, such as the name after `@`.
    pub name: Option<String>,
}

/// What gives a column that the type of `x` declares the name `to`.
pub(crate) fn declared_repairs(to: &str, s: &dyn Syntax) -> Vec<Suggestion> {
    vec![
        Suggestion::call(
            call("R8::to_raven", &[("x", reference("x"))]),
            "gives a raven, a table without a declared type, whose columns can be renamed",
        ),
        Suggestion::words(format!(
            "declare a type with the column {} and convert to it with {}",
            s.name(to),
            s.call(&call("R8::convert", &[]))
        )),
    ]
}

/// The most columns that the suggestion of [`NamesSet`] writes by name.
const RENAMED_SHOWN: usize = 5;

/// An assignment of the names of a value, such as `names(x) <- value`: a
/// function renames the columns of a table that its type does not declare, a
/// table has no row names, and the fields of another value keep the names that
/// its type declares.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct NamesSet {
    /// The function of the call: `names`, `colnames`, `dimnames`, or
    /// `rownames`.
    pub what: String,
    /// The type of a table, and the names of the columns that it declares.
    pub table: Option<(String, Vec<String>)>,
    /// Each column whose name the call changes, with the name given.
    pub renamed: Vec<(String, String)>,
}

impl NamesSet {
    /// The first column renamed that the table's type declares, the name given,
    /// and the type.
    fn declared(&self) -> Option<(&str, &str, &str)> {
        let (type_name, columns) = self.table.as_ref()?;
        let (from, to) = self.renamed.iter().find(|(a, _)| columns.contains(a))?;
        Some((from, to, type_name))
    }
}

impl Condition for NamesSet {
    fn code(&self) -> String {
        "attr_set_of_value".to_string()
    }
    fn kind(&self) -> StateKind {
        StateKind::Operation
    }
    fn severity(&self) -> Severity {
        Severity::Error
    }
    fn headline(&self, s: &dyn Syntax) -> String {
        if self.table.is_none() {
            return "The fields of `x` must keep the names that its type declares.".to_string();
        }
        if self.what == "rownames" {
            return "`x` must have no row names.".to_string();
        }
        match self.declared() {
            Some((column, _, type_name)) => format!(
                "The column {} of `x` must keep its name, which the type `{type_name}` declares.",
                s.name(column)
            ),
            None => format!(
                "The columns of `x` must be renamed with `{}`, not with `{}(x) <-`.",
                s.call(&call("R8::rename", &[])),
                self.what
            ),
        }
    }
    /// The rename of the columns whose names differ, or of every column where
    /// more than five do.
    fn suggestions(&self, s: &dyn Syntax) -> Vec<Suggestion> {
        if self.table.is_none() {
            return vec![Suggestion::words(
                "replace the value of a field with `x$name <- value`",
            )];
        }
        if self.what == "rownames" {
            return vec![Suggestion::words(
                "keep the names in a column, as in `r8set(x, list(id = value))`",
            )];
        }
        if let Some((_, to, _)) = self.declared() {
            return declared_repairs(to, s);
        }
        let (from, to): (Vec<&str>, Vec<&str>) =
            (self.renamed.iter().map(|(a, b)| (a.as_str(), b.as_str()))).unzip();
        let rename = |from, to, gloss: &str| {
            let args = [("x", reference("x")), ("from", from), ("to", to)];
            vec![Suggestion::call(call("R8::rename", &args), gloss)]
        };
        match from.len() {
            0 => Vec::new(),
            1 => rename(from[0].into(), to[0].into(), ""),
            2..=RENAMED_SHOWN => rename(from.into(), to.into(), ""),
            _ => rename(
                source("names(x)"),
                reference("value"),
                "renames every column, where `value` holds the new names",
            ),
        }
    }
}

impl Condition for OperationRefused {
    fn code(&self) -> String {
        match self.operation {
            Operation::CbindOfTable => "cbind_of_table",
            Operation::RbindOfTable => "rbind_of_table",
            Operation::TransformOfTable => "transform_of_table",
            Operation::AggregateOfTable => "aggregate_of_table",
            Operation::SortOfTable => "sort_of_table",
            Operation::SubsetOfTable => "subset_of_table",
            Operation::MergeOfTable => "merge_of_table",
            Operation::StackOfTable => "stack_of_table",
            Operation::UnstackOfTable => "unstack_of_table",
            Operation::CellsSetOfTable => "cells_set_of_table",
            Operation::CellsValueLength { .. } | Operation::CellsOfColumn { .. } => {
                "cells_value_length"
            }
            Operation::ColumnAddedByWrite => "column_added_by_write",
            Operation::ColumnRemovedByWrite => "column_removed_by_write",
            Operation::DropOfTable => "drop_of_table",
            Operation::AtOfValue => "at_of_value",
            Operation::AttrSetOfValue => "attr_set_of_value",
            Operation::CombineOfValue => "combine_of_value",
            Operation::FlattenOfValue => "flatten_of_value",
            Operation::InPlaceWriteOfField => "in_place_write_of_field",
            Operation::OperatorOfRule => "operator_of_rule",
            Operation::OperatorOfCivil => "operator_of_civil",
            Operation::OperatorOfFile => "operator_of_file",
            Operation::BenchNested => "bench_nested",
        }
        .to_string()
    }
    fn kind(&self) -> StateKind {
        StateKind::Operation
    }
    fn severity(&self) -> Severity {
        Severity::Error
    }
    fn headline(&self, s: &dyn Syntax) -> String {
        let what = self.what.as_deref().unwrap_or_default();
        match self.operation {
            Operation::CbindOfTable => "A table gains columns through r8set().".to_string(),
            Operation::RbindOfTable => "rbind() of a table binds tables of one type.".to_string(),
            Operation::TransformOfTable => {
                "A table adds and replaces columns through r8set().".to_string()
            }
            Operation::AggregateOfTable => {
                "A table summarizes the groups of its rows through r8summarize().".to_string()
            }
            Operation::SortOfTable => "A table orders its rows through r8sort().".to_string(),
            Operation::SubsetOfTable => {
                "A table chooses rows through r8filter() and columns through r8select()."
                    .to_string()
            }
            Operation::MergeOfTable => {
                "A table joins another by the values of key columns through r8join().".to_string()
            }
            Operation::StackOfTable => {
                "A table stacks columns into one column through r8unpivot().".to_string()
            }
            Operation::UnstackOfTable => {
                "A table spreads the values of a column across new columns through r8pivot()."
                    .to_string()
            }
            Operation::CellsSetOfTable => {
                "A table replaces the cells of the rows and the columns that an index names."
                    .to_string()
            }
            Operation::CellsValueLength { values, rows } => format!(
                "`x[i, j] <- value` writes one value, or one for each row that {} names, to each column; {} holds {}, and {} names {}.",
                s.name("i"),
                s.name("value"),
                crate::message::pluralize(values, "value", "values"),
                s.name("i"),
                crate::message::pluralize(rows, "row", "rows"),
            ),
            Operation::CellsOfColumn { cells, rows } => format!(
                "The column {} must be given one cell{}, not {}.",
                s.name(self.name.as_deref().unwrap_or_default()),
                match rows {
                    0 | 1 => String::new(),
                    n => format!(
                        ", or one for each of the {} positions in {}",
                        crate::message::group_digits(n),
                        s.name("rows")
                    ),
                },
                crate::message::pluralize(cells, "cell", "cells"),
            ),
            Operation::ColumnAddedByWrite => format!(
                "A write replaces the cells of a column of the table, and {} is none of its columns.",
                s.name(self.name.as_deref().unwrap_or_default())
            ),
            Operation::ColumnRemovedByWrite => format!(
                "A write replaces the cells of a column, and `NULL` for {} removes none.",
                s.name(self.name.as_deref().unwrap_or_default())
            ),
            Operation::DropOfTable => "An index of a table gives a table.".to_string(),
            Operation::AtOfValue => "`@` reads the items of a type.".to_string(),
            Operation::AttrSetOfValue => {
                format!("`{what}` would change an R8 value without validation.")
            }
            Operation::CombineOfValue => {
                "`c()` would give the fields of an R8 value as a plain list.".to_string()
            }
            Operation::FlattenOfValue => {
                "`unlist()` would give the fields of an R8 value as a plain vector.".to_string()
            }
            Operation::InPlaceWriteOfField => {
                "A write in place would change a field of an R8 value without validation."
                    .to_string()
            }
            Operation::OperatorOfRule => {
                format!("`{what}` makes no rule; `!`, `&`, `|`, and `%??%` combine rules.")
            }
            Operation::OperatorOfCivil => format!(
                "Civil date-times take the comparisons `==`, `!=`, `<`, `<=`, `>`, and `>=`, and `{what}` is none of them."
            ),
            Operation::OperatorOfFile => format!(
                "Files and directories take the comparisons `==` and `!=`, and `{what}` is none of them."
            ),
            Operation::BenchNested => {
                "r8bench() measures one expression at a time, outside another.".to_string()
            }
        }
    }
    fn suggestions(&self, s: &dyn Syntax) -> Vec<Suggestion> {
        let x = || reference("x");
        let one = |c: CallExpr, gloss: &str| vec![Suggestion::call(c, gloss)];
        match self.operation {
            Operation::CbindOfTable => vec![
                Suggestion::call(
                    call(
                        "R8::set",
                        &[
                            ("x", x()),
                            ("values", call("list", &[("name", hole("value"))])),
                        ],
                    ),
                    "adds columns",
                ),
                Suggestion::call(
                    call(
                        "R8::set",
                        &[
                            ("x", x()),
                            ("values", call("as.list", &[("x", reference("y"))])),
                        ],
                    ),
                    "adds the columns of another table",
                ),
            ],
            Operation::RbindOfTable => one(
                call("R8::to_raven", &[("x", x())]),
                "gives a table of a data frame",
            ),
            Operation::TransformOfTable => one(
                call(
                    "R8::set",
                    &[
                        ("x", x()),
                        ("values", call("list", &[("name", hole("value"))])),
                    ],
                ),
                "adds and replaces columns",
            ),
            Operation::AggregateOfTable => one(
                call(
                    "R8::summarize",
                    &[
                        ("x", x()),
                        ("aggregates", call("calcs", &[("name", hole("expression"))])),
                        ("by", hole("the key columns")),
                    ],
                ),
                "summarizes the groups",
            ),
            Operation::SortOfTable => one(
                call("R8::sort", &[("x", x()), ("by", hole("the columns"))]),
                "orders the rows",
            ),
            Operation::SubsetOfTable => vec![
                Suggestion::call(
                    call("R8::filter", &[("x", x()), ("rule", hole("rule(...)"))]),
                    "chooses rows",
                ),
                Suggestion::call(
                    call("R8::select", &[("x", x()), ("columns", hole("names"))]),
                    "chooses columns",
                ),
            ],
            Operation::MergeOfTable => one(
                call(
                    "R8::join",
                    &[
                        ("x", x()),
                        ("y", reference("y")),
                        ("by", hole("the key columns")),
                    ],
                ),
                "joins the rows of `y` to those of `x` whose keys are equal",
            ),
            Operation::StackOfTable => one(
                call(
                    "R8::unpivot",
                    &[("x", x()), ("columns", hole("the stacked columns"))],
                ),
                "stacks the columns beside a column of their names",
            ),
            Operation::UnstackOfTable => one(
                call(
                    "R8::pivot",
                    &[
                        ("x", x()),
                        ("names_from", hole("the names column")),
                        ("values_from", hole("the value columns")),
                    ],
                ),
                "gives one column for each name",
            ),
            Operation::CellsSetOfTable => vec![Suggestion::words(
                "name the columns: x[i, c(\"a\", \"b\")] <- value, or x$a[i] <- value for one column",
            )],
            Operation::CellsValueLength { .. } => vec![Suggestion::words(
                "give one value for every row, or one value for each row that `i` names",
            )],
            Operation::CellsOfColumn { .. } => vec![Suggestion::words(format!(
                "give one cell for every row, or one cell for each position in {}",
                s.name("rows")
            ))],
            Operation::ColumnAddedByWrite => {
                let name = self.name.as_deref().unwrap_or("name");
                one(
                    call(
                        "R8::set",
                        &[
                            ("x", x()),
                            ("values", call("list", &[(name, hole("value"))])),
                        ],
                    ),
                    "adds the column",
                )
            }
            Operation::ColumnRemovedByWrite => one(
                call(
                    "R8::drop",
                    &[
                        ("x", x()),
                        (
                            "columns",
                            CallExpr::from(self.name.as_deref().unwrap_or_default()),
                        ),
                    ],
                ),
                "gives the table without the column",
            ),
            Operation::DropOfTable => {
                vec![Suggestion::words("read a column as a vector with `x$name`")]
            }
            Operation::AtOfValue => {
                let name = self.name.as_deref().unwrap_or("name");
                vec![Suggestion::words(format!(
                    "read the field of a value with `$`: x${}",
                    s.name(name).trim_matches('`')
                ))]
            }
            Operation::AttrSetOfValue => vec![Suggestion::words(
                "replace fields with `$<-` and `[<-`, which validate the value",
            )],
            Operation::CombineOfValue => vec![
                Suggestion::words("collect values in a list with `list(x, y)`"),
                Suggestion::words("read the fields as a list with `as.list(x)`"),
            ],
            Operation::FlattenOfValue => vec![Suggestion::words(
                "read the fields as a list with `as.list(x)`",
            )],
            Operation::InPlaceWriteOfField => vec![Suggestion::words(
                "write into a copy of the field's vector, and replace the field with `$<-`, which validates the value",
            )],
            Operation::OperatorOfRule | Operation::OperatorOfFile => Vec::new(),
            Operation::OperatorOfCivil => one(
                call(
                    "R8::as_instant",
                    &[("x", x()), ("zone", hole("a zone, such as \"UTC\""))],
                ),
                "gives the instants of civil date-times, whose arithmetic counts seconds",
            ),
            Operation::BenchNested => vec![Suggestion::words(
                "measure each expression in an r8bench() of its own",
            )],
        }
    }
}

/// Where a function that R8 called for the user failed.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum CalledAt {
    /// A typed function of a computed column, in a group where the call has
    /// groups, or over no rows: the aggregate that the cells of a pivot
    /// without a row take.
    Column {
        /// The column.
        column: String,
        /// The typed function, by its qualified name.
        function: String,
        /// The group's keys, as the host writes them, such as `sex = "M"`.
        group: Option<String>,
        /// Whether the call is over no rows.
        no_rows: bool,
    },
    /// The function of an item of a map.
    Item {
        /// The function, by its qualified name.
        function: String,
        /// The item, from 1.
        item: u64,
        /// The item's name, where the items have names.
        name: Option<String>,
    },
    /// The hook of the progress of a long call.
    ProgressHook,
}

/// An error of a function that R8 called for the user; the record holds the
/// error as its cause ([`super::Cause`]).
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Called {
    /// Where the function failed.
    pub at: CalledAt,
}

impl Condition for Called {
    fn code(&self) -> String {
        match self.at {
            CalledAt::Column { .. } => "calc_call_failed",
            CalledAt::Item { .. } => "map_item_failed",
            CalledAt::ProgressHook => "progress_hook_failed",
        }
        .to_string()
    }
    fn kind(&self) -> StateKind {
        StateKind::Called
    }
    fn severity(&self) -> Severity {
        Severity::Error
    }
    fn headline(&self, s: &dyn Syntax) -> String {
        match &self.at {
            CalledAt::Column {
                column,
                function,
                group,
                no_rows,
            } => format!(
                "{} calls `{function}()`{}, which failed.",
                s.name(column),
                match (no_rows, group.as_deref()) {
                    (true, _) => " over no rows".to_string(),
                    (false, Some(g)) => format!(" in the group {g}"),
                    (false, None) => String::new(),
                }
            ),
            CalledAt::Item {
                function,
                item,
                name,
            } => format!(
                "`{function}()` failed on item {item}{}.",
                name.as_deref()
                    .map(|n| format!(" ({})", s.name(n)))
                    .unwrap_or_default()
            ),
            CalledAt::ProgressHook => "The progress hook of the call failed.".to_string(),
        }
    }
    fn suggestions(&self, s: &dyn Syntax) -> Vec<Suggestion> {
        match self.at {
            CalledAt::ProgressHook => vec![Suggestion::words(
                "remove the hook with options(r8.progress = NULL)",
            )],
            CalledAt::Column { no_rows: true, .. } => vec![Suggestion::words(format!(
                "give {}, the value of the cells that no row gives, in place of the call over no rows",
                s.name("fill")
            ))],
            _ => Vec::new(),
        }
    }
}

/// The repairs of date-times `x` whose zone the bundled IANA database does
/// not name, where `nearest` is the database's name nearest to it
/// (`zone::nearest()`): `R8::with_zone(x, zone)` keeps the instants and
/// states the zone, and `R8::as_instant(R8::as_civil(x, zone = "UTC"), zone)`
/// keeps the clock times that the instants show in UTC, the reading of a text
/// in a zone that a reader does not know, and reads them in the zone. Without
/// a nearest name, `R8::with_zone(x, zone = )` with the zone to fill.
pub fn zone_repairs(nearest: Option<&str>) -> Vec<Suggestion> {
    let Some(n) = nearest else {
        return vec![Suggestion::call(
            call(
                "R8::with_zone",
                &[
                    ("x", reference("x")),
                    ("zone", hole("a name of the IANA time zone database")),
                ],
            ),
            "keeps the instants and states their zone",
        )];
    };
    let zone = CallExpr::from(n);
    let civil = call(
        "R8::as_civil",
        &[("x", reference("x")), ("zone", CallExpr::from("UTC"))],
    );
    vec![
        Suggestion::call(
            call(
                "R8::with_zone",
                &[("x", reference("x")), ("zone", zone.clone())],
            ),
            "keeps the instants and states their zone",
        ),
        Suggestion::call(
            call("R8::as_instant", &[("x", civil), ("zone", zone)]),
            "keeps the clock times that the instants show in UTC and reads them in that zone",
        ),
    ]
}

/// [`zone_repairs()`] as one suggestion in the syntax `s`, for a host that
/// gives each problem of a value one suggestion: "keep the instants with
/// `...`, or keep the clock times that they show in UTC with `...`".
pub fn zone_repairs_text(nearest: Option<&str>, s: &dyn Syntax) -> String {
    let calls: Vec<String> = zone_repairs(nearest)
        .iter()
        .filter_map(|r| r.call.as_ref().map(|c| s.call(c)))
        .collect();
    match calls.as_slice() {
        [with_zone, as_instant] => format!(
            "keep the instants and state their zone with `{with_zone}`, or keep the clock times that they show in UTC and read them in that zone with `{as_instant}`"
        ),
        [with_zone] => {
            format!("keep the instants and state a zone of the database with `{with_zone}`")
        }
        _ => String::new(),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::diagnostic::{Diagnostic, Object};
    use crate::problem::Neutral;

    /// A list by column names each column once and each element by its column;
    /// the suggestion of two elements of texts writes the element that holds
    /// both.
    #[test]
    fn a_list_by_column_names_the_column_given_twice_and_the_element_without_a_name() {
        let r = crate::problem::RSyntax;
        let twice = |argument, texts: Option<&[&str]>| {
            let d = Relation::ColumnNamedTwice {
                argument,
                name: "age".into(),
                count: 2,
                texts: texts.map(|t| t.iter().map(|t| t.to_string()).collect()),
            };
            Diagnostic::refusal(&d, &r)
        };
        let d = twice(ColumnArgument::NaStringsIn, Some(&["-99", "x"]));
        assert_eq!(d.kind, crate::diagnostic::Kind::Argument);
        assert_eq!(
            d.render(&r),
            "`missing_strings_in` names the column `age` twice. [name_repeated]\n    \
             Expected: a list named by the names of columns, each name once\n    \
             Received: 2 elements named `age`\n  \
             Suggestion: put both in one entry: missing_strings_in = list(age = c(\"-99\", \"x\"))"
        );
        let words = |d: Diagnostic| d.suggestions[0].text(&r);
        let entry = "put both in one entry for `age`";
        assert_eq!(words(twice(ColumnArgument::RecodeIn, None)), entry);
        let many = Some(&["a", "b", "c", "d", "e", "f"][..]);
        assert_eq!(words(twice(ColumnArgument::NaStringsIn, many)), entry);
        for argument in [ColumnArgument::LimitsIn, ColumnArgument::Types] {
            assert_eq!(words(twice(argument, None)), "keep one entry for `age`");
        }
        let thrice = Relation::ColumnNamedTwice {
            argument: ColumnArgument::RecodeIn,
            name: "age".into(),
            count: 3,
            texts: None,
        };
        assert_eq!(
            Diagnostic::refusal(&thrice, &r).render(&r),
            "`recode_in` names the column `age` 3 times. [name_repeated]\n    \
             Expected: a list named by the names of columns, each name once\n    \
             Received: 3 elements named `age`\n  \
             Suggestion: put all in one entry for `age`"
        );
        let examples = [
            r#"missing_strings_in = list(age = "-99")"#,
            "recode_in = list(crp = c(`<0.1` = 0.1))",
            "limits_in = list(ferritin = limits(above = 1))",
            "types = list(age = type_integer())",
        ];
        for (argument, example) in ColumnArgument::ALL.into_iter().zip(examples) {
            assert_eq!(ColumnArgument::from_name(argument.name()), Some(argument));
            let refused = Relation::ElementUnnamed {
                argument,
                position: 0,
                received: Received::of(Object::Text),
            };
            assert_eq!(refused.code(), "argument_unnamed");
            let headline = format!("Element 1 of `{}` has no name.", argument.name());
            assert_eq!(refused.headline(&r), headline);
            assert_eq!(
                refused.suggestions(&r)[0].text(&r),
                format!("name each element by its column, such as {example}")
            );
        }
    }

    /// Each operation without facts of its own is found by its code, which
    /// a host names; `cells_value_length`, whose counts a code does not give,
    /// and a code outside the family are none.
    #[test]
    fn an_operation_is_found_by_its_code() {
        for operation in Operation::PLAIN {
            let code = OperationRefused {
                operation,
                what: None,
                name: None,
            }
            .code();
            assert_eq!(Operation::from_code(&code), Some(operation), "{code}");
        }
        assert_eq!(
            Operation::from_code("in_place_write_of_field"),
            Some(Operation::InPlaceWriteOfField)
        );
        assert_eq!(Operation::from_code("cells_value_length"), None);
        assert_eq!(Operation::from_code("object_altered"), None);
    }

    /// A type that IR documents or a file do not declare is refused with
    /// the lookup's own headline and Expected, and the suggestion of the
    /// documents alone.
    #[test]
    fn an_unknown_type_states_the_lookup_consulted() {
        let s = &crate::problem::Neutral;
        let render = |l| Diagnostic::refusal(&Relation::unknown_type_in("p::T", l), s).render(s);
        assert_eq!(
            render(LookupKind::Documents),
            "`p::T` is not declared in the IR documents given. [unknown_type]\n    \
             Expected: a type of the IR documents given\n    \
             Received: the R8 type `p::T`\n  \
             Suggestion: give the IR document that declares `p::T`"
        );
        assert_eq!(
            render(LookupKind::File),
            "`p::T` is not declared in the file. [unknown_type]\n    \
             Expected: a type of the file's declarations\n    \
             Received: the R8 type `p::T`"
        );
    }

    /// A type object whose type the registry does not hold is the refusal
    /// `unknown_type`, of kind `type`.
    #[test]
    fn an_unknown_type_names_the_type_object() {
        let r = Relation::unknown_type("geo::Point");
        assert_eq!(r.code(), "unknown_type");
        assert_eq!(r.kind(), PairKind::Type);
        let s = crate::problem::RSyntax;
        assert_eq!(
            Diagnostic::refusal(&r, &s).render(&s),
            "`geo::Point` is not registered. [unknown_type]\n    \
             Expected: a type that a loaded package or this session declares\n    \
             Received: the R8 type `geo::Point`\n  \
             Suggestion: load the package that declares `geo::Point`, or declare it"
        );
    }

    /// A type that a loaded package declares and did not register is refused in
    /// one wording, whether the registry or the search for its type object
    /// lacks it.
    #[test]
    fn a_type_that_its_loaded_package_did_not_register_names_the_package() {
        let s = crate::problem::RSyntax;
        let geo = || Some("geo".to_string());
        let not_loaded = |package| Relation::TypeObjectNotLoaded {
            type_name: "geo::Point".to_string(),
            package,
            received: Received::of(Object::Value),
        };
        for r in [
            Relation::unregistered_type("geo::Point", geo()),
            not_loaded(geo()),
        ] {
            assert_eq!(
                r.headline(&s),
                "`geo::Point` is not registered: package 'geo' is loaded and did not register its types with R8."
            );
            let fixes: Vec<String> = r.suggestions(&s).iter().map(|x| x.text(&s)).collect();
            assert_eq!(
                fixes,
                [
                    "if package 'geo' is yours, call R8::r8register() in its .onLoad(); otherwise, ask its author to add that call"
                ]
            );
        }
        let r = not_loaded(None);
        assert_eq!(
            r.headline(&s),
            "Neither a loaded package nor this session declares `geo::Point`."
        );
        let fix = "load the package that declares `geo::Point`, or declare it";
        assert_eq!(r.suggestions(&s)[0].text(&s), fix);
    }

    /// An index that reads columns as variables gives the form that the
    /// caller means: R writes the rule of the index's code, `x[i]`, and
    /// `x[, j]`; the host-neutral syntax, which has no `x[i]`,
    /// writes the names alone for each form of names.
    #[test]
    fn an_index_that_reads_columns_gives_the_form_meant() {
        let expected = |form: IndexForm, s: &dyn Syntax| {
            Relation::IndexReadsColumn {
                names: vec!["Species".into(), "Petal.Width".into()],
                form,
                received: Received::of(Object::Text),
            }
            .expected(s)
        };
        let rule = || IndexForm::Rule {
            code: "Petal.Width > 2".into(),
        };
        let r = &crate::problem::RSyntax;
        assert_eq!(
            expected(rule(), r),
            "a rule for a condition on columns, rule(Petal.Width > 2)"
        );
        assert_eq!(
            expected(IndexForm::OneIndex, r),
            "the names of columns, x[c(\"Species\", \"Petal.Width\")]"
        );
        assert_eq!(
            expected(IndexForm::ColumnIndex, r),
            "the names of columns, x[, c(\"Species\", \"Petal.Width\")]"
        );
        let neutral = "the names of columns, [\"Species\", \"Petal.Width\"]";
        for form in [IndexForm::OneIndex, IndexForm::ColumnIndex] {
            assert_eq!(expected(form, &Neutral), neutral);
        }
        assert_eq!(
            expected(rule(), &Neutral),
            "a rule for a condition on columns, rule(Petal.Width > 2)"
        );
    }

    #[test]
    fn a_relation_names_the_object_at_fault() {
        let f = Relation::ColumnExists {
            argument: "rownames_to".into(),
            name: "mpg".into(),
            of: ColumnOf::Table,
            received: Received {
                length: Some(1),
                text: Some("mpg".into()),
                ..Received::of(Object::Text)
            },
        };
        assert_eq!(
            Diagnostic::refusal(&f, &Neutral).render(&Neutral),
            "`rownames_to` names `mpg`, a column of the table. [column_exists]\n    \
             Expected: the name of a new column\n    \
             Received: the text \"mpg\""
        );
    }

    /// A call that omits a required parameter is refused with the
    /// parameter's type and description, of a function and of a method, and
    /// a parameter that no declaration holds takes no refusal.
    #[test]
    fn a_missing_required_argument_names_its_type_and_description() {
        use crate::name::QualifiedName;
        let doc: crate::ir::IrDocument = crate::ir::json::test_support::from_value(
            serde_json::json!({
                "$ir": 1,
                "namespace": "p",
                "functions": [{
                    "name": "rows",
                    "description": "",
                    "params": [
                        {"name": "n", "type": {"kind": "integer", "min": 0}, "description": "The count of rows."},
                        {"name": "side", "type": {"kind": "character", "values": ["left", "right"]}, "description": "The side of the join"},
                        {"name": "w", "type": {"kind": "logical"}},
                        {"name": "k", "type": {"kind": "integer"}, "default": 1},
                    ],
                }],
                "traits": [{
                    "name": "Shape",
                    "description": "",
                    "methods": [{"name": "area", "description": "", "params": [{"name": "s", "dispatch": true}]}],
                }],
            }),
            &crate::rules::NoLookup,
        )
        .unwrap();
        let docs = crate::rules::DocumentSet::from(vec![doc]);
        let rows = QualifiedName::parse("p::rows").unwrap();
        let shape = QualifiedName::parse("p::Shape").unwrap();
        let text = |q: &QualifiedName, method: Option<&str>, parameter: &str| {
            argument_missing(&docs, q, method, parameter, &Neutral).map(|d| d.render(&Neutral))
        };
        assert_eq!(
            text(&rows, None, "n").unwrap(),
            "`n` is not given, and `rows()` takes no default for it. [call_argument_missing]\n    \
             Expected: integer [0, Inf): The count of rows.\n    \
             Received: none"
        );
        // The description as declared, without punctuation of the core's own.
        assert!(
            text(&rows, None, "side")
                .unwrap()
                .contains("Expected: character {\"left\", \"right\"}: The side of the join\n")
        );
        assert!(
            text(&rows, None, "w")
                .unwrap()
                .contains("Expected: logical\n")
        );
        assert_eq!(
            text(&shape, Some("area"), "s").unwrap(),
            "`s` is not given, and `area()` takes no default for it. [call_argument_missing]\n    \
             Expected: any value\n    \
             Received: none"
        );
        assert!(text(&rows, None, "m").is_none());
        assert!(text(&shape, Some("perimeter"), "s").is_none());
    }

    #[test]
    fn an_operation_and_a_called_function_are_errors_of_state() {
        let d = Diagnostic::condition(
            &OperationRefused {
                operation: Operation::SortOfTable,
                what: None,
                name: None,
            },
            &Neutral,
        );
        assert_eq!(d.kind, crate::diagnostic::Kind::Operation);
        assert!(d.expected.is_none());
        let d = Diagnostic::condition(
            &Called {
                at: CalledAt::Column {
                    column: "sbp".into(),
                    function: "demo::trimmed_mean".into(),
                    group: Some("sex = \"M\"".into()),
                    no_rows: false,
                },
            },
            &Neutral,
        );
        assert_eq!(
            d.headline,
            "`sbp` calls `demo::trimmed_mean()` in the group sex = \"M\", which failed."
        );
        assert_eq!(d.kind, crate::diagnostic::Kind::Called);
        // The aggregate of no rows of a pivot, which `fill` replaces.
        let d = Diagnostic::condition(
            &Called {
                at: CalledAt::Column {
                    column: "s".into(),
                    function: "demo::spread".into(),
                    group: None,
                    no_rows: true,
                },
            },
            &Neutral,
        );
        assert_eq!(
            d.headline,
            "`s` calls `demo::spread()` over no rows, which failed."
        );
        assert_eq!(d.suggestions.len(), 1);
    }

    #[test]
    fn a_reading_that_a_zone_skips_or_repeats_names_its_offsets() {
        let x = Received {
            class: Some("r8_civil_datetime".into()),
            ..Received::of(Object::Other)
        };
        let f = Relation::ReadingRefused {
            function: "R8::as_instant".into(),
            zone: "America/New_York".into(),
            index: 2,
            value: "2024-03-10 02:30:00".into(),
            refusal: crate::civil::Refusal::Skipped {
                before: -18_000,
                after: -14_400,
            },
            count: 2,
            received: x.clone(),
        };
        let d = Diagnostic::refusal(&f, &Neutral);
        assert_eq!(d.code, "reading_skipped");
        assert_eq!(
            d.received.map(|r| r.line(&Neutral)).as_deref(),
            Some("2024-03-10 02:30:00 at `/x/2`")
        );
        assert_eq!(
            d.headline,
            "`/x/2` is 2024-03-10 02:30:00, a time that the clocks of America/New_York skipped, from UTC-05:00 to UTC-04:00. 2 values of `x` are refused."
        );
        let f = Relation::ReadingRefused {
            refusal: crate::civil::Refusal::Repeated {
                first: -14_400,
                second: -18_000,
            },
            count: 1,
            index: 0,
            value: "2024-11-03 01:30:00".into(),
            function: "R8::as_instant".into(),
            zone: "America/New_York".into(),
            received: x.clone(),
        };
        assert_eq!(
            Diagnostic::refusal(&f, &Neutral).headline,
            "`/x/0` is 2024-11-03 01:30:00, a time that the clocks of America/New_York showed twice, at UTC-04:00 and at UTC-05:00."
        );
        let f = Relation::ZoneRequired {
            function: "R8::as_civil".into(),
            instants: true,
            received: x,
        };
        let d = Diagnostic::refusal(&f, &Neutral);
        assert_eq!(d.code, "zone_required");
        assert_eq!(d.suggestions.len(), 1);
    }
}

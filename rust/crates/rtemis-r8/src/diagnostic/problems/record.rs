//! The record of a value's problems: the headline of its site, a group for
//! each subject and code, the line of the rules that invalid fields kept from
//! running, and the suggestions, each once, in a fixed order.
//!
//! A host reads the call's facts into a [`Context`] and describes the objects
//! that the call gave through [`Objects`]; [`record()`] decides and words the
//! rest.

use super::SiteSuggestion;
use super::{
    Item, arguments_headline, detail, group, headline, of_result, options_headline,
    replace_rules_suggestion, result_headline, suggestions,
};
use crate::diagnostic::call::{CallExpr, call, hole, logical, reference, variable, whole_type};
use crate::diagnostic::facts::{Takes, WrongKind, implementor_expected};
use crate::diagnostic::given::{
    CONVERTERS, GivenContext, GivenFacts, flags_closing, is_time_nan, suggestions_of_given,
};
use crate::diagnostic::messages::{FactError, FactProblem, FactSource, named_argument};
use crate::diagnostic::{Diagnostic, ProblemRow, Received, Suggestion, catalog};
use crate::ir::{DoubleType, FieldType, TableDef, TypeDef, VariantKind};
use crate::metadata::{ColumnKind, TableMetadata};
use crate::name::QualifiedName;
use crate::name_index::NameIndex;
use crate::problem::action::HostAction;
use crate::problem::{
    Lit, Neutral, Problem, Segment, Syntax, ValueKind, ValuesHidden, and_list, listed_names,
};
use crate::rules::{Shown, TypeLookup};
use crate::validate::ValueError;

/// The site of a value's problems, which decides the record's code, its kind,
/// and its headline: a value (`value_problems`), a file
/// (`value_problems_file`), the arguments of a call
/// (`value_problems_argument`), options (`value_problems_option`), or a
/// function's result (`value_problems_result`).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Site {
    /// A value, such as one that a constructor or a write refuses.
    Value,
    /// A value read from a file.
    File,
    /// The arguments of a call.
    Argument,
    /// Options or settings.
    Option,
    /// A function's result.
    Result,
}

impl Site {
    /// Every site, in the order of [`Site::code`].
    pub const ALL: [Site; 5] = [
        Site::Value,
        Site::File,
        Site::Argument,
        Site::Option,
        Site::Result,
    ];

    /// The code of the site's record in the catalog.
    pub fn code(self) -> &'static str {
        match self {
            Site::Value => "value_problems",
            Site::File => "value_problems_file",
            Site::Argument => "value_problems_argument",
            Site::Option => "value_problems_option",
            Site::Result => "value_problems_result",
        }
    }

    /// The site whose record has the code `code`; `None` for another code.
    pub fn of_code(code: &str) -> Option<Site> {
        Site::ALL.into_iter().find(|s| s.code() == code)
    }
}

/// Where the problems come from, after the label of the headline.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Source {
    /// An assignment by the operator or the function `op` (`$`, `[[`, `[`,
    /// `[,` for a write of cells, or a function such as `r8set`) of the
    /// names `names`.
    Assignment {
        /// The operator or the function.
        op: String,
        /// The names that the assignment replaces.
        names: Vec<String>,
    },
    /// The impl of a method that gave a result, for the types `tuple`, one
    /// for each dispatched position.
    Impl {
        /// The impl's types, by position; never empty.
        tuple: Vec<String>,
    },
    /// The trait's default implementation of a method that gave a result.
    TraitDefault,
}

impl Source {
    /// `facts trait_default, tuple -> Option<Source>`: the impl that gave a
    /// result, as `src` names it: the trait's default implementation where
    /// the flag `trait_default` holds, the impl of the types `tuple`
    /// otherwise, and `None` where the host gives neither, as for the result
    /// of a function. An empty `tuple` is a [`FactError`], since an impl has
    /// a type at each dispatched position.
    fn of_impl_facts(src: &dyn FactSource) -> Result<Option<Source>, FactError> {
        if optional_flag(src, "trait_default")? {
            return Ok(Some(Source::TraitDefault));
        }
        match absent(src.strings("tuple"))? {
            None => Ok(None),
            Some(tuple) if tuple.is_empty() => {
                Err(FactError::new(src.key(), "tuple", FactProblem::Values(0)))
            }
            Some(tuple) => Ok(Some(Source::Impl { tuple })),
        }
    }
}

/// `tuple -> String`: the impl of the types `tuple` as the headline names it,
/// after "from": `` its method for `a` `` or `` its method for (`a`, `b`) ``.
fn impl_text(tuple: &[String]) -> String {
    let types: Vec<String> = tuple.iter().map(|t| format!("`{t}`")).collect();
    match types.as_slice() {
        [one] => format!("its method for {one}"),
        _ => format!("its method for ({})", types.join(", ")),
    }
}

/// The operation that a call attempted on a value whose problems it refuses,
/// which opens the headline of a value or a file: a check opens none
/// (`` `T` has 2 invalid fields. ``), and the others state the operation that
/// failed (`` Cannot read `f`: 2 invalid fields. ``).
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub enum Attempt {
    /// A check of the value, such as construction.
    #[default]
    Check,
    /// A read of a value from a file or a document.
    Read,
    /// A write of the value to a document.
    Write,
    /// An update of the value to its type's current declaration.
    Update,
    /// The computation of the value's computed fields.
    Resolve,
}

impl Attempt {
    /// `Attempt -> Option<&str>`: the words that open the headline, `None`
    /// for a check.
    pub fn opening(self) -> Option<&'static str> {
        match self {
            Attempt::Check => None,
            Attempt::Read => Some("Cannot read"),
            Attempt::Write => Some("Cannot write"),
            Attempt::Update => Some("Cannot update to"),
            Attempt::Resolve => Some("Cannot resolve"),
        }
    }

    /// `fact attempt -> Attempt`: the attempt that the fact `attempt` of
    /// `src` names (`"read"`, `"write"`, `"update"`, or `"resolve"`), a
    /// check where the host leaves it out.
    fn of_facts(src: &dyn FactSource) -> Result<Attempt, FactError> {
        Ok(match text(src, "attempt")?.as_deref() {
            None => Attempt::Check,
            Some("read") => Attempt::Read,
            Some("write") => Attempt::Write,
            Some("update") => Attempt::Update,
            Some("resolve") => Attempt::Resolve,
            Some(_) => {
                return Err(FactError::new(src.key(), "attempt", FactProblem::Unknown));
            }
        })
    }
}

/// The flags that a closing names, where a table's extra columns of doubles
/// took a type that refuses non-finite values ([`flags_closing()`]).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum TypesArgument {
    /// The types of a raven's columns, `to_raven(x, types = )`.
    Raven,
    /// The type of a computed column, `calc(type = )`.
    Calc,
}

/// The column that an assignment replaces, `name`, and the type of its table,
/// `of`, whose declared columns a closing names.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ColumnWritten {
    /// The column's name.
    pub name: String,
    /// The qualified name of the table's type.
    pub of: String,
}

/// The columns of a table, that its type does not declare, whose unit or
/// description the host's plain table of the columns does not hold.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct FactsLeft {
    /// The columns with a unit.
    pub units: Vec<String>,
    /// The columns with a description.
    pub descriptions: Vec<String>,
}

impl FactsLeft {
    /// Those of the table of the columns `names`, whose metadata is `meta`, that
    /// the type `def` does not declare.
    pub fn of(names: &[&str], meta: &TableMetadata, def: &TableDef) -> FactsLeft {
        let declared = NameIndex::new(def.columns.len());
        let mut left = FactsLeft::default();
        for (i, name) in names.iter().enumerate().take(meta.len()) {
            let Some(facts) = meta.facts(i) else { continue };
            let found = declared.find(name, |j| def.columns[j].name.as_str());
            if found.first().is_some() {
                continue;
            }
            if facts.unit.is_some() {
                left.units.push(name.to_string());
            }
            if facts.description.is_some() {
                left.descriptions.push(name.to_string());
            }
        }
        left
    }

    /// The sentence that ends a suggestion whose call loses the facts; empty for
    /// none.
    fn sentence(&self, s: &dyn Syntax) -> String {
        let of = |what: &str, columns: &[String]| {
            let names = listed_names(columns, s);
            (!names.is_empty()).then(|| format!("the {what} of {}", and_list(&names)))
        };
        let lost = [
            of("units", &self.units),
            of("descriptions", &self.descriptions),
        ];
        let lost: Vec<String> = lost.into_iter().flatten().collect();
        if lost.is_empty() {
            return String::new();
        }
        format!(
            "; a data frame holds no units and no descriptions, so state {} again",
            lost.join(" and ")
        )
    }
}

/// The facts of a call that refused a value's problems.
#[derive(Debug, Clone, PartialEq)]
pub struct Context {
    /// The site of the problems.
    pub site: Site,
    /// The operation that the call attempted, which opens the headline of a
    /// value or a file.
    pub attempt: Attempt,
    /// The value, the file, or the function as the headline names it; empty
    /// for options, and for the arguments of a call that names no function.
    pub label: String,
    /// Where the problems come from.
    pub source: Option<Source>,
    /// The qualified type whose rules invalid fields kept from running.
    pub type_name: Option<String>,
    /// The type's variant, or empty.
    pub variant: String,
    /// The flags that a closing names.
    pub flags: Option<TypesArgument>,
    /// The column that an assignment replaces.
    pub column: Option<ColumnWritten>,
    /// The suggestions of the site, after those that the problems decide.
    pub closing: Vec<SiteSuggestion>,
    /// Whether the content of every value found is hidden
    /// ([`crate::problem::ValuesHidden`]), as
    /// `options(r8.show_values = FALSE)` asks.
    pub hide_values: bool,
    /// The context of the suggestions that the objects given decide; `None`
    /// where the problems take none, as an argument of R8's own functions.
    pub given: Option<GivenContext>,
    /// The facts that the host's plain table of the columns does not hold, which
    /// the suggestion of an update to another zone states.
    pub facts_left: FactsLeft,
}

impl Context {
    /// `(site, label) -> Context`: the context of the problems at `site` of
    /// the value or the argument `label`, a type's qualified name or an
    /// argument's name, with no source, flags, column, closing, or objects
    /// given, as a host without the facts of R's calls states them, such as
    /// Python's binding.
    pub fn of(site: Site, label: &str) -> Context {
        Context {
            site,
            attempt: Attempt::Check,
            label: label.to_string(),
            source: None,
            type_name: None,
            variant: String::new(),
            flags: None,
            column: None,
            closing: Vec::new(),
            hide_values: false,
            given: None,
            facts_left: FactsLeft::default(),
        }
    }
}

/// The objects that a call gave, as the host describes them.
pub trait Objects {
    /// The facts of the object given for the place of each of `errors`,
    /// `None` where no object is given.
    fn given(&self, errors: &[ValueError]) -> Vec<Option<GivenFacts>>;
    /// The description of the call's argument `name`, which holds the
    /// problems `errors`; `None` where the host holds no frame of the call.
    fn argument(&self, errors: &[ValueError], name: &str) -> Option<Received>;
}

/// The objects of a host that describes none of the objects a call gave,
/// such as Python's binding, whose view holds no facts of R's objects: no
/// given facts and no argument's description.
pub struct NoObjects;

impl Objects for NoObjects {
    fn given(&self, errors: &[ValueError]) -> Vec<Option<GivenFacts>> {
        vec![None; errors.len()]
    }
    fn argument(&self, _: &[ValueError], _: &str) -> Option<Received> {
        None
    }
}

/// The value of a fact that the host may leave out: `None` where it gives no
/// fact of the name.
fn absent<T>(r: Result<T, FactError>) -> Result<Option<T>, FactError> {
    match r {
        Ok(v) => Ok(Some(v)),
        Err(e) if e.problem == FactProblem::Missing => Ok(None),
        Err(e) => Err(e),
    }
}

/// Whether the fact `name` is true, as [`FactSource::flag`] reads it; false
/// where the host leaves it out, and a [`FactError`] for any other value.
pub fn optional_flag(src: &dyn FactSource, name: &str) -> Result<bool, FactError> {
    Ok(absent(src.flag(name))?.unwrap_or(false))
}

/// The fact `name` as one string; `None` where the host leaves it out or
/// gives no value.
fn text(src: &dyn FactSource, name: &str) -> Result<Option<String>, FactError> {
    Ok(absent(src.optional_string(name))?.flatten())
}

/// The context of the suggestions that the objects given decide, from the
/// facts `input_hints`, `table`, `conform`, `own_type`, and
/// `converts_zones`, the qualified name of the call's function where it takes
/// `convert_zones`, each false or absent where the host leaves it out
/// ([`optional_flag()`]); `None` without `input_hints`.
pub fn given_context(src: &dyn FactSource) -> Result<Option<GivenContext>, FactError> {
    if !optional_flag(src, "input_hints")? {
        return Ok(None);
    }
    let named = text(src, "converts_zones")?;
    let converts_zones = named.and_then(|f| CONVERTERS.into_iter().find(|n| **n == *f));
    Ok(Some(GivenContext {
        table: optional_flag(src, "table")?,
        conform: optional_flag(src, "conform")?,
        converts_zones,
        own_type: optional_flag(src, "own_type")?,
    }))
}

impl Context {
    /// The context of the site `site` from the facts of `src`: `attempt`
    /// ([`Attempt`]); `label`, which a file and a result require, and a value
    /// without `type_name`, whose label is otherwise its type and variant
    /// (`T@v`); `assign_op` with `assign_names`, or else `tuple`
    /// or `trait_default` ([`Source::Impl`], [`Source::TraitDefault`]);
    /// `type_name` and `variant`; `flags`
    /// (`"raven"` or `"calc"`); `column` with `column_of`; `hide_values`;
    /// and the facts of [`given_context()`]; no closing, since the binding
    /// finds the site's closings with the problems.
    pub fn of_facts(site: Site, src: &dyn FactSource) -> Result<Context, FactError> {
        let type_name = text(src, "type_name")?;
        let variant = text(src, "variant")?.unwrap_or_default();
        let label = match (site, text(src, "label")?, &type_name) {
            (_, Some(label), _) => label,
            // The function's key: its qualified name, or `Trait|method`.
            (Site::Argument, None, _) => text(src, "function")?.map_or_else(String::new, |key| {
                format!("{}()", key.rsplit(['|', ':']).next().unwrap_or(&key))
            }),
            (Site::Option, ..) => String::new(),
            (Site::Value, None, Some(t)) if variant.is_empty() => t.clone(),
            (Site::Value, None, Some(t)) => format!("{t}@{variant}"),
            _ => return Err(FactError::new(src.key(), "label", FactProblem::Missing)),
        };
        let source = match text(src, "assign_op")? {
            Some(op) => Some(Source::Assignment {
                op,
                names: src.strings("assign_names")?,
            }),
            None => Source::of_impl_facts(src)?,
        };
        let column = match (text(src, "column")?, text(src, "column_of")?) {
            (Some(name), Some(of)) => Some(ColumnWritten { name, of }),
            _ => None,
        };
        Ok(Context {
            site,
            attempt: Attempt::of_facts(src)?,
            label,
            source,
            type_name,
            variant,
            flags: match text(src, "flags")?.as_deref() {
                None => None,
                Some("raven") => Some(TypesArgument::Raven),
                Some("calc") => Some(TypesArgument::Calc),
                Some(_) => return Err(FactError::new(src.key(), "flags", FactProblem::Unknown)),
            },
            column,
            closing: Vec::new(),
            hide_values: optional_flag(src, "hide_values")?,
            given: given_context(src)?,
            facts_left: FactsLeft {
                units: absent(src.strings("units"))?.unwrap_or_default(),
                descriptions: absent(src.strings("descriptions"))?.unwrap_or_default(),
            },
        })
    }
}

/// The suggestion of each of `errors` that its code or the object given
/// decides ([`suggestions_of_given()`]), in the context `given`; none without
/// one.
pub fn given_suggestions(
    errors: &[ValueError],
    given: Option<&GivenContext>,
    objects: &dyn Objects,
    s: &dyn Syntax,
) -> Vec<Option<String>> {
    match given {
        Some(context) => suggestions_of_given(errors, &objects.given(errors), context, s),
        None => vec![None; errors.len()],
    }
}

/// The record of the value's problems `errors` in the context `context`:
/// the headline of its site, a group for each subject and code with its lines
/// `Expected:` and `Received:`, the line of the rules not evaluated, and the
/// suggestions, each once: those of the groups; those that each problem's
/// code or the object given decides, less the suggestion of a double's NaN
/// where the closing of the flags admits it; the closings of a written column;
/// the closing of the flags; the calls that write and read a document of
/// another declaration; the site's closings; and, for a write after which a
/// rule fails its check, the replacement of the raven's rules. A typed
/// argument that is no R8 table, or no tabular value, refused at its root, is
/// the record of the plain export's refusal ([`WrongKind`]). `lookup` finds the
/// types whose rules and columns the record names, and `s` writes the record in
/// the host's syntax.
pub fn record(
    errors: &[ValueError],
    context: &Context,
    objects: &dyn Objects,
    lookup: &dyn TypeLookup,
    s: &dyn Syntax,
) -> Diagnostic {
    let hidden = context.hide_values;
    let s: &dyn Syntax = &ValuesHidden { syntax: s, hidden };
    let mut items: Vec<Item> = errors.iter().map(|e| Item::of(e, s)).collect();
    let wrong = wrong_kind(context.site, &items, errors, objects);
    if context.site == Site::Result {
        of_result(&mut items);
    }
    let groups = group(&items);
    let from = context.source.as_ref().map(|source| match source {
        Source::Assignment { op, names } => format!("`{}`", assignment_text(op, names, s)),
        Source::Impl { tuple } => impl_text(tuple),
        Source::TraitDefault => "the trait's default implementation".to_string(),
    });
    let label = format!("`{}`", context.label);
    // A headline states the requirement of a missing value without the type
    // that requires it, which the line `Expected:` names.
    let stated = || -> Vec<Item> {
        let mut stated = items.clone();
        if let ([i], [e]) = (stated.as_mut_slice(), errors)
            && let Some(Problem::Present(ty)) = &e.problem
        {
            i.expected = crate::problem::present_value(ty, e.noun, None, s);
        }
        stated
    };
    let head = match context.site {
        Site::Argument => arguments_headline(&label, &stated(), s),
        Site::Option => options_headline(&stated()),
        Site::Result => result_headline(&label, from.as_deref(), &items),
        Site::Value | Site::File => {
            headline(context.attempt.opening(), &label, from.as_deref(), &items)
        }
    };
    let mut lines = detail(&groups);
    let skipped = fields_blocking_rules(
        context.type_name.as_deref(),
        &context.variant,
        errors,
        lookup,
    );
    if skipped > 0 {
        lines.push_str(&format!(
            "\n  The rules were not evaluated: {skipped} {} invalid",
            if skipped == 1 {
                "field is"
            } else {
                "fields are"
            }
        ));
    }
    let admits = context
        .flags
        .and_then(|f| flags_closing(errors, f == TypesArgument::Calc, s));
    let undeclared = || match errors.iter().any(|e| e.code == "unknown_column") {
        true => vec![Suggestion::words(
            "remove the column, or declare it in the type",
        )],
        false => Vec::new(),
    };
    let column_lines = context.column.as_ref().map_or_else(undeclared, |c| {
        let op = match &context.source {
            Some(Source::Assignment { op, .. }) => Some(op.as_str()),
            _ => None,
        };
        column_closing(c, errors, op, lookup, s)
    });
    let words = |t: Vec<String>| t.into_iter().map(Suggestion::words);
    let mut suggested: Vec<Suggestion> = words(suggestions(&groups)).collect();
    let mut given = given_suggestions(errors, context.given.as_ref(), objects, s);
    if context.attempt == Attempt::Update {
        let converted = zones_converted(context, lookup, s);
        for (e, hint) in errors.iter().zip(&mut given) {
            if e.code == "zone_mismatch" && e.segments.len() == 1 && converted.is_some() {
                hint.clone_from(&converted);
            }
        }
    }
    let admitted = admits.is_some();
    let hints = errors.iter().zip(&given).filter_map(|(e, h)| {
        let covered = admitted && e.code == "nan_value" && !is_time_nan(e);
        h.clone().filter(|_| !covered)
    });
    // A suggestion of a call stays one, in which the host writes the caller's
    // expressions.
    for x in hints
        .map(Suggestion::words)
        .chain(column_lines)
        .chain(admits.map(Suggestion::words))
        .chain(factor_hint(errors, context, lookup, s))
        .chain(zone_hint(errors, context, lookup, s))
        .chain(declaration_hint(errors, s))
        .chain(context.closing.iter().map(|c| c.suggestion(s)))
    {
        let text = x.text(s);
        if !text.is_empty() && !suggested.iter().any(|y| y.text(s) == text) {
            suggested.push(x);
        }
    }
    let problems = problem_rows(errors, given, hidden, s);
    if let Some(w) = &wrong {
        let mut d = w.record(s);
        d.problems = problems;
        return d;
    }
    let entry = catalog::record_entry(context.site.code())
        .expect("every site's code is an entry of the catalog");
    Diagnostic {
        argument: None,
        code: entry.code(),
        kind: entry.kind,
        severity: entry.severity,
        function: None,
        headline: head,
        detail: (!lines.is_empty()).then_some(lines),
        expected: None,
        received: None,
        suggestions: suggested
            .into_iter()
            // A write or a change of columns after which a rule fails its check.
            .chain(
                from.is_some()
                    .then(|| replace_rules_suggestion(&items))
                    .flatten(),
            )
            .collect(),
        problems,
        cause: None,
    }
}

/// The conversion of a table whose date-times are in another zone than the
/// declaration of its type to which an update converts it: the calls that
/// read the columns without the type, which a conversion between two
/// declarations of one type requires, and convert them with their zones; `None`
/// where the type is no table type. A plain table of the host loses facts of the
/// columns, which the text then names.
fn zones_converted(context: &Context, lookup: &dyn TypeLookup, s: &dyn Syntax) -> Option<String> {
    let of = &context.label;
    let name = QualifiedName::parse(of).ok()?;
    let Some(TypeDef::Table(_)) = lookup.find(&name) else {
        return None;
    };
    let x = || CallExpr::Reference("x".to_string());
    let plain = s.action(&HostAction::PlainDataFrame);
    let left = match plain {
        Some(_) => context.facts_left.sentence(s),
        None => String::new(),
    };
    let columns = plain.map_or_else(|| call("R8::to_raven", &[("x", x())]), CallExpr::Source);
    let convert = call(
        "R8::convert",
        &[
            ("x", columns),
            ("type", CallExpr::Type(of.to_string())),
            ("convert_zones", CallExpr::Logical(true)),
        ],
    );
    Some(format!(
        "keep the instants and give them the zone of the type with `{}`{left}",
        s.call(&convert)
    ))
}

/// `(problems, hints, hidden, syntax) -> rows`: the rows of the problems
/// `errors` with the hint of each ([`given_suggestions`]), worded in `s`;
/// `hidden` withholds the content of every value found.
pub fn problem_rows(
    errors: &[ValueError],
    hints: Vec<Option<String>>,
    hidden: bool,
    s: &dyn Syntax,
) -> Vec<ProblemRow> {
    let s: &dyn Syntax = &ValuesHidden { syntax: s, hidden };
    let neutral = ValuesHidden {
        syntax: &Neutral,
        hidden,
    };
    let sentence = |e: &ValueError, s| e.sentence(s).unwrap_or_else(|| e.message.clone());
    errors
        .iter()
        .zip(hints)
        .map(|(e, hint)| ProblemRow {
            code: e.code.to_string(),
            path: e.path_in(&neutral),
            rule: e.rule.as_ref().map(|r| r.to_string()),
            // The rule's position among its scope's rules, from 1, as
            // `r8rules()` indexes it.
            rule_index: e.rule_index.map(|i| i as u64 + 1),
            message: sentence(e, s),
            neutral_message: sentence(e, &neutral),
            expected: match &e.problem {
                // The form alone, which the item's sentence holds a part of.
                Some(p @ crate::problem::Problem::Stored(_)) => {
                    p.expected(e.noun, s).unwrap_or_default()
                }
                _ => Item::of(e, s).requirement(),
            },
            place: crate::problem::positioned(&e.segments, hidden),
            suggestion: e.nearest_shown(&neutral).map(str::to_string),
            hint,
            diagnosis: e.diagnosis.clone().filter(|_| !hidden),
            hidden,
        })
        .collect()
}

/// The refusal of a wrong kind of object, where the one problem of a call's
/// arguments is `not_implementor` or `missing_value` of `R8::Table` or
/// `R8::Tabular` at an argument's root and `objects` describes the argument;
/// `None` otherwise.
fn wrong_kind(
    site: Site,
    items: &[Item],
    errors: &[ValueError],
    objects: &dyn Objects,
) -> Option<WrongKind> {
    let ([item], [e]) = (items, errors) else {
        return None;
    };
    let [Segment::Field(argument)] = e.segments.as_slice() else {
        return None;
    };
    if site != Site::Argument
        || !matches!(item.code.as_str(), "not_implementor" | "missing_value")
        || item.place.is_some()
    {
        return None;
    }
    let takes = [(Takes::Table, "R8::Table"), (Takes::Tabular, "R8::Tabular")]
        .into_iter()
        .find(|(_, t)| item.expected == implementor_expected(t))
        .map(|(t, _)| t)?;
    Some(WrongKind {
        argument: argument.clone(),
        takes,
        received: objects.argument(errors, argument)?,
    })
}

/// `errors -> (code, message)`: the refusal of a value whose problems are
/// `errors`, for a host that raises one code: the first problem's code, or
/// the record's code where `errors` is empty, and the [`record`] of every
/// problem rendered in the syntax `s`.
pub fn value_refusal(
    errors: &[ValueError],
    context: &Context,
    objects: &dyn Objects,
    lookup: &dyn TypeLookup,
    s: &dyn Syntax,
) -> (String, String) {
    let d = record(errors, context, objects, lookup, s);
    let code = errors
        .first()
        .map_or(d.code.clone(), |e| e.code.to_string());
    (code, d.render(s))
}

/// The text of the assignment by the operator or the function `op` of the
/// names `names`, in the syntax `s`: `x$n <- value` for `$`, `x[["n"]] <- value`
/// for `[[`, `x[c("a", "b")] <- value` for `[`, `x[i, c("a", "b")] <- value`
/// for `[,`, the write of cells, with the first three names of more than four,
/// and `op()` for a function.
pub fn assignment_text(op: &str, names: &[String], s: &dyn Syntax) -> String {
    let quoted = |n: &String| s.lit(&Lit::Str(n.clone()));
    let first = names.first().cloned().unwrap_or_default();
    if op == "$" {
        let name = crate::report::code_path(&[Segment::Field(first)], s);
        return format!("x${name} <- value");
    }
    if op == "[[" {
        return format!("x[[{}]] <- value", quoted(&first));
    }
    if op != "[" && op != "[," {
        return format!("{op}()");
    }
    let rows = if op == "[," { "i, " } else { "" };
    let shown: Vec<String> = if names.len() > 4 {
        names[..3]
            .iter()
            .map(quoted)
            .chain(std::iter::once("...".to_string()))
            .collect()
    } else {
        names.iter().map(quoted).collect()
    };
    let index = shown.join(", ");
    if names.len() == 1 {
        format!("x[{rows}{index}] <- value")
    } else {
        format!("x[{rows}c({index})] <- value")
    }
}

/// The number of invalid top-level fields of `errors` that kept the rules of
/// the type `type_name`, or of its variant `variant`, from running: 0 where
/// the type has no rules or a rule ran, a problem whose code begins with
/// `rule_`.
fn fields_blocking_rules(
    type_name: Option<&str>,
    variant: &str,
    errors: &[ValueError],
    lookup: &dyn TypeLookup,
) -> usize {
    let Some(q) = type_name.and_then(|t| QualifiedName::parse(t).ok()) else {
        return 0;
    };
    if errors.iter().any(|e| e.code.starts_with("rule_")) {
        return 0;
    }
    let has_rules = match lookup.find(&q) {
        Some(TypeDef::Struct(t)) => !t.rules.is_empty(),
        Some(TypeDef::Table(t)) => !t.rules.is_empty(),
        Some(TypeDef::Enum(e)) => e.variants.iter().any(|v| {
            v.name.as_str() == variant
                && matches!(&v.kind, VariantKind::Struct { rules, .. } if !rules.is_empty())
        }),
        None => false,
    };
    if !has_rules {
        return 0;
    }
    // A field by its name; every other place at the top, such as an element,
    // is one place.
    let mut fields: Vec<&str> = Vec::new();
    for e in errors.iter().filter(|e| !e.segments.is_empty()) {
        let top = match &e.segments[0] {
            Segment::Field(k) | Segment::Column(k) => k.as_str(),
            _ => "",
        };
        if !fields.contains(&top) {
            fields.push(top);
        }
    }
    fields.len()
}

/// What an assignment to the column `c` by the operator or function `op` may
/// be instead, where `errors` are of its values: for a column that the type
/// declares, a transformed column is another quantity, under another name, or
/// a column of a raven, and a write of its cells (`[,`) has no closing; for
/// another column, whose write keeps its type, `r8set()` with `types`
/// replaces the column and its type, where the problems are of the type and
/// not of values that no type admits, and not all violations of the table's
/// rules, which `r8set()` checks as well. A column that the type, which takes no
/// others, does not declare has a place in a raven.
fn column_closing(
    c: &ColumnWritten,
    errors: &[ValueError],
    op: Option<&str>,
    lookup: &dyn TypeLookup,
    s: &dyn Syntax,
) -> Vec<Suggestion> {
    const OTHER: [&str; 4] = [
        "column_length",
        "column_name",
        "column_type",
        "declaration_changed",
    ];
    if errors.iter().any(|e| e.code == "unknown_column") {
        return vec![Suggestion::call(
            call("R8::to_raven", &[("", reference("x"))]),
            "gives a table that takes any column",
        )];
    }
    if errors.iter().any(|e| OTHER.contains(&e.code)) {
        return Vec::new();
    }
    let declared = QualifiedName::parse(&c.of)
        .ok()
        .and_then(|q| match lookup.find(&q) {
            Some(TypeDef::Table(t)) => Some(t.columns.iter().any(|d| d.name.as_str() == c.name)),
            _ => None,
        })
        .unwrap_or(false);
    // The call that gives the column of the table `x` the type of the values, `effect`
    // what it does; without a type that states them, the argument that takes one.
    let replace = |x: CallExpr, effect: &str| {
        let ty = type_of_values(errors).and_then(|ty| whole_type(&ty));
        let Some(ty) = ty else {
            let set = s.function("R8::set");
            let raven = match declared {
                true => format!("make `x` a raven by `{}`, and ", s.function("R8::to_raven")),
                false => String::new(),
            };
            return Suggestion::words(format!(
                "{raven}give `{}` a type that admits the values, by the argument `types` of `{set}`",
                c.name
            ));
        };
        let of = |what: CallExpr| CallExpr::record([(c.name.as_str(), what)]);
        let values = of(variable("value"));
        let call = call("R8::set", &[("", x), ("", values), ("types", of(ty))]);
        Suggestion::call(call, effect)
    };
    if !declared {
        const ANY_TYPE: [&str; 3] = ["column_length", "not_microsecond", "unknown_attributes"];
        let write = matches!(op, Some("$" | "[[" | "[" | "[," | "r8set" | "r8set_types"));
        let of_rules = errors
            .iter()
            .all(|e| matches!(e.code, "rule_violation" | "rule_error"));
        if !write
            || of_rules
            || errors
                .iter()
                .any(|e| ANY_TYPE.contains(&e.code) || e.code == "column_type_changed")
        {
            return Vec::new();
        }
        return vec![replace(reference("x"), "replaces the column and its type")];
    }
    if op == Some("[,") {
        return Vec::new();
    }
    vec![
        Suggestion::words(format!(
            "give a transformed column a name other than `{}`, which `{}` declares",
            c.name, c.of
        )),
        replace(
            call("R8::to_raven", &[("", reference("x"))]),
            "replaces the column and its type, in a raven",
        ),
    ]
}

/// The call that gives the texts of a column of a table the type of a factor whose
/// levels the caller lists, in a host without ravens, whose table's type does not declare
/// the column: an open factor takes a factor, since texts state no order of levels. In
/// R, the facts of the object given decide the suggestion ([`suggestions_of_given()`]).
fn factor_hint(
    errors: &[ValueError],
    context: &Context,
    lookup: &dyn TypeLookup,
    s: &dyn Syntax,
) -> Option<Suggestion> {
    if s.has("R8::to_raven") {
        return None;
    }
    let of = QualifiedName::parse(&context.label).ok()?;
    let Some(TypeDef::Table(of)) = lookup.find(&of) else {
        return None;
    };
    errors.iter().find_map(|e| {
        let (Some(Problem::Kind { kind, .. }), Some(Shown::Values(found))) = (&e.problem, &e.found)
        else {
            return None;
        };
        let (ValueKind::Factor { ordered }, ColumnKind::Character) = (kind, found.0) else {
            return None;
        };
        let [Segment::Field(name) | Segment::Column(name)] = &e.segments[..] else {
            return None;
        };
        if of.columns.iter().any(|c| c.name.as_str() == name) {
            return None;
        }
        let order = (*ordered == Some(true)).then_some(("ordered", CallExpr::Logical(true)));
        let mut arguments = vec![("levels", hole("the levels in their order"))];
        arguments.extend(order.clone());
        let ty = call("R8::type_factor", &arguments);
        let open = call("R8::type_factor_open", &Vec::from_iter(order));
        let types = CallExpr::record([(name.as_str(), ty)]);
        Some(Suggestion::call(
            call("R8::set", &[("x", reference("x")), ("types", types)]),
            format!(
                "makes the texts a factor of the levels that you list in their order; `{}` then opens its levels",
                s.call(&open)
            ),
        ))
    })
}

/// The code that gives a date-time of a list the zone that the first problem of a zone
/// among `errors` requires, and the argument that converts the date-times of a table,
/// where the value is one; `None` for a host without such code ([`Syntax::in_zone`]).
fn zone_hint(
    errors: &[ValueError],
    context: &Context,
    lookup: &dyn TypeLookup,
    s: &dyn Syntax,
) -> Option<Suggestion> {
    let zone = errors.iter().find_map(|e| match (&e.problem, &e.found) {
        (Some(Problem::Zone(zone)), _) => Some(zone),
        (Some(Problem::OneZone | Problem::OneZoneVector), Some(Shown::Zones(found))) => {
            Some(&found[0])
        }
        _ => None,
    })?;
    let code = s.in_zone("t", zone.as_deref())?;
    let of = QualifiedName::parse(&context.label).ok();
    let table = match of.and_then(|q| lookup.find(&q)) {
        Some(TypeDef::Table(_)) => format!(
            "; a table's method `{}` and `{}` convert its date-times with `{}`",
            s.function("R8::set"),
            s.function("R8::convert"),
            s.argument("convert_zones", &CallExpr::Logical(true)),
        ),
        _ => String::new(),
    };
    Some(Suggestion::words(format!(
        "for a date-time `t`, `{code}` gives the same instant in that zone{table}"
    )))
}

/// The type without a constraint of the values that `errors` refuse, all of one kind:
/// by the value found, or, where a constraint refuses it, by the kind that the
/// constraint reads. `None` for the kinds whose type states more, such as the levels of
/// a factor or a zone, and where the problems do not tell the kind.
fn type_of_values(errors: &[ValueError]) -> Option<FieldType> {
    use crate::problem::{DATE_NOUN, INTEGER_NOUN, NUMBER_NOUN, STRING_NOUN};
    let kind = |e: &ValueError| match (&e.found, e.code) {
        (Some(Shown::Bool(_)), _) => Some(ColumnKind::Logical),
        (Some(Shown::String { .. }), _) => Some(ColumnKind::Character),
        (Some(Shown::Number(_)), "not_integer") => Some(ColumnKind::Double),
        (Some(Shown::Values(x)), _) => Some(x.0),
        (_, "type_mismatch" | "not_integer") => None,
        _ => match e.noun? {
            INTEGER_NOUN => Some(ColumnKind::Integer),
            NUMBER_NOUN => Some(ColumnKind::Double),
            STRING_NOUN => Some(ColumnKind::Character),
            DATE_NOUN => Some(ColumnKind::Date),
            _ => None,
        },
    };
    let first = kind(errors.first()?)?;
    if errors.iter().any(|e| kind(e) != Some(first)) {
        return None;
    }
    let has = |code: &str| errors.iter().any(|e| e.code == code);
    let ty = match first {
        ColumnKind::Logical => FieldType::Logical,
        ColumnKind::Integer => FieldType::Integer(Default::default()),
        ColumnKind::Double => FieldType::Double(DoubleType {
            nan: has("nan_value"),
            infinite: has("not_finite"),
            ..Default::default()
        }),
        ColumnKind::Character => FieldType::Character(Default::default()),
        ColumnKind::Date => FieldType::Date,
        _ => return None,
    };
    Some(match has("missing_value") {
        true => FieldType::Option {
            inner: Box::new(ty),
        },
        false => ty,
    })
}

/// The calls that write and read a document of another declaration, where a
/// problem of `errors` is a document that does not hold its declarations
/// (`declaration_changed` at `/$declarations`); and for a document that holds
/// them, the types to declare as they were. A read by the declaration of the
/// session states its condition, that the values still fit: a number recorded
/// in `mg` reads as one in `mg/kg` without an error. The `x` of the write is
/// the value in the session that wrote the document, no argument of the read.
fn declaration_hint(errors: &[ValueError], s: &dyn Syntax) -> Vec<Suggestion> {
    let changed = |e: &&ValueError| e.code == "declaration_changed";
    if !errors
        .iter()
        .filter(changed)
        .any(|e| e.path == "/$declarations")
    {
        let mut types: Vec<String> = Vec::new();
        for e in errors.iter().filter(changed) {
            // A qualified name holds no character that a pointer escapes.
            let name = e.path.strip_prefix("/$declarations/");
            if let Some(t) = name.map(|t| format!("`{t}`"))
                && !types.contains(&t)
            {
                types.push(t);
            }
        }
        if types.is_empty() {
            return Vec::new();
        }
        let was = if types.len() == 1 {
            "it was"
        } else {
            "they were"
        };
        return vec![Suggestion::words(format!(
            "declare {} as {was} to read the document, or read it with {} if its values still fit",
            and_list(&types),
            named_argument(s, "declaration", &CallExpr::from("any"))
        ))];
    }
    vec![
        Suggestion::call(
            call(
                "R8::to_json",
                &[("", variable("x")), ("declarations", logical(true))],
            ),
            "writes a document that holds its declarations",
        ),
        Suggestion::call(
            call(
                "R8::from_json",
                &[
                    ("", reference("type")),
                    ("", reference("json")),
                    ("declaration", CallExpr::from("any")),
                ],
            ),
            "reads it with the declaration of this session, if its values still fit",
        ),
    ]
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::diagnostic::Object;
    use crate::ir::IrDocument;
    use crate::problem::{Problem, RSyntax};
    use crate::rules::{DocumentSet, NoLookup};

    /// The objects of a call that gave none, and that describes an argument
    /// where `argument` holds its description.
    struct Stub {
        argument: Option<Received>,
    }

    impl Objects for Stub {
        fn given(&self, errors: &[ValueError]) -> Vec<Option<GivenFacts>> {
            vec![None; errors.len()]
        }
        fn argument(&self, _: &[ValueError], _: &str) -> Option<Received> {
            self.argument.clone()
        }
    }

    const NONE: Stub = Stub { argument: None };

    /// A problem of the field `field` with the code `code` and the message
    /// `message`.
    fn problem(field: &str, code: &'static str, message: &str) -> ValueError {
        ValueError {
            code,
            path: format!("/{field}"),
            segments: vec![Segment::Field(field.into())],
            message: message.into(),
            ..Default::default()
        }
    }

    /// The context of the site `site` of the type `demo::T`.
    fn context(site: Site) -> Context {
        Context::of(site, "demo::T")
    }

    /// A lookup that holds `demo::T`, a table of the columns `a` and `b` with
    /// a rule.
    fn types() -> DocumentSet {
        let doc = r#"{"$ir": 1, "namespace": "demo", "types": [{"kind": "table", "name": "T", "description": "", "version": 1, "columns": [{"name": "a", "type": {"kind": "double"}, "description": ""}, {"name": "b", "type": {"kind": "double"}, "description": ""}], "rules": [{"invariant": {"<": [{"val": ["a"]}, {"val": ["b"]}]}}]}]}"#;
        DocumentSet::from(vec![IrDocument::from_json(doc, &NoLookup).unwrap()])
    }

    /// The headline, the detail, and the suggestions of `d` in R.
    fn lines(d: &Diagnostic) -> (String, String, Vec<String>) {
        (
            d.headline.clone(),
            d.detail.clone().unwrap_or_default(),
            d.suggestions.iter().map(|x| x.text(&RSyntax)).collect(),
        )
    }

    /// Under `hide_values`, no part of the record holds the content of a value
    /// found: of a bound, an allowed set, a repeated value, a rule's fields, and
    /// the operands of a rule's error, nor the allowed value nearest to one; the
    /// requirement, the nearest name of a field, and a length that a rule read
    /// stay.
    #[test]
    fn a_record_that_hides_values_states_the_requirement_and_no_value() {
        use crate::rules::{Diagnosis, EvalError, Shown};
        let found = |field: &str, code, problem, found, nearest: Option<&str>| ValueError {
            problem: Some(problem),
            found: Some(found),
            nearest: nearest.map(str::to_string),
            ..self::problem(field, code, "")
        };
        let level = Problem::Level {
            levels: vec![Lit::Str("id-1".into())],
            total: 2,
        };
        let name = Problem::UnknownField {
            of: "demo::T".into(),
            names: Vec::new(),
        };
        let read = Diagnosis {
            fields: vec![
                (vec![Segment::Field("lo".into())], Shown::number(1234.0)),
                (vec![Segment::Field("w".into())], Shown::Length(3)),
            ],
            ..Default::default()
        };
        let operands = EvalError::Incomparable {
            left: Shown::number(1234.0),
            right: Shown::string("id-1234"),
        };
        let errors = [
            found(
                "n",
                "below_min",
                Problem::AtLeast(Lit::Num(5000.0)),
                Shown::number(1234.0),
                None,
            ),
            found(
                "s",
                "not_a_level",
                level,
                Shown::string("id-1234"),
                Some("id-near"),
            ),
            ValueError {
                problem: Some(name),
                nearest: Some("age".into()),
                ..problem("agee", "unknown_field", "")
            },
            found(
                "u",
                "not_unique",
                Problem::RepeatedValue,
                Shown::string("id-1234"),
                None,
            ),
            ValueError {
                rule_index: Some(0),
                diagnosis: Some(Box::new(read)),
                ..problem("", "rule_violation", "")
            },
            ValueError::rule_error(
                None,
                1,
                String::new(),
                Box::new(operands),
                Some(Box::default()),
            ),
        ];
        let text = |hide_values: bool| {
            let c = Context {
                hide_values,
                ..context(Site::Value)
            };
            let neutral = ValuesHidden {
                syntax: &crate::problem::Neutral,
                hidden: hide_values,
            };
            // The rows of `cnd$problems` hold each problem's sentence.
            let rows: Vec<_> = errors.iter().map(|e| e.sentence(&neutral)).collect();
            let d = record(&errors, &c, &NONE, &NoLookup, &RSyntax);
            format!("{d:?} {rows:?}")
        };
        let (shown, hidden) = (text(false), text(true));
        for part in [
            "lo = 1234",
            "id-1234",
            "compare 1234 and",
            "found 1234",
            "id-near",
        ] {
            assert!(shown.contains(part), "{part}: {shown}");
        }
        assert!(!hidden.contains("1234"), "{hidden}");
        assert!(!hidden.contains("id-near"), "{hidden}");
        for part in [
            "at least 5000",
            "length(w) = 3",
            "cannot compare a number and a string",
            "a string appears more than once",
            "rename `agee` to `age`",
        ] {
            assert!(hidden.contains(part), "{part}: {hidden}");
        }
    }

    /// Each row holds its problem's parts in the host's syntax, and no
    /// diagnosis where the values are withheld.
    #[test]
    fn a_row_holds_its_problem_in_the_syntax_of_the_record() {
        let e = ValueError {
            rule_index: Some(1),
            diagnosis: Some(Box::default()),
            ..problem("a", "type_mismatch", "a number")
        };
        let row = |hidden| {
            let hint = vec![Some("give a number".to_string())];
            problem_rows(std::slice::from_ref(&e), hint, hidden, &RSyntax).remove(0)
        };
        let shown = row(false);
        assert_eq!(shown.expected, Item::of(&e, &RSyntax).expected);
        assert_eq!(shown.place, e.segments);
        assert_eq!(shown.hint.as_deref(), Some("give a number"));
        assert_eq!((shown.hidden, shown.diagnosis.is_some()), (false, true));
        assert_eq!(shown.rule_index, Some(2));
        let hidden = row(true);
        assert_eq!((hidden.hidden, hidden.diagnosis.is_some()), (true, false));
    }

    /// Each site takes its code and its headline.
    #[test]
    fn each_site_has_its_code_and_headline() {
        let e = [problem("a", "type_mismatch", "a number")];
        let got: Vec<(String, String)> = Site::ALL
            .into_iter()
            .map(|site| {
                let d = record(&e, &context(site), &NONE, &NoLookup, &RSyntax);
                (d.code, d.headline)
            })
            .collect();
        let field = "`demo::T` has 1 invalid field.";
        let argument = "`a` has an invalid value.";
        assert_eq!(
            got,
            [
                ("value_problems", field),
                ("value_problems_file", field),
                ("value_problems_argument", argument),
                ("value_problems_option", argument),
                (
                    "value_problems_result",
                    "`demo::T` returned a result that fails its return type. The arguments passed their checks; the code of `demo::T` must return a value of that type."
                ),
            ]
            .map(|(c, h)| (c.to_string(), h.to_string()))
        );
        // An attempt other than a check opens the headline of a value and of
        // a file; the provider of a result follows the function.
        let mut c = context(Site::File);
        c.attempt = Attempt::Read;
        let d = record(&e, &c, &NONE, &NoLookup, &RSyntax);
        assert_eq!(d.headline, "Cannot read `demo::T`: 1 invalid field.");
        let openings = [
            Attempt::Check,
            Attempt::Read,
            Attempt::Write,
            Attempt::Update,
            Attempt::Resolve,
        ]
        .map(Attempt::opening);
        assert_eq!(
            openings,
            [
                None,
                Some("Cannot read"),
                Some("Cannot write"),
                Some("Cannot update to"),
                Some("Cannot resolve")
            ]
        );
        let mut c = context(Site::Result);
        let mut from = |p: Source| {
            c.source = Some(p);
            record(&e, &c, &NONE, &NoLookup, &RSyntax).headline
        };
        assert_eq!(
            [
                from(Source::TraitDefault),
                from(Source::Impl {
                    tuple: vec!["demo::A".into()]
                }),
                from(Source::Impl {
                    tuple: vec!["demo::A".into(), "demo::B".into()]
                }),
            ],
            [
                "`demo::T` returned a result from the trait's default implementation that fails its return type. The arguments passed their checks; the code of the trait's default implementation must return a value of that type.",
                "`demo::T` returned a result from its method for `demo::A` that fails its return type. The arguments passed their checks; the code of its method for `demo::A` must return a value of that type.",
                "`demo::T` returned a result from its method for (`demo::A`, `demo::B`) that fails its return type. The arguments passed their checks; the code of its method for (`demo::A`, `demo::B`) must return a value of that type.",
            ]
        );
        for site in Site::ALL {
            assert_eq!(Site::of_code(site.code()), Some(site));
        }
        assert_eq!(Site::of_code("value_problems_other"), None);
    }

    /// A value's refusal carries the first problem's code and the record of
    /// every problem; without problems, the record's code.
    #[test]
    fn a_value_refusal_carries_the_first_code_and_every_problem() {
        let e = [
            problem("a", "type_mismatch", "a number"),
            problem("b", "missing_value", "a string"),
        ];
        let (code, text) = value_refusal(&e, &context(Site::Value), &NONE, &NoLookup, &RSyntax);
        assert_eq!(code, "type_mismatch");
        assert_eq!(
            text,
            record(&e, &context(Site::Value), &NONE, &NoLookup, &RSyntax).render(&RSyntax)
        );
        assert!(text.contains("`a` [type_mismatch]") && text.contains("`b` [missing_value]"));
        let (code, _) = value_refusal(&[], &context(Site::Value), &NONE, &NoLookup, &RSyntax);
        assert_eq!(code, "value_problems");
    }

    /// A write of a declared column names the write, the rules that invalid
    /// fields kept from running, and the column's closings before the site's.
    #[test]
    fn a_write_of_a_declared_column_names_its_closings() {
        let mut c = context(Site::Value);
        c.type_name = Some("demo::T".into());
        c.source = Some(Source::Assignment {
            op: "$".into(),
            names: vec!["a".into()],
        });
        c.column = Some(ColumnWritten {
            name: "a".into(),
            of: "demo::T".into(),
        });
        c.closing = vec![SiteSuggestion::RownamesTo {
            column: "id".into(),
        }];
        let two = [
            problem("a", "type_mismatch", "m"),
            problem("b", "type_mismatch", "m"),
        ];
        let (head, detail, suggestions) = lines(&record(&two, &c, &NONE, &types(), &RSyntax));
        assert_eq!(head, "`demo::T` from `x$a <- value` has 2 invalid fields.");
        assert!(detail.ends_with("\n  The rules were not evaluated: 2 fields are invalid"));
        assert_eq!(
            suggestions,
            [
                "give a transformed column a name other than `a`, which `demo::T` declares",
                "make `x` a raven by `r8to_raven()`, and give `a` a type that admits the values, by the argument `types` of `r8set()`",
                "r8to_raven(x, rownames_to = \"id\") keeps the row names in the column `id`",
            ]
        );
        // A column that the type does not declare is replaced with its type.
        c.column = Some(ColumnWritten {
            name: "z".into(),
            of: "demo::T".into(),
        });
        let e = [problem("a", "type_mismatch", "a number")];
        let (_, detail, suggestions) = lines(&record(&e, &c, &NONE, &types(), &RSyntax));
        assert!(detail.ends_with("\n  The rules were not evaluated: 1 field is invalid"));
        assert_eq!(
            suggestions,
            [
                "give `z` a type that admits the values, by the argument `types` of `r8set()`",
                "r8to_raven(x, rownames_to = \"id\") keeps the row names in the column `id`",
            ]
        );
        // The type is that of the values, where the problems tell their kind.
        let e = |code, noun, found| ValueError {
            noun,
            found: Some(found),
            ..problem("z", code, "m")
        };
        let number = || Shown::Number("2.5".into());
        let kind = |k: &str| Shown::Kind(k.into());
        let (whole, real) = (Some("an integer"), Some("a number"));
        let below = || e("below_min", whole, Shown::Sensitive);
        for (errors, ty) in [
            (vec![below()], Some("type_integer()")),
            (
                vec![e("not_integer", whole, number())],
                Some("type_double()"),
            ),
            (
                vec![e(
                    "type_mismatch",
                    None,
                    Shown::values(ColumnKind::Character, "words of a host"),
                )],
                Some("type_character()"),
            ),
            (
                vec![below(), e("missing_value", whole, Shown::Missing)],
                Some("type_integer(na = TRUE)"),
            ),
            (
                vec![e("not_finite", real, number())],
                Some("type_double(infinite = TRUE)"),
            ),
            (vec![e("type_mismatch", None, kind("a factor"))], None),
            (vec![below(), e("above_max", real, number())], None),
        ] {
            let (_, _, suggestions) = lines(&record(&errors, &c, &NONE, &types(), &RSyntax));
            let call = ty.map(|ty| {
                format!("r8set(x, list(z = value), types = list(z = {ty})) replaces the column and its type")
            });
            let words =
                "give `z` a type that admits the values, by the argument `types` of `r8set()`";
            let want = call.unwrap_or_else(|| words.to_string());
            assert!(suggestions.contains(&want), "{want}: {suggestions:?}");
        }
        let e = [ValueError::unknown_column("z", &[])];
        let (_, detail, suggestions) = lines(&record(&e, &c, &NONE, &types(), &RSyntax));
        assert!(detail.contains("Expected: a column that the table's type declares"));
        let without = record(&e, &context(Site::Value), &NONE, &types(), &Neutral);
        assert_eq!(
            lines(&without).2,
            ["remove the column, or declare it in the type"]
        );
        assert_eq!(
            suggestions[0],
            "r8to_raven(x) gives a table that takes any column"
        );
        let e = [ValueError {
            noun: Some("a number"),
            ..problem("a", "above_max", "a number")
        }];
        // The call is written in the host's syntax.
        let text = record(&e, &c, &NONE, &types(), &Neutral).render(&Neutral);
        assert!(text.contains("replaces the column"), "{text}");
        assert!(
            !text.contains("r8set"),
            "R's name in the neutral syntax: {text}"
        );
        c.column = None;
        let mut e = problem("$declarations", "declaration_changed", "m");
        e.path = "/$declarations".into();
        let (_, _, suggestions) = lines(&record(&[e], &c, &NONE, &types(), &RSyntax));
        for call in [
            "r8to_json(x, declarations = TRUE) writes a document that holds its declarations",
            "r8from_json(type, json, declaration = \"any\") reads it with the declaration of this session, if its values still fit",
        ] {
            assert!(suggestions.iter().any(|x| x == call), "{suggestions:?}");
        }
        // Each call refers to the arguments of the failed call, for which a host
        // writes the caller's; the `x` of the write of a document is none.
        let of = |name: &str| Some(variable(&format!("my_{name}")));
        let written = |e: &ValueError, c: &Context| -> Vec<String> {
            let d = record(std::slice::from_ref(e), c, &NONE, &types(), &RSyntax);
            let calls = d.suggestions.into_iter().filter_map(|x| x.call);
            calls
                .map(|x| RSyntax.call(&x.with_arguments(&of)))
                .collect()
        };
        let mut e = problem("$declarations", "declaration_changed", "m");
        e.path = "/$declarations".into();
        c.closing = vec![SiteSuggestion::StoreAsDeclared {
            of: "x".into(),
            columns: vec!["w".into()],
        }];
        assert_eq!(
            written(&e, &c),
            [
                "r8to_json(x, declarations = TRUE)",
                "r8from_json(my_type, my_json, declaration = \"any\")",
                "r8set(my_x, values = list(w = my_x$w))",
            ]
        );
        c.column = Some(ColumnWritten {
            name: "z".into(),
            of: "demo::T".into(),
        });
        // A rule that ran leaves no line of rules not evaluated.
        let ran = [problem("a", "rule_violation", "m")];
        let (_, detail, _) = lines(&record(&ran, &c, &NONE, &types(), &RSyntax));
        assert!(!detail.contains("not evaluated"));
    }

    /// An argument that is no R8 table, refused at its root, is the plain
    /// export's refusal where the host describes it, which keeps the problem.
    #[test]
    fn a_wrong_kind_of_argument_is_the_plain_refusal() {
        let mut e = problem("x", "not_implementor", "m");
        e.problem = Some(Problem::Implementor(
            QualifiedName::parse("R8::Table").unwrap(),
        ));
        let list = Received {
            object: Object::List,
            class: Some("list".into()),
            length: Some(2),
            rows: None,
            columns: None,
            text: None,
            at: None,
        };
        let described = Stub {
            argument: Some(list),
        };
        let c = context(Site::Argument);
        let d = record(
            std::slice::from_ref(&e),
            &c,
            &described,
            &NoLookup,
            &RSyntax,
        );
        assert_eq!(d.code, "not_r8_table");
        assert_eq!(d.headline, "`x` must be an R8 table, not a list.");
        // Without a description, or at another site, the record is the site's.
        let d = record(std::slice::from_ref(&e), &c, &NONE, &NoLookup, &RSyntax);
        assert_eq!(d.code, "value_problems_argument");
        let d = record(&[e], &context(Site::Value), &described, &NoLookup, &RSyntax);
        assert_eq!(d.code, "value_problems");
    }

    /// An assignment is written in each of its forms.
    #[test]
    fn an_assignment_is_written_in_each_form() {
        let names = |n: &[&str]| n.iter().map(|x| x.to_string()).collect::<Vec<_>>();
        let s = &RSyntax;
        assert_eq!(assignment_text("$", &names(&["a"]), s), "x$a <- value");
        assert_eq!(
            assignment_text("$", &names(&["my col"]), s),
            "x$`my col` <- value"
        );
        assert_eq!(
            assignment_text("[[", &names(&["a"]), s),
            "x[[\"a\"]] <- value"
        );
        assert_eq!(assignment_text("[", &names(&["a"]), s), "x[\"a\"] <- value");
        assert_eq!(
            assignment_text("[", &names(&["a", "b"]), s),
            "x[c(\"a\", \"b\")] <- value"
        );
        assert_eq!(
            assignment_text("[,", &names(&["a", "b", "c", "d", "e"]), s),
            "x[i, c(\"a\", \"b\", \"c\", ...)] <- value"
        );
        assert_eq!(assignment_text("r8set", &[], s), "r8set()");
    }
}

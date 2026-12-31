//! Validation of a value against its type.
//!
//! [`validate`] checks a value's JSON form against a named type: every field
//! type, constraint, and rule, collecting every error with a stable code, a
//! JSON Pointer path, and, for a rule, its ID. A value's JSON form is the form
//! [`crate::canonical::to_document`] writes: an absent field is `null` or an
//! omitted member, and the document envelope (`"$type"`, `"$types"`, `"$declarations"`, and `"$ir"`) is
//! accepted on the outermost object.
//!
//! [`validate_access`] checks a value in any host form through
//! [`Access`]; [`validate`] is its JSON instance. Paths are the JSON Pointers
//! of the JSON form whatever the host form, and are rendered only for an
//! error.

use std::borrow::Cow;
use std::collections::{HashMap, HashSet};

pub use crate::canonical::{validate, validate_with_cache};

use crate::message::{group_digits, pluralize};
use crate::name_index::{NameIndex, declared_at};
use std::sync::Arc;

use regex::Regex;

use crate::access::{
    Access, CSC_FORM, Codes, DATE_MAX_DAYS, DATE_MIN_DAYS, Form, MISSING_CODE, POSIXCT_MICROS,
    SemiNode, Storage, Unnamed, is_csc_well_formed,
};
use crate::compiled::CompiledObject;
use crate::ir::{
    CharacterType, DoubleType, FieldDef, FieldType, IntegerType, RuleDef, TableDef, TypeDef,
    VariantKind,
};
use crate::name::{Name, QualifiedName};
use crate::problem::{Held, Lit, NameOrder, Problem, Segment, listed_values};
use crate::rules::fault::{Part, phrase};
use crate::rules::{CompiledRule, Outcome, RowRule, RowScope, RuleError, Shown, TypeLookup};

/// A problem in a value.
#[derive(Debug, Clone, PartialEq, Default)]
pub struct ValueError {
    /// A stable code, such as `missing_field`.
    pub code: &'static str,
    /// A JSON Pointer into the value's JSON form.
    pub path: String,
    /// The ID of the violated rule, for `rule_violation` and `rule_error`,
    /// when the rule has one.
    pub rule: Option<Name>,
    /// The violated rule's 0-based position among its scope's rules, for
    /// `rule_violation` and `rule_error`.
    pub rule_index: Option<usize>,
    /// The message.
    pub message: String,
    /// The values a violated rule read, for the first violations of each
    /// rule ([`DIAGNOSED`]); `None` for other problems.
    pub diagnosis: Option<Box<crate::rules::Diagnosis>>,
    /// The path as typed segments, from which a host writes it in its own
    /// syntax; `path` is their JSON Pointer.
    pub segments: Vec<crate::problem::Segment>,
    /// What the value fails, for a host to write its message.
    pub problem: Option<crate::problem::Problem>,
    /// The value found: bounded in size, and withheld for a `sensitive` field.
    pub found: Option<crate::rules::Shown>,
    /// The nearest allowed name or value: of a field, a column, a variant, an
    /// argument, or a value of `values`.
    pub nearest: Option<String>,
    /// An action that the validator or the reader of a call decides, which
    /// the problem's sentence writes after it: for `missing_value` at a
    /// member of a document, or at an argument of a document of a call, to
    /// omit it (`call::read_call()`); for `not_unique` of a column that a table marks
    /// `unique`, the call that removes the mark. A remedy that the problem decides is the
    /// problem's ([`Problem::PresentCode`], [`Problem::ReservedName`]).
    pub suggestion: Option<crate::diagnostic::Suggestion>,
    /// The kind of the value that a constraint of a scalar type holds, as the
    /// noun phrase of what a message expects (`an integer`, `a number`, `a
    /// string`, `a date`, `a date-time`); `None` for another problem.
    pub noun: Option<&'static str>,
}

/// The problem of the column `name`, which a closed table's type does not declare among
/// `columns`, and the nearest declared name.
fn unknown_column<C: crate::ir::Column>(name: &str, columns: &[C]) -> (Problem, Option<String>) {
    let declared = || columns.iter().map(|c| c.field().name.as_str());
    let names = match columns.len() <= crate::problem::LISTED_NAMES {
        true => declared().map(str::to_string).collect(),
        false => Vec::new(),
    };
    let nearest = crate::name::nearest_column(name, declared()).map(str::to_string);
    (Problem::UnknownColumn { names }, nearest)
}

impl ValueError {
    /// `unknown_column`: the column `name` given to a table whose type declares
    /// `columns` and takes no others.
    pub(crate) fn unknown_column(name: &str, columns: &[crate::ir::ColumnDef]) -> ValueError {
        let (problem, nearest) = unknown_column(name, columns);
        let form = Form {
            code: "unknown_column",
            suffix: String::new(),
            parts: Box::new((problem, None)),
        };
        let mut e = ValueError::of_form(form, vec![Segment::Column(name.to_string())]);
        e.nearest = nearest;
        e.message = e.sentence(&crate::problem::Neutral).unwrap_or_default();
        e
    }

    /// `unknown_type`: the value at `path` names the type `q`, which the
    /// registry does not hold ([`Problem::UnknownType`]).
    pub fn unknown_type(path: String, q: &QualifiedName) -> ValueError {
        let mut e = ValueError {
            code: "unknown_type",
            path,
            problem: Some(Problem::UnknownType(q.to_string())),
            ..Default::default()
        };
        e.message = e.sentence(&crate::problem::Neutral).unwrap_or_default();
        e
    }

    /// `type_stale`: the value itself is of the stale type `q`, as `lookup` tells
    /// why it is stale.
    pub fn type_stale(q: &QualifiedName, lookup: &dyn TypeLookup) -> ValueError {
        let (fact, repair) = stale_clause(q, lookup);
        let mut e = ValueError::of_form(Form::new("type_stale", fact), Vec::new());
        e.suggestion = Some(repair);
        e.message = e.sentence(&crate::problem::Neutral).unwrap_or_default();
        e
    }

    /// `(form, segments) -> ValueError`: the problem `form` of a host form at
    /// the typed path `segments`, for a host that refuses a value before the
    /// validator reads it, as Python's capture of an object does.
    pub fn of_form(form: Form, segments: Vec<Segment>) -> ValueError {
        let path = crate::problem::pointer(&segments) + &form.suffix;
        let (problem, found) = *form.parts;
        let mut e = ValueError {
            code: form.code,
            path,
            segments,
            problem: Some(problem),
            found,
            ..Default::default()
        };
        e.message = e.sentence(&crate::problem::Neutral).unwrap_or_default();
        e
    }

    /// Whether the problem is a type that the registry does not hold.
    pub fn is_unknown_type(&self) -> bool {
        self.code == "unknown_type"
    }

    /// Whether the registry does not hold the type of the value itself, whose
    /// record a host that holds it registers before it makes the value again.
    /// `false` for the type of a part of the value.
    pub fn is_own_type_unknown(&self) -> bool {
        self.is_unknown_type() && self.path.is_empty()
    }

    /// The qualified names of the types that the problems `errors` name and
    /// the registry does not hold ([`Problem::UnknownType`]), each once, in
    /// the problems' order: the facts `types` of the refusal of a document,
    /// `document_types_unregistered`
    /// ([`crate::diagnostic::messages::document::DocumentTypesUnregistered`]).
    pub fn unregistered_types(errors: &[ValueError]) -> Vec<String> {
        let mut types: Vec<String> = Vec::new();
        for e in errors {
            if let Some(Problem::UnknownType(q)) = &e.problem
                && !types.contains(q)
            {
                types.push(q.clone());
            }
        }
        types
    }

    /// The problem's suggestion in the syntax `s`, as a message of a value's
    /// problems states it ([`crate::diagnostic::problems::Item::of`]): `None`
    /// where the problem has none.
    pub fn fix(&self, s: &dyn crate::problem::Syntax) -> Option<String> {
        crate::diagnostic::problems::Item::of(self, s).fix
    }

    /// `rule_error`: the rule `rule` at position `index` among its scope's
    /// rules fails to evaluate at `path`, with the error `e` and the values
    /// the rule reads (`diagnosis`), without the operands of its comparison.
    /// The problem is the typed error ([`Problem::Evaluation`]), from which a
    /// host words the message in its syntax; `message` is its sentence in the
    /// host-neutral syntax. Every value the error found is withheld where the
    /// rule reads a `sensitive` field
    /// ([`crate::rules::Diagnosis::reads_sensitive`]), and without a diagnosis,
    /// which alone tells what the rule reads.
    pub fn rule_error(
        rule: Option<Name>,
        index: usize,
        path: String,
        mut e: Box<crate::rules::EvalError>,
        diagnosis: Option<Box<crate::rules::Diagnosis>>,
    ) -> ValueError {
        let diagnosis = diagnosis.map(|mut d| {
            d.operands.clear();
            d
        });
        if diagnosis.as_deref().is_none_or(|d| d.reads_sensitive) {
            e.withhold();
        }
        ValueError {
            code: "rule_error",
            path,
            rule,
            rule_index: Some(index),
            message: e.sentence(&crate::problem::Neutral),
            diagnosis,
            problem: Some(Problem::Evaluation(e)),
            ..Default::default()
        }
    }

    /// `rule_invalid`: the rule at position `index` among its scope's rules
    /// does not compile, at `path`, so that the call or the value that it
    /// guards is refused, not passed unchecked.
    pub fn rule_invalid(index: usize, path: String) -> ValueError {
        ValueError {
            code: "rule_invalid",
            path,
            message: rule_invalid_sentence(index),
            ..Default::default()
        }
    }

    /// The problems of the computed field at `path` without a value: one
    /// `computed_error` for each fault of an expression that does not
    /// compile, whose problem is the fault ([`Problem::Rule`]), and one for
    /// an evaluation that fails, whose problem is the error
    /// ([`Problem::Evaluation`]).
    pub fn computed_error(path: &str, e: crate::rules::ComputedError) -> Vec<ValueError> {
        let one = |message: String, problem: Problem| ValueError {
            code: "computed_error",
            path: path.to_string(),
            message,
            problem: Some(problem),
            ..Default::default()
        };
        match e {
            crate::rules::ComputedError::Compile(faults) => faults
                .into_iter()
                .map(|f| one(f.message(&crate::problem::Neutral), Problem::Rule(f.fault)))
                .collect(),
            crate::rules::ComputedError::Eval(e) => {
                vec![one(
                    e.sentence(&crate::problem::Neutral),
                    Problem::Evaluation(e),
                )]
            }
        }
    }

    /// The nearest allowed name or value as a message in the syntax `s` states
    /// it: `None` where `s` hides the value found, since the allowed value
    /// nearest to a mistyped one gives it away. The nearest name of a field, a
    /// column, or an argument, whose problem finds no value, stays.
    pub fn nearest_shown(&self, s: &dyn crate::problem::Syntax) -> Option<&str> {
        let hidden = self.found.as_ref().is_some_and(|f| s.hides(f));
        self.nearest.as_deref().filter(|_| !hidden)
    }

    /// Withholds the levels of the factor column that the problem is of, where
    /// they are the table's own and may come from its data: the problem states
    /// their number, and its suggestion the action without their code. The
    /// levels that a declared type states are no content.
    pub fn withhold_levels(&mut self) {
        let Some(Problem::Level { levels, .. } | Problem::Levels { levels, .. }) =
            &mut self.problem
        else {
            return;
        };
        levels.clear();
        if self.code == "levels_absent" {
            self.found = Some(Shown::Kind("a factor without some of the levels".into()));
        }
        let hidden = crate::problem::ValuesHidden {
            syntax: &crate::problem::Neutral,
            hidden: true,
        };
        self.message = self.sentence(&hidden).unwrap_or_default();
    }

    /// Withholds the value found ([`Shown::Sensitive`]), for a value within a
    /// `sensitive` field, and with it the nearest allowed value or zone, which
    /// gives it away; a problem that finds no value, such as an unknown field,
    /// keeps its nearest name. The values that a rule read are withheld too.
    fn withhold(&mut self) {
        if let Some(d) = &mut self.diagnosis {
            d.withhold();
        }
        if let Some(Problem::Evaluation(e)) = &mut self.problem {
            e.withhold();
        }
        if let Some(p) = &mut self.problem {
            p.withhold();
        }
        if self.found.is_none() {
            return;
        }
        self.found = Some(Shown::Sensitive);
        self.nearest = None;
        if let Some(Problem::KnownZone { nearest }) = &mut self.problem {
            *nearest = None;
        }
    }

    /// Gives a problem of a cell or a row of a table the row `row(k)` in place of its row
    /// `k`, both from 0: that of a file, for a table of some of its rows.
    pub fn map_rows(&mut self, row: &dyn Fn(u64) -> u64) {
        let Some(suffix) = self
            .path
            .strip_prefix(&crate::problem::pointer(&self.segments))
        else {
            return;
        };
        let suffix = suffix.to_string();
        let ([Segment::Element(k, _), ..] | [Segment::Column(_), Segment::Element(k, _), ..]) =
            &mut *self.segments
        else {
            return;
        };
        *k = row(*k);
        self.path = crate::problem::pointer(&self.segments) + &suffix;
        if let Some(text) = self.sentence(&crate::problem::Neutral) {
            self.message = text;
        }
    }

    /// `syntax -> JSON Pointer`: the problem's path, in which an entry of a map
    /// is at its position where `s` hides the content of values.
    pub fn path_in(&self, s: &dyn crate::problem::Syntax) -> String {
        use crate::problem::{hides_content, pointer, positioned};
        // The part of a value's JSON form that `path` alone states follows.
        match self.path.strip_prefix(&pointer(&self.segments)) {
            Some(form) => pointer(&positioned(&self.segments, hides_content(s))) + form,
            None => self.path.clone(),
        }
    }

    /// The problem's sentence in the syntax `s` ([`Problem::sentence`]), at
    /// its segments, with its value found, its nearest name or value, and its
    /// action; `None` for a problem without its typed parts.
    pub fn sentence(&self, s: &dyn crate::problem::Syntax) -> Option<String> {
        self.sentence_at(&self.segments, s)
    }

    /// [`ValueError::sentence`] with the subject `segments`, such as the
    /// segments below a part that a message names apart.
    pub fn sentence_at(
        &self,
        segments: &[crate::problem::Segment],
        s: &dyn crate::problem::Syntax,
    ) -> Option<String> {
        self.problem.as_ref().map(|p| {
            p.sentence(
                segments,
                self.found.as_ref(),
                self.nearest_shown(s),
                self.suggestion.as_ref(),
                s,
            )
        })
    }
}

/// Why the stale type `q` is stale, and what to do, as `type_stale` states them.
fn stale_clause(
    q: &QualifiedName,
    lookup: &dyn TypeLookup,
) -> (String, crate::diagnostic::Suggestion) {
    let (type_name, changed, through) = crate::resolution::StaleType::of(q, lookup).names();
    let names = crate::diagnostic::messages::declaration::StaleNames {
        type_name: &type_name,
        changed: &changed,
        through: &through,
    };
    (names.fact(), names.repair().into())
}

/// What a validation converts, as the functions of conversion ask for it; by
/// default it converts neither, and refuses each.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct Options {
    /// Withholds every value that a problem finds (`Shown::Sensitive`), for
    /// the value of a `sensitive` field or column that a host checks alone,
    /// such as the value of a write to the field, as the check of the whole
    /// value withholds it.
    pub sensitive: bool,
    /// Reorders the levels of a factor whose levels are its type's in another
    /// order to the declared order (`levels_reordered`), which is refused
    /// otherwise (`levels_order`).
    pub reorder_levels: bool,
    /// Rounds each date-time below the microsecond to the nearest microsecond
    /// (`datetime_rounded`), which is refused otherwise (`not_microsecond`).
    pub round_to_microsecond: bool,
    /// Gives each date-time in another zone than its type's the zone of the
    /// type, which keeps its instant (`zone_converted`), and is refused
    /// otherwise (`zone_mismatch`).
    pub convert_zones: bool,
    /// Reads each factor as the stored form of a value made under an earlier
    /// declaration of its type, whose levels the update re-codes by label
    /// (`r8update()`): its cells are checked against the declared levels, and
    /// its levels are compared with them by their order alone, among the
    /// levels that both hold (`levels_order`).
    pub earlier_levels: bool,
    /// Reads the type that a table's metadata stores for a column that the
    /// table does not declare as the type given for its cells, as
    /// `r8to_raven(types = )` gives it: cells held as doubles for an integer
    /// type, or as integers for a double type, are checked against it, and
    /// their change of storage is recorded (`stored_as_integer`,
    /// `stored_as_double`), which is refused otherwise (`column_type`).
    pub types_given: bool,
    /// Reads a table's own rules as the rules that the call gives, as
    /// `r8to_raven(x, rules = )` gives them: a problem of a rule itself is
    /// placed at the table, as [`check_own_rules()`] places it, and otherwise
    /// at the rule in the value's `"$rules"`.
    pub rules_given: bool,
    /// Removes the attributes that a host form carries beyond those of its
    /// stored form ([`crate::access::Access::attributes`]), such as the names
    /// of an R vector given for a scalar (`attributes_removed`), which are
    /// refused otherwise (`unknown_attributes`).
    pub remove_attributes: bool,
    /// Drops the members of a struct's host form that are not its fields
    /// (`members_dropped`), which are refused otherwise (`unknown_field`).
    pub drop_members: bool,
    /// Reads date-times without the zone that their host form states, for a
    /// conversion that replaces it, such as `R8::as_civil(x, zone)`, or that
    /// reads it and refuses a name outside the bundled IANA database with its
    /// own refusal, such as `R8::as_civil(x)`: neither a zone outside the
    /// database (`zone_unknown`) nor another zone than the type's
    /// (`zone_mismatch`) is refused.
    pub zone_unread: bool,
    /// Reads every column as the stored form of a column of an R8 table, as
    /// the retype of a table's columns reads them (`r8to_raven(x, types = )`
    /// of an R8 table): a date-time is a whole number of microseconds, so
    /// that check (`not_microsecond`) reads no cell, and a date-time is in
    /// the range of its type, so a column of date-times is read for its
    /// missing cells alone; only the constraints of the type given are
    /// checked.
    pub held: bool,
}

/// The kind of the items of a change of storage.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Items {
    /// Numbers.
    Numbers,
    /// Dates.
    Dates,
    /// Date-times.
    DateTimes,
    /// Civil date-times.
    CivilDateTimes,
}

/// What a change makes of the value given.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Converted {
    /// `count` whole numbers held as doubles, stored as integers
    /// (`stored_as_integer`).
    Integers {
        /// The number of items.
        count: u64,
    },
    /// `count` items held as integers, stored as doubles (`stored_as_double`).
    Doubles {
        /// The number of items.
        count: u64,
        /// What the items are.
        of: Items,
    },
    /// `count` cells of `NaN` given for a type that is no double, stored as missing
    /// values without the reason "NaN", which its storage does not hold
    /// (`stored_as_missing`).
    Missing {
        /// The number of items.
        count: u64,
    },
    /// `count` texts, each the label of a level of the factor's type or a
    /// missing text, stored as the codes of a factor of the declared levels
    /// (`stored_as_factor`), as R's character vector given for a factor.
    Factor {
        /// The number of items.
        count: u64,
    },
    /// A map held as a list, stored as a vector of its scalar values
    /// (`from_list`), or held as a vector and stored as a list
    /// (`stored_as_map`).
    Map {
        /// The number of items.
        count: u64,
        /// Whether the map was held as a list.
        from_list: bool,
    },
    /// `count` date-times rounded to the nearest microsecond
    /// (`datetime_rounded`).
    Rounded {
        /// The number of items rounded.
        count: u64,
    },
    /// A factor's levels, given in another order, reordered to the declared
    /// order (`levels_reordered`).
    Levels {
        /// The levels given, in their order.
        given: Vec<String>,
        /// The declared levels, in their order.
        declared: Vec<String>,
        /// Whether the factor is ordered, its order its order relation.
        ordered: bool,
    },
    /// Date-times given the zone of their type, their instants kept
    /// (`zone_converted`); `None` is an unset zone.
    Zone {
        /// The zone given.
        given: Option<String>,
        /// The zone of the type.
        declared: Option<String>,
    },
    /// The attributes of a host form beyond those of its stored form,
    /// removed (`attributes_removed`).
    Attributes {
        /// The attributes, in the host's order.
        attributes: Vec<crate::access::HostAttribute>,
    },
    /// A member of a struct's host form that is not a field, dropped
    /// (`members_dropped`); the change's path names it.
    Member,
    /// Names given in another order, sorted in the order of the type
    /// (`names_sorted`): those of a `type_btree_map()`, or those of an object
    /// of a `type_semi_structured()` value.
    Sorted(NameOrder),
    /// A table given in a form of the host other than a plain data frame,
    /// stored as a data frame of its columns (`stored_as_data_frame`).
    DataFrame(crate::access::HostTable),
    /// `count` dates or date-times of classes other than those of their
    /// stored form, stored with its classes (`class_dropped` for a subclass
    /// dropped, `class_reordered` for the classes in another order); held as
    /// integers and stored as doubles where `integers`, a change of storage
    /// that this change states.
    Class {
        /// The number of items.
        count: u64,
        /// What the items are.
        of: Items,
        /// The classes given and those stored.
        class: crate::access::HeldClass,
        /// Whether the items were held as integers.
        integers: bool,
    },
}

impl Converted {
    /// The number of items that the change converts, `None` for a change of
    /// a factor's levels, of a zone, of attributes, of members, of the order of
    /// a map's names, or of a table's form. A change of no item, such as
    /// `list()` given for a `type_btree_map()` or `integer()` for a vector of
    /// doubles, converts no value: the host stores the value in its declared
    /// storage, and the message of the call's changes omits it
    /// ([`crate::diagnostic::conversions::Conversions::add`]).
    pub fn items(&self) -> Option<u64> {
        match self {
            Converted::Integers { count }
            | Converted::Doubles { count, .. }
            | Converted::Missing { count }
            | Converted::Factor { count }
            | Converted::Map { count, .. }
            | Converted::Rounded { count }
            | Converted::Class { count, .. } => Some(*count),
            Converted::Levels { .. }
            | Converted::Zone { .. }
            | Converted::Attributes { .. }
            | Converted::Member
            | Converted::Sorted(_)
            | Converted::DataFrame(_) => None,
        }
    }
}

/// A change that a valid value's stored form makes to the value given: a
/// change of storage that keeps every value, or a conversion that the
/// validation's [`Options`] ask for. A host converts what each change names,
/// and states the changes of a call in one message of the severity `info`
/// ([`crate::diagnostic::conversions`]).
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Change {
    /// The change's code, such as `stored_as_double`.
    pub code: &'static str,
    /// A JSON Pointer into the value's JSON form.
    pub path: String,
    /// The path as typed segments, from which a host writes it in its own
    /// syntax.
    pub segments: Vec<Segment>,
    /// What the change makes of the value.
    pub converted: Converted,
}

impl Change {
    /// Whether a permission argument of the call asked for the change
    /// (`reorder_levels`, `round_to_microsecond`, `convert_zones`,
    /// `remove_attributes`, `drop_members`), or one that loses a part of the value
    /// (`stored_as_missing`): a reorder of a factor's levels, a
    /// rounding to the microsecond, another zone, a removal of attributes, or a
    /// member dropped, and a `NaN` stored without its reason, which every call reports. A change of storage, which the
    /// type determines, a sort of a map's names, which changes only the order
    /// in which they print, and a table stored as a data frame, which keeps
    /// every column and row, are not: a call whose purpose is conversion and
    /// that names the target type, such as R's `r8convert(x, T)`, makes them
    /// without a message.
    pub fn is_permitted(&self) -> bool {
        matches!(
            self.converted,
            Converted::Levels { .. }
                | Converted::Rounded { .. }
                | Converted::Zone { .. }
                | Converted::Attributes { .. }
                | Converted::Missing { .. }
                | Converted::Member
        )
    }

    /// The change of storage as a problem of a value that is held already,
    /// whose stored form is the one that its type declares: `type_mismatch` at
    /// the place of the change, `None` for another change. R's `r8validate(x)`
    /// of an R8 value reports it.
    pub fn problem(&self) -> Option<ValueError> {
        use crate::problem::{Neutral, StoredForm};
        let (declared, held) = match self.converted {
            Converted::Integers { .. } => (StoredForm::Integers, "doubles"),
            Converted::Doubles { .. } => (StoredForm::Doubles, "integers"),
            Converted::Factor { .. } => (StoredForm::Factor, "texts"),
            _ => return None,
        };
        let problem = Problem::Stored(declared);
        let found = Shown::Kind(held.to_string());
        Some(ValueError {
            code: "type_mismatch",
            path: self.path.clone(),
            message: problem.sentence(&self.segments, Some(&found), None, None, &Neutral),
            segments: self.segments.clone(),
            problem: Some(problem),
            found: Some(found),
            ..Default::default()
        })
    }
}

/// The problems of a value and the changes that its stored form makes.
#[derive(Debug, Clone, Default, PartialEq)]
pub struct Checked {
    /// The problems; a value with any is refused.
    pub errors: Vec<ValueError>,
    /// The changes, which apply where `errors` is empty.
    pub changes: Vec<Change>,
}

/// The number of violations of one rule in one validation that carry a
/// diagnosis.
pub const DIAGNOSED: usize = 5;

/// A diagnosis with its rule's expressions, as declared.
pub fn diagnosis(r: &RuleDef, mut d: crate::rules::Diagnosis) -> Box<crate::rules::Diagnosis> {
    d.invariant = Some(r.invariant.clone());
    d.when = r.when.clone();
    Box::new(d)
}

/// The range of `type_integer()`: `i32::MIN` is R's `NA_integer_`.
const INT_MIN: i64 = -2_147_483_647;
const INT_MAX: i64 = 2_147_483_647;

/// The deepest nesting of a value, itself the first level: of named types, `vec()`,
/// maps, and the lists of a `type_semi_structured()` value. The check of a value and the
/// writers count alike, so that a valid value can be written. A document of a value of
/// this depth reads within the 128 levels of a JSON parser's recursion limit, and the
/// stack holds every walk of the value.
pub const MAX_NESTING: u32 = 100;

const ENVELOPE: [&str; 4] = ["$type", "$types", "$declarations", "$ir"];

/// The most rules that a [`RuleCache`] holds: more than the rules of one
/// table of some thousands of columns, each with several of its own. A table
/// with more rules than this compiles them again at each validation.
const RULE_CACHE_LIMIT: usize = 16_384;

/// The compiled rules of tables' metadata, kept between validations: the
/// rules that a raven holds of its own, beside those of its type. The rules
/// of a declared type are compiled with the type ([`crate::compiled`]).
///
/// Rules are found by the address of their declaration, and an entry holds
/// the rule and the type and unit of each name that it reads in the scope it
/// was compiled in, which a lookup compares: the metadata of a table that a
/// validation read is freed after it, and another rule, or the same rule
/// over columns of other types, may take its address. A cache is valid for
/// the lookup it was used with while that lookup is unchanged; a caller that
/// changes its lookup clears the cache. A cache of `RULE_CACHE_LIMIT` rules
/// is cleared before it takes another, since the tables whose rules it holds
/// may be freed.
#[derive(Debug, Default)]
pub struct RuleCache {
    row_rules: HashMap<usize, Compiled<RowRule>>,
}

/// A field or a column as the scope of a rule gives it: its type, its unit, and
/// whether its values are not shown.
#[derive(Debug, PartialEq)]
struct Scoped<'s> {
    ty: Cow<'s, FieldType>,
    unit: Option<Cow<'s, str>>,
    sensitive: bool,
}

impl Scoped<'_> {
    /// The column `name` of `scope`, or `None` where `scope` has none that
    /// reads.
    fn column(scope: &dyn RowScope, name: &str) -> Option<Scoped<'static>> {
        match scope.column(name)? {
            Ok((cell, unit)) => Some(Scoped {
                ty: Cow::Owned(cell.ty),
                unit: unit.map(Cow::Owned),
                sensitive: cell.sensitive,
            }),
            Err(_) => None,
        }
    }

    /// This entry with its own copies.
    fn into_owned(self) -> Scoped<'static> {
        Scoped {
            ty: Cow::Owned(self.ty.into_owned()),
            unit: self.unit.map(|u| Cow::Owned(u.into_owned())),
            sensitive: self.sensitive,
        }
    }
}

/// A rule compiled in a scope: the rule, the names that it reads, each as the
/// scope gives it, `None` for a name that the scope lacks, and the compiled
/// form, or the errors of a rule that does not compile.
#[derive(Debug)]
struct Compiled<T> {
    rule: RuleDef,
    reads: Vec<String>,
    scope: Vec<Option<Scoped<'static>>>,
    compiled: Result<Arc<T>, Vec<RuleError>>,
}

impl<T> Compiled<T> {
    /// The entry of `rule`, compiled as `compiled` in the scope that `find`
    /// gives.
    fn new<'s>(
        rule: &RuleDef,
        find: impl Fn(&str) -> Option<Scoped<'s>>,
        compiled: Result<Arc<T>, Vec<RuleError>>,
    ) -> Self {
        let reads = crate::rules::rule_reads(rule);
        let scope = reads
            .iter()
            .map(|n| find(n).map(Scoped::into_owned))
            .collect();
        Compiled {
            rule: rule.clone(),
            reads,
            scope,
            compiled,
        }
    }

    /// Whether the entry is `rule` compiled in the scope that `find` gives.
    fn holds<'s>(&self, rule: &RuleDef, find: impl Fn(&str) -> Option<Scoped<'s>>) -> bool {
        self.rule == *rule
            && self
                .reads
                .iter()
                .zip(&self.scope)
                .all(|(n, s)| find(n).as_ref() == s.as_ref())
    }
}

impl RuleCache {
    /// An empty cache.
    pub fn new() -> Self {
        Self::default()
    }

    /// Removes every compiled rule.
    pub fn clear(&mut self) {
        self.row_rules.clear();
    }

    /// The compiled form of `rule`, which the rows of a table whose columns
    /// `scope` gives satisfy, compiled on first use; the errors of a rule
    /// that does not compile, kept as the compiled form is. An entry found at
    /// the rule's address serves where it holds the same rule over names of
    /// the same types, units, and display, and is compiled again otherwise.
    pub fn get_or_compile_in(
        &mut self,
        rule: &RuleDef,
        scope: &dyn RowScope,
        lookup: &dyn TypeLookup,
    ) -> Result<Arc<RowRule>, Vec<RuleError>> {
        let find = |n: &str| Scoped::column(scope, n);
        let key = rule as *const RuleDef as usize;
        if let Some(c) = self.row_rules.get(&key)
            && c.holds(rule, find)
        {
            return c.compiled.clone();
        }
        let compiled = RowRule::compile(rule, scope, lookup).map(Arc::new);
        if self.row_rules.len() >= RULE_CACHE_LIMIT {
            self.row_rules.clear();
        }
        self.row_rules
            .insert(key, Compiled::new(rule, find, compiled.clone()));
        compiled
    }
}

/// The dimension `i` of a matrix, its rows for 0 and its columns for 1, of
/// `found` and declared `declared`, named by its part so that the text holds
/// no position: "the matrix must have 2 rows, as declared, not 3".
fn dimension_text(i: usize, found: u64, declared: u32) -> String {
    let (one, many) = [("row", "rows"), ("column", "columns")][i.min(1)];
    format!(
        "the matrix must have {}, as declared, not {}",
        pluralize(u64::from(declared), one, many),
        group_digits(found)
    )
}

/// A JSON Pointer, built as a chain and rendered for an error only.
#[derive(Clone, Copy)]
enum P<'p> {
    Root(&'p str),
    /// A field.
    Key(&'p P<'p>, &'p str),
    /// A key of a `btree_map()` or of a semi-structured map, and the position of
    /// its entry.
    MapKey(&'p P<'p>, &'p str, usize),
    /// The value of the `sensitive` field, column, or root at the path, which adds
    /// no segment. The names of a map are its content: the path of a problem
    /// within such a value ends at the first map whose entry it would name
    /// ([`P::end()`]). A check builds the same step for every entry, and only a
    /// problem reads this one.
    Sensitive(&'p P<'p>),
    /// A table column.
    Col(&'p P<'p>, &'p str),
    /// An element of a sequence that holds each element as a value of its
    /// own: a vector of non-scalar values, an item of a map, a JSON array.
    Idx(&'p P<'p>, usize),
    /// An element of an array of unboxed values: a vector of scalars, the
    /// codes and the levels of a factor, the dimensions of a matrix.
    Arr(&'p P<'p>, usize),
    /// A JSON Pointer suffix, already escaped.
    Raw(&'p P<'p>, &'p str),
}

impl<'p> P<'p> {
    /// The JSON Pointer of a problem at the path.
    fn render(&self) -> String {
        self.end().1.unwrap_or(self).text()
    }

    fn text(&self) -> String {
        match self {
            P::Root(s) => s.to_string(),
            P::Sensitive(p) => p.text(),
            P::Key(p, k) | P::MapKey(p, k, _) | P::Col(p, k) => {
                format!("{}/{}", p.text(), esc(k))
            }
            P::Idx(p, i) | P::Arr(p, i) => format!("{}/{i}", p.text()),
            P::Raw(p, s) => format!("{}{s}", p.text()),
        }
    }

    /// Whether the path is within a `sensitive` value, and the map at which the
    /// path of a problem ends: the outermost one of that value whose entry the
    /// path names, `None` for a path that names none.
    fn end(&self) -> (bool, Option<&P<'p>>) {
        match self {
            P::Root(_) => (false, None),
            P::Sensitive(p) => (true, p.end().1),
            P::MapKey(p, ..) => {
                let (sensitive, end) = p.end();
                (sensitive, end.or(sensitive.then_some(p)))
            }
            P::Key(p, _) | P::Col(p, _) | P::Raw(p, _) => p.end(),
            P::Idx(p, _) | P::Arr(p, _) => p.end(),
        }
    }

    /// `(tail, bool) -> segments`: the path at `tail` below this one, which a
    /// rule or a declaration states. Where the rule reads a `sensitive` field,
    /// the path ends at the first map whose entry the rule found.
    fn below(&self, tail: Vec<Segment>, reads_sensitive: bool) -> Vec<Segment> {
        let mut out = self.segments();
        let found = |s: &Segment| matches!(s, Segment::Key(_, Some(_)));
        if self.end().1.is_none() {
            out.extend(
                tail.into_iter()
                    .take_while(|s| !(reads_sensitive && found(s))),
            );
        }
        out
    }

    /// The element that the path's last segment names, which
    /// [`Validator::tally`] counts, read without the path's segments.
    fn element(&self) -> Option<u64> {
        match self {
            P::Idx(_, i) | P::Arr(_, i) => Some(*i as u64),
            _ => None,
        }
    }

    /// The element that the last segment of the path followed by `tail`
    /// names.
    fn element_with(&self, tail: &[Segment]) -> Option<u64> {
        if tail.is_empty() {
            self.element()
        } else {
            last_element(tail)
        }
    }

    /// The segments of a problem at the path.
    fn segments(&self) -> Vec<Segment> {
        self.end().1.unwrap_or(self).steps()
    }

    fn steps(&self) -> Vec<Segment> {
        let (p, step) = match self {
            P::Root(_) => return Vec::new(),
            P::Sensitive(p) => return p.steps(),
            P::Key(p, k) => (p, Segment::Field(k.to_string())),
            P::MapKey(p, k, i) => (p, Segment::Key(k.to_string(), Some(*i as u64))),
            P::Col(p, k) => (p, Segment::Column(k.to_string())),
            P::Idx(p, i) => (p, Segment::Element(*i as u64, Held::Boxed)),
            P::Arr(p, i) => (p, Segment::Element(*i as u64, Held::Unboxed)),
            P::Raw(p, s) => (p, Segment::Form(s.to_string())),
        };
        let mut out = p.steps();
        out.push(step);
        out
    }

    /// The field nearest to the path's end.
    fn field(&self) -> Option<&'p str> {
        match self {
            P::Root(_) => None,
            P::Key(_, k) => Some(k),
            P::Sensitive(p)
            | P::MapKey(p, ..)
            | P::Col(p, _)
            | P::Idx(p, _)
            | P::Arr(p, _)
            | P::Raw(p, _) => p.field(),
        }
    }

    /// `(path, bool) -> path`: `self`, within a `sensitive` value where
    /// `sensitive` states it.
    fn within(&'p self, sensitive: bool) -> P<'p> {
        if sensitive { P::Sensitive(self) } else { *self }
    }
}

fn esc(s: &str) -> String {
    s.replace('~', "~0").replace('/', "~1")
}

/// The element that the last of `segments` names.
fn last_element(segments: &[Segment]) -> Option<u64> {
    match segments.last() {
        Some(Segment::Element(i, _)) => Some(*i),
        _ => None,
    }
}

/// The violation of the rule `id` at position `index`, at `segments`.
pub(crate) fn violation(
    id: &Option<Name>,
    description: &Option<String>,
    index: usize,
    segments: Vec<Segment>,
    diagnosis: Option<Box<crate::rules::Diagnosis>>,
) -> ValueError {
    ValueError {
        code: "rule_violation",
        path: crate::problem::pointer(&segments),
        segments,
        rule: id.clone(),
        rule_index: Some(index),
        message: description.clone().unwrap_or_default(),
        diagnosis,
        ..Default::default()
    }
}

/// A table that reads, as [`Validator::table`] gives it: its metadata, and its
/// extra columns, each with its position and whether it holds texts.
struct TableRead<'a> {
    meta: std::borrow::Cow<'a, crate::metadata::TableMetadata>,
    extra: Vec<(usize, std::borrow::Cow<'a, str>, bool)>,
}

/// Whether two kinds of a column are one, the ordered flag of a factor aside,
/// which the check of the factor's cells compares.
fn same_kind(a: crate::metadata::ColumnKind, b: crate::metadata::ColumnKind) -> bool {
    use crate::metadata::ColumnKind::Factor;
    matches!((a, b), (Factor { .. }, Factor { .. })) || a == b
}

fn is_scalar(ft: &FieldType) -> bool {
    matches!(
        ft,
        FieldType::Logical
            | FieldType::Integer(_)
            | FieldType::Position
            | FieldType::Double(_)
            | FieldType::Character(_)
            | FieldType::Date
            | FieldType::Posixct { .. }
            | FieldType::PosixctOpen { .. }
            | FieldType::CivilDatetime
    )
}

/// A scalar's identity for uniqueness, as the dialect's strict equality
/// decides: a whole number (an integer, a position, a date, or a date-time) by
/// its value, a double by its bits with `0` and `-0` one number and `NaN` equal
/// to itself, and a text borrowed from the value where the value holds it in
/// UTF-8.
enum Key<'a> {
    B(bool),
    W(i64),
    N(u64),
    S(Cow<'a, str>),
}

/// The widest range of whole numbers, in values a row, that [`Seen`] holds as
/// a bitset: at most one byte a row.
const DENSE_SPAN: i128 = 8;

/// The keys that a unique column has held, each kind in its own store: whole
/// numbers in a bitset of their range where it spans at most [`DENSE_SPAN`]
/// values a row, so that the check hashes none, and every other key in a set
/// sized to the column's items, hashed by the standard library's SipHash
/// under random keys, since the items are the caller's data.
struct Seen<'a> {
    dense: Option<(i64, Vec<u64>)>,
    wholes: HashSet<i64>,
    numbers: HashSet<u64>,
    texts: HashSet<Cow<'a, str>>,
    logicals: [bool; 2],
}

impl<'a> Seen<'a> {
    /// The store of `n` items of the scalar type `inner`, whose whole numbers,
    /// where it has them, lie in `range` ([`whole_range()`]); `n` is 0 for a
    /// column that is not unique, which allocates nothing.
    fn new(inner: &FieldType, n: usize, range: Option<(i64, i64)>) -> Self {
        // The span of any two `i64` values is exact in `i128`.
        let dense = range.and_then(|(min, max)| {
            let span = max as i128 - min as i128 + 1;
            (span <= DENSE_SPAN * n as i128).then(|| (min, vec![0; (span as usize).div_ceil(64)]))
        });
        let sized = |kind: bool| if kind { n } else { 0 };
        Seen {
            wholes: HashSet::with_capacity(sized(range.is_some() && dense.is_none())),
            numbers: HashSet::with_capacity(sized(matches!(inner, FieldType::Double(_)))),
            texts: HashSet::with_capacity(sized(matches!(inner, FieldType::Character(_)))),
            dense,
            logicals: [false; 2],
        }
    }

    /// Whether `k` is the first key of its value, which it marks as seen.
    fn insert(&mut self, k: Key<'a>) -> bool {
        match k {
            // The offset from the range's least value, in `i128`, which no
            // `i64` overflows; a value outside the range goes to the set.
            Key::W(x) => match self.dense.as_mut().and_then(|(min, bits)| {
                let at = usize::try_from(x as i128 - *min as i128).ok()?;
                bits.get_mut(at / 64).map(|word| (word, 1u64 << (at % 64)))
            }) {
                Some((word, bit)) => {
                    let first = *word & bit == 0;
                    *word |= bit;
                    first
                }
                None => self.wholes.insert(x),
            },
            Key::N(x) => self.numbers.insert(x),
            Key::S(s) => self.texts.insert(s),
            Key::B(b) => !std::mem::replace(&mut self.logicals[usize::from(b)], true),
        }
    }
}

/// The least and the greatest of the whole numbers that `each` reads, `None`
/// where it reads none.
fn whole_range(
    each: impl FnOnce(&mut dyn FnMut(usize, crate::access::Read<Option<i64>>)),
) -> Option<(i64, i64)> {
    let mut range: Option<(i64, i64)> = None;
    each(&mut |_, r| {
        if let Ok(Some(x)) = r {
            range = Some(range.map_or((x, x), |(min, max)| (min.min(x), max.max(x))));
        }
    });
    range
}

fn number_key(x: f64) -> Key<'static> {
    Key::N(if x.is_nan() {
        f64::NAN.to_bits()
    } else {
        (x + 0.0).to_bits()
    })
}

/// A chunk of a numeric sequence.
#[derive(Clone, Copy)]
enum Chunk<'c> {
    F64(&'c [f64]),
    I32(&'c [i32]),
}

/// Whether every item of `chunk` satisfies the scalar type `inner`, a
/// missing item satisfying it when `optional`.
#[inline(always)]
fn chunk_ok(inner: &FieldType, optional: bool, chunk: Chunk) -> bool {
    let na_ok = |missing: bool, ok: bool| if missing { optional } else { ok };
    match (inner, chunk) {
        (FieldType::Double(c), Chunk::F64(s)) => doubles_ok(c, optional, s),
        (FieldType::Double(c), Chunk::I32(s)) => s
            .iter()
            .all(|&x| na_ok(x == i32::MIN, c.admits(f64::from(x)))),
        (FieldType::Integer(c), Chunk::I32(s)) => integers_ok(c, optional, s),
        (FieldType::Integer(c), Chunk::F64(s)) => s.iter().all(|&x| {
            na_ok(
                crate::access::is_na_real(x),
                x.fract() == 0.0 && c.admits(x as i64),
            )
        }),
        _ => false,
    }
}

/// The number of items of a numeric sequence that a scan tests together.
const BLOCK: usize = 64;

/// Whether every double of `s` satisfies `c`, a missing one satisfying it when
/// `optional`. Without a closed set of values, each block of [`BLOCK`] items is
/// tested without a branch per item: its least and greatest numbers, which
/// `f64::min()` and `f64::max()` find without regard to a `NaN`, against the
/// bounds made inclusive (an exclusive bound's neighbor, `next_up()` or
/// `next_down()`), its missing values, which pass when `optional`, and its other
/// `NaN`s, which pass without a bound. A block that does not pass is read item by
/// item.
fn doubles_ok(c: &DoubleType, optional: bool, s: &[f64]) -> bool {
    use crate::access::{has_nan, is_na_real};
    let none = |b: &[f64; BLOCK], is: fn(f64) -> bool| {
        b.iter().fold(0u64, |f, &x| f | u64::from(is(x))) == 0
    };
    let item = |x: f64| match is_na_real(x) {
        true => optional,
        false => c.admits(x),
    };
    if c.values.is_some() {
        return s.iter().all(|&x| item(x));
    }
    let lo = match c.lower {
        Some(b) if b.exclusive => b.value.next_up(),
        Some(b) => b.value,
        None => f64::NEG_INFINITY,
    };
    let hi = match c.upper {
        Some(b) if b.exclusive => b.value.next_down(),
        Some(b) => b.value,
        None => f64::INFINITY,
    };
    let bounded = c.lower.is_some() || c.upper.is_some();
    if !bounded && optional {
        return true;
    }
    let within = |b: &[f64; BLOCK]| {
        let least = b.iter().fold(f64::INFINITY, |m, &x| m.min(x));
        let greatest = b.iter().fold(f64::NEG_INFINITY, |m, &x| m.max(x));
        least >= lo && greatest <= hi
    };
    let fits = |b: &[f64; BLOCK]| match bounded {
        // A block of numbers alone is the common one, and its test the least.
        true => {
            within(b) && (!has_nan(b) || (optional && none(b, |x| x.is_nan() & !is_na_real(x))))
        }
        false => none(b, is_na_real),
    };
    let (blocks, rest) = s.as_chunks::<BLOCK>();
    blocks.iter().all(|b| fits(b) || b.iter().all(|&x| item(x))) && rest.iter().all(|&x| item(x))
}

/// Whether every integer of `s` satisfies `c`, a missing one, R's
/// `NA_integer_`, satisfying it when `optional`; the scan of [`doubles_ok`],
/// where a missing integer lies below every bound.
fn integers_ok(c: &IntegerType, optional: bool, s: &[i32]) -> bool {
    let item = |x: i32| {
        if x == i32::MIN {
            optional
        } else {
            c.admits(i64::from(x))
        }
    };
    if c.values.is_some() {
        return s.iter().all(|&x| item(x));
    }
    let lo = c.min.unwrap_or(-i32::MAX);
    let hi = c.max.unwrap_or(i32::MAX);
    // A missing integer lies below every bound and passes where `optional`.
    let fits = |b: &[i32; BLOCK]| -> bool {
        b.iter().fold(0u32, |f, &x| {
            f | u32::from(!(((x >= lo) & (x <= hi)) | (optional & (x == i32::MIN))))
        }) == 0
    };
    let (blocks, rest) = s.as_chunks::<BLOCK>();
    blocks.iter().all(|b| fits(b) || b.iter().all(|&x| item(x))) && rest.iter().all(|&x| item(x))
}

/// Whether `p`, a position from 0, is one that a value holds.
fn is_position(p: i64) -> bool {
    (0..=crate::access::MAX_POSITION).contains(&p)
}

/// Whether the first `n` items of the sequence of positions `v` are each a
/// position, a missing one passing when `optional`: scanned as one array or
/// by region in chunks; `false` also when neither form is available, so the
/// caller reads item by item.
fn positions_clean<'a, A: Access<'a>>(optional: bool, v: A, n: usize) -> bool {
    if let Some(s) = v.position_slice() {
        return s.len() >= n && s.take(n).all_valid(optional);
    }
    const CHUNK: usize = 4096;
    let mut buf = [0i32; CHUNK];
    if v.position_region(0, &mut buf[..0]).is_none() {
        return false;
    }
    let mut i = 0;
    while i < n {
        let want = (n - i).min(CHUNK);
        match v.position_region(i, &mut buf[..want]) {
            Some(0) | None => return false,
            Some(got) => {
                let ok = buf[..got].iter().all(|&x| {
                    if x == i32::MIN {
                        optional
                    } else {
                        is_position(i64::from(x))
                    }
                });
                if !ok {
                    return false;
                }
                i += got;
            }
        }
    }
    true
}

/// Whether a scalar type has nothing to check in an item of its own host type:
/// a logical, an integer, or a double without bounds. A host's
/// [`Access::holds_only`] answers for these types from the type of its sequence
/// alone.
pub fn is_unconstrained(ty: &FieldType) -> bool {
    match ty {
        FieldType::Logical => true,
        FieldType::Integer(c) => *c == IntegerType::default(),
        FieldType::Double(c) => *c == DoubleType::default(),
        _ => false,
    }
}

/// Whether the first `n` items of the numeric sequence `v` satisfy the
/// scalar type `inner`, scanned as one array or by region in chunks; `false`
/// also when neither form is available, so the caller reads item by item.
fn scan_clean<'a, A: Access<'a>>(inner: &FieldType, optional: bool, v: A, n: usize) -> bool {
    if let FieldType::Position = inner {
        return positions_clean(optional, v, n);
    }
    // Date-times and civil date-times held as counts of microseconds.
    let datetime = matches!(
        inner,
        FieldType::Posixct { .. } | FieldType::PosixctOpen { .. } | FieldType::CivilDatetime
    );
    if datetime && let Some(s) = v.i64_slice() {
        let range = -POSIXCT_MICROS..=POSIXCT_MICROS;
        return s[..n.min(s.len())].iter().fold(true, |ok, c| {
            ok & (range.contains(c) | (optional & (*c == i64::MIN)))
        });
    }
    // Date-times held as seconds: whole seconds within the range of the type,
    // whose counts of microseconds are exact.
    if let FieldType::Posixct { .. } | FieldType::PosixctOpen { .. } = inner {
        let max_abs = (POSIXCT_MICROS / 1_000_000) as f64;
        return v.f64_slice().is_some_and(|s| {
            let s = &s[..n.min(s.len())];
            crate::access::whole_seconds_or_na(s, max_abs)
                && (optional || s.iter().fold(true, |ok, &c| ok & !c.is_nan()))
        });
    }
    if !matches!(inner, FieldType::Double(_) | FieldType::Integer(_)) {
        return false;
    }
    if let Some(s) = v.f64_slice() {
        return chunk_ok(inner, optional, Chunk::F64(&s[..n.min(s.len())]));
    }
    if let Some(s) = v.i32_slice() {
        return chunk_ok(inner, optional, Chunk::I32(&s[..n.min(s.len())]));
    }
    // Sorted without missing items: bounds and finiteness hold for every
    // item when they hold for the first and the last. A closed set of values,
    // and whole numbers held as doubles, need every item.
    let bounds_only = match inner {
        FieldType::Double(c) => c.values.is_none(),
        FieldType::Integer(c) => c.values.is_none(),
        _ => false,
    };
    if n > 0 && bounds_only && v.sortedness_without_na().is_some() {
        let mut first = [0i32; 1];
        let mut last = [0i32; 1];
        if v.i32_region(0, &mut first) == Some(1) && v.i32_region(n - 1, &mut last) == Some(1) {
            return chunk_ok(inner, optional, Chunk::I32(&first))
                && chunk_ok(inner, optional, Chunk::I32(&last));
        }
        if matches!(inner, FieldType::Double(_)) {
            let mut first = [0f64; 1];
            let mut last = [0f64; 1];
            if v.f64_region(0, &mut first) == Some(1) && v.f64_region(n - 1, &mut last) == Some(1) {
                return chunk_ok(inner, optional, Chunk::F64(&first))
                    && chunk_ok(inner, optional, Chunk::F64(&last));
            }
        }
    }
    const CHUNK: usize = 4096;
    let mut i = 0;
    let mut ibuf = [0i32; CHUNK];
    if v.i32_region(0, &mut ibuf[..0]).is_some() {
        while i < n {
            let want = (n - i).min(CHUNK);
            match v.i32_region(i, &mut ibuf[..want]) {
                Some(0) | None => return false,
                Some(got) => {
                    if !chunk_ok(inner, optional, Chunk::I32(&ibuf[..got])) {
                        return false;
                    }
                    i += got;
                }
            }
        }
        return true;
    }
    let mut fbuf = [0f64; CHUNK];
    if v.f64_region(0, &mut fbuf[..0]).is_some() {
        while i < n {
            let want = (n - i).min(CHUNK);
            match v.f64_region(i, &mut fbuf[..want]) {
                Some(0) | None => return false,
                Some(got) => {
                    if !chunk_ok(inner, optional, Chunk::F64(&fbuf[..got])) {
                        return false;
                    }
                    i += got;
                }
            }
        }
        return true;
    }
    false
}

/// The most errors one validation lists. A value with more is reported by
/// its first `ERROR_LIMIT` errors and one `error_limit` entry, so that the
/// report of a large invalid value stays small.
pub const ERROR_LIMIT: usize = 100;

/// The `error_limit` item of a list of errors that holds `listed` of the
/// `total` found.
pub fn error_limit(total: u64, listed: u64) -> ValueError {
    let problem = Problem::ErrorLimit { total, listed };
    ValueError {
        code: "error_limit",
        message: problem.sentence(&[], None, None, None, &crate::problem::Neutral),
        problem: Some(problem),
        ..Default::default()
    }
}

/// The errors of a check outside a validation, such as the violations of
/// the rules of a call's arguments: the first [`ERROR_LIMIT`] are listed, the
/// others counted, and [`ErrorList::into_errors`] closes a list past the
/// limit with its [`error_limit`] item.
#[derive(Debug, Default)]
pub struct ErrorList {
    errors: Vec<ValueError>,
    total: u64,
}

impl ErrorList {
    /// Counts an error, and gives whether the list holds it.
    pub fn tally(&mut self) -> bool {
        self.total += 1;
        self.errors.len() < ERROR_LIMIT
    }

    /// The number of errors that the list still holds.
    pub fn room(&self) -> usize {
        ERROR_LIMIT.saturating_sub(self.errors.len())
    }

    /// Counts `n` errors that the list does not hold, such as the violations
    /// of a rule past the paths it keeps.
    pub fn tally_unlisted(&mut self, n: u64) {
        self.total += n;
    }

    /// Counts the error `e`, and holds it within the limit.
    pub fn push(&mut self, e: ValueError) {
        if self.tally() {
            self.errors.push(e);
        }
    }

    /// Counts an error, and builds it with `f` and holds it within the
    /// limit, so that an error past the limit is never built.
    pub fn push_with(&mut self, f: impl FnOnce() -> ValueError) {
        if self.tally() {
            self.errors.push(f());
        }
    }

    /// Counts the `total` violations of the rule `r`, the `ri`th of its
    /// declaration, and holds those at `paths` within the limit, each at its
    /// path below `prefix`, the first [`DIAGNOSED`] with the diagnosis of the
    /// rule that `diagnose` gives at a path.
    pub fn push_violations(
        &mut self,
        (r, ri): (&RuleDef, usize),
        paths: Vec<Vec<Segment>>,
        total: u64,
        prefix: &str,
        diagnose: impl Fn(&[Segment]) -> crate::rules::Diagnosis,
    ) {
        self.tally_unlisted(total - paths.len() as u64);
        for (k, p) in paths.into_iter().enumerate() {
            self.push_with(|| {
                let d = (k < DIAGNOSED).then(|| diagnosis(r, diagnose(&p)));
                let mut e = violation(&r.id, &r.description, ri, p, d);
                e.path.insert_str(0, prefix);
                e
            });
        }
    }

    /// Counts and holds the problems of the rule `r`, the `ri`th of its
    /// declaration, over the object `view` at the path `at`, whose fields are
    /// `scope`: a violation at each path that breaks the rule, the error of a
    /// rule that does not evaluate, or `rule_invalid` where `rule`, its compiled
    /// form, is `None`, so that no rule passes unchecked.
    pub fn check_rule<'a, A: Access<'a>>(
        &mut self,
        (r, ri): (&RuleDef, usize),
        rule: Option<&CompiledRule>,
        view: A,
        scope: &[FieldDef],
        lookup: &dyn TypeLookup,
        at: &str,
    ) {
        let Some(rule) = rule else {
            self.push(ValueError::rule_invalid(ri, at.to_string()));
            return;
        };
        let diagnose = |p: &[Segment]| rule.diagnose_access(view, scope, lookup, p);
        match rule.check_access(view, scope, lookup) {
            Ok(Outcome::Holds) => {}
            Ok(Outcome::Violated { paths, total }) => {
                self.push_violations((r, ri), paths, total, at, diagnose);
            }
            Err(e) => {
                let d = diagnosis(r, diagnose(&[]));
                self.push(ValueError::rule_error(
                    r.id.clone(),
                    ri,
                    at.to_string(),
                    e,
                    Some(d),
                ));
            }
        }
    }

    /// The errors held, with the `error_limit` item where the list counted
    /// more.
    pub fn into_errors(mut self) -> Vec<ValueError> {
        let listed = self.errors.len() as u64;
        if self.total > listed {
            self.errors.push(error_limit(self.total, listed));
        }
        self.errors
    }
}

struct Validator<'l, 'c> {
    lookup: &'l dyn TypeLookup,
    errors: Vec<ValueError>,
    /// The number of errors found, including those past the limit.
    count: usize,
    /// The number of errors that are listed.
    limit: usize,
    /// The number of elements with an error, in an order in which the errors
    /// of one element follow one another, and the last such element.
    elements: u64,
    last: Option<u64>,
    cache: &'c mut RuleCache,
    /// The depth of `sensitive` fields around the value being checked.
    sensitive: u32,
    /// The nesting of the value being checked.
    nesting: u32,
    /// The kind of the scalar being checked, which a problem of its
    /// constraints records ([`ValueError::noun`]).
    noun: Option<&'static str>,
    /// What the validation converts.
    options: Options,
    /// The changes of the value's stored form.
    changes: Vec<Change>,
    /// The depth of values whose changes a change of their container covers,
    /// such as the items of a map held as a list.
    covered: u32,
    /// The fields of a construction that its call gives, or of a change that
    /// it changes, by position, which the first object checked takes
    /// ([`check_construction`], [`check_change`]).
    mask: Option<Mask<'l>>,
    /// The rules of the table that the field being checked holds, compiled
    /// with its object's type ([`CompiledObject::table_rows`]), which the
    /// table's check takes.
    table_rows: Option<&'l [Option<Arc<RowRule>>]>,
    /// Whether the value being checked is within a field of a struct or of a
    /// variant.
    in_field: bool,
}

/// The fields of the first object of a check that the check reads, by
/// position.
#[derive(Clone, Copy)]
enum Mask<'l> {
    /// The fields that a construction's call gives; the others hold their
    /// defaults.
    Given(&'l [bool]),
    /// The fields that a change changes; the others are those of a valid
    /// value.
    Changed(&'l [bool]),
}

impl<'l, 'c> Validator<'l, 'c> {
    fn new(lookup: &'l dyn TypeLookup, cache: &'c mut RuleCache, options: Options) -> Self {
        Validator {
            lookup,
            errors: Vec::new(),
            count: 0,
            limit: ERROR_LIMIT,
            elements: 0,
            last: None,
            cache,
            sensitive: u32::from(options.sensitive),
            nesting: 0,
            noun: None,
            options,
            changes: Vec::new(),
            covered: 0,
            mask: None,
            table_rows: None,
            in_field: false,
        }
    }

    /// Records a change at `path`, unless a change of a container covers it:
    /// the container's change states that its items take another storage, and
    /// no other change of an item, such as a time rounded or an attribute
    /// removed.
    fn change(&mut self, code: &'static str, path: &P, converted: Converted) {
        let storage = matches!(
            converted,
            Converted::Integers { .. } | Converted::Doubles { .. } | Converted::Factor { .. }
        );
        if self.covered > 0 && storage {
            return;
        }
        self.changes.push(Change {
            code,
            path: path.render(),
            segments: path.segments(),
            converted,
        });
    }

    /// Counts an error of the element `element`, and gives whether the
    /// report lists it: an error past the limit is counted, and neither its
    /// path nor its message is written.
    fn tally(&mut self, element: Option<u64>) -> bool {
        self.count += 1;
        if let Some(i) = element
            && self.last != Some(i)
        {
            self.last = Some(i);
            self.elements += 1;
        }
        self.errors.len() < self.limit
    }

    /// Counts `n` errors that a rule found past the paths it keeps, which the
    /// report does not list. Their elements are not counted: only the check of
    /// a column's cells reads them ([`check_column`]), and it evaluates no
    /// rule.
    fn tally_unlisted(&mut self, n: u64) {
        self.count += n as usize;
    }

    fn push(&mut self, e: ValueError) {
        if self.tally(last_element(&e.segments)) {
            self.errors.push(e);
        }
    }

    fn finish(self) -> Vec<ValueError> {
        self.into_checked().errors
    }

    /// The errors, with an `error_limit` entry past [`ERROR_LIMIT`], and the
    /// changes.
    fn into_checked(mut self) -> Checked {
        if self.count > self.errors.len() {
            let limit = error_limit(self.count as u64, self.errors.len() as u64);
            self.errors.push(limit);
        }
        Checked {
            errors: self.errors,
            changes: self.changes,
        }
    }
}

impl<'l> Validator<'l, '_> {
    fn error(&mut self, code: &'static str, path: &P, message: String) {
        self.report(code, path, Problem::Text(message), None, None);
    }

    /// [`Validator::error`] of a sentence that names a type, whose missing
    /// value each host writes in its own form.
    fn typed(&mut self, code: &'static str, path: &P, what: crate::rules::fault::Phrase) {
        self.report(code, path, Problem::Typed(what), None, None);
    }

    /// A problem at `path`: its parts, the nearest allowed name or value
    /// `nearest`, and its message in the host-neutral syntax. A value found
    /// within a `sensitive` field is withheld ([`ValueError::withhold`]). A
    /// problem past the limit is counted alone.
    fn report(
        &mut self,
        code: &'static str,
        path: &P,
        problem: Problem,
        found: Option<Shown>,
        nearest: Option<String>,
    ) {
        self.report_with(code, path, problem, found, nearest, None);
    }

    /// [`Validator::report`] with the action `suggestion`.
    fn report_with(
        &mut self,
        code: &'static str,
        path: &P,
        problem: Problem,
        found: Option<Shown>,
        nearest: Option<String>,
        suggestion: Option<crate::diagnostic::Suggestion>,
    ) {
        if !self.tally(path.element()) {
            return;
        }
        let mut e = ValueError {
            code,
            path: path.render(),
            segments: path.segments(),
            problem: Some(problem),
            found,
            nearest,
            suggestion,
            noun: self.noun,
            ..ValueError::default()
        };
        if self.sensitive > 0 {
            e.withhold();
        }
        e.message = e.sentence(&crate::problem::Neutral).unwrap_or_default();
        self.errors.push(e);
    }

    /// `check` with `noun` as the kind of the scalar being checked.
    fn as_noun(&mut self, noun: &'static str, check: impl FnOnce(&mut Self)) {
        let before = self.noun.replace(noun);
        check(self);
        self.noun = before;
    }

    fn form(&mut self, f: Form, path: &P) {
        let suffix = P::Raw(path, &f.suffix);
        let p = if f.suffix.is_empty() { *path } else { suffix };
        let (problem, found) = *f.parts;
        self.report(f.code, &p, problem, found, None);
    }

    /// [`Validator::form`] of a scalar of the type `ft`: a vector given for
    /// one value (`scalar_length`) holds `ft` in its problem, whose vector a
    /// message suggests, and a missing value (`na_value`) holds `ft` with its
    /// arguments, where the host's read knows the kind alone.
    fn scalar_form(&mut self, mut f: Form, ft: &FieldType, path: &P) {
        match &mut *f.parts {
            (Problem::OneValue(of @ None), _) => *of = Some(Box::new(ft.clone())),
            (Problem::Present(of), _) => **of = ft.clone(),
            _ => {}
        }
        self.form(f, path)
    }

    /// `missing_value` of a missing cell or element of the type `ty`, which
    /// admits none. Past the limit the problem is counted alone, so that the
    /// type is cloned only for a problem that the report lists.
    fn missing(&mut self, ty: &FieldType, path: &P) {
        if self.errors.len() >= self.limit {
            self.tally(path.element());
            return;
        }
        self.report(
            "missing_value",
            path,
            Problem::Present(Box::new(ty.clone())),
            Some(Shown::Missing),
            None,
        );
    }

    /// Checks a whole value of the named type `ty`, the first of the levels that a
    /// value nests ([`MAX_NESTING`]).
    fn root<'a, A: Access<'a>>(&mut self, ty: &QualifiedName, v: A, path: &P, envelope: &[&str]) {
        self.nesting = 1;
        self.named_type(ty, v, path, envelope);
    }

    /// Checks a value of a field type. An absent value is reported as a
    /// missing value; callers handle absence where the type admits it.
    fn value<'a, A: Access<'a>>(&mut self, ft: &FieldType, v: A, path: &P) {
        crate::progress::tick();
        match ft {
            FieldType::Vec { .. }
            | FieldType::BtreeMap { .. }
            | FieldType::IndexMap { .. }
            | FieldType::Named { .. }
            | FieldType::Dyn { .. }
            | FieldType::Subtype { .. }
                if self.nesting == MAX_NESTING =>
            {
                // The path has as many segments as the limit.
                self.form(crate::access::too_deep(), &P::Root(""));
            }
            FieldType::Vec { .. }
            | FieldType::BtreeMap { .. }
            | FieldType::IndexMap { .. }
            | FieldType::Named { .. }
            | FieldType::Dyn { .. }
            | FieldType::Subtype { .. } => {
                self.nesting += 1;
                self.value_of(ft, v, path);
                self.nesting -= 1;
            }
            _ => self.value_of(ft, v, path),
        }
    }

    /// Whether the host form `v` of a value of `ft` is read past its
    /// attributes ([`Access::attributes`]): a form that carries attributes
    /// beyond those of its stored form is refused (`unknown_attributes`), or, where
    /// they are removable and under [`Options::remove_attributes`], their
    /// removal is recorded (`attributes_removed`).
    fn bare<'a, A: Access<'a>>(&mut self, ft: &FieldType, v: A, path: &P) -> bool {
        self.host_attributes(v.attributes(ft), path)
    }

    /// Whether a value whose host form carries the attributes `a` beyond its
    /// stored form is read past them: refused (`unknown_attributes`), or, where
    /// they are removable and under [`Options::remove_attributes`], their
    /// removal recorded (`attributes_removed`).
    fn host_attributes(&mut self, a: crate::access::HostAttributes, path: &P) -> bool {
        if a.attributes.is_empty() {
            return true;
        }
        if a.removable && self.options.remove_attributes {
            self.change(
                "attributes_removed",
                path,
                Converted::Attributes {
                    attributes: a.attributes,
                },
            );
            return true;
        }
        self.report(
            "unknown_attributes",
            path,
            Problem::Attributes(a),
            None,
            None,
        );
        false
    }

    /// Records `stored_as_data_frame` where the host form of a table field's
    /// value is a table of the host other than a plain data frame
    /// ([`Access::host_table`]), read past its attributes ([`Validator::bare`]).
    fn host_table<'a, A: Access<'a>>(&mut self, v: A, path: &P) {
        if let Some(t) = v.host_table() {
            self.change("stored_as_data_frame", path, Converted::DataFrame(t));
        }
    }

    /// Whether a value given for a table field is checked as a table: a value
    /// of an R8 table type ([`Access::table_value`]) is stored as a data frame
    /// of its columns where it is a raven that holds nothing beyond its
    /// vectors (`stored_as_data_frame`), and refused where it is a value of a
    /// named table type (`table_field_type`) or a raven that holds own rules,
    /// facts, or a stored type of constraints that neither its vectors nor
    /// the field's columns state (`table_field_metadata`), which a data frame
    /// does not keep.
    fn table_value<'a, A: Access<'a>, C: crate::ir::Column>(
        &mut self,
        columns: &[C],
        v: A,
        path: &P,
    ) -> bool {
        let Some((ty, meta)) = v.table_value() else {
            return true;
        };
        if !(ty.namespace.as_str() == "R8" && ty.name.as_str() == "Raven") {
            self.columns_alone(
                "table_field_type",
                path,
                format!("a value of `{ty}`"),
                format!(
                    "gives the columns alone; to keep the type, declare the field as type `{ty}`"
                ),
            );
            return false;
        }
        // Each part that a data frame does not keep, and whether it is named in
        // the singular, which the closing pronoun follows.
        let mut held: Vec<(String, bool)> = Vec::new();
        match meta.rules().len() {
            0 => {}
            1 => held.push(("a rule".to_string(), true)),
            n => held.push((format!("{n} rules"), false)),
        }
        let t = v.table(columns, true).ok();
        let index = NameIndex::new(columns.len());
        let mut faceted: Vec<&str> = Vec::new();
        let mut typed: Vec<&str> = Vec::new();
        for (i, (name, cells)) in t.iter().flat_map(|t| t.columns.iter()).enumerate() {
            if meta.facts(i).is_some_and(|f| !f.is_empty()) {
                faceted.push(name);
            }
            let Some(st) = meta.stored_type(i) else {
                continue;
            };
            let declared = declared_at(&index, columns, i, name).map(|c| &c.field().ty);
            if declared.is_some_and(|d| d == st) || is_implied_by_vector(st, *cells) {
                continue;
            }
            typed.push(name);
        }
        // `n` columns, with their names in parentheses: "a column (`a`)",
        // "2 columns (`a`, `b`)".
        let of = |names: &[&str]| {
            let quoted: Vec<String> = names.iter().map(|n| format!("`{n}`")).collect();
            match names.len() {
                1 => format!("a column ({})", quoted[0]),
                n => format!("{n} columns ({})", quoted.join(", ")),
            }
        };
        if !faceted.is_empty() {
            held.push((format!("the facts of {}", of(&faceted)), false));
        }
        match typed.len() {
            0 => {}
            1 => held.push((format!("the type of {}", of(&typed)), true)),
            _ => held.push((format!("the types of {}", of(&typed)), false)),
        }
        if held.is_empty() {
            self.change(
                "stored_as_data_frame",
                path,
                Converted::DataFrame(crate::access::HostTable {
                    form: "raven".to_string(),
                    dropped: Vec::new(),
                }),
            );
            return true;
        }
        let them = match held.as_slice() {
            [(part, _)] if part == "a rule" => "the rule",
            [(_, true)] => "it",
            _ => "them",
        };
        let parts: Vec<String> = held.into_iter().map(|(p, _)| p).collect();
        self.columns_alone(
            "table_field_metadata",
            path,
            format!("a raven with {}", crate::problem::series(&parts, "and")),
            format!("gives the columns alone; to keep {them}, declare the field as a table type that has {them}"),
        );
        false
    }

    /// The problem of the table `given` for the table field at `path`, which
    /// stores the columns alone, with the call that gives them, `gloss` its
    /// words.
    fn columns_alone(&mut self, code: &'static str, path: &P, given: String, gloss: String) {
        let field = match path.segments().pop() {
            Some(Segment::Field(name)) => format!("`{name}`"),
            _ => "a table field".to_string(),
        };
        let text =
            format!("{field} must hold columns alone, not {given}: the field stores a data frame");
        use crate::diagnostic::call::{call, reference};
        let columns = call("R8::to_data_frame", &[("", reference("x"))]);
        let suggestion = crate::diagnostic::Suggestion::call(columns, gloss);
        self.report_with(
            code,
            path,
            Problem::Text(text),
            None,
            None,
            Some(suggestion),
        );
    }

    /// A table field's value checked as a table, which holds no own rules of
    /// its own: a document's `"$rules"` in a table field is refused
    /// (`table_form`).
    fn field_table<'a, A: Access<'a>, C: crate::ir::Column>(
        &mut self,
        columns: &[C],
        open: bool,
        rules: &[RuleDef],
        rows: Option<&[Option<Arc<RowRule>>]>,
        v: A,
        path: &P,
    ) {
        if let Some(read) = self.table(columns, open, rules, rows, v, path)
            && !read.meta.rules().is_empty()
        {
            self.error(
                "table_form",
                &P::Raw(path, "/$rules"),
                "a table field must hold a table without rules of its own; to keep the rules, declare the field as a table type that has them".to_string(),
            );
        }
    }

    /// `missing_value` of an absent value of `ft`, a type that admits none, with
    /// `suggestion`. The problem names the type that the value lacks; under `dyn(Trait)`,
    /// the words of `not_implementor`, so that a host words an absent table as the value
    /// of another kind.
    fn absent(
        &mut self,
        ft: &FieldType,
        path: &P,
        suggestion: Option<crate::diagnostic::Suggestion>,
    ) {
        let expected = match ft {
            FieldType::Dyn { r#trait } => Problem::Implementor(r#trait.clone()),
            _ => Problem::Type(Box::new(ft.clone())),
        };
        self.report_with("missing_value", path, expected, None, None, suggestion);
    }

    /// Checks `v`, the value of an entry of a map, of the type `ft`. The host's null there is
    /// the missing value of a type that admits it, as an entry is never absent.
    fn entry<'a, A: Access<'a>>(&mut self, ft: &FieldType, v: A, path: &P) {
        if !(ft.is_missing_whole() && v.is_absent()) {
            self.value(ft, v, path);
        }
    }

    /// [`Validator::value`] of a type whose nesting is counted. An option and a type that
    /// admits a missing value are read here, apart from the types that [`Validator::whole`]
    /// reads, whose frame is large: a value that nests holds one of those a level.
    fn value_of<'a, A: Access<'a>>(&mut self, ft: &FieldType, v: A, path: &P) {
        match ft {
            FieldType::Option { inner } => {
                if !v.is_absent_of(inner) {
                    self.value(inner, v, path);
                }
            }
            FieldType::AllowMissing { inner } if inner.is_scalar() => {
                if v.is_null_of(inner) {
                    self.nan_as_missing(inner, v, 1, path);
                } else if v.is_absent() {
                    // The host's null: a value of the type is there, or it is missing.
                    self.absent(ft, path, None);
                } else {
                    self.value(inner, v, path);
                }
            }
            _ => self.whole(ft, v, path),
        }
    }

    /// Checks `v`, a value of the type `ft`, which is no option and no type of one value that
    /// admits a missing one.
    fn whole<'a, A: Access<'a>>(&mut self, ft: &FieldType, v: A, path: &P) {
        if v.is_absent() {
            self.absent(ft, path, None);
            return;
        }
        // The codes of a factor may be missing; every other type that admits a missing value
        // is read above.
        let (ft, missing_codes) = ft.split_missing();
        if !self.bare(ft, v, path) {
            return;
        }
        match ft {
            // Read above.
            FieldType::Option { .. } | FieldType::AllowMissing { .. } => {}
            FieldType::Logical => {
                if let Err(f) = v.logical() {
                    self.as_noun(crate::problem::LOGICAL_NOUN, |s| s.scalar_form(f, ft, path));
                }
            }
            FieldType::Integer(c) => match v.integer() {
                Ok(x) if c.admits(x) => self.storage(ft, v, 1, path),
                Ok(x) => self.integer(c, x, path),
                Err(f) => {
                    self.as_noun(crate::problem::INTEGER_NOUN, |s| s.scalar_form(f, ft, path))
                }
            },
            FieldType::Position => match v.position() {
                Ok(p) if is_position(p) => self.storage(ft, v, 1, path),
                Ok(p) => self.position(p, path),
                Err(f) => self.as_noun("a position", |s| s.scalar_form(f, ft, path)),
            },
            FieldType::Double(c) => match v.double() {
                Ok(x) if c.admits(x) => self.storage(ft, v, 1, path),
                Ok(x) => self.double(c, x, path),
                Err(f) => self.as_noun(crate::problem::NUMBER_NOUN, |s| s.scalar_form(f, ft, path)),
            },
            FieldType::Character(c) => match v.character() {
                Ok(s) => self.character(c, &s, path),
                Err(f) => self.as_noun(crate::problem::STRING_NOUN, |s| s.scalar_form(f, ft, path)),
            },
            FieldType::Raw => {
                if let Err(f) = v.raw() {
                    self.scalar_form(f, ft, path);
                }
            }
            FieldType::Date => match v.date() {
                Ok(d) => {
                    self.date(d, path);
                    self.storage(ft, v, 1, path);
                }
                Err(f) => self.scalar_form(f, ft, path),
            },
            FieldType::Posixct {
                zone,
                round_to_microsecond,
            } => match v.instant_form(ft).and_then(|()| v.datetime()) {
                Ok(m) => {
                    self.zone(zone.as_deref(), v, path);
                    self.datetime(m, path);
                    self.microseconds(v, 1, path, true, *round_to_microsecond);
                    self.storage(ft, v, 1, path);
                }
                Err(f) => self.scalar_form(f, ft, path),
            },
            FieldType::PosixctOpen {
                round_to_microsecond,
            } => match v.instant_form(ft).and_then(|()| v.datetime()) {
                Ok(m) => {
                    self.known_zone(v, path);
                    self.datetime(m, path);
                    self.microseconds(v, 1, path, true, *round_to_microsecond);
                    self.storage(ft, v, 1, path);
                }
                Err(f) => self.scalar_form(f, ft, path),
            },
            FieldType::CivilDatetime => match v.civil_datetime() {
                Ok(m) => {
                    self.civil_datetime(m, path);
                    self.storage(ft, v, 1, path);
                }
                Err(f) => self.scalar_form(f, ft, path),
            },
            FieldType::Factor { .. } | FieldType::FactorOpen { .. } => {
                if let Some(n) = self.factor(ft, missing_codes, false, v, path) {
                    self.storage(ft, v, n, path);
                }
            }
            FieldType::Matrix {
                element,
                nrow,
                ncol,
            } => self.dense(element, v, path, Some([*nrow, *ncol]), None),
            FieldType::Array { element, dim } => self.dense(element, v, path, None, dim.as_deref()),
            FieldType::SparseMatrix {
                element,
                nrow,
                ncol,
            } => self.sparse(element, v, path, *nrow, *ncol),
            FieldType::MatrixOf { of } => {
                let lookup = self.lookup;
                match lookup.find(of) {
                    Some(TypeDef::Struct(s)) => {
                        self.unmarked(s, of, true, path);
                        let element = s.fields.first().map_or(&FieldType::Logical, |f| &f.ty);
                        let n = s.fields.len() as u32;
                        self.dense(element, v, path, Some([None, Some(n)]), None);
                    }
                    _ => self.unknown_type(of, path),
                }
            }
            FieldType::Table {
                columns,
                open,
                rules,
            } => {
                let rows = self.table_rows.take();
                self.host_table(v, path);
                if self.table_value(columns, v, path) {
                    self.field_table(columns, *open, rules, rows, v, path);
                }
            }
            FieldType::TableOf { of } => {
                self.host_table(v, path);
                let lookup = self.lookup;
                match lookup.find(of) {
                    Some(TypeDef::Struct(s)) => {
                        self.unmarked(s, of, false, path);
                        if self.table_value(&s.fields, v, path) {
                            self.field_table(&s.fields, false, &[], None, v, path);
                        }
                    }
                    _ => self.unknown_type(of, path),
                }
            }
            FieldType::SemiStructured => self.semi_structured(v, path, MAX_NESTING - self.nesting),
            FieldType::File { .. } | FieldType::Directory { .. } => self.files(ft, v, path),
            FieldType::HostClass {
                host,
                package,
                class,
                system,
            } => {
                // An object states the package of an S4 class alone.
                let package = (*system == crate::ir::ClassSystem::S4).then_some(&**package);
                if let Err(f) = v.host_class(host, class, package) {
                    self.form(f, path);
                }
            }
            FieldType::Vec {
                element,
                min_length,
                max_length,
                unique,
            } => {
                let n = match v.vec(element) {
                    Ok(n) => n,
                    Err(f) => return self.form(f, path),
                };
                self.lengths(n, *min_length, *max_length, path);
                self.note_held_changes(element, v, n, path);
                self.sequence(element, v, n, path, false, *unique);
            }
            FieldType::BtreeMap { value, keys } => self.map(value, keys, false, v, path),
            FieldType::IndexMap { value, keys } => self.map(value, keys, true, v, path),
            FieldType::Named { name } => self.named_type(name, v, path, &[]),
            FieldType::Dyn { r#trait } => self.dynamic(r#trait, v, path),
            FieldType::Subtype { of } => self.subtype(of, v, path),
        }
    }

    /// The changes of a sequence of `n` items of `element` as its host form
    /// holds it: its storage, and its date-times below the microsecond.
    fn note_held_changes<'a, A: Access<'a>>(
        &mut self,
        element: &FieldType,
        v: A,
        n: usize,
        path: &P,
    ) {
        let inner = element.present();
        if !is_scalar(inner) {
            return;
        }
        if let FieldType::Posixct {
            round_to_microsecond,
            ..
        }
        | FieldType::PosixctOpen {
            round_to_microsecond,
        } = inner
        {
            let held = self.options.held;
            self.microseconds(v, n, path, false, *round_to_microsecond || held);
        }
        self.storage(inner, v, n, path);
    }

    /// Checks items `0..n` of a sequence of `element`. `cells_optional`
    /// admits a missing item, as in an `option()` table column; `unique`
    /// requires distinct present items.
    fn sequence<'a, A: Access<'a>>(
        &mut self,
        element: &FieldType,
        v: A,
        n: usize,
        path: &P,
        cells_optional: bool,
        unique: bool,
    ) {
        let (inner, optional) = element.split_missing();
        let optional = optional || cells_optional;
        match inner {
            FieldType::Posixct { .. } | FieldType::PosixctOpen { .. } if v.has_several_zones() => {
                self.zones(inner, v, n, path);
            }
            FieldType::Posixct { zone, .. } => self.zone(zone.as_deref(), v, path),
            FieldType::PosixctOpen { .. } => {
                self.known_zone(v, path);
            }
            _ => {}
        }
        if !is_scalar(inner) {
            for i in 0..n {
                let item = v.item(i);
                if !(cells_optional && item.is_absent()) {
                    self.value(element, item, &P::Idx(path, i));
                }
            }
            if unique {
                self.distinct_values(element, v, n, path);
            }
            return;
        }
        // A sequence held as one array, or read by region in chunks, is
        // scanned first; items are read one by one only when the scan finds a
        // problem.
        // A required type that the items hold where none is missing; and the
        // date-times of a held column, which its stored type keeps in range.
        let held_datetimes = self.options.held
            && matches!(
                inner,
                FieldType::Posixct { .. } | FieldType::PosixctOpen { .. }
            );
        if !unique
            && ((optional && (v.holds_only(inner) || held_datetimes))
                || (!optional
                    && (held_datetimes || v.holds_only(inner))
                    && v.none_absent(n) == Some(true))
                || scan_clean(inner, optional, v, n))
        {
            return;
        }
        // The keys of a unique column; a column of whole numbers is read once
        // first for its range.
        let range = if !unique {
            None
        } else {
            match inner {
                FieldType::Integer(_) => whole_range(|f| v.each_integer(n, f)),
                FieldType::Position => whole_range(|f| v.each_position(n, f)),
                FieldType::Date => whole_range(|f| v.each_date(n, f)),
                FieldType::Posixct { .. } | FieldType::PosixctOpen { .. } => {
                    whole_range(|f| v.each_datetime(n, f))
                }
                FieldType::CivilDatetime => whole_range(|f| v.each_civil_datetime(n, f)),
                _ => None,
            }
        };
        let mut seen = Seen::new(inner, if unique { n } else { 0 }, range);
        let mut dup = |this: &mut Self, i: usize, k: Key<'a>, shown: &dyn Fn() -> Shown| {
            if !seen.insert(k) {
                this.report(
                    "not_unique",
                    &P::Arr(path, i),
                    Problem::RepeatedValue,
                    Some(shown()),
                    None,
                );
            }
        };
        match inner {
            FieldType::Double(c) => v.each_double(n, |i, r| match r {
                Ok(Some(x)) => {
                    if !c.admits(x) {
                        self.double(c, x, &P::Arr(path, i));
                    }
                    if unique {
                        dup(self, i, number_key(x), &|| Shown::number(x));
                    }
                }
                Ok(None) if optional => {}
                Ok(None) => self.missing(inner, &P::Arr(path, i)),
                Err(f) => self.form(f, &P::Arr(path, i)),
            }),
            FieldType::Integer(c) => v.each_integer(n, |i, r| match r {
                Ok(Some(x)) => {
                    if !c.admits(x) {
                        self.integer(c, x, &P::Arr(path, i));
                    }
                    if unique {
                        dup(self, i, Key::W(x), &|| Shown::number(x as f64));
                    }
                }
                Ok(None) if optional => {}
                Ok(None) => self.missing(inner, &P::Arr(path, i)),
                Err(f) => self.form(f, &P::Arr(path, i)),
            }),
            FieldType::Position => v.each_position(n, |i, r| match r {
                Ok(Some(p)) => {
                    if !is_position(p) {
                        self.position(p, &P::Arr(path, i));
                    }
                    if unique {
                        dup(self, i, Key::W(p), &|| Shown::Position(p));
                    }
                }
                Ok(None) if optional => {}
                Ok(None) => self.missing(inner, &P::Arr(path, i)),
                Err(f) => self.as_noun("a position", |s| s.form(f, &P::Arr(path, i))),
            }),
            FieldType::Logical => v.each_logical(n, |i, r| match r {
                Ok(Some(b)) => {
                    if unique {
                        dup(self, i, Key::B(b), &|| Shown::Bool(b));
                    }
                }
                Ok(None) if optional => {}
                Ok(None) => self.missing(inner, &P::Arr(path, i)),
                Err(f) => self.form(f, &P::Arr(path, i)),
            }),
            FieldType::Character(c) => v.each_character(n, |i, r| match r {
                Ok(Some(s)) => {
                    self.character(c, &s, &P::Arr(path, i));
                    if unique {
                        dup(self, i, Key::S(s.clone()), &|| Shown::string(&s));
                    }
                }
                Ok(None) if optional => {}
                Ok(None) => self.missing(inner, &P::Arr(path, i)),
                Err(f) => self.form(f, &P::Arr(path, i)),
            }),
            FieldType::Date => v.each_date(n, |i, r| match r {
                Ok(Some(d)) => {
                    if !(DATE_MIN_DAYS..=DATE_MAX_DAYS).contains(&d) {
                        self.date(d, &P::Arr(path, i));
                    }
                    if unique {
                        dup(self, i, Key::W(d), &|| {
                            Shown::Date(crate::canonical::date_text(d))
                        });
                    }
                }
                Ok(None) if optional => {}
                Ok(None) => self.missing(inner, &P::Arr(path, i)),
                Err(f) => self.form(f, &P::Arr(path, i)),
            }),
            FieldType::Posixct { .. } | FieldType::PosixctOpen { .. } => {
                v.each_datetime(n, |i, r| match r {
                    Ok(Some(m)) => {
                        if !(-POSIXCT_MICROS..=POSIXCT_MICROS).contains(&m) {
                            self.datetime(m, &P::Arr(path, i));
                        }
                        if unique {
                            dup(self, i, Key::W(m), &|| {
                                Shown::DateTime(crate::canonical::datetime_text(m))
                            });
                        }
                    }
                    Ok(None) if optional => {}
                    Ok(None) => self.missing(inner, &P::Arr(path, i)),
                    Err(f) => self.form(f, &P::Arr(path, i)),
                })
            }
            FieldType::CivilDatetime => v.each_civil_datetime(n, |i, r| match r {
                Ok(Some(m)) => {
                    if !(-POSIXCT_MICROS..=POSIXCT_MICROS).contains(&m) {
                        self.civil_datetime(m, &P::Arr(path, i));
                    }
                    if unique {
                        dup(self, i, Key::W(m), &|| {
                            Shown::DateTime(crate::canonical::civil_datetime_text(m))
                        });
                    }
                }
                Ok(None) if optional => {}
                Ok(None) => self.missing(inner, &P::Arr(path, i)),
                Err(f) => self.form(f, &P::Arr(path, i)),
            }),
            _ => unreachable!("is_scalar"),
        }
    }

    /// Distinct items of a sequence of non-scalar values, by the digest of
    /// each item's walk of `R8V2` ([`crate::hash::Digests`]), streamed from
    /// the value: one pass, 32 bytes per item. Two items are one where they
    /// have one content hash, so `list(n = 12L)` and `list(n = 12)` are two.
    fn distinct_values<'a, A: Access<'a>>(
        &mut self,
        element: &FieldType,
        v: A,
        n: usize,
        path: &P,
    ) {
        let mut digests = crate::hash::Digests::new(self.lookup);
        let mut seen: HashMap<[u8; 32], usize> = HashMap::with_capacity(n);
        for i in 0..n {
            let item = v.item(i);
            if item.is_absent() {
                continue;
            }
            let key = digests.of(element, item);
            if let Some(&first) = seen.get(&key) {
                let first = P::Idx(path, first).segments();
                self.report(
                    "not_unique",
                    &P::Idx(path, i),
                    Problem::Repeats { first },
                    None,
                    None,
                );
            } else {
                seen.insert(key, i);
            }
        }
    }

    fn map<'a, A: Access<'a>>(
        &mut self,
        value: &FieldType,
        keys: &CharacterType,
        ordered: bool,
        v: A,
        path: &P,
    ) {
        let n = match v.map(value, ordered) {
            Ok(n) => n,
            Err(f) => return self.form(f, path),
        };
        // A map of scalar values held in another storage than its type's: a
        // `type_btree_map()` is stored as a vector of its values, which a list
        // gives item by item, and a `type_index_map()` as a list. The change
        // of the map covers those of its items.
        let inner = value.present();
        let held = v.storage();
        let covered = is_scalar(inner)
            && match (ordered, held) {
                (false, Some(Storage::List)) => {
                    let c = Converted::Map {
                        count: n as u64,
                        from_list: true,
                    };
                    self.change("stored_as_map", path, c);
                    true
                }
                (true, Some(Storage::Integers | Storage::Doubles | Storage::Atomic)) => {
                    let c = Converted::Map {
                        count: n as u64,
                        from_list: false,
                    };
                    self.change("stored_as_map", path, c);
                    true
                }
                (false, _) => {
                    self.storage(inner, v, n, path);
                    false
                }
                _ => false,
            };
        self.covered += u32::from(covered);
        // The zone of a map of date-times held as one vector, which states it
        // for every entry; an entry of a list states its own.
        match inner {
            FieldType::Posixct { zone, .. } => self.zone(zone.as_deref(), v, path),
            FieldType::PosixctOpen { .. } => {
                self.known_zone(v, path);
            }
            _ => {}
        }
        // The names of a `type_btree_map()` whose host form orders them out of
        // code-point order, the order of their UTF-8 bytes in which the type
        // holds them, are put into it: a change of storage (`names_sorted`),
        // which changes only the order in which they print.
        let check_order = !ordered && v.has_ordered_names();
        // The items of a `type_btree_map()` of open date-times, which the
        // stored form holds as one vector of one zone, in every host form
        // whose items state their zones (a list in R, a dictionary in
        // Python): the zones agree, an unset zone being one zone, so that the
        // vector keeps the zone of each item.
        let one_zone = !ordered && matches!(inner, FieldType::PosixctOpen { .. });
        let mut first_zone: Option<Option<String>> = None;
        let mut zones: Option<(Option<String>, Option<String>)> = None;
        let mut previous: Option<std::borrow::Cow<'a, str>> = None;
        let mut unsorted = false;
        let mut seen: HashMap<std::borrow::Cow<'a, str>, usize> = HashMap::new();
        v.each_entry(value, ordered, |i, entry| {
            let at = P::Idx(path, i);
            let (k, x) = match entry {
                Ok(e) => e,
                Err(f) => return self.form(f, &at),
            };
            if ordered {
                let name = P::Raw(&at, "/name");
                if let Some(&first) = seen.get(&k) {
                    let first = P::Raw(&P::Idx(path, first), "/name").segments();
                    self.report(
                        "duplicate_key",
                        &name,
                        Problem::Repeats { first },
                        None,
                        None,
                    );
                } else {
                    seen.insert(k.clone(), i);
                }
                self.key(keys, &k, &name);
                self.entry(value, x, &P::Raw(&at, "/value"));
            } else {
                if check_order {
                    unsorted |= previous
                        .as_ref()
                        .is_some_and(|b| b.as_bytes() > k.as_bytes());
                    previous = Some(k.clone());
                }
                if one_zone
                    && zones.is_none()
                    && let Some(z) = x.datetime_zone()
                {
                    let z = z.name().map(str::to_string);
                    match &first_zone {
                        None => first_zone = Some(z),
                        Some(f) if *f != z => zones = Some((f.clone(), z)),
                        Some(_) => {}
                    }
                }
                let p = P::MapKey(path, &k, i);
                if seen.insert(k.clone(), i).is_some() {
                    self.duplicate_key(&k, &p);
                }
                self.key(keys, &k, &p);
                self.entry(value, x, &p);
            }
        });
        self.covered -= u32::from(covered);
        if let Some((a, b)) = zones {
            self.report(
                "zones_differ",
                path,
                Problem::OneZone,
                Some(Shown::Zones(Box::new([a, b]))),
                None,
            );
        }
        if unsorted {
            self.change(
                "names_sorted",
                path,
                Converted::Sorted(NameOrder::CodePoint),
            );
        }
    }

    /// A file or a directory against its type. A function of its own, so that the frame of
    /// each level of a nested value holds none of it.
    #[inline(never)]
    fn files<'a, A: Access<'a>>(&mut self, ft: &FieldType, v: A, path: &P) {
        let fault = match ft {
            FieldType::File { .. } => v.file(ft).map_or_else(Some, |x| x.fault(ft)),
            _ => v.directory(ft).map_or_else(Some, |x| x.fault(ft)),
        };
        if let Some(f) = fault {
            self.form(f, path);
        }
    }

    /// A node of a value of `type_semi_structured()` at `path`, whose lists and maps nest
    /// at most `levels` deeper: its attributes (`unknown_attributes`), its
    /// kind (`not_semi_structured`), an integer beyond R8's integers
    /// (`out_of_range`, with the suggestion of a double of its value), and
    /// the names of a map, which are non-empty
    /// (`invalid_key`), distinct (`duplicate_key`), and other than `$integer`
    /// alone (`map_name_reserved`). The names of a map that the host form
    /// holds out of code-point order, as R's names may be, are put into it,
    /// a change of storage (`names_sorted`).
    fn semi_structured<'a, A: Access<'a>>(&mut self, v: A, path: &P, levels: u32) {
        self.host_attributes(v.attributes(&FieldType::SemiStructured), path);
        let entries = match v.semi_structured() {
            Err(mut f) => {
                // A host's integer beyond R8's integers, such as Python's
                // `2**40`, which a double of its value gives as a number. The
                // JSON form's `{"$integer": n}` refuses `n` below the value,
                // at the suffix `/$integer`, without the suggestion.
                if let (Problem::IntegerRange { semi_structured }, true) =
                    (&mut f.parts.0, f.suffix.is_empty())
                {
                    *semi_structured = true;
                }
                return self.form(f, path);
            }
            Ok(SemiNode::List(n)) => {
                if levels == 0 {
                    return self.form(crate::access::too_deep(), path);
                }
                for i in 0..n {
                    self.semi_structured(v.item(i), &P::Idx(path, i), levels - 1);
                }
                return;
            }
            Ok(SemiNode::Map(entries)) => entries,
            Ok(_) => return,
        };
        if levels == 0 {
            return self.form(crate::access::too_deep(), path);
        }
        if crate::semi_structured::is_integer_form(&entries) {
            let (problem, found) = crate::semi_structured::reserved_name();
            self.report("map_name_reserved", path, problem, Some(found), None);
        }
        if let Some(k) = crate::tree::first_repeated(entries.iter().map(|(k, _)| &**k)) {
            let problem = Problem::Quoted {
                text: format!("two elements are named `{k}`; the names of a map must be distinct"),
                withheld: "two elements have one name; the names of a map must be distinct".into(),
            };
            self.report("duplicate_key", path, problem, None, None);
        }
        if v.has_ordered_names() && entries.windows(2).any(|w| w[0].0 > w[1].0) {
            self.change(
                "names_sorted",
                path,
                Converted::Sorted(NameOrder::CodePoint),
            );
        }
        for (i, (k, x)) in entries.iter().enumerate() {
            let p = P::MapKey(path, k, i);
            if k.is_empty() {
                self.report("invalid_key", &p, Problem::NonEmptyKey, None, None);
            }
            self.semi_structured(*x, &p, levels - 1);
        }
    }

    fn unknown_type(&mut self, name: &QualifiedName, path: &P) {
        self.report(
            "unknown_type",
            path,
            Problem::UnknownType(name.to_string()),
            None,
            None,
        );
    }

    fn integer(&mut self, c: &IntegerType, x: i64, path: &P) {
        self.as_noun(crate::problem::INTEGER_NOUN, |v| {
            v.integer_checks(c, x, path)
        });
    }

    /// Refuses `p`, a position from 0 outside `0..=MAX_POSITION`: below 0 as
    /// `below_min`, which in R is 0 or a negative number, above as
    /// `out_of_range`. The message writes both in the host's convention.
    fn position(&mut self, p: i64, path: &P) {
        let (code, problem) = if p < 0 {
            ("below_min", Problem::Position)
        } else {
            ("out_of_range", Problem::PositionRange)
        };
        self.report(code, path, problem, Some(Shown::Position(p)), None);
    }

    fn integer_checks(&mut self, c: &IntegerType, x: i64, path: &P) {
        if !(INT_MIN..=INT_MAX).contains(&x) {
            return self.report(
                "out_of_range",
                path,
                Problem::IntegerRange {
                    semi_structured: false,
                },
                // The digits of the `i64`: a double rounds one beyond 2^53.
                Some(Shown::Number(x.to_string())),
                None,
            );
        }
        let x = x as i32;
        self.bounds(
            f64::from(x),
            c.min.map(f64::from),
            c.max.map(f64::from),
            None,
            None,
            path,
        );
        if let Some(values) = &c.values
            && !values.contains(&x)
        {
            let (values, total) = listed_values(values);
            let values = values.into_iter().map(|v| Lit::Num(f64::from(v))).collect();
            self.report(
                "not_in_values",
                path,
                Problem::OneOf { values, total },
                Some(Shown::number(f64::from(x))),
                None,
            );
        }
    }

    fn double(&mut self, c: &DoubleType, x: f64, path: &P) {
        self.as_noun(crate::problem::NUMBER_NOUN, |v| v.double_checks(c, x, path));
    }

    fn double_checks(&mut self, c: &DoubleType, x: f64, path: &P) {
        // A `NaN` lies on neither side of a bound, and the first one states what is wrong.
        let number = |b: crate::ir::Bound<f64>| Lit::Num(b.value);
        let bound = match (c.lower, c.upper) {
            _ if !x.is_nan() => None,
            (Some(b), _) if b.exclusive => Some(Problem::Above(number(b))),
            (Some(b), _) => Some(Problem::AtLeast(number(b))),
            (None, Some(b)) if b.exclusive => Some(Problem::Below(number(b))),
            (None, Some(b)) => Some(Problem::AtMost(number(b))),
            (None, None) => None,
        };
        if let Some(problem) = bound {
            return self.report("nan_value", path, problem, Some(Shown::number(x)), None);
        }
        self.bounds(
            x,
            c.min(),
            c.max(),
            c.exclusive_min(),
            c.exclusive_max(),
            path,
        );
        if let Some(values) = &c.values
            && !values.contains(&x)
        {
            let (values, total) = listed_values(values);
            let values = values.into_iter().map(Lit::Num).collect();
            self.report(
                "not_in_values",
                path,
                Problem::OneOf { values, total },
                Some(Shown::number(x)),
                None,
            );
        }
    }

    /// Bounds.
    fn bounds(
        &mut self,
        x: f64,
        min: Option<f64>,
        max: Option<f64>,
        emin: Option<f64>,
        emax: Option<f64>,
        path: &P,
    ) {
        if let Some(m) = min
            && x < m
        {
            self.report(
                "below_min",
                path,
                Problem::AtLeast(Lit::Num(m)),
                Some(Shown::number(x)),
                None,
            );
        }
        if let Some(m) = max
            && x > m
        {
            self.report(
                "above_max",
                path,
                Problem::AtMost(Lit::Num(m)),
                Some(Shown::number(x)),
                None,
            );
        }
        if let Some(m) = emin
            && x <= m
        {
            self.report(
                "below_min",
                path,
                Problem::Above(Lit::Num(m)),
                Some(Shown::number(x)),
                None,
            );
        }
        if let Some(m) = emax
            && x >= m
        {
            self.report(
                "above_max",
                path,
                Problem::Below(Lit::Num(m)),
                Some(Shown::number(x)),
                None,
            );
        }
    }

    fn character(&mut self, c: &CharacterType, s: &str, path: &P) {
        self.as_noun(crate::problem::STRING_NOUN, |v| {
            v.character_checks(c, s, path)
        });
    }

    fn character_checks(&mut self, c: &CharacterType, s: &str, path: &P) {
        if s.contains('\0') {
            return self.report("nul_character", path, Problem::NoNul, None, None);
        }
        self.string_constraints(c, s, path);
    }

    fn date(&mut self, d: i64, path: &P) {
        self.as_noun(crate::problem::DATE_NOUN, |v| v.date_checks(d, path));
    }

    fn date_checks(&mut self, d: i64, path: &P) {
        if !(DATE_MIN_DAYS..=DATE_MAX_DAYS).contains(&d) {
            self.report("invalid_date", path, Problem::DateRange, None, None);
        }
    }

    fn datetime(&mut self, m: i64, path: &P) {
        self.as_noun("a date-time", |v| v.datetime_checks(m, path));
    }

    /// A civil date-time in the range of its type, that of a date-time read
    /// as a civil reading (`invalid_civil_datetime`).
    fn civil_datetime(&mut self, m: i64, path: &P) {
        if !(-POSIXCT_MICROS..=POSIXCT_MICROS).contains(&m) {
            self.as_noun("a civil date-time", |v| {
                v.report(
                    "invalid_civil_datetime",
                    path,
                    Problem::CivilDatetimeRange,
                    None,
                    None,
                )
            });
        }
    }

    /// The change of the `NaN` of `n` items of the type `inner` that the host reads as
    /// missing values, whose reason the storage does not hold (`stored_as_missing`).
    fn nan_as_missing<'a, A: Access<'a>>(&mut self, inner: &FieldType, v: A, n: usize, path: &P) {
        let count = v.count_nan_as_missing(inner, n) as u64;
        if count > 0 {
            self.change("stored_as_missing", path, Converted::Missing { count });
        }
    }

    /// The change of storage of `n` items of the scalar type `inner`, or of a
    /// factor, that the host form holds as `held` ([`Access::storage`]): whole
    /// numbers held as doubles for an integer type (`stored_as_integer`),
    /// integers for a double, a date, a date-time, or a civil date-time type
    /// (`stored_as_double`), and texts that name declared levels for a factor
    /// of fixed levels (`stored_as_factor`). A host reads each item as its
    /// type's; the change keeps every value. An integer type
    /// of `whole_doubles` and a double type of `integers` declare their
    /// change, which is no change to report.
    ///
    /// A date or a date-time whose host form carries other classes than its
    /// stored form ([`Access::held_class`]) is one change, which states its
    /// storage too: `class_dropped` for a subclass, `class_reordered` for the
    /// classes in another order.
    fn storage<'a, A: Access<'a>>(&mut self, inner: &FieldType, v: A, n: usize, path: &P) {
        self.nan_as_missing(inner, v, n, path);
        let count = n as u64;
        let held = v.storage();
        if let Some(class) = v.held_class(inner) {
            let of = match inner {
                FieldType::Date => Items::Dates,
                FieldType::CivilDatetime => Items::CivilDateTimes,
                _ => Items::DateTimes,
            };
            let code = if class.is_reordered() {
                "class_reordered"
            } else {
                "class_dropped"
            };
            let integers = held == Some(Storage::Integers);
            return self.change(
                code,
                path,
                Converted::Class {
                    count,
                    of,
                    class,
                    integers,
                },
            );
        }
        match (inner, held) {
            (FieldType::Integer(t), Some(Storage::Doubles)) if !t.whole_doubles => {
                self.change("stored_as_integer", path, Converted::Integers { count });
            }
            (FieldType::Position, Some(Storage::Doubles)) => {
                self.change("stored_as_integer", path, Converted::Integers { count });
            }
            (FieldType::Double(t), Some(Storage::Integers)) if !t.integers => self.change(
                "stored_as_double",
                path,
                Converted::Doubles {
                    count,
                    of: Items::Numbers,
                },
            ),
            (FieldType::Date, Some(Storage::Integers)) => self.change(
                "stored_as_double",
                path,
                Converted::Doubles {
                    count,
                    of: Items::Dates,
                },
            ),
            (
                FieldType::Posixct { .. } | FieldType::PosixctOpen { .. },
                Some(Storage::Integers),
            ) => self.change(
                "stored_as_double",
                path,
                Converted::Doubles {
                    count,
                    of: Items::DateTimes,
                },
            ),
            (FieldType::CivilDatetime, Some(Storage::Integers)) => self.change(
                "stored_as_double",
                path,
                Converted::Doubles {
                    count,
                    of: Items::CivilDateTimes,
                },
            ),
            // A factor that the host reads from a vector of texts, each a
            // label of a declared level, as R's character vector: the texts
            // are stored as the levels they name, a change of storage that
            // keeps each value.
            // A host's missing values of no type of their own keep nothing
            // that their storage changes.
            (FieldType::Factor { .. }, Some(Storage::Atomic)) if !v.all_missing() => {
                self.change("stored_as_factor", path, Converted::Factor { count });
            }
            _ => {}
        }
    }

    /// The date-times among the `n` items of `v` that are not a whole number
    /// of microseconds ([`Access::sub_microsecond`]): refused at the first
    /// (`not_microsecond`, at `path` for a scalar), or rounded to the nearest
    /// microsecond, a tie to the even count
    /// ([`crate::access::micros_nearest()`]): without a change to report where
    /// the type declares the rounding (`declared`,
    /// `type_posixct(round_to_microsecond = TRUE)`), and as `datetime_rounded`
    /// where the options ask for it.
    fn microseconds<'a, A: Access<'a>>(
        &mut self,
        v: A,
        n: usize,
        path: &P,
        scalar: bool,
        declared: bool,
    ) {
        if declared {
            return;
        }
        let Some((count, first, seconds)) = v.sub_microsecond(n) else {
            return;
        };
        if self.options.round_to_microsecond {
            return self.change(
                "datetime_rounded",
                path,
                Converted::Rounded {
                    count: count as u64,
                },
            );
        }
        let at = P::Arr(path, first);
        let found = format!(
            "{} seconds since 1970-01-01T00:00:00Z",
            crate::problem::number_text(seconds)
        );
        let found = if count > 1 {
            let kind = format!("{count} date-times below the microsecond");
            Shown::content(format!("{kind}, the first {found}"), kind)
        } else {
            Shown::content(found, "a date-time below the microsecond")
        };
        self.as_noun("a date-time", |s| {
            s.report(
                "not_microsecond",
                if scalar { path } else { &at },
                Problem::Microsecond,
                Some(found),
                None,
            );
        });
    }

    /// The zone of a date-time, or of a sequence of date-times, against the
    /// zone `zone` of its type, a stated name or unset (`None`): a host form
    /// that states a zone (`Access::datetime_zone()`) states a zone of the
    /// bundled IANA database ([`Validator::known_zone`]) and the type's,
    /// compared as text; a form that states none, as JSON, takes the
    /// type's. Another zone is refused (`zone_mismatch`), or converted to the
    /// type's where the options ask for it. The instants are not read.
    fn zone<'a, A: Access<'a>>(&mut self, zone: Option<&str>, v: A, path: &P) {
        let Some(found) = self.known_zone(v, path) else {
            return;
        };
        if found.fits(zone) {
            return;
        }
        if self.options.convert_zones {
            return self.change(
                "zone_converted",
                path,
                Converted::Zone {
                    given: found.name().map(str::to_string),
                    declared: zone.map(str::to_string),
                },
            );
        }
        self.report(
            "zone_mismatch",
            path,
            Problem::Zone(zone.map(str::to_string)),
            Some(Shown::Zone(found.name().map(str::to_string))),
            None,
        );
    }

    /// The zones of items `0..n` of a sequence of the date-time type `inner`
    /// whose items state several ([`Access::has_several_zones`]): each against
    /// the zone of the type, as [`Validator::zone`] compares it, and those of an
    /// open type against the first, since a vector holds one zone
    /// (`zones_differ`).
    fn zones<'a, A: Access<'a>>(&mut self, inner: &FieldType, v: A, n: usize, path: &P) {
        let mut first: Option<Option<String>> = None;
        for i in 0..n {
            let (item, at) = (v.item(i), P::Idx(path, i));
            if let FieldType::Posixct { zone, .. } = inner {
                self.zone(zone.as_deref(), item, &at);
                continue;
            }
            let Some(z) = self.known_zone(item, &at) else {
                continue;
            };
            let z = z.name().map(str::to_string);
            let first = first.get_or_insert_with(|| z.clone());
            if *first != z {
                let found = Shown::Zones(Box::new([first.clone(), z]));
                return self.report(
                    "zones_differ",
                    path,
                    Problem::OneZoneVector,
                    Some(found),
                    None,
                );
            }
        }
    }

    /// The zone that the host form of a date-time, or of a sequence of
    /// date-times, states, where the bundled IANA database names it or it is
    /// unset; a name outside the database is refused (`zone_unknown`), before
    /// any comparison with the type's zone, whose relabel would keep an
    /// instant that the name may have read wrong. `None` where the form
    /// states no zone, or under [`Options::zone_unread`].
    fn known_zone<'a, A: Access<'a>>(
        &mut self,
        v: A,
        path: &P,
    ) -> Option<crate::access::HostZone<'a>> {
        if self.options.zone_unread {
            return None;
        }
        let found = v.datetime_zone()?;
        match found.name() {
            Some(n) if !crate::zone::is_known(n) => {
                let shown = Shown::Zone(Some(n.to_string()));
                let nearest = crate::zone::nearest(n);
                self.report(
                    "zone_unknown",
                    path,
                    Problem::KnownZone { nearest },
                    Some(shown),
                    None,
                );
                None
            }
            _ => Some(found),
        }
    }

    fn datetime_checks(&mut self, m: i64, path: &P) {
        if !(-POSIXCT_MICROS..=POSIXCT_MICROS).contains(&m) {
            self.report("invalid_posixct", path, Problem::DateTimeRange, None, None);
        }
    }

    fn string_constraints(&mut self, c: &CharacterType, s: &str, path: &P) {
        if let Some(p) = &c.pattern
            && let Some(re) = p.regex()
            && !re.is_match(s)
        {
            let p = p.to_string();
            self.report(
                "pattern_mismatch",
                path,
                Problem::Pattern(p),
                Some(Shown::string(s)),
                None,
            );
        }
        if let Some(values) = &c.values
            && !values.iter().any(|x| &**x == s)
        {
            let nearest = crate::name::nearest(s, values.iter().map(|v| &**v)).map(str::to_string);
            let (values, total) = listed_values(values);
            let values = values
                .into_iter()
                .map(|v| Lit::Str(v.to_string()))
                .collect();
            self.report(
                "not_in_values",
                path,
                Problem::OneOf { values, total },
                Some(Shown::string(s)),
                nearest,
            );
        }
    }

    /// Reports the entry at `path`, whose name `k` an entry before it has. Out of
    /// the walk of the entries, which reports none in a valid map.
    #[cold]
    #[inline(never)]
    fn duplicate_key(&mut self, k: &str, path: &P) {
        let problem = Problem::Quoted {
            text: format!("two elements are named `{k}`; the keys of a map must be distinct"),
            withheld: "two elements have one name; the keys of a map must be distinct".into(),
        };
        self.report("duplicate_key", path, problem, None, None);
    }

    fn key(&mut self, keys: &CharacterType, k: &str, path: &P) {
        if k.is_empty() {
            return self.report("invalid_key", path, Problem::NonEmptyKey, None, None);
        }
        self.string_constraints(keys, k, path);
    }

    fn lengths(&mut self, n: usize, min: Option<u32>, max: Option<u32>, path: &P) {
        let (min, max) = (min.map(u64::from), max.map(u64::from));
        if let Some(m) = min
            && (n as u64) < m
        {
            self.report(
                "length_below_min",
                path,
                Problem::LengthAtLeast(m),
                Some(Shown::Length(n as u64)),
                None,
            );
        }
        if let Some(m) = max
            && (n as u64) > m
        {
            self.report(
                "length_above_max",
                path,
                Problem::LengthAtMost(m),
                Some(Shown::Length(n as u64)),
                None,
            );
        }
    }

    /// A factor of the type `ty`. With declared levels, a cell's path is its index; with
    /// levels from the data, its index under `codes`. `cells_optional` admits
    /// a missing code, as a factor type of `allow_missing = TRUE` does. `column` marks the
    /// cells of a table column; a missing code of a factor value carries the
    /// suggestion of `allow_missing = TRUE`.
    fn factor<'a, A: Access<'a>>(
        &mut self,
        ty: &FieldType,
        cells_optional: bool,
        column: bool,
        v: A,
        path: &P,
    ) -> Option<usize> {
        let (declared, ordered) = ty.factor_parts().unwrap_or((None, false));
        // A host's vector of missing values of no type of their own, for a
        // factor type that admits none: refused once, as an atomic type
        // refuses it.
        if !cells_optional
            && !column
            && v.all_missing()
            && v.vec(&FieldType::Logical).is_ok_and(|n| n > 0)
        {
            self.form(crate::access::Form::na_value(ty), path);
            return None;
        }
        let f = match v.factor(declared, ordered) {
            Ok(f) => f,
            Err(e) => {
                self.form(e, path);
                return None;
            }
        };
        let problems = f.problems;
        for mut e in problems {
            // The problem of one label of a list is at that element.
            match e.suffix.strip_prefix('/').and_then(|i| i.parse().ok()) {
                Some(i) => {
                    e.suffix.clear();
                    self.form(e, &P::Arr(path, i));
                }
                None => self.form(e, path),
            }
        }
        // A factor has at least one level: a value of `type_factor_open()`
        // with none is refused, as a declaration of `type_factor()` with none
        // is.
        if declared.is_none() && f.levels.is_empty() {
            self.report(
                "factor_no_levels",
                path,
                Problem::AtLeastOneLevel,
                Some(Shown::Kind("a factor of no levels".to_string())),
                None,
            );
            return None;
        }
        let codes_path = P::Raw(path, "/codes");
        let cell_base = if declared.is_some() {
            path
        } else {
            &codes_path
        };
        if declared.is_none() {
            let lp = P::Raw(path, "/levels");
            let mut seen: HashMap<&str, usize> = HashMap::new();
            for (i, l) in f.levels.iter().enumerate() {
                if let Some(&first) = seen.get(&**l) {
                    let first = P::Arr(&lp, first).segments();
                    self.report(
                        "not_unique",
                        &P::Arr(&lp, i),
                        Problem::Repeats { first },
                        None,
                        None,
                    );
                } else {
                    seen.insert(l, i);
                }
            }
        }
        // Levels equal to the declared ones, the common case, are compared in
        // order, without a set: every level is known.
        let same = declared.is_some_and(|d| {
            d.len() == f.levels.len() && d.iter().zip(&f.levels).all(|(a, b)| **a == **b)
        });
        let known: Vec<bool> = match declared {
            Some(d) if !same => {
                let d: HashSet<&str> = d.iter().map(|l| &**l).collect();
                f.levels.iter().map(|l| d.contains(l.as_ref())).collect()
            }
            _ => Vec::new(),
        };
        let all_known = known.iter().all(|&k| k);
        // Whether a cell holds a level that the type lacks (`not_a_level`).
        let mut used_undeclared = false;
        let k = f.levels.len();
        // Codes read from another form mark a cell whose problem is among
        // `problems` with 0; a host's code 0 is out of range.
        let reported = matches!(f.codes, Codes::Owned(_));
        let n = f.codes.len();
        // The host's codes in place where it holds them as one array, and
        // otherwise read in blocks.
        let held = f.codes.slice();
        let mut buf = if held.is_some() {
            Vec::new()
        } else {
            vec![0i32; n.min(4096)]
        };
        let mut start = 0;
        while start < n {
            let chunk: &[i32] = match held {
                Some(s) => &s[start..n.min(start + 4096)],
                None => {
                    let got = f.codes.read(start, &mut buf);
                    if got == 0 {
                        break;
                    }
                    &buf[..got]
                }
            };
            let got = chunk.len();
            // One test per cell for the common case: every code in range
            // and its level known. The test of a block has no early exit, so
            // that it compiles to vector instructions.
            let in_range = |c: i32| (c as u32).wrapping_sub(1) < k as u32;
            let missing = |c: i32| c == MISSING_CODE && cells_optional;
            let clean = if all_known {
                chunk
                    .iter()
                    .fold(true, |ok, &c| ok & (in_range(c) | missing(c)))
            } else {
                chunk.iter().fold(true, |ok, &c| {
                    ok & (in_range(c) && known[c as usize - 1] || missing(c))
                })
            };
            if !clean {
                for (j, &c) in chunk.iter().enumerate() {
                    let i = start + j;
                    match c {
                        MISSING_CODE if cells_optional => {}
                        // A missing cell of a factor of stated or open levels
                        // is a missing value, as of every kind, at the cell:
                        // its index, or its code's index under `codes`, which
                        // a host's message names as its row.
                        MISSING_CODE if column => self.missing(ty, &P::Arr(cell_base, i)),
                        MISSING_CODE => self.report(
                            "missing_value",
                            &P::Arr(cell_base, i),
                            Problem::PresentCode,
                            None,
                            None,
                        ),
                        0 if reported => {}
                        c if (c as u32).wrapping_sub(1) < k as u32 => {
                            if !all_known && !known[c as usize - 1] {
                                used_undeclared = true;
                                let found = &*f.levels[c as usize - 1];
                                let all = declared.unwrap_or_default();
                                let nearest = crate::name::nearest(found, all.iter().map(|l| &**l))
                                    .map(str::to_string);
                                let (levels, total) = listed_values(all);
                                let levels = levels
                                    .into_iter()
                                    .map(|l| Lit::Str(l.to_string()))
                                    .collect();
                                self.report(
                                    "not_a_level",
                                    &P::Arr(cell_base, i),
                                    Problem::Level { levels, total },
                                    Some(Shown::string(found)),
                                    nearest,
                                );
                            }
                        }
                        _ => self.report(
                            "invalid_code",
                            &P::Arr(cell_base, i),
                            Problem::Code(k as u64),
                            Some(Shown::number(f64::from(c))),
                            None,
                        ),
                    }
                }
            }
            start += got;
        }
        if f.stated
            && let Some(d) = declared
            && !same
            && !used_undeclared
        {
            if !self.options.earlier_levels {
                self.check_stated_levels(d, ordered, &f.levels, path);
            } else if !is_in_declared_order(d, &f.levels) {
                self.levels_order(d, ordered, &f.levels, path);
            }
        }
        Some(n)
    }

    /// Reports the levels `given` of a factor as the declared levels `d` in
    /// another order (`levels_order`).
    fn levels_order(
        &mut self,
        d: &[Box<str>],
        ordered: bool,
        given: &[std::borrow::Cow<'_, str>],
        path: &P,
    ) {
        let (levels, total) = listed_values(d);
        let declared = Problem::Levels {
            levels: levels.iter().map(|l| Lit::Str(l.to_string())).collect(),
            total,
            ordered,
        };
        let given: Vec<&str> = given.iter().map(|l| l.as_ref()).collect();
        let (shown, total) = listed_values(&given);
        let shown: Vec<Lit> = shown.iter().map(|l| Lit::Str(l.to_string())).collect();
        let found = crate::problem::levels_text(&shown, total, ordered, &|x| {
            crate::problem::Syntax::lit(&crate::problem::Neutral, x)
        });
        self.report(
            "levels_order",
            path,
            declared,
            Some(Shown::content(
                format!("the levels {found}"),
                "the levels in another order",
            )),
            None,
        );
    }

    /// The levels `given` that a factor's host form states, against the
    /// declared levels `d` that they differ from, where no cell holds a level
    /// that the type lacks (which `not_a_level` reports alone): the declared
    /// levels in another order are refused (`levels_order`), or reordered to
    /// the declared order where the options ask for it (`levels_reordered`);
    /// otherwise the declared levels that the factor lacks (`levels_absent`)
    /// and the factor's levels that the type lacks (`levels_undeclared`) are
    /// refused, each named.
    fn check_stated_levels(
        &mut self,
        d: &[Box<str>],
        ordered: bool,
        given: &[std::borrow::Cow<'_, str>],
        path: &P,
    ) {
        let lit = |t: &str| {
            crate::problem::Syntax::lit(&crate::problem::Neutral, &Lit::Str(t.to_string()))
        };
        let text = |items: &[&str]| {
            let (shown, total) = listed_values(items);
            let shown: Vec<Lit> = shown.iter().map(|l| Lit::Str(l.to_string())).collect();
            crate::problem::levels_text(&shown, total, false, &|x| {
                crate::problem::Syntax::lit(&crate::problem::Neutral, x)
            })
        };
        let declared: HashSet<&str> = d.iter().map(|l| &**l).collect();
        let has: HashSet<&str> = given.iter().map(|l| l.as_ref()).collect();
        let absent: Vec<&str> = d
            .iter()
            .map(|l| &**l)
            .filter(|l| !has.contains(l))
            .collect();
        let undeclared: Vec<&str> = given
            .iter()
            .map(|l| l.as_ref())
            .filter(|l| !declared.contains(l))
            .collect();
        let problem = || {
            let (levels, total) = listed_values(d);
            Problem::Levels {
                levels: levels.iter().map(|l| Lit::Str(l.to_string())).collect(),
                total,
                ordered,
            }
        };
        if absent.is_empty() && undeclared.is_empty() {
            if given.len() != d.len() {
                // A level repeated: the set is the declared one.
                let lp = P::Raw(path, "/levels");
                let mut seen: HashMap<&str, usize> = HashMap::new();
                for (i, l) in given.iter().enumerate() {
                    match seen.get(l.as_ref()) {
                        Some(&first) => {
                            let first = P::Arr(&lp, first).segments();
                            self.report(
                                "not_unique",
                                &P::Arr(&lp, i),
                                Problem::Repeats { first },
                                None,
                                None,
                            );
                        }
                        None => {
                            seen.insert(l.as_ref(), i);
                        }
                    }
                }
                return;
            }
            if self.options.reorder_levels {
                return self.change(
                    "levels_reordered",
                    path,
                    Converted::Levels {
                        given: given.iter().map(|l| l.to_string()).collect(),
                        declared: d.iter().map(|l| l.to_string()).collect(),
                        ordered,
                    },
                );
            }
            return self.levels_order(d, ordered, given, path);
        }
        if !absent.is_empty() {
            let found = if absent.len() == 1 {
                format!("levels without {}", lit(absent[0]))
            } else {
                format!("levels without {}", text(&absent))
            };
            self.report(
                "levels_absent",
                path,
                problem(),
                Some(Shown::Kind(found)),
                None,
            );
        }
        if !undeclared.is_empty() {
            let n = undeclared.len() as u64;
            let found = Shown::content(
                format!(
                    "the further {} {}, which no cell holds",
                    if n == 1 { "level" } else { "levels" },
                    text(&undeclared)
                ),
                format!(
                    "{}, which no cell holds",
                    pluralize(n, "further level", "further levels")
                ),
            );
            self.report("levels_undeclared", path, problem(), Some(found), None);
        }
    }

    fn dense<'a, A: Access<'a>>(
        &mut self,
        element: &FieldType,
        v: A,
        path: &P,
        matrix: Option<[Option<u32>; 2]>,
        dim: Option<&[u32]>,
    ) {
        let d = match v.dense(element) {
            Ok(d) => d,
            Err(f) => return self.form(f, path),
        };
        let shape = &d.shape;
        for f in d.problems {
            self.form(f, path);
        }
        if let Some([nrow, ncol]) = matrix {
            if shape.len() != 2 {
                return self.error(
                    "matrix_form",
                    &P::Raw(path, "/shape"),
                    format!("a matrix must have two dimensions, not {}", shape.len()),
                );
            }
            for (i, want) in [nrow, ncol].into_iter().enumerate() {
                if let Some(w) = want
                    && shape[i] != u64::from(w)
                {
                    self.error(
                        "dimension_mismatch",
                        &P::Arr(&P::Raw(path, "/shape"), i),
                        dimension_text(i, shape[i], w),
                    );
                }
            }
        }
        if let Some(dim) = dim
            && *shape != dim.iter().map(|&x| u64::from(x)).collect::<Vec<_>>()
        {
            self.error(
                "dimension_mismatch",
                &P::Raw(path, "/shape"),
                format!("the array must have the shape {dim:?}, as declared, not {shape:?}"),
            );
        }
        let n = shape.iter().fold(1u64, |n, &d| n.saturating_mul(d));
        let data = P::Raw(path, "/data");
        if d.len as u64 != n {
            return self.error(
                "matrix_form",
                &data,
                format!(
                    "`data` must hold {} for the shape {shape:?}, not {}",
                    pluralize(n, "value", "values"),
                    group_digits(d.len as u64)
                ),
            );
        }
        self.note_held_changes(element, d.data, d.len, path);
        self.sequence(element, d.data, d.len, &data, false, false);
    }

    fn sparse<'a, A: Access<'a>>(
        &mut self,
        element: &FieldType,
        v: A,
        path: &P,
        nrow: Option<u32>,
        ncol: Option<u32>,
    ) {
        let s = match v.sparse(element) {
            Ok(s) => s,
            Err(f) => return self.form(f, path),
        };
        for f in s.problems {
            self.form(f, path);
        }
        if !is_csc_well_formed(s.shape, &s.indptr, &s.indices, s.len as u64) {
            return self.form(Form::new("sparse_form", CSC_FORM), path);
        }
        for (i, want) in [nrow, ncol].into_iter().enumerate() {
            if let Some(w) = want
                && s.shape[i] != u64::from(w)
            {
                self.error(
                    "dimension_mismatch",
                    &P::Arr(&P::Raw(path, "/shape"), i),
                    dimension_text(i, s.shape[i], w),
                );
            }
        }
        self.note_held_changes(element, s.data, s.len, path);
        self.sequence(element, s.data, s.len, &P::Raw(path, "/data"), false, false);
    }

    /// A value of the table type `def`, with its rules compiled against its
    /// columns where the lookup keeps compiled types (`rows`).
    fn named_table<'a, A: Access<'a>>(
        &mut self,
        def: &TableDef,
        rows: Option<&[Option<Arc<RowRule>>]>,
        v: A,
        path: &P,
    ) {
        let before = self.count;
        let Some(read) = self.table(&def.columns, def.open, &def.rules, rows, v, path) else {
            return;
        };
        if self.count > before {
            return;
        }
        let extra: Vec<std::borrow::Cow<'a, str>> =
            read.extra.iter().map(|(_, k, _)| k.clone()).collect();
        for f in v.column_order(&extra) {
            self.form(f, path);
        }
        // The columns of the table, as the checks of facts read them.
        let text = |ft: &FieldType| matches!(ft.present(), FieldType::Character(_));
        use crate::ir::Column as _;
        let declared = def.columns.len();
        let index = NameIndex::new(declared + read.extra.len());
        let name_at = |i: usize| match def.columns.get(i) {
            Some(c) => c.field().name.as_str(),
            None => read.extra[i - declared].1.as_ref(),
        };
        let column = |name: &str| {
            let i = index.find(name, name_at).first()?;
            Some(match def.columns.get(i) {
                Some(c) => crate::access::FactColumn {
                    text: text(&c.field().ty),
                    of: None,
                },
                None => {
                    let (at, _, is_text) = &read.extra[i - declared];
                    crate::access::FactColumn {
                        text: *is_text,
                        of: read.meta.facts(*at).and_then(|f| f.of.as_deref()),
                    }
                }
            })
        };
        for (i, k, _) in &read.extra {
            if let Some(facts) = read.meta.facts(*i)
                && let Some((code, message)) = facts.refusal(k, column)
            {
                self.error(code, &P::Col(path, k), message);
            }
        }
    }

    /// A table; its metadata and its extra columns, each with its position and
    /// whether it holds texts, unless it does not read. Each column's cells are
    /// checked against its effective type ([`crate::access::column_type`]).
    /// `rows` holds `rules` compiled against `columns` once, for a table
    /// type; otherwise the cache compiles them.
    #[allow(clippy::too_many_arguments)]
    fn table<'a, A: Access<'a>, C: crate::ir::Column>(
        &mut self,
        columns: &[C],
        open: bool,
        rules: &[RuleDef],
        rows: Option<&[Option<Arc<RowRule>>]>,
        v: A,
        path: &P,
    ) -> Option<TableRead<'a>> {
        let mut t = match v.table(columns, open) {
            Ok(t) => t,
            Err(f) => {
                self.form(f, path);
                return None;
            }
        };
        let before = self.count;
        for f in std::mem::take(&mut t.problems) {
            self.form(f, path);
        }
        if let Some(k) = crate::tree::first_repeated(t.columns.iter().map(|(k, _)| k.as_ref())) {
            self.error(
                "duplicate_column",
                path,
                format!(
                    "two columns are named `{k}`; the columns of a table must have distinct names"
                ),
            );
            return None;
        }
        let meta = match v.table_metadata(columns, &t) {
            Ok(m) => m,
            Err(f) => {
                self.form(f, path);
                return None;
            }
        };
        let n = t.rows;
        // The declared columns by name, for the table's columns that are not
        // at their declared position.
        let declared = NameIndex::new(columns.len());
        // Each column's name, its type, whether its values are distinct,
        // whether they are withheld from messages, and its cells.
        let mut cells: Vec<(&str, std::borrow::Cow<'_, FieldType>, bool, bool, A)> =
            Vec::with_capacity(t.columns.len());
        for c in columns {
            let f = c.field();
            match t.find(f.name.as_str()).first().map(|i| (i, t.columns[i].1)) {
                Some((i, x)) => {
                    // A declared column's type is its declaration, and the
                    // column stores none: an open column's cells hold its
                    // levels or its zone.
                    let ty = match meta.stored_type(i) {
                        Some(st) => {
                            let withheld = f.sensitive || self.sensitive > 0;
                            let what = phrase![
                                "column ",
                                Part::TypeName(f.name.to_string()),
                                " must have its declared type, ",
                                Part::Notation(Box::new(f.ty.clone()), withheld),
                                ", not ",
                                Part::Notation(Box::new(st.clone()), withheld),
                            ];
                            self.typed("column_type", &P::Col(path, f.name.as_str()), what);
                            continue;
                        }
                        None => std::borrow::Cow::Borrowed(&f.ty),
                    };
                    cells.push((f.name.as_str(), ty, c.unique(), f.sensitive, x));
                }
                None if !c.is_required() => {}
                None => self.report(
                    "missing_column",
                    &P::Col(path, f.name.as_str()),
                    Problem::Required { na: false },
                    None,
                    None,
                ),
            }
        }
        let mut extra = Vec::with_capacity(if open { t.columns.len() } else { 0 });
        for (i, (k, x)) in t.columns.iter().enumerate() {
            let at_place = columns
                .get(i)
                .is_some_and(|c| c.field().name.as_str() == k.as_ref());
            if at_place
                || declared
                    .find(k, |j| columns[j].field().name.as_str())
                    .first()
                    .is_some()
            {
                continue;
            }
            if !open {
                let (problem, nearest) = unknown_column(k, columns);
                self.report("unknown_column", &P::Col(path, k), problem, None, nearest);
                continue;
            }
            if !crate::access::is_column_name(k) {
                self.error("column_name", path, crate::name::column_name_text(k));
                continue;
            }
            match crate::access::column_type(&meta, i, k, None, v, *x) {
                Ok(ft) if crate::ir::is_column_type(&ft) => {
                    // A stored type is of the kind of the column's cells; a
                    // type given for the cells admits them in another
                    // storage of its numbers, which the check of the cells
                    // converts.
                    let given = self.options.types_given;
                    // Only a stored type can differ from the kind of the
                    // cells: a column that stores none takes the default of
                    // its cells' kind, so the cells' kind is read, and their
                    // missing values counted, for a stored type alone, once
                    // for each such column. A column of missing values of no
                    // type of their own is a column of missing cells of a
                    // scalar type or of a factor of declared levels, which a
                    // type of no option refuses cell by cell.
                    let held = meta
                        .stored_type(i)
                        .and_then(crate::metadata::ColumnKind::of)
                        .filter(|_| !(ft.present().takes_untyped_missing() && x.all_missing()))
                        .and_then(|a| Some((a, v.column_kind(k, *x).ok()?)))
                        .filter(|(a, b)| {
                            if given {
                                !a.admits(*b)
                            } else {
                                !same_kind(*a, *b)
                            }
                        });
                    if let Some((_, kind)) = held {
                        let named = Part::TypeName(k.to_string());
                        // Two kinds of one noun, such as a type of no kind of
                        // a column, are told apart by the type's notation.
                        let stated = crate::metadata::ColumnKind::of(&ft)
                            .filter(|a| a.plural() != kind.plural())
                            .map_or_else(
                                || {
                                    let hidden = self.sensitive > 0 || meta.is_sensitive(i);
                                    Part::Notation(Box::new(ft.clone().into_owned()), hidden)
                                },
                                |a| Part::Words(a.plural()),
                            );
                        let what = if given {
                            phrase![
                                "the type given for ",
                                named,
                                " must hold ",
                                kind.plural(),
                                ", as the column does, not ",
                                stated,
                            ]
                        } else {
                            phrase![
                                "the type of ",
                                named,
                                " in the table must hold ",
                                kind.plural(),
                                ", as the column does, not ",
                                stated,
                            ]
                        };
                        self.typed("column_type", &P::Col(path, k), what);
                        continue;
                    }
                    let text = matches!(ft.present(), FieldType::Character(_));
                    extra.push((i, k.clone(), text));
                    let (unique, sensitive) = (meta.is_unique(i), meta.is_sensitive(i));
                    cells.push((k.as_ref(), ft, unique, sensitive, *x));
                }
                Ok(_) => self.error(
                    "column_type",
                    &P::Raw(path, &format!("/$columns/{}", esc(k))),
                    crate::access::needs_type_text(k),
                ),
                Err(f) => match v.column_kind(k, *x) {
                    // A factor column that stores no type: the check of its
                    // cells as a factor of any levels reports what keeps its
                    // levels from a type, such as none or one repeated.
                    Ok(crate::metadata::ColumnKind::Factor { ordered }) => {
                        let before = self.count;
                        let open = crate::ir::build::factor_open(ordered, true);
                        self.cells(&open, false, *x, n, &P::Col(path, k));
                        if self.count == before {
                            self.form(f, &P::Col(path, k));
                        }
                    }
                    // A column of no kind of a column, such as a list, is
                    // placed at the column, as its other problems are, where
                    // the host's form names no place of its own (the JSON
                    // form's `/$columns/k`).
                    _ if f.suffix.is_empty() => self.form(f, &P::Col(path, k)),
                    _ => self.form(f, path),
                },
            }
        }
        for (name, ty, unique, sensitive, cells) in &cells {
            let p = P::Col(path, name);
            self.sensitive += u32::from(*sensitive);
            self.cells(ty, *unique, *cells, n, &p.within(*sensitive));
            self.sensitive -= u32::from(*sensitive);
        }
        if !rules.is_empty() && self.count == before {
            for (ri, r) in rules.iter().enumerate() {
                let compiled = match rows {
                    Some(c) => c.get(ri).cloned().flatten(),
                    None => RowRule::compile(r, &columns, self.lookup)
                        .ok()
                        .map(Arc::new),
                };
                let Some(rule) = compiled else {
                    self.report_uncompiled(ri);
                    continue;
                };
                self.rows(&rule, r, ri, v, n, path);
            }
        }
        if !meta.rules().is_empty() && self.count == before {
            let scope = crate::rules::Held::new(columns, v, &t, &meta);
            let held = !self.options.rules_given;
            self.own_rules(meta.rules(), rules, &scope, v, n, path, held);
        }
        Some(TableRead { meta, extra })
    }

    /// Checks the rows of a table against its own rules `own`, which follow
    /// the rules `types` of its type: the rules as a set
    /// ([`crate::ir::rule_set`]) and beside its type's, of which an own rule
    /// repeats none, by its ID or, without one, by its condition
    /// (`duplicate_rule`); then each rule compiled against the columns that
    /// `scope` gives, effective types included, and each row. A rule that
    /// does not compile is reported with the errors of its compilation, such
    /// as `rule_aggregate` or a column that the table lacks. A problem of a
    /// rule itself is placed at the rule in `"$rules"` where `held` (the
    /// value holds the rules) and at the table otherwise; a row's violation
    /// at the cells that the rule reads.
    #[allow(clippy::too_many_arguments)]
    fn own_rules<'a, A: Access<'a>>(
        &mut self,
        own: &[RuleDef],
        types: &[RuleDef],
        scope: &dyn RowScope,
        v: A,
        n: u64,
        path: &P,
        held: bool,
    ) {
        // The place of a problem of rule `k` itself: the rule in the value's
        // `"$rules"` where the value holds the rules, and the table where a
        // call gives them.
        let at = |k: usize| {
            if held {
                P::Raw(path, &format!("/$rules/{k}")).render()
            } else {
                path.render()
            }
        };
        let offset = types.len();
        let mut set = crate::ir::rule_set(own, "");
        for (k, r) in own.iter().enumerate() {
            let repeats = |t: &RuleDef| match (&r.id, &t.id) {
                (Some(a), Some(b)) => a == b,
                (None, None) => t.same_condition(r),
                _ => false,
            };
            if let Some(t) = types.iter().find(|t| repeats(t)) {
                set.push((
                    k,
                    crate::ir::DeclError::of_kind(
                        String::new(),
                        crate::ir::DeclErrorKind::TableRuleRepeated {
                            id: t.id.as_ref().map(ToString::to_string),
                        },
                    ),
                ));
            }
        }
        if !set.is_empty() {
            for (k, e) in set {
                self.push(ValueError {
                    code: e.code,
                    path: at(k),
                    rule: own[k].id.clone(),
                    rule_index: Some(offset + k),
                    message: e.message_in(&crate::problem::Neutral),
                    ..Default::default()
                });
            }
            return;
        }
        for (k, r) in own.iter().enumerate() {
            match self.cache.get_or_compile_in(r, scope, self.lookup) {
                Ok(rule) => self.rows(&rule, r, offset + k, v, n, path),
                Err(errors) => {
                    for e in errors {
                        self.push(ValueError {
                            code: e.code,
                            path: at(k),
                            rule: r.id.clone(),
                            rule_index: Some(offset + k),
                            message: e.message(&crate::problem::Neutral),
                            problem: Some(crate::problem::Problem::Rule(e.fault)),
                            ..Default::default()
                        });
                    }
                }
            }
        }
    }

    /// Checks each of the `n` rows of the table `v` against the compiled rule
    /// `rule`, the rule `r` at position `ri` among the table's rules: a
    /// violation or an error for each row that fails, the first ones
    /// diagnosed.
    fn rows<'a, A: Access<'a>>(
        &mut self,
        rule: &RowRule,
        r: &RuleDef,
        ri: usize,
        v: A,
        n: u64,
        path: &P,
    ) {
        match rule.failing(v, n as usize) {
            Ok(failing) => {
                self.tally_unlisted(failing.total - failing.rows.len() as u64);
                for (k, (row, error)) in failing.rows.into_iter().enumerate() {
                    let tail = rule.path(row);
                    if !self.tally(path.element_with(&tail)) {
                        continue;
                    }
                    let segments = path.below(tail, false);
                    let d = (k < DIAGNOSED)
                        .then(|| self.diagnosed(r, rule.diagnose(v, n as usize, row)));
                    match error {
                        Some(e) => {
                            let at = crate::problem::pointer(&segments);
                            self.errors.push(ValueError {
                                segments,
                                ..ValueError::rule_error(rule.id.clone(), ri, at, e.into(), d)
                            })
                        }
                        None => {
                            self.errors.push(violation(
                                &rule.id,
                                &rule.description,
                                ri,
                                segments,
                                d,
                            ));
                        }
                    }
                }
            }
            // The cells of a column that do not read, worded by the row
            // evaluator.
            Err(e) => self.push(ValueError {
                code: "rule_error",
                path: path.render(),
                rule: rule.id.clone(),
                rule_index: Some(ri),
                message: e.to_string(),
                ..Default::default()
            }),
        }
    }

    /// Distinct levels of the present cells of `v`, a column of the factor type `ty`
    /// whose levels are distinct: a cell of the level of an earlier one is refused at
    /// its place, as [`Validator::factor`] places a cell. A code of no level is a problem
    /// of its own.
    fn distinct_levels<'a, A: Access<'a>>(&mut self, ty: &FieldType, v: A, path: &P) {
        let (declared, ordered) = ty.factor_parts().unwrap_or((None, false));
        let Ok(f) = v.factor(declared, ordered) else {
            return;
        };
        let codes_path = P::Raw(path, "/codes");
        let cell_base = match declared {
            Some(_) => path,
            None => &codes_path,
        };
        let mut seen = vec![false; f.levels.len()];
        f.codes.each_in(0, f.codes.len(), |i, c| {
            let Some(at) = usize::try_from(i64::from(c) - 1).ok() else {
                return;
            };
            if seen.get_mut(at).is_some_and(|s| std::mem::replace(s, true)) {
                self.report(
                    "not_unique",
                    &P::Arr(cell_base, i),
                    Problem::RepeatedValue,
                    Some(Shown::string(&f.levels[at])),
                    None,
                );
            }
        });
    }

    /// Checks the cells of a column of `n` rows; `false` where the column is
    /// not of the type's kind or has another length, so that its cells are not
    /// read.
    fn cells<'a, A: Access<'a>>(
        &mut self,
        ty: &FieldType,
        unique: bool,
        cells: A,
        n: u64,
        p: &P,
    ) -> bool {
        let (inner, optional) = ty.split_missing();
        // A column's attributes are those of a vector of its cells' type.
        if !self.bare(inner, cells, p) {
            return false;
        }
        let len = if inner.factor_parts().is_some() {
            match self.factor(inner, optional, true, cells, p) {
                Some(len) if len as u64 == n => {
                    if unique {
                        self.distinct_levels(inner, cells, p);
                    }
                    self.storage(inner, cells, len, p);
                    return true;
                }
                Some(len) => len,
                None => return false,
            }
        } else {
            // The column's type, option included: a host's vector of missing
            // values alone is a column of missing cells of any scalar type.
            match cells.vec(ty) {
                Ok(len) if len as u64 == n => {
                    self.note_held_changes(inner, cells, len, p);
                    self.sequence(inner, cells, len, p, optional, unique);
                    return true;
                }
                Ok(len) => len,
                Err(f) => {
                    self.form(f, p);
                    return false;
                }
            }
        };
        self.report(
            "column_length",
            p,
            Problem::Cells(n),
            Some(Shown::Length(len as u64)),
            None,
        );
        false
    }

    fn report_uncompiled(&mut self, index: usize) {
        self.error("rule_invalid", &P::Root(""), rule_invalid_sentence(index));
    }

    /// [`diagnosis`] of the rule `r`, whose values are withheld within a
    /// `sensitive` field, as are those that an error of the rule found
    /// ([`ValueError::rule_error`]).
    fn diagnosed(&self, r: &RuleDef, d: crate::rules::Diagnosis) -> Box<crate::rules::Diagnosis> {
        let mut d = diagnosis(r, d);
        if self.sensitive > 0 {
            d.withhold();
        }
        d
    }

    /// Pushes the `rule_error` of the rule `id` at position `index`
    /// ([`ValueError::rule_error`]).
    fn push_rule_error(
        &mut self,
        id: &Option<Name>,
        index: usize,
        path: &str,
        e: Box<crate::rules::EvalError>,
        diagnosis: Option<Box<crate::rules::Diagnosis>>,
    ) {
        self.push(ValueError::rule_error(
            id.clone(),
            index,
            path.to_string(),
            e,
            diagnosis,
        ));
    }

    /// Checks the members of the object `v` against `fields`, with `allowed`
    /// members beside them, and then its `rules` when the fields hold no
    /// error. `compiled` is the object compiled once where the lookup keeps
    /// it ([`TypeLookup::compiled`]): its rules, and the positions of its
    /// fields by name; the rule cache compiles the rules otherwise. The
    /// names of the members are read only when they are not the first
    /// fields in their order ([`Access::members_in_order`]).
    #[allow(clippy::too_many_arguments)]
    fn object<'a, A: Access<'a>>(
        &mut self,
        owner: &str,
        fields: &[FieldDef],
        rules: &[RuleDef],
        compiled: Option<&'l CompiledObject>,
        v: A,
        path: &P,
        allowed: &[&str],
    ) {
        // Out of declared order, the position among the members of each
        // field present.
        let mut entries: Option<Vec<Option<usize>>> = None;
        if !v.members_in_order(fields) {
            let index = crate::name_index::NameIndex::new(fields.len());
            let position = |k: &str| match compiled {
                Some(o) => o.position(k),
                None => index.find(k, |i| fields[i].name.as_str()).first(),
            };
            let members = v.members();
            let at = entries.insert(vec![None; fields.len()]);
            for (e, k) in members.iter().enumerate() {
                if let Some(p) = position(k) {
                    at[p].get_or_insert(e);
                }
            }
            for k in &members {
                if !allowed.contains(&k.as_ref()) && position(k).is_none() {
                    if self.options.drop_members {
                        self.change("members_dropped", &P::Key(path, k), Converted::Member);
                        continue;
                    }
                    let nearest = crate::name::nearest(k, fields.iter().map(|f| f.name.as_str()))
                        .map(str::to_string);
                    let names = if fields.len() <= crate::problem::LISTED_NAMES {
                        fields.iter().map(|f| f.name.to_string()).collect()
                    } else {
                        Vec::new()
                    };
                    self.report(
                        "unknown_field",
                        &P::Key(path, k),
                        Problem::UnknownField {
                            of: owner.to_string(),
                            names,
                        },
                        None,
                        nearest,
                    );
                }
            }
            // A typed literal holds the members in declared order, each
            // once: one pass in their order, with the furthest position
            // read so far and the positions read.
            if v.is_member_order_required() {
                let mut seen = vec![false; fields.len()];
                let mut furthest: Option<usize> = None;
                for k in &members {
                    let Some(p) = position(k) else { continue };
                    if std::mem::replace(&mut seen[p], true) {
                        self.report(
                            "member_repeated",
                            &P::Key(path, k),
                            Problem::RepeatedMember {
                                of: owner.to_string(),
                            },
                            None,
                            None,
                        );
                    } else if let Some(q) = furthest.filter(|&q| q > p) {
                        self.report(
                            "member_out_of_order",
                            &P::Key(path, k),
                            Problem::MemberOutOfOrder {
                                of: owner.to_string(),
                                after: fields[q].name.to_string(),
                            },
                            None,
                            None,
                        );
                    }
                    furthest = Some(furthest.map_or(p, |q| q.max(p)));
                }
            }
        }
        // A mask applies to its own object alone, and only with the compiled
        // type: the faults of the defaults and the fields that each rule
        // reads.
        let (given, changed) = match self.mask.take().filter(|_| compiled.is_some()) {
            Some(Mask::Given(g)) => (Some(g), None),
            Some(Mask::Changed(c)) => (None, Some(c)),
            None => (None, None),
        };
        let is_changed = |c: &[bool], p: usize| c.get(p).copied().unwrap_or(true);
        // The fields taken by default, by position, made at the first.
        let mut by_default: Option<Vec<bool>> = None;
        let before = self.count;
        for (index, f) in fields.iter().enumerate() {
            if changed.is_some_and(|c| !is_changed(c, index)) {
                continue;
            }
            let option = f.ty.nullable().is_some();
            let may_default = !f.is_required();
            if may_default && given.is_some_and(|g| !g.get(index).copied().unwrap_or(true)) {
                if let Some(o) = compiled {
                    self.replay(o.default_faults(index), path);
                }
                by_default.get_or_insert_with(|| vec![false; fields.len()])[index] = true;
                continue;
            }
            let x = match &entries {
                None => v.member_at(index, f.name.as_str()),
                Some(at) => match at[index] {
                    Some(e) => v.member_at_entry(e, f.name.as_str()),
                    None => v.member(f.name.as_str()),
                },
            };
            if x.is_omitted() {
                if !may_default {
                    self.report(
                        "missing_field",
                        &P::Key(path, f.name.as_str()),
                        Problem::Required {
                            na: option || f.ty.admits_missing(),
                        },
                        None,
                        None,
                    );
                } else if let Some(o) = compiled {
                    self.replay(o.default_faults(index), path);
                    by_default.get_or_insert_with(|| vec![false; fields.len()])[index] = true;
                }
            } else if x.is_absent() && !takes_null(x, &f.ty) {
                // A host's null is a value, which a field of a type other
                // than an option lacks; the member is omitted to take a
                // default, as in a document of a call.
                let suggestion = f.default.is_some().then(|| {
                    crate::diagnostic::Suggestion::words(format!(
                        "omit `{}` to take its default",
                        f.name
                    ))
                });
                self.absent(&f.ty, &P::Key(path, f.name.as_str()), suggestion);
            } else {
                self.sensitive += u32::from(f.sensitive);
                self.table_rows = compiled.and_then(|o| o.table_rows(index));
                let p = P::Key(path, f.name.as_str());
                let outer = std::mem::replace(&mut self.in_field, true);
                self.value(&f.ty, x, &p.within(f.sensitive));
                self.in_field = outer;
                self.table_rows = None;
                self.sensitive -= u32::from(f.sensitive);
            }
        }
        if self.count > before {
            return;
        }
        for (ri, r) in rules.iter().enumerate() {
            // A change runs the rules that read a field changed.
            if let (Some(c), Some(o)) = (changed, compiled)
                && !o.reads(ri).iter().any(|p| is_changed(c, *p as usize))
            {
                continue;
            }
            let compiled_here;
            let rule: &CompiledRule = match compiled {
                Some(c) => match c.rules.get(ri).and_then(Option::as_deref) {
                    Some(x) => {
                        // A rule that reads no field that the value holds
                        // reports the outcome over the defaults that the
                        // compile found.
                        let held = |p: &u32| !by_default.as_ref().is_some_and(|d| d[*p as usize]);
                        if !c.reads(ri).iter().any(held)
                            && let Some(found) = c.over_defaults(ri)
                        {
                            self.replay(found, path);
                            continue;
                        }
                        x
                    }
                    None => {
                        self.report_uncompiled(ri);
                        continue;
                    }
                },
                None => match CompiledRule::compile(r, fields, self.lookup) {
                    Ok(x) => {
                        compiled_here = x;
                        &compiled_here
                    }
                    Err(_) => {
                        self.report_uncompiled(ri);
                        continue;
                    }
                },
            };
            self.rule(ri, r, rule, v, fields, path);
        }
    }

    /// Checks the rule `rule`, the compiled form of `r` at position `ri`,
    /// against the object `v` at `path`, whose fields are `fields`.
    fn rule<'a, A: Access<'a>>(
        &mut self,
        ri: usize,
        r: &RuleDef,
        rule: &CompiledRule,
        v: A,
        fields: &[FieldDef],
        path: &P,
    ) {
        match rule.check_access(v, fields, self.lookup) {
            Ok(Outcome::Holds) => {}
            Ok(Outcome::Violated { paths, total }) => {
                self.tally_unlisted(total - paths.len() as u64);
                let mut reads_sensitive = false;
                for (k, p) in paths.into_iter().enumerate() {
                    if !self.tally(path.element_with(&p)) {
                        continue;
                    }
                    let d = (k < DIAGNOSED).then(|| {
                        self.diagnosed(r, rule.diagnose_access(v, fields, self.lookup, &p))
                    });
                    reads_sensitive |= d.as_ref().is_some_and(|d| d.reads_sensitive);
                    let segments = path.below(p, reads_sensitive);
                    self.errors
                        .push(violation(&rule.id, &rule.description, ri, segments, d));
                }
            }
            Err(e) => {
                let d = self.diagnosed(r, rule.diagnose_access(v, fields, self.lookup, &[]));
                self.push_rule_error(&rule.id, ri, &path.render(), e, Some(d));
            }
        }
    }

    /// Reports the problems `found` at the compile of a type, relative to
    /// its object, for the object at `path`: their segments and paths begin
    /// with the object's, a message that names the path is written again for
    /// it, and a value found is withheld within a `sensitive` field.
    fn replay(&mut self, found: &[ValueError], path: &P) {
        if found.is_empty() {
            return;
        }
        let prefix = path.segments();
        for e in found {
            let mut e = e.clone();
            let withheld = self.sensitive > 0;
            if withheld {
                e.withhold();
            }
            if !prefix.is_empty() {
                e.segments = path.below(e.segments, false);
                e.path = if path.end().1.is_some() {
                    path.render()
                } else {
                    path.render() + &e.path
                };
            }
            if (withheld || !prefix.is_empty())
                && let Some(text) = e.sentence(&crate::problem::Neutral)
            {
                e.message = text;
            }
            self.push(e);
        }
    }

    /// `declaration_changed` at the table, or the matrix where `matrix`, of
    /// the struct `s`, named `of`, that a field which is not sensitive holds as
    /// an object of the host, where a field of `s` is sensitive: `of` was
    /// declared again after the type of the field, whose declaration the
    /// registry refuses otherwise (`field_table_sensitive`,
    /// `field_matrix_sensitive`).
    fn unmarked(&mut self, s: &crate::ir::StructDef, of: &QualifiedName, matrix: bool, path: &P) {
        if !self.in_field || self.sensitive > 0 {
            return;
        }
        let Some(column) = s.fields.iter().find(|f| f.sensitive) else {
            return;
        };
        let Some(field) = path.field() else { return };
        let (noun, stored) = if matrix {
            ("matrix", "matrix")
        } else {
            ("table", "data frame")
        };
        let fact = format!(
            "`{field}` stores a {noun} of `{of}`, whose field `{}` is sensitive since `{of}` was declared again, and a {stored} prints every value",
            column.name
        );
        let repair = format!(
            "declare the type that has the field `{field}` again, with the whole field `{field}` sensitive"
        );
        self.report_with(
            "declaration_changed",
            path,
            Problem::Text(fact),
            None,
            None,
            Some(crate::diagnostic::Suggestion::words(repair)),
        );
    }

    fn named_type<'a, A: Access<'a>>(
        &mut self,
        name: &QualifiedName,
        v: A,
        path: &P,
        envelope: &[&str],
    ) {
        let lookup = self.lookup;
        match lookup.find(name) {
            None => self.unknown_type(name, path),
            Some(TypeDef::Struct(_)) if lookup.is_stale(name) => {
                let (fact, repair) = stale_clause(name, lookup);
                self.report_with(
                    "type_stale",
                    path,
                    Problem::Text(fact),
                    None,
                    None,
                    Some(repair),
                );
            }
            Some(TypeDef::Struct(s)) => match v.record(name) {
                Ok(()) => match lookup.compiled(name).and_then(|c| c.object(0)) {
                    Some(o) => {
                        self.object(&o.owner, &s.fields, &s.rules, Some(o), v, path, envelope)
                    }
                    None => self.object(
                        &name.to_string(),
                        &s.fields,
                        &s.rules,
                        None,
                        v,
                        path,
                        envelope,
                    ),
                },
                Err(f) => self.form(f, path),
            },
            Some(TypeDef::Table(t)) => match v.record(name) {
                Ok(()) => {
                    let rows = lookup.compiled(name).map(|c| c.row_rules());
                    self.named_table(t, rows, v, path)
                }
                Err(f) => self.form(f, path),
            },
            Some(TypeDef::Enum(e)) => {
                let unit_only = e
                    .variants
                    .iter()
                    .all(|x| matches!(x.kind, VariantKind::Unit));
                let variant = match v.variant(name, e) {
                    Ok(s) => s,
                    Err(f) => return self.form(f, path),
                };
                let tag = e.tag.as_str();
                let Some((at, def)) = e
                    .variants
                    .iter()
                    .enumerate()
                    .find(|(_, x)| x.name.as_str() == variant)
                else {
                    // The subject is the enum value; the path reaches its tag.
                    let tag_suffix = format!("/{}", esc(tag));
                    let at = if unit_only {
                        *path
                    } else {
                        P::Raw(path, &tag_suffix)
                    };
                    let names: Vec<&str> = e.variants.iter().map(|x| x.name.as_str()).collect();
                    let nearest =
                        crate::name::nearest(&variant, names.iter().copied()).map(str::to_string);
                    let (variants, total) = listed_values(&names);
                    let variants = variants
                        .into_iter()
                        .map(|v| Lit::Str(v.to_string()))
                        .collect();
                    return self.report(
                        "unknown_variant",
                        &at,
                        Problem::Variant {
                            of: name.to_string(),
                            variants,
                            total,
                        },
                        Some(Shown::string(&variant)),
                        nearest,
                    );
                };
                let mut allowed: Vec<&str> = envelope.to_vec();
                allowed.push(tag);
                let compiled = lookup.compiled(name).and_then(|c| c.object(at));
                let owner: Cow<'_, str> = match compiled {
                    Some(o) => Cow::Borrowed(&o.owner),
                    None => Cow::Owned(format!("{name}@{variant}")),
                };
                if unit_only {
                    // The object form inside `dyn()` holds the type member
                    // and the tag only, and a call of a variant gives no field.
                    if !envelope.is_empty() || self.mask.is_some() {
                        self.object(&owner, &[], &[], compiled, v, path, &allowed);
                    }
                    return;
                }
                match def.content(lookup) {
                    Ok(held) => {
                        let (fields, rules) = (held.fields, held.rules);
                        self.object(&owner, fields, rules, compiled, v, path, &allowed)
                    }
                    Err(of) => self.unknown_type(of, path),
                }
            }
        }
    }

    fn dynamic<'a, A: Access<'a>>(&mut self, tr: &QualifiedName, v: A, path: &P) {
        match v.implementor(tr, self.lookup) {
            Ok((ty, _)) if self.lookup.find(&ty).is_none() => self.unknown_type(&ty, path),
            Ok((ty, _)) if self.lookup.implements(tr, &ty).is_none() => {
                self.not_implementor(
                    tr,
                    crate::diagnostic::facts::value_words(&ty.to_string()),
                    path,
                );
            }
            // The type member names the type; the rest is the type's value.
            Ok((ty, member)) => match &member {
                Some(m) => self.named_type(&ty, v, path, &[m.as_str()]),
                None => self.named_type(&ty, v, path, &[]),
            },
            Err(Unnamed::Unknown(e)) => {
                self.report("unknown_type", path, Problem::UnnamedType(e), None, None)
            }
            Err(Unnamed::NotValue(found)) => self.not_implementor(tr, found, path),
        }
    }

    fn not_implementor(&mut self, tr: &QualifiedName, found: String, path: &P) {
        self.report(
            "not_implementor",
            path,
            Problem::Implementor(tr.clone()),
            Some(Shown::Kind(found)),
            None,
        );
    }

    fn not_subtype(&mut self, of: &QualifiedName, found: String, path: &P) {
        self.report(
            "not_subtype",
            path,
            Problem::SubtypeOf(of.clone()),
            Some(Shown::Kind(found)),
            None,
        );
    }

    /// Checks a value of `subtype(of)` for the struct `of`: the type the value
    /// names is a subtype of `of`, and the value is valid as that
    /// type.
    fn subtype<'a, A: Access<'a>>(&mut self, of: &QualifiedName, v: A, path: &P) {
        match v.value_type_name() {
            Ok((ty, member)) if self.lookup.is_subtype(&ty, of) => match &member {
                Some(m) => self.named_type(&ty, v, path, &[m.as_str()]),
                None => self.named_type(&ty, v, path, &[]),
            },
            Ok((ty, _)) if self.lookup.find(&ty).is_none() => self.unknown_type(&ty, path),
            Ok((ty, _)) => self.not_subtype(
                of,
                crate::diagnostic::facts::value_words(&ty.to_string()),
                path,
            ),
            Err(Unnamed::Unknown(e)) => {
                self.report("unknown_type", path, Problem::UnnamedType(e), None, None)
            }
            Err(Unnamed::NotValue(found)) => self.not_subtype(of, found, path),
        }
    }
}

/// What a check of a column found.
#[derive(Debug, Clone, Default)]
pub struct ColumnCheck {
    /// The first problems, at most as many as asked for, whose paths are the
    /// column's name and the row.
    pub errors: Vec<ValueError>,
    /// The number of rows with a problem.
    pub rows: u64,
    /// The column is of the type's kind and length, so that its cells were
    /// read.
    pub read: bool,
    /// The changes of the column's stored form.
    pub changes: Vec<Change>,
}

/// Checks the cells of the column `name` of a table of `rows` rows against its
/// type, and lists at most `limit` problems; under [`Options::sensitive`], each
/// withholds the cell found.
#[allow(clippy::too_many_arguments)]
pub fn check_column<'a, A: Access<'a>>(
    name: &str,
    ty: &FieldType,
    unique: bool,
    cells: A,
    rows: u64,
    lookup: &dyn TypeLookup,
    cache: &mut RuleCache,
    limit: usize,
    options: Options,
) -> ColumnCheck {
    let mut v = Validator::new(lookup, cache, options);
    v.limit = limit;
    let (root, sensitive) = (P::Root(""), options.sensitive);
    let path = P::Col(&root, name);
    let read = v.cells(ty, unique, cells, rows, &path.within(sensitive));
    ColumnCheck {
        rows: v.elements,
        read,
        errors: v.errors,
        changes: v.changes,
    }
}

/// Whether the stored column type `st` states only what the column's vector
/// `cells` states: a factor of the vector's levels and ordered flag, a
/// date-time of the vector's zone, or an open factor or date-time.
fn is_implied_by_vector<'a, A: Access<'a>>(st: &FieldType, cells: A) -> bool {
    let (inner, missing) = st.split_missing();
    // A column that admits no missing cell states a constraint.
    if !missing {
        return false;
    }
    match inner {
        FieldType::FactorOpen { .. } | FieldType::PosixctOpen { .. } => true,
        FieldType::Factor {
            levels, ordered, ..
        } => cells.factor(None, *ordered).is_ok_and(|f| {
            f.levels.len() == levels.len()
                && f.levels
                    .iter()
                    .zip(levels.iter())
                    .all(|(a, b)| a.as_ref() == b.as_ref())
        }),
        FieldType::Posixct {
            zone,
            round_to_microsecond: false,
        } => {
            cells.datetime_zone().map(|z| z.name().map(str::to_string))
                == Some(zone.as_ref().map(|z| z.to_string()))
        }
        _ => false,
    }
}

/// The problems of the rows of `table`, a valid value of the table type of
/// `columns` and `rules`, against `own`, given as its own rules in place of
/// those it has: the rules as a set, each compiled against the table's
/// columns with their effective types, and each row. The cells are not
/// checked against their types, which the table satisfies. An empty vector
/// means that every row satisfies `own`.
pub fn check_own_rules<'a, A: Access<'a>, C: crate::ir::Column>(
    table: A,
    columns: &[C],
    rules: &[RuleDef],
    own: &[RuleDef],
    lookup: &dyn TypeLookup,
    cache: &mut RuleCache,
) -> Vec<ValueError> {
    let mut v = Validator::new(lookup, cache, Options::default());
    let path = P::Root("");
    let read = table
        .table(columns, true)
        .and_then(|t| Ok((table.table_metadata(columns, &t)?, t)));
    match read {
        Ok((meta, t)) => {
            let scope = crate::rules::Held::new(columns, table, &t, &meta);
            v.own_rules(own, rules, &scope, table, t.rows, &path, false);
        }
        Err(f) => v.form(f, &path),
    }
    v.finish()
}

/// Validates a value in any host form against a field type, as a field's
/// default is checked; an absent value is valid for `option()` only.
pub fn validate_field_access<'a, A: Access<'a>>(
    value: A,
    ty: &FieldType,
    lookup: &dyn TypeLookup,
    cache: &mut RuleCache,
) -> Vec<ValueError> {
    check_field_access(value, ty, lookup, cache, Options::default()).errors
}

/// The problem of a value of the type `ty`, given whole to a function that
/// builds a new value from it or validates it, whose host form carries the
/// attributes or the bits `found` beyond those of R8's values
/// (`unknown_attributes`, [`Problem::ValueAttributes`]) at the value's root.
pub fn value_attributes_error(
    found: crate::access::HostAttributes,
    ty: crate::name::QualifiedName,
) -> ValueError {
    let problem = Problem::ValueAttributes { found, ty };
    let message = problem.sentence(&[], None, None, None, &crate::problem::Neutral);
    ValueError {
        code: "unknown_attributes",
        message,
        problem: Some(problem),
        ..ValueError::default()
    }
}

/// The removal of the attributes and the bits `found` from a value given
/// whole, at its root, which a function of conversion makes under
/// [`Options::remove_attributes`] (`attributes_removed`).
pub fn value_attributes_removed(found: crate::access::HostAttributes) -> Change {
    Change {
        code: "attributes_removed",
        path: String::new(),
        segments: Vec::new(),
        converted: Converted::Attributes {
            attributes: found.attributes,
        },
    }
}

/// Validates a value in any host form against the named type and returns
/// every error; an empty vector means the value is valid.
pub fn validate_access<'a, A: Access<'a>>(
    value: A,
    ty: &QualifiedName,
    lookup: &dyn TypeLookup,
    cache: &mut RuleCache,
) -> Vec<ValueError> {
    check_access(value, ty, lookup, cache, Options::default()).errors
}

/// [`validate_field_access`] under `options`, with the changes of the value's
/// stored form.
pub fn check_field_access<'a, A: Access<'a>>(
    value: A,
    ty: &FieldType,
    lookup: &dyn TypeLookup,
    cache: &mut RuleCache,
    options: Options,
) -> Checked {
    let mut v = Validator::new(lookup, cache, options);
    v.value(ty, value, &P::Root("").within(options.sensitive));
    v.into_checked()
}

/// `(value, name, ty) -> Checked`: [`check_field_access`] of the value of the
/// argument `name` of a call, whose problems and changes are at the paths
/// below `/name`, under `options`.
pub fn check_argument_access<'a, A: Access<'a>>(
    value: A,
    name: &str,
    ty: &FieldType,
    lookup: &dyn TypeLookup,
    cache: &mut RuleCache,
    options: Options,
) -> Checked {
    let mut v = Validator::new(lookup, cache, options);
    let root = P::Root("");
    let path = P::Key(&root, name);
    v.value(ty, value, &path.within(options.sensitive));
    v.into_checked()
}

/// A value of a table type whose columns, closedness, and rules the host
/// gives, such as the draft of a write to a value of a named table type,
/// under `options`: its columns and rows as [`check_field_access`] checks a
/// table field's, then the table's own rules, which its metadata holds, after
/// `rules`, as for a value of the named type. A table field's value holds no
/// own rules; this entry checks a table value that does.
pub fn check_table_access<'a, A: Access<'a>, C: crate::ir::Column>(
    value: A,
    columns: &[C],
    open: bool,
    rules: &[RuleDef],
    lookup: &dyn TypeLookup,
    cache: &mut RuleCache,
    options: Options,
) -> Checked {
    let mut v = Validator::new(lookup, cache, options);
    let path = P::Root("");
    let path = path.within(options.sensitive);
    v.table(columns, open, rules, None, value, &path);
    v.into_checked()
}

/// [`validate_access`] under `options`, with the changes of the value's
/// stored form.
pub fn check_access<'a, A: Access<'a>>(
    value: A,
    ty: &QualifiedName,
    lookup: &dyn TypeLookup,
    cache: &mut RuleCache,
    options: Options,
) -> Checked {
    let mut v = Validator::new(lookup, cache, options);
    v.root(ty, value, &P::Root("").within(options.sensitive), &[]);
    v.into_checked()
}

/// [`check_access`] of a value under construction of the struct or the
/// variant `ty`, whose call gives the fields marked in `given`, by position.
/// A field with a default or of an option outside `given` holds its
/// declared default, or the option's missing value, and is not read: the
/// faults of its default that the compile of the type found are reported in
/// its place. A rule that reads no field of `given` reports the outcome over
/// the defaults that the compile found; a rule that reads a field of `given`
/// reads the others through the value, so the host fills their defaults in
/// before the check ([`CompiledObject::reads`]). A required field is read
/// whatever `given` holds. Where the lookup keeps no compiled type
/// ([`TypeLookup::compiled`]), every field is read.
pub fn check_construction<'a, A: Access<'a>>(
    value: A,
    ty: &QualifiedName,
    given: &[bool],
    lookup: &dyn TypeLookup,
    cache: &mut RuleCache,
    options: Options,
) -> Checked {
    let mut v = Validator::new(lookup, cache, options);
    v.mask = Some(Mask::Given(given));
    v.root(ty, value, &P::Root("").within(options.sensitive), &[]);
    v.into_checked()
}

/// [`check_access`] of a change of a value of the struct or the variant
/// `ty`: `value` is the new value, whose fields marked in `changed`, by
/// position, are new and whose other fields are those of a value valid in the
/// same state of the lookup; a host whose value was made under another
/// declaration checks the whole value ([`check_access`]). The
/// fields of `changed` are checked, with paths from the value's root and a
/// value found within a `sensitive` field withheld, and the rules that read
/// any of them run over the new value ([`CompiledObject::reads`]); the other
/// fields are read only by those rules. A field of `changed` that `value`
/// omits is checked as a construction checks it: a required field is
/// missing, and a field with a default takes the faults of its default. Where
/// the lookup keeps no compiled type ([`TypeLookup::compiled`]), every field
/// is read and every rule runs.
pub fn check_change<'a, A: Access<'a>>(
    value: A,
    ty: &QualifiedName,
    changed: &[bool],
    lookup: &dyn TypeLookup,
    cache: &mut RuleCache,
    options: Options,
) -> Checked {
    let mut v = Validator::new(lookup, cache, options);
    v.mask = Some(Mask::Changed(changed));
    v.root(ty, value, &P::Root("").within(options.sensitive), &[]);
    v.into_checked()
}

/// What the compile of a type finds over its defaults ([`defaults_found`]).
pub(crate) struct DefaultsFound {
    /// For each field, the problems of its default.
    pub faults: Box<[Box<[ValueError]>]>,
    /// For each rule that reads only fields with a default or of
    /// an option, the problems that it finds over the defaults; `None`
    /// for another rule.
    pub over: Box<[Option<Box<[ValueError]>>]>,
}

/// `(x, type) -> bool`: whether the null `x` stands for a value of a field of the type `ty`:
/// any null at an option, and the missing value at an atomic type that admits it. A host's
/// own null, such as Python's `None`, is absent and none of the second.
fn takes_null<'a, A: Access<'a>>(x: A, ty: &FieldType) -> bool {
    match ty {
        FieldType::Option { .. } => true,
        FieldType::AllowMissing { inner } => inner.is_scalar() && x.is_null_of(inner),
        _ => false,
    }
}

/// The faults of each default of `fields`, and the outcome of each rule of
/// `rules` that reads only fields with a default or of an option, over
/// the defaults: what the compile of a type finds for
/// [`CompiledObject`]. `compiled` holds the rules compiled, and `reads` the
/// positions of the fields that each reads. The checks read `lookup`, which
/// keeps no compiled type, so that a compile forces no other type's.
pub(crate) fn defaults_found(
    fields: &[FieldDef],
    rules: &[RuleDef],
    compiled: &[Option<Arc<CompiledRule>>],
    reads: &[Box<[u32]>],
    lookup: &dyn TypeLookup,
) -> DefaultsFound {
    let mut cache = RuleCache::new();
    let faults = fields
        .iter()
        .map(|f| match &f.default {
            None => Box::default(),
            Some(d) => {
                let mut v = Validator::new(lookup, &mut cache, Options::default());
                v.sensitive = u32::from(f.sensitive);
                // The value of the type is the first level.
                v.nesting = 1;
                let root = P::Root("");
                let path = P::Key(&root, f.name.as_str());
                let d = crate::ir::LiteralRef::new(d);
                v.value(&f.ty, d, &path.within(f.sensitive));
                v.errors.into_boxed_slice()
            }
        })
        .collect();
    let may_default = |p: &u32| !fields[*p as usize].is_required();
    // The defaults as one record, each filled at every depth, in declared
    // order; a field without a default that a value may omit holds its null,
    // and a required field is omitted.
    let record = crate::ir::Literal::Record(
        fields
            .iter()
            .filter_map(|f| {
                let mut l = match &f.default {
                    Some(d) => (**d).clone(),
                    None if f.is_required() => return None,
                    None => f.ty.no_value(),
                };
                l.fill_defaults(&f.ty, lookup);
                Some((Box::from(f.name.as_str()), l))
            })
            .collect(),
    );
    let view = crate::ir::LiteralRef::new(&record);
    let over = rules
        .iter()
        .enumerate()
        .map(|(ri, r)| {
            let rule = compiled.get(ri)?.as_deref()?;
            if !reads[ri].iter().all(may_default) {
                return None;
            }
            let mut v = Validator::new(lookup, &mut cache, Options::default());
            v.rule(ri, r, rule, view, fields, &P::Root(""));
            Some(v.errors.into_boxed_slice())
        })
        .collect();
    DefaultsFound { faults, over }
}

/// Validates a document's value in any host form against the named type and
/// returns every error; the document envelope is accepted on the outermost
/// object.
pub(crate) fn validate_enveloped<'a, A: Access<'a>>(
    value: A,
    ty: &QualifiedName,
    lookup: &dyn TypeLookup,
    cache: &mut RuleCache,
) -> Vec<ValueError> {
    let mut v = Validator::new(lookup, cache, Options::default());
    v.root(ty, value, &P::Root(""), &ENVELOPE);
    v.finish()
}

/// The compiled form of the regular expression `pattern`, or `None` when it
/// does not compile, kept for the process: a pattern's compiled form depends
/// on its text alone, so every declaration check and validation that names
/// it shares one compilation.
pub fn compiled_pattern(pattern: &str) -> Option<Regex> {
    static PATTERNS: std::sync::OnceLock<std::sync::Mutex<HashMap<Box<str>, Option<Regex>>>> =
        std::sync::OnceLock::new();
    let m = PATTERNS.get_or_init(Default::default);
    let mut map = m.lock().unwrap_or_else(|e| e.into_inner());
    if let Some(r) = map.get(pattern) {
        return r.clone();
    }
    let r = Regex::new(pattern).ok();
    map.insert(pattern.into(), r.clone());
    r
}

/// Whether a value of the named type `ty` can break a declaration that the
/// shape of its fields does not state: the type, or a type that its fields
/// reach, has rules, a bound, a set of values, a pattern, a length, unique
/// elements, declared levels, or a `subtype()` or `dyn()` field; or a number
/// whose storage holds a value that the type refuses: R's missing value,
/// unless the field or the element is optional; a vector, a
/// matrix, or an array of logicals holds R's missing value too. A host
/// validates a value of such a type that code it does not check made, such
/// as a value built in Rust; a value of any other type is valid when its
/// fields have their types. One missing logical, a missing string, a date or a
/// date-time that is not a finite number, and a code outside the levels of an
/// open factor are outside the check: Rust's `bool` and `String` hold no
/// missing value, and the other types reach a field from C code alone.
pub fn constrains(ty: &QualifiedName, lookup: &dyn TypeLookup) -> bool {
    fn field_type(
        ft: &FieldType,
        lookup: &dyn TypeLookup,
        seen: &mut HashSet<QualifiedName>,
    ) -> bool {
        // A vector of logicals holds R's missing value.
        let item = |e: &FieldType, seen: &mut HashSet<QualifiedName>| {
            matches!(e, FieldType::Logical) || field_type(e, lookup, seen)
        };
        let bounded = |c: &DoubleType| c.lower.is_some() || c.upper.is_some() || c.values.is_some();
        match ft {
            // The storage of both holds R's missing value.
            FieldType::Integer(_) | FieldType::Double(_) => true,
            FieldType::Logical
            | FieldType::Raw
            | FieldType::Date
            | FieldType::PosixctOpen { .. }
            | FieldType::CivilDatetime
            | FieldType::FactorOpen { .. }
            | FieldType::SemiStructured
            | FieldType::HostClass { .. } => false,
            // A stated or an unset zone constrains a date-time; levels
            // constrain a factor.
            FieldType::Posixct { .. } | FieldType::Factor { .. } | FieldType::Position => true,
            // Each value is read against the format, the secondary files, and the entries.
            FieldType::File { .. } | FieldType::Directory { .. } => true,
            FieldType::Character(c) => c.pattern.is_some() || c.values.is_some(),
            FieldType::Matrix {
                element,
                nrow,
                ncol,
                ..
            } => nrow.is_some() || ncol.is_some() || item(element, seen),
            FieldType::Array { element, dim } => dim.is_some() || item(element, seen),
            FieldType::SparseMatrix {
                element,
                nrow,
                ncol,
                ..
            } => nrow.is_some() || ncol.is_some() || item(element, seen),
            FieldType::Vec {
                element,
                min_length,
                max_length,
                unique,
            } => min_length.is_some() || max_length.is_some() || *unique || item(element, seen),
            FieldType::Option { inner, .. } | FieldType::AllowMissing { inner, .. } => {
                match &**inner {
                    FieldType::Integer(c) => {
                        c.min.is_some() || c.max.is_some() || c.values.is_some()
                    }
                    FieldType::Double(c) => bounded(c),
                    inner => field_type(inner, lookup, seen),
                }
            }
            FieldType::BtreeMap { value, keys } | FieldType::IndexMap { value, keys } => {
                keys.pattern.is_some() || keys.values.is_some() || field_type(value, lookup, seen)
            }
            FieldType::Table { .. } | FieldType::TableOf { .. } | FieldType::MatrixOf { .. } => {
                true
            }
            FieldType::Dyn { .. } | FieldType::Subtype { .. } => true,
            FieldType::Named { name } => named_type(name, lookup, seen),
        }
    }
    fn fields(fs: &[FieldDef], lookup: &dyn TypeLookup, seen: &mut HashSet<QualifiedName>) -> bool {
        fs.iter().any(|f| field_type(&f.ty, lookup, seen))
    }
    fn named_type(
        q: &QualifiedName,
        lookup: &dyn TypeLookup,
        seen: &mut HashSet<QualifiedName>,
    ) -> bool {
        if !seen.insert(q.clone()) {
            return false;
        }
        match lookup.find(q) {
            None => true,
            Some(TypeDef::Struct(s)) => !s.rules.is_empty() || fields(&s.fields, lookup, seen),
            Some(TypeDef::Table(_)) => true,
            Some(TypeDef::Enum(e)) => e.variants.iter().any(|v| match &v.kind {
                VariantKind::Unit => false,
                VariantKind::Struct { fields: fs, rules } => {
                    !rules.is_empty() || fields(fs, lookup, seen)
                }
                VariantKind::Newtype { of } => named_type(of, lookup, seen),
            }),
        }
    }
    named_type(ty, lookup, &mut HashSet::new())
}

/// The sentence of `rule_invalid` for the rule at position `index`.
fn rule_invalid_sentence(index: usize) -> String {
    format!("rule {index} does not compile; check the declaration")
}

/// Whether the levels that both `declared` and `given` hold are in one order.
fn is_in_declared_order(declared: &[Box<str>], given: &[std::borrow::Cow<'_, str>]) -> bool {
    let at: HashMap<&str, usize> = declared
        .iter()
        .enumerate()
        .map(|(i, l)| (&**l, i))
        .collect();
    given.iter().filter_map(|l| at.get(l.as_ref())).is_sorted()
}

#[cfg(test)]
mod tests {
    use super::{BLOCK, RuleCache, doubles_ok, integers_ok};
    use crate::ir::{Bound, DoubleType, IntegerType};

    /// A host's refusal of a form before validation is a value's problem at
    /// its typed path, and an integer shown by its bits is worded alike in
    /// every syntax, its digits grouped.
    #[test]
    fn a_form_refused_by_a_host_is_a_problem_at_its_path() {
        use crate::problem::{Held, Neutral, Problem, RSyntax, Segment, Syntax};
        use crate::rules::Shown;
        let found = Shown::BitLength(16_610);
        let f = super::Form::problem(
            "out_of_range",
            Problem::IntegerRange {
                semi_structured: false,
            },
            Some(found.clone()),
        );
        let at = vec![Segment::Field("x".into()), Segment::Element(1, Held::Boxed)];
        let e = super::ValueError::of_form(f, at.clone());
        assert_eq!((e.code, e.path.as_str()), ("out_of_range", "/x/1"));
        assert_eq!(e.segments, at);
        assert!(
            e.message.contains("an integer of 16,610 bits"),
            "{}",
            e.message
        );
        let r = e.sentence(&RSyntax).unwrap_or_default();
        assert!(r.contains("an integer of 16,610 bits"), "{r}");
        assert_eq!(
            Neutral.shown(&found),
            found.neutral_phrase().unwrap_or_default()
        );
    }

    /// The levels that a factor of an earlier declaration states are compared
    /// with the declared ones by their order alone, among those that both hold:
    /// a value of an open factor made with `lo < hi` is refused where the type
    /// declares `hi < lo`.
    #[test]
    fn levels_of_an_earlier_declaration_keep_their_order() {
        use crate::ir::{Literal, LiteralRef};
        let levels = |ls: &[&str]| ls.iter().map(|&l| l.into()).collect::<Vec<Box<str>>>();
        let codes = |declared: &[&str], given: &[&str]| {
            let ty = crate::ir::FieldType::Factor {
                levels: levels(declared).into(),
                ordered: true,
            };
            let x = Literal::Factor {
                levels: levels(given).into(),
                codes: vec![1].into(),
            };
            let options = super::Options {
                earlier_levels: true,
                ..Default::default()
            };
            let checked = super::check_field_access(
                LiteralRef::Of(&x),
                &ty,
                &crate::rules::NoLookup,
                &mut RuleCache::default(),
                options,
            );
            let codes: Vec<_> = checked.errors.iter().map(|e| e.code).collect();
            codes
        };
        assert_eq!(codes(&["lo", "hi"], &["lo", "hi"]), [""; 0]);
        assert_eq!(codes(&["lo", "mid", "hi"], &["lo", "none", "hi"]), [""; 0]);
        assert_eq!(codes(&["hi", "lo"], &["lo", "hi"]), ["levels_order"]);
        assert_eq!(
            codes(&["hi", "mid", "lo"], &["lo", "none", "hi"]),
            ["levels_order"]
        );
    }

    /// The JSON form's tagged integer beyond R8's integers is refused below
    /// the value, at `/$integer`, without the suggestion of a double, which
    /// a host's integer at the node itself has.
    #[test]
    fn a_tagged_integer_out_of_range_has_no_suggestion() {
        let v = serde_json::json!({"$integer": 3_000_000_000_i64});
        let errors = crate::ir::json::test_support::validate_field(
            &v,
            &crate::ir::FieldType::SemiStructured,
            &crate::rules::NoLookup,
        );
        assert_eq!(errors.len(), 1);
        assert_eq!(
            (errors[0].code, errors[0].path.as_str()),
            ("out_of_range", "/$integer")
        );
        assert_eq!(
            errors[0].problem,
            Some(crate::problem::Problem::IntegerRange {
                semi_structured: false
            })
        );
        assert_eq!(errors[0].fix(&crate::problem::Neutral), None);
    }

    /// A rule that does not compile keeps its errors in the cache, which the
    /// next use of the rule over the same columns returns without compiling
    /// it again.
    #[test]
    fn the_cache_keeps_the_errors_of_a_rule_that_does_not_compile() {
        use serde_json::json;
        let def: crate::ir::TableDef = crate::ir::json::test_support::from_value(
            json!({
                "name": "T", "version": 1, "open": false,
                "columns": [{"name": "x", "type": {"kind": "double"}}],
                "rules": [{"invariant": {"<": [{"val": ["y"]}, 1]}}],
            }),
            &crate::rules::NoLookup,
        )
        .unwrap();
        let rule = &def.rules[0];
        let scope: &[crate::ir::ColumnDef] = &def.columns;
        let mut cache = RuleCache::new();
        let first = cache.get_or_compile_in(rule, &scope, &crate::rules::NoLookup);
        let Err(errors) = &first else {
            panic!("the rule names no column of the table")
        };
        assert_eq!(errors[0].code, "rule_field");
        let entry = cache.row_rules.values().next().expect("one entry");
        assert_eq!(entry.compiled.as_ref().err(), Some(errors));
        let again = cache.get_or_compile_in(rule, &scope, &crate::rules::NoLookup);
        assert_eq!(again.err().as_ref(), Some(errors));
    }

    /// A cache of the most rules that it holds is cleared before it takes
    /// another, and compiles a rule that it held again.
    #[test]
    fn the_cache_of_rules_has_a_limit() {
        use super::RULE_CACHE_LIMIT;
        let rule = crate::ir::RuleDef {
            id: None,
            invariant: crate::ir::Logic::Bool(true),
            when: None,
            description: None,
            inherited_from: None,
        };
        let rules = vec![rule; RULE_CACHE_LIMIT + 1];
        let columns: Vec<crate::ir::ColumnDef> = Vec::new();
        let scope: &[crate::ir::ColumnDef] = &columns;
        let mut cache = RuleCache::new();
        let mut get = |i: usize| {
            let r = cache.get_or_compile_in(&rules[i], &scope, &crate::rules::NoLookup);
            assert!(r.is_ok());
            cache.row_rules.len()
        };
        for i in 0..RULE_CACHE_LIMIT {
            assert_eq!(get(i), i + 1);
        }
        assert_eq!(get(0), RULE_CACHE_LIMIT);
        assert_eq!(get(RULE_CACHE_LIMIT), 1);
        assert_eq!(get(0), 2);
    }

    /// A list of errors holds the first `ERROR_LIMIT`, counts the others
    /// without building them, and closes with an `error_limit` item of the
    /// total and the number listed.
    #[test]
    fn an_error_list_holds_the_first_errors_and_counts_the_others() {
        use super::{ERROR_LIMIT, ErrorList, ValueError};
        let mut list = ErrorList::default();
        for _ in 0..ERROR_LIMIT + 20 {
            list.push(ValueError {
                code: "rule_violation",
                ..Default::default()
            });
        }
        let mut built = 0;
        list.push_with(|| {
            built += 1;
            ValueError::default()
        });
        list.tally_unlisted(1_000);
        let errors = list.into_errors();
        assert_eq!(built, 0);
        assert_eq!(errors.len(), ERROR_LIMIT + 1);
        assert_eq!(
            errors[ERROR_LIMIT].problem,
            Some(crate::problem::Problem::ErrorLimit {
                total: (ERROR_LIMIT + 1_021) as u64,
                listed: ERROR_LIMIT as u64
            })
        );
        assert_eq!(
            errors[ERROR_LIMIT].message,
            "The value has 1,121 problems; the first 100 are listed."
        );
        assert!(ErrorList::default().into_errors().is_empty());
    }

    /// The check of a rule outside a validation gives nothing for a rule that
    /// holds, the violation at the object's path for one that does not, and
    /// `rule_invalid` for a rule without a compiled form.
    #[test]
    fn an_error_list_checks_a_rule_over_an_object() {
        use super::ErrorList;
        use crate::access::JsonOf;
        use crate::rules::{CompiledRule, NoLookup};
        use crate::tree::TreeRef;
        use serde_json::{from_value, json};
        let double = json!({"kind": "double"});
        let doc = json!({"$ir": 1, "namespace": "p", "types": [
            {"kind": "struct", "name": "S", "version": 1,
             "fields": [{"name": "lo", "type": double}, {"name": "hi", "type": double}]}
        ]});
        let doc = crate::ir::IrDocument::from_json(&doc.to_string(), &NoLookup).unwrap();
        let crate::ir::TypeDef::Struct(def) = &doc.types[0] else {
            panic!("a struct");
        };
        let scope = &def.fields[..];
        let rule: crate::ir::RuleDef =
            from_value(json!({"invariant": {"<": [{"val": ["lo"]}, {"val": ["hi"]}]}})).unwrap();
        let compiled = CompiledRule::compile(&rule, scope, &NoLookup).unwrap();
        let problems = |x: serde_json::Value, compiled: Option<&CompiledRule>| {
            let read: crate::tree::Exact = from_value(x).expect("a tree");
            let view = JsonOf::of(TreeRef::new(&read.0));
            let mut list = ErrorList::default();
            list.check_rule((&rule, 2), compiled, view, scope, &NoLookup, "/arguments");
            list.into_errors()
        };
        let one = Some(&compiled);
        assert!(problems(json!({"lo": 1, "hi": 2}), one).is_empty());
        for (x, compiled, (code, index)) in [
            (json!({"lo": 2, "hi": 1}), one, ("rule_violation", Some(2))),
            (json!({"lo": 1, "hi": 2}), None, ("rule_invalid", None)),
        ] {
            let found = problems(x, compiled);
            let read: Vec<_> = (found.iter())
                .map(|e| (e.code, e.path.as_str(), e.rule_index))
                .collect();
            assert_eq!(read, [(code, "/arguments", index)]);
        }
    }

    /// A value with more errors than the limit lists the first
    /// `ERROR_LIMIT` and one `error_limit` entry, and the check of a column
    /// counts every element with an error, past the problems it lists.
    #[test]
    fn errors_past_the_limit_are_counted_and_not_listed() {
        use super::ERROR_LIMIT;
        use crate::ir::FieldType;
        let positive = FieldType::Double(DoubleType {
            lower: Some(Bound::inclusive(0.0)),
            ..Default::default()
        });
        let ty = FieldType::Vec {
            element: Box::new(positive.clone()),
            min_length: None,
            max_length: None,
            unique: false,
        };
        let n = ERROR_LIMIT * 3;
        let value = serde_json::Value::from(vec![-1.0; n]);
        let errors =
            crate::ir::json::test_support::validate_field(&value, &ty, &crate::rules::NoLookup);
        assert_eq!(errors.len(), ERROR_LIMIT + 1);
        let last = &errors[ERROR_LIMIT - 1];
        assert_eq!(last.path, format!("/{}", ERROR_LIMIT - 1));
        assert_eq!(
            last.message,
            format!("`/{}` must be at least 0; found -1.", ERROR_LIMIT - 1)
        );
        assert_eq!(errors[ERROR_LIMIT].code, "error_limit");
        let column = super::check_column(
            "x",
            &positive,
            false,
            crate::access::Json::new(&value),
            n as u64,
            &crate::rules::NoLookup,
            &mut RuleCache::new(),
            5,
            super::Options::default(),
        );
        assert_eq!(column.rows, n as u64);
        assert_eq!(column.errors.len(), 5);
    }

    const NA: f64 = f64::from_bits(crate::abi::NA_DOUBLE_BITS);

    /// A sequence of `BLOCK * 2 + 3` ones with `x` at `at`, so that blocks and
    /// the rest are both read.
    fn with(x: f64, at: usize) -> Vec<f64> {
        let mut v = vec![1.0; BLOCK * 2 + 3];
        v[at] = x;
        v
    }

    #[test]
    fn a_block_scan_of_doubles_agrees_with_each_item() {
        let finite = DoubleType {
            lower: Some(Bound::exclusive(f64::NEG_INFINITY)),
            upper: Some(Bound::exclusive(f64::INFINITY)),
            ..Default::default()
        };
        for at in [0, BLOCK - 1, BLOCK, BLOCK * 2 + 2] {
            assert!(doubles_ok(&finite, false, &with(2.0, at)));
            assert!(!doubles_ok(&finite, false, &with(f64::INFINITY, at)));
            assert!(!doubles_ok(&finite, false, &with(f64::NAN, at)));
            assert!(!doubles_ok(&finite, false, &with(NA, at)));
            assert!(doubles_ok(&finite, true, &with(NA, at)));
            assert!(!doubles_ok(&finite, true, &with(f64::NAN, at)));
            assert!(!doubles_ok(&finite, true, &with(f64::INFINITY, at)));
        }
        let open = DoubleType::default();
        assert!(doubles_ok(&open, false, &with(f64::NEG_INFINITY, BLOCK)));
        for optional in [false, true] {
            assert!(doubles_ok(&open, optional, &with(f64::NAN, BLOCK)));
            assert_eq!(doubles_ok(&open, optional, &with(NA, BLOCK)), optional);
        }
        let above_zero = DoubleType {
            lower: Some(Bound::exclusive(0.0)),
            upper: Some(Bound::inclusive(1.0)),
            ..Default::default()
        };
        assert!(!doubles_ok(&above_zero, false, &with(0.0, BLOCK + 1)));
        assert!(doubles_ok(
            &above_zero,
            false,
            &with(0.0f64.next_up(), BLOCK + 1)
        ));
        assert!(!doubles_ok(&above_zero, false, &with(1.0f64.next_up(), 3)));
    }

    #[test]
    fn a_block_scan_of_integers_agrees_with_each_item() {
        let mut v = vec![5i32; BLOCK * 2 + 3];
        let any = IntegerType::default();
        assert!(integers_ok(&any, false, &v));
        v[BLOCK] = i32::MIN;
        assert!(!integers_ok(&any, false, &v));
        assert!(integers_ok(&any, true, &v));
        let between = IntegerType {
            min: Some(1),
            max: Some(9),
            ..Default::default()
        };
        v[BLOCK] = 9;
        assert!(integers_ok(&between, false, &v));
        v[BLOCK * 2 + 1] = 10;
        assert!(!integers_ok(&between, false, &v));
    }
}

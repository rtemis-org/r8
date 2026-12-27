//! The rule dialect: R8's operators over the fields of a value or the rows of
//! a table. `parse` reads a rule from its text into the typed
//! [`Logic`](crate::ir::Logic), whose form in an IR document is JSONLogic's, an
//! object with one operator and the array of its operands.
//!
//! A rule states what must hold. [`CompiledRule::compile`] binds it
//! to the fields in scope, a struct's or a variant's, and [`RowRule::compile`]
//! to the columns of a table, whose rows it reads. Both report declaration
//! errors: an unknown operator or field, a type or unit mismatch, an unknown
//! variant, loose equality. [`CompiledRule::check_access`] evaluates a rule
//! over a value in any host form, and [`RowRule::failing`] one over the rows
//! of a table. A rule holds when its `when` condition is `false`, or when its
//! condition or its invariant is missing: an absent field, a missing cell, and
//! a comparison with `NaN` are missing, and so is an operator with a missing
//! operand, save an `and` with a false operand and an `or` with a true one.
//! `is_nothing()` tests an absent field, `is_missing()` a missing value or `NaN`, and
//! `is_nan()` `NaN` alone; none of them is missing. Each is refused where the
//! field's type gives its answer to another: `is_nothing()` of a field whose
//! missing value is `NA`, and `is_missing()` of a field of `optional()`.
//! [`RowRule::choose`] gives the rows where a rule is true.
//!
//! The operators are [`crate::ir::Operator`]'s, and R's spelling of each is
//! [`spelling::SPELLINGS`]'s; inside `all()` and `any()`, `.x` is the
//! element, and in a guarantee `.result` is the function's value. In a rule over rows, a name is the cell of the row, and the
//! whole column in an operand of `mean`, `sum`, `median`, `min`, `max`, `n`,
//! and `count`, which a rule that chooses rows takes, and a rule of a table's
//! declaration does not; `na_rm` around the operand of an aggregate leaves out
//! its missing cells. [`calc`] computes columns and summaries of groups, in
//! which `each` is a column of a selection that a call expands
//! ([`each`]).

mod aggregate_na;
pub mod calc;
mod changed;
mod compile;
pub mod correlation;
mod date_format;
mod declared;
mod diagnose;
pub mod each;
mod eval;
mod eval_error;
pub(crate) mod exact;
mod extremes;
pub mod fault;
mod guarantee;
mod kernel;
pub mod key_cells;
pub mod parallel;
pub(crate) mod parse;
pub(crate) mod parse_fault;
pub(crate) mod parsed;
pub mod read;
mod read_text;
mod rewrite;
mod rows;
mod rows_missing;
mod search;
pub(crate) mod session;
mod sought;
pub mod spelling;
mod sums;
pub mod template;
pub mod text;
mod ty;
mod zones;

use crate::access::{Access, absent_at};

pub use aggregate_na::{
    AggregateNa, AggregatesNa, Chosen, RowsNote, repeated as aggregate_na_repeated,
};
pub use rows_missing::{ChosenFor, MissingRows, RowsMissing, repeated as rows_missing_repeated};

pub(crate) use compile::declared_cell;
pub use compile::{Cell, RowScope, RuleError, mixed_items, operand_counts};
pub(crate) use declared::without_origin;
pub use declared::{Declared, id_in_list, rules_of};
pub use diagnose::{Diagnosis, Difference, SHOWN_CHARS, Shown};
pub use eval_error::{Condition, EvalError, Misplaced, Takes, Undefined};
pub use fault::{Among, ExprPlace, Fault, Part, Phrase, Shape};
use guarantee::Kept;
pub(crate) use guarantee::NotKept;
pub(crate) use guarantee::kept_parts;
pub use guarantee::{Guarantees, KeptPart, KeptValues};
pub(crate) use parallel::STATES;
pub use parse::parse;
pub use parse_fault::ParseFault;
pub use parsed::from_parsed;
pub use read::{INTEGER_MIN, READ_CODES, ReadFault, read};
pub use rows::{
    CallCause, Groups, NotChosen, OperandFault, RowError, RowRule, RowsNotEvaluated, TableNotRead,
    Tally, choose_rows, when_refusal,
};
pub(crate) use rows::{Held, KEPT};
pub use session::{NoSession, SessionValue, SessionValues};
pub use sought::sought_name;
pub(crate) use ty::dollar_type;
pub use ty::implementors;
pub use ty::{DocumentSet, ImplementorError, Ty, TypeLookup};

use compile::{Expr, Step, compile, compile_computed};
pub use eval::Scalar;
pub(crate) use eval::Statistics;
use eval::{Absent, Env, Val};

use crate::ir::{FieldDef, Resolve, RuleDef, StructDef};
use crate::name::Name;
use crate::problem::pointer_token;
use crate::validate::ValueError;

pub use rtemis_r8_parser::MAX_EXPRESSION_DEPTH;

/// Whether `l` nests at most [`MAX_EXPRESSION_DEPTH`] levels.
pub fn is_within_max_depth(l: &crate::ir::Logic) -> bool {
    is_within_depth(l, MAX_EXPRESSION_DEPTH)
}

/// Whether `l` nests at most `levels` levels.
pub(crate) fn is_within_depth(l: &crate::ir::Logic, levels: u32) -> bool {
    fn fits(l: &crate::ir::Logic, levels: u32) -> bool {
        use crate::ir::Logic;
        let Some(inner) = levels.checked_sub(1) else {
            return false;
        };
        match l {
            Logic::Array(a) | Logic::Call { args: a, .. } => a.iter().all(|x| fits(x, inner)),
            _ => true,
        }
    }
    fits(l, levels)
}

/// The fault of an expression deeper than [`MAX_EXPRESSION_DEPTH`], which r8's parser
/// and the compilers of filters and calculations raise as `too_deep`, with
/// the calls that take any count of operands in one level.
pub(crate) fn too_deep_fault() -> Fault {
    use fault::{Part, Shape, phrase};
    Fault::wrong(
        Shape::Form,
        "an expression",
        "must nest",
        phrase![
            "at most ",
            Part::Count(MAX_EXPRESSION_DEPTH as usize, "level", "levels")
        ],
    )
    .hint(phrase![
        "write a long chain as one call of any count of operands, ",
        Part::Token("and(a, b, c)"),
        ", ",
        Part::Token("or()"),
        ", ",
        Part::Token("add()"),
        ", or ",
        Part::Token("mul()"),
        ", and a chain of ",
        Part::Token("||"),
        " over one field as ",
        Part::Token("x in [1, 2, 3]")
    ])
}

/// A rule compiled against its scope.
#[derive(Debug, Clone)]
pub struct CompiledRule {
    /// The rule's ID, if it has one.
    pub id: Option<Name>,
    /// The rule's description, if it has one.
    pub description: Option<String>,
    invariant: Expr,
    when: Option<Expr>,
    /// The fields the invariant and the condition read, presence tests
    /// included: a change to any of them can change the outcome.
    reads: Box<[String]>,
}

/// The result of checking one rule against one value.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Outcome {
    /// The rule holds.
    Holds,
    /// The rule is violated.
    Violated {
        /// The paths of the violations, relative to the value checked: empty
        /// for the value itself, and for an invariant that is an `all()`, the
        /// path of each of the first
        /// [`ERROR_LIMIT`](crate::validate::ERROR_LIMIT) failing elements.
        paths: Vec<Vec<crate::problem::Segment>>,
        /// The number of violations: 1 for the value itself, the number of
        /// failing elements for an `all()`.
        total: u64,
    },
}

fn var_segments(steps: &[Step]) -> Option<Vec<crate::problem::Segment>> {
    use crate::problem::Segment;
    steps
        .iter()
        .map(|s| match s {
            Step::Field(k, _) => Some(Segment::Field(k.clone())),
            Step::Key(k) => Some(Segment::Key(k.clone(), None)),
            Step::Column(k) => Some(Segment::Column(k.clone())),
            // The position of a key in an ordered map is known at run time.
            Step::OrderedKey(_) => None,
        })
        .collect()
}

/// The path of the collection `e` from the root of the rule's value or, below
/// `.result`, from the function's value: its steps, and its segments; `None`
/// for a collection that an expression computes.
fn collection_path(e: &Expr) -> Option<(Vec<Step>, Vec<crate::problem::Segment>)> {
    let Expr::Var { root, steps } = e else {
        return None;
    };
    let steps = diagnose::rooted(*root, steps, None)?;
    let segments = var_segments(&steps)?;
    Some((steps, segments))
}

impl CompiledRule {
    /// Compiles a rule in the scope of `fields`. Error paths are relative to
    /// the rule (`/invariant/...`, `/when/...`).
    pub fn compile(
        rule: &RuleDef,
        fields: &[FieldDef],
        lookup: &dyn TypeLookup,
    ) -> Result<Self, Vec<RuleError>> {
        Self::compile_in(rule, fields, None, lookup)
    }

    /// Compiles `rule`, a guarantee where `guarantee` holds the type of the
    /// function's value and the kept parts of its guarantees, which the parts
    /// of this one join.
    fn compile_in(
        rule: &RuleDef,
        fields: &[FieldDef],
        mut guarantee: Option<(&crate::ir::FieldType, &mut Vec<KeptPart>)>,
        lookup: &dyn TypeLookup,
    ) -> Result<Self, Vec<RuleError>> {
        let mut errors = Vec::new();
        let mut expr = |logic: &crate::ir::Logic, role: fault::Phrase, at: &str| {
            let kept = guarantee.as_ref().map_or(0, |(_, kept)| kept.len());
            let of = guarantee.as_mut().map(|(t, kept)| (*t, &mut **kept));
            let compiled = compile(logic, fields, of, lookup, Some(role), ExprPlace::Rule);
            for k in (guarantee.iter_mut()).flat_map(|(_, all)| &mut all[kept..]) {
                k.path.insert_str(0, at);
            }
            compiled.map_err(|e| errors.extend(prefix(e, at))).ok()
        };
        let role = fault::phrase!["a rule's invariant"];
        let invariant = expr(&rule.invariant, role, "/invariant");
        let when = match &rule.when {
            Some(w) => expr(w, compile::when_condition(), "/when").map(Some),
            None => Some(None),
        };
        match (invariant, when) {
            (Some(invariant), Some(when)) if errors.is_empty() => {
                let mut read = reads(&rule.invariant);
                if let Some(w) = &rule.when {
                    for f in reads(w) {
                        if !read.contains(&f) {
                            read.push(f);
                        }
                    }
                }
                Ok(CompiledRule {
                    id: rule.id.clone(),
                    description: rule.description.clone(),
                    invariant,
                    when,
                    reads: read.into_boxed_slice(),
                })
            }
            _ => Err(errors),
        }
    }

    /// Whether the invariant or the condition reads the field `name`, as a
    /// value or as a presence test.
    pub fn reads_field(&self, name: &str) -> bool {
        self.reads.iter().any(|f| f == name)
    }

    /// Checks the rule against a value in any host form, whose fields are
    /// `scope`.
    pub fn check_access<'a, A: Access<'a>>(
        &self,
        value: A,
        scope: &[FieldDef],
        lookup: &dyn TypeLookup,
    ) -> Result<Outcome, Box<EvalError>> {
        let env = Env {
            data: value,
            scope,
            lookup,
            sets: &Default::default(),
            element: None,
            outer: None,
            exit: None,
            of_guarantee: false,
        };
        self.outcome(&env)
    }

    /// The outcome of the rule in `env`: a rule of a value whose condition or
    /// invariant is missing holds, and such a guarantee is violated.
    fn outcome<'a, A: Access<'a>>(&self, env: &Env<'_, A>) -> Result<Outcome, Box<EvalError>> {
        let whole = Outcome::Violated {
            paths: vec![Vec::new()],
            total: 1,
        };
        if let Some(w) = &self.when {
            match env.eval(w)? {
                Err(Absent) if env.of_guarantee => return Ok(whole),
                Err(Absent) => return Ok(Outcome::Holds),
                Ok(v) => {
                    if !eval::want_bool(&env.scalar(v)?, Condition::When)? {
                        return Ok(Outcome::Holds);
                    }
                }
            }
        }
        let holds = match env.eval(&self.invariant)? {
            Err(Absent) => !env.of_guarantee,
            Ok(v) => eval::want_bool(&env.scalar(v)?, Condition::Invariant)?,
        };
        if holds {
            return Ok(Outcome::Holds);
        }
        let (paths, total) = self.violation_paths(env)?;
        Ok(Outcome::Violated { paths, total })
    }

    /// The paths of the violations of a rule that does not hold, with their
    /// number: for an invariant that is an `all()` over the value's data or, in a
    /// guarantee, over the function's value, every element is evaluated, the paths
    /// of the first [`ERROR_LIMIT`](crate::validate::ERROR_LIMIT) failing elements
    /// are kept, and the others are counted; otherwise one empty path, the value
    /// itself. An element of a guarantee without an answer fails.
    fn violation_paths<'a, A: Access<'a>>(
        &self,
        env: &Env<'_, A>,
    ) -> Result<(Vec<Vec<crate::problem::Segment>>, u64), Box<EvalError>> {
        let Expr::Quantifier {
            all: true,
            collection,
            kind,
            condition,
        } = &self.invariant
        else {
            return Ok((vec![Vec::new()], 1));
        };
        let Some((_, base)) = collection_path(collection) else {
            return Ok((vec![Vec::new()], 1));
        };
        let Ok(c) = env.eval(collection)? else {
            return Ok((vec![Vec::new()], 1));
        };
        let mut failing = Vec::new();
        let mut total = 0u64;
        env.each_element(c, *kind, &mut |suffix, el| {
            let e = env.at(el);
            let holds = match e.eval(condition)? {
                Ok(v) => truth(&e, v)? != Some(false),
                Err(Absent) => env.unanswered_element(true).is_some(),
            };
            if !holds {
                total += 1;
                if failing.len() < crate::validate::ERROR_LIMIT {
                    let mut path = base.clone();
                    path.extend(suffix.segments());
                    failing.push(path);
                }
            }
            Ok(true)
        })?;
        Ok((failing, total))
    }
}

/// A logical result; a reference to a logical field is read in place.
fn truth<'a, A: Access<'a>>(
    env: &Env<'_, A>,
    v: Val<'_, A>,
) -> Result<Option<bool>, Box<EvalError>> {
    Ok(match env.scalar(v)? {
        Scalar::Bool(b) => Some(b),
        _ => None,
    })
}

/// A lookup that holds no type: the lookup of a reader whose input holds
/// every type it reaches, and of expressions over JSON alone.
pub struct NoLookup;

impl TypeLookup for NoLookup {
    fn find(&self, _name: &crate::name::QualifiedName) -> Option<&crate::ir::TypeDef> {
        None
    }
}

/// Checks a computed field's expression in the scope of `fields`; the
/// target's unit and numeric type constrain the result.
pub fn check_computed(
    logic: &crate::ir::Logic,
    fields: &[FieldDef],
    lookup: &dyn TypeLookup,
    target: &FieldDef,
) -> Result<(), Vec<RuleError>> {
    let ty = Ty::of(&target.ty, target.unit.as_deref());
    compile_computed(logic, fields, lookup, &ty).map(|_| ())
}

/// Why a computed field has no value: its expression does not compile, with
/// each fault, or its evaluation fails.
#[derive(Debug, Clone, PartialEq)]
#[non_exhaustive]
pub enum ComputedError {
    /// The expression does not compile in the scope of the fields.
    Compile(Vec<RuleError>),
    /// The evaluation fails.
    Eval(Box<EvalError>),
}

impl From<Box<EvalError>> for ComputedError {
    fn from(e: Box<EvalError>) -> ComputedError {
        ComputedError::Eval(e)
    }
}

/// Evaluates a computed field's expression over a value in any host form,
/// in the scope of `fields`. `Ok(None)` when the expression reads an absent
/// field. A value without a scalar reading, such as a map or a struct, of a
/// type other than the field's, is an error ([`EvalError::Computed`]). An error
/// withholds the values that it found where the expression reads a `sensitive`
/// field.
pub fn evaluate_computed_access<'a, A: Access<'a>>(
    logic: &crate::ir::Logic,
    fields: &[FieldDef],
    lookup: &dyn TypeLookup,
    target: &FieldDef,
    value: A,
) -> Result<Option<Computed<A>>, ComputedError> {
    let ty = Ty::of(&target.ty, target.unit.as_deref());
    let expr = compile_computed(logic, fields, lookup, &ty).map_err(ComputedError::Compile)?;
    let env = Env {
        data: value,
        scope: fields,
        lookup,
        sets: &Default::default(),
        element: None,
        outer: None,
        exit: None,
        of_guarantee: false,
    };
    let withheld = |mut e: Box<EvalError>| {
        if diagnose::reads_sensitive(&expr, None, fields, lookup) {
            e.withhold();
        }
        e
    };
    let declared = eval::unwrap_option(&target.ty);
    Ok(match env.eval(&expr).map_err(withheld)? {
        Err(Absent) => None,
        // A field of the computed field's type: the value itself.
        Ok(eval::Val::R(a, Some(ft))) if eval::unwrap_option(ft) == declared => {
            Some(Computed::Value(a))
        }
        Ok(v) => match env.scalar(v).map_err(withheld)? {
            Scalar::Other(t) => {
                return Err(ComputedError::Eval(Box::new(EvalError::Computed {
                    field: target.name.to_string(),
                    found: Shown::Kind(t.describe()),
                })));
            }
            s => Some(Computed::Scalar(s)),
        },
    })
}

/// The result of a computed field's expression.
pub enum Computed<A> {
    /// A field of the value, of the computed field's declared type: the
    /// host value, which the caller stores as it is.
    Value(A),
    /// A scalar, or an array from a vector or `levels()`.
    Scalar(Scalar),
}

/// Fills the absent computed fields of `value`, a value of the struct `def`:
/// each is evaluated once the computed fields that it reads are filled, in the
/// order of the declaration among those ready, and `store` puts its value into
/// the host's object and gives the view of the object that holds it, or `None`
/// for an object without a member of that name. A cycle among computed fields
/// is refused at the declaration (`computed_cycle`), so one is ready while any
/// is left. The problems, each at its field's path: `computed_absent` for an
/// expression that reads an absent field, and `computed_error` for one without
/// a value ([`ValueError::computed_error`]) and for an object without the
/// member. An error of `store` ends the call.
pub fn resolve_computed<'a, A: Access<'a>, E>(
    def: &StructDef,
    lookup: &dyn TypeLookup,
    mut value: A,
    mut store: impl FnMut(&FieldDef, Computed<A>) -> Result<Option<A>, E>,
) -> Result<Vec<ValueError>, E> {
    let mut pending: Vec<(&FieldDef, &crate::ir::Logic, Vec<String>)> = (def.fields.iter())
        .filter_map(|f| match &f.resolve {
            Some(Resolve::Computed { expr }) => Some((f, expr, reads(expr))),
            _ => None,
        })
        .filter(|(f, _, _)| absent_at(value.member(f.name.as_str()), &f.ty))
        .collect();
    let mut errors = Vec::new();
    while let Some(k) = pending.iter().position(|(_, _, reads)| {
        !(pending.iter()).any(|(f, _, _)| reads.iter().any(|r| r == f.name.as_str()))
    }) {
        let (f, expr, _) = pending.remove(k);
        let path = format!("/{}", pointer_token(f.name.as_str()));
        let without = |code, message| ValueError {
            code,
            path: path.clone(),
            message,
            ..Default::default()
        };
        match evaluate_computed_access(expr, &def.fields, lookup, f, value) {
            Ok(Some(x)) => match store(f, x)? {
                Some(filled) => value = filled,
                None => errors.push(without(
                    "computed_error",
                    format!("the fields list has no member `{}`", f.name),
                )),
            },
            Ok(None) => errors.push(without(
                "computed_absent",
                format!(
                    "computed field `{}` reads a field that is absent; resolve that field first",
                    f.name
                ),
            )),
            Err(e) => errors.extend(ValueError::computed_error(&path, e)),
        }
    }
    Ok(errors)
}

/// The fields or columns that the rule `rule` reads, by name: those of its
/// invariant, then those of its condition that the invariant does not read.
pub fn rule_reads(rule: &RuleDef) -> Vec<String> {
    let mut out = reads(&rule.invariant);
    if let Some(w) = &rule.when {
        for n in reads(w) {
            if !out.contains(&n) {
                out.push(n);
            }
        }
    }
    out
}

/// The rule `rule` with each field or column that it reads, among those that
/// [`rule_reads`] names, under the name that `to` gives it, and the others as
/// they are: the rule of a table after a rename, which holds on the same
/// cells. Its ID, its description, and its mark of inheritance are kept; a
/// description that names a renamed column names it as written. `None` where `to` renames
/// none of the names that it reads, so that a caller shares the rule.
pub fn rename(rule: &RuleDef, to: &dyn Fn(&str) -> Option<String>) -> Option<RuleDef> {
    if !rule_reads(rule).iter().any(|n| to(n).is_some()) {
        return None;
    }
    Some(RuleDef {
        invariant: renamed_logic(&rule.invariant, to, false),
        when: rule.when.as_ref().map(|w| renamed_logic(w, to, false)),
        ..rule.clone()
    })
}

/// Whether the path `p` reads a field or a column of the rule's scope, where
/// `in_condition` is whether `p` lies in the condition of an enclosing
/// `all()` or `any()`: every path but one whose first name is `.x` within
/// such a condition, where `.x` is the quantifier's element. Outside one, `.x`
/// is the column of that name, as the compiler binds it.
fn reads_scope(p: &crate::ir::FieldPath, in_condition: bool) -> bool {
    !(in_condition && p.starts_at_element())
}

/// Whether the operand `i` of `op` lies in the condition of a quantifier,
/// where `outer` is whether `op` does: the second operand of `all()` and
/// `any()`, and each operand of an operation inside such a condition.
fn in_condition(op: crate::ir::Operator, i: usize, outer: bool) -> bool {
    use crate::ir::Operator;
    outer || (matches!(op, Operator::All | Operator::Any) && i == 1)
}

/// The expression `logic` with each name that it reads as [`reads`] finds it
/// under the name that `to` gives it: the first name of each path that reads
/// the rule's scope.
fn renamed_logic(
    logic: &crate::ir::Logic,
    to: &dyn Fn(&str) -> Option<String>,
    in_quantifier: bool,
) -> crate::ir::Logic {
    use crate::ir::Logic;
    match logic {
        Logic::Path(p) if reads_scope(p, in_quantifier) => match to(p.first()) {
            // A new name of a rename is a column name (`Name::column`), which
            // `with_first()` takes.
            Some(n) => p.with_first(&n).map_or_else(|_| logic.clone(), Logic::Path),
            None => logic.clone(),
        },
        Logic::Call { op, args } => Logic::Call {
            op: *op,
            args: args
                .iter()
                .enumerate()
                .map(|(i, a)| renamed_logic(a, to, in_condition(*op, i, in_quantifier)))
                .collect(),
        },
        Logic::Array(items) => Logic::Array(
            items
                .iter()
                .map(|a| renamed_logic(a, to, in_quantifier))
                .collect(),
        ),
        _ => logic.clone(),
    }
}

/// The typed functions that a computed expression calls, by qualified name,
/// each once, in the order of their first calls.
pub fn calls(logic: &crate::ir::Logic) -> Vec<crate::name::QualifiedName> {
    use crate::ir::{Logic, Operator};
    fn walk(l: &Logic, out: &mut Vec<crate::name::QualifiedName>) {
        if let Logic::Call {
            op: Operator::Call,
            args,
            ..
        } = l
            && let Some(f) = args
                .first()
                .and_then(Logic::as_str)
                .and_then(|n| crate::name::QualifiedName::parse(n).ok())
            && !out.contains(&f)
        {
            out.push(f);
        }
        if let Logic::Call { args, .. } | Logic::Array(args) = l {
            args.iter().for_each(|x| walk(x, out));
        }
    }
    let mut out = Vec::new();
    walk(logic, &mut out);
    out
}

/// The fields or columns an expression reads, by name, in the order the
/// expression names them: the first name of each path that reads the rule's
/// scope, `.x` included outside the condition of `all()` and `any()`, where
/// it names a column, and left out inside it, where it is the element.
pub fn reads(logic: &crate::ir::Logic) -> Vec<String> {
    use crate::ir::Logic;
    fn walk(l: &Logic, in_quantifier: bool, out: &mut Vec<String>) {
        match l {
            Logic::Path(p) if reads_scope(p, in_quantifier) => {
                if !out.iter().any(|x| x == p.first()) {
                    out.push(p.first().to_string());
                }
            }
            Logic::Call { op, args, .. } => {
                for (i, a) in args.iter().enumerate() {
                    walk(a, in_condition(*op, i, in_quantifier), out);
                }
            }
            Logic::Array(items) => items.iter().for_each(|x| walk(x, in_quantifier, out)),
            _ => {}
        }
    }
    let mut out = Vec::new();
    walk(logic, false, &mut out);
    out
}

fn prefix(errors: Vec<RuleError>, p: &str) -> Vec<RuleError> {
    errors
        .into_iter()
        .map(|mut e| {
            e.path = format!("{p}{}", e.path);
            e
        })
        .collect()
}

//! A guarantee of a function, a rule of its `ensures`: what must hold of the
//! function's value, `.result`, and of its arguments.
//!
//! A body can change an argument in place, so a call evaluates what a guarantee
//! reads of the arguments at its entry and keeps it: the guarantee's largest
//! parts that read arguments alone ([`KeptPart`]). Where one part lies in
//! another expression of a second part, such as `x.id` and `length(x.id)`, each
//! keeps its own largest expression and neither is computed from the other; a
//! part that a guarantee reads twice is kept once.
//! spec: R8/class-system#guarantees

use std::sync::Arc;

use super::compile::{Expr, RuleError};
use super::diagnose::{missing, reads_sensitive, shown_part};
use super::eval::{Absent, Env, Evaluated, Exit, Scalar, Val, unwrap_option};
use super::ty::{Ty, TypeLookup};
use super::{CompiledRule, Diagnosis, EvalError, Outcome, Shown};
use crate::access::Access;
use crate::ir::logic::RESULT;
use crate::ir::{FieldDef, FieldType, Logic, RuleDef, TypeDef};
use crate::memory::{MemoryLimit, MemoryShare, Need};
use crate::name::Name;
use crate::problem::{Segment, Syntax};
use crate::validate::{ErrorList, ValueError};

/// A largest part of a guarantee that reads arguments alone, whose value a call
/// keeps from its entry.
#[derive(Debug, Clone, PartialEq)]
pub struct KeptPart {
    /// The part, as the guarantee writes it.
    pub expr: Logic,
    /// The JSON Pointer of its first place in the guarantee.
    pub path: String,
    /// The type of its value.
    pub ty: Ty,
    /// Its compiled form.
    pub(super) value: Arc<Expr>,
}

/// Why a call keeps no value of a part.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum NotKept {
    /// A whole table, matrix, map, or value of another type without fields.
    Whole,
    /// A whole value of a struct or an enum.
    WholeOfFields,
    /// A value whose type the parameter's type does not declare, such as a
    /// column that an open table admits or a member of a `type_dyn()`.
    Undeclared,
}

impl KeptPart {
    /// Why a call keeps no value of this part, `None` where it keeps one: a
    /// value of an atomic type or a factor, a vector of them, a raw vector, or
    /// the types of a table's columns.
    pub(crate) fn not_kept(&self, lookup: &dyn TypeLookup) -> Option<NotKept> {
        fn is_atomic(t: &Ty) -> bool {
            matches!(
                t,
                Ty::Bool
                    | Ty::Number { .. }
                    | Ty::Position
                    | Ty::String
                    | Ty::Date
                    | Ty::Posixct
                    | Ty::Civil
                    | Ty::Factor { .. }
            )
        }
        match &self.ty {
            t if is_atomic(t) => None,
            Ty::Raw | Ty::ColumnTypes => None,
            Ty::Array(t) if is_atomic(t) => None,
            Ty::Any => Some(NotKept::Undeclared),
            Ty::Array(t) if **t == Ty::Any => Some(NotKept::Undeclared),
            Ty::SemiStructured => match &self.expr {
                Logic::Path(p) if p.names().len() == 1 => Some(NotKept::Whole),
                _ => Some(NotKept::Undeclared),
            },
            Ty::Subtype(_) => Some(NotKept::WholeOfFields),
            Ty::Named(q) => match lookup.find(q) {
                Some(TypeDef::Table(_)) => Some(NotKept::Whole),
                _ => Some(NotKept::WholeOfFields),
            },
            _ => Some(NotKept::Whole),
        }
    }
}

/// The kept parts of the guarantee `rule` of a function whose typed parameters
/// are `params` and whose value is of the type `result`, those of the invariant
/// first, each once. Error paths are relative to the guarantee.
pub(crate) fn kept_parts(
    rule: &RuleDef,
    params: &[FieldDef],
    result: &FieldType,
    lookup: &dyn TypeLookup,
) -> Result<Vec<KeptPart>, Vec<RuleError>> {
    let mut kept = Vec::new();
    CompiledRule::compile_in(rule, params, Some((result, &mut kept)), lookup)?;
    Ok(kept)
}

/// The value of a kept part. `A` is a handle of the host's form.
#[derive(Debug, Clone, PartialEq)]
pub(super) enum Kept<A> {
    /// The entry read no value of the part: each guarantee that reads it is not
    /// in force or is refused at the exit.
    Unread,
    /// A missing value of the host, such as R's `NA`.
    Missing,
    /// The host's null, such as R's `NULL`.
    Null,
    /// A value of the core: one value, or an array that an operator computes.
    Value(Scalar),
    /// A vector, a factor, or a raw vector in a copy that the host holds.
    Held {
        /// The copy.
        value: A,
        /// The type of the vector, or of the cells of a column.
        ty: FieldType,
        /// Whether the copy is of a column's cells.
        cells: bool,
    },
    /// The evaluation failed, which the exit reports where a guarantee reads the
    /// part.
    Failed(Box<EvalError>),
}

impl<A: Copy> Kept<A> {
    /// The value as the evaluator reads it.
    pub(super) fn read(&self) -> Evaluated<'_, A> {
        match self {
            Kept::Unread | Kept::Missing | Kept::Null => Ok(Err(Absent)),
            Kept::Value(v) => Ok(Ok(Val::V(v.clone()))),
            Kept::Held { value, ty, cells } if *cells => Ok(Ok(Val::Cells(*value, ty))),
            Kept::Held { value, ty, .. } => Ok(Ok(Val::R(*value, Some(ty)))),
            Kept::Failed(e) => Err(e.clone()),
        }
    }
}

/// A kept part as one guarantee reads it.
#[derive(Debug, Clone, Copy)]
struct Read {
    /// Its place among the kept parts.
    at: usize,
    /// The guarantee refuses every value of the function where the part has no
    /// value or its evaluation fails.
    always: bool,
    /// The condition `when` reads it.
    of_when: bool,
}

#[derive(Debug, Clone)]
struct Guarantee {
    def: RuleDef,
    rule: CompiledRule,
    reads: Vec<Read>,
    /// The place of the condition `when`, where it reads arguments alone.
    gate: Option<usize>,
}

/// The guarantees of a function, compiled: [`Guarantees::enter`] runs at the
/// entry of a call, once its arguments pass their types and rules, and
/// [`KeptValues::check`], of what the entry gives, at its exit, once the function's
/// value passes its type.
/// spec: R8/class-system#guarantees
#[derive(Debug, Clone)]
pub struct Guarantees {
    /// The typed parameters, and the function's value as the field `.result`,
    /// by which a diagnosis finds a `sensitive` field.
    scope: Vec<FieldDef>,
    result: FieldType,
    parts: Vec<KeptPart>,
    list: Vec<Guarantee>,
}

/// What a call keeps from its entry to its exit: the function's guarantees, and
/// the values that they read of its arguments. `A` is a handle of the host's form.
/// spec: R8/class-system#guarantees
#[derive(Debug, Clone)]
pub struct KeptValues<A> {
    guarantees: Arc<Guarantees>,
    /// The value of each kept part, in the order of the parts.
    kept: Vec<Kept<A>>,
}

impl Guarantees {
    /// Compiles the guarantees `ensures` of a function whose typed parameters are
    /// `params` and whose value is of the type `result`; the error is
    /// `rule_invalid`, of the first that does not compile, at `/ensures/<i>`.
    pub fn compile(
        ensures: &[RuleDef],
        params: &[FieldDef],
        result: &FieldType,
        lookup: &dyn TypeLookup,
    ) -> Result<Self, Box<ValueError>> {
        let mut parts = Vec::new();
        let mut list = Vec::with_capacity(ensures.len());
        for (i, def) in ensures.iter().enumerate() {
            let rule = CompiledRule::compile_in(def, params, Some((result, &mut parts)), lookup)
                .map_err(|_| Box::new(ValueError::rule_invalid(i, format!("/ensures/{i}"))))?;
            let mut reads: Vec<Read> = Vec::new();
            let mut join = |e: &Expr, of_when: bool| {
                each_kept(e, !of_when, true, &mut |at, always| {
                    reads.push(Read {
                        at,
                        always,
                        of_when,
                    });
                });
            };
            if let Some(w) = &rule.when {
                join(w, true);
            }
            join(&rule.invariant, false);
            let gate = match rule.when {
                Some(Expr::Kept { at, .. }) => Some(at),
                _ => None,
            };
            list.push(Guarantee {
                def: def.clone(),
                rule,
                reads,
                gate,
            });
        }
        let mut scope = params.to_vec();
        if let Ok(name) = Name::column(RESULT) {
            scope.push(FieldDef {
                name,
                ty: result.clone(),
                default: None,
                description: Box::from(""),
                sensitive: false,
                unit: None,
                resolve: None,
                inherited_from: None,
                extensions: None,
            });
        }
        Ok(Guarantees {
            scope,
            result: result.clone(),
            parts,
            list,
        })
    }

    /// The number of the kept parts, the most copies that [`Guarantees::enter`]
    /// asks for.
    pub fn parts(&self) -> usize {
        self.parts.len()
    }

    /// The values that the guarantees read of the arguments `args`, a record of
    /// the parameters in their stored forms. Once every part is read and none
    /// refuses, `note` takes them, by which the host states a cost
    /// ([`KeptValues::memory_share`]) before it allocates; then `copy` gives a copy
    /// of each vector, which the host holds until the exit. A guarantee whose condition `when` reads
    /// arguments alone and is false reads no other part. The errors are one for
    /// each guarantee that no value of the function can meet, `guarantee_error`:
    /// where the evaluation of a part that every value needs fails, and where such
    /// a part, or the condition, has no value.
    pub fn enter<'a, A: Access<'a>>(
        self: &Arc<Self>,
        args: A,
        lookup: &dyn TypeLookup,
        note: impl FnOnce(&KeptValues<A>),
        mut copy: impl FnMut(A) -> A,
    ) -> Result<KeptValues<A>, Vec<ValueError>> {
        let env = Env {
            data: args,
            scope: &self.scope,
            lookup,
            sets: &Default::default(),
            element: None,
            outer: None,
            exit: None,
            of_guarantee: true,
        };
        let mut kept: Vec<Kept<A>> = self.parts.iter().map(|_| Kept::Unread).collect();
        let mut errors = Vec::new();
        for (i, g) in self.list.iter().enumerate() {
            // Whether the part at `at`, kept by this guarantee or by one before
            // it, has no value.
            let unread = |at: usize, kept: &mut Vec<Kept<A>>| {
                if matches!(kept[at], Kept::Unread) {
                    kept[at] = keep(&env, &self.parts[at]);
                }
                matches!(kept[at], Kept::Failed(_) | Kept::Missing | Kept::Null).then_some(at)
            };
            let mut refused = None;
            let mut in_force = g.def.when.is_none();
            if let Some(at) = g.gate {
                refused = unread(at, &mut kept);
                in_force = matches!(kept[at], Kept::Value(Scalar::Bool(true)));
            }
            if g.gate.is_none() || in_force {
                for r in &g.reads {
                    let at = unread(r.at, &mut kept);
                    if r.always && (r.of_when || in_force) {
                        refused = refused.or(at);
                    }
                }
            }
            if let Some(at) = refused {
                let sensitive = |x: &Expr| reads_sensitive(x, None, &self.scope, lookup);
                let mut read = Diagnosis {
                    reads_sensitive: sensitive(&g.rule.invariant)
                        || g.rule.when.as_ref().is_some_and(sensitive),
                    ..Default::default()
                };
                errors.push(match &kept[at] {
                    Kept::Failed(e) => g.error(i, e.clone(), read),
                    _ => {
                        let part = &self.parts[at];
                        read.missing = Some(Box::new(missing(&env, &part.value, &part.expr)));
                        g.unanswered(i, read)
                    }
                });
            }
        }
        if !errors.is_empty() {
            return Err(errors);
        }
        let mut kept = KeptValues {
            guarantees: self.clone(),
            kept,
        };
        note(&kept);
        for k in &mut kept.kept {
            if let Kept::Held { value, .. } = k {
                *value = copy(*value);
            }
        }
        Ok(kept)
    }
}

impl<'a, A: Access<'a>> KeptValues<A> {
    /// The facts of the message `memory_share` of the call of `function` whose
    /// entry kept these values, where the bytes of their copies are above half the
    /// limit of `setting`; the copies are refused at no size. `bytes` gives those of
    /// a copy, and `setting` is read where the call makes one. Each part of the need
    /// names what the copy is of and the first guarantee that reads it, in the
    /// syntax `s`.
    pub fn memory_share(
        &self,
        function: &str,
        setting: impl FnOnce() -> MemoryLimit,
        bytes: impl Fn(A) -> u64,
        s: &dyn Syntax,
    ) -> Option<MemoryShare> {
        let copies = || {
            (self.kept.iter().enumerate()).filter_map(|(at, k)| match k {
                Kept::Held { value, .. } => Some((at, bytes(*value))),
                _ => None,
            })
        };
        let total = copies().fold(0u64, |t, (_, b)| t.saturating_add(b));
        if total == 0 {
            return None;
        }
        let of = &*self.guarantees;
        let need = || {
            copies().fold(Need::default(), |need, (at, bytes)| {
                let reader = (of.list.iter().enumerate())
                    .find(|(_, g)| g.reads.iter().any(|r| r.at == at))
                    .map(|(i, g)| match &g.def.id {
                        Some(id) => format!("the guarantee `{id}` reads"),
                        None => format!("guarantee {} reads", i + 1),
                    });
                let part = super::text::text_in(&of.parts[at].expr, s);
                need.part(
                    format!("the copy of `{part}` that {}", reader.unwrap_or_default()),
                    bytes,
                )
            })
        };
        crate::memory::share_of(function, total, need, setting(), crate::memory::read)
    }

    /// The problems of the function's value `result`, in its stored form, over
    /// the values from the entry of the call: `guarantee_violation` for a
    /// guarantee whose invariant is false, and `guarantee_error` for one whose
    /// invariant or condition has no answer or whose evaluation fails. An `all()`
    /// over the value is reported at each element that is false or has no answer,
    /// under one code: it is false where one element is, also beside elements
    /// without an answer. The list holds an error of each guarantee that does not
    /// hold before a second one of another, up to
    /// [`ERROR_LIMIT`](crate::validate::ERROR_LIMIT) guarantees, so that its
    /// headline tells whether one is broken.
    pub fn check(&self, result: A, lookup: &dyn TypeLookup) -> Vec<ValueError> {
        let of = &*self.guarantees;
        let exit = Exit {
            kept: &self.kept,
            result: (result, &of.result),
        };
        let mut failed = Vec::new();
        for (i, g) in of.list.iter().enumerate() {
            match g
                .rule
                .outcome(&env_at_exit(of, &exit, &Default::default(), lookup))
            {
                Ok(Outcome::Holds) => {}
                Ok(Outcome::Violated { paths, total }) => failed.push((i, Ok((paths, total)))),
                Err(e) => failed.push((i, Err(e))),
            }
        }
        let mut list = ErrorList::default();
        // The guarantees without an answer.
        let mut unanswered = Vec::new();
        let mut rest = failed.len();
        for (i, outcome) in failed {
            rest -= 1;
            let g = &of.list[i];
            let sets = Default::default();
            let env = env_at_exit(of, &exit, &sets, lookup);
            let read = |path: &[Segment]| {
                let mut d = g.rule.diagnose(&env, path);
                for r in &g.reads {
                    let part = &of.parts[r.at];
                    // The refusal states the error of a part's evaluation.
                    if matches!(self.kept[r.at], Kept::Failed(_))
                        || d.kept.iter().any(|(x, _)| *x == part.expr)
                    {
                        continue;
                    }
                    let shown = if reads_sensitive(&part.value, None, &of.scope, lookup) {
                        Shown::Sensitive
                    } else {
                        let value = Arc::clone(&part.value);
                        shown_part(
                            &env,
                            &Expr::Kept {
                                at: r.at,
                                part: value,
                            },
                        )
                    };
                    d.kept.push((part.expr.clone(), shown));
                }
                d.missing = g.rule.unanswered(&env, &g.def, path).map(Box::new);
                d
            };
            match outcome {
                Ok((mut paths, total)) => {
                    // One place stays for each guarantee after this one.
                    paths.truncate(list.room().saturating_sub(rest).max(1));
                    if g.rule.has_no_answer(&env) {
                        unanswered.push(i);
                    }
                    list.push_violations((&g.def, i), paths, total, "", read);
                }
                Err(e) => list.push(g.error(i, e, read(&[]))),
            }
        }
        let mut errors = list.into_errors();
        for e in &mut errors {
            if let Some(i) = e.rule_index {
                e.path = of.list[i].path(i);
                if e.code == "rule_violation" {
                    e.code = match unanswered.contains(&i) {
                        true => "guarantee_error",
                        false => "guarantee_violation",
                    };
                }
            }
        }
        errors
    }
}

/// The environment of a guarantee of `of` over the function's value and the kept
/// parts, `exit`.
fn env_at_exit<'l, 'a, A: Access<'a>>(
    of: &'l Guarantees,
    exit: &'l Exit<'l, A>,
    sets: &'l super::search::Searches,
    lookup: &'l dyn TypeLookup,
) -> Env<'l, A> {
    Env {
        data: exit.result.0,
        scope: &of.scope,
        lookup,
        sets,
        element: None,
        outer: None,
        exit: Some(exit),
        of_guarantee: true,
    }
}

impl Guarantee {
    /// The place of the guarantee, the `i`th of the function's.
    fn path(&self, i: usize) -> String {
        match &self.def.id {
            Some(id) => format!("/ensures/{id}"),
            None => format!("/ensures/{i}"),
        }
    }

    /// `guarantee_error`: the guarantee, the `i`th of the function's, has no
    /// answer over the arguments of the call.
    fn unanswered(&self, i: usize, read: Diagnosis) -> ValueError {
        let read = crate::validate::diagnosis(&self.def, read);
        let (id, description) = (&self.def.id, &self.def.description);
        ValueError {
            code: "guarantee_error",
            path: self.path(i),
            ..crate::validate::violation(id, description, i, Vec::new(), Some(read))
        }
    }

    /// `guarantee_error`: the evaluation of the guarantee, the `i`th of the
    /// function's, fails with `e`.
    fn error(&self, i: usize, e: Box<EvalError>, read: Diagnosis) -> ValueError {
        let read = crate::validate::diagnosis(&self.def, read);
        ValueError {
            code: "guarantee_error",
            ..ValueError::rule_error(self.def.id.clone(), i, self.path(i), e, Some(read))
        }
    }
}

/// The value of `part` over the arguments of `env`: one value in the core's
/// form, and a vector as the argument holds it, which the entry copies.
fn keep<'a, A: Access<'a>>(env: &Env<'_, A>, part: &KeptPart) -> Kept<A> {
    let (value, ty, cells) = match env.eval(&part.value) {
        Err(e) => return Kept::Failed(e),
        Ok(Err(Absent)) if env.is_missing(&part.value) => return Kept::Missing,
        Ok(Err(Absent)) => return Kept::Null,
        Ok(Ok(Val::Cells(a, ty))) => (a, ty, true),
        Ok(Ok(Val::R(a, Some(ty)))) if !unwrap_option(ty).is_scalar() => (a, ty, false),
        Ok(Ok(v)) => return env.scalar(v).map_or_else(Kept::Failed, Kept::Value),
    };
    Kept::Held {
        value,
        ty: ty.clone(),
        cells,
    }
}

/// Calls `f` with the place of each kept part that `e` reads and whether a part
/// without a value, or whose evaluation fails, makes the guarantee refuse every
/// value of the function, where `always` holds of `e` and `conjunct` states that `e`
/// is the guarantee's invariant or an operand of an `&&` that is.
///
/// An operand of `||`, and of `&&` within another operation, can be decided
/// without the part; `if`, to which `coalesce()` and `is.finite()` compile, reads a
/// branch where a condition selects it; an empty collection reads no condition of a
/// quantifier, to which `in_bounds()` and `disjoint()` compile too; and
/// `is.null()`, `is.na()`, and `is.nan()` answer without a value. Every variant is
/// listed, so that a new one states its answer.
fn each_kept(e: &Expr, conjunct: bool, always: bool, f: &mut impl FnMut(usize, bool)) {
    let mut each = |xs: &[Expr], conjunct: bool, always: &dyn Fn(usize) -> bool| {
        for (i, x) in xs.iter().enumerate() {
            each_kept(x, conjunct, always(i), f);
        }
    };
    match e {
        Expr::Kept { at, .. } => f(*at, always),
        Expr::Lit(_) | Expr::Var { .. } | Expr::Cell(_) => {}
        Expr::And(xs) => each(xs, conjunct, &|_| always && conjunct),
        Expr::Or(xs) => each(xs, false, &|_| false),
        Expr::If(xs) => each(xs, false, &|i| always && i == 0),
        Expr::Op(_, xs) => each(xs, false, &|_| always),
        Expr::IsNull(x) | Expr::IsNa(x) | Expr::IsNan(x) => each_kept(x, false, false, f),
        Expr::Around(x) => each_kept(x, false, always, f),
        Expr::IsVariant { value, .. } | Expr::Levels { value, .. } => {
            each_kept(value, false, always, f);
        }
        Expr::Quantifier {
            collection,
            condition,
            ..
        } => {
            each_kept(collection, false, always, f);
            each_kept(condition, false, false, f);
        }
        // A guarantee has no aggregate over the rows of a table and no call of a
        // typed function.
        Expr::Aggregate { operands, .. } => each(operands, false, &|_| false),
        Expr::Call { .. } => {}
    }
}

/// Whether `logic`, an expression of a guarantee, reads an argument and neither
/// `.result` nor the element `.x` of a quantifier around it.
pub(super) fn reads_arguments_alone(logic: &Logic) -> bool {
    fn walk(l: &Logic, in_condition: bool, argument: &mut bool) -> bool {
        match l {
            Logic::Path(p) if p.starts_at_result() => false,
            Logic::Path(p) if p.starts_at_element() => in_condition,
            Logic::Path(_) => {
                *argument = true;
                true
            }
            Logic::Call { op, args } => args
                .iter()
                .enumerate()
                .all(|(i, a)| walk(a, super::in_condition(*op, i, in_condition), argument)),
            Logic::Array(items) => items.iter().all(|i| walk(i, in_condition, argument)),
            _ => true,
        }
    }
    let mut argument = false;
    walk(logic, false, &mut argument) && argument
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::access::JsonOf;
    use crate::tree::TreeRef;
    use serde_json::{Value, from_value, json};

    /// The kept parts are the largest expressions that read arguments alone:
    /// `x.id` and `length(x.id)` are two, a repeated part is one, and an
    /// expression over a constant or over the element of a quantifier around it
    /// is none.
    /// spec: R8/class-system#guarantees
    #[test]
    fn a_guarantee_keeps_its_largest_parts_that_read_arguments_alone() {
        let ids = json!({"kind": "vec", "element": {"kind": "integer"}});
        let doc = json!({"$ir": 1, "namespace": "p", "functions": [
            {"name": "f", "params": [{"name": "x", "type": ids}]}
        ]});
        let doc =
            crate::ir::IrDocument::from_json(&doc.to_string(), &crate::rules::NoLookup).unwrap();
        let params = doc.functions[0].rule_scope();
        let result: FieldType = from_value(ids).unwrap();
        let (x, of) = (json!({"val": ["x"]}), json!({"val": [".result"]}));
        let rule: RuleDef = from_value(json!({
            "invariant": {"and": [
                {"===": [{"length": [of]}, {"length": [x]}]},
                {"all": [of, {"and": [{"in": [{"val": [".x"]}, x]}, {">": [{"val": [".x"]}, {"$integer": 0}]}]}]},
                {"all": [x, {">": [{"val": [".x"]}, {"$integer": 0}]}]}
            ]},
            "when": {">": [{"length": [of]}, {"length": [x]}]}
        }))
        .unwrap();
        let parts = kept_parts(&rule, &params, &result, &crate::rules::NoLookup).unwrap();
        let kept: Vec<(String, &str)> = parts
            .iter()
            .map(|k| (super::super::text::text(&k.expr), k.path.as_str()))
            .collect();
        assert_eq!(
            kept,
            [
                ("length(x)".to_string(), "/invariant/and/0/===/1"),
                ("x".to_string(), "/invariant/and/1/all/1/and/0/in/1"),
                ("all(x, .x > 0)".to_string(), "/invariant/and/2"),
            ]
        );
    }

    /// The guarantees `ensures` of a function of `ids`, `n`, and `limit`, whose
    /// value is a vector of integers, over one call: the number of copies that the
    /// entry makes, and each problem's code, path, segments, and missing part.
    fn call(ensures: Value, args: Value, result: Value) -> Vec<String> {
        call_of("integer", ensures, args, result)
    }

    /// [`call`] of a function whose value is a vector of the kind `element`.
    fn call_of(element: &str, ensures: Value, args: Value, result: Value) -> Vec<String> {
        let ids = json!({"kind": "vec", "element": {"kind": "integer"}});
        let of = json!({"kind": "vec", "element": {"kind": element}});
        let doc = json!({"$ir": 1, "namespace": "p", "functions": [{"name": "f", "params": [
            {"name": "ids", "type": ids},
            {"name": "n", "type": {"kind": "integer"}},
            {"name": "limit", "type": {"kind": "option", "inner": {"kind": "double"}}},
        ], "return_type": of, "ensures": ensures}]});
        let lookup = crate::rules::NoLookup;
        let doc = crate::ir::IrDocument::from_json(&doc.to_string(), &lookup).unwrap();
        let f = &doc.functions[0];
        let result_type: FieldType = from_value(of).unwrap();
        let g = Guarantees::compile(&f.ensures, &f.rule_scope(), &result_type, &lookup).unwrap();
        let g = Arc::new(g);
        let (args, result) = (
            crate::ir::json::test_support::tree(&args),
            crate::ir::json::test_support::tree(&result),
        );
        let mut copies = 0;
        let kept = g.enter(
            JsonOf::of(TreeRef::new(&args)),
            &lookup,
            |_| (),
            |x| {
                copies += 1;
                x
            },
        );
        let (at, errors) = match kept {
            Ok(kept) => (
                format!("exit {copies}"),
                kept.check(JsonOf::of(TreeRef::new(&result)), &lookup),
            ),
            Err(errors) => ("entry".to_string(), errors),
        };
        let of = |e: ValueError| {
            let missing = (e.diagnosis.as_ref()).and_then(|d| d.missing.as_deref().cloned());
            let missing = missing.map(|(l, v)| format!(" {v:?} {}", super::super::text::text(&l)));
            let place = crate::problem::pointer(&e.segments);
            format!(
                "{} {}{place}{}",
                e.code,
                e.path,
                missing.unwrap_or_default()
            )
        };
        std::iter::once(at)
            .chain(errors.into_iter().map(of))
            .collect()
    }

    /// The exit reads the arguments as the entry kept them, places the failing
    /// elements of an `all()` over the value, and refuses a guarantee without an
    /// answer, naming the part that is missing.
    /// spec: R8/class-system#guarantees
    #[test]
    fn the_exit_reports_each_guarantee_that_does_not_hold() {
        let ids = json!({"val": ["ids"]});
        let of = json!({"val": [".result"]});
        let ensures = json!([
            {"id": "subset", "invariant": {"all": [of, {"in": [{"val": [".x"]}, ids]}]}},
            {"invariant": {"<=": [{"length": [of]}, {"length": [ids]}]}},
            {"id": "below", "invariant": {"<=": [{"max": [of]}, {"val": ["limit"]}]}},
        ]);
        let args = json!({"ids": [1, 2, 3], "n": 1, "limit": 5.0});
        assert_eq!(
            call(ensures.clone(), args.clone(), json!([1, 3])),
            ["exit 1"]
        );
        assert_eq!(
            call(ensures.clone(), args, json!([1, 7, 2, 8])),
            [
                "exit 1",
                "guarantee_violation /ensures/subset/.result/1",
                "guarantee_violation /ensures/subset/.result/3",
                "guarantee_violation /ensures/1",
                "guarantee_violation /ensures/below",
            ]
        );
        assert_eq!(
            call(ensures, json!({"ids": [1, 2, 3], "n": 1}), json!([1, 3])),
            ["entry", "guarantee_error /ensures/below Absent limit"]
        );
    }

    /// The entry states copies above half the memory limit before it makes them, each
    /// by its expression and the first guarantee that reads it, and reads no setting
    /// for a call without a copy.
    /// spec: R8/class-system#guarantees
    #[test]
    fn copies_above_half_the_memory_limit_are_stated_before_they_are_made() {
        use crate::memory::MemoryLimit;
        let ids = json!({"kind": "vec", "element": {"kind": "integer"}});
        let params = |name: &str| json!({"name": name, "type": ids});
        let (x, y) = (json!({"val": ["x"]}), json!({"val": ["y"]}));
        let of = json!({"val": [".result"]});
        let among = |of_y: &Value| json!({"all": [of, {"in": [{"val": [".x"]}, of_y]}]});
        let noted = |ensures: Value, limit: Option<u64>| {
            let doc = json!({"$ir": 1, "namespace": "p", "functions": [{"name": "f",
                "params": [params("x"), params("y")], "return_type": ids, "ensures": ensures}]});
            let lookup = crate::rules::NoLookup;
            let doc = crate::ir::IrDocument::from_json(&doc.to_string(), &lookup).unwrap();
            let f = &doc.functions[0];
            let result: FieldType = from_value(ids.clone()).unwrap();
            let g = Guarantees::compile(&f.ensures, &f.rule_scope(), &result, &lookup).unwrap();
            let args = crate::ir::json::test_support::tree(&json!({"x": [1, 2, 3], "y": [4, 5]}));
            let copies = std::cell::Cell::new(0);
            let mut text = None;
            let note = |kept: &KeptValues<_>| {
                assert_eq!(copies.get(), 0);
                let setting = || MemoryLimit::Bytes(limit.expect("a call without a copy"));
                let share = kept.memory_share("p::f", setting, |_| 12, &crate::problem::Neutral);
                text = share.map(|m| m.need.parts_text());
            };
            let args = JsonOf::of(TreeRef::new(&args));
            let kept = Arc::new(g).enter(args, &lookup, note, |x| {
                copies.set(copies.get() + 1);
                x
            });
            assert!(kept.is_ok());
            (text, copies.get())
        };
        let two = json!([
            {"invariant": {"or": [among(&y), among(&x)]}},
            {"id": "of_x", "invariant": among(&x)},
            {"id": "of_y", "invariant": among(&y)},
        ]);
        let text = "12 B for the copy of `y` that guarantee 1 reads and 12 B for the copy of `x` that guarantee 1 reads";
        assert_eq!(noted(two.clone(), Some(47)), (Some(text.to_string()), 2));
        assert_eq!(noted(two, Some(48)), (None, 2));
        let one = json!([{"id": "of_x", "invariant": among(&x)}]);
        let text = "12 B for the copy of `x` that the guarantee `of_x` reads";
        assert_eq!(noted(one, Some(10)), (Some(text.to_string()), 1));
        let sizes = json!([{"invariant": {"<=": [{"length": [of]}, {"length": [x]}]}}]);
        assert_eq!(noted(sizes, None), (None, 0));
    }

    /// A part that every value needs and that cannot be evaluated refuses the
    /// call at its entry; one that `||` or a condition `when` can leave out
    /// refuses at the exit where the guarantee reads it, and a guarantee that is
    /// not in force keeps nothing.
    /// spec: R8/class-system#guarantees
    #[test]
    fn a_part_that_cannot_be_evaluated_refuses_where_the_guarantee_reads_it() {
        let n = json!({"length": [{"val": [".result"]}]});
        let ratio = json!({"/": [{"$integer": 10}, {"val": ["n"]}]});
        let below = json!({"<": [n, ratio]});
        let args = json!({"ids": [], "n": 0});
        let one = |x: Value, result: Value| call(json!([x]), args.clone(), result);
        assert_eq!(
            one(json!({"invariant": below}), json!([1])),
            ["entry", "guarantee_error /ensures/0"]
        );
        let empty = json!({"===": [n, {"$integer": 0}]});
        assert_eq!(
            one(json!({"invariant": {"and": [empty, below]}}), json!([])),
            ["entry", "guarantee_error /ensures/0"]
        );
        let either = json!({"invariant": {"or": [below, empty]}});
        assert_eq!(one(either.clone(), json!([])), ["exit 0"]);
        assert_eq!(
            one(either, json!([1])),
            ["exit 0", "guarantee_error /ensures/0"]
        );
        let when = |w: Value| json!({"invariant": below, "when": w});
        let positive = json!({">": [{"val": ["n"]}, {"$integer": 0}]});
        assert_eq!(one(when(positive), json!([1])), ["exit 0"]);
        let filled = json!({">": [n, {"$integer": 0}]});
        assert_eq!(one(when(filled.clone()), json!([])), ["exit 0"]);
        assert_eq!(
            one(when(filled), json!([1])),
            ["exit 0", "guarantee_error /ensures/0"]
        );
    }

    /// A part without a value that every value of the function needs refuses the
    /// call at its entry, and so does a condition `when` over the arguments
    /// without an answer; the refusal names the part.
    /// spec: R8/class-system#guarantees
    #[test]
    fn a_part_without_a_value_refuses_where_the_guarantee_needs_it() {
        let n = json!({"length": [{"val": [".result"]}]});
        let limit = json!({"val": ["limit"]});
        let below = json!({"<=": [n, limit]});
        let args = json!({"ids": [], "n": 0});
        let one = |x: Value| call(json!([x]), args.clone(), json!([]));
        let entry = |part: &str| {
            let refusal = format!("guarantee_error /ensures/0 {part}");
            ["entry".to_string(), refusal]
        };
        assert_eq!(one(json!({"invariant": below})), entry("Absent limit"));
        let positive = json!({">": [limit, {"$integer": 0}]});
        let empty = json!({"===": [n, {"$integer": 0}]});
        assert_eq!(
            one(json!({"invariant": empty, "when": positive})),
            entry("Absent limit")
        );
        // An operand of `||`, a branch, and a presence test answer without it.
        for x in [
            json!({"or": [below, empty]}),
            json!({"or": [{"is_na": [limit]}, below]}),
            json!({"if": [empty, true, below]}),
        ] {
            assert_eq!(one(json!({"invariant": x})), ["exit 0"], "{x}");
        }
    }

    /// An element without an answer leaves `all()` and `any()` of a guarantee
    /// without one, unless another element decides: the refusal is at each element
    /// that is false or has no answer, and names the part without a value. The code
    /// is `guarantee_violation` where one element is false, also one past the
    /// elements listed, and `guarantee_error` where none is.
    /// spec: R8/class-system#guarantees
    #[test]
    fn an_element_without_an_answer_refuses_unless_another_decides() {
        let of = json!({"val": [".result"]});
        let x = json!({"val": [".x"]});
        let limit = json!({"val": ["limit"]});
        let over = json!({">": [x, limit]});
        let args = json!({"ids": [2], "n": 1});
        let one = |x: &Value, result| call(json!([{"invariant": x}]), args.clone(), result);
        let at = "guarantee_error /ensures/0";
        let all = json!({"all": [of, over]});
        assert_eq!(one(&all, json!([])), ["exit 0"]);
        assert_eq!(
            one(&all, json!([1, 2])),
            [
                "exit 0".to_string(),
                format!("{at}/.result/0 Absent limit"),
                format!("{at}/.result/1 Absent limit"),
            ]
        );
        let any = json!({"any": [of, over]});
        let refused = ["exit 0".to_string(), format!("{at} Absent limit")];
        assert_eq!(one(&any, json!([1])), refused);
        assert_eq!(one(&json!({"!": [any]}), json!([1])), refused);
        // A missing element of the value, beside one that decides.
        let broken = "guarantee_violation /ensures/0";
        let positive = json!({">": [x, {"$integer": 0}]});
        let all = json!({"all": [of, positive]});
        assert_eq!(
            one(&all, json!([1, null, -1])),
            [
                "exit 0".to_string(),
                format!("{broken}/.result/1 Missing .x"),
                format!("{broken}/.result/2"),
            ]
        );
        let listed = crate::validate::ERROR_LIMIT;
        for (last, code) in [(1, "guarantee_error"), (-1, "guarantee_violation")] {
            let mut value = vec![Value::Null; listed + 1];
            value.push(json!(last));
            let found = one(&all, value.into());
            assert_eq!(found.len(), listed + 2);
            let (errors, rest) = found[1..].split_at(listed);
            assert!(errors.iter().all(|e| e.starts_with(code)), "{errors:?}");
            assert!(rest[0].starts_with("error_limit"), "{rest:?}");
        }
        // The list keeps a place for the guarantee after one that fills it.
        let any = json!({"any": [of, positive]});
        let two = json!([{"invariant": {"all": [of, over]}}, {"invariant": any}]);
        let found = call(two, args.clone(), vec![json!(-1); listed + 1].into());
        assert_eq!(found.len(), listed + 2);
        assert!(found[1].starts_with(at) && found[listed - 1].starts_with(at));
        assert_eq!(found[listed], "guarantee_violation /ensures/1");
        assert!(found[listed + 1].starts_with("error_limit"));
        assert_eq!(
            one(&json!({"any": [of, positive]}), json!([null, 1])),
            ["exit 0"]
        );
        let admits = json!({"all": [of, {"or": [{"is_na": [x]}, positive]}]});
        assert_eq!(one(&admits, json!([1, null])), ["exit 0"]);
        // A quantifier over an argument alone is a part that the entry keeps.
        let kept = json!({"all": [{"val": ["ids"]}, over]});
        let both = json!({"or": [{"===": [{"length": [of]}, {"$integer": 0}]}, kept]});
        assert_eq!(one(&both, json!([])), ["exit 0"]);
        assert_eq!(
            one(&both, json!([1])),
            [
                "exit 0".to_string(),
                format!("{at} Missing all(ids, .x > limit)")
            ]
        );
    }

    /// `in_bounds()` and `disjoint()` over the elements of the value read their
    /// second operand for each element, so an empty value reads none of it.
    /// spec: R8/class-system#guarantees
    #[test]
    fn a_test_of_each_element_of_an_empty_value_reads_no_kept_part() {
        let ids = json!({"val": ["ids"]});
        let of = json!({"val": [".result"]});
        let ratio = json!({"/": [{"$integer": 10}, {"val": ["n"]}]});
        let set = json!({"if": [{">": [ratio, {"$integer": 1}]}, ids, ids]});
        let args = json!({"ids": [], "n": 0});
        let error = "guarantee_error /ensures/0";
        let disjoint = json!([{"invariant": {"disjoint": [of, set]}}]);
        assert_eq!(call(disjoint.clone(), args.clone(), json!([])), ["exit 0"]);
        assert_eq!(call(disjoint, args.clone(), json!([1])), ["exit 0", error]);
        let bounds = json!([{"invariant": {"in_bounds": [of, ratio]}}]);
        let of_positions = |r| call_of("position", bounds.clone(), args.clone(), r);
        assert_eq!(of_positions(json!([])), ["exit 0"]);
        assert_eq!(of_positions(json!([1])), ["exit 0", error]);
    }

    /// A quantifier over an empty value reads no part of its condition, so the
    /// entry accepts a call whose part cannot be evaluated; a comparison with an
    /// aggregate of the value reads it whatever the value, and the entry refuses.
    /// spec: R8/class-system#guarantees
    #[test]
    fn a_quantifier_over_an_empty_value_reads_no_kept_part() {
        let of = json!({"val": [".result"]});
        let ratio = json!({"/": [{"$integer": 10}, {"val": ["n"]}]});
        let below = json!({"<=": [{"val": [".x"]}, ratio]});
        let args = json!({"ids": [], "n": 0});
        let one = |x: Value, result| call(json!([{"invariant": x}]), args.clone(), result);
        let error = "guarantee_error /ensures/0";
        let all = json!({"all": [of, below]});
        assert_eq!(one(all.clone(), json!([])), ["exit 0"]);
        assert_eq!(one(all, json!([1])), ["exit 0", error]);
        let any = json!({"any": [of, below]});
        assert_eq!(
            one(any, json!([])),
            ["exit 0", "guarantee_violation /ensures/0"]
        );
        for aggregate in ["sum", "max", "min", "mean", "length"] {
            let x = json!({"<=": [{ aggregate: [of] }, ratio]});
            assert_eq!(one(x, json!([])), ["entry", error], "{aggregate}");
        }
    }

    /// A source of guarantees: a sequence of pseudorandom numbers, the same in
    /// every run.
    struct Source(u64);

    impl Source {
        fn below(&mut self, n: u64) -> u64 {
            self.0 = (self.0.wrapping_mul(6_364_136_223_846_793_005)).wrapping_add(1_442_695_041);
            (self.0 >> 33) % n
        }

        /// An operation of `ops` over `args`.
        fn op(&mut self, ops: &[&str], args: Vec<Value>) -> Value {
            json!({ (ops[self.below(ops.len() as u64) as usize]): args })
        }

        fn vector(&mut self) -> Value {
            let name = ["ids", ".result"][self.below(2) as usize];
            json!({"val": [name]})
        }

        /// A vector, or one that a condition over the arguments selects.
        fn set(&mut self) -> Value {
            let v = self.vector();
            match self.below(2) {
                0 => v,
                _ => json!({"if": [self.test(1, false), v, v]}),
            }
        }

        /// A number, where `in_all` states that `.x` is in scope.
        fn number(&mut self, depth: u32, in_all: bool) -> Value {
            let leaf = depth == 0 || self.below(4) == 0;
            match self.below(if leaf { 5 } else { 9 }) {
                0 => json!({"$integer": self.below(4)}),
                1 => json!({"val": ["n"]}),
                2 => json!({"val": ["limit"]}),
                3 if in_all => json!({"val": [".x"]}),
                // The value 0 of `n` fails its evaluation.
                3 | 4 => json!({"/": [{"$integer": 10}, {"val": ["n"]}]}),
                5 | 6 => {
                    let v = self.vector();
                    self.op(&["length", "sum", "max", "min", "mean"], vec![v])
                }
                7 => {
                    let args = vec![
                        self.number(depth - 1, in_all),
                        self.number(depth - 1, in_all),
                    ];
                    self.op(&["+", "-", "*", "/", "coalesce"], args)
                }
                _ => json!({"if": [self.test(depth - 1, in_all),
                    self.number(depth - 1, in_all), self.number(depth - 1, in_all)]}),
            }
        }

        /// A test.
        fn test(&mut self, depth: u32, in_all: bool) -> Value {
            let less = depth.saturating_sub(1);
            match if depth == 0 { 0 } else { self.below(11) } {
                0 | 1 => {
                    let args = vec![self.number(less, in_all), self.number(less, in_all)];
                    self.op(&["===", "!==", "<", "<=", ">", ">="], args)
                }
                2 | 3 => {
                    let args = vec![self.test(less, in_all), self.test(less, in_all)];
                    self.op(&["and", "or"], args)
                }
                4 => json!({"!": [self.test(less, in_all)]}),
                5 if !in_all => {
                    let args = vec![self.vector(), self.test(less, true)];
                    self.op(&["all", "any"], args)
                }
                6 => json!({"in": [self.number(less, in_all), self.vector()]}),
                7 => {
                    let x = self.number(less, in_all);
                    self.op(&["is_na", "is_nan", "is_finite", "is_null"], vec![x])
                }
                8 if !in_all => json!({"disjoint": [self.set(), self.set()]}),
                9 if !in_all => {
                    let of = ["at", ".result"][self.below(2) as usize];
                    json!({"in_bounds": [{"val": [of]}, self.number(less, false)]})
                }
                _ => json!({"if": [self.test(less, in_all),
                    self.test(less, in_all), self.test(less, in_all)]}),
            }
        }
    }

    /// A refusal at the entry implies a refusal at the exit: where the entry
    /// refuses a call, the guarantee without its marks refuses every value of the
    /// function, over guarantees that a generator writes.
    /// spec: R8/class-system#guarantees
    #[test]
    fn a_refusal_at_the_entry_implies_one_at_the_exit_for_every_value() {
        let ids = json!({"kind": "vec", "element": {"kind": "integer"}});
        let doc = json!({"$ir": 1, "namespace": "p", "functions": [{"name": "f", "params": [
            {"name": "ids", "type": ids},
            {"name": "n", "type": {"kind": "integer"}},
            {"name": "limit", "type": {"kind": "option", "inner": {"kind": "double"}}},
            {"name": "at", "type": {"kind": "vec", "element": {"kind": "position"}}},
        ]}]});
        let lookup = crate::rules::NoLookup;
        let doc = crate::ir::IrDocument::from_json(&doc.to_string(), &lookup).unwrap();
        let scope = doc.functions[0].rule_scope();
        // `in_bounds()` takes positions, and arithmetic numbers.
        let positions = json!({"kind": "vec", "element": {"kind": "position"}});
        let result_types = [ids, positions].map(|t| from_value::<FieldType>(t).unwrap());
        let args = [
            json!({"ids": [], "n": 0, "at": []}),
            json!({"ids": [1, 2], "n": 0, "limit": 1.0, "at": [1]}),
        ]
        .map(|a| crate::ir::json::test_support::tree(&a));
        let results = [
            json!([]),
            json!([0]),
            json!([1]),
            json!([2, 1, 3]),
            json!([0, 0]),
            json!([null, 1]),
        ]
        .map(|r| crate::ir::json::test_support::tree(&r));
        let mut from = Source(1);
        let (mut compiled, mut refused, mut accepted, mut of_elements) = (0, 0, 0, 0);
        for i in 0..9_000 {
            let mut rule = json!({"invariant": from.test(3, false)});
            if from.below(4) == 0 {
                rule["when"] = from.test(2, false);
            }
            let Ok(def) = from_value::<RuleDef>(rule.clone()) else {
                continue;
            };
            let result_type = &result_types[usize::from(i % 3 == 0)];
            let Ok(marked) = Guarantees::compile(&[def], &scope, result_type, &lookup) else {
                continue;
            };
            let marked = Arc::new(marked);
            compiled += 1;
            let count = |op: &str| usize::from(rule.to_string().contains(op));
            of_elements += count("in_bounds") + count("disjoint");
            for args in &args {
                let args = JsonOf::of(TreeRef::new(args));
                if marked.enter(args, &lookup, |_| (), |x| x).is_ok() {
                    accepted += 1;
                    continue;
                }
                refused += 1;
                let mut open = Guarantees::clone(&marked);
                open.list[0].gate = None;
                for r in &mut open.list[0].reads {
                    r.always = false;
                }
                let kept = Arc::new(open).enter(args, &lookup, |_| (), |x| x);
                let kept = kept.expect("an entry without marks refuses only by its condition");
                for r in &results {
                    let errors = kept.check(JsonOf::of(TreeRef::new(r)), &lookup);
                    assert!(!errors.is_empty(), "{rule} holds of {r:?}");
                }
            }
        }
        assert!(
            compiled > 1_000 && refused > 100 && accepted > 500 && of_elements > 1_000,
            "{compiled} compiled, {refused} refused, {accepted} accepted, {of_elements}"
        );
    }
}

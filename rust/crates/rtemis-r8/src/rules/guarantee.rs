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
use crate::ir::{FieldDef, FieldType, Logic, Operator, RuleDef, TypeDef};
use crate::name::Name;
use crate::problem::Segment;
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
pub enum Kept<A> {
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
    /// The guarantee refuses every value of the function where the part's
    /// evaluation fails.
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
/// [`Guarantees::check`] at its exit, once the function's value passes its type.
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
            let mut join = |logic: &Logic, of_when: bool| {
                each_kept(logic, !of_when, true, &mut |part, always| {
                    if let Some(at) = parts.iter().position(|k| k.expr == *part) {
                        reads.push(Read {
                            at,
                            always,
                            of_when,
                        });
                    }
                });
            };
            if let Some(w) = &def.when {
                join(w, true);
            }
            join(&def.invariant, false);
            let gate = (def.when.as_ref()).and_then(|w| parts.iter().position(|k| k.expr == *w));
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

    /// The values that the guarantees read of the arguments `args`, a record of
    /// the parameters in their stored forms; `copy` gives a copy of a vector that
    /// the host holds until the exit. A guarantee whose condition `when` reads
    /// arguments alone and is false reads no other part. The errors are
    /// `guarantee_error`, one for each guarantee that no value of the function
    /// can meet, since a part of it that every value needs cannot be evaluated.
    pub fn enter<'a, A: Access<'a>>(
        &self,
        args: A,
        lookup: &dyn TypeLookup,
        mut copy: impl FnMut(A) -> A,
    ) -> Result<Vec<Kept<A>>, Vec<ValueError>> {
        let env = Env {
            data: args,
            scope: &self.scope,
            lookup,
            sets: &Default::default(),
            element: None,
            exit: None,
        };
        let mut kept: Vec<Kept<A>> = self.parts.iter().map(|_| Kept::Unread).collect();
        let mut errors = Vec::new();
        for (i, g) in self.list.iter().enumerate() {
            let mut failed = |at: usize, kept: &mut Vec<Kept<A>>| {
                if matches!(kept[at], Kept::Unread) {
                    kept[at] = keep(&env, &self.parts[at], &mut copy);
                }
                match &kept[at] {
                    Kept::Failed(e) => Some(e.clone()),
                    _ => None,
                }
            };
            let mut error = None;
            let mut in_force = g.def.when.is_none();
            if let Some(at) = g.gate {
                error = failed(at, &mut kept);
                in_force = matches!(kept[at], Kept::Value(Scalar::Bool(true)));
            }
            if g.gate.is_none() || in_force {
                for r in &g.reads {
                    let e = failed(r.at, &mut kept);
                    if r.always && (r.of_when || in_force) {
                        error = error.or(e);
                    }
                }
            }
            if let Some(e) = error {
                let sensitive = |x: &Expr| reads_sensitive(x, None, &self.scope, lookup);
                let read = Diagnosis {
                    reads_sensitive: sensitive(&g.rule.invariant)
                        || g.rule.when.as_ref().is_some_and(sensitive),
                    ..Default::default()
                };
                errors.push(g.error(i, e, read));
            }
        }
        if errors.is_empty() {
            Ok(kept)
        } else {
            Err(errors)
        }
    }

    /// The problems of the function's value `result`, in its stored form, over
    /// the values `kept` from the entry of the call: `guarantee_violation` for a
    /// guarantee whose invariant is false, at each failing element of an `all()`
    /// over the value, or whose invariant or condition has no answer, and
    /// `guarantee_error` for one whose evaluation fails.
    pub fn check<'a, A: Access<'a>>(
        &self,
        kept: &[Kept<A>],
        result: A,
        lookup: &dyn TypeLookup,
    ) -> Vec<ValueError> {
        let mut list = ErrorList::default();
        for (i, g) in self.list.iter().enumerate() {
            let sets = Default::default();
            let exit = Exit {
                kept,
                result: (result, &self.result),
            };
            let env = Env {
                data: result,
                scope: &self.scope,
                lookup,
                sets: &sets,
                element: None,
                exit: Some(&exit),
            };
            let read = |path: &[Segment]| {
                let mut d = g.rule.diagnose(&env, path);
                for r in &g.reads {
                    let part = &self.parts[r.at];
                    if d.kept.iter().any(|(x, _)| *x == part.expr) {
                        continue;
                    }
                    let shown = if reads_sensitive(&part.value, None, &self.scope, lookup) {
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
                d
            };
            match g.rule.outcome(&env) {
                Ok(Ok(Outcome::Holds)) => {}
                Ok(Ok(Outcome::Violated { paths, total })) => {
                    list.push_violations((&g.def, i), paths, total, "", read);
                }
                Ok(Err(Absent)) => list.push_violations((&g.def, i), vec![vec![]], 1, "", |p| {
                    let mut d = read(p);
                    let whole = match (&g.rule.when, &g.def.when) {
                        (Some(w), Some(l)) if matches!(env.eval(w), Ok(Err(Absent))) => (w, l),
                        _ => (&g.rule.invariant, &g.def.invariant),
                    };
                    d.missing = Some(Box::new(missing(&env, whole.0, whole.1)));
                    d
                }),
                Err(e) => list.push(g.error(i, e, read(&[]))),
            }
        }
        let mut errors = list.into_errors();
        for e in &mut errors {
            if let Some(i) = e.rule_index {
                e.path = self.list[i].path(i);
                if e.code == "rule_violation" {
                    e.code = "guarantee_violation";
                }
            }
        }
        errors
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
/// form, and a vector in a copy that the host holds.
fn keep<'a, A: Access<'a>>(
    env: &Env<'_, A>,
    part: &KeptPart,
    copy: &mut impl FnMut(A) -> A,
) -> Kept<A> {
    let (value, ty, cells) = match env.eval(&part.value) {
        Err(e) => return Kept::Failed(e),
        Ok(Err(Absent)) if env.is_missing(&part.value) => return Kept::Missing,
        Ok(Err(Absent)) => return Kept::Null,
        Ok(Ok(Val::Cells(a, ty))) => (a, ty, true),
        Ok(Ok(Val::R(a, Some(ty)))) if !unwrap_option(ty).is_scalar() => (a, ty, false),
        Ok(Ok(v)) => return env.scalar(v).map_or_else(Kept::Failed, Kept::Value),
    };
    Kept::Held {
        value: copy(value),
        ty: ty.clone(),
        cells,
    }
}

/// Calls `f` with each largest part of `logic` that reads arguments alone and
/// whether a failure of its evaluation makes the guarantee refuse every value,
/// where `always` holds of `logic` and `conjunct` states that `logic` is the
/// guarantee's invariant or an operand of an `&&` that is.
///
/// An operand of `||`, and of `&&` within another operation, can be decided
/// without the part; `if` and `coalesce()` read a branch where a condition
/// selects it; an empty collection reads no condition of `all()` or `any()`; and
/// `is.null()`, `is.na()`, and `is.nan()` answer without a value.
fn each_kept(logic: &Logic, conjunct: bool, always: bool, f: &mut impl FnMut(&Logic, bool)) {
    if reads_arguments_alone(logic) {
        return f(logic, always);
    }
    match logic {
        Logic::Call { op, args } => {
            for (i, a) in args.iter().enumerate() {
                let read = match op {
                    Operator::And => conjunct,
                    Operator::If | Operator::All | Operator::Any => i == 0,
                    Operator::Or
                    | Operator::Coalesce
                    | Operator::IsNull
                    | Operator::IsNa
                    | Operator::IsNan
                    | Operator::IsFinite => false,
                    _ => true,
                };
                each_kept(a, conjunct && *op == Operator::And, always && read, f);
            }
        }
        Logic::Array(items) => items.iter().for_each(|x| each_kept(x, false, always, f)),
        _ => {}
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
    use crate::tree::{Tree, TreeRef};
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
        let ids = json!({"kind": "vec", "element": {"kind": "integer"}});
        let doc = json!({"$ir": 1, "namespace": "p", "functions": [{"name": "f", "params": [
            {"name": "ids", "type": ids},
            {"name": "n", "type": {"kind": "integer"}},
            {"name": "limit", "type": {"kind": "option", "inner": {"kind": "double"}}},
        ], "return_type": ids, "ensures": ensures}]});
        let lookup = crate::rules::NoLookup;
        let doc = crate::ir::IrDocument::from_json(&doc.to_string(), &lookup).unwrap();
        let f = &doc.functions[0];
        let result_type: FieldType = from_value(ids).unwrap();
        let g = Guarantees::compile(&f.ensures, &f.rule_scope(), &result_type, &lookup).unwrap();
        let (args, result) = (Tree::from_value(&args), Tree::from_value(&result));
        let mut copies = 0;
        let kept = g.enter(JsonOf::of(TreeRef::new(&args)), &lookup, |x| {
            copies += 1;
            x
        });
        let (at, errors) = match kept {
            Ok(kept) => (
                format!("exit {copies}"),
                g.check(&kept, JsonOf::of(TreeRef::new(&result)), &lookup),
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
            ["exit 1", "guarantee_violation /ensures/below Absent limit",]
        );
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
        let limited = json!({">": [{"val": ["limit"]}, {"$integer": 0}]});
        assert_eq!(
            one(when(limited), json!([1])),
            ["exit 0", "guarantee_violation /ensures/0 Missing limit > 0"]
        );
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
            match if depth == 0 { 0 } else { self.below(9) } {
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
        ]}]});
        let lookup = crate::rules::NoLookup;
        let doc = crate::ir::IrDocument::from_json(&doc.to_string(), &lookup).unwrap();
        let scope = doc.functions[0].rule_scope();
        let result_type: FieldType = from_value(ids).unwrap();
        let args = [
            json!({"ids": [], "n": 0}),
            json!({"ids": [1, 2], "n": 0, "limit": 1.0}),
        ]
        .map(|a| Tree::from_value(&a));
        let results = [
            json!([]),
            json!([0]),
            json!([1]),
            json!([2, 1, 3]),
            json!([0, 0]),
        ]
        .map(|r| Tree::from_value(&r));
        let mut from = Source(1);
        let (mut compiled, mut refused, mut accepted) = (0, 0, 0);
        for _ in 0..6_000 {
            let mut rule = json!({"invariant": from.test(3, false)});
            if from.below(4) == 0 {
                rule["when"] = from.test(2, false);
            }
            let Ok(def) = from_value::<RuleDef>(rule.clone()) else {
                continue;
            };
            let Ok(marked) = Guarantees::compile(&[def], &scope, &result_type, &lookup) else {
                continue;
            };
            compiled += 1;
            for args in &args {
                let args = JsonOf::of(TreeRef::new(args));
                if marked.enter(args, &lookup, |x| x).is_ok() {
                    accepted += 1;
                    continue;
                }
                refused += 1;
                let mut open = marked.clone();
                open.list[0].gate = None;
                for r in &mut open.list[0].reads {
                    r.always = false;
                }
                let kept = open.enter(args, &lookup, |x| x);
                let kept = kept.expect("an entry without marks refuses only by its condition");
                for r in &results {
                    let errors = open.check(&kept, JsonOf::of(TreeRef::new(r)), &lookup);
                    assert!(!errors.is_empty(), "{rule} holds of {r:?}");
                }
            }
        }
        assert!(
            compiled > 1_000 && refused > 100 && accepted > 500,
            "{compiled} compiled, {refused} refused, {accepted} accepted"
        );
    }
}

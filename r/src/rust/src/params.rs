//! The capture of the parameters of a generic, a trait method, or a typed
//! function: the arguments of `params()`, or a function's formals, to the
//! specifications of the core's builder (`rtemis_r8::ir::build::ParamSpec`).
//! Each parameter is a bare name, `...`, or a name with a default, which is a
//! call of `arg()`, a constant, or another expression. The binding matches
//! the calls of `arg()` and observes each expression; R evaluates what is R
//! code: the calls of type constructors, a `description` or `columns_of` that
//! is no string, and a lookup of the functions that the expressions call,
//! made once. The core decides each parameter and each refusal.

use extendr_api::prelude::*;
use extendr_ffi::{
    CAR, CDR, R_BaseEnv, R_MissingArg, R_NilValue, R_tryEvalSilent, Rf_allocVector, Rf_install,
    Rf_lcons, Rf_protect, Rf_unprotect, SET_VECTOR_ELT, SEXP, SEXPTYPE, TAG, VECTOR_ELT,
};
use rtemis_r8::ir::build::{
    ArgSpec, Boundary, ConstantKind, DefaultSpec, DefaultValue, Observed, ParamSpec, ParamValue,
    ParamsOf, TextSpec, TypeSpec, check_params,
};
use rtemis_r8::ir::{FieldType, Literal, Param, ParamDef};
use rtemis_r8::rules::TypeLookup;

use crate::builders::{Raised, refused_call, type_kind, type_spec};
use crate::fieldtype::{deparse, symbol_name};
use crate::reader::{entries, is_true, member, names_of, one_string};
use crate::rview::{
    RView, attrib_count, inherits, is_null, list_elt, nil, sexptype, strings, xlen,
};
use crate::words::{Called, called, own_words};

/// The classes of an object that is a type.
const TYPE_CLASSES: [&str; 3] = ["r8_type", "r8_field_type", "r8_trait"];

/// The specification of a parameter, whose constant default is an R vector.
pub(crate) type Spec = ParamSpec<RView<'static>>;

/// The elements of a pairlist, by tag: `""` for an element without one.
pub(crate) fn pairs(mut p: SEXP) -> Vec<(String, SEXP)> {
    let mut out = Vec::new();
    unsafe {
        while p != R_NilValue {
            let tag = TAG(p);
            let name = if tag == R_NilValue {
                String::new()
            } else {
                symbol_name(tag)
            };
            out.push((name, CAR(p)));
            p = CDR(p);
        }
    }
    out
}

pub(crate) fn missing() -> SEXP {
    unsafe { R_MissingArg }
}

fn is_call(x: SEXP) -> bool {
    sexptype(x) == SEXPTYPE::LANGSXP
}

pub(crate) fn is_symbol(x: SEXP, name: &str) -> bool {
    sexptype(x) == SEXPTYPE::SYMSXP && symbol_name(x) == name
}

/// A number, a logical, or a string of length 1 without attributes
/// (`is_constant()` in R).
fn is_constant(x: SEXP) -> bool {
    matches!(
        sexptype(x),
        SEXPTYPE::REALSXP | SEXPTYPE::INTSXP | SEXPTYPE::LGLSXP | SEXPTYPE::STRSXP
    ) && xlen(x) == 1
        && attrib_count(x) == 0
}

/// The call `f(args)`, protected by the `Robj`: an argument that is a call or
/// a symbol is passed as `quote(arg)`, so that the helper receives the
/// expression and not its value.
pub(crate) fn call(f: SEXP, args: &[SEXP]) -> Robj {
    unsafe {
        let quote = Rf_install(c"quote".as_ptr());
        let mut tail = nil();
        let mut n = 0;
        for a in args.iter().rev() {
            let a = if matches!(sexptype(*a), SEXPTYPE::LANGSXP | SEXPTYPE::SYMSXP) {
                n += 1;
                Rf_protect(Rf_lcons(quote, Rf_lcons(*a, nil())))
            } else {
                *a
            };
            tail = Rf_protect(Rf_lcons(a, tail));
            n += 1;
        }
        let out = Robj::from_sexp(Rf_lcons(f, tail));
        Rf_unprotect(n);
        out
    }
}

/// `call` evaluated in `env`; `None` where it raises an error.
pub(crate) fn try_eval(call: SEXP, env: SEXP) -> Option<Robj> {
    let mut error = 0;
    let out = crate::rust_stored::unscoped(|| unsafe { R_tryEvalSilent(call, env, &mut error) });
    (error == 0).then(|| unsafe { Robj::from_sexp(out) })
}

/// The list of `xs`, protected by the `Robj`.
fn list_of(xs: &[SEXP]) -> Robj {
    unsafe {
        let l = Rf_protect(Rf_allocVector(SEXPTYPE::VECSXP, xs.len() as isize));
        for (i, x) in xs.iter().enumerate() {
            SET_VECTOR_ELT(l, i as isize, *x);
        }
        let out = Robj::from_sexp(l);
        Rf_unprotect(1);
        out
    }
}

/// What R8 holds of a function that an expression calls: its kind, `"arg"`,
/// `"type"` for a type constructor, or `""`; and the formals of `arg()`.
#[derive(Clone)]
struct Known {
    kind: String,
    formals: Vec<(String, SEXP)>,
}

thread_local! {
    /// What R8 holds of each function met by name, with the function, for the
    /// session; the function and its information are preserved.
    static KNOWN: std::cell::RefCell<Vec<(String, SEXP, Known)>> =
        const { std::cell::RefCell::new(Vec::new()) };
}

/// What R gives the reader: its helpers, and the functions that it compares.
pub(crate) struct Reader {
    pub(crate) env: SEXP,
    helpers: Vec<(String, SEXP)>,
    /// `arg()` of R8.
    pub(crate) arg: SEXP,
    pub(crate) base_c: SEXP,
    base_minus: SEXP,
    /// The functions that the expressions' names call, by name.
    found: Vec<(String, SEXP)>,
    /// The functions that the expressions' `::` calls name, by that text
    /// (`qualified_name()`), each found once in a call, so that another binding of
    /// the name is read by the next call.
    qualified: Vec<([String; 3], SEXP)>,
    /// What R8 holds of each function met, by its address.
    known: Vec<(SEXP, Known)>,
    /// The objects that the reader keeps for its call.
    pub(crate) kept: Vec<Robj>,
    /// The interrupt that a helper caught, after which none runs.
    pub(crate) interrupt: Option<SEXP>,
}

impl Reader {
    /// The reader of the expressions `calls`, written in `env`, with the
    /// helpers `reader` of `param_reader()`: it looks up, once, each function
    /// that they call by a bare name.
    pub(crate) fn new(env: SEXP, reader: SEXP, calls: &[SEXP]) -> Reader {
        let mut r = Reader {
            env,
            arg: member(reader, "arg"),
            base_c: member(reader, "c"),
            base_minus: member(reader, "minus"),
            helpers: entries(reader),
            found: Vec::new(),
            qualified: Vec::new(),
            known: Vec::new(),
            kept: Vec::new(),
            interrupt: None,
        };
        let mut names = Vec::new();
        for e in calls {
            heads(*e, &mut names);
        }
        if !names.is_empty() {
            let wanted = Robj::from(names.clone());
            let found = r.run("lookup", &[unsafe { wanted.get() }, env]);
            r.found = (names.into_iter().enumerate())
                .filter(|(i, _)| *i < xlen(found))
                .map(|(i, n)| (n, unsafe { VECTOR_ELT(found, i as isize) }))
                .collect();
        }
        r
    }

    fn helper(&self, n: &str) -> SEXP {
        self.helpers
            .iter()
            .find(|(k, _)| k == n)
            .map_or_else(nil, |(_, v)| *v)
    }

    /// `f(args)` of the helper `name`, evaluated in the declaring environment;
    /// `NULL` where it raises an error, and from the interrupt that a helper
    /// caught on.
    pub(crate) fn run(&mut self, name: &str, args: &[SEXP]) -> SEXP {
        if self.interrupt.is_some() {
            return nil();
        }
        let c = call(self.helper(name), args);
        let Some(out) = try_eval(unsafe { c.get() }, self.env) else {
            return nil();
        };
        let s = unsafe { out.get() };
        self.kept.push(out);
        if inherits(s, "interrupt") {
            self.interrupt = Some(s);
            return nil();
        }
        s
    }

    /// What R8 holds of the function `f`, which the head `head` of a call gives:
    /// read once in a call, and kept for the session by the head's text and the
    /// function, which the cache preserves, so that its address names it.
    fn known_function(&mut self, f: SEXP, head: SEXP) -> Known {
        let name = &match qualified_name(head) {
            Some(q) => q.concat(),
            None => head_name(head),
        };
        if let Some((_, k)) = self.known.iter().find(|(g, _)| *g == f) {
            return k.clone();
        }
        if !name.is_empty()
            && let Some(k) = KNOWN.with(|c| {
                c.borrow()
                    .iter()
                    .find(|(n, g, _)| n == name && *g == f)
                    .map(|(_, _, k)| k.clone())
            })
        {
            self.known.push((f, k.clone()));
            return k;
        }
        let n = Robj::from(head_name(head));
        let info = self.run("info", &[f, unsafe { n.get() }]);
        let e = entries(info);
        let of = |n: &str| e.iter().find(|(k, _)| k == n).map(|(_, v)| *v);
        let k = Known {
            kind: of("kind").and_then(one_string).unwrap_or_default(),
            formals: of("formals").map(entries).unwrap_or_default(),
        };
        self.known.push((f, k.clone()));
        // An interrupted call gives nothing to keep.
        if !name.is_empty() && !is_null(info) {
            unsafe {
                extendr_ffi::R_PreserveObject(f);
                extendr_ffi::R_PreserveObject(info);
            }
            KNOWN.with(|c| c.borrow_mut().push((name.to_string(), f, k.clone())));
        }
        k
    }

    /// The function that a call's head names (`called_function()` in R).
    pub(crate) fn called_function(&mut self, head: SEXP) -> Option<SEXP> {
        match sexptype(head) {
            SEXPTYPE::CLOSXP | SEXPTYPE::BUILTINSXP | SEXPTYPE::SPECIALSXP => Some(head),
            SEXPTYPE::SYMSXP => {
                let n = symbol_name(head);
                self.found
                    .iter()
                    .find(|(k, _)| *k == n)
                    .map(|(_, f)| *f)
                    .filter(|f| *f != nil())
            }
            SEXPTYPE::LANGSXP
                if is_symbol(unsafe { CAR(head) }, "::")
                    || is_symbol(unsafe { CAR(head) }, ":::") =>
            {
                let name = qualified_name(head);
                if let Some((_, f)) =
                    (self.qualified.iter()).find(|(k, _)| Some(k) == name.as_ref())
                {
                    return Some(*f);
                }
                let env = self.env;
                let f = Some(self.run("qualified", &[head, env])).filter(|f| *f != nil())?;
                self.qualified.extend(name.map(|k| (k, f)));
                Some(f)
            }
            _ => None,
        }
    }

    /// `arg()` and what R8 holds of it, when `e` calls it under any name, or
    /// `None` (`is_arg()` in R). A bare `arg` that names no function where the
    /// parameters are declared is R8's.
    fn arg_call(&mut self, e: SEXP) -> Option<(SEXP, Known)> {
        if !is_call(e) {
            return None;
        }
        let head = unsafe { CAR(e) };
        let f = match self.called_function(head) {
            Some(f) => f,
            None if is_symbol(head, "arg") => self.arg,
            None => return None,
        };
        let k = self.known_function(f, head);
        (k.kind == "arg").then_some((f, k))
    }

    /// Whether `e` calls `arg()`, at any depth (`calls_arg()`).
    fn calls_arg(&mut self, e: SEXP) -> bool {
        if !is_call(e) {
            return false;
        }
        if self.arg_call(e).is_some() {
            return true;
        }
        pairs(unsafe { CDR(e) })
            .into_iter()
            .any(|(_, a)| is_call(a) && self.calls_arg(a))
    }

    /// The value of `e` where the parameters are declared, evaluated once, or
    /// the message of its error.
    fn evaluate(&mut self, e: SEXP) -> std::result::Result<SEXP, String> {
        let env = self.env;
        let res = self.run("evaluate", &[e, env]);
        if sexptype(res) == SEXPTYPE::VECSXP && xlen(res) == 1 {
            Ok(unsafe { VECTOR_ELT(res, 0) })
        } else {
            Err(one_string(res).unwrap_or_default())
        }
    }
}

/// The package, the operator, and the name of a call's head that names a function
/// of a package by two symbols, `R8::arg` or `R8:::arg`; `None` for another head.
pub(crate) fn qualified_name(head: SEXP) -> Option<[String; 3]> {
    if sexptype(head) != SEXPTYPE::LANGSXP {
        return None;
    }
    let parts = std::iter::once(unsafe { CAR(head) })
        .chain(pairs(unsafe { CDR(head) }).into_iter().map(|(_, a)| a))
        .map(|x| (sexptype(x) == SEXPTYPE::SYMSXP).then(|| symbol_name(x)))
        .collect::<Option<Vec<_>>>()?;
    let [op, package, name] = parts.as_slice() else {
        return None;
    };
    (op == "::" || op == ":::").then(|| [package.clone(), op.clone(), name.clone()])
}

/// The name of a call's head that is a symbol, or `""`.
fn head_name(head: SEXP) -> String {
    if sexptype(head) == SEXPTYPE::SYMSXP {
        symbol_name(head)
    } else {
        String::new()
    }
}

/// The names of the symbols that the calls in `e` begin with, at any depth.
fn heads(e: SEXP, out: &mut Vec<String>) {
    if !is_call(e) {
        return;
    }
    let head = unsafe { CAR(e) };
    if sexptype(head) == SEXPTYPE::SYMSXP {
        let n = symbol_name(head);
        if !out.contains(&n) {
            out.push(n);
        }
    } else {
        heads(head, out);
    }
    for (_, a) in pairs(unsafe { CDR(e) }) {
        heads(a, out);
    }
}

/// The arguments that declare parameters, as captured: the specifications
/// that the core checks, and the objects that R keeps of them.
pub(crate) struct Captured {
    /// The specification of each argument.
    pub(crate) spec: Vec<Spec>,
    /// The conditions that R raised.
    pub(crate) raised: Raised,
    /// The objects of each argument.
    objects: Vec<Objects>,
    /// The environment where the parameters are declared.
    env: SEXP,
    /// What the specifications and the objects hold, protected.
    _kept: Vec<Robj>,
}

/// The objects that R keeps of a parameter beside its specification.
#[derive(Default)]
struct Objects {
    /// The type.
    ty: Option<SEXP>,
    /// The default's expression.
    default: Option<SEXP>,
    /// The value of a default that is a constant.
    constant: Option<SEXP>,
    /// The values of `description` and `columns_of`.
    texts: [Option<SEXP>; 2],
}

impl Captured {
    /// The arguments of each call of `arg()` that hold an object refused, by
    /// their paths ([`crate::builders::described()`]).
    pub(crate) fn given(&self) -> Robj {
        let of = |o: &Objects| {
            let parts = [o.ty, o.texts[0], o.texts[1]].map(|x| x.unwrap_or_else(nil));
            let mut l = list_of(&parts);
            let _ = l.set_names(["type", "description", "columns_of"]);
            l
        };
        let each: Vec<Robj> = self.objects.iter().map(of).collect();
        list_of(&each.iter().map(|o| unsafe { o.get() }).collect::<Vec<_>>())
    }
}

/// `(arguments, environment, helpers, formals) -> specifications`: `x`, the
/// arguments of `params()` unevaluated, or a function's `formals`, a
/// pairlist, declared in `env`; `reader` holds the helpers of
/// `param_reader()`, and `type_of` gives the specification of a type object
/// (`type_value()`, or `type_kind()` for a capture that is only checked). The
/// type of every argument is evaluated once, that of an argument after a
/// refused one included. The interrupt of an evaluation, a condition of R,
/// ends the capture.
pub(crate) fn capture(
    x: SEXP,
    env: SEXP,
    reader: SEXP,
    formals: bool,
    type_of: fn(SEXP) -> TypeSpec,
) -> std::result::Result<Captured, Robj> {
    let given = if formals { pairs(x) } else { entries(x) };
    let calls: Vec<SEXP> = given.iter().map(|(_, e)| *e).collect();
    let mut r = Reader::new(env, reader, &calls);
    let declared: Vec<String> = given
        .iter()
        .map(|(n, e)| match n.as_str() {
            "" if sexptype(*e) == SEXPTYPE::SYMSXP => symbol_name(*e),
            _ => n.clone(),
        })
        .collect();
    let mut raised = Raised::new();
    let (mut spec, objects): (Vec<Spec>, Vec<Objects>) = given
        .iter()
        .enumerate()
        .map(|(i, (n, e))| {
            let mut objects = Objects::default();
            let s = match (n.as_str(), *e == missing()) {
                // A formal without a default.
                ("...", true) if formals => ParamSpec::Open,
                (_, true) if formals => ParamSpec::Bare(n.clone()),
                ("", true) => ParamSpec::Empty,
                ("", false) => unnamed(&mut r, *e),
                (_, true) => named(n, ParamValue::Empty),
                (_, false) => {
                    let mut c = Argument {
                        r: &mut r,
                        declared: &declared,
                        path: format!("/{i}/type"),
                        type_of,
                        raised: &mut raised,
                        objects: &mut objects,
                    };
                    named(n, c.value(n, *e))
                }
            };
            (s, objects)
        })
        .unzip();
    write_texts(&mut r, &mut spec, &objects);
    if let Some(interrupt) = r.interrupt {
        return Err(unsafe { Robj::from_sexp(interrupt) });
    }
    Ok(Captured {
        spec,
        raised,
        objects,
        env,
        _kept: r.kept,
    })
}

fn named(name: &str, value: ParamValue<RView<'static>>) -> Spec {
    ParamSpec::Named {
        name: name.to_string(),
        value,
    }
}

/// An argument of `params()` without a name: a string or a symbol, or another
/// expression.
fn unnamed(r: &mut Reader, e: SEXP) -> Spec {
    if sexptype(e) == SEXPTYPE::SYMSXP {
        return match symbol_name(e).as_str() {
            "..." => ParamSpec::OpenSymbol,
            n => ParamSpec::Bare(n.to_string()),
        };
    }
    match one_string(e) {
        Some(s) if s == "..." && is_constant(e) => ParamSpec::Open,
        Some(s) if s == "*" && is_constant(e) => ParamSpec::Closed,
        Some(s) => ParamSpec::Quoted(s),
        // A type is suggested as `n = arg(type)`, which declares it.
        None if visible_type(r, e) => {
            let declared = lang!("arg", Robj::from_sexp(e));
            ParamSpec::Unnamed {
                expr: deparse(unsafe { declared.get() }),
                calls_arg: false,
            }
        }
        None => ParamSpec::Unnamed {
            expr: deparse(e),
            calls_arg: r.calls_arg(e),
        },
    }
}

/// The text of each default, deparsed in one call of R.
fn write_texts(r: &mut Reader, spec: &mut [Spec], objects: &[Objects]) {
    let defaults: Vec<SEXP> = objects.iter().filter_map(|o| o.default).collect();
    if defaults.is_empty() {
        return;
    }
    let list = list_of(&defaults);
    let texts = strings(r.run("texts", &[unsafe { list.get() }]));
    for (d, t) in spec.iter_mut().filter_map(default_mut).zip(texts) {
        d.text = t.map(|t| t.into_owned()).unwrap_or_default();
    }
}

/// The default that an argument gives.
fn default_mut(s: &mut Spec) -> Option<&mut DefaultSpec<RView<'static>>> {
    match s {
        ParamSpec::Named {
            value: ParamValue::Default(d),
            ..
        } => Some(d),
        ParamSpec::Named {
            value: ParamValue::Arg(a),
            ..
        } => a.default.as_mut(),
        _ => None,
    }
}

/// `(call, formals of arg()) -> arguments or message`: the arguments of the
/// call `e` of `arg()`, `f`, which R8 holds as `k`, by the full names of its
/// formals and in their order, the empty ones left out, as `match.call()`
/// gives them: matched here where every name is a full name, and by
/// `match.call()` otherwise, whose error's message a call that does not match
/// gives. An argument that matches no formal, one beyond the formals before
/// `...` or one named by a prefix of a formal after it, keeps its own name,
/// empty for an argument without one, after the others.
fn match_call(
    r: &mut Reader,
    k: &Known,
    f: SEXP,
    e: SEXP,
) -> std::result::Result<Vec<(String, SEXP)>, String> {
    let fmls: Vec<&str> = k.formals.iter().map(|(n, _)| n.as_str()).collect();
    // The formals before `...` take arguments by position.
    let positional = fmls.iter().position(|f| *f == "...").unwrap_or(fmls.len());
    let args = pairs(unsafe { CDR(e) });
    let plain = args.iter().enumerate().all(|(i, (n, a))| {
        *a != missing()
            && !is_symbol(*a, "...")
            && (n.is_empty()
                || (n != "..."
                    && fmls.contains(&n.as_str())
                    && !args[..i].iter().any(|(m, _)| m == n)))
    });
    if plain {
        let mut free = fmls[..positional]
            .iter()
            .copied()
            .filter(|f| !args.iter().any(|(n, _)| n == f));
        let mut out: Vec<(String, SEXP)> = args
            .iter()
            .map(|(n, a)| {
                let to = if n.is_empty() {
                    free.next().unwrap_or_default().to_string()
                } else {
                    n.clone()
                };
                (to, *a)
            })
            .collect();
        out.sort_by_key(|(n, _)| fmls.iter().position(|f| f == n).unwrap_or(fmls.len()));
        return Ok(out);
    }
    let env = r.env;
    let res = r.run("matched", &[f, e, env]);
    if sexptype(res) == SEXPTYPE::STRSXP {
        return Err(one_string(res).unwrap_or_default());
    }
    Ok(entries(res)
        .into_iter()
        .filter(|(_, a)| *a != missing())
        .collect())
}

/// The capture of what one named argument gives its parameter.
struct Argument<'r> {
    r: &'r mut Reader,
    /// The names that the call declares.
    declared: &'r [String],
    /// The path of the argument's type.
    path: String,
    type_of: fn(SEXP) -> TypeSpec,
    raised: &'r mut Raised,
    objects: &'r mut Objects,
}

impl Argument<'_> {
    /// What the parameter `name` is given by the expression `e`. A call of a
    /// bare `arg` that finds another function than R8's is refused by the
    /// binding, whose refusal stands in the place of the core's at the
    /// argument's path.
    fn value(&mut self, name: &str, e: SEXP) -> ParamValue<RView<'static>> {
        let Some((f, k)) = self.r.arg_call(e) else {
            if is_call(e) && is_symbol(unsafe { CAR(e) }, "arg") {
                let word = unsafe { CAR(e) };
                if let Called::Refused(refusal) =
                    called("parameter", name, word, self.r.arg, self.r.env)
                {
                    let path = self.path.trim_end_matches("/type").to_string();
                    self.raised.push((path, unsafe { refusal.get() }));
                    self.r.kept.push(refusal);
                    return ParamValue::Unmatched {
                        condition: String::new(),
                    };
                }
            }
            if self.r.calls_arg(e) {
                return ParamValue::Nested { expr: deparse(e) };
            }
            return ParamValue::Default(self.default(e, true));
        };
        let all = match match_call(self.r, &k, f, e) {
            Ok(all) => all,
            Err(condition) => return ParamValue::Unmatched { condition },
        };
        let formal = |n: &str| n != "..." && k.formals.iter().any(|(f, _)| f == n);
        let take = |n: &str| all.iter().find(|(k, _)| k == n).map(|(_, v)| *v);
        let others = all
            .iter()
            .filter(|(n, _)| !formal(n))
            .map(|(n, v)| (n.clone(), deparse(*v)))
            .collect();
        let description = take("description").map(|e| self.text(e, 0));
        let columns_of = take("columns_of").map(|e| self.text(e, 1));
        let ty = take("type").map(|e| self.ty(e));
        let default = take("default").or_else(|| {
            // A parameter of `optional(T)` without a stated default takes
            // `NULL`, so that `arg(optional(T))` and `arg(optional(T), NULL)`
            // are one declaration. A host other than R states its default.
            let whole = self
                .objects
                .ty
                .is_some_and(crate::fieldtype::is_whole_option);
            whole.then(nil)
        });
        let typed = ty.is_some();
        ParamValue::Arg(Box::new(ArgSpec {
            others,
            ty,
            default: default.map(|e| self.default(e, typed)),
            description,
            columns_of,
        }))
    }

    /// The type that the expression `e` gives. An S7 class becomes its host
    /// class, and an R8 type is registered. R8's words in it are R8's functions,
    /// and a refusal of one stands at the argument's path.
    fn ty(&mut self, mut e: SEXP) -> TypeSpec {
        let ns = unsafe { extendr_ffi::backports::get_closure_env(self.r.arg) };
        // A type constructor of R8 whose call holds no other call has no word to find.
        let single = is_call(e)
            && !pairs(unsafe { CDR(e) }).iter().any(|(_, a)| is_call(*a))
            && self
                .r
                .called_function(unsafe { CAR(e) })
                .is_some_and(|f| self.r.known_function(f, unsafe { CAR(e) }).kind == "type");
        let scanned = match single {
            true => Ok(None),
            false => own_words("type", e, self.r.env, ns),
        };
        match scanned {
            Ok(None) => {}
            Ok(Some(own)) => {
                e = unsafe { own.get() };
                self.r.kept.push(own);
            }
            Err(refusal) => {
                self.raised
                    .push((self.path.clone(), unsafe { refusal.get() }));
                self.r.kept.push(refusal);
                let condition = String::new();
                return TypeSpec::Failed { condition };
            }
        }
        if self.r.calls_arg(e) {
            return TypeSpec::Declaration { expr: deparse(e) };
        }
        let mut x = match self.r.evaluate(e) {
            Ok(x) => x,
            Err(condition) => return TypeSpec::Failed { condition },
        };
        if inherits(x, "r8_type") || crate::position::is_s7(x) {
            let finished = self.r.run("finish", &[x]);
            if inherits(finished, "condition") {
                return type_spec(finished, &self.path, self.raised, self.type_of);
            }
            if xlen(finished) == 1 {
                x = unsafe { VECTOR_ELT(finished, 0) };
            }
        }
        self.objects.ty = Some(x);
        (self.type_of)(x)
    }

    /// The string that the expression `e` gives, evaluated where it is not
    /// one itself, whose value is the text `i` of the objects.
    fn text(&mut self, e: SEXP, i: usize) -> TextSpec {
        self.objects.texts[i] = Some(e);
        if let Some(s) = one_string(e) {
            return TextSpec::Text(s);
        }
        match self.r.evaluate(e) {
            Ok(v) => {
                self.objects.texts[i] = Some(v);
                one_string(v).map_or(TextSpec::Other, TextSpec::Text)
            }
            Err(condition) => TextSpec::Failed { condition },
        }
    }

    /// The default `e`, whose text `write_texts()` writes. It is looked up as
    /// a type where `no_type`: the default of `arg()` without a type may be
    /// one. The lookup of a name forces the argument of a function that calls
    /// `params()`, and that of `pkg::name` loads the package, so that neither
    /// such a default nor the name of a parameter is looked up.
    fn default(&mut self, e: SEXP, no_type: bool) -> DefaultSpec<RView<'static>> {
        let symbol = (sexptype(e) == SEXPTYPE::SYMSXP).then(|| symbol_name(e));
        let parameter = symbol.as_ref().is_some_and(|s| self.declared.contains(s));
        let (value, constant) = constant_value(self.r, e);
        self.objects.default = Some(e);
        self.objects.constant = constant;
        DefaultSpec {
            text: String::new(),
            calls_arg: self.r.calls_arg(e),
            is_type: no_type && !parameter && visible_type(self.r, e),
            symbol,
            value,
        }
    }
}

/// Whether a default is visibly a type: a call of a type constructor, or the
/// name of a type, a field type, or a trait.
fn visible_type(r: &mut Reader, e: SEXP) -> bool {
    let env = r.env;
    if is_call(e) {
        let head = unsafe { CAR(e) };
        let args = pairs(unsafe { CDR(e) });
        if (is_symbol(head, "::") || is_symbol(head, ":::"))
            && args.len() == 2
            && sexptype(args[1].1) == SEXPTYPE::SYMSXP
        {
            let v = r.run("type_object", &[e, env]);
            return is_true(v);
        }
        return match r.called_function(head) {
            Some(f) => r.known_function(f, head).kind == "type",
            None => false,
        };
    }
    if sexptype(e) == SEXPTYPE::SYMSXP {
        let v = r.run("type_object", &[e, env]);
        return is_true(v);
    }
    TYPE_CLASSES.iter().any(|c| inherits(e, c))
}

/// Whether `x` is `-` of a numeric constant.
fn is_signed(r: &mut Reader, x: SEXP) -> bool {
    if !is_call(x) {
        return false;
    }
    let args = pairs(unsafe { CDR(x) });
    args.len() == 1
        && matches!(sexptype(args[0].1), SEXPTYPE::REALSXP | SEXPTYPE::INTSXP)
        && is_constant(args[0].1)
        && r.called_function(unsafe { CAR(x) }) == Some(r.base_minus)
}

/// The kind of the constant `x`, or of the number that `-` negates in it;
/// `None` for `NA`, a logical constant, which is a missing element of any
/// kind.
pub(crate) fn constant_kind(x: SEXP) -> Option<ConstantKind> {
    match sexptype(x) {
        SEXPTYPE::LGLSXP if unsafe { *extendr_ffi::LOGICAL(x) } == i32::MIN => None,
        SEXPTYPE::LGLSXP => Some(ConstantKind::Logical),
        SEXPTYPE::INTSXP => Some(ConstantKind::Integer),
        SEXPTYPE::REALSXP => Some(ConstantKind::Double),
        SEXPTYPE::STRSXP => Some(ConstantKind::Character),
        _ => constant_kind(unsafe { CAR(CDR(x)) }),
    }
}

/// `expression -> value and its object`: a default that is a syntactic
/// constant: a number, a string, a logical, `NULL`, a negated number, or
/// `c()` of unnamed constants, whose kinds the core reads, since `c()`
/// coerces elements of two kinds; any other expression has no object.
pub(crate) fn constant_value(
    r: &mut Reader,
    e: SEXP,
) -> (DefaultValue<RView<'static>>, Option<SEXP>) {
    if is_null(e) {
        return (DefaultValue::Null, Some(e));
    }
    let args = if is_constant(e) || is_signed(r, e) {
        vec![e]
    } else if is_call(e) && r.called_function(unsafe { CAR(e) }) == Some(r.base_c) {
        let args = pairs(unsafe { CDR(e) });
        let constants = args
            .iter()
            .all(|(n, a)| n.is_empty() && (is_constant(*a) || is_signed(r, *a)));
        if constants {
            args.into_iter().map(|(_, a)| a).collect()
        } else {
            Vec::new()
        }
    } else {
        Vec::new()
    };
    if args.is_empty() {
        return (DefaultValue::Expression, None);
    }
    let v = if is_call(e) {
        let Some(v) = try_eval(e, unsafe { R_BaseEnv }) else {
            return (DefaultValue::Expression, None);
        };
        let s = unsafe { v.get() };
        r.kept.push(v);
        s
    } else {
        e
    };
    let value = DefaultValue::Constant {
        value: RView::Whole(v),
        kinds: args.into_iter().filter_map(constant_kind).collect(),
    };
    (value, Some(v))
}

/// The parameters that the arguments of `params()` declare, those of a generic
/// or a trait method, whose first is dispatched on.
///
/// @param x List: The arguments of `params()` unevaluated, by name.
/// @param env Environment: Where the parameters are declared.
/// @param reader List: The helpers that `param_reader()` gives.
/// @return An `r8_params`; the `r8_refused` list of the first refusal; or the
///   condition that R raised at it, or the interrupt that ended the reading.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_read_params(x: Robj, env: Robj, reader: Robj) -> Robj {
    let c = match capture(
        unsafe { x.get() },
        unsafe { env.get() },
        unsafe { reader.get() },
        false,
        type_kind,
    ) {
        Ok(c) => c,
        Err(interrupt) => return interrupt,
    };
    match check_params(&c.spec, ParamsOf::Method, Observed::R) {
        Ok(boundary) => params_list(&c, boundary),
        Err(refusals) => {
            let given = c.given();
            refused_call("", &refusals, &c.raised, &[unsafe { given.get() }])
        }
    }
}

/// `(captured, boundary) -> r8_params`: the parameters that the core
/// accepted: `names` and the members beside it in the order of R's formals,
/// `...` included; `positional`, the count of the parameters before `...`
/// where another parameter follows it, or `NULL`; and `closed`, whether `...`
/// refuses every entry, written `"*"`.
pub(crate) fn params_list(c: &Captured, boundary: Boundary) -> Robj {
    let names: Vec<&str> = c
        .spec
        .iter()
        .map(|s| match s {
            ParamSpec::Bare(n) | ParamSpec::Named { name: n, .. } => n.as_str(),
            _ => "...",
        })
        .collect();
    let arg = |s: &'_ Spec| match s {
        ParamSpec::Named {
            value: ParamValue::Arg(a),
            ..
        } => Some((text_of(&a.description), text_of(&a.columns_of))),
        _ => None,
    };
    let (descriptions, columns_of): (Vec<String>, Vec<String>) =
        c.spec.iter().map(|s| arg(s).unwrap_or_default()).unzip();
    let texts: Vec<&str> = c
        .spec
        .iter()
        .map(|s| match s {
            ParamSpec::Named {
                value: ParamValue::Default(d),
                ..
            } => d.text.as_str(),
            ParamSpec::Named {
                value: ParamValue::Arg(a),
                ..
            } => a.default.as_ref().map_or("", |d| d.text.as_str()),
            _ => "",
        })
        .collect();
    let of = |part: fn(&Objects) -> SEXP| {
        let xs: Vec<SEXP> = c.objects.iter().map(part).collect();
        list_of(&xs)
    };
    let mut formals = of(|o| o.constant.or(o.default).unwrap_or_else(missing));
    let _ = formals.set_names(names.clone());
    let ones: Vec<Robj> = c
        .objects
        .iter()
        .map(|o| o.constant.map_or_else(|| ().into(), |v| list_of(&[v])))
        .collect();
    let constants = list_of(&ones.iter().map(|o| unsafe { o.get() }).collect::<Vec<_>>());
    let positional = boundary.positional.map(|k| k as i32);
    let mut out: Robj = list!(
        names = names,
        formals = formals,
        types = of(|o| o.ty.unwrap_or_else(nil)),
        constants = constants,
        texts = texts,
        descriptions = descriptions,
        columns_of = columns_of,
        positional = positional.map_or_else(|| Robj::from(()), Robj::from),
        closed = boundary.closed,
        env = unsafe { Robj::from_sexp(c.env) }
    )
    .into();
    let _ = out.set_class(["r8_params"]);
    out
}

/// `(parameters, positional, registry) -> r8_params`: the parameters that the
/// core declares of R8's own, as R binds a function of them: `names`, in the
/// order of R's formals, `...` included; `formals`, each declared default in
/// its stored form; `types`, `TRUE` for a parameter with a type; and `closed`,
/// as [`params_list()`] gives them. R8's own parameter without a type has no
/// default but `NULL`, `TRUE`, or `FALSE`.
pub(crate) fn own_params(
    params: &[ParamDef],
    positional: Option<usize>,
    lookup: &dyn TypeLookup,
) -> extendr_api::Result<Robj> {
    let mut order: Vec<Option<&ParamDef>> = params.iter().map(Some).collect();
    // The declaration holds `...` last, and none where the boundary is closed.
    let mut closed = false;
    if let Some(k) = positional {
        let open = order.pop_if(|p| p.is_some_and(|p| p.name() == "..."));
        closed = open.is_none();
        order.insert(k, open.flatten());
    }
    let mut names = Vec::with_capacity(order.len());
    let mut types = Vec::with_capacity(order.len());
    let mut formals = Vec::with_capacity(order.len());
    for p in order {
        let name = p.map_or("...", ParamDef::name);
        names.push(name);
        types.push(
            p.and_then(ParamDef::ty)
                .map_or_else(|| Robj::from(()), |_| true.into()),
        );
        formals.push(match p {
            Some(ParamDef::Full(p)) => own_formal(p, lookup)?,
            _ => unsafe { Robj::from_sexp(missing()) },
        });
    }
    let mut formals = List::from_values(formals);
    formals.set_names(names.clone())?;
    let types = List::from_values(types);
    let mut out: Robj = list!(
        names = names,
        formals = formals,
        types = types,
        closed = closed
    )
    .into();
    out.set_class(["r8_params"])?;
    Ok(out)
}

/// The formal of the parameter `p`: its default in its stored form, `NULL` for
/// one that the function decides, and none for a parameter without a default.
fn own_formal(p: &Param, lookup: &dyn TypeLookup) -> extendr_api::Result<Robj> {
    Ok(match (&p.default, &p.ty) {
        (Some(l), Some(FieldType::AllowMissing { inner }))
            if **l == Literal::Null && inner.is_scalar() =>
        {
            crate::construct::missing_formal(inner)
        }
        (Some(l), Some(ty)) => crate::literal::decode(l, ty, lookup)?,
        _ if p.decided_default => ().into(),
        _ => match p.host_default.as_ref().map(|d| &*d.text) {
            Some("TRUE") => true.into(),
            Some("FALSE") => false.into(),
            Some(_) => ().into(),
            None => unsafe { Robj::from_sexp(missing()) },
        },
    })
}

/// The string that `arg()` took, empty where it took none.
fn text_of(s: &Option<TextSpec>) -> String {
    match s {
        Some(TextSpec::Text(t)) => t.clone(),
        _ => String::new(),
    }
}

/// `(r8_params, reader) -> specifications`: the parameters that
/// `params_list()` wrote, whose arguments the core has checked, each type as
/// `type_of` reads it; none for an object that is no `r8_params`, or that
/// lacks a member of a parameter, as a list of that class made by hand does.
pub(crate) fn specs_of(p: SEXP, type_of: fn(SEXP) -> TypeSpec) -> Vec<Spec> {
    if !inherits(p, "r8_params") {
        return Vec::new();
    }
    let texts = |key: &str| names_of(member(p, key));
    let (types, constants) = (member(p, "types"), member(p, "constants"));
    let closed = is_true(member(p, "closed"));
    let (defaults, descriptions, columns_of) =
        (texts("texts"), texts("descriptions"), texts("columns_of"));
    let names = texts("names");
    let lengths = [
        defaults.len(),
        descriptions.len(),
        columns_of.len(),
        xlen(types),
        xlen(constants),
    ];
    if lengths.iter().any(|&n| n != names.len()) {
        return Vec::new();
    }
    let given = |s: &String| (!s.is_empty()).then(|| TextSpec::Text(s.clone()));
    let mut out = Vec::with_capacity(defaults.len());
    for (i, name) in names.into_iter().enumerate() {
        if name == "..." {
            out.push(if closed {
                ParamSpec::Closed
            } else {
                ParamSpec::Open
            });
            continue;
        }
        let ty = list_elt(types, i);
        let constant = list_elt(constants, i);
        let default = (!defaults[i].is_empty()).then(|| DefaultSpec {
            text: defaults[i].clone(),
            symbol: None,
            calls_arg: false,
            is_type: false,
            value: match (!is_null(constant)).then(|| list_elt(constant, 0)) {
                None => DefaultValue::Expression,
                Some(v) if is_null(v) => DefaultValue::Null,
                Some(v) => DefaultValue::Constant {
                    value: RView::Whole(v),
                    kinds: Vec::new(),
                },
            },
        });
        let a = ArgSpec {
            others: Vec::new(),
            ty: (!is_null(ty)).then(|| type_of(ty)),
            default,
            description: given(&descriptions[i]),
            columns_of: given(&columns_of[i]),
        };
        let bare = a.ty.is_none()
            && a.default.is_none()
            && a.description.is_none()
            && a.columns_of.is_none();
        out.push(if bare {
            ParamSpec::Bare(name)
        } else {
            named(&name, ParamValue::Arg(Box::new(a)))
        });
    }
    out
}

extendr_module! {
    mod params;
    fn r8_read_params;
}

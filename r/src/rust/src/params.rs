//! The reader of the parameters of a generic, a trait method, or a typed
//! function: the arguments of `params()`, or a function's formals. Each
//! parameter is a bare name, `...`, or a name with a default, which is a call
//! of `arg()`, a constant, or another expression. The reader decides each
//! parameter and each refusal; R evaluates what is R code: the calls of type
//! constructors, a `description` or `columns_of` that is no string, and a
//! lookup of the functions that the expressions call, made once.
//!
//! The reader gives an `r8_params`, or a refusal, a list of the message's key
//! and its facts, which R raises with `r8_fail()`, or a condition that an
//! evaluation in R raised, which R signals again.
//!
//! spec: R8/class-system#parameters

use std::ffi::{CStr, CString};

use extendr_api::prelude::*;
use extendr_ffi::{
    CAR, CDR, PRINTNAME, R_BaseEnv, R_CHAR, R_MissingArg, R_NaString, R_NilValue, R_tryEvalSilent,
    Rf_allocVector, Rf_install, Rf_lcons, Rf_protect, Rf_unprotect, SET_VECTOR_ELT, SEXP, SEXPTYPE,
    STRING_ELT, TAG, VECTOR_ELT,
};

use crate::rview::{attr, attrib_count, inherits, sexptype, string_elt, sym_names, xlen};

/// The names that the body R8 generates calls by name, which a parameter does
/// not take (`GENERIC_BODY_CALLS` in R).
const BODY_CALLS: [&str; 9] = [
    ".Call",
    "$",
    "quote",
    "withVisible",
    "invisible",
    "[[",
    "{",
    "<-",
    "if",
];

/// R's reserved words, which `make.names()` changes.
const RESERVED: [&str; 19] = [
    "if",
    "else",
    "repeat",
    "while",
    "function",
    "for",
    "in",
    "next",
    "break",
    "TRUE",
    "FALSE",
    "NULL",
    "Inf",
    "NaN",
    "NA",
    "NA_integer_",
    "NA_real_",
    "NA_character_",
    "NA_complex_",
];

/// The classes of an object that is a type.
const TYPE_CLASSES: [&str; 3] = ["r8_type", "r8_field_type", "r8_trait"];

/// What the reader gives R other than the parameters.
enum Out {
    /// A refusal: the message's key and its facts.
    Refused(&'static str, Vec<(&'static str, Robj)>),
    /// A condition that an evaluation in R raised.
    Raised(Robj),
}

type Res<T> = std::result::Result<T, Out>;

fn refuse<T>(key: &'static str, facts: Vec<(&'static str, Robj)>) -> Res<T> {
    Err(Out::Refused(key, facts))
}

/// A refusal of the parameter `name`, which names it first.
fn refuse_param<T>(name: &str, key: &'static str, mut facts: Vec<(&'static str, Robj)>) -> Res<T> {
    facts.insert(0, ("name", Robj::from(name)));
    refuse(key, facts)
}

/// The name of a symbol.
fn symbol_name(s: SEXP) -> String {
    unsafe { CStr::from_ptr(R_CHAR(PRINTNAME(s))) }
        .to_string_lossy()
        .into_owned()
}

/// The elements of a pairlist, by tag: `""` for an element without one.
fn pairs(mut p: SEXP) -> Vec<(String, SEXP)> {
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

/// The elements of a list, by name: `""` for an element without one.
fn entries(x: SEXP) -> Vec<(String, SEXP)> {
    let names = attr(x, sym_names());
    (0..xlen(x))
        .map(|i| {
            (
                if sexptype(names) == SEXPTYPE::STRSXP {
                    string_elt(names, i)
                        .map(|s| s.into_owned())
                        .unwrap_or_default()
                } else {
                    String::new()
                },
                unsafe { VECTOR_ELT(x, i as isize) },
            )
        })
        .collect()
}

fn missing() -> SEXP {
    unsafe { R_MissingArg }
}

fn nil() -> SEXP {
    unsafe { R_NilValue }
}

fn is_call(x: SEXP) -> bool {
    sexptype(x) == SEXPTYPE::LANGSXP
}

fn is_symbol(x: SEXP, name: &str) -> bool {
    sexptype(x) == SEXPTYPE::SYMSXP && symbol_name(x) == name
}

fn is_true(v: SEXP) -> bool {
    sexptype(v) == SEXPTYPE::LGLSXP && xlen(v) == 1 && unsafe { *extendr_ffi::LOGICAL(v) } == 1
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

/// One string that is not `NA`.
fn one_string(x: SEXP) -> Option<String> {
    (sexptype(x) == SEXPTYPE::STRSXP
        && xlen(x) == 1
        && unsafe { STRING_ELT(x, 0) } != unsafe { R_NaString })
    .then(|| string_elt(x, 0).map(|s| s.into_owned()))
    .flatten()
}

/// The call `f(args)`, protected by the `Robj`: an argument that is a call or
/// a symbol is passed as `quote(arg)`, so that the helper receives the
/// expression and not its value.
fn call(f: SEXP, args: &[SEXP]) -> Robj {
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
fn evaluated(call: SEXP, env: SEXP) -> Option<Robj> {
    let mut error = 0;
    let out = unsafe { R_tryEvalSilent(call, env, &mut error) };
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
struct Reader {
    env: SEXP,
    helpers: Vec<(String, SEXP)>,
    base_c: SEXP,
    base_minus: SEXP,
    /// The functions that the expressions' names call, by name.
    found: Vec<(String, SEXP)>,
    /// What R8 holds of each function met, by its address.
    known: Vec<(SEXP, Known)>,
    /// The objects that the reader keeps for its call.
    kept: Vec<Robj>,
}

impl Reader {
    fn helper(&self, n: &str) -> SEXP {
        self.helpers
            .iter()
            .find(|(k, _)| k == n)
            .map_or_else(nil, |(_, v)| *v)
    }

    /// `f(args)` of the helper `name`, evaluated in the declaring environment;
    /// `NULL` where it raises an error.
    fn run(&mut self, name: &str, args: &[SEXP]) -> SEXP {
        let c = call(self.helper(name), args);
        match evaluated(unsafe { c.get() }, self.env) {
            Some(out) => {
                let s = unsafe { out.get() };
                self.kept.push(out);
                s
            }
            None => nil(),
        }
    }

    fn deparse(&mut self, e: SEXP) -> String {
        let out = self.run("deparse", &[e]);
        one_string(out).unwrap_or_default()
    }

    /// What R8 holds of the function `f`, which the name `name` gives or
    /// `""`: read once in a call, and kept for the session by the name and
    /// the function, which the cache preserves, so that its address names it.
    fn known(&mut self, f: SEXP, name: &str) -> Known {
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
        let n = Robj::from(name);
        let info = self.run("info", &[f, unsafe { n.get() }]);
        let e = entries(info);
        let of = |n: &str| e.iter().find(|(k, _)| k == n).map(|(_, v)| *v);
        let k = Known {
            kind: of("kind").and_then(one_string).unwrap_or_default(),
            formals: of("formals").map(entries).unwrap_or_default(),
        };
        self.known.push((f, k.clone()));
        if !name.is_empty() {
            unsafe {
                extendr_ffi::R_PreserveObject(f);
                extendr_ffi::R_PreserveObject(info);
            }
            KNOWN.with(|c| c.borrow_mut().push((name.to_string(), f, k.clone())));
        }
        k
    }

    /// The function that a call's head names (`called_function()` in R).
    fn called(&mut self, head: SEXP) -> Option<SEXP> {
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
                let env = self.env;
                Some(self.run("qualified", &[head, env])).filter(|f| *f != nil())
            }
            _ => None,
        }
    }

    /// `arg()`, when `e` calls it under any name, or `None` (`is_arg()` in
    /// R).
    fn arg_call(&mut self, e: SEXP) -> Option<Known> {
        if !is_call(e) {
            return None;
        }
        let head = unsafe { CAR(e) };
        let f = self.called(head)?;
        let k = self.known(f, &head_name(head));
        (k.kind == "arg").then_some(k)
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

    /// The value of `e` where the parameters are declared, or the message of
    /// its error.
    fn evaluate(&mut self, e: SEXP) -> std::result::Result<SEXP, String> {
        if let Some(v) = evaluated(e, self.env) {
            let s = unsafe { v.get() };
            self.kept.push(v);
            return Ok(s);
        }
        let env = self.env;
        let res = self.run("evaluate", &[e, env]);
        if sexptype(res) == SEXPTYPE::VECSXP && xlen(res) == 1 {
            Ok(unsafe { VECTOR_ELT(res, 0) })
        } else {
            Err(one_string(res).unwrap_or_default())
        }
    }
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

/// The parameters of a generic, a trait method, or a typed function.
///
/// @param x Pairlist or list: A function's formals, or the arguments of
///   `params()` unevaluated, by name.
/// @param env Environment: Where the parameters are declared.
/// @param reader List: The helpers that `param_reader()` gives.
/// @param generic Logical: The parameters are a generic's, whose first is
///   dispatched on; a function's may be none, and begin with `...`.
/// @param formals Logical: `x` is a function's formals.
/// @return An `r8_params`; a refusal, a list of `.key` and the facts, of class
///   `r8_param_refusal`; or a condition.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_read_params(x: Robj, env: Robj, reader: Robj, generic: bool, formals: bool) -> Robj {
    let out = read(
        unsafe { x.get() },
        unsafe { env.get() },
        unsafe { reader.get() },
        generic,
        formals,
    );
    match out {
        Ok(p) => p,
        Err(Out::Raised(c)) => c,
        Err(Out::Refused(key, facts)) => {
            let mut names = vec![".key"];
            let mut values = vec![Robj::from(key)];
            for (k, v) in facts {
                names.push(k);
                values.push(v);
            }
            let mut l: Robj = List::from_names_and_values(names, values)
                .map(Into::into)
                .unwrap_or_else(|_| ().into());
            let _ = l.set_class(["r8_param_refusal"]);
            l
        }
    }
}

/// A parameter read.
struct Param {
    name: String,
    ty: SEXP,
    default: Option<SEXP>,
    type_default: bool,
    description: String,
    columns_of: String,
}

fn read(x: SEXP, env: SEXP, reader: SEXP, generic: bool, formals: bool) -> Res<Robj> {
    let helpers = entries(reader);
    let base = |n: &str| {
        helpers
            .iter()
            .find(|(k, _)| k == n)
            .map_or_else(nil, |(_, v)| *v)
    };
    let mut r = Reader {
        env,
        base_c: base("c"),
        base_minus: base("minus"),
        helpers: helpers.clone(),
        found: Vec::new(),
        known: Vec::new(),
        kept: Vec::new(),
    };
    let dots = Robj::from("...");
    // Each parameter as `params()` gives it: its name as given, `""` for one
    // without, and its expression; formals give the dots as `"..."` and a bare
    // name as its symbol.
    let given: Vec<(String, SEXP)> = if formals {
        pairs(x)
            .into_iter()
            .map(|(n, v)| {
                if n == "..." {
                    (String::new(), unsafe { dots.get() })
                } else if v == missing() {
                    let s = CString::new(n.as_str()).unwrap_or_default();
                    (String::new(), unsafe { Rf_install(s.as_ptr()) })
                } else {
                    (n, v)
                }
            })
            .collect()
    } else {
        entries(x)
    };
    // The functions that the expressions call, looked up once.
    let mut names = Vec::new();
    for (_, e) in &given {
        heads(*e, &mut names);
    }
    if !names.is_empty() {
        let wanted = Robj::from(names.clone());
        let found = r.run("lookup", &[unsafe { wanted.get() }, env]);
        r.found = names
            .iter()
            .enumerate()
            .map(|(i, n)| {
                let f = if xlen(found) > i {
                    unsafe { VECTOR_ELT(found, i as isize) }
                } else {
                    nil()
                };
                (n.clone(), f)
            })
            .collect();
    }
    let n = given.len();
    if n == 0 && generic {
        return refuse("read_params_params_declares_at", Vec::new());
    }
    let mut nms = Vec::with_capacity(n);
    for (i, (g, e)) in given.iter().enumerate() {
        nms.push(param_name(&mut r, g, *e, i + 1, false)?);
    }
    // The boundary of the positional parameters: `"*"`, which R writes as an
    // empty `...` that refuses every entry, or `...` before another
    // parameter, whose entries the methods or the body take.
    // spec: R8/class-system#keyword-only-parameters
    let stars: Vec<usize> = (0..n).filter(|&i| nms[i] == "*").collect();
    let closed = !stars.is_empty();
    if stars.len() > 1 {
        return refuse("read_params_boundary_twice", Vec::new());
    }
    if let Some(&k) = stars.first() {
        if nms.iter().any(|a| a == "...") {
            return refuse("read_params_boundary_dots", Vec::new());
        }
        if k + 1 == n {
            return refuse("read_params_boundary_last", Vec::new());
        }
        nms[k] = "...".to_string();
    }
    let positional = nms.iter().position(|a| a == "...").filter(|&k| k + 1 < n);
    if generic && nms.first().is_some_and(|f| f == "...") {
        return refuse("read_params_first_parameter_is", Vec::new());
    }
    for (i, a) in nms.iter().enumerate() {
        if nms[..i].contains(a) {
            return refuse(
                "read_params_parameter",
                vec![("nms", Robj::from(a.as_str()))],
            );
        }
    }
    let mut params: Vec<Param> = nms
        .iter()
        .map(|name| Param {
            name: name.clone(),
            ty: nil(),
            default: None,
            type_default: false,
            description: String::new(),
            columns_of: String::new(),
        })
        .collect();
    for (i, (g, e)) in given.iter().enumerate() {
        if !g.is_empty() {
            read_param(&mut r, &mut params[i], *e)?;
        }
    }
    // The defaults: checked, deparsed, and their constants.
    let mut formals_out: Vec<SEXP> = vec![missing(); n];
    let mut constants: Vec<Option<SEXP>> = vec![None; n];
    let mut with_text: Vec<usize> = Vec::new();
    for i in 0..n {
        let Some(e) = params[i].default else { continue };
        if !params[i].type_default && visible_type(&mut r, e, &nms) {
            let expr = r.deparse(e);
            return refuse_param(
                &params[i].name,
                "param_default_is_type",
                vec![("expr", Robj::from(expr))],
            );
        }
        formals_out[i] = e;
        with_text.push(i);
        if let Some(c) = constant_value(&mut r, e)? {
            formals_out[i] = c;
            constants[i] = Some(c);
        }
    }
    let mut texts = vec![String::new(); n];
    if !with_text.is_empty() {
        let defaults: Vec<SEXP> = with_text
            .iter()
            .map(|&i| params[i].default.unwrap_or_else(nil))
            .collect();
        let list = list_of(&defaults);
        let out = r.run("texts", &[unsafe { list.get() }]);
        for (j, &i) in with_text.iter().enumerate() {
            texts[i] = string_elt(out, j)
                .map(|s| s.into_owned())
                .unwrap_or_default();
        }
        r.kept.push(list);
    }
    let out = params_list(
        &params,
        &formals_out,
        &constants,
        &texts,
        (positional, closed),
        env,
    );
    drop(dots);
    Ok(out)
}

/// The `r8_params` of the parameters read: `names` and the members beside it
/// in the order of R's formals, `...` included; `positional`, the count of
/// the parameters before `...` where another parameter follows it, or `NULL`;
/// and `closed`, whether `...` refuses every entry, written `"*"`.
fn params_list(
    params: &[Param],
    formals: &[SEXP],
    constants: &[Option<SEXP>],
    texts: &[String],
    (positional, closed): (Option<usize>, bool),
    env: SEXP,
) -> Robj {
    let names: Vec<&str> = params.iter().map(|p| p.name.as_str()).collect();
    let mut fmls = list_of(formals);
    let _ = fmls.set_names(names.clone());
    let types = list_of(&params.iter().map(|p| p.ty).collect::<Vec<_>>());
    let ones: Vec<Robj> = constants
        .iter()
        .map(|c| match c {
            Some(c) => list_of(&[*c]),
            None => ().into(),
        })
        .collect();
    let constants = list_of(&ones.iter().map(|o| unsafe { o.get() }).collect::<Vec<_>>());
    let out = List::from_names_and_values(
        [
            "names",
            "formals",
            "types",
            "constants",
            "texts",
            "descriptions",
            "columns_of",
            "positional",
            "closed",
            "env",
        ],
        [
            Robj::from(names),
            fmls,
            types,
            constants,
            Robj::from(texts.to_vec()),
            Robj::from(
                params
                    .iter()
                    .map(|p| p.description.as_str())
                    .collect::<Vec<_>>(),
            ),
            Robj::from(
                params
                    .iter()
                    .map(|p| p.columns_of.as_str())
                    .collect::<Vec<_>>(),
            ),
            positional.map_or_else(|| Robj::from(()), |k| Robj::from(k as i32)),
            Robj::from(closed),
            unsafe { Robj::from_sexp(env) },
        ],
    );
    let mut out: Robj = out.map(Into::into).unwrap_or_else(|_| ().into());
    let _ = out.set_class(["r8_params"]);
    out
}

/// Whether `make.names()` keeps the name `n`.
fn syntactic(r: &mut Reader, n: &str) -> bool {
    if !n.is_ascii() || n.starts_with("..") {
        let s = Robj::from(n);
        let out = r.run("name_ok", &[unsafe { s.get() }]);
        return is_true(out);
    }
    let starts = match n.chars().next() {
        Some(c) if c.is_ascii_alphabetic() => true,
        Some('.') => !n[1..].starts_with(|c: char| c.is_ascii_digit()),
        _ => false,
    };
    starts
        && n.chars()
            .all(|c| c.is_ascii_alphanumeric() || c == '.' || c == '_')
        && !RESERVED.contains(&n)
}

/// The name of a parameter (`param_name()` in R): `g` as given, or the name
/// that an argument without one gives.
fn param_name(r: &mut Reader, g: &str, e: SEXP, i: usize, symbol: bool) -> Res<String> {
    let empty = !symbol && e == missing();
    if !g.is_empty() {
        if g == "..." {
            return refuse("param_name_takes_no_type", Vec::new());
        }
        if g.starts_with(".r8_") {
            return refuse(
                "param_name_reserved_names_that",
                vec![("given", Robj::from(g))],
            );
        }
        if !syntactic(r, g) {
            return refuse("param_name_not_parameter_s", vec![("given", Robj::from(g))]);
        }
        if BODY_CALLS.contains(&g) {
            return refuse(
                "param_name_reserved_body_typed",
                vec![("given", Robj::from(g))],
            );
        }
        if empty {
            return refuse_param(g, "param_bare_name", Vec::new());
        }
        return Ok(g.to_string());
    }
    if empty {
        return refuse("param_name_argument", vec![("i", Robj::from(i as i32))]);
    }
    if is_constant(e) && sexptype(e) == SEXPTYPE::STRSXP {
        match one_string(e).as_deref() {
            Some("...") => return Ok("...".to_string()),
            Some("*") => return Ok("*".to_string()),
            _ => {}
        }
    }
    if is_symbol(e, "...") {
        return refuse("param_name_params_takes_as", Vec::new());
    }
    if sexptype(e) == SEXPTYPE::SYMSXP {
        return param_name(r, &symbol_name(e), e, 1, true);
    }
    if sexptype(e) == SEXPTYPE::STRSXP && one_string(e).is_some() {
        return refuse(
            "param_name_params_takes_parameter",
            vec![("e", unsafe { Robj::from_sexp(e) })],
        );
    }
    let expr = r.deparse(e);
    let typed = r.calls_arg(e);
    refuse(
        "params_unnamed",
        vec![
            ("i", Robj::from(i as i32)),
            ("expr", Robj::from(expr)),
            ("typed", Robj::from(typed)),
        ],
    )
}

/// The arguments of the call `e` of `arg()`, `k`, by the full names of
/// its formals and in their order, the empty ones left out, as `match.call()`
/// gives them: matched here where every name is a full name, and by
/// `match.call()` otherwise. An argument that matches no formal, one beyond
/// the formals before `...` or one named by a prefix of a formal after it,
/// keeps its own name, empty for an argument without one, after the others.
fn matched(r: &mut Reader, k: &Known, f: SEXP, e: SEXP, name: &str) -> Res<Vec<(String, SEXP)>> {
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
        let condition = one_string(res).unwrap_or_default();
        return refuse_param(
            name,
            "param_failed",
            vec![("condition", Robj::from(condition))],
        );
    }
    Ok(entries(res)
        .into_iter()
        .filter(|(_, a)| *a != missing())
        .collect())
}

/// A named parameter (`read_param()` in R).
fn read_param(r: &mut Reader, p: &mut Param, e: SEXP) -> Res<()> {
    let name = p.name.clone();
    let Some(k) = r.arg_call(e) else {
        if r.calls_arg(e) {
            let expr = r.deparse(e);
            return refuse_param(&name, "param_arg_alone", vec![("expr", Robj::from(expr))]);
        }
        p.default = Some(e);
        return Ok(());
    };
    let f = r.called(unsafe { CAR(e) }).unwrap_or_else(nil);
    let all = matched(r, &k, f, e, &name)?;
    // arg(type, default) takes its type and default by position, and
    // `description` and `columns_of`, after its `...`, by their full names.
    let keyword: Vec<&str> = k
        .formals
        .iter()
        .map(|(n, _)| n.as_str())
        .skip_while(|n| *n != "...")
        .skip(1)
        .collect();
    let formal = |n: &str| n != "..." && k.formals.iter().any(|(f, _)| f == n);
    if let Some((given, v)) = all.iter().find(|(n, _)| !formal(n)) {
        // The parameter that the argument stands for: the one its name
        // begins, or, for an argument without a name, the first that the
        // call leaves free.
        let arg = if given.is_empty() {
            keyword.iter().find(|f| !all.iter().any(|(n, _)| n == *f))
        } else {
            keyword.iter().find(|f| f.starts_with(given.as_str()))
        };
        let expr = r.deparse(*v);
        return match arg {
            Some(a) => refuse_param(
                &name,
                "param_positional",
                vec![("arg", Robj::from(*a)), ("expr", Robj::from(expr))],
            ),
            None => {
                let condition = if given.is_empty() {
                    format!("`{expr}` follows the parameters of arg().")
                } else {
                    format!("`{given}` is not a parameter of arg().")
                };
                refuse_param(
                    &name,
                    "param_failed",
                    vec![("condition", Robj::from(condition))],
                )
            }
        };
    }
    let take = |n: &str| all.iter().find(|(k, _)| k == n).map(|(_, v)| *v);
    let default = take("default").or_else(|| {
        k.formals
            .iter()
            .find(|(n, _)| n == "default")
            .map(|(_, v)| *v)
            .filter(|v| *v != missing())
    });
    p.description = match take("description") {
        None => String::new(),
        Some(d) => description(r, &name, d)?,
    };
    p.columns_of = match take("columns_of") {
        None => String::new(),
        Some(c) => columns_of(r, &name, c)?,
    };
    if let Some(d) = default
        && r.calls_arg(d)
    {
        return refuse_param(&name, "param_default_calls_arg", Vec::new());
    }
    let type_args: Vec<(String, SEXP)> = all
        .iter()
        .filter(|(n, _)| !["default", "description", "columns_of"].contains(&n.as_str()))
        .cloned()
        .collect();
    if type_args.is_empty() {
        if default.is_none() && p.description.is_empty() && p.columns_of.is_empty() {
            return refuse_param(&name, "param_arg_empty", Vec::new());
        }
        p.default = default;
        p.type_default = true;
        return Ok(());
    }
    for (_, a) in &type_args {
        if is_call(*a) && r.calls_arg(*a) {
            let expr = r.deparse(*a);
            return refuse_param(
                &name,
                "param_type_declares",
                vec![("expr", Robj::from(expr))],
            );
        }
    }
    let type_call: SEXP = type_args
        .iter()
        .find(|(n, _)| n == "type")
        .map_or_else(nil, |(_, v)| *v);
    let ty = match r.evaluate(type_call) {
        Ok(t) => t,
        Err(condition) => {
            return refuse_param(
                &name,
                "param_failed",
                vec![("condition", Robj::from(condition))],
            );
        }
    };
    // An S7 class becomes its host class, and an R8 type is registered.
    let s7 = ["S7_class", "S7_union", "S7_base_class", "S7_S3_class"]
        .iter()
        .any(|c| inherits(ty, c));
    let done = if s7 || inherits(ty, "r8_type") {
        r.run("finish", &[ty])
    } else {
        nil()
    };
    if inherits(done, "condition") {
        return Err(Out::Raised(unsafe { Robj::from_sexp(done) }));
    }
    let ty = if sexptype(done) == SEXPTYPE::VECSXP && xlen(done) == 1 {
        unsafe { VECTOR_ELT(done, 0) }
    } else {
        ty
    };
    if inherits(ty, "r8_trait") {
        let trait_name = entries(ty)
            .into_iter()
            .find(|(k, _)| k == "name")
            .and_then(|(_, v)| one_string(v))
            .unwrap_or_default();
        return refuse_param(
            &name,
            "param_trait_dyn",
            vec![("trait_name", Robj::from(trait_name))],
        );
    }
    if !inherits(ty, "r8_type") && !inherits(ty, "r8_field_type") {
        return refuse_param(&name, "param_type_kind", Vec::new());
    }
    p.ty = ty;
    p.default = default;
    Ok(())
}

/// A parameter's description: a string, or an expression of one.
fn description(r: &mut Reader, name: &str, e: SEXP) -> Res<String> {
    if let Some(s) = one_string(e) {
        return Ok(s);
    }
    let v = match r.evaluate(e) {
        Ok(v) => v,
        Err(condition) => {
            return refuse_param(
                name,
                "param_failed",
                vec![("condition", Robj::from(condition))],
            );
        }
    };
    match one_string(v) {
        Some(s) => Ok(s),
        None => refuse_param(name, "param_description", Vec::new()),
    }
}

/// The parameter whose columns a parameter names: a string, or an expression
/// of one.
fn columns_of(r: &mut Reader, name: &str, e: SEXP) -> Res<String> {
    if let Some(s) = one_string(e).filter(|s| !s.is_empty()) {
        return Ok(s);
    }
    let v = match r.evaluate(e) {
        Ok(v) => v,
        Err(condition) => {
            return refuse_param(
                name,
                "param_failed",
                vec![("condition", Robj::from(condition))],
            );
        }
    };
    match one_string(v).filter(|s| !s.is_empty()) {
        Some(s) => Ok(s),
        None => refuse_param(name, "param_columns_of_name", Vec::new()),
    }
}

/// Whether a default is visibly a type: a call of a type constructor, or the
/// name of a type, a field type, or a trait (`is_visible_type()` in R).
fn visible_type(r: &mut Reader, e: SEXP, nms: &[String]) -> bool {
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
        return match r.called(head) {
            Some(f) => r.known(f, &head_name(head)).kind == "type",
            None => false,
        };
    }
    if sexptype(e) == SEXPTYPE::SYMSXP {
        if nms.contains(&symbol_name(e)) {
            return false;
        }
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
        && r.called(unsafe { CAR(x) }) == Some(r.base_minus)
}

/// The value of a default that is a syntactic constant: a number, a string,
/// a logical, `NULL`, a negated number, or `c()` of unnamed constants of one
/// kind (`constant_value()` in R); `None` for another expression.
fn constant_value(r: &mut Reader, e: SEXP) -> Res<Option<SEXP>> {
    if e == nil() || is_constant(e) {
        return Ok(Some(e));
    }
    let value = |e: SEXP, r: &mut Reader| -> SEXP {
        match evaluated(e, unsafe { R_BaseEnv }) {
            Some(v) => {
                let s = unsafe { v.get() };
                r.kept.push(v);
                s
            }
            None => nil(),
        }
    };
    if is_signed(r, e) {
        return Ok(Some(value(e, r)));
    }
    if !is_call(e) {
        return Ok(None);
    }
    let args = pairs(unsafe { CDR(e) });
    if args.is_empty()
        || args.iter().any(|(n, _)| !n.is_empty())
        || r.called(unsafe { CAR(e) }) != Some(r.base_c)
    {
        return Ok(None);
    }
    for (_, a) in &args {
        if !(is_constant(*a) || is_signed(r, *a)) {
            return Ok(None);
        }
    }
    // A constant vector is of one kind: c(1L, TRUE) is an expression, which a
    // call evaluates, not a value that c() coerces; NA, a logical constant, is
    // a missing element of any kind.
    let mut kinds: Vec<&'static str> = Vec::new();
    for (_, a) in &args {
        let kind = match sexptype(*a) {
            SEXPTYPE::LGLSXP if unsafe { *extendr_ffi::LOGICAL(*a) } == i32::MIN => continue,
            SEXPTYPE::LGLSXP => "logical",
            SEXPTYPE::INTSXP => "integer",
            SEXPTYPE::REALSXP => "double",
            SEXPTYPE::STRSXP => "character",
            // `-` of a number keeps its kind.
            _ => match sexptype(pairs(unsafe { CDR(*a) })[0].1) {
                SEXPTYPE::INTSXP => "integer",
                _ => "double",
            },
        };
        if !kinds.contains(&kind) {
            kinds.push(kind);
        }
    }
    if kinds.len() > 1 && !kinds.iter().all(|k| *k == "integer" || *k == "double") {
        let expr = r.deparse(e);
        return refuse(
            "default_mixes_kinds",
            vec![("expr", Robj::from(expr)), ("kinds", Robj::from(kinds))],
        );
    }
    Ok(Some(value(e, r)))
}

extendr_module! {
    mod params;
    fn r8_read_params;
}

//! The reader of a typed function's parameters from its formals, which
//! `function_params()` calls first: a parameter that is a bare name, `...`, a constant
//! default, or a call of `arg()` or a shorthand whose arguments are matched by
//! full names and positions, whose `description` and `columns_of` are strings,
//! and whose `default` is a constant. R evaluates each call of a type
//! constructor, one lookup of the functions called, and one deparse of the
//! defaults. Any other parameter gives `NULL`, and `read_params()` reads the
//! function, with its refusals.
//!
//! spec: R8/class-system#parameters

use std::ffi::CStr;

use extendr_api::prelude::*;
use extendr_ffi::{
    CAR, CDR, PRINTNAME, R_CHAR, R_MissingArg, R_NaString, R_NilValue, R_tryEvalSilent,
    Rf_allocVector, Rf_install, Rf_lcons, Rf_protect, Rf_unprotect, SET_TAG, SET_VECTOR_ELT, SEXP,
    SEXPTYPE, STRING_ELT, TAG, VECTOR_ELT,
};

use crate::rview::{attr, attrib_count, inherits, sexptype, string_elt, sym_names, xlen};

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

/// The elements of a named list.
fn entries(x: SEXP) -> Vec<(String, SEXP)> {
    let names = attr(x, sym_names());
    (0..xlen(x))
        .map(|i| {
            (
                string_elt(names, i)
                    .map(|s| s.into_owned())
                    .unwrap_or_default(),
                unsafe { VECTOR_ELT(x, i as isize) },
            )
        })
        .collect()
}

/// Whether `x` is a constant that a default may be: `NULL`, or a number, a
/// logical, or a string of length 1 without attributes.
fn is_constant(x: SEXP) -> bool {
    match sexptype(x) {
        SEXPTYPE::NILSXP => true,
        SEXPTYPE::REALSXP | SEXPTYPE::INTSXP | SEXPTYPE::LGLSXP | SEXPTYPE::STRSXP => {
            xlen(x) == 1 && attrib_count(x) == 0
        }
        _ => false,
    }
}

/// One string that is not `NA`, in ASCII; another string takes the full
/// reader, which reads its encoding.
fn one_string(x: SEXP) -> Option<String> {
    if sexptype(x) != SEXPTYPE::STRSXP
        || xlen(x) != 1
        || unsafe { STRING_ELT(x, 0) } == unsafe { R_NaString }
    {
        return None;
    }
    string_elt(x, 0)
        .map(|s| s.into_owned())
        .filter(|s| s.is_ascii())
}

/// Whether a name of a parameter is one that the full reader admits without a
/// question: a syntactic name, not reserved by the generated body.
fn plain_name(n: &str) -> bool {
    const BODY: [&str; 3] = ["quote", "withVisible", "invisible"];
    let mut chars = n.chars();
    chars
        .next()
        .is_some_and(|c| c.is_ascii_alphabetic() || (c == '.' && !n.starts_with(".r8_")))
        && n.chars()
            .all(|c| c.is_ascii_alphanumeric() || c == '.' || c == '_')
        && !n
            .chars()
            .nth(1)
            .is_some_and(|c| n.starts_with('.') && c.is_ascii_digit())
        && !BODY.contains(&n)
}

/// Whether an expression calls a function named as a shorthand of `arg()`.
fn names_a_shorthand(e: SEXP, shorthands: &[String]) -> bool {
    if sexptype(e) != SEXPTYPE::LANGSXP {
        return false;
    }
    let head = unsafe { CAR(e) };
    if sexptype(head) == SEXPTYPE::SYMSXP && shorthands.contains(&symbol_name(head)) {
        return true;
    }
    pairs(unsafe { CDR(e) })
        .iter()
        .any(|(_, a)| names_a_shorthand(*a, shorthands))
}

/// `f(args)` evaluated in `env`; `None` where it raises an error.
fn evaluated(call: SEXP, env: SEXP) -> Option<Robj> {
    let mut error = 0;
    let out = unsafe { R_tryEvalSilent(call, env, &mut error) };
    (error == 0).then(|| unsafe { Robj::from_sexp(out) })
}

/// The call `f(a, b)` of an R function of two arguments.
fn call2(f: SEXP, a: SEXP, b: SEXP) -> Robj {
    unsafe {
        let call = Rf_protect(Rf_lcons(f, Rf_lcons(a, Rf_lcons(b, R_NilValue))));
        let r = Robj::from_sexp(call);
        Rf_unprotect(1);
        r
    }
}

/// A parameter read.
struct Read {
    name: String,
    formal: SEXP,
    ty: SEXP,
    constant: Option<SEXP>,
    description: String,
    columns_of: String,
}

/// The parameters of a function from its formals, as `read_params()` gives
/// them, or `NULL` where a parameter takes the full reader.
///
/// @param formals Pairlist: The function's formals.
/// @param env Environment: The function's environment.
/// @param reader List: `names`, the names of `arg()` and its shorthands;
///   `lookup`, a function of names and an environment that gives `found`, the
///   function of each name or `NULL`, and `shorthands`, for each name that is
///   a shorthand's, the shorthand (`fn`), its `formals`, and its type
///   `constructor`, `NULL` for `arg()`; and `texts`, a function that deparses
///   a list of defaults.
/// @return An `r8_params`, or `NULL`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_read_params(formals: Robj, env: Robj, reader: Robj) -> Robj {
    read(unsafe { formals.get() }, unsafe { env.get() }, unsafe {
        reader.get()
    })
    .unwrap_or_else(|| ().into())
}

fn read(formals: SEXP, env: SEXP, reader: SEXP) -> Option<Robj> {
    let reader = entries(reader);
    let part = |n: &str| reader.iter().find(|(k, _)| k == n).map(|(_, v)| *v);
    let names: Vec<String> = crate::rview::strings(part("names")?)
        .into_iter()
        .map(|s| s.map(|s| s.into_owned()).unwrap_or_default())
        .collect();
    let params = pairs(formals);
    let missing = unsafe { R_MissingArg };
    // The functions that the defaults call, looked up once.
    let heads: Vec<String> = params
        .iter()
        .filter(|(_, v)| {
            sexptype(*v) == SEXPTYPE::LANGSXP && sexptype(unsafe { CAR(*v) }) == SEXPTYPE::SYMSXP
        })
        .map(|(_, v)| symbol_name(unsafe { CAR(*v) }))
        .collect();
    if params.is_empty() {
        return None;
    }
    let looked: Robj = if heads.is_empty() {
        ().into()
    } else {
        let wanted = Robj::from(heads.clone());
        let call = call2(part("lookup")?, unsafe { wanted.get() }, env);
        evaluated(unsafe { call.get() }, env)?
    };
    // Each head with the function found and what the reader takes of the
    // shorthand of its name.
    let found: Vec<(String, SEXP, SEXP)> = heads
        .iter()
        .enumerate()
        .map(|(i, h)| unsafe {
            let l = looked.get();
            (
                h.clone(),
                VECTOR_ELT(VECTOR_ELT(l, 0), i as isize),
                VECTOR_ELT(VECTOR_ELT(l, 1), i as isize),
            )
        })
        .collect();
    let mut kept: Vec<Robj> = Vec::new();
    let mut read: Vec<Read> = Vec::with_capacity(params.len());
    for (name, value) in &params {
        let (name, value) = (name.clone(), *value);
        if name == "..." {
            read.push(Read {
                name,
                formal: missing,
                ty: unsafe { R_NilValue },
                constant: None,
                description: String::new(),
                columns_of: String::new(),
            });
            continue;
        }
        if !plain_name(&name) {
            return None;
        }
        if value == missing || is_constant(value) {
            read.push(Read {
                name,
                formal: value,
                ty: unsafe { R_NilValue },
                constant: (value != missing).then_some(value),
                description: String::new(),
                columns_of: String::new(),
            });
            continue;
        }
        if sexptype(value) != SEXPTYPE::LANGSXP
            || sexptype(unsafe { CAR(value) }) != SEXPTYPE::SYMSXP
        {
            return None;
        }
        let head = symbol_name(unsafe { CAR(value) });
        let (_, f, info) = found.iter().find(|(h, _, _)| *h == head)?;
        // The function called is R8's shorthand of that name, by identity.
        let info = entries(*info);
        let of = |k: &str| info.iter().find(|(n, _)| n == k).map(|(_, v)| *v);
        if of("fn")? != *f {
            return None;
        }
        let shorthand = &head;
        let constructor = of("constructor")?;
        let formals_of = entries(of("formals")?);
        let fmls: Vec<&str> = formals_of.iter().map(|(k, _)| k.as_str()).collect();
        // The arguments by the full names of their formals.
        let args = pairs(unsafe { CDR(value) });
        let mut by_name: Vec<(String, SEXP)> = Vec::with_capacity(args.len());
        let mut free = fmls
            .iter()
            .filter(|f| !args.iter().any(|(n, _)| n.as_str() == **f));
        for (n, a) in &args {
            if *a == missing
                || (sexptype(*a) == SEXPTYPE::SYMSXP && symbol_name(*a) == "...")
                || names_a_shorthand(*a, &names)
            {
                return None;
            }
            if n.is_empty() {
                let to = free.next()?;
                let positional_ok = shorthand == "arg" && *to == "default";
                if ["default", "description", "columns_of"].contains(to) && !positional_ok {
                    return None;
                }
                by_name.push(((*to).to_string(), *a));
            } else if !fmls.contains(&n.as_str()) || by_name.iter().any(|(k, _)| k == n) {
                return None;
            } else {
                by_name.push((n.clone(), *a));
            }
        }
        let take = |k: &str| by_name.iter().find(|(n, _)| n == k).map(|(_, v)| *v);
        let default = take("default").or_else(|| {
            formals_of
                .iter()
                .find(|(k, _)| k == "default")
                .map(|(_, v)| *v)
                .filter(|v| *v != missing)
        });
        if default.is_some_and(|d| !is_constant(d)) {
            return None;
        }
        let description = match take("description") {
            Some(d) => one_string(d)?,
            None => String::new(),
        };
        let columns_of = match take("columns_of") {
            Some(c) => one_string(c).filter(|c| !c.is_empty())?,
            None => String::new(),
        };
        let type_args: Vec<&(String, SEXP)> = by_name
            .iter()
            .filter(|(k, _)| !["default", "description", "columns_of"].contains(&k.as_str()))
            .collect();
        let ty = if shorthand == "arg" {
            let t = type_args.iter().find(|(k, _)| k == "type")?.1;
            evaluated(t, env)?
        } else {
            let call = unsafe {
                let mut tail = R_NilValue;
                let mut n = 0;
                for (k, a) in type_args.iter().rev() {
                    tail = Rf_protect(Rf_lcons(*a, tail));
                    n += 1;
                    let key = std::ffi::CString::new(k.as_str()).ok()?;
                    SET_TAG(tail, Rf_install(key.as_ptr()));
                }
                let call = Robj::from_sexp(Rf_lcons(constructor, tail));
                Rf_unprotect(n);
                call
            };
            evaluated(unsafe { call.get() }, env)?
        };
        if !inherits(unsafe { ty.get() }, "r8_field_type") {
            return None;
        }
        read.push(Read {
            name,
            formal: default.unwrap_or(missing),
            ty: unsafe { ty.get() },
            constant: default,
            description,
            columns_of,
        });
        kept.push(ty);
    }
    // The texts of the defaults, deparsed in one call.
    let defaults: Vec<SEXP> = read.iter().filter_map(|r| r.constant).collect();
    let texts: Vec<String> = if defaults.is_empty() {
        Vec::new()
    } else {
        let list = unsafe {
            let l = Rf_protect(Rf_allocVector(SEXPTYPE::VECSXP, defaults.len() as isize));
            for (i, d) in defaults.iter().enumerate() {
                SET_VECTOR_ELT(l, i as isize, *d);
            }
            let r = Robj::from_sexp(l);
            Rf_unprotect(1);
            r
        };
        let call = call2(part("texts")?, unsafe { list.get() }, unsafe { R_NilValue });
        let out = evaluated(unsafe { call.get() }, env)?;
        (0..defaults.len())
            .map(|i| {
                string_elt(unsafe { out.get() }, i)
                    .map(|s| s.into_owned())
                    .unwrap_or_default()
            })
            .collect()
    };
    let n = read.len() as isize;
    unsafe {
        let vec = |t: SEXPTYPE| Rf_protect(Rf_allocVector(t, n));
        let fmls = vec(SEXPTYPE::VECSXP);
        let types = vec(SEXPTYPE::VECSXP);
        let constants = vec(SEXPTYPE::VECSXP);
        let mut next_text = texts.iter();
        let mut text_of = Vec::with_capacity(read.len());
        for (i, r) in read.iter().enumerate() {
            let i = i as isize;
            SET_VECTOR_ELT(fmls, i, r.formal);
            SET_VECTOR_ELT(types, i, r.ty);
            if let Some(c) = r.constant {
                let one = Rf_protect(Rf_allocVector(SEXPTYPE::VECSXP, 1));
                SET_VECTOR_ELT(one, 0, c);
                SET_VECTOR_ELT(constants, i, one);
                Rf_unprotect(1);
                text_of.push(next_text.next().cloned().unwrap_or_default());
            } else {
                text_of.push(String::new());
            }
        }
        let names: Vec<&str> = read.iter().map(|r| r.name.as_str()).collect();
        let mut fmls = Robj::from_sexp(fmls);
        let _ = fmls.set_names(names.clone());
        let out = List::from_names_and_values(
            [
                "names",
                "formals",
                "types",
                "constants",
                "texts",
                "descriptions",
                "columns_of",
                "env",
            ],
            [
                Robj::from(names),
                fmls,
                Robj::from_sexp(types),
                Robj::from_sexp(constants),
                Robj::from(text_of),
                Robj::from(
                    read.iter()
                        .map(|r| r.description.as_str())
                        .collect::<Vec<_>>(),
                ),
                Robj::from(
                    read.iter()
                        .map(|r| r.columns_of.as_str())
                        .collect::<Vec<_>>(),
                ),
                Robj::from_sexp(env),
            ],
        )
        .ok()?;
        Rf_unprotect(3);
        drop(kept);
        drop(looked);
        let mut out: Robj = out.into();
        let _ = out.set_class(["r8_params"]);
        Some(out)
    }
}

extendr_module! {
    mod params;
    fn r8_read_params;
}

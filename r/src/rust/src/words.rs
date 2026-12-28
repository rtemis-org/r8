//! R8's words: the functions of R8 that an argument takes by their bare
//! names, such as `arg()` as a parameter's default, `calc()` in `compute`, and
//! `field()` in `fields`. Each word is resolved where the call is written: R8's function,
//! another package's, the caller's own, or none. In an argument that takes the
//! word, R8's function also stands for a name that R finds nowhere, and for
//! another package's function where the argument takes nothing but R8's words;
//! every other function of the name is refused (`word_ambiguous`). A word in
//! an argument that does not take it is plain R.

use extendr_api::prelude::*;
use extendr_ffi::backports::{get_closure_env, get_parent_env};
use extendr_ffi::{
    CAR, CDR, R_BaseEnv, R_BaseNamespace, R_EmptyEnv, R_GlobalEnv, R_IsNamespaceEnv,
    R_IsPackageEnv, R_NamespaceEnvSpec, R_NilValue, R_compute_identical, Rboolean, Rf_getAttrib,
    Rf_install, Rf_lcons, SEXP, SEXPTYPE,
};
use rtemis_r8::diagnostic::Diagnostic;
use rtemis_r8::diagnostic::messages::declaration::{WordAmbiguous, WordHolder};
use rtemis_r8::problem::RSyntax;

use crate::fieldtype::symbol_name;
use crate::params::{pairs, qualified_name, try_eval};
use crate::reader::one_string;
use crate::rview::{sexptype, string_elt, xlen};

#[allow(improper_ctypes)]
unsafe extern "C" {
    fn R_existsVarInFrame(env: SEXP, symbol: SEXP) -> Rboolean;
    fn Rf_nthcdr(list: SEXP, n: i32) -> SEXP;
    fn Rf_shallow_duplicate(x: SEXP) -> SEXP;
    fn SETCAR(x: SEXP, value: SEXP) -> SEXP;
    fn R_BindingIsActive(symbol: SEXP, env: SEXP) -> Rboolean;
}

/// Arguments that take the same words of R8.
struct Takes(
    /// The arguments: their names, or `"parameter"` for the declaration of a
    /// parameter in `params()` or in the formals of a typed function; and
    /// `"<key>$<argument>"` for one of a function or a generic of R8 that C calls,
    /// by the key of its signature.
    &'static [&'static str],
    /// The words.
    &'static [&'static str],
    /// Whether the arguments also take the constructors of [`TYPES`].
    bool,
    /// Whether they also take plain values or plain R code, so that another
    /// package's function of a word's name may be meant.
    bool,
);

/// The constructors of field types that R8 exports.
pub(crate) const TYPES: &[&str] = &[
    "host_class",
    "optional",
    "type_array",
    "type_btree_map",
    "type_character",
    "type_civil_datetime",
    "type_date",
    "type_directory",
    "type_double",
    "type_dyn",
    "type_factor",
    "type_factor_open",
    "type_file",
    "type_index_map",
    "type_integer",
    "type_logical",
    "type_matrix",
    "type_position",
    "type_posixct",
    "type_posixct_open",
    "type_r_character",
    "type_r_date",
    "type_r_double",
    "type_r_integer",
    "type_r_logical",
    "type_raw",
    "type_semi_structured",
    "type_sparse_matrix",
    "type_subtype",
    "type_table",
    "type_vec",
];

/// The words that each argument takes.
const TAKES: &[Takes] = &[
    Takes(&["parameter"], &["arg"], false, true),
    Takes(&["fn"], &["rust"], false, true),
    // The body of a workflow: its question, and its constants.
    Takes(&["workflow$fn"], &["question"], false, true),
    Takes(
        &["workflow$fn"],
        &["calc", "each", "rule", "val"],
        true,
        false,
    ),
    Takes(&["compute"], &["calc"], false, false),
    Takes(&["params"], &["params"], false, false),
    Takes(&["fields", "required_fields"], &["field"], true, false),
    Takes(&["variants"], &["variant"], false, false),
    Takes(&["columns"], &["column", "field"], true, false),
    Takes(&["rules", "ensures"], &["rule"], false, false),
    Takes(&["methods"], &["trait_method"], false, false),
    Takes(
        &["type", "keys", "return_type", "types", "against"],
        &[],
        true,
        false,
    ),
    // The name of a class.
    Takes(&["target", "source"], &[], true, true),
    // `[$i` is the index of the rows of a table, in a read and in a write.
    Takes(
        &["R8::filter$rule", "[$i", "filter"],
        &["rule"],
        false,
        false,
    ),
    Takes(&["R8::set$values"], &["calc", "calcs"], false, true),
    Takes(
        &["R8::summarize$aggregates", "R8::pivot$aggregates"],
        &["calc", "calcs"],
        false,
        false,
    ),
    Takes(&["R8::unpivot$columns"], &["each"], false, true),
    Takes(
        &["R8::select|select$columns", "R8::drop|drop$columns"],
        &["each"],
        false,
        true,
    ),
    Takes(&["R8::map|map$f"], &["calc"], false, true),
    Takes(&["R8::Tabular|to_raven$types"], &[], true, false),
    Takes(&["R8::Tabular|to_raven$rules"], &["rule"], false, false),
];

/// The row of [`TAKES`] whose argument `argument` takes the word `word`.
fn taken(argument: &str, word: &str) -> Option<&'static Takes> {
    TAKES.iter().find(|Takes(arguments, words, types, _)| {
        arguments.contains(&argument) && (words.contains(&word) || *types && TYPES.contains(&word))
    })
}

/// The argument of the word `word` that takes words of R8 itself and that the
/// entry `tag` of its call gives; `first` for the first entry without a name,
/// where `type` has none.
fn argument_of(word: &str, tag: &str, first: bool) -> Option<&'static str> {
    let named: &[&'static str] = match word {
        "variant" => &["fields", "rules"],
        "type_btree_map" | "type_index_map" => &["type", "keys"],
        "calc" | "field" | "column" | "optional" | "type_vec" | "type_matrix" | "type_array"
        | "type_sparse_matrix" => &["type"],
        _ => &[],
    };
    let after_dots = matches!(
        word,
        "calc" | "type_matrix" | "type_array" | "type_sparse_matrix"
    );
    match first && !after_dots {
        true => named.iter().find(|n| **n == "type").copied(),
        false => named.iter().find(|n| **n == tag).copied(),
    }
}

/// Whose function a word names.
#[derive(Debug, PartialEq)]
pub(crate) enum Resolved {
    /// R8's function, under this name.
    Own,
    /// Another function.
    Other(WordHolder),
    /// No function.
    Absent,
}

/// `(symbol, R8's function, environment) -> whose`: the function that a call of
/// `word` written in `env` finds, by the frame that binds it. A value that is
/// no function is passed over, as R passes it over in a call, unless R8's is
/// none, such as a trait, whose name is read as a value; so is a missing
/// argument, at which R's evaluation of the call raises its own error. A package's
/// frames are base R, its environment on the search path, and the imports of
/// a namespace; every other frame is the caller's.
pub(crate) fn resolve(word: SEXP, own: SEXP, env: SEXP) -> Resolved {
    let mut frame = env;
    // The global environment stands before the attached ones.
    let mut attached = false;
    unsafe {
        while frame != R_EmptyEnv && sexptype(frame) == SEXPTYPE::ENVSXP {
            if R_existsVarInFrame(frame, word) != Rboolean::FALSE
                && let Some(f) = try_eval(word, frame)
                && (is_function(f.get()) || !is_function(own))
            {
                // `identical()` of R, which compares the closures' parts.
                let same =
                    f.get() == own || R_compute_identical(f.get(), own, 16) != Rboolean::FALSE;
                return match same {
                    true => Resolved::Own,
                    false => Resolved::Other(holder(frame, f.get(), attached)),
                };
            }
            attached |= frame == R_GlobalEnv;
            frame = get_parent_env(frame);
        }
    }
    Resolved::Absent
}

/// `(call, values) -> call`: the call `e` with the values `values` as its
/// arguments, under their names.
pub(crate) fn with_arguments(e: SEXP, values: &[SEXP]) -> Robj {
    unsafe {
        let copy = Robj::from_sexp(Rf_shallow_duplicate(e));
        for (i, v) in values.iter().enumerate() {
            SETCAR(Rf_nthcdr(copy.get(), i as i32 + 1), *v);
        }
        copy
    }
}

/// `(symbol, environment) -> value`: what `name` stands for where code of `env`
/// reads it; `None` where nothing binds it, or where its evaluation fails. An
/// active binding gives `NULL`, since its value is a call of its function. A
/// promise is evaluated: a package's own objects are promises until their first
/// use, and a promise has one value.
pub(crate) fn value_of(name: SEXP, env: SEXP) -> Option<Robj> {
    let mut frame = env;
    unsafe {
        while frame != R_EmptyEnv && sexptype(frame) == SEXPTYPE::ENVSXP {
            if R_existsVarInFrame(frame, name) != Rboolean::FALSE {
                // Base R's bindings are no active ones, and its frame is no table.
                let base = frame == R_BaseEnv || frame == R_BaseNamespace;
                return match !base && R_BindingIsActive(name, frame) != Rboolean::FALSE {
                    true => Some(Robj::default()),
                    false => try_eval(name, frame),
                };
            }
            frame = get_parent_env(frame);
        }
    }
    None
}

pub(crate) fn is_function(f: SEXP) -> bool {
    matches!(
        sexptype(f),
        SEXPTYPE::CLOSXP | SEXPTYPE::BUILTINSXP | SEXPTYPE::SPECIALSXP
    )
}

/// What the frame `frame`, which binds the function `f`, is; `attached` for a
/// frame above the global environment.
unsafe fn holder(frame: SEXP, f: SEXP, attached: bool) -> WordHolder {
    unsafe {
        if frame == R_BaseEnv || frame == R_BaseNamespace {
            return WordHolder::Package(Some("base".to_string()));
        }
        if frame == R_GlobalEnv {
            return WordHolder::Global;
        }
        if let Some(package) = namespace_name(frame) {
            return WordHolder::Namespace(package);
        }
        let name = one_string(Rf_getAttrib(frame, Rf_install(c"name".as_ptr())));
        let name = name.unwrap_or_default();
        if R_IsPackageEnv(frame) != Rboolean::FALSE {
            return WordHolder::Package(name.strip_prefix("package:").map(str::to_string));
        }
        // The name of an environment of imports is that of the importing
        // package: the function's own namespace names its package.
        if name.starts_with("imports:") {
            return WordHolder::Package(function_package(f));
        }
        match attached {
            true => WordHolder::Attached(name),
            false => WordHolder::Local,
        }
    }
}

/// The name of the namespace `env`; `None` for another environment.
unsafe fn namespace_name(env: SEXP) -> Option<String> {
    unsafe {
        if R_IsNamespaceEnv(env) == Rboolean::FALSE {
            return None;
        }
        let spec = R_NamespaceEnvSpec(env);
        (sexptype(spec) == SEXPTYPE::STRSXP && xlen(spec) > 0)
            .then(|| string_elt(spec, 0).map(|s| s.into_owned()))
            .flatten()
    }
}

/// The package in whose namespace the closure `f` was made; `None` for a
/// primitive and for a closure made elsewhere.
unsafe fn function_package(f: SEXP) -> Option<String> {
    unsafe {
        if sexptype(f) != SEXPTYPE::CLOSXP {
            return None;
        }
        let mut env = get_closure_env(f);
        while env != R_EmptyEnv && env != R_GlobalEnv && sexptype(env) == SEXPTYPE::ENVSXP {
            if let Some(package) = namespace_name(env) {
                return Some(package);
            }
            env = get_parent_env(env);
        }
        None
    }
}

/// `(expression, words, environment, R8's namespace) -> the name, whose it is,
/// and the expression with R8's`: the first name in the refused argument `e`
/// that R8 binds and whose bare form finds another's in `env`: without `words`,
/// `e` itself, the name of a trait; otherwise a function of `words` that `e`
/// calls, or one in the arguments of a call of `list()` or of such a function.
pub(crate) fn elsewhere(
    e: SEXP,
    words: Option<&[&str]>,
    env: SEXP,
    ns: SEXP,
) -> Option<(String, WordHolder, Robj)> {
    let other = |word: SEXP| match resolve(word, unsafe { try_eval(word, ns)?.get() }, env) {
        Resolved::Other(holder) => Some(holder),
        _ => None,
    };
    let own = |word: SEXP| lang!("::", Symbol::from_string("R8"), Robj::from_sexp(word));
    let Some(words) = words else {
        let bound = sexptype(e) == SEXPTYPE::SYMSXP
            && unsafe { R_existsVarInFrame(ns, e) } != Rboolean::FALSE
            && try_eval(e, ns)?.inherits("r8_trait");
        return bound.then(|| Some((symbol_name(e), other(e)?, own(e))))?;
    };
    let head = (sexptype(e) == SEXPTYPE::LANGSXP).then(|| unsafe { CAR(e) })?;
    let name = (sexptype(head) == SEXPTYPE::SYMSXP).then(|| symbol_name(head))?;
    let word = words.contains(&&*name);
    if !word && name != "list" {
        return None;
    }
    let holder = if word { other(head) } else { None };
    let masked = holder.is_some();
    let mut found = holder.map(|h| (name, h));
    let mut parts = Vec::new();
    for (i, (tag, a)) in pairs(e).into_iter().enumerate() {
        let part = if i == 0 && masked {
            own(a)
        } else if let Some((name, holder, part)) = elsewhere(a, Some(words), env, ns) {
            found.get_or_insert((name, holder));
            part
        } else {
            unsafe { Robj::from_sexp(a) }
        };
        parts.push((tag, part));
    }
    let (name, holder) = found?;
    let e = call!("as.call", List::from_pairs(parts)).ok()?;
    Some((name, holder, e))
}

/// What a bare call of a word in an argument that takes it calls.
pub(crate) enum Called {
    /// The function that R finds, R8's or, for a word that the argument does
    /// not take, any other.
    Found,
    /// R8's function, which the call finds only as `R8::<word>()`.
    Qualified,
    /// Neither: the refusal.
    Refused(Robj),
}

/// `(argument, name, symbol, R8's function, environment) -> what is called`:
/// the outcome of the bare word `word` in the argument `argument` of
/// [`TAKES`], which the caller wrote as `name`, such as a parameter's name.
pub(crate) fn called(argument: &str, name: &str, word: SEXP, own: SEXP, env: SEXP) -> Called {
    let text = symbol_name(word);
    let Some(plain) = taken(argument, &text).map(|t| t.3) else {
        return Called::Found;
    };
    match resolve(word, own, env) {
        Resolved::Own => Called::Found,
        Resolved::Absent => Called::Qualified,
        Resolved::Other(WordHolder::Package(_)) if !plain => Called::Qualified,
        Resolved::Other(holder) => {
            let refusal = WordAmbiguous {
                argument: name.to_string(),
                word: ["R8::", &text].concat(),
                holder,
            };
            Called::Refused(crate::table::refusal(&Diagnostic::message(
                &refusal, &RSyntax,
            )))
        }
    }
}

/// Whether the bare word `word`, called in the argument `argument` of a
/// function of R8, finds R8's function where the call is written.
///
/// @param argument Character: The argument, as the table of words names it.
/// @param word Name: The word.
/// @param own Function: R8's function of that name.
/// @param env Environment: Where the call is written.
/// @return Logical: `FALSE` where R8's function is called as `R8::<word>()`,
///   since another package's function masks it or R finds none; or the refusal
///   `word_ambiguous`, an `r8_refused`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_finds_own(argument: &str, word: Robj, own: Robj, env: Robj) -> Robj {
    let (word, own, env) = unsafe { (word.get(), own.get(), env.get()) };
    match called(argument, argument, word, own, env) {
        Called::Found => true.into(),
        Called::Qualified => false.into(),
        Called::Refused(refusal) => refusal,
    }
}

/// The scan of an argument for bare calls of R8's words.
struct Scan {
    /// Where the argument is written.
    env: SEXP,
    /// R8's namespace.
    ns: SEXP,
}

impl Scan {
    /// `(argument, expression, listed) -> expression`: a copy of `e`, given for
    /// `argument`, in which each word that finds another function than R8's is
    /// `R8::<word>()`; `None` where every word finds R8's, and `Err` with the
    /// refusal. A word is the call itself, an entry of a `list()` where `listed`,
    /// or either of them in an argument of another word. Every other call is
    /// plain R.
    fn argument(&self, argument: &str, e: SEXP, listed: bool) -> Scanned {
        if sexptype(e) != SEXPTYPE::LANGSXP {
            return Ok(None);
        }
        let head = unsafe { CAR(e) };
        let bare = sexptype(head) == SEXPTYPE::SYMSXP;
        let Some(word) = (if bare {
            Some(symbol_name(head))
        } else {
            qualified_name(head).and_then(|[p, _, n]| (p == "R8").then_some(n))
        }) else {
            return Ok(None);
        };
        if listed && bare && word == "list" {
            return self.entries(e, None, false, |_, _| Some(argument));
        }
        if taken(argument, &word).is_none() {
            return Ok(None);
        }
        let head = match bare && self.qualified(argument, head)? {
            true => Some(unsafe {
                let name = Rf_lcons(Rf_install(c"R8".as_ptr()), Rf_lcons(head, R_NilValue));
                Robj::from_sexp(Rf_lcons(Rf_install(c"::".as_ptr()), name))
            }),
            false => None,
        };
        self.entries(e, head, true, |tag, first| argument_of(&word, tag, first))
    }

    /// Whether the word `word` of `argument` is called as `R8::<word>()`.
    fn qualified(&self, argument: &str, word: SEXP) -> std::result::Result<bool, Robj> {
        let own = try_eval(word, self.ns).unwrap_or_default();
        let name = argument.rsplit('$').next().unwrap_or(argument);
        match called(argument, name, word, unsafe { own.get() }, self.env) {
            Called::Found => Ok(false),
            Called::Qualified => Ok(true),
            Called::Refused(refusal) => Err(refusal),
        }
    }

    /// The call `e` with the head `head`, where one is given, and with each entry
    /// scanned, `listed` or not, as the argument that `of` gives for its name and
    /// for whether it is the first without one; `None` where nothing changes.
    fn entries<'a>(
        &self,
        e: SEXP,
        head: Option<Robj>,
        listed: bool,
        of: impl Fn(&str, bool) -> Option<&'a str>,
    ) -> Scanned {
        let args = pairs(unsafe { CDR(e) });
        let mut first = !args.iter().any(|(tag, _)| tag == "type");
        let mut changed: Vec<(usize, Robj)> = head.map(|h| (0, h)).into_iter().collect();
        for (i, (tag, x)) in args.iter().enumerate() {
            let is_first = tag.is_empty() && std::mem::take(&mut first);
            if let Some(argument) = of(tag, is_first)
                && let Some(x) = self.argument(argument, *x, listed)?
            {
                changed.push((i + 1, x));
            }
        }
        if changed.is_empty() {
            return Ok(None);
        }
        unsafe {
            let copy = Robj::from_sexp(Rf_shallow_duplicate(e));
            for (i, x) in &changed {
                SETCAR(Rf_nthcdr(copy.get(), *i as i32), x.get());
            }
            Ok(Some(copy))
        }
    }
}

/// The changed expression, `None` for one that stays, or the refusal.
type Scanned = std::result::Result<Option<Robj>, Robj>;

/// The expression `e` of `argument`, written in `env`, with R8's words called as
/// functions of R8's namespace `ns` ([`Scan::argument`]).
pub(crate) fn own_words(argument: &str, e: SEXP, env: SEXP, ns: SEXP) -> Scanned {
    Scan { env, ns }.argument(argument, e, true)
}

/// The expression of an argument with R8's words called as R8's functions.
///
/// @param argument Character: The argument, as the table of words names it.
/// @param e Call: The expression.
/// @param env Environment: Where the expression is written.
/// @param ns Environment: R8's namespace.
/// @return The expression to evaluate in place of `e`; `NULL` for `e` itself; or
///   the refusal `word_ambiguous`, an `r8_refused`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_scan_words(argument: &str, e: Robj, env: Robj, ns: Robj) -> Robj {
    match unsafe { own_words(argument, e.get(), env.get(), ns.get()) } {
        Ok(changed) => changed.unwrap_or_default(),
        Err(refusal) => refusal,
    }
}

/// The words of R8 that an argument takes, for the sentence of its help, which
/// tools/document.R writes.
///
/// @param argument Character: The argument.
/// @return List: `words`, Character, `type_*` for every constructor of that
///   prefix; and `plain`, Logical: the argument also takes plain values.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_words_of(argument: &str) -> List {
    let rows = || TAKES.iter().filter(|t| t.0.contains(&argument));
    let mut words: Vec<_> = rows().flat_map(|t| t.1).copied().collect();
    if rows().any(|t| t.2) {
        words.extend(["optional", "host_class", "type_*"]);
    }
    list!(words = words, plain = rows().any(|t| t.3))
}

/// Writes the arguments of the functions of R8 that C calls and that take words
/// ([`TAKES`]) to `keys`, the key of the signature, `params`, the argument, and
/// `names`, its name in the table, each of `capacity` symbols, and gives the
/// number of such arguments, which is above `capacity` where some have no slot.
///
/// # Safety
///
/// Each pointer points at `capacity` slots.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn r8_word_params(
    keys: *mut SEXP,
    params: *mut SEXP,
    names: *mut SEXP,
    capacity: i32,
) -> i32 {
    let keyed = TAKES.iter().flat_map(|t| t.0);
    let keyed = keyed.filter_map(|name| Some((name, name.split_once('$')?)));
    let mut n = 0;
    for (name, (key, param)) in keyed {
        if n < capacity as usize {
            unsafe {
                *keys.add(n) = r!(Symbol::from_string(key)).get();
                *params.add(n) = r!(Symbol::from_string(param)).get();
                *names.add(n) = r!(Symbol::from_string(name)).get();
            }
        }
        n += 1;
    }
    n as i32
}

extendr_module! {
    mod words;
    fn r8_finds_own;
    fn r8_scan_words;
    fn r8_words_of;
}

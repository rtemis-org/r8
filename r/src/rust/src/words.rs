//! R8's words: the functions of R8 that an argument takes by their bare
//! names, such as `arg()` as a parameter's default and `calc()` in
//! `compute`. Each word is resolved where the call is written: R8's function,
//! another package's, the caller's own, or none. In an argument that takes the
//! word, R8's function also stands for a name that R finds nowhere, and for
//! another package's function where the argument takes nothing but R8's words;
//! every other function of the name is refused (`word_ambiguous`). A word in
//! an argument that does not take it is plain R.
//!
//! spec: R8/pre-cran#plan, PC-2; rule r8-words-in-r8-calls

use extendr_api::prelude::*;
use extendr_ffi::backports::{get_closure_env, get_parent_env};
use extendr_ffi::{
    R_BaseEnv, R_BaseNamespace, R_EmptyEnv, R_GlobalEnv, R_IsNamespaceEnv, R_IsPackageEnv,
    R_NamespaceEnvSpec, R_compute_identical, Rboolean, Rf_getAttrib, Rf_install, SEXP, SEXPTYPE,
};
use rtemis_r8::diagnostic::Diagnostic;
use rtemis_r8::diagnostic::messages::declaration::{WordAmbiguous, WordHolder};
use rtemis_r8::problem::RSyntax;

use crate::params::try_eval;
use crate::reader::one_string;
use crate::rview::{sexptype, string_elt, xlen};

#[allow(improper_ctypes)]
unsafe extern "C" {
    fn R_existsVarInFrame(env: SEXP, symbol: SEXP) -> Rboolean;
}

/// An argument that takes words of R8.
struct Takes {
    /// The argument: its name, or `"parameter"` for the declaration of a
    /// parameter in `params()` or in the formals of a typed function.
    argument: &'static str,
    /// The words: the name in R, and the qualified name.
    words: &'static [(&'static str, &'static str)],
    /// The argument also takes plain values or plain R code, so that another
    /// package's function of a word's name may be meant.
    plain: bool,
}

/// The words that each argument takes. spec: rule r8-words-in-r8-calls
const TAKES: &[Takes] = &[
    Takes {
        argument: "parameter",
        words: &[("arg", "R8::arg")],
        plain: true,
    },
    Takes {
        argument: "compute",
        words: &[("calc", "R8::calc")],
        plain: false,
    },
    Takes {
        argument: "fn",
        words: &[("rust", "R8::rust")],
        plain: true,
    },
];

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
/// no function is passed over, as R passes it over in a call; so is a missing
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
                && is_function(f.get())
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

fn is_function(f: SEXP) -> bool {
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
    let text = crate::fieldtype::symbol_name(word);
    let takes = (TAKES.iter().filter(|t| t.argument == argument))
        .find_map(|t| Some((t.plain, t.words.iter().find(|(w, _)| *w == text)?.1)));
    let Some((plain, qualified)) = takes else {
        return Called::Found;
    };
    match resolve(word, own, env) {
        Resolved::Own => Called::Found,
        Resolved::Absent => Called::Qualified,
        Resolved::Other(WordHolder::Package(_)) if !plain => Called::Qualified,
        Resolved::Other(holder) => {
            let refusal = WordAmbiguous {
                argument: name.to_string(),
                word: qualified.to_string(),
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

extendr_module! {
    mod words;
    fn r8_finds_own;
}

//! The caller's expressions of the arguments of the user's call of a function
//! of R8, read only when a refusal or a message is written, so that a
//! suggestion writes the call as the caller wrote it: `r8set(dat, ...)` for
//! `r8set(x, ...)`. A record written in the frame of a function outside R8,
//! such as one that a rule calls, keeps the parameters' names.

use std::borrow::Cow;
use std::collections::HashMap;
use std::sync::atomic::{AtomicPtr, Ordering};

use extendr_api::Result;
use extendr_api::prelude::*;
use extendr_ffi::{
    CAR, CDR, R_BaseEnv, R_MissingArg, R_NilValue, R_compute_identical, Rboolean, SEXP, SEXPTYPE,
};
use rtemis_r8::diagnostic::call::{CallExpr, caller_code, data_object, member, variable};
use rtemis_r8::diagnostic::messages::declaration::{HintedWords, hinted_argument};
use rtemis_r8::diagnostic::relations::{IndexForm, Relation};
use rtemis_r8::diagnostic::unquoted::{
    ColumnCode, NameFromVariable, R_MARKS_REFUSED, R_UNBOUND, column_name_unquoted,
};
use rtemis_r8::diagnostic::{Diagnostic, Suggestion};
use rtemis_r8::ir::FieldType;
use rtemis_r8::problem::r::r_member_object;
use rtemis_r8::problem::{RSyntax, Segment, Syntax};
use rtemis_r8::table::part::Stated;
use rtemis_r8::validate::ValueError;

use crate::fieldtype::symbol_name;
use crate::rview::{attr, is_null, sexptype, string_elt, sym_class, sym_names, xlen};
use crate::words::{TYPES, elsewhere};

static CURRENT_FRAME: AtomicPtr<()> = AtomicPtr::new(std::ptr::null_mut());

/// Receives the function of `frame.c` from `R_init_R8()`.
///
/// # Safety
///
/// `current` is `r8_current_frame()`.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn r8_set_frame_function(current: *mut ()) {
    CURRENT_FRAME.store(current, Ordering::Release);
}

/// The frame of the R function that called the compiled code that runs, or the
/// global environment without one (`r8_current_frame()`).
pub(crate) fn current_frame() -> SEXP {
    let f = CURRENT_FRAME.load(Ordering::Acquire);
    // `R_init_R8()` sets it as R loads R8.
    assert!(!f.is_null());
    let f: unsafe extern "C" fn() -> SEXP = unsafe { std::mem::transmute(f) };
    unsafe { f() }
}

/// The user's call, whose arguments a message writes: the outermost call of a
/// function of R8 whose caller is not one, as R's `outer_call()` finds it from
/// the frame that calls the binding. The frames on R's stack decide it alone,
/// so a message has one text whether a body, R's code, or `r8_inform()` writes
/// it.
enum Call {
    /// The call of the function of the current frame, this one.
    Own(SEXP),
    /// The call of a function of R8 that called the function of the current
    /// frame, such as `r8set_types(dat, ...)`, which sets its columns by
    /// `r8set()`: the list `fn`, the function, and `call`, the call with each
    /// argument named.
    Outer(List),
}

/// What R's `outer_call()` gives in the current frame, with `own` the list also
/// for the function of that frame.
fn outer_call(own: bool) -> Option<Robj> {
    // `R8:::outer_call()`, since the frame may not see R8's namespace.
    let [r8, name] = ["R8", "outer_call"].map(Symbol::from_string);
    let call = Language::from_values([lang!(":::", r8, name), own.into()]);
    crate::params::try_eval(unsafe { call.get() }, current_frame())
}

/// The user's call ([`Call`]), or `None` where no function of R8 runs in the
/// current frame, such as a function of the user's that a rule calls.
fn user_call() -> Option<Call> {
    let found = outer_call(false)?;
    if found.as_bool() == Some(true) {
        return Some(Call::Own(current_frame()));
    }
    // `as_list()` reads `NULL` as an empty list.
    found.as_list().filter(|l| !l.is_empty()).map(Call::Outer)
}

/// The user's call for one record, which the first argument that it asks for
/// reads from R's stack and the others take.
#[derive(Default)]
struct User(std::cell::OnceCell<Option<Call>>);

impl User {
    /// The user's call ([`user_call()`]).
    fn call(&self) -> Option<&Call> {
        self.0.get_or_init(user_call).as_ref()
    }

    /// The user's call of [`Call::Outer`].
    fn outer(&self) -> Option<&List> {
        match self.call()? {
            Call::Own(_) => None,
            Call::Outer(l) => Some(l),
        }
    }
}

/// The problems `errors` of columns of the types `types` with the suggestions
/// of the core's `with_stated_types()` in the user's call: of `own`, the
/// function whose body runs, or of the function of R8 that called it, with
/// its argument `types`, or with its argument `type` where the user wrote it as
/// a `type_table()`; in words that name the argument for any other call.
pub(crate) fn with_stated_types(
    own: Option<&str>,
    errors: &[ValueError],
    types: &HashMap<String, FieldType>,
) -> Vec<ValueError> {
    let user = User::default();
    let outer = user.outer();
    let name = outer
        .as_ref()
        .and_then(|o| function_name(&o.dollar("fn").ok()?));
    let has = |k: &str| outer.as_ref().is_some_and(|o| given(o, k).is_some());
    let at = match (outer, name.as_deref()) {
        (None, _) => own.map_or(Stated::Nowhere, Stated::Types),
        (_, Some(f)) if has("x") && has("types") => Stated::Types(f),
        (_, Some(function)) if has("file") && has("type") => match corrected_type(errors, &user) {
            Some(ty) => Stated::TableType { function, ty },
            None => Stated::Argument("type"),
        },
        _ if has("types") => Stated::Argument("types"),
        _ if has("type") => Stated::Argument("type"),
        _ => Stated::Nowhere,
    };
    rtemis_r8::table::part::with_stated_types(
        &at,
        errors,
        types,
        &|column| stated_type(column, &user),
        &RSyntax,
    )
}

/// The problems `errors` of columns of the types `types` with the suggestions of the core's
/// `with_stated_types()` in the user's call of `function`, whose argument `type` is a
/// `type_table()`: the call with the type corrected where the caller wrote it there, and in
/// words that name the argument for any other expression.
pub(crate) fn with_table_type(
    function: &str,
    errors: &[ValueError],
    types: &HashMap<String, FieldType>,
) -> Vec<ValueError> {
    let user = User::default();
    let at = corrected_type(errors, &user).map_or(Stated::Argument("type"), |ty| {
        Stated::TableType { function, ty }
    });
    let stated = &|column: &str| stated_type(column, &user);
    rtemis_r8::table::part::with_stated_types(&at, errors, types, stated, &RSyntax)
}

/// The qualified name of the function `f` of R8, as R's `frame_function()`
/// gives it.
fn function_name(f: &Robj) -> Option<String> {
    let [r8, name] = ["R8", "frame_function"].map(Symbol::from_string);
    let call = Language::from_values([lang!(":::", r8, name), f.clone()]);
    let name = crate::params::try_eval(unsafe { call.get() }, unsafe { R_BaseEnv })?;
    name.as_str().map(str::to_string)
}

/// The argument `name` of the call of [`Call::Outer`].
fn given(outer: &List, name: &str) -> Option<Robj> {
    let call = outer.dollar("call").ok()?;
    let arguments = crate::params::pairs(unsafe { CDR(call.get()) });
    let (_, x) = arguments.into_iter().find(|(k, _)| k == name)?;
    Some(unsafe { Robj::from_sexp(x) })
}

/// `name`, a parameter of the function that the user called -> the caller's
/// expression of its argument as [`expression()`] reads it, or `None` where
/// no function of R8 runs in the current frame, `name` is no parameter, or its
/// argument is missing. A data object within the expression, such as the table of
/// `r8sort(<table>, "v")` in a call that `bquote()` builds, is written by the
/// parameter's name, `r8sort(x, "v")`, and so is a call whose function is such
/// an object.
fn argument(name: &str, user: &User) -> Option<CallExpr> {
    let e = language(name, user)?;
    if of_object(unsafe { e.get() }) || holds_temporary(unsafe { e.get() }) {
        return None;
    }
    let e = without_data(&e, &|_| name.to_string(), &of_object).ok()?;
    expression(unsafe { e.get() })
}

/// `parameter -> code`: the caller's expression of the argument `parameter` in
/// R's syntax on one line, such as `visits$lab` in `r8sort(visits$lab, 2)`, or
/// `parameter` itself where [`argument()`] gives none, for the code of an
/// action that R alone has, such as `names(visits$lab)[2]`. It reads R's
/// stack, so a call reads it only to state a failure.
pub(crate) fn argument_code(parameter: &str) -> String {
    argument(parameter, &User::default())
        .map_or_else(|| parameter.to_string(), |e| RSyntax.call_line(&e))
}

/// The code of the condition that the user's call of `function` writes in a
/// `rule()`: `d1 > val(lo)` in `r8filter(x, rule(d1 > val(lo)))` and in
/// `x[rule(d1 > val(lo)), ]`. `None` for a rule that the call names, for one of
/// several expressions, of a data object, or in `quote()`, and for code of more
/// than one line.
pub(crate) fn condition(function: &str) -> Option<String> {
    let parameter = if function == "R8::filter" {
        "rule"
    } else {
        "i"
    };
    let rule = language(parameter, &User::default())?;
    let rule = unsafe { rule.get() };
    if sexptype(rule) != SEXPTYPE::LANGSXP || !names_one(unsafe { CAR(rule) }, &["rule"]) {
        return None;
    }
    let mut arguments = crate::params::pairs(unsafe { CDR(rule) }).into_iter();
    let (_, mut e) = arguments.find(|(k, _)| k.is_empty() || k == "invariant")?;
    // The message sets the parentheses that the condition takes.
    while sexptype(e) == SEXPTYPE::LANGSXP && is_symbol(unsafe { CAR(e) }, "(") {
        e = unsafe { CAR(CDR(e)) };
    }
    let is_refused = match sexptype(e) {
        SEXPTYPE::LANGSXP => is_symbol(unsafe { CAR(e) }, "quote") || holds_data(e),
        SEXPTYPE::SYMSXP => false,
        _ => true,
    };
    if is_refused { None } else { one_line(e) }
}

/// Whether the value `x` of an expression is a data object, which its text
/// leaves out: any value but an atomic vector without a class, and under
/// `options(r8.show_values = FALSE)` a vector that no literal of R's code
/// gives, one with names or of another length than one.
fn is_data(x: SEXP) -> bool {
    match sexptype(x) {
        SEXPTYPE::NILSXP | SEXPTYPE::SYMSXP | SEXPTYPE::LANGSXP => false,
        SEXPTYPE::LGLSXP
        | SEXPTYPE::INTSXP
        | SEXPTYPE::REALSXP
        | SEXPTYPE::CPLXSXP
        | SEXPTYPE::STRSXP
        | SEXPTYPE::RAWSXP => {
            let named = !is_null(attr(x, sym_names()));
            !is_null(attr(x, sym_class()))
                || ((named || xlen(x) != 1) && crate::rview::hides_values())
        }
        _ => true,
    }
}

/// Whether `x` is a call whose function is an object, which has no name to
/// write.
fn of_object(x: SEXP) -> bool {
    sexptype(x) == SEXPTYPE::LANGSXP && is_data(unsafe { CAR(x) })
}

/// Whether the expression `x` holds `*tmp*`, the variable that R writes for
/// the object of an assignment such as `x$age[1] <- 2`, which the user did not
/// write.
fn holds_temporary(x: SEXP) -> bool {
    is_symbol(x, "*tmp*")
        || (sexptype(x) == SEXPTYPE::LANGSXP
            && (crate::params::pairs(x).into_iter()).any(|(_, e)| holds_temporary(e)))
}

/// Whether the call `x` holds a data object ([`is_data()`]). Of `function(...)`
/// the body alone is read, since R's parser puts its formals and its source
/// reference in the call.
fn holds_data(x: SEXP) -> bool {
    (crate::params::pairs(x).into_iter().enumerate())
        .filter(|(i, _)| is_read(x, *i))
        .any(|(_, (_, e))| is_data(e) || (sexptype(e) == SEXPTYPE::LANGSXP && holds_data(e)))
}

/// Whether [`holds_data()`] reads the element `i` of the call `x`.
fn is_read(x: SEXP, i: usize) -> bool {
    i == 2 || !is_symbol(unsafe { CAR(x) }, "function")
}

/// `(expression, value -> name, call -> bool) -> expression`: the call `x`
/// with the name that `name` gives in place of each data object that it holds
/// ([`is_data()`]) and of each call within it that `whole` names; any other
/// `x` as it is.
fn without_data(
    x: &Robj,
    name: &dyn Fn(SEXP) -> String,
    whole: &dyn Fn(SEXP) -> bool,
) -> Result<Robj> {
    let call = unsafe { x.get() };
    if sexptype(call) != SEXPTYPE::LANGSXP || !holds_data(call) {
        return Ok(x.clone());
    }
    let pairs = crate::params::pairs(call).into_iter().enumerate();
    let parts = pairs.map(|(i, (tag, e))| {
        let part = unsafe { Robj::from_sexp(e) };
        let part = match is_read(call, i) {
            true if is_data(e) || whole(e) => Symbol::from_string(name(e)).into(),
            true => without_data(&part, name, whole)?,
            false => part,
        };
        Ok((tag, part))
    });
    call!(
        "as.call",
        List::from_pairs(parts.collect::<Result<Vec<_>>>()?)
    )
}

/// `expression -> expression`: the argument `x` of a call as a message writes
/// it: a name and a call as they are, with `<class>` in place of each data
/// object, such as `<data.frame>` in a call that `do.call()` builds. Under
/// `options(r8.show_values = FALSE)` every value that is the argument itself
/// is written so.
///
/// @param x The argument's expression.
/// @return A name or a call, or the value itself where a message shows it.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_written_argument(x: Robj) -> Result<Robj> {
    let class = |e: SEXP| {
        let class = call!("class", unsafe { Robj::from_sexp(e) });
        let first = class
            .ok()
            .and_then(|c| c.as_str_iter()?.next().map(str::to_string));
        data_object(first.as_deref().unwrap_or("object"))
    };
    let e = unsafe { x.get() };
    let value = !matches!(
        sexptype(e),
        SEXPTYPE::SYMSXP | SEXPTYPE::LANGSXP | SEXPTYPE::NILSXP
    );
    if is_data(e) || (value && crate::rview::hides_values()) {
        return Ok(Symbol::from_string(class(e)).into());
    }
    without_data(&x, &class, &|_| false)
}

/// The R expression `e` of an argument that names columns -> what it reads
/// ([`ColumnCode`]): a name; a string; `a$b` and `a[["b"]]`; `-a`; `desc(a)`,
/// the function of dplyr; and `c()` of these. A call that holds a data object
/// ([`holds_data()`]) is other code.
fn column_code(e: SEXP) -> ColumnCode {
    match sexptype(e) {
        SEXPTYPE::SYMSXP => ColumnCode::Name(symbol_name(e)),
        SEXPTYPE::STRSXP if xlen(e) == 1 => {
            string_elt(e, 0).map_or(ColumnCode::Other, |s| ColumnCode::Text(s.into_owned()))
        }
        SEXPTYPE::LANGSXP if !holds_data(e) => {
            let f = unsafe { CAR(e) };
            let parts = crate::params::pairs(unsafe { CDR(e) });
            match parts.as_slice() {
                [(_, one)] if is_symbol(f, "(") => column_code(*one),
                [(_, one)] if is_symbol(f, "-") => ColumnCode::Negated(Box::new(column_code(*one))),
                [(_, one)] if names_one(f, &["desc"]) => {
                    ColumnCode::Descending(Box::new(column_code(*one)))
                }
                items if is_symbol(f, "c") => {
                    ColumnCode::Several(items.iter().map(|(_, x)| column_code(*x)).collect())
                }
                [_, (_, name)] if is_symbol(f, "$") || is_symbol(f, "[[") => {
                    let name = match sexptype(*name) {
                        SEXPTYPE::SYMSXP if is_symbol(f, "$") => Some(symbol_name(*name)),
                        SEXPTYPE::STRSXP if xlen(*name) == 1 => {
                            string_elt(*name, 0).map(Cow::into_owned)
                        }
                        _ => None,
                    };
                    name.zip(one_line(e))
                        .map_or(ColumnCode::Other, |(name, code)| ColumnCode::Values {
                            code,
                            name,
                        })
                }
                _ => ColumnCode::Other,
            }
        }
        _ => ColumnCode::Other,
    }
}

/// The refusal of the argument `e`, an R expression, of the parameter
/// `parameter` of the method or function of the key `key`, whose strings name
/// columns of `table`, where the expression reads the columns in place of their
/// names, with `unbound` the name that no variable binds
/// (`rtemis_r8::diagnostic::unquoted::column_name_unquoted()`); `None` for
/// any other expression.
fn unquoted(
    key: &str,
    parameter: &str,
    many: bool,
    e: SEXP,
    table: SEXP,
    unbound: Option<&str>,
) -> Option<Diagnostic> {
    let names = crate::utf8::names(&unsafe { Robj::from_sexp(table) })?;
    let function = key.split_once('|').map_or(key, |(of, _)| of);
    column_name_unquoted(
        function,
        parameter,
        many,
        &column_code(e),
        &|n| names.iter().any(|c| c == n),
        unbound,
        crate::diagnostic::received_of(e),
        &RSyntax,
    )
}

/// As [`unquoted()`], the refusal of the value `x` that the user's call gives
/// the parameter `parameter`, whose expression is read from R's stack. `None`
/// for a character vector, whose strings the refusal of the value names, and
/// for a table that is no value of R8.
pub(crate) fn unquoted_argument(
    key: &str,
    parameter: &str,
    many: bool,
    x: SEXP,
    table: SEXP,
) -> Option<Diagnostic> {
    if sexptype(x) == SEXPTYPE::STRSXP || !crate::rview::inherits(table, "r8_table") {
        return None;
    }
    let e = language(parameter, &User::default())?;
    unquoted(key, parameter, many, unsafe { e.get() }, table, None)
}

/// Notes the message of the argument `name`, a symbol and a column of `table`, of the
/// parameter `parameter` of the method or function of the key `key`, whose value is the
/// character vector `x` (`NameFromVariable`): no message where the value holds a missing
/// string, the name itself, or a string that is no column.
///
/// # Safety
///
/// `key`, `parameter`, and `name` are symbols, `x` is a character vector, and
/// `table` is a table.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn r8_note_variable(
    key: SEXP,
    parameter: SEXP,
    name: SEXP,
    x: SEXP,
    table: SEXP,
) {
    let _ = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
        let names = crate::utf8::names(&unsafe { Robj::from_sexp(table) })?;
        let value: Vec<_> = (0..xlen(x))
            .map(|i| string_elt(x, i))
            .collect::<Option<_>>()?;
        let value: Vec<&str> = value.iter().map(|v| v.as_ref()).collect();
        let key = symbol_name(key);
        let function = key.split_once('|').map_or(&*key, |(of, _)| of);
        let is_column = |n: &str| names.iter().any(|c| c == n);
        let (parameter, name) = (symbol_name(parameter), symbol_name(name));
        let found = NameFromVariable::of(function, &parameter, &name, &value, &is_column)?;
        crate::conversion::note_variable(found);
        Some(())
    }));
}

/// Whether R raised the text `said` as its own text `text`, in the language of
/// the session, with `name` for `%s`: the condition of an unbound variable
/// names it in its message alone.
fn is_said(said: &str, text: &str, name: &str) -> bool {
    let translated = call!("gettext", text, domain = "R").ok();
    let translated = translated.as_ref().and_then(Robj::as_str).unwrap_or(text);
    translated.replacen("%s", name, 1) == said
}

/// The record of the refusal of an argument whose evaluation raised the error
/// `said`, or `NULL` where the error is of another source than a column's
/// name, which R raises: one of a name of `names` that no variable binds, or
/// of the function `desc()` or the sign before a column (`unquoted()`). For
/// the parameter `rule`, which takes a `rule()` in every function of R8, the
/// record gives the rule of the argument's code.
///
/// @param key Character: The key of the method or the function.
/// @param arg Character: The parameter, whose strings name columns of `x`.
/// @param e Language object: The argument as written.
/// @param x The table.
/// @param names Character: The names in `e` that are columns of `x`.
/// @param said Character: The message of the error.
/// @return List: The record, as `r8_message()` returns it, or `NULL`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_column_unquoted(key: &str, arg: &str, e: Robj, x: Robj, names: Strings, said: &str) -> Robj {
    let (e, x) = unsafe { (e.get(), x.get()) };
    let unbound = (names.iter().map(|n| n.to_string())).find(|n| is_said(said, R_UNBOUND, n));
    let marked = || (R_MARKS_REFUSED.iter()).any(|(text, name)| is_said(said, text, name));
    let refused = match unbound {
        None if !marked() => None,
        unbound if arg == "rule" => unbound.map(|name| {
            let refused = Relation::IndexReadsColumn {
                names: vec![name],
                form: IndexForm::Rule {
                    code: crate::fieldtype::deparse(e),
                },
                received: crate::diagnostic::received_of(e),
            };
            Diagnostic::refusal(&refused, &RSyntax)
        }),
        unbound => {
            let many = crate::signature::takes_several(key, arg);
            unquoted(key, arg, many, e, x, unbound.as_deref())
        }
    };
    refused.map_or_else(|| ().into(), |d| crate::diagnostic::record_r(&d).into())
}

extendr_module! {
    mod caller;
    fn r8_written_argument;
    fn r8_column_unquoted;
}

/// The constructors of a column's type, each of which takes `allow_missing`.
const COLUMN_CONSTRUCTORS: [&str; 10] = [
    "type_logical",
    "type_integer",
    "type_double",
    "type_character",
    "type_date",
    "type_posixct",
    "type_posixct_open",
    "type_civil_datetime",
    "type_factor",
    "type_factor_open",
];

/// The element `column` of the caller's argument `types` with
/// `allow_missing = TRUE`: the caller's own call of a type's constructor in a `list()`
/// written in the call, `type_factor(levels = lv)`, with the argument added,
/// `type_factor(levels = lv, allow_missing = TRUE)`; `None` for any other expression,
/// such as `tys$site`, the value that `do.call()` gives, and a call that holds
/// a data object ([`is_data()`]), whose type the core writes in full.
fn stated_type(column: &str, user: &User) -> Option<CallExpr> {
    let types = language("types", user)?;
    let x = unsafe { types.get() };
    if sexptype(x) != SEXPTYPE::LANGSXP || !is_symbol(unsafe { CAR(x) }, "list") {
        return None;
    }
    let elements = crate::params::pairs(unsafe { CDR(x) });
    let (_, e) = elements.into_iter().find(|(k, _)| k == column)?;
    code(&with_missing(e)?)
}

/// The caller's argument `type`, a call of `type_table()` whose `columns` is a
/// `list()`, with `allow_missing = TRUE` in the type of each column of which `errors`
/// holds a missing value ([`with_missing()`]); `None` for any other expression.
fn corrected_type(errors: &[ValueError], user: &User) -> Option<CallExpr> {
    let ty = language("type", user)?;
    let x = unsafe { ty.get() };
    if sexptype(x) != SEXPTYPE::LANGSXP || !names_one(unsafe { CAR(x) }, &["type_table"]) {
        return None;
    }
    let missing = |k: &str| {
        errors.iter().any(|e| {
            e.code == "missing_value"
                && matches!(e.segments.first(), Some(Segment::Column(c)) if c == k)
        })
    };
    let columns = |list: SEXP| {
        let is_list =
            sexptype(list) == SEXPTYPE::LANGSXP && is_symbol(unsafe { CAR(list) }, "list");
        is_list.then(|| replaced(list, &missing, &with_missing))?
    };
    code(&replaced(x, &|k| k == "columns", &columns)?)
}

/// The call `x` with `f` of each argument whose name `named` accepts; `None`
/// where it accepts none or `f` gives none.
fn replaced(
    x: SEXP,
    named: &dyn Fn(&str) -> bool,
    f: &dyn Fn(SEXP) -> Option<Robj>,
) -> Option<Robj> {
    let pairs = crate::params::pairs(x);
    if !pairs.iter().any(|(k, _)| named(k)) {
        return None;
    }
    let parts = pairs.into_iter().map(|(k, e)| {
        let part = if named(&k) {
            f(e)?
        } else {
            unsafe { Robj::from_sexp(e) }
        };
        Some((k, part))
    });
    let parts: Vec<(String, Robj)> = parts.collect::<Option<_>>()?;
    call!("as.call", List::from_pairs(parts)).ok()
}

/// The call `e` of a constructor of a column's type with the argument
/// `allow_missing = TRUE`; `None` for any other expression.
fn with_missing(e: SEXP) -> Option<Robj> {
    if sexptype(e) != SEXPTYPE::LANGSXP || !names_one(unsafe { CAR(e) }, &COLUMN_CONSTRUCTORS) {
        return None;
    }
    let mut parts: Vec<(String, Robj)> = crate::params::pairs(e)
        .into_iter()
        .filter(|(k, _)| k != "allow_missing")
        .map(|(k, a)| (k, unsafe { Robj::from_sexp(a) }))
        .collect();
    parts.push(("allow_missing".to_string(), true.into()));
    call!("as.call", List::from_pairs(parts)).ok()
}

/// The code of the caller's call `x` on one line, as [`caller_code()`] takes
/// it; `None` for a call that holds a data object ([`is_data()`]).
fn code(x: &Robj) -> Option<CallExpr> {
    let x = unsafe { x.get() };
    if holds_data(x) {
        return None;
    }
    let mut n = Vec::new();
    lengths(x, &mut n);
    caller_code(&one_line(x)?, &n)
}

/// Whether the head `f` of a call is one of the functions `names` of R8, by
/// its name or as `R8::type_double`.
fn names_one(f: SEXP, names: &[&str]) -> bool {
    let name = match sexptype(f) {
        SEXPTYPE::SYMSXP => f,
        SEXPTYPE::LANGSXP if is_symbol(unsafe { CAR(f) }, "::") => unsafe { CAR(CDR(CDR(f))) },
        _ => return false,
    };
    sexptype(name) == SEXPTYPE::SYMSXP && names.contains(&&*symbol_name(name))
}

/// The unevaluated argument `name` of the user's call `user`: of
/// the call of the current frame, read by `missing()` and `substitute()` in
/// it, or the argument of that name of the call that called it, so that no
/// message names a variable of R8's code.
fn language(name: &str, user: &User) -> Option<Robj> {
    let frame = match user.call()? {
        Call::Own(frame) => *frame,
        Call::Outer(outer) => return given(outer, name),
    };
    let read = |f: &str| {
        let call = Language::from_values([Symbol::from_string(f), Symbol::from_string(name)]);
        crate::params::try_eval(unsafe { call.get() }, frame)
    };
    if read("missing")?.as_bool() != Some(false) {
        return None;
    }
    read("substitute").filter(|e| unsafe { e.get() != R_MissingArg })
}

/// The R expression `x` -> its `CallExpr`: a name, `variable()`; `a$b` and
/// `a[["b"]]`, `member()`; another call, its code with the lengths of its
/// values, which the core's `caller_code()` takes up to `SUGGESTED` values;
/// `None` for a value, such as one that `do.call()` gives.
fn expression(x: SEXP) -> Option<CallExpr> {
    match sexptype(x) {
        SEXPTYPE::SYMSXP => Some(variable(&symbol_name(x))),
        SEXPTYPE::LANGSXP => {
            let f = unsafe { CAR(x) };
            let (object, name) = unsafe { (CAR(CDR(x)), CAR(CDR(CDR(x)))) };
            let two = unsafe { CDR(CDR(CDR(x))) } == unsafe { R_NilValue };
            let named = match sexptype(name) {
                SEXPTYPE::SYMSXP if is_symbol(f, "$") => Some(symbol_name(name)),
                SEXPTYPE::STRSXP
                    if (is_symbol(f, "$") || is_symbol(f, "[[")) && xlen(name) == 1 =>
                {
                    string_elt(name, 0).map(|n| n.into_owned())
                }
                _ => None,
            };
            match named {
                Some(n) if two => Some(member(self::object(object)?, &n)),
                _ => {
                    let mut n = Vec::new();
                    lengths(x, &mut n);
                    caller_code(&one_line(x)?, &n)
                }
            }
        }
        _ => None,
    }
}

/// The R expression `x` -> its code where R writes it on one line,
/// `deparse(x, 500L)`, whose second argument is `width.cutoff`; `None` where
/// it spans more, such as a `{` of two statements, whose lines joined on one
/// would not parse. `x` is quoted, so that R does not evaluate it.
fn one_line(x: SEXP) -> Option<String> {
    let quoted = lang!("quote", Robj::from_sexp(x));
    let lines = call!("deparse", quoted, 500i32).ok()?;
    match lines.as_str_vector()?.as_slice() {
        [line] => Some(line.to_string()),
        _ => None,
    }
}

/// The R expression `x`, the object of a member -> its `CallExpr` as
/// [`expression()`] reads it, which the core's `r_member_object()` puts in
/// parentheses where the function at its head binds less tightly than the
/// member: `(if (flag) tys else tys)$site`.
fn object(x: SEXP) -> Option<CallExpr> {
    let head = (sexptype(x) == SEXPTYPE::LANGSXP)
        .then(|| unsafe { CAR(x) })
        .filter(|f| sexptype(*f) == SEXPTYPE::SYMSXP)
        .map(symbol_name);
    Some(r_member_object(expression(x)?, head.as_deref()))
}

/// Pushes onto `out` the length of each value that the code `x` writes: an
/// atomic vector's length, and one for a name.
fn lengths(x: SEXP, out: &mut Vec<usize>) {
    match sexptype(x) {
        SEXPTYPE::LANGSXP | SEXPTYPE::LISTSXP => {
            for (_, e) in crate::params::pairs(x) {
                lengths(e, out);
            }
        }
        SEXPTYPE::SYMSXP => out.push(1),
        _ => out.push(xlen(x)),
    }
}

/// Whether `x` is the symbol `name`.
fn is_symbol(x: SEXP, name: &str) -> bool {
    sexptype(x) == SEXPTYPE::SYMSXP && symbol_name(x) == name
}

/// The record `d` -> `d` with each call of its suggestions written with the
/// caller's expressions of the arguments it references
/// ([`CallExpr::with_arguments`]).
///
/// The first suggestion of a refused argument in which a name finds another's
/// function or object than R8's gives R8's ([`hint()`]), in place of each other
/// suggestion that writes the bare name.
pub(crate) fn record(d: &Diagnostic) -> Cow<'_, Diagnostic> {
    let hint = hint(&d.code);
    if hint.is_none() && d.suggestions.iter().all(|x| x.call.is_none()) {
        return Cow::Borrowed(d);
    }
    let mut d = d.clone();
    let user = User::default();
    (d.suggestions.iter_mut()).for_each(|x| written(x, &user));
    if let Some((name, hint)) = hint {
        d.suggestions
            .retain(|x| !writes_bare(&x.text(&RSyntax), &name));
        d.suggestions.insert(0, hint);
    }
    Cow::Owned(d)
}

/// The code of a refusal -> the suggestion of R8's function or trait where a
/// name in the refused argument finds another's ([`elsewhere()`]), with the
/// user's call where it is code of one line that holds no data object.
fn hint(code: &str) -> Option<(String, Suggestion)> {
    let (argument, function, named) = hinted_argument(code)?;
    let words: Option<&[&str]> = match named {
        HintedWords::Trait => None,
        HintedWords::Type => Some(TYPES),
    };
    let outer = outer_call(true)?.as_list().filter(|l| !l.is_empty())?;
    if function.is_some() && function_name(&outer.dollar("fn").ok()?).as_deref() != function {
        return None;
    }
    let refused = given(&outer, argument)?;
    let [env, ns, call] = ["env", "ns", "written"].map(|k| outer.dollar(k).ok());
    let (env, ns, call) = (env?, ns?, call?);
    let (name, holder, own) = unsafe { elsewhere(refused.get(), words, env.get(), ns.get()) }?;
    // `match.call()` copies the arguments.
    let same = |e: SEXP| unsafe { R_compute_identical(refused.get(), e, 16) } != Rboolean::FALSE;
    let mut own = Some(own);
    let parts = crate::params::pairs(unsafe { call.get() });
    let parts = parts.into_iter().map(|(tag, e)| {
        let own = if same(e) { own.take() } else { None };
        (tag, own.unwrap_or_else(|| unsafe { Robj::from_sexp(e) }))
    });
    let call = call!("as.call", List::from_pairs(parts.collect::<Vec<_>>())).ok()?;
    let call = (!holds_temporary(unsafe { call.get() })).then(|| self::code(&call));
    let hint = holder.hint(&name, words.is_some(), call.flatten());
    Some((name, hint))
}

/// Whether the code or the words `text` hold `name` without `R8::`, which the
/// refused call finds elsewhere.
fn writes_bare(text: &str, name: &str) -> bool {
    let of_name = |c: char| c.is_alphanumeric() || matches!(c, '_' | '.');
    text.match_indices(name).any(|(i, _)| {
        !text[..i].ends_with(|c| of_name(c) || c == ':')
            && !text[i + name.len()..].starts_with(of_name)
    })
}

/// The problems `errors` -> each with the call of its suggestion written as
/// [`record()`] writes a record's.
pub(crate) fn problems(errors: &[ValueError]) -> Vec<ValueError> {
    let mut out = errors.to_vec();
    let user = User::default();
    out.iter_mut()
        .filter_map(|e| e.suggestion.as_mut())
        .for_each(|x| written(x, &user));
    out
}

/// Writes the call of `s` with the caller's expressions of its arguments.
fn written(s: &mut Suggestion, user: &User) {
    let of = |name: &str| argument(name, user);
    s.call = s.call.take().map(|c| c.with_arguments(&of));
}

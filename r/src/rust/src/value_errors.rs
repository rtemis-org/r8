//! A value's problems between a call of the binding that finds them and the
//! record that words them: the core's `ValueError`s, held in an external
//! pointer of class `r8_value_errors`, which R passes to `value_abort()`
//! unread. R reads their codes alone (`r8_value_error_codes()`); the record
//! (`errors::value_problems()`, through the core's `problems::record()`),
//! whose rows give the data frame of the condition's `problems`
//! ([`record_problems()`]), reads the typed problems, and [`Given`] describes
//! the objects given to the core. The pointer
//! never reaches a user: a condition is saved and serialized, and it holds
//! the data frame. R's collector frees the problems with the pointer.

use crate::errors::Facts;
use extendr_api::Result;
use extendr_api::prelude::*;
use rtemis_r8::diagnostic::given::{GivenFactor, GivenFacts};
use rtemis_r8::diagnostic::problems::{
    Objects, SiteSuggestion, given_context, given_suggestions, optional_flag, problem_rows,
};
use rtemis_r8::diagnostic::tables::{Check, Internal};
use rtemis_r8::diagnostic::{Diagnostic, ProblemRow, Received};
use rtemis_r8::problem::r::r_path;
use rtemis_r8::problem::{RSyntax, Segment, ValuesHidden};
use rtemis_r8::validate::ValueError;

/// The problems that one call of the binding found, in the order the core
/// gives them, and the suggestions of their site, which the record states
/// after those that the problems decide.
#[derive(Debug)]
pub(crate) struct ValueErrors {
    errors: Vec<ValueError>,
    closing: Vec<SiteSuggestion>,
}

/// The problems `errors` as R holds them, an external pointer of class
/// `r8_value_errors`.
pub(crate) fn value_errors(errors: &[ValueError]) -> Robj {
    value_errors_with(errors, Vec::new())
}

/// `(errors, closing) -> Robj`: the problems `errors` with the suggestions
/// of their site `closing` ([`site_suggestions_of()`]), as R holds them.
pub(crate) fn value_errors_with(errors: &[ValueError], closing: Vec<SiteSuggestion>) -> Robj {
    let held = ValueErrors {
        errors: errors.to_vec(),
        closing,
    };
    let mut r: Robj = ExternalPtr::new(held).into();
    let _ = r.set_class(["r8_value_errors"]);
    r
}

/// `(x, row) -> Robj`: the problems of `x`, of [`value_errors_with()`], in which each row
/// `k` of a table is the row `row(k)`, both from 0.
pub(crate) fn with_rows(x: &Robj, row: &dyn Fn(u64) -> u64) -> Robj {
    let Ok(held) = <&ExternalPtr<ValueErrors>>::try_from(x) else {
        return x.clone();
    };
    let mut errors = held.errors.clone();
    errors.iter_mut().for_each(|e| e.map_rows(row));
    value_errors_with(&errors, held.closing.clone())
}

/// `Robj -> Vec<SiteSuggestion>`: the suggestions of the site that `x`, of
/// [`value_errors_with()`], holds; none for any other object.
pub(crate) fn site_suggestions_of(x: &Robj) -> Vec<SiteSuggestion> {
    <&ExternalPtr<ValueErrors>>::try_from(x).map_or_else(|_| Vec::new(), |p| p.closing.clone())
}

/// The problems that `x`, of `value_errors()`, holds. `NULL` holds none, and
/// so does a pointer of class `r8_value_errors` read back from a file, whose
/// address is null: the condition's data frame holds the problems after
/// `saveRDS()`. Any other object is refused with the core's record of the
/// failure (`Check::ValueErrors`), boxed, which the record of a value's
/// problems gives as its message and the two calls below raise as an error
/// of its text.
pub(crate) fn value_errors_of(x: &Robj) -> std::result::Result<&[ValueError], Box<Diagnostic>> {
    match <&ExternalPtr<ValueErrors>>::try_from(x) {
        Ok(p) => Ok(&p.errors),
        Err(_) if x.is_null() || x.inherits("r8_value_errors") => Ok(&[]),
        Err(_) => Err(Box::new(Internal::record_of(&Check::ValueErrors, &RSyntax))),
    }
}

/// The objects given for the places of the problems `errors`: `inputs` where
/// it is a list of them by name, and, where it is the frame of a call, the
/// arguments that hold a problem, which `base::mget()` gives, forcing those
/// arguments alone; `NULL` for none.
pub(crate) fn objects_given(errors: &[ValueError], inputs: &Robj) -> Robj {
    if !inputs.is_environment() {
        return inputs.clone();
    }
    let mut names: Vec<&str> = Vec::new();
    for e in errors {
        if let Some(Segment::Field(n) | Segment::Key(n, _) | Segment::Column(n)) =
            e.segments.first()
            && !names.contains(&n.as_str())
        {
            names.push(n);
        }
    }
    let Some(mget) = R!("base::mget").ok().and_then(|f| f.as_function()) else {
        return Robj::from(());
    };
    mget.call(pairlist!(
        x = names,
        envir = inputs.clone(),
        ifnotfound = List::from_values([Robj::from(())])
    ))
    .unwrap_or_else(|_| Robj::from(()))
}

/// The facts of the object given for the place of each of the problems
/// `errors` (`rtemis_r8::diagnostic::given::GivenFacts`), read from `inputs`,
/// a list of the objects given by name or the frame of a call
/// ([`objects_given()`]): the object named by the place, as R writes it, or,
/// for attributes within a field, the object at the problem's path; `None`
/// where no object is given.
pub(crate) fn given_facts(errors: &[ValueError], inputs: &Robj) -> Vec<Option<GivenFacts>> {
    use crate::rview::{inherits, sexptype, strings};
    let given = objects_given(errors, inputs);
    let x = unsafe { given.get() };
    if crate::rview::is_null(x) {
        return vec![None; errors.len()];
    }
    let nm = unsafe { extendr_ffi::Rf_getAttrib(x, extendr_ffi::R_NamesSymbol) };
    let names: Vec<Option<String>> = strings(nm).into_iter().map(|s| s.map(Into::into)).collect();
    let facts = |obj: extendr_ffi::SEXP| GivenFacts {
        factor: inherits(obj, "factor").then(|| GivenFactor {
            ordered: inherits(obj, "ordered"),
        }),
        data_frame: inherits(obj, "data.frame"),
        character: sexptype(obj) == extendr_ffi::SEXPTYPE::STRSXP,
    };
    errors
        .iter()
        .map(|e| {
            let place = r_path(&e.segments);
            if place.is_empty() {
                return None;
            }
            let field = names
                .iter()
                .position(|m| m.as_deref() == Some(place.as_str()))
                .map(|k| unsafe { extendr_ffi::VECTOR_ELT(x, k as isize) });
            match field {
                Some(obj) => Some(facts(obj)),
                // The attributes of an item within a field, such as an item
                // of a semi-structured value, are found at the problem's path.
                None if e.code == "unknown_attributes" => {
                    crate::rview::at_pointer(x, &e.path).map(facts)
                }
                None => None,
            }
        })
        .collect()
}

/// The objects that a call gave, as R holds them: the fact `inputs`, a list
/// of the objects by name, or the frame of a typed call; `NULL` for none.
pub(crate) struct Given(Robj);

impl Given {
    /// The objects of the fact `inputs` of `f`.
    pub(crate) fn of(f: &Facts) -> Given {
        Given(
            f.get("inputs")
                .map_or_else(|_| Robj::from(()), |x| unsafe { Robj::from_sexp(x) }),
        )
    }
}

impl Objects for Given {
    fn given(&self, errors: &[ValueError]) -> Vec<Option<GivenFacts>> {
        given_facts(errors, &self.0)
    }

    /// The argument `name` of the frame of a typed call, read by
    /// `base::mget()`, described by its class and size; `None` where the
    /// objects are no frame.
    fn argument(&self, errors: &[ValueError], name: &str) -> Option<Received> {
        if !self.0.is_environment() {
            return None;
        }
        let given = objects_given(errors, &self.0);
        let value = crate::rview::list_member(unsafe { given.get() }, name)
            .unwrap_or_else(crate::rview::nil);
        Some(crate::diagnostic::received_of(value))
    }
}

/// The codes of a value's problems.
///
/// @param x The problems, of class `r8_value_errors`, or `NULL`; another
///   object is refused as a failure of R8's own check.
/// @return Character: One code per problem.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_value_error_codes(x: Robj) -> Result<Vec<String>> {
    let errors = value_errors_of(&x).map_err(|d| crate::values::fail(d.render(&RSyntax)))?;
    Ok(errors.iter().map(|e| e.code.to_string()).collect())
}

/// The registry lacks the type of the value itself (`unknown_type` at the
/// value's own path), whose record the type object may carry; `FALSE` for the
/// unregistered type of a part of the value.
///
/// @param x The problems, of class `r8_value_errors`, or `NULL`; another
///   object is refused as a failure of R8's own check.
/// @return Logical.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_own_type_unknown(x: Robj) -> Result<bool> {
    let errors = value_errors_of(&x).map_err(|d| crate::values::fail(d.render(&RSyntax)))?;
    Ok(errors.first().is_some_and(ValueError::is_own_type_unknown))
}

/// `(rows, diagnosed) -> data frame`: the problems of a value, one row
/// for each: `code`, `path` (the JSON Pointer), `rule`, `rule_index` (from 1,
/// as `r8rules()` indexes it), `message` (the sentence in R),
/// `neutral_message` (the sentence in the neutral syntax, which
/// `r8diagnostic()` reads), `expected`, `where` (the path in R), `suggestion`
/// (the nearest allowed name or value), and `hint`, and, where `diagnosed`,
/// the list column `diagnosis`.
fn frame(rows: &[ProblemRow], diagnosed: bool) -> Robj {
    fn column<'a, T>(rows: &'a [ProblemRow], of: impl Fn(&'a ProblemRow) -> T) -> Robj
    where
        Vec<T>: Into<Robj>,
    {
        rows.iter().map(of).collect::<Vec<T>>().into()
    }
    // The rule's position among its scope's rules, from 1.
    let index = |r: &ProblemRow| r.rule_index.and_then(|i| i32::try_from(i).ok());
    let mut names = vec![
        "code",
        "path",
        "rule",
        "rule_index",
        "message",
        "neutral_message",
        "expected",
        "where",
        "suggestion",
        "hint",
    ];
    let mut values: Vec<Robj> = vec![
        column(rows, |r| r.code.as_str()),
        column(rows, |r| r.path.as_str()),
        column(rows, |r| r.rule.as_deref()),
        column(rows, index),
        column(rows, |r| r.message.as_str()),
        column(rows, |r| r.neutral_message.as_str()),
        column(rows, |r| r.expected.as_str()),
        column(rows, |r| r_path(&r.place)),
        column(rows, |r| r.suggestion.as_deref()),
        column(rows, |r| r.hint.as_deref()),
    ];
    if diagnosed {
        names.push("diagnosis");
        let of = |d: &rtemis_r8::rules::Diagnosis| crate::values::diagnosis_r(d);
        let diagnoses = rows
            .iter()
            .map(|r| r.diagnosis.as_deref().map_or(().into(), of));
        values.push(List::from_values(diagnoses).into());
    }
    let mut out: Robj = List::from_names_and_values(names, values)
        .map(Robj::from)
        .unwrap_or_default();
    let n = i32::try_from(rows.len()).unwrap_or(i32::MAX);
    let _ = out.set_attrib("row.names", vec![Rint::na(), Rint::from(-n)]);
    let _ = out.set_class(["data.frame"]);
    out
}

/// `record -> data frame or NULL`: the field `problems` of the condition of the
/// record `d` ([`frame()`]), with the column `diagnosis` unless the record
/// withholds the values found; `NULL` for a record without problems.
pub(crate) fn record_problems(d: &Diagnostic) -> Robj {
    let first = d.problems.first();
    first.map_or(().into(), |r| frame(&d.problems, !r.hidden))
}

/// The problems of a value as a data frame, of the columns of a condition's
/// field `problems` (`record_problems()`), for a result that lists problems
/// and raises none, such as that of `r8check_call()`; without the column
/// `diagnosis` where the fact `hide_values` is `TRUE` or `x` holds no
/// problems.
///
/// @param x The problems, of class `r8_value_errors`, or `NULL` for none;
///   another object is refused as a failure of R8's own check.
/// @param facts List: The facts of a message of the problems: `inputs`,
///   `input_hints`, `table`, `conform`, and `own_type` decide the column
///   `hint` (`rtemis_r8::diagnostic::problems::given_suggestions()`), and
///   `hide_values`, `TRUE` under `options(r8.show_values = FALSE)`, hides the
///   content of every value found. A fact not given is `NULL` or `FALSE`.
/// @return A data frame of one row per problem.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_value_errors_frame(x: Robj, #[extendr(default = "list()")] facts: Robj) -> Result<Robj> {
    let errors = value_errors_of(&x).map_err(|d| crate::values::fail(d.render(&RSyntax)))?;
    let f = Facts::of("r8_value_errors_frame", facts);
    let hidden = optional_flag(&f, "hide_values").map_err(|e| e.render(&RSyntax))?;
    let given = given_context(&f).map_err(|e| e.render(&RSyntax))?;
    let syntax = ValuesHidden {
        syntax: &RSyntax,
        hidden,
    };
    let hints = given_suggestions(errors, given.as_ref(), &Given::of(&f), &syntax);
    let rows = problem_rows(errors, hints, hidden, &RSyntax);
    Ok(frame(&rows, !hidden && !x.is_null()))
}

extendr_module! {
    mod value_errors;
    fn r8_value_error_codes;
    fn r8_own_type_unknown;
    fn r8_value_errors_frame;
}

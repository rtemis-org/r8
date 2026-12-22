//! A value's problems between a call of the binding that finds them and the
//! record that words them: the core's `ValueError`s, held in an external
//! pointer of class `r8_value_errors`, which R passes to `value_abort()`
//! unread. R reads their codes alone (`r8_value_error_codes()`); the record
//! (`errors::value_problems()`, through the core's `problems::record()`),
//! and the data frame of the condition's `problems`
//! (`r8_value_errors_frame()`), read the typed problems, and [`Given`]
//! describes the objects given to the core. The pointer
//! never reaches a user: a condition is saved and serialized, and it holds
//! the data frame. R's collector frees the problems with the pointer.
//! spec: R8/cleanup#typed-messages

use crate::errors::Facts;
use extendr_api::Result;
use extendr_api::prelude::*;
use rtemis_r8::diagnostic::Diagnostic;
use rtemis_r8::diagnostic::Received;
use rtemis_r8::diagnostic::given::{GivenFactor, GivenFacts};
use rtemis_r8::diagnostic::problems::{Objects, SiteSuggestion, given_context, optional_flag};
use rtemis_r8::diagnostic::tables::{Check, Internal};
use rtemis_r8::problem::r::r_path;
use rtemis_r8::problem::{Neutral, RSyntax, Segment, ValuesHidden, positioned};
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
/// spec: R8/cleanup#typed-messages
pub(crate) fn value_errors_with(errors: &[ValueError], closing: Vec<SiteSuggestion>) -> Robj {
    let held = ValueErrors {
        errors: errors.to_vec(),
        closing,
    };
    let mut r: Robj = ExternalPtr::new(held).into();
    let _ = r.set_class(["r8_value_errors"]);
    r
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

/// The sentence of the problem `e` under the syntax `s`: its typed problem's
/// sentence, or the core's text where the problem is untyped.
pub(crate) fn sentence(e: &ValueError, s: &dyn rtemis_r8::problem::Syntax) -> String {
    e.sentence(s).unwrap_or_else(|| e.message.clone())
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

/// The problems of a value as a data frame, the condition's field `problems`
/// and the result of `r8check_call()`: `code`, `path` (the JSON Pointer),
/// `rule`, `rule_index` (from 1, as `r8rules()` indexes it), `message` (the
/// sentence in R), `neutral_message` (the sentence in the neutral syntax, which
/// `r8diagnostic()` reads), `expected`, `where` (the path in R),
/// `suggestion` (the nearest allowed name or value), and `hint`, and, unless the fact `hide_values` is `TRUE` or
/// `x` holds no problems, the list column `diagnosis`.
///
/// @param x The problems, of class `r8_value_errors`, or `NULL` for none;
///   another object is refused as a failure of R8's own check.
/// @param facts List: The facts of the condition's message, which
///   `value_abort()` gives `r8_message()`: `inputs`, `input_hints`, `table`,
///   `conform`, and `own_type` decide the column `hint`
///   (`rtemis_r8::diagnostic::problems::given_suggestions()`), and
///   `hide_values`, `TRUE` under `options(r8.show_values = FALSE)`, hides the
///   content of every value found. A fact not given is `NULL` or `FALSE`.
/// @return A data frame of one row per problem.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_value_errors_frame(x: Robj, #[extendr(default = "list()")] facts: Robj) -> Result<Robj> {
    use rtemis_r8::diagnostic::problems::Item;
    let errors = value_errors_of(&x).map_err(|d| crate::values::fail(d.render(&RSyntax)))?;
    let n = errors.len();
    let f = Facts::of("r8_value_errors_frame", facts);
    let hidden = optional_flag(&f, "hide_values").map_err(|e| e.render(&RSyntax))?;
    let r = ValuesHidden {
        syntax: &RSyntax,
        hidden,
    };
    let neutral = ValuesHidden {
        syntax: &Neutral,
        hidden,
    };
    let hint = rtemis_r8::diagnostic::problems::given_suggestions(
        errors,
        given_context(&f).map_err(|e| e.render(&RSyntax))?.as_ref(),
        &Given::of(&f),
        &r,
    );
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
        errors.iter().map(|e| e.code).collect::<Vec<_>>().into(),
        errors
            .iter()
            .map(|e| e.path_in(&r))
            .collect::<Vec<_>>()
            .into(),
        errors
            .iter()
            .map(|e| e.rule.as_ref().map(|r| r.to_string()))
            .collect::<Vec<_>>()
            .into(),
        // The rule's position among its scope's rules, from 1.
        // spec: R8/class-system#positions
        errors
            .iter()
            .map(|e| e.rule_index.and_then(|i| i32::try_from(i + 1).ok()))
            .collect::<Vec<_>>()
            .into(),
        errors
            .iter()
            .map(|e| sentence(e, &r))
            .collect::<Vec<_>>()
            .into(),
        errors
            .iter()
            .map(|e| sentence(e, &neutral))
            .collect::<Vec<_>>()
            .into(),
        errors
            .iter()
            .map(|e| Item::of(e, &r).expected)
            .collect::<Vec<_>>()
            .into(),
        errors
            .iter()
            .map(|e| r_path(&positioned(&e.segments, hidden)))
            .collect::<Vec<_>>()
            .into(),
        errors
            .iter()
            .map(|e| e.nearest_shown(&r).map(str::to_string))
            .collect::<Vec<_>>()
            .into(),
        hint.into(),
    ];
    if !hidden && !x.is_null() {
        names.push("diagnosis");
        values.push(
            List::from_values(errors.iter().map(|e| {
                e.diagnosis
                    .as_deref()
                    .map_or(Robj::from(()), crate::values::diagnosis_r)
            }))
            .into(),
        );
    }
    let mut out: Robj = List::from_names_and_values(names, values)
        .map(Robj::from)
        .unwrap_or_default();
    let rows = i32::try_from(n).unwrap_or(i32::MAX);
    let _ = out.set_attrib("row.names", vec![Rint::na(), Rint::from(-rows)]);
    let _ = out.set_class(["data.frame"]);
    Ok(out)
}

extendr_module! {
    mod value_errors;
    fn r8_value_error_codes;
    fn r8_value_errors_frame;
}

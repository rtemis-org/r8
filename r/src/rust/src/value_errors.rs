//! A value's problems between a call of the binding that finds them and the
//! record that words them: the core's `ValueError`s, held in an external
//! pointer of class `r8_value_errors`, which R passes to `value_abort()`
//! unread. R reads their codes alone (`r8_value_error_codes()`); the record
//! (`errors::value_problems()`), the suggestions of the objects given
//! (`message::r8_input_hints()`), and the data frame of the condition's
//! `problems` (`r8_value_errors_frame()`) read the typed problems. The pointer
//! never reaches a user: a condition is saved and serialized, and it holds
//! the data frame. R's collector frees the problems with the pointer.
//! spec: R8/cleanup#the-calls-of-suggestions

use extendr_api::prelude::*;
use rtemis_r8::problem::r::r_path;
use rtemis_r8::problem::{Neutral, RSyntax, Segment};
use rtemis_r8::validate::ValueError;

/// The problems that one call of the binding found, in the order the core
/// gives them.
#[derive(Debug)]
pub(crate) struct ValueErrors(pub(crate) Vec<ValueError>);

/// The problems `errors` as R holds them, an external pointer of class
/// `r8_value_errors`.
pub(crate) fn value_errors(errors: &[ValueError]) -> Robj {
    let mut r: Robj = ExternalPtr::new(ValueErrors(errors.to_vec())).into();
    let _ = r.set_class(["r8_value_errors"]);
    r
}

/// The problems that `x`, of `value_errors()`, holds; none for `NULL` or
/// another object.
pub(crate) fn value_errors_of(x: &Robj) -> &[ValueError] {
    match <&ExternalPtr<ValueErrors>>::try_from(x) {
        Ok(p) => &p.0,
        Err(_) => &[],
    }
}

/// The sentence of the problem `e` under the syntax `s`: its typed problem's
/// sentence, or the core's text where the problem is untyped.
pub(crate) fn sentence(e: &ValueError, s: &dyn rtemis_r8::problem::Syntax) -> String {
    match &e.problem {
        Some(p) => p.sentence(&e.segments, e.found.as_ref(), e.suggestion.as_deref(), s),
        None => e.message.clone(),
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
        if let Some(Segment::Field(n) | Segment::Key(n) | Segment::Column(n)) = e.segments.first()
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

/// The codes of a value's problems.
///
/// @param x The problems, of class `r8_value_errors`, or `NULL`.
/// @return Character: One code per problem.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_value_error_codes(x: Robj) -> Vec<String> {
    value_errors_of(&x)
        .iter()
        .map(|e| e.code.to_string())
        .collect()
}

/// The problems of a value as a data frame, the condition's field `problems`
/// and the result of `r8check_call()`: `code`, `path` (the JSON Pointer),
/// `rule`, `rule_index` (from 1, as `r8rules()` indexes it), `message` (the
/// sentence in R), `neutral_message` (the sentence in the neutral syntax, which
/// `r8diagnostic()` reads), `expected`, `where` (the path in R),
/// `suggestion`, and `hint`, and, where `show_values` and `x` holds problems,
/// the list column `diagnosis`.
///
/// @param x The problems, of class `r8_value_errors`, or `NULL` for none.
/// @param hints Optional character: The suggestion of each problem that the
///   object given decides (`r8_input_hints()`), `NA` where none applies.
/// @param show_values Logical: Whether the frame holds the values that a
///   violated rule read; `FALSE` under `options(r8.show_values = FALSE)`.
/// @return A data frame of one row per problem.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_value_errors_frame(x: Robj, hints: Robj, show_values: bool) -> Robj {
    use rtemis_r8::diagnostic::problems::Item;
    let errors = value_errors_of(&x);
    let n = errors.len();
    let hints = crate::rview::strings(unsafe { hints.get() });
    let hint: Vec<Option<String>> = (0..n)
        .map(|i| hints.get(i).cloned().flatten().map(|h| h.into_owned()))
        .collect();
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
            .map(|e| e.path.as_str())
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
            .map(|e| sentence(e, &RSyntax))
            .collect::<Vec<_>>()
            .into(),
        errors
            .iter()
            .map(|e| sentence(e, &Neutral))
            .collect::<Vec<_>>()
            .into(),
        errors
            .iter()
            .map(|e| Item::of(e, &RSyntax).expected)
            .collect::<Vec<_>>()
            .into(),
        errors
            .iter()
            .map(|e| r_path(&e.segments))
            .collect::<Vec<_>>()
            .into(),
        errors
            .iter()
            .map(|e| e.suggestion.clone())
            .collect::<Vec<_>>()
            .into(),
        hint.into(),
    ];
    if show_values && !x.is_null() {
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
    out
}

extendr_module! {
    mod value_errors;
    fn r8_value_error_codes;
    fn r8_value_errors_frame;
}

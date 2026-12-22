//! The conversions between instants and civil date-times in R:
//! `r8as_civil()`, `r8as_instant()`, and `r8with_zone()`. Each reads its R
//! arguments, checks `x` against the type that the conversion reads, converts
//! through `rtemis_r8::civil`, which decides each refusal, and returns the
//! vector, or what refuses its arguments: the problems of values of `x`, of
//! class `r8_problems`, or the record of a refusal, of class `r8_refused`.
//! A civil date-time is R8's S3 class `r8_civil_datetime`, a double of whole
//! microseconds from the civil reading 1970-01-01T00:00:00, `NA_real_` for a
//! missing value. spec: R8/class-system#values-in-r

use extendr_api::prelude::*;
use extendr_ffi::{R_xlen_t, REAL, Rf_allocVector, Rf_protect, Rf_unprotect, SEXP, SEXPTYPE};
use rtemis_r8::civil::{Refusal, Refused, Zone};
use rtemis_r8::diagnostic::Diagnostic;
use rtemis_r8::diagnostic::conversions::{Named, Subject};
use rtemis_r8::diagnostic::facts::{Takes, WrongKind};
use rtemis_r8::diagnostic::relations::Relation;
use rtemis_r8::ir::FieldType;
use rtemis_r8::problem::RSyntax;

use crate::construct::{character, set_attr};
use crate::fieldtype::{Arg, constructor_refusal};
use crate::rview::{
    attr, inherits, is_null, number_elt, sexptype, string_elt, sym_class, sym_names, sym_tzone,
    xlen,
};

const AS_CIVIL: &str = "R8::as_civil";
const AS_INSTANT: &str = "R8::as_instant";
const WITH_ZONE: &str = "R8::with_zone";

/// The record of the refusal `r`, as R raises it.
fn refusal(r: &Relation) -> Robj {
    crate::table::refusal(&Diagnostic::refusal(r, &RSyntax))
}

/// The refusal of `x`, of a kind other than the function takes.
fn wrong_kind(x: SEXP, takes: Takes) -> Robj {
    crate::table::refusal(
        &WrongKind {
            argument: "x".into(),
            takes,
            received: crate::diagnostic::received_of(x),
        }
        .record(&RSyntax),
    )
}

/// The argument `zone` of `function`: `NULL`, or one name of the bundled IANA
/// database, spelled as it spells it.
fn zone_arg(function: &str, zone: &Robj) -> std::result::Result<Option<Zone>, Robj> {
    let name = crate::fieldtype::string(unsafe { zone.get() }, "zone").map_err(|e| {
        constructor_refusal(
            function,
            &[Arg {
                name: "zone",
                key: "string",
                value: zone,
            }],
            e,
        )
    })?;
    name.map(|n| zone_from_name(function, false, &n, unsafe { zone.get() }))
        .transpose()
}

/// The zone `name`, which the argument `zone` gives, or the `tzone` of the
/// values `x` where `of_values` is set; a name that the database does not
/// hold is refused with the name nearest to it.
fn zone_from_name(
    function: &str,
    of_values: bool,
    name: &str,
    given: SEXP,
) -> std::result::Result<Zone, Robj> {
    Zone::from_name(name).map_err(|_| {
        refusal(&Relation::ZoneUnknown {
            function: function.to_string(),
            argument: if of_values { "x" } else { "zone" }.to_string(),
            of_values,
            zone: name.to_string(),
            nearest: rtemis_r8::zone::nearest(name),
            received: crate::diagnostic::received_of(given),
        })
    })
}

/// The problems of the values of `x` against a vector of `element` with
/// `na = TRUE`, whose attributes, such as names, the conversion keeps and the check
/// does not read, and whose zone it does not read where `zone_unread`, for
/// `r8as_civil()`, which replaces the zone with its argument `zone` or reads it
/// and refuses a name outside the IANA database with its own refusal
/// (`validate::Options::zone_unread`).
fn check_values(
    x: SEXP,
    element: FieldType,
    zone_unread: bool,
) -> std::result::Result<Vec<rtemis_r8::validate::Change>, Robj> {
    let ty = FieldType::Vec {
        element: Box::new(FieldType::Option {
            inner: Box::new(element),
        }),
        min_length: None,
        max_length: None,
        unique: false,
    };
    let docs = crate::declare::registry().snapshot();
    let options = rtemis_r8::validate::Options {
        zone_unread,
        ..crate::conversion::options()
    };
    let checked = crate::rview::with_attribute_check_off(|| {
        crate::signature::check_value_with(x, &ty, &docs, Some("x"), options)
    });
    if checked.errors.is_empty() {
        Ok(checked.changes)
    } else {
        Err(crate::construct::problems(&checked.errors)
            .unwrap_or_else(|e| Robj::from(e.to_string())))
    }
}

/// The present numbers of the double or integer vector `x`, `None` for `NA`
/// and `NaN`.
fn numbers(x: SEXP) -> impl ExactSizeIterator<Item = Option<f64>> {
    (0..xlen(x)).map(move |i| number_elt(x, i).filter(|d| !d.is_nan()))
}

/// A double vector of `n` values that `fill` writes in order, each value
/// divided by `scale` and `NA_real_` for `None`, with the class `class` and
/// the names `names`; the refusal that `fill` returns otherwise.
fn doubles(
    n: usize,
    names: SEXP,
    class: &[&str],
    scale: f64,
    fill: impl FnOnce(&mut dyn FnMut(Option<i64>)) -> std::result::Result<(), Robj>,
) -> std::result::Result<Robj, Robj> {
    let r = unsafe {
        let v = Rf_protect(Rf_allocVector(SEXPTYPE::REALSXP, n as R_xlen_t));
        let r = Robj::from_sexp(v);
        Rf_unprotect(1);
        r
    };
    let out = unsafe { REAL(r.get()) };
    let mut k = 0usize;
    fill(&mut |m: Option<i64>| {
        if k < n {
            // SAFETY: `k` is below the length of the vector.
            unsafe { *out.add(k) = m.map_or(extendr_ffi::R_NaReal, |m| m as f64 / scale) };
        }
        k += 1;
    })?;
    if !is_null(names) {
        set_attr(&r, sym_names(), names);
    }
    set_attr(&r, sym_class(), unsafe { character(class).get() });
    Ok(r)
}

/// The relation of a value that the zone refuses.
fn reading_refusal(
    function: &str,
    zone: &str,
    shown: String,
    r: &Refused<f64, Refusal>,
    x: SEXP,
) -> Robj {
    refusal(&Relation::ReadingRefused {
        function: function.to_string(),
        zone: zone.to_string(),
        index: r.index,
        value: shown,
        refusal: r.refusal.clone(),
        count: r.count,
        received: crate::diagnostic::received_of(x),
    })
}

/// `r8as_civil()`: the civil date-times of `x`. A character vector reads as
/// the texts of civil date-times (`civil::parse()`), and an
/// `r8_civil_datetime` is returned as given, each without a zone. A `POSIXct`
/// reads in `zone`, whatever its own zone, a name outside the IANA database
/// included, or in its own zone where `zone` is `NULL`, which the database
/// names (`zone_unknown`, with its repairs); an unset zone requires `zone`.
/// An instant between two microseconds is refused (`not_microsecond`), or
/// reads at the nearer, a tie at the even one, under the call's
/// `round_to_microsecond`, which the call's message states
/// (`datetime_rounded`). Names are kept. spec: R8/class-system#values-in-r
///
/// @param x Character, `POSIXct`, or `r8_civil_datetime`: The values.
/// @param zone Optional Character: A name of the IANA time zone database.
/// @return An `r8_civil_datetime`, or the refusal.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_as_civil(x: Robj, zone: Robj) -> Robj {
    let xs = unsafe { x.get() };
    let zone_given = match zone_arg(AS_CIVIL, &zone) {
        Ok(z) => z,
        Err(r) => return r,
    };
    let civil_input = inherits(xs, "r8_civil_datetime")
        || (sexptype(xs) == SEXPTYPE::STRSXP && is_null(attr(xs, sym_class())));
    if civil_input && zone_given.is_some() {
        return refusal(&Relation::ZoneNotApplicable {
            function: AS_CIVIL.to_string(),
            received: crate::diagnostic::received_of(xs),
        });
    }
    let names = attr(xs, sym_names());
    let result = if inherits(xs, "r8_civil_datetime") {
        if let Err(r) = check_values(xs, FieldType::CivilDatetime, false) {
            return r;
        }
        return x;
    } else if sexptype(xs) == SEXPTYPE::STRSXP && is_null(attr(xs, sym_class())) {
        if let Err(r) = check_values(xs, FieldType::Character(Default::default()), false) {
            return r;
        }
        let texts = (0..xlen(xs)).map(|i| string_elt(xs, i));
        doubles(xlen(xs), names, &["r8_civil_datetime"], 1.0, |out| {
            rtemis_r8::civil::convert(texts, |t| rtemis_r8::civil::parse(t).ok_or(()), out).map_err(
                |r| {
                    refusal(&Relation::CivilTextInvalid {
                        function: AS_CIVIL.to_string(),
                        index: r.index,
                        text: r.value.into_owned(),
                        count: r.count,
                        received: crate::diagnostic::received_of(xs),
                    })
                },
            )
        })
    } else if inherits(xs, "POSIXct")
        && matches!(sexptype(xs), SEXPTYPE::REALSXP | SEXPTYPE::INTSXP)
    {
        let instants = FieldType::PosixctOpen {
            round_to_microsecond: false,
        };
        let changes = match check_values(xs, instants, true) {
            Ok(changes) => changes,
            Err(r) => return r,
        };
        let (zone, name) = match zone_given {
            Some(z) => {
                let n = crate::fieldtype::string(unsafe { zone.get() }, "zone")
                    .ok()
                    .flatten()
                    .unwrap_or_default();
                (z, n)
            }
            None => match crate::rview::host_zone(xs).name() {
                Some(n) => {
                    let n = n.to_string();
                    match zone_from_name(AS_CIVIL, true, &n, attr(xs, sym_tzone())) {
                        Ok(z) => (z, n),
                        Err(r) => return r,
                    }
                }
                None => {
                    return refusal(&Relation::ZoneRequired {
                        function: AS_CIVIL.to_string(),
                        instants: true,
                        received: crate::diagnostic::received_of(xs),
                    });
                }
            },
        };
        doubles(xlen(xs), names, &["r8_civil_datetime"], 1.0, |out| {
            rtemis_r8::civil::convert(
                numbers(xs),
                |s| zone.civil(rtemis_r8::access::micros_nearest(*s)),
                out,
            )
            .map_err(|r| {
                let shown =
                    rtemis_r8::canonical::datetime_text(rtemis_r8::access::micros_nearest(r.value));
                reading_refusal(AS_CIVIL, &name, shown, &r, xs)
            })
        })
        .inspect(|_| {
            let function = Named::Function(AS_CIVIL.to_string());
            crate::conversion::note(Subject::given_values(function), changes);
        })
    } else {
        return wrong_kind(xs, Takes::CivilSource);
    };
    result.unwrap_or_else(|r| r)
}

/// `r8as_instant()`: the instants at which the clocks of `zone` read the
/// civil date-times `x`, a `POSIXct` whose `tzone` is `zone`. A reading that
/// the zone skips or shows twice is refused. Names are kept.
/// spec: R8/class-system#values-in-r
///
/// @param x An `r8_civil_datetime`: The civil date-times.
/// @param zone Character: A name of the IANA time zone database.
/// @return A `POSIXct`, or the refusal.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_as_instant(x: Robj, zone: Robj) -> Robj {
    let xs = unsafe { x.get() };
    let zone_given = match zone_arg(AS_INSTANT, &zone) {
        Ok(z) => z,
        Err(r) => return r,
    };
    if !inherits(xs, "r8_civil_datetime") {
        return wrong_kind(xs, Takes::CivilDatetime);
    }
    if let Err(r) = check_values(xs, FieldType::CivilDatetime, false) {
        return r;
    }
    let Some(z) = zone_given else {
        return refusal(&Relation::ZoneRequired {
            function: AS_INSTANT.to_string(),
            instants: false,
            received: crate::diagnostic::received_of(xs),
        });
    };
    let name = crate::fieldtype::string(unsafe { zone.get() }, "zone")
        .ok()
        .flatten()
        .unwrap_or_default();
    let names = attr(xs, sym_names());
    let r = doubles(xlen(xs), names, &["POSIXct", "POSIXt"], 1e6, |out| {
        rtemis_r8::civil::convert(numbers(xs), |m| z.instant(*m as i64), out).map_err(|r| {
            let shown = rtemis_r8::civil::display(r.value as i64);
            reading_refusal(AS_INSTANT, &name, shown, &r, xs)
        })
    });
    match r {
        Ok(r) => {
            set_attr(&r, sym_tzone(), unsafe { character(&[&name]).get() });
            r
        }
        Err(r) => r,
    }
}

/// `r8with_zone()`: the instants `x` with the zone `zone` as their `tzone`,
/// `""` for `NULL`, the unset zone; the instants are kept as given.
/// spec: R8/class-system#values-in-r
///
/// @param x A `POSIXct`: The instants.
/// @param zone Optional Character: A name of the IANA time zone database.
/// @return A `POSIXct`, or the refusal.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_with_zone(x: Robj, zone: Robj) -> Robj {
    let xs = unsafe { x.get() };
    if let Err(r) = zone_arg(WITH_ZONE, &zone) {
        return r;
    }
    if !(inherits(xs, "POSIXct") && matches!(sexptype(xs), SEXPTYPE::REALSXP | SEXPTYPE::INTSXP)) {
        return wrong_kind(xs, Takes::Posixct);
    }
    let name = crate::fieldtype::string(unsafe { zone.get() }, "zone")
        .ok()
        .flatten()
        .unwrap_or_default();
    let r = x.duplicate();
    set_attr(&r, sym_tzone(), unsafe { character(&[&name]).get() });
    r
}

/// The texts of the civil date-times `x` (`civil::display()`): the date and
/// the time of day, `YYYY-MM-DD HH:MM:SS`, with the fraction of a second where
/// it is not zero; `NA` for a missing value. The binding reads the doubles
/// without a check of their class, which R's methods of `r8_civil_datetime`
/// give. spec: R8/class-system#values-in-r
///
/// @param x An `r8_civil_datetime`.
/// @return Character.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_civil_format(x: Robj) -> Strings {
    let xs = unsafe { x.get() };
    Strings::from_values(numbers(xs).map(|m| match m {
        Some(m) if m.is_finite() && m.fract() == 0.0 => {
            Rstr::from(rtemis_r8::civil::display(m as i64))
        }
        Some(m) => Rstr::from(format!("{m} microseconds")),
        None => Rstr::na(),
    }))
}

/// The microseconds of the civil date-times `value`, which the argument
/// `argument` of R's method of `r8_civil_datetime` gives: an
/// `r8_civil_datetime`, or a vector of `NA`, which is missing civil
/// date-times; the refusal of a value of another kind (`not_civil_datetime`).
/// spec: R8/class-system#values-in-r
///
/// @param value The value.
/// @param argument Character: The argument, such as `"value"`.
/// @return Double, without a class, or the refusal.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_civil_values(value: Robj, argument: &str) -> Robj {
    let vs = unsafe { value.get() };
    let all_missing = matches!(sexptype(vs), SEXPTYPE::LGLSXP)
        && is_null(attr(vs, sym_class()))
        && (0..xlen(vs)).all(|i| number_elt(vs, i).is_none());
    if inherits(vs, "r8_civil_datetime") || all_missing {
        let r = unsafe {
            let v = Rf_protect(Rf_allocVector(SEXPTYPE::REALSXP, xlen(vs) as R_xlen_t));
            let r = Robj::from_sexp(v);
            Rf_unprotect(1);
            r
        };
        let out = unsafe { REAL(r.get()) };
        for (k, m) in (0..xlen(vs)).map(|i| number_elt(vs, i)).enumerate() {
            // SAFETY: `k` is below the length of the vector.
            unsafe { *out.add(k) = m.unwrap_or(extendr_ffi::R_NaReal) };
        }
        return r;
    }
    crate::table::refusal(
        &WrongKind {
            argument: argument.to_string(),
            takes: Takes::CivilDatetime,
            received: crate::diagnostic::received_of(vs),
        }
        .record(&RSyntax),
    )
}

extendr_module! {
    mod civil;
    fn r8_as_civil;
    fn r8_as_instant;
    fn r8_with_zone;
    fn r8_civil_format;
    fn r8_civil_values;
}

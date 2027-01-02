//! The field-type constructors and `rule()` of the declaration API: each reads
//! its R arguments, builds through `rtemis_r8::ir::build`, which holds the
//! checks and their messages, and writes the result as the R list of its
//! class. R's own surface, the names of its operators and functions in a
//! rule, is the only part that lives here.
//!
//! Each routine returns the built list, or what refuses its arguments
//! ([`constructor_refusal()`]): the problems of an argument that fails its declared type
//! or of arguments that break a rule over them, of class `r8_problems`; the
//! record of an argument of the wrong kind or of a pattern that does not
//! compile, of class `r8_refused`; or, for the expression of a field's
//! `compute` and every other refusal, the record of the error, which the core
//! words as a typed message (`rtemis_r8::diagnostic::messages::build`), of
//! class `r8_refused` ([`build_refusal()`]).

use extendr_api::prelude::*;
use extendr_ffi::{
    CAR, CDR, INTEGER, LOGICAL, PRINTNAME, R_CHAR, R_MissingArg, REAL, SEXP, SEXPTYPE, TAG,
};
use rtemis_r8::diagnostic::{Received, messages};
use rtemis_r8::ir::build::{self, BuildError, DoubleSpec};
use rtemis_r8::ir::{FieldType, Logic, Operator};
use rtemis_r8::name::QualifiedName;
use rtemis_r8::problem::RSyntax;
use rtemis_r8::rules::spelling::{SPELLINGS, r_operator};
use rtemis_r8::rules::{
    ClosureFault, Closures, ExprPlace, ReadFault, is_arithmetic, of_function, operand_counts,
};

use crate::rview::{attr_string, inherits, is_null, sexptype, string_elt, sym_r8_name, xlen};

type Built<T> = std::result::Result<T, BuildError>;

const NA_INTEGER: i32 = i32::MIN;

/// One number, or `NULL`; integers read as doubles, and `NA` is not a number.
/// An infinity is one, which the builder of the type admits or refuses.
fn number(x: SEXP, arg: &'static str) -> Built<Option<f64>> {
    if is_null(x) {
        return Ok(None);
    }
    let v = match (sexptype(x), xlen(x)) {
        (SEXPTYPE::REALSXP, 1) if !inherits(x, "factor") => unsafe { *REAL(x) },
        (SEXPTYPE::INTSXP, 1) if !inherits(x, "factor") => match unsafe { *INTEGER(x) } {
            NA_INTEGER => f64::NAN,
            i => f64::from(i),
        },
        _ => return Err(BuildError::NotOneNumber { arg: arg.into() }),
    };
    if v.is_nan() {
        Err(BuildError::NotOneNumber { arg: arg.into() })
    } else {
        Ok(Some(v))
    }
}

/// A numeric vector, or `NULL`; `NA` reads as NaN, which the builders reject.
fn numbers(x: SEXP, arg: &'static str) -> Built<Option<Vec<f64>>> {
    if is_null(x) {
        return Ok(None);
    }
    let n = xlen(x);
    match sexptype(x) {
        SEXPTYPE::REALSXP => Ok(Some(unsafe { crate::rview::slice(REAL(x), n) }.to_vec())),
        SEXPTYPE::INTSXP => Ok(Some(
            unsafe { crate::rview::slice(INTEGER(x), n) }
                .iter()
                .map(|&i| {
                    if i == NA_INTEGER {
                        f64::NAN
                    } else {
                        f64::from(i)
                    }
                })
                .collect(),
        )),
        _ => Err(BuildError::NotOneNumber { arg: arg.into() }),
    }
}

/// A character vector without `NA`, or `NULL`.
pub(crate) fn strings(x: SEXP, arg: &'static str) -> Built<Option<Vec<String>>> {
    if is_null(x) {
        return Ok(None);
    }
    if sexptype(x) != SEXPTYPE::STRSXP {
        return Err(BuildError::NotStrings { arg: arg.into() });
    }
    (0..xlen(x))
        .map(|i| {
            string_elt(x, i)
                .map(|s| s.into_owned())
                .ok_or_else(|| BuildError::MissingString { arg: arg.into() })
        })
        .collect::<Built<Vec<_>>>()
        .map(Some)
}

/// One string, or `NULL`.
pub(crate) fn string(x: SEXP, arg: &'static str) -> Built<Option<String>> {
    if is_null(x) {
        return Ok(None);
    }
    match (sexptype(x), xlen(x)) {
        (SEXPTYPE::STRSXP, 1) => string_elt(x, 0)
            .map(|s| Some(s.into_owned()))
            .ok_or_else(|| BuildError::NotOneString { arg: arg.into() }),
        _ => Err(BuildError::NotOneString { arg: arg.into() }),
    }
}

/// One `TRUE` or `FALSE`.
fn flag(x: SEXP, arg: &'static str) -> Built<bool> {
    let given = (sexptype(x) == SEXPTYPE::LGLSXP && xlen(x) == 1).then(|| unsafe { *LOGICAL(x) });
    match given {
        Some(0) => Ok(false),
        Some(1) => Ok(true),
        _ => Err(BuildError::NotFlag { arg: arg.into() }),
    }
}

/// The qualified name of an R8 type object.
fn type_name(x: SEXP) -> Built<QualifiedName> {
    attr_string(x, sym_r8_name())
        .and_then(|n| QualifiedName::parse(&n).ok())
        .ok_or(BuildError::NotFieldType)
}

/// A field type argument: an `r8_field_type` or an R8 type object.
pub(crate) fn field_type(x: SEXP) -> Built<FieldType> {
    if inherits(x, "r8_field_type") {
        crate::irde::from_r(x).map_err(|_| BuildError::NotFieldType)
    } else if inherits(x, "r8_type") {
        type_name(x).map(build::named_type)
    } else {
        Err(BuildError::NotFieldType)
    }
}

/// The column type of the IR that the field type argument `x` declares in a
/// column (`rtemis_r8::ir::is_column_type()`); `None` for an object that is no
/// field type and for `optional()` of a factor type.
pub(crate) fn column_type(x: SEXP) -> Option<FieldType> {
    let ty = field_type(x).ok()?;
    (!matches!(&ty, FieldType::Option { inner } if inner.is_factor())).then_some(ty)
}

/// The R list of a field type, of class `r8_field_type`.
pub(crate) fn field_type_list(t: &FieldType) -> Robj {
    let mut out = crate::irser::to_r(t).unwrap_or_else(|e| Robj::from(e.to_string()));
    let _ = out.set_class(["r8_field_type"]);
    out
}

/// The types of a table's columns that the record `record` holds
/// (`rtemis_r8::record::encode_column_types()`), as a named list of
/// `r8_field_type` objects in the record's order, each distinct type built
/// once. Another package gives R8 the column types that it decides in this
/// form, such as a reader of files.
///
/// @param record Raw: The record.
/// @return Named list; for a record that does not read, such as one of another
///   build's format, the refusal of the core's record (`r8_refused`,
///   `RecordHolder::record()`).
/// @keywords internal
/// @noRd
#[extendr]
fn r8_column_types_of_record(record: Raw) -> extendr_api::Result<Robj> {
    use rtemis_r8::diagnostic::records::RecordHolder::ColumnTypes;
    let columns = match rtemis_r8::record::decode_column_types(record.as_slice()) {
        Ok(columns) => columns,
        Err(e) => return Ok(crate::table::refusal(&ColumnTypes.record(&e, &RSyntax))),
    };
    let mut built: std::collections::HashMap<Vec<u8>, Robj> = std::collections::HashMap::new();
    let values: Vec<Robj> = columns
        .iter()
        .map(|(_, t)| {
            built
                .entry(rtemis_r8::record::type_bytes(t))
                .or_insert_with(|| field_type_list(t))
                .clone()
        })
        .collect();
    let mut out = List::from_values(values);
    out.set_names(columns.iter().map(|(n, _)| n.as_str()))?;
    Ok(out.into())
}

/// An argument of a constructor as [`constructor_refusal()`] reads it: its name, the key
/// of its declared type (`rtemis_r8::arguments::field_type()`), `""` for an
/// argument that no type of one value states, and its value.
pub(crate) struct Arg<'a> {
    pub(crate) name: &'static str,
    pub(crate) key: &'static str,
    pub(crate) value: &'a Robj,
}

/// What refuses the arguments `args` of the constructor `function`, which its
/// builder refused with `e`: the problems of the arguments that fail their
/// declared types, then of the rules over the arguments
/// (`rtemis_r8::arguments::rules()`), as `r8_problems`; otherwise the record of
/// a field type of the wrong kind (`not_field_type`), of keys that are not a
/// character type (`not_character_type`), of a zone that the database does not
/// name (`zone_unknown`), of `type_factor()` without levels
/// (`factor_levels_missing`), or of a pattern that does not compile
/// (`pattern_invalid`), as `r8_refused`; otherwise the record of `e`
/// ([`build_refusal()`]).
pub(crate) fn constructor_refusal(function: &str, args: &[Arg], e: BuildError) -> Robj {
    let docs = crate::declare::registry().snapshot();
    let mut errors = Vec::new();
    for a in args {
        let v = unsafe { a.value.get() };
        // `NULL` leaves out an argument of one value, but a flag.
        if is_null(v) && a.key != "flag" {
            continue;
        }
        if let Some(ty) = rtemis_r8::arguments::field_type(a.key) {
            errors.extend(crate::signature::errors_of(v, &ty, &docs, Some(a.name)));
        }
    }
    if errors.is_empty()
        && let Ok(r) = rtemis_r8::arguments::rules(function)
    {
        // Each field of the rules, named, with its argument or NULL.
        let list: Robj = List::from_pairs(r.fields.iter().map(|f| {
            let value = args
                .iter()
                .find(|a| a.name == f.name.as_str())
                .map_or_else(|| Robj::from(()), |a| a.value.clone());
            (f.name.as_str(), value)
        }))
        .into();
        errors = crate::signature::argument_problems(r, unsafe { list.get() }, &docs);
    }
    if !errors.is_empty() {
        return crate::construct::problems(&errors).unwrap_or_else(|x| Robj::from(x.to_string()));
    }
    crate::table::refusal(&messages::build::refusal(
        &e,
        function,
        &Given(args),
        &RSyntax,
    ))
}

/// The arguments of a constructor, as R describes them in a refusal.
struct Given<'a>(&'a [Arg<'a>]);

impl Given<'_> {
    /// The argument `name`, `NULL` where the call has none.
    fn value(&self, name: &str) -> SEXP {
        (self.0.iter())
            .find(|a| a.name == name)
            .map_or(crate::rview::nil(), |a| unsafe { a.value.get() })
    }
}

impl messages::build::Described for Given<'_> {
    fn received(&self, name: &str) -> Received {
        crate::diagnostic::received_of(self.value(name))
    }
    fn given(&self, name: &str) -> Received {
        crate::diagnostic::given_of(self.value(name))
    }
}

/// The record of `e`, worded by the core in R's syntax
/// (`rtemis_r8::diagnostic::messages::build`), of class `r8_refused`, from
/// which R raises its condition.
pub(crate) fn build_refusal(e: &BuildError) -> Robj {
    build_refusal_given(e, |_| crate::rview::nil())
}

/// [`build_refusal()`] with the description of the argument that `e` refuses,
/// which `value` gives by its name.
fn build_refusal_given(e: &BuildError, value: impl Fn(&str) -> SEXP) -> Robj {
    let received = (e.argument()).map(|arg| crate::diagnostic::given_of(value(arg)));
    crate::table::refusal(&rtemis_r8::diagnostic::Diagnostic::message_given(
        e, received, &RSyntax,
    ))
}

/// `(object, argument) -> refusal`: the refusal of an object given as the text
/// `arg` of a declaration, `description`, `unit`, or `tag`; `None` for one
/// string.
pub(crate) fn text_refusal(x: &Robj, arg: &str) -> Option<Robj> {
    use rtemis_r8::diagnostic::messages::declaration::DescriptionInvalid;
    let sexp = unsafe { x.get() };
    let refused = BuildError::NotOneString { arg: arg.into() };
    let message: &dyn rtemis_r8::diagnostic::messages::Message = match arg {
        "description" => &DescriptionInvalid {},
        _ => &refused,
    };
    crate::reader::one_string(sexp).is_none().then(|| {
        crate::table::refusal(&rtemis_r8::diagnostic::Diagnostic::message_given(
            message,
            Some(crate::diagnostic::given_of(sexp)),
            &RSyntax,
        ))
    })
}

/// The bounds of `type_double()`, with the defaults of its other arguments.
fn bounds(
    min: &Robj,
    max: &Robj,
    exclusive_min: &Robj,
    exclusive_max: &Robj,
) -> Built<DoubleSpec<'static>> {
    unsafe {
        Ok(DoubleSpec {
            min: number(min.get(), "min")?,
            max: number(max.get(), "max")?,
            exclusive_min: number(exclusive_min.get(), "exclusive_min")?,
            exclusive_max: number(exclusive_max.get(), "exclusive_max")?,
            ..Default::default()
        })
    }
}

/// `type_logical()`, `type_position()`, `type_date()`, and
/// `type_civil_datetime()`, the constructors of an atomic type whose one
/// argument is `allow_missing`; `kind` is the type's kind in the IR, `"logical"`,
/// `"position"`, `"date"`, or else `"civil_datetime"`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_ft_atomic(kind: &str, allow_missing: Robj) -> Robj {
    let (ty, function) = match kind {
        "logical" => (FieldType::Logical, "R8::type_logical"),
        "position" => (FieldType::Position, "R8::type_position"),
        "date" => (FieldType::Date, "R8::type_date"),
        _ => (FieldType::CivilDatetime, "R8::type_civil_datetime"),
    };
    with_missing(Ok(ty), &allow_missing).map_or_else(
        |e| {
            constructor_refusal(
                function,
                &[Arg {
                    name: "allow_missing",
                    key: "flag",
                    value: &allow_missing,
                }],
                e,
            )
        },
        |t| field_type_list(&t),
    )
}

/// The type `built` of a constructor with its argument `allow_missing`
/// (`rtemis_r8::ir::build::with_missing()`), or the refusal of either.
fn with_missing(built: Built<FieldType>, allow_missing: &Robj) -> Built<FieldType> {
    let ty = built?;
    Ok(build::with_missing(
        ty,
        flag(unsafe { allow_missing.get() }, "allow_missing")?,
    ))
}

/// `type_integer()`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_ft_integer(
    min: Robj,
    max: Robj,
    values: Robj,
    whole_doubles: Robj,
    allow_missing: Robj,
) -> Robj {
    let built = (|| {
        let v = numbers(unsafe { values.get() }, "values")?;
        build::integer(
            number(unsafe { min.get() }, "min")?,
            number(unsafe { max.get() }, "max")?,
            v.as_deref(),
            flag(unsafe { whole_doubles.get() }, "whole_doubles")?,
        )
    })();
    let built = with_missing(built, &allow_missing);
    built.map_or_else(
        |e| {
            constructor_refusal(
                "R8::type_integer",
                &[
                    Arg {
                        name: "min",
                        key: "integer_bound",
                        value: &min,
                    },
                    Arg {
                        name: "max",
                        key: "integer_bound",
                        value: &max,
                    },
                    Arg {
                        name: "values",
                        key: "integer_numbers",
                        value: &values,
                    },
                    Arg {
                        name: "whole_doubles",
                        key: "flag",
                        value: &whole_doubles,
                    },
                    Arg {
                        name: "allow_missing",
                        key: "flag",
                        value: &allow_missing,
                    },
                ],
                e,
            )
        },
        |t| field_type_list(&t),
    )
}

/// `type_double()`.
/// @keywords internal
/// @noRd
#[allow(clippy::too_many_arguments)]
#[extendr]
fn r8_ft_double(
    min: Robj,
    max: Robj,
    exclusive_min: Robj,
    exclusive_max: Robj,
    values: Robj,
    integers: Robj,
    allow_missing: Robj,
) -> Robj {
    let built = (|| {
        let b = bounds(&min, &max, &exclusive_min, &exclusive_max)?;
        let v = numbers(unsafe { values.get() }, "values")?;
        build::double(DoubleSpec {
            values: v.as_deref(),
            integers: flag(unsafe { integers.get() }, "integers")?,
            ..b
        })
    })();
    let built = with_missing(built, &allow_missing);
    built.map_or_else(
        |e| {
            constructor_refusal(
                "R8::type_double",
                &[
                    Arg {
                        name: "min",
                        key: "bound",
                        value: &min,
                    },
                    Arg {
                        name: "max",
                        key: "bound",
                        value: &max,
                    },
                    Arg {
                        name: "exclusive_min",
                        key: "bound",
                        value: &exclusive_min,
                    },
                    Arg {
                        name: "exclusive_max",
                        key: "bound",
                        value: &exclusive_max,
                    },
                    Arg {
                        name: "values",
                        key: "numbers",
                        value: &values,
                    },
                    Arg {
                        name: "integers",
                        key: "flag",
                        value: &integers,
                    },
                    Arg {
                        name: "allow_missing",
                        key: "flag",
                        value: &allow_missing,
                    },
                ],
                e,
            )
        },
        |t| field_type_list(&t),
    )
}

/// `type_character()`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_ft_character(pattern: Robj, values: Robj, allow_missing: Robj) -> Robj {
    let built = (|| {
        let p = string(unsafe { pattern.get() }, "pattern")?;
        let v = strings(unsafe { values.get() }, "values")?;
        build::character(p.as_deref(), v)
    })();
    let built = with_missing(built, &allow_missing);
    built.map_or_else(
        |e| {
            constructor_refusal(
                "R8::type_character",
                &[
                    Arg {
                        name: "pattern",
                        key: "string",
                        value: &pattern,
                    },
                    Arg {
                        name: "values",
                        key: "strings",
                        value: &values,
                    },
                    Arg {
                        name: "allow_missing",
                        key: "flag",
                        value: &allow_missing,
                    },
                ],
                e,
            )
        },
        |t| field_type_list(&t),
    )
}

/// `type_file()`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_ft_file(format: Robj, secondary_files: Robj) -> Robj {
    let built = (|| {
        let f = string(unsafe { format.get() }, "format")?;
        let e = strings(unsafe { secondary_files.get() }, "secondary_files")?;
        build::file(f.as_deref(), e.unwrap_or_default())
    })();
    let given = [
        Arg {
            name: "format",
            key: "string",
            value: &format,
        },
        Arg {
            name: "secondary_files",
            key: "strings",
            value: &secondary_files,
        },
    ];
    built.map_or_else(
        |e| constructor_refusal("R8::type_file", &given, e),
        |t| field_type_list(&t),
    )
}

/// `type_directory()`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_ft_directory(must_contain: Robj) -> Robj {
    let built = strings(unsafe { must_contain.get() }, "must_contain")
        .and_then(|paths| build::directory(paths.unwrap_or_default()));
    let given = Arg {
        name: "must_contain",
        key: "strings",
        value: &must_contain,
    };
    built.map_or_else(
        |e| constructor_refusal("R8::type_directory", &[given], e),
        |t| field_type_list(&t),
    )
}

/// `type_factor()`: `levels` required, a factor's levels being part of its
/// type; `NULL` is refused with `factor_levels_missing`, which names
/// `type_factor_open()` and `type_character()`, and levels that are none or
/// repeat one fail the argument's type (`levels`). With `allow_missing`, the codes may be
/// missing.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_ft_factor(levels: Robj, ordered: Robj, allow_missing: Robj) -> Robj {
    let built = (|| {
        let l = strings(unsafe { levels.get() }, "levels")?.ok_or(BuildError::LevelsMissing)?;
        build::factor(
            l,
            flag(unsafe { ordered.get() }, "ordered")?,
            flag(unsafe { allow_missing.get() }, "allow_missing")?,
        )
    })();
    built.map_or_else(
        |e| {
            constructor_refusal(
                "R8::type_factor",
                &[
                    Arg {
                        name: "levels",
                        key: "levels",
                        value: &levels,
                    },
                    Arg {
                        name: "ordered",
                        key: "flag",
                        value: &ordered,
                    },
                    Arg {
                        name: "allow_missing",
                        key: "flag",
                        value: &allow_missing,
                    },
                ],
                e,
            )
        },
        |t| field_type_list(&t),
    )
}

/// `type_factor_open()`: a factor whose levels each value carries; with
/// `allow_missing`, the codes may be missing.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_ft_factor_open(ordered: Robj, allow_missing: Robj) -> Robj {
    let built = (|| {
        Ok::<_, BuildError>(build::factor_open(
            flag(unsafe { ordered.get() }, "ordered")?,
            flag(unsafe { allow_missing.get() }, "allow_missing")?,
        ))
    })();
    built.map_or_else(
        |e| {
            constructor_refusal(
                "R8::type_factor_open",
                &[
                    Arg {
                        name: "ordered",
                        key: "flag",
                        value: &ordered,
                    },
                    Arg {
                        name: "allow_missing",
                        key: "flag",
                        value: &allow_missing,
                    },
                ],
                e,
            )
        },
        |t| field_type_list(&t),
    )
}

/// `type_posixct()`: an instant whose zone is `zone`, a name of the IANA
/// database bundled in R8, spelled as it spells it, or unset where `zone`
/// is `NULL`; another name is refused with `zone_unknown`. With
/// `round_to_microsecond`, a date-time below the microsecond is read as the
/// nearest whole count of microseconds.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_ft_posixct(zone: Robj, round_to_microsecond: Robj, allow_missing: Robj) -> Robj {
    let built = (|| {
        let z = string(unsafe { zone.get() }, "zone")?;
        let r = flag(
            unsafe { round_to_microsecond.get() },
            "round_to_microsecond",
        )?;
        build::posixct(z.as_deref(), r)
    })();
    let built = with_missing(built, &allow_missing);
    built.map_or_else(
        |e| {
            constructor_refusal(
                "R8::type_posixct",
                &[
                    Arg {
                        name: "zone",
                        key: "string",
                        value: &zone,
                    },
                    Arg {
                        name: "round_to_microsecond",
                        key: "flag",
                        value: &round_to_microsecond,
                    },
                    Arg {
                        name: "allow_missing",
                        key: "flag",
                        value: &allow_missing,
                    },
                ],
                e,
            )
        },
        |t| field_type_list(&t),
    )
}

/// `type_posixct_open()`: an instant in any zone, which keeps its zone. With
/// `round_to_microsecond`, a date-time below the microsecond is read as the
/// nearest whole count of microseconds.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_ft_posixct_open(round_to_microsecond: Robj, allow_missing: Robj) -> Robj {
    let built = flag(
        unsafe { round_to_microsecond.get() },
        "round_to_microsecond",
    )
    .map(build::posixct_open);
    with_missing(built, &allow_missing).map_or_else(
        |e| {
            constructor_refusal(
                "R8::type_posixct_open",
                &[
                    Arg {
                        name: "round_to_microsecond",
                        key: "flag",
                        value: &round_to_microsecond,
                    },
                    Arg {
                        name: "allow_missing",
                        key: "flag",
                        value: &allow_missing,
                    },
                ],
                e,
            )
        },
        |t| field_type_list(&t),
    )
}

/// A field-type argument as the R list a container holds: an
/// `r8_field_type` as given, or the `named` field type of an R8 type object.
/// The element is not read: the checks of a container do not depend on it,
/// and the declaration reads it once.
fn element(x: SEXP) -> Built<Robj> {
    if inherits(x, "r8_field_type") {
        Ok(unsafe { Robj::from_sexp(x) })
    } else if inherits(x, "r8_type") {
        type_name(x).map(|n| field_type_list(&build::named_type(n)))
    } else {
        Err(BuildError::NotFieldType)
    }
}

/// A member of a container: an R object (the element type), or an IR value.
enum Member<'a> {
    Object(&'a Robj),
    Count(u32),
    Counts(&'a [u32]),
    Flag,
    Keys(&'a rtemis_r8::ir::CharacterType),
}

/// The list of a container field type, of class `r8_field_type`, from its
/// members; an absent member is left out.
fn container(kind: &str, members: &[(&str, Option<Member<'_>>)]) -> Robj {
    let mut b = crate::irser::Builder::with_capacity(1 + members.len());
    let _ = b.value("kind", kind);
    for (name, m) in members {
        let _ = match m {
            None => Ok(()),
            Some(Member::Object(x)) => {
                b.object(name, unsafe { x.get() });
                Ok(())
            }
            Some(Member::Count(n)) => b.value(name, n),
            Some(Member::Counts(d)) => b.value(name, d),
            Some(Member::Flag) => b.value(name, &true),
            Some(Member::Keys(k)) => b.value(name, *k),
        };
    }
    b.finish("r8_field_type")
}

/// `field()`: the field type, as given or as the `named` type of an R8 type
/// object, and the field's facts; `has_default` is `!missing(default)`.
/// @keywords internal
/// @noRd
#[extendr]
#[allow(clippy::too_many_arguments)]
fn r8_field(
    r#type: Robj,
    default: Robj,
    has_default: bool,
    description: Robj,
    sensitive: Robj,
    unit: Robj,
    compute: Robj,
    context: Robj,
    extensions: Robj,
) -> Robj {
    let given = Robj::from(!is_null(unsafe { compute.get() }));
    let args = [
        Arg {
            name: "type",
            key: "",
            value: &r#type,
        },
        Arg {
            name: "sensitive",
            key: "flag",
            value: &sensitive,
        },
        Arg {
            name: "context",
            key: "flag",
            value: &context,
        },
        Arg {
            name: "compute",
            key: "",
            value: &given,
        },
    ];
    let ty = match element(unsafe { r#type.get() }) {
        Ok(t) => t,
        Err(e) => return constructor_refusal("R8::field", &args, e),
    };
    let read = (|| {
        let c = unsafe { compute.get() };
        let expr = if is_null(c) { None } else { Some(logic(c)?) };
        let resolve = build::resolve(expr, flag(unsafe { context.get() }, "context")?)?;
        Ok((resolve, flag(unsafe { sensitive.get() }, "sensitive")?))
    })();
    let (resolve, s) = match read {
        Ok(r) => r,
        Err(e) => return constructor_refusal("R8::field", &args, e),
    };
    let texts = [(&description, "description"), (&unit, "unit")];
    if let Some(r) = texts.into_iter().find_map(|(x, arg)| {
        // A field without a unit gives `NULL`.
        let absent = arg == "unit" && is_null(unsafe { x.get() });
        (!absent).then(|| text_refusal(x, arg)).flatten()
    }) {
        return r;
    }
    let s = Robj::from(s);
    let has = Robj::from(has_default);
    let mut b = crate::irser::Builder::with_capacity(7 + usize::from(resolve.is_some()));
    if let Some(r) = &resolve {
        let _ = b.value("resolve", r);
    }
    unsafe {
        b.object("type", ty.get());
        b.object("default", default.get());
        b.object("has_default", has.get());
        b.object("description", description.get());
        b.object("sensitive", s.get());
        b.object("unit", unit.get());
        b.object("extensions", extensions.get());
    }
    b.finish("r8_field")
}

/// `type_vec()`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_ft_vec(r#type: Robj, min_length: Robj, max_length: Robj, unique: Robj) -> Robj {
    let built = (|| unsafe {
        let el = element(r#type.get())?;
        let (lo, hi) = build::lengths(
            number(min_length.get(), "min_length")?,
            number(max_length.get(), "max_length")?,
        )?;
        let unique = flag(unique.get(), "unique")?;
        Ok(container(
            "vec",
            &[
                ("element", Some(Member::Object(&el))),
                ("min_length", lo.map(Member::Count)),
                ("max_length", hi.map(Member::Count)),
                ("unique", unique.then_some(Member::Flag)),
            ],
        ))
    })();
    built.unwrap_or_else(|e| {
        constructor_refusal(
            "R8::type_vec",
            &[
                Arg {
                    name: "type",
                    key: "",
                    value: &r#type,
                },
                Arg {
                    name: "min_length",
                    key: "length",
                    value: &min_length,
                },
                Arg {
                    name: "max_length",
                    key: "length",
                    value: &max_length,
                },
                Arg {
                    name: "unique",
                    key: "flag",
                    value: &unique,
                },
            ],
            e,
        )
    })
}

/// `type_r_logical()` and its kin: the type that a raven's column of R's vector
/// of the kind `kind` has when no type is given, the default of the kind
/// (`rtemis_r8::metadata::ColumnKind::default_type()`), which a column stores as
/// no type.
///
/// @param kind Character: `"logical"`, `"integer"`, `"double"`, `"character"`,
///   or `"date"`.
/// @return An `r8_field_type`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_ft_r(kind: &str) -> extendr_api::Result<Robj> {
    use rtemis_r8::metadata::ColumnKind;
    let k = match kind {
        "logical" => ColumnKind::Logical,
        "integer" => ColumnKind::Integer,
        "double" => ColumnKind::Double,
        "character" => ColumnKind::Character,
        "date" => ColumnKind::Date,
        other => return Err(Error::Other(format!("no column kind `{other}`"))),
    };
    let t = k
        .default_type()
        .ok_or_else(|| Error::Other(format!("the kind `{kind}` has no default")))?;
    Ok(field_type_list(&t))
}

/// Whether `x` is a field type of `optional()`, whose absent value is `NULL`.
pub(crate) fn is_option(x: SEXP) -> bool {
    inherits(x, "r8_field_type")
        && crate::rview::list_member(x, "kind")
            .and_then(crate::rview::first_string)
            .is_some_and(|k| &*k == "option")
}

/// `optional()`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_ft_option(r#type: Robj) -> Robj {
    let built = (|| {
        let inner = element(unsafe { r#type.get() })?;
        Ok(container(
            "option",
            &[("inner", Some(Member::Object(&inner)))],
        ))
    })();
    built.unwrap_or_else(|e| {
        constructor_refusal(
            "R8::optional",
            &[Arg {
                name: "type",
                key: "",
                value: &r#type,
            }],
            e,
        )
    })
}

/// `type_btree_map()` and, with `ordered = TRUE`, `type_index_map()`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_ft_map(r#type: Robj, keys: Robj, ordered: bool) -> Robj {
    let built = (|| {
        let value = element(unsafe { r#type.get() })?;
        let k = unsafe { keys.get() };
        let key_type = if is_null(k) {
            None
        } else if inherits(k, "r8_field_type") {
            Some(field_type(k).map_err(|_| BuildError::Keys)?)
        } else {
            return Err(BuildError::Keys);
        };
        let constraints = build::keys(key_type)?;
        Ok(container(
            if ordered { "index_map" } else { "btree_map" },
            &[
                ("value", Some(Member::Object(&value))),
                (
                    "keys",
                    (constraints != rtemis_r8::ir::CharacterType::default())
                        .then_some(Member::Keys(&constraints)),
                ),
            ],
        ))
    })();
    built.unwrap_or_else(|e| {
        constructor_refusal(
            if ordered {
                "R8::type_index_map"
            } else {
                "R8::type_btree_map"
            },
            &[
                Arg {
                    name: "type",
                    key: "",
                    value: &r#type,
                },
                Arg {
                    name: "keys",
                    key: "",
                    value: &keys,
                },
            ],
            e,
        )
    })
}

/// `type_matrix()`, `type_array()` (`dim`), and `type_sparse_matrix()`, as `kind`
/// names them: `"matrix"`, `"array"`, and `"sparse_matrix"`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_ft_matrix(r#type: Robj, nrow: Robj, ncol: Robj, dim: Robj, kind: crate::utf8::Utf8) -> Robj {
    let kind: &str = &kind;
    let built = (|| unsafe {
        let t = r#type.get();
        if kind == "matrix" && inherits(t, "r8_struct_type") {
            return Ok(field_type_list(&build::matrix_of(type_name(t)?)));
        }
        let el = element(t)?;
        if kind == "array" {
            let d = numbers(dim.get(), "dim")?
                .map(|d| {
                    d.iter()
                        .map(|&x| build::count(x, "dim"))
                        .collect::<Built<Vec<u32>>>()
                })
                .transpose()?;
            return Ok(container(
                "array",
                &[
                    ("element", Some(Member::Object(&el))),
                    ("dim", d.as_deref().map(Member::Counts)),
                ],
            ));
        }
        let count = |x: Option<f64>, arg| x.map(|v| build::count(v, arg)).transpose();
        let (nrow, ncol) = (
            count(number(nrow.get(), "nrow")?, "nrow")?,
            count(number(ncol.get(), "ncol")?, "ncol")?,
        );
        Ok(container(
            if kind == "sparse_matrix" {
                "sparse_matrix"
            } else {
                "matrix"
            },
            &[
                ("element", Some(Member::Object(&el))),
                ("nrow", nrow.map(Member::Count)),
                ("ncol", ncol.map(Member::Count)),
            ],
        ))
    })();
    built.unwrap_or_else(|e| {
        constructor_refusal(
            match kind {
                "array" => "R8::type_array",
                "sparse_matrix" => "R8::type_sparse_matrix",
                _ => "R8::type_matrix",
            },
            &[
                Arg {
                    name: "type",
                    key: "",
                    value: &r#type,
                },
                Arg {
                    name: "nrow",
                    key: "length",
                    value: &nrow,
                },
                Arg {
                    name: "ncol",
                    key: "length",
                    value: &ncol,
                },
                Arg {
                    name: "dim",
                    key: "lengths",
                    value: &dim,
                },
            ],
            e,
        )
    })
}

/// The R list of the rule or the expression `x` (`crate::irser::to_r()`); one
/// that does not write is an R error that states why.
pub(crate) fn ir_list<T: serde::Serialize>(x: &T) -> extendr_api::Result<Robj> {
    crate::irser::to_r(x).map_err(|e| extendr_api::Error::Other(e.to_string()))
}

/// `rule()`: `invariant` and `when` are the unevaluated expressions;
/// `description` and `id` are `NULL` or one string. Returns the rule, or the
/// record of what refuses it (`build_refusal()`).
/// @keywords internal
/// @noRd
#[extendr]
fn r8_rule(invariant: Robj, when: Robj, description: Robj, id: Robj) -> extendr_api::Result<Robj> {
    let built = (|| unsafe {
        let text = |x: &Robj, e: BuildError| -> Built<Option<String>> {
            if is_null(x.get()) {
                return Ok(None);
            }
            string(x.get(), "").ok().flatten().map(Some).ok_or(e)
        };
        let id = text(&id, BuildError::RuleId)?;
        let description = text(&description, BuildError::RuleDescription)?;
        let w = when.get();
        let when = if is_null(w) { None } else { Some(logic(w)?) };
        build::rule(
            logic(invariant.get())?,
            when,
            description.as_deref(),
            id.as_deref(),
        )
    })();
    match built {
        Ok(r) => {
            let mut out = ir_list(&r)?;
            let _ = out.set_class(["r8_rule"]);
            Ok(out)
        }
        Err(e) => Ok(build_refusal_given(&e, |arg| unsafe {
            match arg {
                "id" => id.get(),
                _ => description.get(),
            }
        })),
    }
}

/// The dialect expression of an R expression, as the list `rule()` holds,
/// or the record of an expression the dialect does not hold
/// (`build_refusal()`).
/// @keywords internal
/// @noRd
#[extendr]
fn r8_logic(expr: Robj) -> extendr_api::Result<Robj> {
    match logic(unsafe { expr.get() }) {
        Ok(l) => ir_list(&l),
        Err(e) => Ok(build_refusal(&e)),
    }
}

/// The words of the dialect that R writes beside the spellings of
/// [`SPELLINGS`]: R's `rule_word_names()` reads them, and [`in_dialect()`]
/// reads a callee of one of them as the dialect's.
const WORDS: [&str; 13] = [
    "(", "{", "c", "if", "[[", "[", "$", "?", "val", "each", "quote", ".r8_call", ".r8_each",
];

/// Whether `name` is a word of the dialect, a spelling of [`SPELLINGS`] or
/// one of [`WORDS`].
fn is_word(name: &str) -> bool {
    r_operator(name).is_some() || WORDS.contains(&name)
}

/// The names of the dialect's functions as R writes them, each word that R's
/// `rule_expr()` reads as the dialect's and does not look up.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_rule_words() -> Vec<String> {
    SPELLINGS
        .iter()
        .map(|x| x.r.to_string())
        .chain(WORDS.iter().map(|w| w.to_string()))
        .collect()
}

/// Whether `name` is a function of another language that r8's function of the same
/// task replaces with the same arguments, such as `gsub` and `toupper`: the
/// translation refuses its call with the call of r8's function.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_has_counterpart(name: &str) -> bool {
    build::has_counterpart(name)
}

/// Whether the expression `e` is one that R's `rule_expr()` leaves as it is,
/// so that it needs no evaluation in R: each callee a word of the dialect
/// ([`is_word()`]), `R8::name`, the word in the namespace of R's function of
/// it (`base::sum`, `stats::median`), or a callee that is no name,
/// and no `val()`, no `each()`, and no `all()` or `any()` of one argument.
/// A call of another function, which may be a typed function, needs R.
pub(crate) fn in_dialect(e: SEXP) -> bool {
    if sexptype(e) != SEXPTYPE::LANGSXP {
        return true;
    }
    let head = unsafe { CAR(e) };
    let own = match sexptype(head) {
        SEXPTYPE::SYMSXP => Some(symbol_name(head)),
        SEXPTYPE::LANGSXP => {
            let parts = qualified_callee(head);
            match parts {
                Some((ns, name)) if ns == "R8" => Some(name),
                Some((ns, name)) if ns != rtemis_r8::problem::r::word_namespace(&name) => {
                    return false;
                }
                _ => None,
            }
        }
        _ => None,
    };
    let args = || {
        let mut a = unsafe { CDR(e) };
        std::iter::from_fn(move || {
            if is_null(a) {
                return None;
            }
            let v = unsafe { CAR(a) };
            a = unsafe { CDR(a) };
            Some(v)
        })
    };
    if let Some(own) = &own {
        let one = args().count() == 1;
        if own == "function" {
            return args().nth(1).is_some_and(in_dialect);
        }
        if own == "val" || own == "each" || ((own == "all" || own == "any") && one) {
            return false;
        }
        if sexptype(head) == SEXPTYPE::SYMSXP && !is_word(own) {
            return false;
        }
    }
    args().all(in_dialect)
}

/// The namespace and the name of a callee written `ns::name`.
fn qualified_callee(head: SEXP) -> Option<(String, String)> {
    if xlen(head) != 3 {
        return None;
    }
    let f = unsafe { CAR(head) };
    let ns = unsafe { CAR(CDR(head)) };
    let name = unsafe { CAR(CDR(CDR(head))) };
    (sexptype(f) == SEXPTYPE::SYMSXP
        && symbol_name(f) == "::"
        && sexptype(ns) == SEXPTYPE::SYMSXP
        && sexptype(name) == SEXPTYPE::SYMSXP)
        .then(|| (symbol_name(ns), symbol_name(name)))
}

/// The `calc()` value of the expression `e` of the dialect, as R's
/// `calc_value()` makes it without a type and names: a list of `expr`, the
/// dialect expression, `call`, `e`, `functions`, an empty list, and
/// `type` and `names`, `NULL`, of class `r8_calc`. `None` where `e` needs R
/// ([`in_dialect()`]) or the dialect refuses it, which R's path raises.
fn calc_of(e: SEXP) -> Option<Robj> {
    if !in_dialect(e) {
        return None;
    }
    let expr = crate::irser::to_r(&logic(e).ok()?).ok()?;
    let mut out = List::from_names_and_values(
        ["expr", "call", "functions", "type", "names"],
        [
            expr,
            unsafe { Robj::from_sexp(e) },
            List::new(0).into(),
            ().into(),
            ().into(),
        ],
    )
    .ok()?;
    out.set_class(["r8_calc"]).ok()?;
    Some(out.into())
}

/// `calc(expr)` without `type` and `names`, where R evaluates nothing: the
/// `calc()` value of the expression `e`, `quote(e)` read as `e`, or `NULL`
/// where R's path makes it (`calc_value()`).
/// @keywords internal
/// @noRd
#[extendr]
fn r8_calc_fast(e: Robj) -> Robj {
    let mut x = unsafe { e.get() };
    if sexptype(x) == SEXPTYPE::LANGSXP {
        let head = unsafe { CAR(x) };
        if sexptype(head) == SEXPTYPE::SYMSXP
            && symbol_name(head) == "quote"
            && !is_null(unsafe { CDR(x) })
        {
            x = unsafe { CAR(CDR(x)) };
        }
    }
    calc_of(x).unwrap_or_else(|| ().into())
}

/// `calcs(...)` where R evaluates nothing and refuses nothing: the list of
/// the `calc()` values of the arguments of `call`, the call `list(...)` that
/// `calcs()` captures, named by the arguments' names where one is named.
/// `NULL` where R's path makes it: a call without arguments, a name given
/// twice, an argument that is empty, named `type` or `names`, a name, which
/// may hold a `calc()` value, a call of `calc()` or of `!!`, or an expression
/// that needs R or that the dialect refuses (`calc_of()`).
/// @keywords internal
/// @noRd
#[extendr]
fn r8_calcs_fast(call: Robj) -> Robj {
    let fast = || -> Option<Robj> {
        let mut a = unsafe { CDR(call.get()) };
        let mut tags: Vec<String> = Vec::new();
        let mut values: Vec<Robj> = Vec::new();
        while !is_null(a) {
            let (v, tag) = unsafe { (CAR(a), TAG(a)) };
            a = unsafe { CDR(a) };
            let tag = if is_null(tag) {
                String::new()
            } else {
                symbol_name(tag)
            };
            if !tag.is_empty() && tags.contains(&tag) || tag == "type" || tag == "names" {
                return None;
            }
            if v == unsafe { extendr_ffi::R_MissingArg } || sexptype(v) == SEXPTYPE::SYMSXP {
                return None;
            }
            if sexptype(v) == SEXPTYPE::LANGSXP {
                let head = unsafe { CAR(v) };
                let name = match sexptype(head) {
                    SEXPTYPE::SYMSXP => Some(symbol_name(head)),
                    SEXPTYPE::LANGSXP => qualified_callee(head)
                        .filter(|(ns, _)| ns == "R8")
                        .map(|(_, n)| n),
                    _ => None,
                };
                if name.as_deref() == Some("calc") {
                    return None;
                }
                if name.as_deref() == Some("!") && !is_null(unsafe { CDR(v) }) {
                    let inner = unsafe { CAR(CDR(v)) };
                    if sexptype(inner) == SEXPTYPE::LANGSXP
                        && sexptype(unsafe { CAR(inner) }) == SEXPTYPE::SYMSXP
                        && symbol_name(unsafe { CAR(inner) }) == "!"
                    {
                        return None;
                    }
                }
            }
            values.push(calc_of(v)?);
            tags.push(tag);
        }
        if values.is_empty() {
            return None;
        }
        let mut out = List::from_values(values);
        if tags.iter().any(|t| !t.is_empty()) {
            out.set_names(tags).ok()?;
        }
        Some(out.into())
    };
    fast().unwrap_or_else(|| ().into())
}

/// Whether the expression of a `calc()` value is a constant
/// (`Logic::is_constant()`), such as a string given for an option of
/// `calcs()`, which refuses it: `calcs(names = "avg")` and
/// `list(names = calc("avg"))`, a column named `names`, reach the reader of the
/// entries as one value.
///
/// @param expr The `expr` of an `r8_calc`.
/// @return Logical.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_calc_is_constant(expr: Robj) -> bool {
    crate::format::read_expr(unsafe { expr.get() }).is_ok_and(|e| e.is_constant())
}

/// Dates or date-times as a rule writes them.
///
/// @param x Double: Days, or seconds, since 1970-01-01.
/// @param datetime Logical: `x` holds seconds.
/// @return Character.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_date_literals(x: Vec<f64>, datetime: bool) -> Vec<String> {
    x.into_iter()
        .map(|v| {
            if datetime {
                rtemis_r8::canonical::datetime_text(rtemis_r8::access::micros_nearest(v))
            } else {
                rtemis_r8::canonical::date_text(v as i64)
            }
        })
        .collect()
}

/// The R spelling of each operator of the dialect: the dialect operators,
/// named by the R function or operator that writes them.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_rule_operators() -> Robj {
    let mut out = Robj::from(SPELLINGS.iter().map(|x| x.op.as_str()).collect::<Vec<_>>());
    let _ = out.set_names(SPELLINGS.iter().map(|x| x.r).collect::<Vec<_>>());
    out
}

/// The function of rules nearest to `name`, as R writes it.
fn nearest_function(name: &str) -> Option<String> {
    rtemis_r8::name::nearest(
        name,
        SPELLINGS
            .iter()
            .map(|x| x.r)
            .chain(["if", "is_variant", "val", "c"])
            .filter(|r| {
                r.chars()
                    .all(|c| c.is_alphanumeric() || c == '_' || c == '.')
            }),
    )
    .map(str::to_string)
}

/// The candidate nearest to `name`, for a message.
///
/// @param name Character: The name.
/// @param candidates Character: The candidates.
/// @return Character: The nearest, or a vector of length 0.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_nearest_name(name: crate::utf8::Utf8, candidates: crate::utf8::Utf8s) -> Vec<String> {
    let name: &str = &name;
    let candidates: Vec<String> = candidates.to_vec();
    rtemis_r8::name::nearest(name, candidates.iter().map(String::as_str))
        .map(str::to_string)
        .into_iter()
        .collect()
}

/// The name of a symbol.
pub(crate) fn symbol_name(x: SEXP) -> String {
    unsafe {
        let p = PRINTNAME(x);
        std::ffi::CStr::from_ptr(R_CHAR(p))
            .to_string_lossy()
            .into_owned()
    }
}

/// `deparse1(x)`, the code of `x` on one line, for a message; `x` is quoted,
/// so that R does not evaluate it.
pub(crate) fn deparse(x: SEXP) -> String {
    let robj = unsafe { Robj::from_sexp(x) };
    let quoted = lang!("quote", robj);
    call!("deparse1", quoted)
        .ok()
        .and_then(|d| d.as_str_vector().map(|v| v.join(" ")))
        .unwrap_or_default()
}

/// The names of the arguments of a call, in order: `""` for an unnamed one.
fn arg_names(x: SEXP) -> Vec<String> {
    let mut out = Vec::new();
    let mut a = unsafe { CDR(x) };
    while !is_null(a) {
        let tag = unsafe { TAG(a) };
        out.push(if is_null(tag) {
            String::new()
        } else {
            symbol_name(tag)
        });
        a = unsafe { CDR(a) };
    }
    out
}

/// The arguments of a call, in order.
fn args(x: SEXP) -> Vec<SEXP> {
    let mut out = Vec::new();
    let mut a = unsafe { CDR(x) };
    while !is_null(a) {
        out.push(unsafe { CAR(a) });
        a = unsafe { CDR(a) };
    }
    out
}

/// A constant of a rule: one value of an atomic vector, not `NA`.
fn constant(x: SEXP) -> Built<Logic> {
    signed_constant(x, false)
}

/// [`constant`], of which `negative` gives the negative, as of a number.
fn signed_constant(x: SEXP, negative: bool) -> Built<Logic> {
    if xlen(x) != 1 {
        return Err(BuildError::Constant);
    }
    let number = |d: f64| {
        if crate::rview::is_na_real(d) {
            return Ok(Logic::Null);
        }
        Ok(Logic::Double(rtemis_r8::ir::Double::of_expression(d)))
    };
    unsafe {
        match sexptype(x) {
            SEXPTYPE::INTSXP => match *INTEGER(x) {
                NA_INTEGER if !negative => Ok(Logic::Null),
                NA_INTEGER => Err(BuildError::Constant),
                // R's integers, whose `i32::MIN` is `NA`, are R8's, and so
                // is the negative of each.
                i => Ok(Logic::Integer(if negative { -i } else { i })),
            },
            SEXPTYPE::REALSXP if negative => number(-*REAL(x)),
            SEXPTYPE::REALSXP => number(*REAL(x)),
            SEXPTYPE::LGLSXP if !negative => match *LOGICAL(x) {
                NA_INTEGER => Ok(Logic::Null),
                b => Ok(Logic::Bool(b != 0)),
            },
            SEXPTYPE::STRSXP if !negative => Ok(string_elt(x, 0)
                .map(|s| Logic::String(s.as_ref().into()))
                .unwrap_or(Logic::Null)),
            _ => Err(BuildError::Constant),
        }
    }
}

/// The constant that an expression writes: a value, `-1`, or `+1`; `None` for
/// another expression. R reads `-1` as a call of `-`.
fn literal(x: SEXP) -> Option<Built<Logic>> {
    if is_atomic(x) {
        return Some(constant(x));
    }
    if sexptype(x) != SEXPTYPE::LANGSXP {
        return None;
    }
    let f = unsafe { CAR(x) };
    let sign = match sexptype(f) {
        SEXPTYPE::SYMSXP => symbol_name(f),
        _ => return None,
    };
    let a = args(x);
    let [of] = a.as_slice() else { return None };
    let number = matches!(sexptype(*of), SEXPTYPE::INTSXP | SEXPTYPE::REALSXP);
    match sign.as_str() {
        "-" if number => Some(signed_constant(*of, true)),
        "+" if number => Some(signed_constant(*of, false)),
        "(" | "{" => literal(*of),
        _ => None,
    }
}

pub(crate) fn is_atomic(x: SEXP) -> bool {
    matches!(
        sexptype(x),
        SEXPTYPE::LGLSXP
            | SEXPTYPE::INTSXP
            | SEXPTYPE::REALSXP
            | SEXPTYPE::STRSXP
            | SEXPTYPE::CPLXSXP
            | SEXPTYPE::RAWSXP
    )
}

/// The names of `a`, `a$b`, `a$b$c`, in order: a symbol is one name, and `$`
/// makes a path.
fn path(x: SEXP) -> Option<Vec<String>> {
    match sexptype(x) {
        SEXPTYPE::SYMSXP => Some(vec![symbol_name(x)]),
        SEXPTYPE::LANGSXP => {
            let f = unsafe { CAR(x) };
            let a = args(x);
            if sexptype(f) == SEXPTYPE::SYMSXP && symbol_name(f) == "$" && a.len() == 2 {
                let mut names = path(a[0])?;
                names.push(match sexptype(a[1]) {
                    SEXPTYPE::SYMSXP => symbol_name(a[1]),
                    SEXPTYPE::STRSXP => string_elt(a[1], 0)?.into_owned(),
                    _ => return None,
                });
                Some(names)
            } else {
                None
            }
        }
        _ => None,
    }
}

/// Whether `x` is a call of `if` by its bare name.
fn is_if_call(x: SEXP) -> bool {
    sexptype(x) == SEXPTYPE::LANGSXP && {
        let head = unsafe { CAR(x) };
        sexptype(head) == SEXPTYPE::SYMSXP && symbol_name(head) == "if"
    }
}

fn closure_refused(fault: ClosureFault) -> BuildError {
    BuildError::Rule(ReadFault::Closure(fault))
}

/// The name of the argument and the body of `\(v) body` or `function(v) body`, or the
/// refusal of its arguments; `None` for another expression.
fn closure_parts(x: SEXP) -> Option<Result<(String, SEXP), ClosureFault>> {
    if sexptype(x) != SEXPTYPE::LANGSXP {
        return None;
    }
    let head = unsafe { CAR(x) };
    if sexptype(head) != SEXPTYPE::SYMSXP || symbol_name(head) != "function" {
        return None;
    }
    let (formals, body) = unsafe { (CAR(CDR(x)), CAR(CDR(CDR(x)))) };
    let one = !is_null(formals) && is_null(unsafe { CDR(formals) });
    let is_plain = one && unsafe { CAR(formals) == R_MissingArg };
    let name = is_plain.then(|| symbol_name(unsafe { TAG(formals) }));
    let parts = name.filter(|n| n != "...").map(|n| (n, body));
    Some(parts.ok_or(ClosureFault::Parameters))
}

/// The function of the call `x`, where it is a name, and the arguments.
fn called_name(x: SEXP) -> Option<(String, Vec<SEXP>)> {
    if sexptype(x) != SEXPTYPE::LANGSXP {
        return None;
    }
    let head = unsafe { CAR(x) };
    (sexptype(head) == SEXPTYPE::SYMSXP).then(|| (symbol_name(head), args(x)))
}

/// The operands of `a ?? b ?? c`, which R parses as `` `?`(`?`(a, `?`(b)), `?`(c)) ``, calls of
/// its help operator; `None` for another expression.
fn help_operands(x: SEXP) -> Option<Vec<SEXP>> {
    let of_help = |x: SEXP| called_name(x).filter(|(f, _)| f == "?").map(|(_, a)| a);
    let (mut operands, mut first) = (Vec::new(), x);
    while let Some(a) = of_help(first) {
        let [before, after] = a[..] else { return None };
        let [after] = of_help(after)?[..] else {
            return None;
        };
        operands.push(after);
        first = before;
    }
    operands.push(first);
    operands.reverse();
    (operands.len() > 1).then_some(operands)
}

/// The operands of `a %??% b %??% c`, which R groups from the left; `None` for another
/// expression.
fn or_else_operands(x: SEXP) -> Option<Vec<SEXP>> {
    let (mut operands, mut first) = (Vec::new(), x);
    while let Some((f, a)) = called_name(first)
        && f == "%??%"
        && let [before, after] = a[..]
    {
        operands.push(after);
        first = before;
    }
    operands.push(first);
    operands.reverse();
    (operands.len() > 1).then_some(operands)
}

/// The two operands of `x`, arithmetic without parentheses, and its operator.
fn bare_arithmetic(x: SEXP) -> Option<(Operator, [SEXP; 2])> {
    let (f, a) = called_name(x)?;
    let op = r_operator(&f).filter(|op| is_arithmetic(*op) || *op == Operator::FloorDiv)?;
    Some((op, a.try_into().ok()?))
}

/// `a ?? b` of `operands`, refused with `%??%` in its place. Beside arithmetic without
/// parentheses it has two meanings: `a ?? 0 + 1` is `a %??% 0 + 1` or `a %??% (0 + 1)`.
fn help_refused(operands: &[SEXP], within: &mut Closures) -> Built<Logic> {
    let mut read = Vec::with_capacity(operands.len());
    for &x in operands {
        read.push(expression(x, within)?);
    }
    let is_bare = |x: &SEXP| bare_arithmetic(*x).is_some();
    let at = operands.iter().position(is_bare);
    // `??` takes the values next to it, where one operand alone is arithmetic.
    let tight = match at {
        Some(at) if !operands[at + 1..].iter().any(is_bare) => {
            Some(joined(operands[at], &read[..at], &read[at + 1..], within)?)
        }
        _ => None,
    };
    let last = operands.len() - 1;
    let is_between = (1..last).any(|i| is_bare(&operands[i]));
    let loose = (!is_between).then(|| build::or_else(read));
    let readings = if at == Some(0) {
        [loose, tight]
    } else {
        [tight, loose]
    };
    let readings = readings.into_iter().flatten().map(|x| r_text(&x)).collect();
    Err(BuildError::CoalesceSpelling { readings })
}

fn r_text(x: &Logic) -> String {
    rtemis_r8::rules::text::text_in(x, &RSyntax)
}

/// `x`, arithmetic, whose first value takes `before` and whose last one takes `after` by
/// `??`.
fn joined(x: SEXP, before: &[Logic], after: &[Logic], within: &mut Closures) -> Built<Logic> {
    if let Some((op, [a, b])) = bare_arithmetic(x) {
        let sides = vec![
            joined(a, before, &[], within)?,
            joined(b, &[], after, within)?,
        ];
        return Ok(build::call(op, sides));
    }
    let own = expression(x, within)?;
    Ok(build::or_else([before, &[own], after].concat()))
}

/// `x` as a constant that is not missing.
fn present_constant(x: SEXP) -> Option<Logic> {
    literal(x)?.ok().filter(|c| !build::is_missing_constant(c))
}

/// An expression whose last value alone takes a `%??%` that follows the whole:
/// `crp > 8 %??% FALSE`.
struct Misplaced {
    /// The expression without `%??%` and its replacements, `crp > 8`.
    before: Logic,
    /// The replacements.
    after: Vec<Logic>,
    /// The last value, `8`.
    value: Logic,
    is_constant: bool,
}

/// `x` where its last value alone takes `%??%`, which binds more tightly than comparisons,
/// arithmetic, and logical operators: a constant, which is never missing, or a value with
/// the replacement `TRUE` or `FALSE` after `<`, `<=`, `>`, or `>=`, which compare no logical
/// values. `None` for another expression, such as one whose last value has parentheses.
fn misplaced(x: SEXP, within: &mut Closures) -> Built<Option<Misplaced>> {
    let Some((f, a)) = called_name(x) else {
        return Ok(None);
    };
    let Some(op) = r_operator(&f) else {
        return Ok(None);
    };
    use Operator as O;
    let is_order = matches!(op, O::Lt | O::Le | O::Gt | O::Ge);
    let is_looser = is_order
        || matches!(
            op,
            O::StrictEq | O::StrictNe | O::Add | O::Sub | O::Mul | O::Div | O::And | O::Or
        );
    let (first, last) = match a[..] {
        [last] if op == O::Not => (None, last),
        [first, last] if is_looser => (Some(first), last),
        _ => return Ok(None),
    };
    let mut found = match or_else_operands(last) {
        Some(operands) => {
            let (value, others) = (operands[0], &operands[1..]);
            let constant = present_constant(value);
            let is_logical = |x: &SEXP| matches!(present_constant(*x), Some(Logic::Bool(_)));
            if constant.is_none() && !(is_order && others.iter().all(is_logical)) {
                return Ok(None);
            }
            let mut after = Vec::with_capacity(others.len());
            for &x in others {
                after.push(expression(x, within)?);
            }
            let value = expression(value, within)?;
            Misplaced {
                before: value.clone(),
                after,
                value,
                is_constant: constant.is_some(),
            }
        }
        None => match misplaced(last, within)? {
            Some(found) => found,
            None => return Ok(None),
        },
    };
    let mut operands = Vec::with_capacity(2);
    if let Some(first) = first {
        operands.push(expression(first, within)?);
    }
    operands.push(found.before);
    found.before = build::call(op, operands);
    Ok(Some(found))
}

/// `a %??% b` of `operands`, from the right. A constant before `%??%` is refused, since it
/// is never missing.
fn or_else(operands: &[SEXP], within: &mut Closures) -> Built<Logic> {
    let mut read = Vec::with_capacity(operands.len());
    for &x in operands {
        read.push(expression(x, within)?);
    }
    match present_constant(operands[0]) {
        Some(constant) => Err(BuildError::CoalesceMisplaced {
            value: r_text(&constant),
            is_constant: true,
            reading: r_text(&constant),
        }),
        None => Ok(build::or_else(read)),
    }
}

/// The dialect expression of an R expression of a rule.
pub(crate) fn logic(x: SEXP) -> Built<Logic> {
    expression(x, &mut Closures::default())
}

/// The dialect expression of `x` within the closures `within`, whose elements its
/// names read.
fn expression(x: SEXP, within: &mut Closures) -> Built<Logic> {
    if is_null(x) {
        return Ok(Logic::Null);
    }
    if let Some(c) = literal(x) {
        return c;
    }
    if let Some(p) = path(x) {
        let names: Vec<&str> = p.iter().map(String::as_str).collect();
        let element = match names.as_slice() {
            [".x", members @ ..] => within.unnamed(members),
            names => within.named(names),
        };
        return match element.map_err(BuildError::Rule)? {
            Some(element) => Ok(element),
            None => build::path(&p),
        };
    }
    if sexptype(x) != SEXPTYPE::LANGSXP {
        return Err(BuildError::RuleOperand { expr: deparse(x) });
    }
    let mut f = unsafe { CAR(x) };
    // `R8::` before a dialect word, and the namespace of R's function of the
    // word, `base::is.null()` and `stats::median()`, name the same functions
    // as their bare forms (`rtemis_r8::problem::r::word_namespace()`).
    if sexptype(f) == SEXPTYPE::LANGSXP {
        let head = unsafe { CAR(f) };
        let a = args(f);
        if sexptype(head) == SEXPTYPE::SYMSXP
            && symbol_name(head) == "::"
            && a.len() == 2
            && sexptype(a[0]) == SEXPTYPE::SYMSXP
            && sexptype(a[1]) == SEXPTYPE::SYMSXP
        {
            let ns = symbol_name(a[0]);
            if ns == "R8" || ns == rtemis_r8::problem::r::word_namespace(&symbol_name(a[1])) {
                f = a[1];
            }
        }
    }
    if sexptype(f) != SEXPTYPE::SYMSXP {
        return Err(BuildError::RuleCallee { expr: deparse(x) });
    }
    if let Some(found) = misplaced(x, within)? {
        let whole = build::or_else([vec![found.before], found.after].concat());
        return Err(BuildError::CoalesceMisplaced {
            value: r_text(&found.value),
            is_constant: found.is_constant,
            reading: r_text(&whole),
        });
    }
    let rule_function = symbol_name(f);
    let a = args(x);
    match rule_function.as_str() {
        // `(` and `{` of one expression are that expression, as R evaluates them.
        "(" | "{" => match a.as_slice() {
            [e] => expression(*e, within),
            _ if rule_function == "(" => Err(BuildError::RuleOperand { expr: deparse(x) }),
            _ => Err(BuildError::Braces { count: a.len() }),
        },
        "c" => build::array_literal(
            a.iter()
                .map(|&v| match literal(v) {
                    Some(Err(BuildError::Constant)) | None => Err(BuildError::ArrayLiteral),
                    Some(c) => c,
                })
                .collect::<Built<Vec<_>>>()?,
        ),
        // `if (a) b else if (c) d else e` is the IR's flat form,
        // `{"if": [a, b, c, d, e]}`: an `if` after `else` adds its operands to
        // the outer one. A parenthesized `if` after `else` is a call of `(`,
        // the nested form.
        "if" => {
            let mut operands = Vec::with_capacity(a.len());
            let mut rest = a;
            while let [condition, value, otherwise] = rest.as_slice()
                && is_if_call(*otherwise)
            {
                operands.push(expression(*condition, within)?);
                operands.push(expression(*value, within)?);
                rest = args(*otherwise);
            }
            for &v in &rest {
                operands.push(expression(v, within)?);
            }
            Ok(build::call(Operator::If, operands))
        }
        "is_variant" => match a.as_slice() {
            [v, name] => build::is_variant(
                expression(*v, within)?,
                if is_atomic(*name) {
                    constant(*name).map_err(|_| BuildError::VariantName)?
                } else {
                    return Err(BuildError::VariantName);
                },
            ),
            _ => Err(BuildError::VariantName),
        },
        "%??%" if a.len() == 2 => match or_else_operands(x) {
            Some(operands) => or_else(&operands, within),
            // `` R8::`%??%`(a, b) ``, whose function is no bare name.
            None => or_else(&a, within),
        },
        "?" => match help_operands(x) {
            Some(operands) => help_refused(&operands, within),
            None => Err(BuildError::RuleOperand { expr: deparse(x) }),
        },
        "[[" | "[" => Err(BuildError::RuleIndex { expr: deparse(x) }),
        "function" => Err(closure_refused(ClosureFault::Misplaced(ExprPlace::Rule))),
        // A typed function that `calc()` found, and the arguments that it
        // matched, by parameter: `.r8_call("ns::f", x = expr, trim = 0.2)`.
        ".r8_call" => {
            let names = arg_names(x);
            let Some((first, rest)) = a.split_first() else {
                return Err(BuildError::RuleOperand { expr: deparse(x) });
            };
            let mut operands = vec![constant(*first)?];
            for (v, n) in rest.iter().zip(&names[1..]) {
                operands.push(Logic::String(n.as_str().into()));
                operands.push(expression(*v, within)?);
            }
            Ok(build::call(Operator::Call, operands))
        }
        // The text of a selection, of literal strings, as a print writes it:
        // `each("a", "b", base_type = "double", starts_with = c("x_", "y_"))`.
        // `calc()` gives `.r8_each()`, of the values of R expressions.
        "each" => {
            let one = |v: SEXP| {
                (sexptype(v) == SEXPTYPE::STRSXP && xlen(v) == 1)
                    .then(|| string_elt(v, 0))
                    .flatten()
                    .map(|s| Logic::String(s.as_ref().into()))
            };
            let strings = |v: SEXP| -> Option<Vec<Logic>> {
                if let Some(s) = one(v) {
                    return Some(vec![s]);
                }
                let head = unsafe { CAR(v) };
                (sexptype(v) == SEXPTYPE::LANGSXP
                    && sexptype(head) == SEXPTYPE::SYMSXP
                    && symbol_name(head) == "c")
                    .then(|| args(v).into_iter().map(one).collect())
                    .flatten()
            };
            let mut given = Vec::new();
            let mut operands = Vec::with_capacity(2 * a.len());
            for (v, n) in a.iter().zip(arg_names(x)) {
                let items =
                    strings(*v).ok_or_else(|| BuildError::RuleOperand { expr: deparse(x) })?;
                if n.is_empty() {
                    given.extend(items);
                } else {
                    operands.push(Logic::String(n.as_str().into()));
                    operands.push(Logic::Array(items.into()));
                }
            }
            if !given.is_empty() {
                operands.splice(
                    0..0,
                    [Logic::String("names".into()), Logic::Array(given.into())],
                );
            }
            Ok(build::call(Operator::Each, operands))
        }
        // A selection of columns that `calc()` evaluated, by its arguments:
        // `.r8_each(names = c("a", "b"), base_type = "double")`.
        ".r8_each" => {
            let names = arg_names(x);
            let mut operands = Vec::with_capacity(2 * a.len());
            for (v, n) in a.iter().zip(&names) {
                if sexptype(*v) != SEXPTYPE::STRSXP || n.is_empty() {
                    return Err(BuildError::RuleOperand { expr: deparse(x) });
                }
                let items = (0..xlen(*v))
                    .map(|i| string_elt(*v, i).map(|s| Logic::String(s.as_ref().into())))
                    .collect::<Option<Vec<_>>>()
                    .ok_or_else(|| BuildError::RuleOperand { expr: deparse(x) })?;
                operands.push(Logic::String(n.as_str().into()));
                operands.push(Logic::Array(items.into()));
            }
            Ok(build::call(Operator::Each, operands))
        }
        _ => match r_operator(&rule_function) {
            Some(op) => {
                let names = arg_names(x);
                let mut operands = Vec::with_capacity(a.len());
                if let (Operator::All | Operator::Any, [of, condition]) = (op, a.as_slice())
                    && names.iter().all(String::is_empty)
                {
                    let of = expression(*of, within)?;
                    // The bare name of a function is the function.
                    if sexptype(*condition) == SEXPTYPE::SYMSXP
                        && let Some(function) = r_operator(&symbol_name(*condition))
                        && operand_counts(function).is_none_or(|n| n.contains(&1))
                    {
                        return Ok(build::call(op, vec![of, of_function(function)]));
                    }
                    let (parameter, body) = match closure_parts(*condition) {
                        Some(parts) => {
                            let (parameter, body) = parts.map_err(closure_refused)?;
                            (Some(parameter), body)
                        }
                        None => (None, *condition),
                    };
                    within.enter(parameter.as_deref());
                    let body = expression(body, within)?;
                    let condition = within.leave(op, &of, body).map_err(closure_refused)?;
                    return Ok(build::call(op, vec![of, condition]));
                }
                let mut skip = false;
                let mut na_rm_given = false;
                let mut named: Vec<(usize, Logic)> = Vec::new();
                for (v, n) in a.iter().zip(&names) {
                    match n.as_str() {
                        "" => operands.push(expression(*v, within)?),
                        "probs" if op == Operator::Quantile && operands.len() == 1 => {
                            operands.push(expression(*v, within)?)
                        }
                        "digits" if op == Operator::Round && operands.len() == 1 => {
                            operands.push(expression(*v, within)?)
                        }
                        "time_zone" if op == Operator::WithTimeZone && operands.len() == 1 => {
                            operands.push(expression(*v, within)?)
                        }
                        "na.rm" => {
                            let value = literal(*v).and_then(Result::ok);
                            let name = match sexptype(*v) {
                                SEXPTYPE::SYMSXP => symbol_name(*v),
                                _ => String::new(),
                            };
                            let repeated = std::mem::replace(&mut na_rm_given, true);
                            skip = build::na_rm_argument(
                                &rule_function,
                                op,
                                repeated,
                                value.as_ref().ok_or(name.as_str()),
                            )?;
                        }
                        other => {
                            if let Some(at) = build::named_argument_place(op, other)
                                && named.iter().all(|x| x.0 != at)
                            {
                                named.push((at, expression(*v, within)?));
                                continue;
                            }
                            return Err(BuildError::RuleArgument {
                                rule_function: rule_function.clone(),
                                argument: other.to_string(),
                            });
                        }
                    }
                }
                if let Some(e) = build::argument_without_name(&rule_function, op, operands.len()) {
                    return Err(e);
                }
                operands.extend(build::named_operands(named, op));
                if skip {
                    operands = vec![build::call(Operator::NaRm, operands)];
                }
                let compares = matches!(
                    op,
                    Operator::StrictEq
                        | Operator::StrictNe
                        | Operator::Lt
                        | Operator::Le
                        | Operator::Gt
                        | Operator::Ge
                        | Operator::In
                );
                if compares && operands.iter().any(build::is_missing_constant) {
                    return Err(BuildError::MissingComparison { expr: deparse(x) });
                }
                if compares && operands.iter().any(build::holds_nan) {
                    return Err(BuildError::NanComparison { expr: deparse(x) });
                }
                // R's `%in%` is membership, and a vector of one value is a set
                // of one: `x %in% "a"` is `x %in% c("a")`. The core's `in`
                // searches a string on its right for a part of it.
                if op == Operator::In
                    && let [_, set] = operands.as_mut_slice()
                    && matches!(
                        set,
                        Logic::Bool(_) | Logic::Integer(_) | Logic::Double(_) | Logic::String(_)
                    )
                {
                    let one = std::mem::replace(set, Logic::Null);
                    *set = Logic::Array([one].into());
                }
                build::function_call(op, operands)
            }
            None => {
                let names = arg_names(x);
                let read = |(v, n): (&SEXP, &'_ String)| {
                    expression(*v, within).ok().map(|x| (n.clone(), x))
                };
                let args: Option<Vec<_>> = a.iter().zip(&names).map(read).collect();
                let written = args.and_then(|args| {
                    let args = args.iter().map(|(n, x)| (n.as_str(), x.clone()));
                    build::foreign_call(&rule_function, args.collect())
                });
                Err(build::unknown_function(
                    rule_function.clone(),
                    nearest_function(&rule_function),
                    written,
                ))
            }
        },
    }
}

extendr_module! {
    mod fieldtype;
    fn r8_nearest_name;
    fn r8_column_types_of_record;
    fn r8_ft_atomic;
    fn r8_ft_integer;
    fn r8_field;
    fn r8_ft_double;
    fn r8_ft_character;
    fn r8_ft_file;
    fn r8_ft_directory;
    fn r8_ft_factor;
    fn r8_ft_factor_open;
    fn r8_ft_posixct;
    fn r8_ft_posixct_open;
    fn r8_ft_vec;
    fn r8_ft_option;
    fn r8_ft_r;
    fn r8_ft_map;
    fn r8_ft_matrix;
    fn r8_rule;
    fn r8_logic;
    fn r8_rule_words;
    fn r8_has_counterpart;
    fn r8_calc_fast;
    fn r8_calcs_fast;
    fn r8_calc_is_constant;
    fn r8_date_literals;
    fn r8_rule_operators;
}

//! The check of a typed generic's or function's arguments and result at each
//! call.
//!
//! A generic or trait method that declares the types of its parameters or
//! its return type, and a function of `new_function()`, have a signature,
//! built from the registry at their first call and again after the registry
//! changes. The signature belongs to the key, the R symbol `Trait|method` that
//! the generic's body holds or the qualified name `ns::f` of the function;
//! symbols live for the session, so their addresses identify methods.
//!
//! The C routines of `view.c` force the arguments, in C frames, and call the
//! `extern "C"` tests here, which read R objects and neither allocate R
//! memory nor raise an R error, so no borrow of the signatures is held where
//! R can jump. A test passes a value that is visibly one of its type: an
//! unclassed scalar within its bounds, a vector of logicals, integers, or
//! doubles without attributes whose elements are all values of its element
//! type (`VectorTest`), a value whose `r8_type` is the
//! declared type or one that the validator has admitted under the declared
//! `type_subtype()` or `type_dyn()`, or an object of a declared S3 class. Every other
//! value goes to the validator (`r8_check_args`, `r8_check_result`).
//! spec: R8/class-system#checks-at-a-call

use std::cell::RefCell;
use std::collections::HashMap;
use std::ffi::{CStr, CString};
use std::hash::{BuildHasherDefault, Hasher};
use std::os::raw::c_int;
use std::rc::Rc;
use std::sync::atomic::Ordering;

use crate::checks::check_field_access;
use extendr_api::prelude::*;
use extendr_api::{Error, Result};

use crate::literal::DecodeError;
use extendr_ffi::{
    INTEGER, LENGTH, LOGICAL, PRINTNAME, R_CHAR, R_NaString, REAL, Rf_install, SEXP, SEXPTYPE,
    STRING_ELT, VECTOR_ELT,
};
use rtemis_r8::compiled::Snapshot;
use rtemis_r8::diagnostic::call::CallExpr;
use rtemis_r8::diagnostic::conversions::{Named, Subject};
use rtemis_r8::diagnostic::dispatch::TABULAR;
use rtemis_r8::diagnostic::problems::{
    GivenArgument, SiteSuggestion, argument_suggestions, rule_suggestions,
};
use rtemis_r8::ir::{
    ClassSystem, DoubleType, FieldDef, FieldType, IntegerType, ParamDef, ReturnType, RuleDef,
    TypeRef,
};
use rtemis_r8::layout::declaration_line::callable_line;
use rtemis_r8::name::QualifiedName;
use rtemis_r8::problem::Segment;
use rtemis_r8::rules::TypeLookup;
use rtemis_r8::validate::{Change, Checked, ErrorList, ValueError};

use crate::construct::{GENERATION, normalize, problems, problems_with, with_cache};
use crate::guarantees::{Ensured, KeptCall};

#[allow(improper_ctypes)]
unsafe extern "C" {
    fn Rf_ScalarReal(x: f64) -> SEXP;
}
use crate::rview::*;

/// The outcome of a test: the value passes as it is, the validator decides,
/// or the value passes as an integer or as a double. `view.c` holds the same
/// numbers.
const PASS: c_int = 0;
const CHECK: c_int = 1;
const TO_INTEGER: c_int = 2;
const TO_DOUBLE: c_int = 3;
/// A result whose type is `Self`, which `view.c` tests.
const SELF: c_int = 4;
/// The function has guarantees that the caller does not check.
const ENSURES: c_int = 5;
/// No signature: the trait is not registered, or the signature changed.
const ABSENT: c_int = -1;

/// The test of one field type.
enum Test {
    Logical,
    Integer(IntegerType),
    Double(DoubleType),
    /// A string, one of `values` when they are declared.
    Character(Option<Box<[Box<str>]>>),
    /// A value of exactly the named type.
    Type(Box<str>),
    /// A value of a type admitted before, under `type_subtype()` or
    /// `type_dyn()`, or of a registered type that `Admits` admits, which is
    /// admitted at its first value. Its value passes by its type, as a value
    /// of a named type does (`Test::Type`): its content was checked when it
    /// was made.
    Admitted(Admits, RefCell<Vec<Box<str>>>),
    /// An object whose class attribute holds the class, of the package given
    /// for an S4 class, whose subclasses the validator decides.
    Class(Box<str>, Option<Box<str>>),
    /// A vector of logicals, integers, or doubles.
    Vector(VectorTest),
    Option(Box<Test>),
    /// Every value goes to the validator.
    Check,
}

impl Test {
    fn of(ty: &FieldType) -> Test {
        match ty {
            FieldType::Logical => Test::Logical,
            FieldType::Integer(t) => Test::Integer(t.clone()),
            FieldType::Double(t) => Test::Double(t.clone()),
            FieldType::Character(t) if t.pattern.is_none() => Test::Character(t.values.clone()),
            FieldType::Named { name } => Test::Type(name.to_string().into()),
            FieldType::Subtype { of } => {
                Test::Admitted(Admits::Extends(of.clone()), RefCell::new(Vec::new()))
            }
            FieldType::Dyn { r#trait } => Test::Admitted(
                Admits::Implements(r#trait.clone()),
                RefCell::new(Vec::new()),
            ),
            FieldType::HostClass {
                host,
                class,
                package,
                system,
            } if &**host == "r" => Test::Class(
                class.clone(),
                (*system == ClassSystem::S4).then(|| package.clone()),
            ),
            FieldType::Option { inner } => Test::Option(Box::new(Test::of(inner))),
            FieldType::Vec {
                element,
                min_length,
                max_length,
                unique,
            } => {
                let Some(element) = Element::of(element) else {
                    return Test::Check;
                };
                Test::Vector(VectorTest {
                    element,
                    min_length: *min_length,
                    max_length: *max_length,
                    unique: *unique,
                })
            }
            _ => Test::Check,
        }
    }

    fn run(&self, x: SEXP) -> c_int {
        match self {
            Test::Option(_) if is_null(x) => PASS,
            Test::Option(t) => t.run(x),
            Test::Logical => {
                let ok = is_scalar(x, SEXPTYPE::LGLSXP) && unsafe { *LOGICAL(x) } != i32::MIN;
                outcome(ok, PASS)
            }
            Test::Integer(t) => {
                if is_scalar(x, SEXPTYPE::INTSXP) {
                    let v = unsafe { *INTEGER(x) };
                    outcome(t.admits(i64::from(v)), PASS)
                } else if is_scalar(x, SEXPTYPE::REALSXP) {
                    let v = unsafe { *REAL(x) };
                    let whole = v.fract() == 0.0 && v.abs() <= f64::from(i32::MAX);
                    outcome(whole && t.admits(v as i64), TO_INTEGER)
                } else {
                    CHECK
                }
            }
            Test::Double(t) => {
                if is_scalar(x, SEXPTYPE::REALSXP) {
                    let v = unsafe { *REAL(x) };
                    // A negative zero passes as it is, as the validator keeps it.
                    outcome(!rtemis_r8::access::is_na_real(v) && t.admits(v), PASS)
                } else if is_scalar(x, SEXPTYPE::INTSXP) {
                    let v = unsafe { *INTEGER(x) };
                    outcome(v != i32::MIN && t.admits(f64::from(v)), TO_DOUBLE)
                } else {
                    CHECK
                }
            }
            Test::Character(values) => {
                if !is_scalar(x, SEXPTYPE::STRSXP) {
                    return CHECK;
                }
                let c = unsafe { STRING_ELT(x, 0) };
                if c == unsafe { R_NaString } {
                    return CHECK;
                }
                let bytes = char_bytes(c);
                let ok = match values {
                    // An ASCII string is UTF-8 in every encoding R marks.
                    None => bytes.is_ascii(),
                    Some(v) => v.iter().any(|s| s.is_ascii() && s.as_bytes() == bytes),
                };
                outcome(ok, PASS)
            }
            Test::Type(name) => outcome(type_of(x) == Some(name.as_bytes()), PASS),
            Test::Admitted(admits, names) => {
                let Some(t) = type_of(x) else {
                    return CHECK;
                };
                let known = names
                    .try_borrow()
                    .is_ok_and(|n| n.iter().any(|a| a.as_bytes() == t));
                if known {
                    return PASS;
                }
                match std::str::from_utf8(t) {
                    Ok(t) if admits.admits(t) => {
                        if let Ok(mut n) = names.try_borrow_mut() {
                            n.push(t.into());
                        }
                        PASS
                    }
                    _ => CHECK,
                }
            }
            Test::Class(class, None) => outcome(inherits(x, class), PASS),
            Test::Class(class, Some(package)) => {
                outcome(s4_class_of(x).is_some_and(|c| c.is(class, package)), PASS)
            }
            Test::Vector(v) => outcome(v.admits(x), PASS),
            Test::Check => CHECK,
        }
    }

    /// `x -> bool`: whether `x`, a value that no codec has checked, such as one
    /// that `readRDS()` gave, passes once the codecs on which it depends admit
    /// it (`crate::value::admit()`), as a value made in the session does,
    /// without the validator. `false` for every other object, and for a refused
    /// value, whose refusal the validator states from one more run of the codec.
    /// spec: R8/class-system#checks-at-a-call
    fn passes_admitted(&self, x: SEXP) -> bool {
        crate::value::is_unchecked(x)
            && matches!(crate::value::admit(x), crate::value::Admission::Admitted)
            && self.run(x) == PASS
    }

    /// Records the type of `x`, which the validator admitted.
    fn admit(&self, x: SEXP) {
        match self {
            Test::Option(t) => t.admit(x),
            Test::Admitted(_, names) => {
                if let Some(t) = type_of(x).and_then(|t| std::str::from_utf8(t).ok()) {
                    let mut names = names.borrow_mut();
                    if !names.iter().any(|a| &**a == t) {
                        names.push(t.into());
                    }
                }
            }
            _ => {}
        }
    }
}

fn outcome(ok: bool, pass: c_int) -> c_int {
    if ok { pass } else { CHECK }
}

/// The element type of a [`VectorTest`], with the scan of its elements.
enum Element {
    Logical,
    /// Integers from `lo` to `hi`, both included, within the integer domain.
    IntegerRange {
        lo: i32,
        hi: i32,
    },
    /// Doubles within bounds, each included or excluded, finite unless
    /// `infinite`; an absent bound is an infinity, included.
    DoubleRange {
        lo: f64,
        hi: f64,
        lo_excluded: bool,
        hi_excluded: bool,
        infinite: bool,
    },
    /// Integers of a set of admitted values, read element by element.
    Integer(IntegerType),
    /// Doubles of a set of admitted values, or with `NaN` admitted, read
    /// element by element.
    Double(DoubleType),
    /// Strings that R marks as ASCII, each one of the admitted values when
    /// they are declared, of a type without a pattern.
    Character(Option<Box<[Box<str>]>>),
}

impl Element {
    fn of(ty: &FieldType) -> Option<Element> {
        Some(match ty {
            FieldType::Logical => Element::Logical,
            FieldType::Integer(t) if t.values.is_none() => {
                // The domain is -2147483647 to 2147483647, and the bounds are
                // inclusive.
                let lo = t.min.map_or(-i64::from(i32::MAX), i64::from);
                let hi = t.max.map_or(i64::from(i32::MAX), i64::from);
                let lo = lo.max(-i64::from(i32::MAX));
                if lo > hi {
                    // No integer is admitted.
                    Element::IntegerRange { lo: 1, hi: 0 }
                } else {
                    Element::IntegerRange {
                        lo: lo as i32,
                        hi: hi as i32,
                    }
                }
            }
            FieldType::Integer(t) => Element::Integer(t.clone()),
            FieldType::Double(t) if t.values.is_none() && !t.nan => Element::DoubleRange {
                lo: t.lower.map_or(f64::NEG_INFINITY, |b| b.value),
                hi: t.upper.map_or(f64::INFINITY, |b| b.value),
                lo_excluded: t.lower.is_some_and(|b| b.exclusive),
                hi_excluded: t.upper.is_some_and(|b| b.exclusive),
                infinite: t.infinite,
            },
            FieldType::Double(t) => Element::Double(t.clone()),
            FieldType::Character(t) if t.pattern.is_none() => Element::Character(t.values.clone()),
            _ => return None,
        })
    }
}

/// The test of `type_vec(T)` of a logical, integer, double, or character `T`: a
/// vector of `T`'s type without attributes, whose elements R holds as one array,
/// of the declared lengths, each element a value of `T`; a string passes where R
/// marks it as ASCII, and distinct strings by their addresses
/// (`distinct_strings()`). A vector of distinct numbers or logicals of more
/// than one element, a vector that needs a conversion (an integer vector for
/// doubles, or a negative zero), an ALTREP vector without an array, and a string
/// that is not ASCII go to the validator.
struct VectorTest {
    element: Element,
    min_length: Option<u32>,
    max_length: Option<u32>,
    unique: bool,
}

/// The bits of a negative zero.
const NEGATIVE_ZERO: u64 = 0x8000_0000_0000_0000;

/// The elements a scan reads between its tests of the answer so far, so that
/// the loop within a block has no branch.
const BLOCK: usize = 1024;

impl VectorTest {
    fn admits(&self, x: SEXP) -> bool {
        let kind = match self.element {
            Element::Logical => SEXPTYPE::LGLSXP,
            Element::IntegerRange { .. } | Element::Integer(_) => SEXPTYPE::INTSXP,
            Element::DoubleRange { .. } | Element::Double(_) => SEXPTYPE::REALSXP,
            Element::Character(_) => SEXPTYPE::STRSXP,
        };
        if sexptype(x) != kind || attrib_count(x) != 0 {
            return false;
        }
        let n = xlen(x);
        let len = n as u64;
        // Distinct strings are tested in place; other distinct elements go to
        // the validator.
        let strings = matches!(self.element, Element::Character(_));
        if self.min_length.is_some_and(|m| len < m.into())
            || self.max_length.is_some_and(|m| len > m.into())
            || (self.unique && n > 1 && !strings)
        {
            return false;
        }
        // An empty vector has no array to read.
        if n == 0 {
            return true;
        }
        match &self.element {
            Element::Logical => data::<i32>(x).is_some_and(|s| all_in(s, |v| v != i32::MIN)),
            &Element::IntegerRange { lo, hi } => {
                data::<i32>(x).is_some_and(|s| all_in(s, |v| (v >= lo) & (v <= hi)))
            }
            &Element::DoubleRange {
                lo,
                hi,
                lo_excluded,
                hi_excluded,
                infinite,
            } => data::<f64>(x).is_some_and(|s| match (lo_excluded, hi_excluded, infinite) {
                (false, false, false) => doubles_in::<false, false, false>(s, lo, hi),
                (false, false, true) => doubles_in::<false, false, true>(s, lo, hi),
                (false, true, false) => doubles_in::<false, true, false>(s, lo, hi),
                (false, true, true) => doubles_in::<false, true, true>(s, lo, hi),
                (true, false, false) => doubles_in::<true, false, false>(s, lo, hi),
                (true, false, true) => doubles_in::<true, false, true>(s, lo, hi),
                (true, true, false) => doubles_in::<true, true, false>(s, lo, hi),
                (true, true, true) => doubles_in::<true, true, true>(s, lo, hi),
            }),
            Element::Integer(t) => {
                data::<i32>(x).is_some_and(|s| s.iter().all(|&v| t.admits(i64::from(v))))
            }
            Element::Double(t) => data::<f64>(x).is_some_and(|s| {
                s.iter().all(|&v| {
                    !rtemis_r8::access::is_na_real(v) && v.to_bits() != NEGATIVE_ZERO && t.admits(v)
                })
            }),
            Element::Character(values) => {
                strings_in(x, n, values.as_deref()) && (!self.unique || distinct_strings(x, n))
            }
        }
    }
}

/// Whether the strings of `x`, a character vector of `n` elements that R holds
/// in memory, each marked as ASCII, are distinct: R's cache of strings gives
/// equal ASCII strings one `CHARSXP`, so their addresses decide it.
fn distinct_strings(x: SEXP, n: usize) -> bool {
    let from = unsafe { slice(extendr_ffi::STRING_PTR_RO(x), n) };
    if n <= 32 {
        return (1..n).all(|i| !from[..i].contains(&from[i]));
    }
    let mut seen = std::collections::HashSet::with_capacity(n);
    from.iter().all(|&c| seen.insert(c as usize))
}

/// Whether every element of the character vector `x` of `n` elements is a
/// string that R marks as ASCII and, where `values` are declared, one of them,
/// read through its array of string pointers; `false` for an ALTREP vector,
/// whose elements a read may compute.
fn strings_in(x: SEXP, n: usize, values: Option<&[Box<str>]>) -> bool {
    if unsafe { extendr_ffi::ALTREP(x) } != 0 {
        return false;
    }
    let na = unsafe { R_NaString };
    let from = unsafe { slice(extendr_ffi::STRING_PTR_RO(x), n) };
    from.iter().all(|&c| {
        c != na
            && char_is_ascii(c)
            && values.is_none_or(|v| {
                let bytes = char_bytes(c);
                v.iter().any(|s| s.as_bytes() == bytes)
            })
    })
}

/// Whether `ok` holds for every element of `s`: a block at a time, each
/// block without a branch, so that the compiler can read it in vector
/// registers.
#[inline(always)]
fn all_in<T: Copy>(s: &[T], ok: impl Fn(T) -> bool) -> bool {
    s.chunks(BLOCK)
        .all(|b| b.iter().fold(true, |all, &v| all & ok(v)))
}

/// Whether every element of `s` lies within `lo` and `hi`, each excluded by
/// its flag, is finite unless `INFINITE`, and is no negative zero. A `NaN`,
/// `NA` among them, fails every comparison.
fn doubles_in<const LO_EXCLUDED: bool, const HI_EXCLUDED: bool, const INFINITE: bool>(
    s: &[f64],
    lo: f64,
    hi: f64,
) -> bool {
    all_in(s, |v| {
        let above = if LO_EXCLUDED { v > lo } else { v >= lo };
        let below = if HI_EXCLUDED { v < hi } else { v <= hi };
        above & below & (INFINITE | v.is_finite()) & (v.to_bits() != NEGATIVE_ZERO)
    })
}

/// A vector of `kind` of one element, without attributes, held in memory.
fn is_scalar(x: SEXP, kind: SEXPTYPE) -> bool {
    sexptype(x) == kind
        && unsafe { extendr_ffi::ALTREP(x) } == 0
        && xlen(x) == 1
        && attrib_count(x) == 0
}

/// The registered types whose values a parameter of `type_dyn()` or
/// `type_subtype()` admits without the validator.
enum Admits {
    /// The types that implement the trait (`TypeLookup::implements()`).
    Implements(QualifiedName),
    /// The structs that extend the struct, and the struct itself.
    Extends(QualifiedName),
}

impl Admits {
    /// Whether the type named `ty` is registered, not stale, and admitted;
    /// any other type goes to the validator, which states its problem.
    fn admits(&self, ty: &str) -> bool {
        let Ok(ty) = QualifiedName::parse(ty) else {
            return false;
        };
        let docs = crate::declare::registry().snapshot();
        if docs.find(&ty).is_none() || docs.is_stale(&ty) {
            return false;
        }
        match self {
            Admits::Implements(tr) => docs.implements(tr, &ty).is_some(),
            Admits::Extends(of) => docs.is_subtype(&ty, of),
        }
    }
}

/// The bytes of a CHARSXP.
fn char_bytes<'a>(c: SEXP) -> &'a [u8] {
    unsafe { std::slice::from_raw_parts(R_CHAR(c).cast::<u8>(), LENGTH(c) as usize) }
}

/// The type name of the value `x`, of the registered declaration.
fn type_of<'a>(x: SEXP) -> Option<&'a [u8]> {
    crate::value::usable_type(x).map(char_bytes)
}

/// A typed parameter: its position among the forced parameters, its name,
/// its type, its test, and what `NULL` given as its argument means.
struct Slot {
    at: usize,
    name: Box<str>,
    ty: FieldType,
    test: Test,
    null: OnNull,
    /// The position among the forced parameters of the parameter whose
    /// columns this one's strings name (`columns_of`).
    columns_of: Option<usize>,
}

/// What `NULL` given as a parameter's argument means
/// (`Param::null_argument()`): R's `NULL` is no value of an atomic type.
/// spec: R8/class-system#parameters
enum OnNull {
    /// It passes as it is: the value null of an option of a type other than
    /// a scalar, or the argument of a default that the function decides,
    /// which the body receives.
    Passes,
    /// The parameter's default, a literal of its type, which the frame binds
    /// in its stored form: the missing value of an option of a scalar type
    /// whose default it is included.
    Default(Box<rtemis_r8::ir::Literal>),
    /// A missing required argument.
    Required,
}

impl OnNull {
    fn of(p: &ParamDef) -> OnNull {
        let ParamDef::Full(q) = p else {
            return OnNull::Passes;
        };
        match q.null_argument(false) {
            rtemis_r8::ir::NullArgument::Value => OnNull::Passes,
            rtemis_r8::ir::NullArgument::NotGiven => match &q.default {
                Some(d) => OnNull::Default(d.clone()),
                None if q.decided_default => OnNull::Passes,
                None => OnNull::Required,
            },
        }
    }
}

impl Slot {
    /// The outcome of the test of `x`; `NULL` passes where it means a value
    /// or the function's own choice, and goes to the validator otherwise,
    /// which binds the default or refuses a missing required argument.
    fn run(&self, x: SEXP) -> c_int {
        if is_null(x) {
            return match self.null {
                OnNull::Passes => PASS,
                _ => CHECK,
            };
        }
        self.test.run(x)
    }
}

/// The error of `NULL` given at the required parameter `name`, as an
/// omitted argument of a document of a call is (`missing_argument`).
fn missing_argument(name: &str) -> ValueError {
    let segments = vec![Segment::Field(name.to_string())];
    let problem = rtemis_r8::problem::Problem::Required { na: false };
    ValueError {
        code: "missing_argument",
        path: format!("/{name}"),
        message: problem.sentence(&segments, None, None, None, &rtemis_r8::problem::Neutral),
        segments,
        problem: Some(problem),
        ..Default::default()
    }
}

/// What a method returns.
enum Returned {
    /// Any value.
    Any,
    /// A value of the type of the first dispatched argument.
    SelfType,
    /// A value of the type.
    Type(FieldType, Test),
}

/// The signature of a generic or trait method.
struct Signature {
    generation: u64,
    /// The symbols of the typed and the dispatched parameters, in the order
    /// of the formals.
    forced: Vec<SEXP>,
    /// The positions among `forced` of the dispatched parameters.
    dispatched: Vec<c_int>,
    /// For each of `forced`, the position among `forced` of the parameter
    /// whose columns its strings name (`columns_of`), typed or dispatched.
    columns_of: Vec<Option<usize>>,
    /// For each of `forced`, whether it is required
    /// (`rtemis_r8::ir::ParamDef::is_required()`), so that the routine `call`
    /// tests its binding for a missing argument before it reads it.
    required: Vec<bool>,
    slots: Vec<Slot>,
    returned: Returned,
    /// The return types that methods declare, by the text of their impl's
    /// key.
    narrowed: Vec<(Box<str>, FieldType, Test)>,
    /// The rules of a function over its typed parameters, and those
    /// parameters as fields.
    rules: Vec<RuleDef>,
    scope: Vec<FieldDef>,
    /// The rules compiled, one for each of `rules`, `None` for a rule that
    /// does not compile, with the registry they were compiled against, and a
    /// list of the typed parameters, preserved, which holds a call's values
    /// while the rules read them.
    compiled: Vec<Option<std::sync::Arc<rtemis_r8::rules::CompiledRule>>>,
    docs: Option<std::sync::Arc<Snapshot>>,
    held: SEXP,
    /// The guarantees of a function, `None` for one without `ensures`.
    /// spec: R8/class-system#guarantees
    ensured: Option<std::sync::Arc<crate::guarantees::Ensured>>,
}

impl Signature {
    /// The return type of the method of the impl whose key has the text
    /// `tuple`: the type that the impl declares, or the method's.
    fn return_type(&self, tuple: &[u8]) -> Option<&FieldType> {
        if let Some((_, t, _)) = self.narrowed.iter().find(|(k, _, _)| k.as_bytes() == tuple) {
            return Some(t);
        }
        match &self.returned {
            Returned::Type(t, _) => Some(t),
            _ => None,
        }
    }
}

impl Drop for Signature {
    fn drop(&mut self) {
        if !is_null(self.held) {
            unsafe { extendr_ffi::R_ReleaseObject(self.held) };
        }
    }
}

impl Signature {
    /// Whether the values `values` of the forced parameters satisfy every rule,
    /// read in place; `false` also where a rule has no answer, which the validator
    /// then gives. Allocates no R memory and raises no R error.
    fn rules_hold(&self, values: &[SEXP]) -> bool {
        let Some(docs) = &self.docs else { return false };
        if self.compiled.iter().any(Option::is_none) {
            return false;
        }
        for (k, s) in self.slots.iter().enumerate() {
            unsafe { extendr_ffi::SET_VECTOR_ELT(self.held, k as isize, values[s.at]) };
        }
        let view = RView::Draft(self.held, "", None);
        let holds = self.compiled.iter().flatten().all(|r| {
            matches!(
                r.check_access(view, &self.scope, &**docs),
                Ok(rtemis_r8::rules::Outcome::Holds)
            )
        });
        for k in 0..self.slots.len() {
            unsafe { extendr_ffi::SET_VECTOR_ELT(self.held, k as isize, extendr_ffi::R_NilValue) };
        }
        holds
    }
}

/// A hash of an address: one multiplication.
#[derive(Default)]
struct AddressHasher(u64);

impl Hasher for AddressHasher {
    fn write(&mut self, bytes: &[u8]) {
        for &b in bytes {
            self.write_usize(b as usize);
        }
    }
    fn write_usize(&mut self, x: usize) {
        self.0 = (self.0 ^ (x as u64)).wrapping_mul(0x9E37_79B9_7F4A_7C15);
    }
    fn finish(&self) -> u64 {
        self.0 ^ (self.0 >> 32)
    }
}

type Signatures = HashMap<usize, Rc<Signature>, BuildHasherDefault<AddressHasher>>;

thread_local! {
    // R calls these functions on one thread.
    static SIGNATURES: RefCell<Signatures> = RefCell::new(HashMap::default());
}

/// The parts of a key, `Trait|method`.
fn key_parts<'a>(key: SEXP) -> Option<(QualifiedName, &'a str)> {
    let text = unsafe { CStr::from_ptr(R_CHAR(PRINTNAME(key))) }
        .to_str()
        .ok()?;
    let (tr, method) = text.split_once('|')?;
    Some((QualifiedName::parse(tr).ok()?, method))
}

/// The key of an impl's tuple of positions, as R's `tuple_key()` writes it.
pub(crate) fn tuple_key<'a>(positions: impl Iterator<Item = &'a TypeRef>) -> String {
    positions
        .map(|p| match p {
            TypeRef::HostClass { class, .. } => format!("\"{class}\""),
            p => p.to_string(),
        })
        .collect::<Vec<_>>()
        .join(",")
}

/// The return types that the impls of the trait `q` declare for `method`,
/// with the text of each impl's key.
fn impl_return_types<'a>(
    docs: &'a Snapshot,
    q: &QualifiedName,
    method: &str,
) -> Vec<(String, &'a FieldType)> {
    rtemis_r8::ir::dispatch::impls_by_namespace(docs, q)
        .into_iter()
        .filter_map(|(_, imp)| {
            let own = imp.methods.iter().find(|i| i.name().as_str() == method)?;
            Some((rtemis_r8::ir::ImplKey::from(imp).text(), own.return_type()?))
        })
        .collect()
}

/// The qualified name of a function's key, `ns::f`.
fn function_key(key: SEXP) -> Option<QualifiedName> {
    let text = unsafe { CStr::from_ptr(R_CHAR(PRINTNAME(key))) }
        .to_str()
        .ok()?;
    if text.contains('|') {
        return None;
    }
    QualifiedName::parse(text).ok()
}

fn build(key: SEXP, generation: u64) -> Option<Signature> {
    let docs = crate::declare::registry().snapshot();
    if let Some(q) = function_key(key) {
        let f = docs.function_of(&q)?;
        let mut sig = build_params(&f.params, &[], &f.return_type, generation)?;
        with_rules(&mut sig, &f.rules, f.rule_scope(), &docs);
        if let (false, Some(ReturnType::Type(t))) = (f.ensures.is_empty(), &f.return_type) {
            sig.ensured = Some(Ensured::of(&f.ensures, &f.rule_scope(), t, &docs));
        }
        return Some(sig);
    }
    let (q, method) = key_parts(key)?;
    let tr = docs.trait_of(&q)?;
    let m = tr.methods.iter().find(|m| m.name.as_str() == method)?;
    let mut sig = build_params(
        &m.params,
        &m.dispatch_positions(),
        &m.return_type,
        generation,
    )?;
    with_rules(&mut sig, &m.rules, m.rule_scope(), &docs);
    sig.narrowed = impl_return_types(&docs, &q, method)
        .into_iter()
        .map(|(k, t)| (k.into(), t.clone(), Test::of(t)))
        .collect();
    Some(sig)
}

/// Gives a signature the rules over its typed parameters, compiled against `docs`.
fn with_rules(
    sig: &mut Signature,
    rules: &[RuleDef],
    scope: Vec<FieldDef>,
    docs: &std::sync::Arc<Snapshot>,
) {
    if rules.is_empty() {
        return;
    }
    sig.compiled = rules
        .iter()
        .map(|r| {
            rtemis_r8::rules::CompiledRule::compile(r, &scope, &**docs)
                .ok()
                .map(std::sync::Arc::new)
        })
        .collect();
    sig.rules = rules.to_vec();
    sig.scope = scope;
    sig.held = held_list(&sig.slots);
    sig.docs = Some(docs.clone());
}

/// The signature of parameters, of which those at `dispatched` dispatch, and of
/// a return type.
fn build_params(
    params: &[ParamDef],
    dispatched: &[usize],
    return_type: &Option<ReturnType>,
    generation: u64,
) -> Option<Signature> {
    let mut forced = Vec::new();
    let mut forced_names: Vec<&str> = Vec::new();
    let mut forced_columns_of = Vec::new();
    let mut required = Vec::new();
    let mut at = Vec::new();
    let mut slots = Vec::new();
    for (i, p) in params.iter().enumerate() {
        let is_dispatched = dispatched.contains(&i);
        // A parameter without a type is forced where it dispatches, or where
        // it names the columns of another (`columns_of`), so that a bare name
        // of a column in its argument is refused with the names as strings.
        let names_columns = matches!(p, ParamDef::Full(q) if q.columns_of.is_some());
        if !is_dispatched && p.ty().is_none() && !names_columns {
            continue;
        }
        if is_dispatched {
            at.push(forced.len() as c_int);
        }
        // The check of the declaration makes the target an earlier, typed
        // parameter, which is forced before this one.
        let columns_of = match p {
            ParamDef::Full(q) => q
                .columns_of
                .as_deref()
                .and_then(|target| forced_names.iter().position(|n| *n == target)),
            ParamDef::Name(_) => None,
        };
        forced_columns_of.push(columns_of);
        required.push(p.is_required());
        if let Some(ty) = p.ty() {
            slots.push(Slot {
                at: forced.len(),
                name: p.name().into(),
                ty: ty.clone(),
                test: Test::of(ty),
                null: OnNull::of(p),
                columns_of,
            });
        }
        // The generic's formals installed the symbol.
        let name = CString::new(p.name()).ok()?;
        forced.push(unsafe { Rf_install(name.as_ptr()) });
        forced_names.push(p.name());
    }
    let returned = match return_type {
        None => Returned::Any,
        Some(ReturnType::SelfType(_)) => Returned::SelfType,
        Some(ReturnType::Type(t)) => Returned::Type((**t).clone(), Test::of(t)),
    };
    Some(Signature {
        generation,
        forced,
        dispatched: at,
        columns_of: forced_columns_of,
        required,
        slots,
        returned,
        narrowed: Vec::new(),
        rules: Vec::new(),
        scope: Vec::new(),
        compiled: Vec::new(),
        docs: None,
        held: unsafe { extendr_ffi::R_NilValue },
        ensured: None,
    })
}

/// A named list of the typed parameters, preserved for the signature's life.
fn held_list(slots: &[Slot]) -> SEXP {
    let names: Vec<&str> = slots.iter().map(|s| &*s.name).collect();
    let mut list: Robj = List::from_values(names.iter().map(|_| Robj::from(()))).into();
    let _ = list.set_names(names);
    let x = unsafe { list.get() };
    unsafe { extendr_ffi::R_PreserveObject(x) };
    x
}

/// The signature of `key` for the registry as it stands. A signature is
/// built outside the borrow of the table.
fn signature(key: SEXP) -> Option<Rc<Signature>> {
    let generation = GENERATION.load(Ordering::Relaxed);
    let address = key as usize;
    let held = SIGNATURES.with(|s| {
        let all = s.try_borrow().ok()?;
        all.get(&address)
            .filter(|sig| sig.generation == generation)
            .map(Rc::clone)
    });
    if held.is_some() {
        return held;
    }
    let built = build(key, generation).map(Rc::new);
    SIGNATURES.with(|s| {
        if let Ok(mut all) = s.try_borrow_mut() {
            match &built {
                Some(sig) => {
                    all.insert(address, Rc::clone(sig));
                }
                None => {
                    all.remove(&address);
                }
            }
        }
    });
    built
}

/// The guarantees of the function whose key is the symbol `key`.
/// spec: R8/class-system#guarantees
pub(crate) fn ensured(key: SEXP) -> Result<std::sync::Arc<Ensured>> {
    let sig = signature(key).ok_or_else(no_signature)?;
    sig.ensured.clone().ok_or_else(no_signature)
}

/// Writes the symbols of the parameters that a call of the method `key`
/// forces, in the order of the formals, to `out`, and for each the position
/// among them of the parameter whose columns its strings name (`columns_of`),
/// or -1, to `columns_of`, and 1 for a required parameter and 0 otherwise to
/// `required`, each of which holds `capacity`; and to `ensures` whether the
/// function has guarantees (spec: R8/class-system#guarantees). Gives their number,
/// which may exceed `capacity`, or -1 without a signature.
///
/// # Safety
///
/// `key` is a symbol; `out`, `columns_of`, and `required` point at `capacity`
/// slots, and `ensures` at one.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn r8_signature_forced_params(
    key: SEXP,
    out: *mut SEXP,
    columns_of: *mut c_int,
    required: *mut c_int,
    capacity: c_int,
    ensures: *mut c_int,
) -> c_int {
    unwound(ABSENT, || {
        let Some(sig) = signature(key) else {
            return ABSENT;
        };
        unsafe { *ensures = c_int::from(sig.ensured.is_some()) };
        let capacity = capacity.max(0) as usize;
        let params = sig.forced.iter().zip(&sig.columns_of).zip(&sig.required);
        for (i, ((s, of), r)) in params.take(capacity).enumerate() {
            unsafe {
                *out.add(i) = *s;
                *columns_of.add(i) = of.map_or(-1, |t| t as c_int);
                *required.add(i) = c_int::from(*r);
            }
        }
        sig.forced.len() as c_int
    })
}

/// Whether a call of the method or function `key` forces the parameter
/// `sym`, a typed parameter of its signature: R8 reads the stored value of a
/// parameter `verbosity` for the messages of the call.
/// spec: R8/class-system#typed-functions
///
/// # Safety
///
/// `key` and `sym` are symbols.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn r8_signature_forces(key: SEXP, sym: SEXP) -> c_int {
    unwound(0, || {
        signature(key).map_or(0, |sig| c_int::from(sig.forced.contains(&sym)))
    })
}

/// The value of `f`, or `fallback` when `f` panics: a panic does not unwind
/// across the C routines of a call, and the call takes the validator's path,
/// whose functions report it as an error.
fn unwound(fallback: c_int, f: impl FnOnce() -> c_int) -> c_int {
    std::panic::catch_unwind(std::panic::AssertUnwindSafe(f)).unwrap_or(fallback)
}

/// Tests the values of the parameters `symbols`, which
/// `r8_signature_forced_params()` wrote, against their types: the outcome of each in
/// `outcomes`, and the positions of the dispatched ones in `dispatched`, which
/// holds three, with their number in `n_dispatched`. Returns `PASS` when
/// every value passes as it is, `CHECK` when the validator decides some, the
/// largest conversion otherwise, and `ABSENT` when the signature is not the
/// one whose symbols were written, as after a declaration that forcing an
/// argument ran.
///
/// # Safety
///
/// `key` is a symbol; `symbols`, `values`, and `outcomes` point at `n` slots,
/// and `dispatched` at three.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn r8_signature_test(
    key: SEXP,
    symbols: *const SEXP,
    values: *const SEXP,
    n: c_int,
    outcomes: *mut c_int,
    dispatched: *mut c_int,
    n_dispatched: *mut c_int,
) -> c_int {
    unwound(CHECK, || unsafe {
        signature_test(key, symbols, values, n, outcomes, dispatched, n_dispatched)
    })
}

/// The body of [`r8_signature_test()`].
unsafe fn signature_test(
    key: SEXP,
    symbols: *const SEXP,
    values: *const SEXP,
    n: c_int,
    outcomes: *mut c_int,
    dispatched: *mut c_int,
    n_dispatched: *mut c_int,
) -> c_int {
    let Some(sig) = signature(key) else {
        return ABSENT;
    };
    let n = n.max(0) as usize;
    let given = unsafe { std::slice::from_raw_parts(symbols, n) };
    if sig.forced.as_slice() != given {
        return ABSENT;
    }
    unsafe {
        for i in 0..n {
            *outcomes.add(i) = PASS;
        }
        for (k, at) in sig.dispatched.iter().take(3).enumerate() {
            *dispatched.add(k) = *at;
        }
        *n_dispatched = sig.dispatched.len().min(3) as c_int;
    }
    let mut check = false;
    let mut convert = PASS;
    for slot in &sig.slots {
        let o = slot.run(unsafe { *values.add(slot.at) });
        unsafe { *outcomes.add(slot.at) = o };
        check |= o == CHECK;
        convert = convert.max(o);
    }
    // The rules of a function read the values in place; one that fails, or has
    // no answer, goes to the validator, which reports it.
    if !check && !sig.rules.is_empty() {
        let given = unsafe { std::slice::from_raw_parts(values, n) };
        check = !sig.rules_hold(given);
    }
    if check { CHECK } else { convert }
}

/// Tests a result against the return type of the impl whose key's text is
/// `tuple`, a CHARSXP, or else of the method `key`: an outcome, or `SELF` for
/// a method that returns `Self`, or `ENSURES` for a function with guarantees where
/// `ensured` is 0, by which the caller states that it checks none.
///
/// # Safety
///
/// `key` is a symbol and `tuple` a CHARSXP.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn r8_signature_result(
    key: SEXP,
    tuple: SEXP,
    value: SEXP,
    ensured: c_int,
) -> c_int {
    unwound(CHECK, || {
        let Some(sig) = signature(key) else {
            return ABSENT;
        };
        if ensured == 0 && sig.ensured.is_some() {
            return ENSURES;
        }
        if !sig.narrowed.is_empty() {
            let t = char_bytes(tuple);
            if let Some((_, _, test)) = sig.narrowed.iter().find(|(k, _, _)| k.as_bytes() == t) {
                return test.run(value);
            }
        }
        match &sig.returned {
            Returned::Any => PASS,
            Returned::SelfType => SELF,
            Returned::Type(_, test) => test.run(value),
        }
    })
}

fn no_signature() -> Error {
    Error::Other("the method's trait is not registered".to_string())
}

/// The errors of `x` against `ty`, at the parameter `name` or at the value
/// itself.
pub(crate) fn errors_of(
    x: SEXP,
    ty: &FieldType,
    docs: &Snapshot,
    name: Option<&str>,
) -> Vec<ValueError> {
    check_value(x, ty, docs, name).errors
}

/// The errors of `x` against `ty`, and the changes that its stored form
/// makes, at the parameter `name` or at the value itself.
pub(crate) fn check_value(x: SEXP, ty: &FieldType, docs: &Snapshot, name: Option<&str>) -> Checked {
    check_value_with(x, ty, docs, name, Default::default())
}

/// [`check_value()`] under the options of validation `options`: the core
/// checks a parameter's value at `/name` ([`check_field_access()`]).
/// spec: R8/class-system#checks-at-a-call
pub(crate) fn check_value_with(
    x: SEXP,
    ty: &FieldType,
    docs: &Snapshot,
    name: Option<&str>,
    options: rtemis_r8::validate::Options,
) -> Checked {
    let mut c =
        with_cache(|cache| check_field_access(RView::Whole(x), name, ty, docs, cache, options));
    if is_null(x) {
        // An absent value, which the message names.
        for e in &mut c.errors {
            e.found = Some(rtemis_r8::rules::Shown::Absent);
        }
    }
    for e in &mut c.errors {
        if let Some(text) = e.sentence(&rtemis_r8::problem::Neutral) {
            e.message = text;
        }
    }
    c
}

/// The changes that the stored forms of the arguments of a call of a typed
/// function make, for a routine that checks the arguments without the call
/// (`r8_write_call()`), in the order in which the call notes them: those that
/// the validator decides, then those of the scalars that a test converts.
/// spec: R8/class-system#typed-functions
pub(crate) struct ArgumentChanges {
    key: SEXP,
    sig: Option<Rc<Signature>>,
    validated: Vec<Change>,
    converted: Vec<Change>,
}

impl ArgumentChanges {
    /// No change of a call of the function of the qualified name `name`.
    pub(crate) fn new(name: &str) -> ArgumentChanges {
        let key = crate::rview::symbol_of(name);
        ArgumentChanges {
            key,
            sig: signature(key),
            validated: Vec::new(),
            converted: Vec::new(),
        }
    }

    /// The errors of the argument `x` of the parameter `name` of type `ty`;
    /// the changes of its stored form join the others.
    pub(crate) fn check(
        &mut self,
        x: SEXP,
        ty: &FieldType,
        docs: &Snapshot,
        name: &str,
    ) -> Vec<ValueError> {
        let c = check_value(x, ty, docs, Some(name));
        let slot = (self.sig.as_ref()).and_then(|s| s.slots.iter().find(|s| &*s.name == name));
        match slot.map(|s| s.run(x)) {
            Some(TO_INTEGER | TO_DOUBLE) => self.converted.extend(c.changes),
            _ => self.validated.extend(c.changes),
        }
        c.errors
    }

    /// Notes the changes for the message of the running call, as the call of
    /// the function notes them.
    pub(crate) fn note(mut self) {
        self.validated.append(&mut self.converted);
        crate::conversion::note(Subject::given_values(key_label(self.key)), self.validated);
    }
}

/// Whether `x`, an object of no R8 type, is of a host class with an impl of the
/// trait of a parameter of type `type_dyn()`, or an option of one: such a
/// parameter takes it through the impl, as a field of `type_dyn()` does not.
fn host_implementor(x: SEXP, ty: &FieldType, docs: &Snapshot) -> bool {
    match ty {
        FieldType::Option { inner } => !is_null(x) && host_implementor(x, inner, docs),
        FieldType::Dyn { r#trait } => {
            let object = HostObject::new(x);
            type_of(x).is_none()
                && !is_null(x)
                && rtemis_r8::ir::dispatch::impls_by_namespace(docs, r#trait)
                    .into_iter()
                    .any(|(_, i)| {
                        matches!(&i.target, TypeRef::HostClass { host, class, package, system }
                        if host == "r"
                            && object.has_class(
                                class,
                                (*system == ClassSystem::S4).then_some(package.as_str()),
                            ))
                    })
        }
        _ => false,
    }
}

/// The errors and changes of the argument `x` of the parameter `name` of type
/// `ty`: none for an object that a parameter of `type_dyn()` takes through an
/// impl for its class (`host_implementor()`), and those of `check_value()`
/// otherwise.
fn check_argument(x: SEXP, ty: &FieldType, docs: &Snapshot, name: &str) -> Checked {
    if host_implementor(x, ty, docs) {
        return Checked::default();
    }
    check_value(x, ty, docs, Some(name))
}

/// The function of the key `key` as R8's messages name it: the function
/// `ns::fit`, the method `fit` of the key `Trait|fit`, R8's function
/// `R8::summarize`, and the generic `R8::select` of its method
/// `R8::select_names`, which R writes `` `fit()` ``, `` `r8summarize()` ``,
/// and `` `r8select()` `` (`rtemis_r8::diagnostic::conversions::Named::text()`).
fn key_label(key: SEXP) -> Named {
    let text = unsafe { CStr::from_ptr(R_CHAR(PRINTNAME(key))) }.to_string_lossy();
    Named::Function(match text.split_once('|') {
        Some((_, method)) => method.to_string(),
        None => crate::exports::own_generic(&text)
            .unwrap_or(&text)
            .to_string(),
    })
}

/// Notes the changes that the stored form of a value makes where a test
/// converts it (`TO_INTEGER`, `TO_DOUBLE`): of the forced parameter at the
/// position `at`, or with `at` -1, of the result, whose return type `tuple`
/// narrows as [`r8_signature_result()`] reads it. The validator decides and
/// counts the changes; `view.c` converts the value and raises the message.
///
/// # Safety
///
/// `key` is a symbol and `tuple` a string.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn r8_signature_note(key: SEXP, at: c_int, tuple: SEXP, value: SEXP) {
    let _ = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
        let Some(sig) = signature(key) else { return };
        let docs = crate::declare::registry().snapshot();
        if at >= 0 {
            if let Some(slot) = sig.slots.iter().find(|s| s.at == at as usize) {
                let c = check_value(value, &slot.ty, &docs, Some(&slot.name));
                crate::conversion::note(Subject::given_values(key_label(key)), c.changes);
            }
            return;
        }
        if let Some(ty) = sig.return_type(char_bytes(tuple)) {
            let c = check_value(value, ty, &docs, None);
            crate::conversion::note(Subject::return_value(key_label(key)), c.changes);
        }
    }));
}

/// Validates the arguments of a call that the tests did not pass.
///
/// @param key The method's key, a symbol.
/// @param values List: The values of the forced parameters.
/// @return `NULL` when every value is in its stored form; a list, per
///   parameter the value in its stored form or `NULL`; the problems, of
///   class `r8_problems`; or the refusal of a codec of a parameter's default,
///   of class `r8_refused`, which the caller raises (`unwrap()`).
/// @keywords internal
/// @noRd
#[extendr]
fn r8_check_args(key: Robj, values: Robj) -> Result<Robj> {
    crate::interrupt::interruptible(unsafe { values.get() }, || {
        let sig = signature(unsafe { key.get() }).ok_or_else(no_signature)?;
        let docs = crate::declare::registry().snapshot();
        let validated = match validate_arguments(&sig, unsafe { values.get() }, &docs) {
            Ok(v) => v,
            Err(DecodeError::Codec(d)) => return Ok(crate::table::refusal(&d)),
            Err(DecodeError::Error(e)) => return Err(e),
        };
        match validated {
            Err(errors) => {
                let mut found = columns_suggestions(&sig, unsafe { values.get() });
                found.extend(call_suggestions(
                    unsafe { key.get() },
                    &sig,
                    unsafe { values.get() },
                    &errors,
                ));
                problems_with(&errors, found)
            }
            Ok((out, changes)) => {
                crate::conversion::note(
                    Subject::given_values(key_label(unsafe { key.get() })),
                    changes,
                );
                if out.iter().all(Option::is_none) {
                    Ok(().into())
                } else {
                    Ok(List::from_values(
                        out.into_iter().map(|v| v.unwrap_or_else(|| Robj::from(()))),
                    )
                    .into())
                }
            }
        }
    })
}

/// The record of the refusal of a call of the method or function `key` that
/// does not give the argument of its required parameter `name`, which the
/// core words (`rtemis_r8::table::argument_missing()`).
///
/// @param key The method's key, a symbol.
/// @param name Character: The parameter.
/// @return List: The record, which `r8_raise()` raises.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_argument_missing(key: Robj, name: &str) -> Result<List> {
    use rtemis_r8::table::argument_missing;
    let key = unsafe { key.get() };
    let (q, m) = function_key(key)
        .map(|q| (q, None))
        .or_else(|| key_parts(key).map(|(q, m)| (q, Some(m))))
        .ok_or_else(no_signature)?;
    let docs = crate::declare::registry().snapshot();
    let s = &rtemis_r8::problem::RSyntax;
    let d = argument_missing(&*docs, &q, m, name, s).ok_or_else(no_signature)?;
    Ok(crate::diagnostic::record_r(&d))
}

/// The problems of the constants `values`, a list by the names of their
/// parameters, of a map of the typed function `name`, each validated against
/// the type of its parameter alone before the first call; `None` where every
/// constant passes. A rule of the function, which may read the item, is
/// checked at each call.
pub(crate) fn constants_problems(name: &str, values: &List) -> Result<Option<Robj>> {
    let sig = signature(crate::rview::symbol_of(name)).ok_or_else(no_signature)?;
    let docs = crate::declare::registry().snapshot();
    let mut errors = Vec::new();
    for (name, v) in values.iter() {
        if let Some(slot) = sig.slots.iter().find(|s| &*s.name == name) {
            errors.extend(check_argument(unsafe { v.get() }, &slot.ty, &docs, &slot.name).errors);
        }
    }
    if errors.is_empty() {
        Ok(None)
    } else {
        problems(&errors).map(Some)
    }
}

/// The values of the forced parameters as a validation of the values whose
/// tests did not pass gives them: for each its value in its stored form where
/// that differs from the value given, with the changes that the stored forms
/// make.
type Validated = (Vec<Option<Robj>>, Vec<Change>);

/// The validation of the values of the forced parameters, `list`, whose tests
/// did not pass: the errors, or for each forced parameter its value in its
/// stored form where that differs from the value given, and the changes that
/// the stored forms make. A parameter's default that a Rust-stored type's
/// codec refuses gives the codec's record ([`DecodeError::Codec`]); such a
/// default is a struct, which a declaration's IR holds and `arg()` does not
/// write, since `arg()` takes a constant or `NULL`.
///
/// The function's rules read the values given, as a constructor's rules do,
/// and the default of a parameter given `NULL`: a violation's path names an
/// entry of a map at its position in the list that the call gives, which the
/// stored form sorts. The storage follows the rules, so that a refused call
/// stores nothing.
/// spec: R8/class-system#c-interface
fn validate_arguments(
    sig: &Signature,
    list: SEXP,
    docs: &Snapshot,
) -> std::result::Result<std::result::Result<Validated, Vec<ValueError>>, DecodeError> {
    let checked: Vec<(&Slot, SEXP)> = sig
        .slots
        .iter()
        .map(|s| (s, unsafe { VECTOR_ELT(list, s.at as isize) }))
        .filter(|(s, x)| s.run(*x) == CHECK && !s.test.passes_admitted(*x))
        .collect();
    let mut errors: Vec<ValueError> = Vec::new();
    let mut changes: Vec<Change> = Vec::new();
    for (s, x) in &checked {
        if is_null(*x) {
            if let OnNull::Required = s.null {
                errors.push(missing_argument(&s.name));
            }
            continue;
        }
        let c = check_argument(*x, &s.ty, docs, &s.name);
        errors.extend(c.errors);
        changes.extend(c.changes);
    }
    if !errors.is_empty() {
        return Ok(Err(errors));
    }
    let mut out: Vec<Option<Robj>> = vec![None; sig.forced.len()];
    for (s, _) in checked.iter().filter(|(_, x)| is_null(*x)) {
        if let OnNull::Default(d) = &s.null {
            out[s.at] = Some(crate::literal::decode(d, &s.ty, docs)?);
        }
    }
    if !sig.rules.is_empty() {
        let values: Vec<SEXP> = sig
            .slots
            .iter()
            .map(|s| match &out[s.at] {
                Some(r) => unsafe { r.get() },
                None => unsafe { VECTOR_ELT(list, s.at as isize) },
            })
            .collect();
        let names: Vec<&str> = sig.slots.iter().map(|s| &*s.name).collect();
        let errors = rule_errors(sig, &values, &names, docs);
        if !errors.is_empty() {
            return Ok(Err(errors));
        }
    }
    for (s, x) in checked {
        if !is_null(x) && !host_implementor(x, &s.ty, docs) {
            s.test.admit(x);
            out[s.at] = normalize(x, &s.ty, docs)?;
        }
    }
    Ok(Ok((out, changes)))
}

/// The checks of the calls of a typed function that R8's Rust makes through
/// the function's compiled body: the checks that `checked_call()` and
/// `function_result()` of `view.c` make at a call from R, over values in a
/// list that holds them.
pub(crate) struct CallChecks(Rc<Signature>, SEXP);

/// The checks of the calls of the function whose key is the symbol `key`, its
/// qualified name; `None` when it has no signature.
pub(crate) fn call_checks(key: SEXP) -> Option<CallChecks> {
    function_key(key)?;
    signature(key).map(|s| CallChecks(s, key))
}

impl CallChecks {
    /// The number of the forced parameters, which are the function's typed
    /// parameters in the order of the declaration.
    pub(crate) fn forced_count(&self) -> usize {
        self.0.forced.len()
    }

    /// The names of the forced parameters, in the order of the declaration.
    pub(crate) fn forced_names(&self) -> Vec<String> {
        self.0
            .forced
            .iter()
            .map(|&s| {
                unsafe { CStr::from_ptr(R_CHAR(PRINTNAME(s))) }
                    .to_string_lossy()
                    .into_owned()
            })
            .collect()
    }

    /// Whether the arguments in the first elements of `list`, one for each
    /// forced parameter, pass their types as they are and the function's
    /// rules: the check that changes nothing, signals nothing, and allocates
    /// no R memory, of the calls of a closure that receives checked arguments.
    pub(crate) fn passes(&self, list: SEXP) -> bool {
        let sig = &self.0;
        let at = |i: usize| unsafe { VECTOR_ELT(list, i as isize) };
        if !sig.slots.iter().all(|s| s.run(at(s.at)) == PASS) {
            return false;
        }
        if sig.rules.is_empty() {
            return true;
        }
        let values: Vec<SEXP> = (0..sig.forced.len()).map(at).collect();
        sig.rules_hold(&values)
    }

    /// Whether the arguments in the first elements of `list`, one for each
    /// forced parameter, pass their types and the function's rules; each passes
    /// in its stored form, which replaces it in `list`, and the changes that
    /// the stored forms make join the call's message (`crate::conversion`). A
    /// call whose arguments do not pass goes to the function's closure, which
    /// reports the errors.
    pub(crate) fn arguments(&self, list: SEXP) -> bool {
        let sig = &self.0;
        let at = |i: usize| unsafe { VECTOR_ELT(list, i as isize) };
        let mut check = false;
        for s in &sig.slots {
            let x = at(s.at);
            let outcome = s.run(x);
            if outcome == TO_INTEGER || outcome == TO_DOUBLE {
                unsafe { r8_signature_note(self.1, s.at as c_int, extendr_ffi::R_BlankString, x) };
            }
            match outcome {
                PASS => {}
                TO_INTEGER => unsafe {
                    let v = extendr_ffi::Rf_ScalarInteger(*REAL(x) as i32);
                    extendr_ffi::SET_VECTOR_ELT(list, s.at as isize, v);
                },
                TO_DOUBLE => unsafe {
                    let v = Rf_ScalarReal(f64::from(*INTEGER(x)));
                    extendr_ffi::SET_VECTOR_ELT(list, s.at as isize, v);
                },
                _ => check = true,
            }
        }
        if !check && !sig.rules.is_empty() {
            let values: Vec<SEXP> = (0..sig.forced.len()).map(at).collect();
            check = !sig.rules_hold(&values);
        }
        if !check {
            return true;
        }
        let docs = crate::declare::registry().snapshot();
        match validate_arguments(sig, list, &docs) {
            Ok(Ok((out, changes))) => {
                for (i, v) in out.iter().enumerate() {
                    if let Some(v) = v {
                        unsafe { extendr_ffi::SET_VECTOR_ELT(list, i as isize, v.get()) };
                    }
                }
                crate::conversion::note(Subject::given_values(key_label(self.1)), changes);
                true
            }
            _ => false,
        }
    }

    /// What a call over the checked arguments of `list` keeps for the function's
    /// guarantees, whose copies the last element of `list` takes
    /// ([`Ensured::enter()`]); `None` for a function without guarantees, and the
    /// problems of one that no value can meet.
    /// spec: R8/class-system#guarantees
    pub(crate) fn enter(&self, list: SEXP) -> std::result::Result<Option<KeptCall>, Robj> {
        let Some(ensured) = &self.0.ensured else {
            return Ok(None);
        };
        (ensured.enter(self.1, list))
            .unwrap_or_else(|e| Err(Robj::from(e.to_string())))
            .map(Some)
    }

    /// Whether the function has guarantees.
    pub(crate) fn ensures(&self) -> bool {
        self.0.ensured.is_some()
    }

    /// Checks the result in the element `at` of `list` against the return
    /// type: `Ok` with the result in its stored form, which replaces it in
    /// `list`, or the problems that refuse it, of class `r8_problems`, or the
    /// text of an error of the check.
    pub(crate) fn result(&self, list: SEXP, at: usize) -> std::result::Result<(), Robj> {
        let (ty, test) = match &self.0.returned {
            Returned::Type(t, test) => (t, test),
            Returned::Any => return Ok(()),
            Returned::SelfType => return Err(Robj::from("a typed function returns no `Self`")),
        };
        let x = unsafe { VECTOR_ELT(list, at as isize) };
        let outcome = test.run(x);
        if outcome == TO_INTEGER || outcome == TO_DOUBLE {
            unsafe { r8_signature_note(self.1, -1, extendr_ffi::R_BlankString, x) };
        }
        let stored = match outcome {
            PASS => return Ok(()),
            CHECK if test.passes_admitted(x) => return Ok(()),
            TO_INTEGER => unsafe { extendr_ffi::Rf_ScalarInteger(*REAL(x) as i32) },
            TO_DOUBLE => unsafe { Rf_ScalarReal(f64::from(*INTEGER(x))) },
            _ => {
                let docs = crate::declare::registry().snapshot();
                let checked = check_value(x, ty, &docs, None);
                if !checked.errors.is_empty() {
                    return Err(
                        problems(&checked.errors).unwrap_or_else(|e| Robj::from(e.to_string()))
                    );
                }
                test.admit(x);
                let out = match normalize(x, ty, &*docs) {
                    Ok(None) => Ok(()),
                    Ok(Some(r)) => {
                        unsafe { extendr_ffi::SET_VECTOR_ELT(list, at as isize, r.get()) };
                        Ok(())
                    }
                    Err(e) => Err(Robj::from(e.to_string())),
                };
                if out.is_ok() {
                    crate::conversion::note(
                        Subject::return_value(key_label(self.1)),
                        checked.changes,
                    );
                }
                return out;
            }
        };
        unsafe { extendr_ffi::SET_VECTOR_ELT(list, at as isize, stored) };
        Ok(())
    }
}

/// The violations of a function's rules by the values of its typed
/// parameters, `values` by the names `names`.
fn rule_errors(
    sig: &Signature,
    values: &[SEXP],
    names: &[&str],
    docs: &Snapshot,
) -> Vec<ValueError> {
    let held = crate::table::named_list(values, names);
    problems_of(
        &sig.rules,
        |ri, _| sig.compiled[ri].clone(),
        &sig.scope,
        unsafe { held.get() },
        docs,
    )
}

/// The problems of R8's rules over the arguments of one of its functions,
/// `rules`, over the named list `held` of the arguments that they read, each
/// rule compiled once for the process ([`rtemis_r8::arguments::rules`]).
pub(crate) fn argument_problems(
    rules: &rtemis_r8::arguments::ArgumentRules,
    held: SEXP,
    docs: &Snapshot,
) -> Vec<ValueError> {
    problems_of(
        &rules.rules,
        |ri, _| Some(rules.compiled[ri].clone()),
        &rules.fields,
        held,
        docs,
    )
}

/// The problems of the rules `rules` over the named list `held`, whose
/// members are the fields of `scope`, each rule compiled by `compiled`, given
/// the rule's position and the rule: a violation at each path that breaks a
/// rule, the error of a rule that does not evaluate, or `rule_invalid` for a
/// rule without a compiled form, so that no rule passes unchecked. The first
/// `ERROR_LIMIT` problems are listed and the others counted (`ErrorList`).
/// spec: R8/cleanup#typed-messages
fn problems_of(
    rules: &[RuleDef],
    mut compiled: impl FnMut(usize, &RuleDef) -> Option<std::sync::Arc<rtemis_r8::rules::CompiledRule>>,
    scope: &[FieldDef],
    held: SEXP,
    docs: &Snapshot,
) -> Vec<ValueError> {
    let view = RView::Draft(held, "", None);
    let mut list = ErrorList::default();
    for (ri, r) in rules.iter().enumerate() {
        let Some(rule) = compiled(ri, r) else {
            list.push(ValueError::rule_invalid(ri, String::new()));
            continue;
        };
        let found = rule.check_access(view, scope, docs);
        match found {
            Ok(rtemis_r8::rules::Outcome::Holds) => {}
            Ok(rtemis_r8::rules::Outcome::Violated { paths, total }) => {
                list.push_violations((r, ri), paths, total, "", |p| {
                    rule.diagnose_access(view, scope, docs, p)
                });
            }
            Err(e) => {
                let d =
                    rtemis_r8::validate::diagnosis(r, rule.diagnose_access(view, scope, docs, &[]));
                list.push(ValueError::rule_error(
                    r.id.clone(),
                    ri,
                    String::new(),
                    e,
                    Some(d),
                ));
            }
        }
    }
    list.into_errors()
}

/// Validates a result that the test did not pass.
///
/// @param key The method's key, a symbol.
/// @param tuple Character: The text of the key of the impl that returned it.
/// @param value The result.
/// @return `NULL` when the result is in its stored form; a list of the
///   result in its stored form; or the problems, of class `r8_problems`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_check_result(key: Robj, tuple: crate::utf8::Utf8, value: Robj) -> Result<Robj> {
    crate::interrupt::interruptible(unsafe { value.get() }, || {
        let tuple: &str = &tuple;
        let sig = signature(unsafe { key.get() }).ok_or_else(no_signature)?;
        let own = sig.narrowed.iter().find(|(k, _, _)| &**k == tuple);
        let (ty, test) = match (own, &sig.returned) {
            (Some((_, t, test)), _) | (None, Returned::Type(t, test)) => (t, test),
            _ => return Ok(().into()),
        };
        let x = unsafe { value.get() };
        if test.passes_admitted(x) {
            return Ok(().into());
        }
        let docs = crate::declare::registry().snapshot();
        let checked = check_value(x, ty, &docs, None);
        if !checked.errors.is_empty() {
            return problems(&checked.errors);
        }
        test.admit(x);
        let out = match normalize(x, ty, &*docs)? {
            Some(r) => List::from_values([r]).into(),
            None => ().into(),
        };
        crate::conversion::note(
            Subject::return_value(key_label(unsafe { key.get() })),
            checked.changes,
        );
        Ok(out)
    })
}

/// The formal of a constant default of a parameter, which its declaration
/// has checked: its stored form, and the missing value of an option of a
/// scalar type, R's `NA` of any type included, as R writes it in a
/// signature, such as `NA_real_` or `as.Date(NA)` (`missing_formal()`).
/// spec: R8/class-system#parameters
///
/// @param x The default.
/// @param type The parameter's type, a field type or an R8 type object.
/// @return The formal's default.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_default_formal(x: Robj, r#type: Robj) -> Result<Robj> {
    let ty = crate::fieldtype::field_type(unsafe { r#type.get() })
        .map_err(|e| Error::Other(e.to_string()))?;
    if let FieldType::Option { inner } = &ty
        && inner.is_scalar()
        && crate::rview::missing_one(unsafe { x.get() }, inner)
    {
        return Ok(crate::construct::missing_formal(inner));
    }
    let docs = crate::declare::registry().snapshot();
    Ok(normalize(unsafe { x.get() }, &ty, &*docs)?.unwrap_or(x))
}

/// Checks the argument `x` that holds one value against its declared type, as
/// a typed function's parameter is checked: the type of a key of R8's
/// functions (`rtemis_r8::arguments::field_type()`), or a field type. The
/// problems carry the suggestions of the site, which the core decides
/// (`rtemis_r8::diagnostic::problems::argument_suggestions()`).
///
/// @param x The argument.
/// @param arg Character: The argument's name, or the option's, such as
///   `"r8.math"`.
/// @param key Character or `r8_field_type`: The key of its type, such as
///   `"flag"`, or the type.
/// @param facts Optional list: The facts of the suggestions of the site: `of`,
///   the table's name in the call, for the key `"column_names"`.
/// @return The value in its stored form, or the problems, of class
///   `r8_problems`, whose problems hold the suggestions of the site.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_argument_value(x: Robj, arg: &str, key: Robj, facts: Robj) -> Result<Robj> {
    let ks = unsafe { key.get() };
    let (k, ty) = if sexptype(ks) == SEXPTYPE::STRSXP {
        let k = string_elt(ks, 0).unwrap_or_default().into_owned();
        let ty = rtemis_r8::arguments::field_type(&k)
            .ok_or_else(|| Error::Other(format!("no type of argument `{k}`")))?;
        (k, ty)
    } else {
        let ty = crate::fieldtype::field_type(ks).map_err(|e| Error::Other(e.to_string()))?;
        (String::new(), ty)
    };
    let docs = crate::declare::registry().snapshot();
    let xs = unsafe { x.get() };
    let errors = errors_of(xs, &ty, &docs, Some(arg));
    if !errors.is_empty() {
        let of = crate::rview::list_member(unsafe { facts.get() }, "of")
            .and_then(first_string)
            .map(|s| s.into_owned());
        let found = argument_suggestions(&k, arg, &ty, &given_argument(xs), of.as_deref());
        return problems_with(&errors, found);
    }
    Ok(normalize(xs, &ty, &*docs)?.unwrap_or(x))
}

/// The refusal of the argument `arg` of a body in Rust, whose value `x` the
/// type of the key `key` (`rtemis_r8::arguments::field_type()`) does not take:
/// the problems, of class `r8_problems`, with the suggestions of the site
/// (`rtemis_r8::diagnostic::problems::argument_suggestions()`, with `of` the
/// table's name in the call) and
/// `argument`, the argument's name, from which R's `table_result()` raises
/// `value_problems_argument`. `None` where the type takes `x`.
pub(crate) fn argument_refusal(
    x: SEXP,
    arg: &str,
    key: &str,
    of: Option<&str>,
) -> Result<Option<Robj>> {
    let ty = rtemis_r8::arguments::field_type(key)
        .ok_or_else(|| Error::Other(format!("no type of argument `{key}`")))?;
    let docs = crate::declare::registry().snapshot();
    let errors = errors_of(x, &ty, &docs, Some(arg));
    if errors.is_empty() {
        return Ok(None);
    }
    let found = argument_suggestions(key, arg, &ty, &given_argument(x), of);
    let errors = crate::caller::problems(&errors);
    let held = crate::value_errors::value_errors_with(&errors, found);
    let mut r: Robj = list!(errors = held, argument = arg).into();
    r.set_class(["r8_problems"])?;
    Ok(Some(r))
}

/// The suggestions of the parameters that name the columns of another
/// (`columns_of`) and received positions: each parameter with the names of
/// the columns at those positions ([`positions_suggestion()`]).
fn columns_suggestions(sig: &Signature, list: SEXP) -> Vec<SiteSuggestion> {
    let mut out = Vec::new();
    for slot in &sig.slots {
        let Some(t) = slot.columns_of else { continue };
        let (x, table) = unsafe {
            (
                VECTOR_ELT(list, slot.at as isize),
                VECTOR_ELT(list, t as isize),
            )
        };
        out.extend(positions_suggestion(&slot.name, x, table));
    }
    out
}

/// The suggestions of a call of the typed function of the key `key` whose
/// arguments `errors` refuses, among the forced parameters `list` of the
/// signature `sig`, which the core decides from the function's qualified
/// name and whether `by` received a `calc()` value
/// ([`rtemis_r8::diagnostic::problems::call_suggestions()`]).
fn call_suggestions(
    key: SEXP,
    sig: &Signature,
    list: SEXP,
    errors: &[ValueError],
) -> Vec<SiteSuggestion> {
    let name = unsafe { CStr::from_ptr(R_CHAR(PRINTNAME(key))) }.to_string_lossy();
    let Ok(function) = QualifiedName::parse(&name) else {
        return Vec::new();
    };
    let by_calc = (sig.slots.iter().find(|s| &*s.name == "by")).is_some_and(|s| {
        crate::rview::inherits(unsafe { VECTOR_ELT(list, s.at as isize) }, "r8_calc")
    });
    rtemis_r8::diagnostic::problems::call_suggestions(&function, errors, by_calc)
}

/// The suggestion for the parameter `name`, whose strings name the columns of
/// the table `table` (`columns_of`), where it received the positions `x`,
/// which the core decides ([`rtemis_r8::diagnostic::problems::columns_at()`])
/// over the names of `table`; `None` where `x` holds no positions.
pub(crate) fn positions_suggestion(name: &str, x: SEXP, table: SEXP) -> Option<SiteSuggestion> {
    let positions = given_argument(x).positions?;
    let names = attr(table, sym_names());
    if sexptype(names) != SEXPTYPE::STRSXP {
        return None;
    }
    let name_at = |p: usize| {
        (p <= xlen(names))
            .then(|| string_elt(names, p - 1))
            .flatten()
            .map(|c| c.into_owned())
    };
    rtemis_r8::diagnostic::problems::columns_at(name, &positions, &name_at)
}

/// The facts of the argument `x` that the suggestions of its site read: a
/// logical of one element, and the elements of a vector of numbers without
/// a class, read element by element, which serves an ALTREP vector such as
/// `1:2`.
fn given_argument(x: SEXP) -> GivenArgument {
    use extendr_ffi::{INTEGER_ELT, REAL_ELT};
    let n = xlen(x);
    let flag = (sexptype(x) == SEXPTYPE::LGLSXP && n == 1)
        .then(|| unsafe { *extendr_ffi::LOGICAL(x) })
        .and_then(|b| (b != i32::MIN).then_some(b != 0));
    let plain = unsafe { extendr_ffi::Rf_isObject(x) } == extendr_ffi::Rboolean::FALSE;
    let numbers = plain && matches!(sexptype(x), SEXPTYPE::INTSXP | SEXPTYPE::REALSXP);
    let elements: Option<Vec<CallExpr>> = (numbers && n <= GivenArgument::MOST_POSITIONS)
        .then(|| {
            (0..n)
                .map(|k| match sexptype(x) {
                    SEXPTYPE::INTSXP => match unsafe { INTEGER_ELT(x, k as isize) } {
                        i32::MIN => None,
                        i => Some(CallExpr::Integer(i64::from(i))),
                    },
                    _ => match unsafe { REAL_ELT(x, k as isize) } {
                        v if crate::rview::is_na_real(v) => None,
                        v => Some(CallExpr::Double(v)),
                    },
                })
                .collect()
        })
        .flatten();
    let positions = elements.map(|mut e| {
        if e.len() == 1 {
            e.remove(0)
        } else {
            CallExpr::Vector(e)
        }
    });
    GivenArgument {
        flag,
        numbers,
        positions,
    }
}

/// Checks the arguments `values` of the function `fun` against the rules
/// that it declares over its arguments (`rtemis_r8::arguments::rules()`). The
/// problems carry the suggestions of the rules that the arguments break: for
/// `rownames_both` of `R8::to_raven`, the call that keeps the row names in the
/// column `rownames_to`.
///
/// @param fun Character: The function's qualified name, such as
///   `"R8::to_raven"`.
/// @param values List: The arguments that the rules read, by name.
/// @return `NULL` where every rule holds, or the problems, of class
///   `r8_problems`, whose problems hold the suggestions of the site.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_argument_rules(fun: &str, values: List) -> Result<Robj> {
    let r = rtemis_r8::arguments::rules(fun).map_err(|e| Error::Other(e.to_string()))?;
    let docs = crate::declare::registry().snapshot();
    let values: Robj = values.into();
    let vs = unsafe { values.get() };
    let errors = argument_problems(r, vs, &docs);
    if errors.is_empty() {
        return Ok(().into());
    }
    let rownames_to =
        crate::rview::list_member(vs, "rownames_to").and_then(crate::rview::first_string);
    let found = rule_suggestions(fun, &errors, rownames_to.as_deref());
    problems_with(&errors, found)
}

/// The notation of a field type (`rtemis_r8::ir::notation`).
///
/// @param type List: The field type in its IR form.
/// @return Character.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_type_notation(r#type: Robj) -> Result<String> {
    let ty: FieldType = crate::irde::from_r(unsafe { r#type.get() })
        .map_err(|e| Error::Other(format!("the type does not read: {e}")))?;
    Ok(rtemis_r8::ir::notation::notation(
        &ty,
        &rtemis_r8::problem::RSyntax,
    ))
}

/// A notation as the console shows it, without the backticks of its names.
fn plain_notation(t: &FieldType) -> String {
    rtemis_r8::ir::notation::notation(t, &rtemis_r8::problem::RSyntax).replace('`', "")
}

/// The element type of the `type_vec()` form that declares the dispatched
/// position on the S3 class `class` of R that a field type states, as
/// `rtemis_r8::ir::dispatch::base_position()` keys it: `type_date()` for
/// `Date`, `type_factor_open()` for `factor`, `type_posixct_open()` for
/// `POSIXct`, and `type_civil_datetime()` for `r8_civil_datetime`; `None` for
/// any other class.
fn classed_element(class: &str) -> Option<FieldType> {
    Some(match class {
        "factor" => FieldType::FactorOpen {
            ordered: false,
            missing: false,
        },
        "Date" => FieldType::Date,
        "POSIXct" => FieldType::PosixctOpen {
            round_to_microsecond: false,
        },
        "r8_civil_datetime" => FieldType::CivilDatetime,
        _ => return None,
    })
}

/// The text of a dispatched position in a list of methods, `key` as
/// `TypeRef`'s `to_string()` writes it: for the S3 class of a field type, the
/// notation of the `type_vec()` form that declares it, `vector of date` for a
/// method written `type_vec(type_date())` and keyed `Date`, as a method
/// written `type_vec(type_double())` reads `vector of double`; the key
/// otherwise.
/// spec: R8/class-system#host-classes
fn position_text(key: &str) -> String {
    classed_element(key).map_or_else(
        || key.to_string(),
        |element| {
            plain_notation(&FieldType::Vec {
                element: Box::new(element),
                min_length: None,
                max_length: None,
                unique: false,
            })
        },
    )
}

/// The text of the dispatched position `p` in a list of methods: a class of R
/// without a package as `position_text()` writes its key, and any other
/// position as its key.
fn position_ref_text(p: &TypeRef) -> String {
    match p {
        TypeRef::HostClass {
            host,
            package,
            class,
            ..
        } if host == "r" && package.is_empty() => position_text(class),
        p => p.to_string(),
    }
}

/// The signature of the parameters `params`, as `name` calls them, with the
/// defaults as R writes them, `defaults` by name (`NA` without one), and the
/// return type `returns`; `dispatched` holds the positions of the dispatched
/// parameters. The parameters are in the order of R's formals: after the
/// first `positional`, where the declaration gives the count, `...` marks the
/// parameters that take an argument by its full name alone.
/// spec: R8/class-system#keyword-only-parameters
fn callable_signature(
    name: &str,
    params: &[rtemis_r8::ir::ParamDef],
    positional: Option<usize>,
    dispatched: &[usize],
    returns: Option<&rtemis_r8::ir::ReturnType>,
    defaults: &HashMap<String, String>,
) -> rtemis_r8::callable::Signature {
    use rtemis_r8::callable::{Param, Signature};
    use rtemis_r8::ir::{ParamDef, ReturnType};
    // Each parameter by its position in `params`, and `None` for the `...`
    // of the boundary.
    let named: Vec<usize> = (0..params.len())
        .filter(|&i| params[i].name() != "...")
        .collect();
    let order: Vec<Option<usize>> = match positional {
        Some(k) if k <= named.len() => named[..k]
            .iter()
            .map(|&i| Some(i))
            .chain(std::iter::once(None))
            .chain(named[k..].iter().map(|&i| Some(i)))
            .collect(),
        _ => (0..params.len()).map(Some).collect(),
    };
    let out: Vec<Param> = order
        .into_iter()
        .map(|at| {
            let Some(i) = at else {
                return Param {
                    name: "...".to_string(),
                    ..Param::default()
                };
            };
            let p = &params[i];
            let (ty, description, columns_of) = match p {
                ParamDef::Full(f) => (
                    f.ty.as_ref().map(plain_notation),
                    f.description.to_string(),
                    f.columns_of.as_deref().map(String::from),
                ),
                ParamDef::Name(_) => (None, String::new(), None),
            };
            Param {
                name: p.name().to_string(),
                dispatched: dispatched.contains(&i),
                ty,
                default: defaults.get(p.name()).cloned(),
                description,
                columns_of,
            }
        })
        .collect();
    let first = dispatched
        .first()
        .and_then(|&i| params.get(i))
        .map_or("x", |p| p.name());
    Signature {
        name: name.to_string(),
        params: out,
        returns: returns.map(|r| match r {
            ReturnType::Type(t) => plain_notation(t),
            ReturnType::SelfType(_) => format!("the type of {first}"),
        }),
    }
}

/// The defaults of a function's formals as R writes them, by name; `NA` for a
/// parameter without one.
fn defaults_of(defaults: &Robj) -> HashMap<String, String> {
    let d = unsafe { defaults.get() };
    let names = attr(d, sym_names());
    (0..xlen(d))
        .filter_map(|i| {
            let n = string_elt(names, i)?;
            string_elt(d, i).map(|v| (n.into_owned(), v.into_owned()))
        })
        .collect()
}

/// The generic of the method `method` of the trait `t`, whose qualified name is
/// `q`: its name as R writes it in a header, `r8map` for `R8::map`, and its
/// signature, with the defaults `defaults` by name; `None` for a method that the
/// trait lacks.
fn generic_signature(
    q: &QualifiedName,
    t: &rtemis_r8::ir::TraitDef,
    method: &str,
    defaults: &HashMap<String, String>,
) -> Option<(String, rtemis_r8::callable::Signature)> {
    let m = t.methods.iter().find(|m| m.name.as_str() == method)?;
    // The call as R names a generic of R8: `r8map` for `R8::map`.
    let host_method = if t.generic {
        rtemis_r8::problem::r::r_function(&format!("{}::{method}", q.namespace))
    } else {
        method.to_string()
    };
    let name = if t.generic {
        format!("{}::{host_method}", q.namespace)
    } else {
        format!("{q}@{method}")
    };
    Some((name, method_signature(&host_method, m, defaults)))
}

/// The signature of the method `m` of a trait, as `name` calls it, with the
/// defaults `defaults` by name.
fn method_signature(
    name: &str,
    m: &rtemis_r8::ir::MethodDef,
    defaults: &HashMap<String, String>,
) -> rtemis_r8::callable::Signature {
    callable_signature(
        name,
        &m.params,
        m.positional,
        &m.dispatch_positions(),
        m.return_type.as_ref(),
        defaults,
    )
}

/// The name of the typed function `q` as R writes it in a header, `R8::r8select` for `R8::select`.
fn function_name(q: &QualifiedName) -> String {
    let call = rtemis_r8::problem::r::r_function(&q.to_string());
    format!("{}::{call}", q.namespace)
}

/// The signature of the registered function `f` of the qualified name `q`,
/// as R names the function, with the defaults `defaults` by name.
fn function_signature(
    q: &QualifiedName,
    f: &rtemis_r8::ir::FunctionDef,
    defaults: &HashMap<String, String>,
) -> rtemis_r8::callable::Signature {
    callable_signature(
        &rtemis_r8::problem::r::r_function(&q.to_string()),
        &f.params,
        f.positional,
        &[],
        f.return_type.as_ref(),
        defaults,
    )
}

/// The one-line text of the generic of the method `method` of the trait
/// `trait_name` (`rtemis_r8::layout::declaration_line::callable_line()`);
/// `None` where the registry lacks it. spec: R8/class-system#one-line-text
pub(crate) fn generic_line(trait_name: &str, method: &str, width: usize) -> Option<String> {
    let q = QualifiedName::parse(trait_name).ok()?;
    let docs = crate::declare::registry().snapshot();
    let (name, sig) = generic_signature(&q, docs.trait_of(&q)?, method, &HashMap::new())?;
    Some(callable_line("generic", &name, None, &sig, width))
}

/// The one-line text of the typed function `qname`, as [`generic_line()`].
pub(crate) fn function_line(qname: &str, width: usize) -> Option<String> {
    let q = QualifiedName::parse(qname).ok()?;
    let docs = crate::declare::registry().snapshot();
    let f = docs.function_of(&q)?;
    let sig = function_signature(&q, f, &HashMap::new());
    let name = function_name(&q);
    Some(callable_line(
        "function",
        &name,
        Some(f.version),
        &sig,
        width,
    ))
}

/// The one-line text of the trait `trait_name`, as [`generic_line()`].
pub(crate) fn trait_line(trait_name: &str, width: usize) -> Option<String> {
    let q = QualifiedName::parse(trait_name).ok()?;
    let docs = crate::declare::registry().snapshot();
    let methods: Vec<_> = (docs.trait_of(&q)?.methods.iter())
        .map(|m| method_signature(m.name.as_str(), m, &HashMap::new()))
        .collect();
    Some(rtemis_r8::layout::declaration_line::trait_line(
        trait_name, &methods, width,
    ))
}

/// The text of a generic (`rtemis_r8::callable::generic_text()`): its
/// signature from its trait's method, and its methods from the trait's impls.
///
/// @param trait_name Character: The trait's qualified name.
/// @param method Character: The method, as R calls it.
/// @param defaults Character: The defaults of the generic's formals as R
///   writes them, by name, `NA` without one.
/// @param width Integer: The width of the console.
/// @return List: The parts of an `r8_text`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_generic_text(
    trait_name: crate::utf8::Utf8,
    method: crate::utf8::Utf8,
    defaults: Robj,
    width: i32,
) -> Result<List> {
    let method: &str = &method;
    let q = QualifiedName::parse(&trait_name).map_err(|e| Error::Other(e.to_string()))?;
    let docs = crate::declare::registry().snapshot();
    let t = docs
        .trait_of(&q)
        .ok_or_else(|| Error::Other(format!("`{q}` is not a registered trait")))?;
    let (name, sig) = generic_signature(&q, t, method, &defaults_of(&defaults))
        .ok_or_else(|| Error::Other(format!("`{q}` has no method `{method}`")))?;
    let arity = t.dispatch_arity();
    let methods: Vec<rtemis_r8::callable::Method> =
        rtemis_r8::ir::dispatch::impls_by_namespace(&docs, &q)
            .into_iter()
            .map(|(_, imp)| rtemis_r8::callable::Method {
                tuple: rtemis_r8::ir::dispatch::positions(imp, arity)
                    .into_iter()
                    .map(position_ref_text)
                    .collect(),
                returns: imp
                    .methods
                    .iter()
                    .find(|i| i.name().as_str() == method)
                    .and_then(|i| i.return_type())
                    .map(plain_notation),
            })
            .collect();
    let text = rtemis_r8::callable::generic_text(&name, &sig, &methods, width.max(20) as usize);
    Ok(crate::text::text_to_r(&text))
}

/// The text of a typed function (`rtemis_r8::callable::function_text()`).
///
/// @param qname Character: The function's qualified name.
/// @param defaults Character: As `r8_generic_text()` takes them.
/// @param rust Character or `NULL`: The package that holds its body in Rust.
/// @param width Integer: The width of the console.
/// @return List: The parts of an `r8_text`; for a function that is not
///   registered, its header and the names of its formals.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_function_text(
    qname: crate::utf8::Utf8,
    defaults: Robj,
    rust: Robj,
    width: i32,
) -> Result<Robj> {
    let q = QualifiedName::parse(&qname).map_err(|e| Error::Other(e.to_string()))?;
    let docs = crate::declare::registry().snapshot();
    let d = defaults_of(&defaults);
    let texts = |rules: &[RuleDef]| -> Vec<(Option<String>, String)> {
        let text = |r| rtemis_r8::report::rule_text(r, &rtemis_r8::problem::RSyntax);
        (rules.iter())
            .map(|r| (r.id.as_ref().map(|i| i.to_string()), text(r)))
            .collect()
    };
    let (sig, rules, ensures) = match docs.function_of(&q) {
        Some(f) => (
            function_signature(&q, f, &d),
            texts(&f.rules),
            texts(&f.ensures),
        ),
        None => {
            let names = attr(unsafe { defaults.get() }, sym_names());
            let params: Vec<rtemis_r8::ir::ParamDef> = (0..xlen(names))
                .filter_map(|i| string_elt(names, i))
                .map(|n| rtemis_r8::ir::ParamDef::Name(n.into_owned()))
                .collect();
            (
                callable_signature(q.name.as_str(), &params, None, &[], None, &d),
                Vec::new(),
                Vec::new(),
            )
        }
    };
    let r = unsafe { rust.get() };
    let body = (sexptype(r) == SEXPTYPE::STRSXP && xlen(r) == 1)
        .then(|| string_elt(r, 0).map(|s| s.into_owned()))
        .flatten();
    let version = docs.function_of(&q).map(|f| f.version);
    let text = rtemis_r8::callable::function_text(
        &function_name(&q),
        version,
        &sig,
        &rules,
        &ensures,
        body.as_deref(),
        usize::try_from(width).unwrap_or(80).max(20),
    );
    Ok(crate::text::text_to_r(&text).into())
}

/// The text of a trait (`rtemis_r8::callable::trait_text()`).
///
/// @param trait_name Character: The trait's qualified name.
/// @param defaults List: For each method, by name, its defaults as
///   `r8_generic_text()` takes them.
/// @param width Integer: The width of the console.
/// @return List: The parts of an `r8_text`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_trait_text(trait_name: crate::utf8::Utf8, defaults: List, width: i32) -> Result<List> {
    let q = QualifiedName::parse(&trait_name).map_err(|e| Error::Other(e.to_string()))?;
    let docs = crate::declare::registry().snapshot();
    let t = docs
        .trait_of(&q)
        .ok_or_else(|| Error::Other(format!("`{q}` is not a registered trait")))?;
    let by_method: HashMap<String, Robj> =
        defaults.iter().map(|(n, v)| (n.to_string(), v)).collect();
    let methods: Vec<rtemis_r8::callable::Signature> = t
        .methods
        .iter()
        .map(|m| {
            let d = by_method
                .get(m.name.as_str())
                .map(defaults_of)
                .unwrap_or_default();
            method_signature(m.name.as_str(), m, &d)
        })
        .collect();
    Ok(crate::text::text_to_r(&rtemis_r8::callable::trait_text(
        &q.to_string(),
        &methods,
        usize::try_from(width).unwrap_or(80).max(20),
    )))
}

/// The text of a converter (`rtemis_r8::callable::converter_text()`): the
/// sources of the impls of `R8::From` that convert to its type, each as
/// `position_text()` writes it.
///
/// @param target Character: The qualified name of the type it converts to.
/// @param table Logical: The type is a table, to which any tabular object
///   converts.
/// @return List: The parts of an `r8_text`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_converter_text(target: crate::utf8::Utf8, table: bool) -> Result<List> {
    let target: &str = &target;
    let mut sources: Vec<String> = crate::declare::from_sources(target)?
        .iter()
        .map(|source| match source {
            TypeRef::HostClass { class, .. } => position_text(class),
            other => position_text(&other.to_string()),
        })
        .collect();
    if table {
        sources.push(TABULAR.to_string());
    }
    let text = rtemis_r8::callable::converter_text(target, &sources);
    Ok(crate::text::text_to_r(&text))
}

extendr_module! {
    mod signature;
    fn r8_type_notation;
    fn r8_generic_text;
    fn r8_function_text;
    fn r8_trait_text;
    fn r8_converter_text;
    fn r8_check_args;
    fn r8_argument_missing;
    fn r8_check_result;
    fn r8_default_formal;
    fn r8_argument_value;
    fn r8_argument_rules;
}

#[cfg(test)]
mod tests {
    use super::{FieldType, classed_element, position_text};

    /// Each classed kind's `type_vec()` form names the position whose key
    /// `classed_element()` reads, and every S3 class of a field type of R's
    /// table in the core has its element; a list of methods writes the
    /// position as that form's notation.
    #[test]
    fn a_classed_position_reads_as_the_type_vec_form_that_declares_it() {
        use rtemis_r8::ir::dispatch::{FIELD_TYPE_CLASSES, base_position};
        for class in FIELD_TYPE_CLASSES.iter().filter(|c| c.host == "r") {
            let Some(element) = classed_element(class.class) else {
                continue;
            };
            let declared = FieldType::Vec {
                element: Box::new(element),
                min_length: None,
                max_length: None,
                unique: false,
            };
            assert_eq!(
                base_position(&declared).map(|p| p.to_string()),
                Ok(class.class.to_string())
            );
        }
        for class in ["factor", "Date", "POSIXct", "r8_civil_datetime"] {
            assert!(classed_element(class).is_some(), "{class}");
        }
        assert_eq!(position_text("Date"), "vector of date");
        assert_eq!(position_text("factor"), "vector of factor of any levels");
        assert_eq!(position_text("POSIXct"), "vector of date-time in any zone");
        assert_eq!(
            position_text("r8_civil_datetime"),
            "vector of civil date-time"
        );
        assert_eq!(position_text("vector of double"), "vector of double");
        assert_eq!(position_text("data.frame"), "data.frame");
    }
}

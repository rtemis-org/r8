//! The value-access trait over R objects, read in place.
//!
//! [`RView`] implements `rtemis_r8::access::Access` for R objects: it reads
//! numbers, strings, and attributes through R's C API without copying, so
//! validating a vector of 10^6 doubles is one loop over R's own array. Form
//! problems carry the codes of their conditions (`type_mismatch`,
//! `scalar_length`, `not_semi_structured`, `unknown_attributes`, and the others), as
//! every host's do; the validator in `rtemis-r8` checks the declared
//! constraints.
//!
//! A handle holds a raw `SEXP`, which is valid while the `.Call` that
//! received it runs: the arguments of a `.Call` are protected for its
//! duration, and every object a handle reaches is reachable from them.

use std::borrow::Cow;
use std::ffi::CStr;
use std::sync::atomic::{AtomicPtr, AtomicUsize, Ordering};

use crate::construct::mkchar;
use std::sync::Arc;

use extendr_api::SEXP;
use extendr_ffi::{
    DATAPTR_OR_NULL, INTEGER, INTEGER_ELT, INTEGER_GET_REGION, LENGTH, LOGICAL_ELT,
    LOGICAL_GET_REGION, R_CHAR, R_NaString, R_NilValue, R_compute_identical, R_xlen_t,
    RAW_GET_REGION, REAL_ELT, REAL_GET_REGION, Rf_allocVector, Rf_getAttrib, Rf_install,
    Rf_mkCharLenCE, Rf_protect, Rf_unprotect, SET_STRING_ELT, SEXPTYPE, STRING_ELT, TYPEOF,
    VECTOR_ELT, XLENGTH, cetype_t,
};
use rtemis_r8::access::{
    Access, Codes, ColumnsByName, Dense, Dimnames, Factor, Form, Indices, Names, Read, SemiNode,
    Sparse, Table, Unnamed,
};
use rtemis_r8::ir::{EnumDef, FieldDef, FieldType};
use rtemis_r8::metadata::{ColumnKind, TableMetadata};
use rtemis_r8::name::QualifiedName;
use rtemis_r8::name_index::{found_cached, found_in_order, found_interned};
use rtemis_r8::problem::{Problem, RSyntax, ValueForm, ValueKind, ValueRelation};
use rtemis_r8::record::FileValue;
use rtemis_r8::rules::{Shown, TypeLookup};
use rtemis_r8::semi_structured::VectorItems;
use rtemis_r8::table::host_form::Refused;
pub(crate) use rtemis_r8::table::join::MAX_ROWS;
use rtemis_r8::value::{OwnedDirectory, OwnedFile};

// ------------------------------------------------------------- attributes

static ATTRIB_COUNT: AtomicPtr<()> = AtomicPtr::new(std::ptr::null_mut());
static ATTRIB_RAW: AtomicPtr<()> = AtomicPtr::new(std::ptr::null_mut());
static PAYLOAD: AtomicPtr<()> = AtomicPtr::new(std::ptr::null_mut());

/// Receives the functions of `attrib.c` from `R_init_R8()`.
///
/// # Safety
///
/// `count`, `raw`, and `payload` are `r8_attrib_count()`, `r8_attrib_raw()`,
/// and `r8_payload()`.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn r8_set_attrib_functions(count: *mut (), raw: *mut (), payload: *mut ()) {
    ATTRIB_COUNT.store(count, Ordering::Release);
    ATTRIB_RAW.store(raw, Ordering::Release);
    PAYLOAD.store(payload, Ordering::Release);
}

/// The vector to read `x`'s elements from in bulk, by its data pointer or by
/// region: `x`, or the vector a base ALTREP wrapper holds (`r8_payload()`).
/// `None` for an ALTREP vector on R before 4.6.0, which is read by element.
pub(crate) fn payload(x: SEXP) -> Option<SEXP> {
    let f = PAYLOAD.load(Ordering::Acquire);
    assert!(!f.is_null(), "R8 is loaded through R_init_R8()");
    let f: unsafe extern "C" fn(SEXP) -> SEXP = unsafe { std::mem::transmute(f) };
    let p = unsafe { f(x) };
    (!is_null(p)).then_some(p)
}

/// The number of attributes of `x`.
pub(crate) fn attrib_count(x: SEXP) -> usize {
    let f = ATTRIB_COUNT.load(Ordering::Acquire);
    assert!(!f.is_null(), "R8 is loaded through R_init_R8()");
    let f: unsafe extern "C" fn(SEXP) -> R_xlen_t = unsafe { std::mem::transmute(f) };
    unsafe { f(x) as usize }
}

/// The attribute `name` of `x` as stored, without the expansion of compact
/// row names that `Rf_getAttrib()` applies.
pub(crate) fn attrib_raw(x: SEXP, name: SEXP) -> SEXP {
    let f = ATTRIB_RAW.load(Ordering::Acquire);
    assert!(!f.is_null(), "R8 is loaded through R_init_R8()");
    let f: unsafe extern "C" fn(SEXP, SEXP) -> SEXP = unsafe { std::mem::transmute(f) };
    unsafe { f(x, name) }
}

/// An installed symbol, looked up once.
macro_rules! symbol {
    ($name:literal) => {{
        static S: AtomicUsize = AtomicUsize::new(0);
        let mut s = S.load(Ordering::Relaxed);
        if s == 0 {
            let c: &CStr = $name;
            s = unsafe { Rf_install(c.as_ptr()) } as usize;
            S.store(s, Ordering::Relaxed);
        }
        s as SEXP
    }};
}

pub(crate) fn sym_names() -> SEXP {
    symbol!(c"names")
}
pub(crate) fn sym_class() -> SEXP {
    symbol!(c"class")
}
/// The value of the R option `tag`, a symbol, or `NULL`.
pub(crate) fn option(tag: SEXP) -> SEXP {
    #[allow(improper_ctypes)]
    unsafe extern "C" {
        fn Rf_GetOption1(tag: SEXP) -> SEXP;
    }
    unsafe { Rf_GetOption1(tag) }
}
/// `() -> bool`: whether `options(r8.show_values = FALSE)` hides the content of
/// every value that a problem of a value found from its message and record. Any other value of
/// the option shows them, as R's `isFALSE()` reads it.
pub(crate) fn hides_values() -> bool {
    let x = option(symbol!(c"r8.show_values"));
    sexptype(x) == SEXPTYPE::LGLSXP && xlen(x) == 1 && unsafe { LOGICAL_ELT(x, 0) } == 0
}

/// `() -> ValuesHidden`: R's syntax for the refusal of a table, which writes the
/// kind of a cell in place of the cell under `options(r8.show_values = FALSE)`.
pub(crate) fn refusal_syntax() -> rtemis_r8::problem::ValuesHidden<'static> {
    rtemis_r8::problem::ValuesHidden {
        syntax: &rtemis_r8::problem::RSyntax,
        hidden: hides_values(),
    }
}
pub(crate) fn sym_r8_n_threads() -> SEXP {
    symbol!(c"r8.n_threads")
}
pub(crate) fn sym_r8_math() -> SEXP {
    symbol!(c"r8.math")
}
pub(crate) fn sym_r8_string_writes() -> SEXP {
    symbol!(c"r8.string_writes")
}
pub(crate) fn sym_r_version() -> SEXP {
    symbol!(c"R.version")
}
pub(crate) fn sym_r8_name() -> SEXP {
    symbol!(c"r8_name")
}
/// The attribute of a file or of a directory that holds its record
/// (`crate::file_value`).
pub(crate) fn sym_r8_record() -> SEXP {
    symbol!(c"r8_record")
}
pub(crate) fn sym_r8_storage() -> SEXP {
    symbol!(c"r8_storage")
}
pub(crate) fn sym_r8_function() -> SEXP {
    symbol!(c"r8_function")
}
pub(crate) fn sym_r8_digest() -> SEXP {
    symbol!(c"r8_digest")
}
pub(crate) fn sym_r8_trait() -> SEXP {
    symbol!(c"r8_trait")
}
pub(crate) fn sym_r8_method() -> SEXP {
    symbol!(c"r8_method")
}
pub(crate) fn sym_r8_workflow() -> SEXP {
    symbol!(c"r8_workflow")
}
pub(crate) fn sym_r8_enum() -> SEXP {
    symbol!(c"r8_enum")
}
pub(crate) fn sym_r8_variant() -> SEXP {
    symbol!(c"r8_variant")
}
pub(crate) fn sym_dim() -> SEXP {
    symbol!(c"dim")
}
pub(crate) fn sym_dimnames() -> SEXP {
    symbol!(c"dimnames")
}
pub(crate) fn sym_levels() -> SEXP {
    symbol!(c"levels")
}
pub(crate) fn sym_tzone() -> SEXP {
    symbol!(c"tzone")
}
pub(crate) fn sym_row_names() -> SEXP {
    symbol!(c"row.names")
}
fn sym_dim_cap() -> SEXP {
    symbol!(c"Dim")
}
fn sym_dimnames_cap() -> SEXP {
    symbol!(c"Dimnames")
}
fn sym_p() -> SEXP {
    symbol!(c"p")
}
fn sym_i() -> SEXP {
    symbol!(c"i")
}
fn sym_x() -> SEXP {
    symbol!(c"x")
}

pub(crate) fn nil() -> SEXP {
    unsafe { R_NilValue }
}

/// The element `name` of a named list, or `NULL` where `x` is no list or has
/// no element of that name. It reads the names, where `Robj::dollar()` parses
/// and evaluates a call of R's `$` at each use.
pub(crate) fn element(x: &extendr_api::Robj, name: &str) -> extendr_api::Robj {
    use extendr_api::GetSexp;
    match list_member(unsafe { x.get() }, name) {
        Some(v) => unsafe { extendr_api::Robj::from_sexp(v) },
        None => extendr_api::Robj::from(()),
    }
}

pub(crate) fn is_null(x: SEXP) -> bool {
    x == nil()
}

pub(crate) fn attr(x: SEXP, name: SEXP) -> SEXP {
    unsafe { Rf_getAttrib(x, name) }
}

pub(crate) fn sexptype(x: SEXP) -> SEXPTYPE {
    unsafe { TYPEOF(x) }
}

/// The length of a vector, 0 for `NULL`, and 1 for an object that is not a
/// vector, such as a symbol, a function, or an environment, for which
/// `XLENGTH()` raises an R error, a jump through the Rust frames that called
/// it.
pub(crate) fn xlen(x: SEXP) -> usize {
    match sexptype(x) {
        SEXPTYPE::NILSXP => 0,
        SEXPTYPE::LGLSXP
        | SEXPTYPE::INTSXP
        | SEXPTYPE::REALSXP
        | SEXPTYPE::CPLXSXP
        | SEXPTYPE::STRSXP
        | SEXPTYPE::VECSXP
        | SEXPTYPE::EXPRSXP
        | SEXPTYPE::RAWSXP => unsafe { XLENGTH(x) as usize },
        _ => 1,
    }
}

/// The first string of `x` where it is a character vector of at least one
/// element that is not `NA`; `None` for any other object, such as `NULL`.
pub(crate) fn first_string<'a>(x: SEXP) -> Option<Cow<'a, str>> {
    (sexptype(x) == SEXPTYPE::STRSXP && xlen(x) > 0)
        .then(|| string_elt(x, 0))
        .flatten()
}

/// A string element of a character vector, `None` for `NA`. A string that is no
/// text is converted with replacement characters; the validator reports it.
pub(crate) fn string_elt<'a>(x: SEXP, i: usize) -> Option<Cow<'a, str>> {
    unsafe {
        let c = STRING_ELT(x, i as R_xlen_t);
        if c == R_NaString {
            return None;
        }
        Some(crate::utf8::text(c).unwrap_or_else(|_| {
            let bytes = std::slice::from_raw_parts(R_CHAR(c) as *const u8, LENGTH(c) as usize);
            Cow::Owned(String::from_utf8_lossy(bytes).into_owned())
        }))
    }
}

/// The problem of a string that is no text.
pub(crate) fn not_text(at: usize) -> Form {
    Form::new(
        "not_utf8",
        format!(
            "the string is not valid UTF-8 at byte {at}; {}",
            crate::utf8::ADVICE
        ),
    )
}

/// The problem of the names, the levels, or the keys `x`, when one is no text.
pub(crate) fn names_text(x: SEXP) -> Read<()> {
    match crate::utf8::invalid(x) {
        None => Ok(()),
        Some((_, at)) => Err(not_text(at)),
    }
}

/// The names of the dimensions of a matrix or an array of extents `shape`,
/// from the list `dn` that R holds them in: the attribute `dimnames`, or the
/// slot `Dimnames` of a `dgCMatrix`, a list of `NULL` where no dimension has
/// names, which reads as `None`. The names stay in place, read by the consumer.
fn dimnames<'a>(
    dn: SEXP,
    shape: &[u64],
    problems: &mut Vec<Form>,
) -> Read<Option<Dimnames<RView<'a>>>> {
    if is_null(dn) {
        return Ok(None);
    }
    let items: Vec<SEXP> = if sexptype(dn) == SEXPTYPE::VECSXP {
        (0..xlen(dn))
            .map(|i| unsafe { VECTOR_ELT(dn, i as R_xlen_t) })
            .collect()
    } else {
        Vec::new()
    };
    for &names in &items {
        names_text(names)?;
    }
    let fits = items.len() == shape.len()
        && items.iter().zip(shape).all(|(&names, &len)| {
            is_null(names) || (sexptype(names) == SEXPTYPE::STRSXP && xlen(names) as u64 == len)
        });
    if !fits {
        problems.push(rtemis_r8::access::dimnames_form());
    }
    let names: Dimnames<RView<'a>> = items
        .into_iter()
        .map(|names| {
            (!is_null(names)).then(|| Names {
                seq: RView::Whole(names),
                len: xlen(names),
            })
        })
        .collect();
    Ok(names.iter().any(Option::is_some).then_some(names))
}

/// The strings of a character vector, `NA` as `None`.
pub(crate) fn strings<'a>(x: SEXP) -> Vec<Option<Cow<'a, str>>> {
    if sexptype(x) != SEXPTYPE::STRSXP {
        return Vec::new();
    }
    (0..xlen(x)).map(|i| string_elt(x, i)).collect()
}

pub(crate) fn inherits(x: SEXP, class: &str) -> bool {
    let c = attr(x, sym_class());
    sexptype(c) == SEXPTYPE::STRSXP
        && (0..xlen(c)).any(|i| string_elt(c, i).as_deref() == Some(class))
}

/// The class attribute of `x` as a message writes it, or `""` without one.
fn classes(x: SEXP) -> String {
    strings(attr(x, sym_class()))
        .into_iter()
        .flatten()
        .map(|c| format!("{c:?}"))
        .collect::<Vec<_>>()
        .join(", ")
}

/// The class that an S4 object states in its class attribute, and the package
/// that defines it.
pub(crate) struct S4Class<'a> {
    class: Cow<'a, str>,
    package: Cow<'a, str>,
}

impl S4Class<'_> {
    pub(crate) fn is(&self, class: &str, package: &str) -> bool {
        self.class == class && self.package == package
    }
}

fn is_s4(x: SEXP) -> bool {
    unsafe { extendr_ffi::Rf_isS4(x) == extendr_ffi::Rboolean::TRUE }
}

/// The class of `x`; `None` for an object that is not S4 or states no package.
pub(crate) fn s4_class_of<'a>(x: SEXP) -> Option<S4Class<'a>> {
    if !is_s4(x) {
        return None;
    }
    let class = attr(x, sym_class());
    Some(S4Class {
        class: attr_string(x, sym_class())?,
        package: attr_string(class, symbol!(c"package"))?,
    })
}

/// An object whose classes are asked for one or several times: the vector that
/// R8's `dispatch_facts()` gives is read at the first question that needs it.
/// An error or an interrupt of that call is held as a jump, which the frame of
/// the walk continues (`crate::interrupt::interruptible_if()`).
pub(crate) struct HostObject {
    x: SEXP,
    facts: std::cell::OnceCell<extendr_api::Robj>,
}

impl HostObject {
    pub(crate) fn new(x: SEXP) -> HostObject {
        HostObject {
            x,
            facts: std::cell::OnceCell::new(),
        }
    }

    fn facts(&self) -> &extendr_api::Robj {
        self.facts.get_or_init(|| {
            let f = element(&crate::typed_calls::callers(), "facts");
            crate::typed_calls::call_quoted(&f, self.x)
        })
    }

    /// Whether the object is of the class `class`, or of one that extends it,
    /// which is what a dispatched position of that class matches: for
    /// `package`, an S4 class that the package defines, and otherwise a name
    /// of the class vector. The implicit classes of an object without a class
    /// attribute are read from its type and `dim` attribute; R gives those of
    /// an S4 object and of a language object.
    pub(crate) fn has_class(&self, class: &str, package: Option<&str>) -> bool {
        use extendr_api::GetSexp;
        let x = self.x;
        let facts = |package: Option<&str>| {
            let facts = unsafe { self.facts().get() };
            let packages = strings(attr(facts, symbol!(c"package")));
            strings(facts).iter().enumerate().any(|(i, c)| {
                let of = packages.get(i).and_then(|p| p.as_deref());
                c.as_deref() == Some(class) && (package.is_none() || package == of)
            })
        };
        match package {
            Some(p) => {
                s4_class_of(x).is_some_and(|c| c.is(class, p)) || (is_s4(x) && facts(package))
            }
            None if inherits(x, class) => true,
            None if is_s4(x) || sexptype(x) == SEXPTYPE::LANGSXP => facts(None),
            None => is_plain_class(x, class),
        }
    }
}

/// Whether `class` names the implicit class of `x`, an object that is not S4
/// and whose class attribute, where it has one, does not hold the class.
fn is_plain_class(x: SEXP, class: &str) -> bool {
    if !is_null(attr(x, sym_class())) {
        return false;
    }
    match (class, xlen(attr(x, sym_dim()))) {
        ("matrix", n) => return n == 2,
        ("array", n) => return n > 0,
        _ => {}
    }
    match sexptype(x) {
        SEXPTYPE::NILSXP => class == "NULL",
        SEXPTYPE::LGLSXP => class == "logical",
        SEXPTYPE::INTSXP => matches!(class, "integer" | "numeric"),
        SEXPTYPE::REALSXP => matches!(class, "double" | "numeric"),
        SEXPTYPE::CPLXSXP => class == "complex",
        SEXPTYPE::STRSXP => class == "character",
        SEXPTYPE::RAWSXP => class == "raw",
        SEXPTYPE::VECSXP => class == "list",
        SEXPTYPE::SYMSXP => class == "name",
        SEXPTYPE::ENVSXP => class == "environment",
        SEXPTYPE::CLOSXP | SEXPTYPE::SPECIALSXP | SEXPTYPE::BUILTINSXP => class == "function",
        _ => false,
    }
}

/// The class vector of `x` is exactly `want`.
pub(crate) fn class_is(x: SEXP, want: &[&str]) -> bool {
    let c = attr(x, sym_class());
    sexptype(c) == SEXPTYPE::STRSXP
        && xlen(c) == want.len()
        && want
            .iter()
            .enumerate()
            .all(|(i, w)| string_elt(c, i).as_deref() == Some(*w))
}

/// The one string of a length-one character attribute.
pub(crate) fn attr_string<'a>(x: SEXP, name: SEXP) -> Option<Cow<'a, str>> {
    let a = attr(x, name);
    (sexptype(a) == SEXPTYPE::STRSXP && xlen(a) == 1).then(|| string_elt(a, 0))?
}

/// `R_IsNA()`: a `NaN` whose low word is 1954, the core's test.
#[inline(always)]
pub(crate) fn is_na_real(x: f64) -> bool {
    rtemis_r8::access::is_na_real(x)
}

/// R's missing integer, `NA_integer_`, and the code of a factor's missing cell.
pub(crate) const NA_INT: i32 = i32::MIN;

/// The `n` elements at `p`, the data of an R vector; the empty slice for
/// `n` of 0, whose data pointer R sets to an address that no slice takes, since
/// it is not aligned.
///
/// # Safety
///
/// `p` points to `n` elements of `T` that live for `'a`, where `n` is above 0.
pub(crate) unsafe fn slice<'a, T>(p: *const T, n: usize) -> &'a [T] {
    if n == 0 {
        &[]
    } else {
        unsafe { std::slice::from_raw_parts(p, n) }
    }
}

/// The `n` elements at `p`, the data of an R vector, to write; the empty slice
/// for `n` of 0, as [`slice()`] reads it.
///
/// # Safety
///
/// `p` points to `n` elements of `T` that live for `'a` and that nothing else
/// reads or writes, where `n` is above 0.
pub(crate) unsafe fn slice_mut<'a, T>(p: *mut T, n: usize) -> &'a mut [T] {
    if n == 0 {
        &mut []
    } else {
        unsafe { std::slice::from_raw_parts_mut(p, n) }
    }
}

pub(crate) fn ints<'a>(x: SEXP) -> &'a [i32] {
    unsafe { slice(INTEGER(x), xlen(x)) }
}

/// Element `i` of a double vector. `REAL_ELT()` reads an ALTREP vector
/// through its element method, which leaves it unmaterialized; `REAL()`
/// would allocate and fill all of it.
pub(crate) fn real_elt(x: SEXP, i: usize) -> f64 {
    unsafe { REAL_ELT(x, i as R_xlen_t) }
}

/// Element `i` of an integer or logical vector, through the element method
/// of its own type: an ALTREP logical vector has no integer method.
pub(crate) fn int_elt(x: SEXP, i: usize) -> i32 {
    unsafe {
        if sexptype(x) == SEXPTYPE::LGLSXP {
            LOGICAL_ELT(x, i as R_xlen_t)
        } else {
            INTEGER_ELT(x, i as R_xlen_t)
        }
    }
}

/// The elements of a vector as one array, where R holds them as one: an
/// ordinary vector, or an ALTREP vector whose data are materialized, after
/// unwrapping (`payload()`).
pub(crate) fn data<'a, T>(x: SEXP) -> Option<&'a [T]> {
    let x = payload(x)?;
    let p = unsafe { DATAPTR_OR_NULL(x) };
    (!p.is_null()).then(|| unsafe { slice(p.cast::<T>(), xlen(x)) })
}

/// The elements between two ticks of a walk.
const WALK: usize = 4096;

/// Calls `f` with elements `start..end` of a double vector: from its array
/// where R holds one, else by region from its payload, which leaves an
/// ALTREP vector unmaterialized, else by element (`payload()`). A short
/// region read ends the calls early.
pub(crate) fn for_reals(x: SEXP, start: usize, end: usize, mut f: impl FnMut(usize, f64)) {
    if let Some(s) = data::<f64>(x) {
        let mut at = start;
        for part in s[start..end].chunks(WALK) {
            crate::interrupt::tick_block();
            for (i, &v) in part.iter().enumerate() {
                f(at + i, v);
            }
            at += part.len();
        }
        return;
    }
    let Some(p) = payload(x) else {
        for i in start..end {
            f(i, real_elt(x, i));
        }
        return;
    };
    let mut buf = [0f64; 4096];
    let mut i = start;
    while i < end {
        let want = buf.len().min(end - i) as R_xlen_t;
        crate::interrupt::tick_block();
        let got = unsafe { REAL_GET_REGION(p, i as R_xlen_t, want, buf.as_mut_ptr()) } as usize;
        if got == 0 {
            break;
        }
        for (k, &v) in buf[..got].iter().enumerate() {
            f(i + k, v);
        }
        i += got;
    }
}

/// Calls `f` with elements `start..end` of an integer or logical vector, as
/// `for_reals()` reads a double vector.
pub(crate) fn for_ints(x: SEXP, start: usize, end: usize, mut f: impl FnMut(usize, i32)) {
    if let Some(s) = data::<i32>(x) {
        let mut at = start;
        for part in s[start..end].chunks(WALK) {
            crate::interrupt::tick_block();
            for (i, &v) in part.iter().enumerate() {
                f(at + i, v);
            }
            at += part.len();
        }
        return;
    }
    let Some(p) = payload(x) else {
        for i in start..end {
            f(i, int_elt(x, i));
        }
        return;
    };
    let logical = sexptype(p) == SEXPTYPE::LGLSXP;
    let mut buf = [0i32; 4096];
    let mut i = start;
    while i < end {
        let want = buf.len().min(end - i) as R_xlen_t;
        crate::interrupt::tick_block();
        let got = unsafe {
            if logical {
                LOGICAL_GET_REGION(p, i as R_xlen_t, want, buf.as_mut_ptr())
            } else {
                INTEGER_GET_REGION(p, i as R_xlen_t, want, buf.as_mut_ptr())
            }
        } as usize;
        if got == 0 {
            break;
        }
        for (k, &v) in buf[..got].iter().enumerate() {
            f(i + k, v);
        }
        i += got;
    }
}

/// `type_mismatch`: the R object is not of the kind `want` that the field
/// holds, named by R's class of an object of the kind.
pub(crate) fn mismatch(want: ValueKind) -> Form {
    Form::type_mismatch(r_kind_of(want), None)
}

/// The form of an R object, which names each kind by R's class.
const R: Option<ValueForm> = Some(ValueForm::R);

/// The problem of a value of the kind `kind` read from an R object.
fn r_kind_of(kind: ValueKind) -> Problem {
    Problem::Kind { kind, form: R }
}

/// `scalar_length`: a vector of `n` values given for one value.
pub(crate) fn scalar_length(n: usize) -> Form {
    Form::problem(
        "scalar_length",
        rtemis_r8::problem::Problem::OneValue(None),
        Some(Shown::Length(n as u64)),
    )
}

/// `missing_level`: a factor whose levels hold `NA`.
pub(crate) fn missing_level() -> Form {
    Form::new("missing_level", "a factor has no NA level")
}

/// The factor of the texts of the character vector `x`, given for a factor of
/// declared levels: its levels are the distinct texts in their order of
/// appearance, and each cell's code is its text's, `NA` a missing cell, read
/// once for each distinct string of R's cache. The levels are an encoding of
/// the cells' labels (`stated: false`), which the validator checks against the
/// declared levels, as it checks a JSON document's labels.
fn texts_as_factor<'a>(x: SEXP) -> Read<Factor<'a, RView<'a>>> {
    names_text(x)?;
    let n = xlen(x);
    let mut levels: Vec<Cow<'a, str>> = Vec::new();
    let mut by_text: std::collections::HashMap<Cow<'a, str>, i32> =
        std::collections::HashMap::new();
    let mut by_string: std::collections::HashMap<SEXP, i32> = std::collections::HashMap::new();
    let mut codes = Vec::with_capacity(n);
    for i in 0..n {
        let c = unsafe { STRING_ELT(x, i as R_xlen_t) };
        if c == unsafe { R_NaString } {
            codes.push(rtemis_r8::access::MISSING_CODE);
            continue;
        }
        let code = match by_string.get(&c) {
            Some(&k) => k,
            None => {
                let text = string_elt(x, i).unwrap_or_default();
                let k = match by_text.get(text.as_ref()) {
                    Some(&k) => k,
                    None => {
                        levels.push(text.clone());
                        let k = levels.len() as i32;
                        by_text.insert(text, k);
                        k
                    }
                };
                by_string.insert(c, k);
                k
            }
        };
        codes.push(code);
    }
    Ok(Factor {
        levels,
        codes: Codes::Owned(codes),
        problems: Vec::new(),
        stated: false,
    })
}

/// `rownames_refused`: a data frame whose row names are other than 1 to n,
/// given for a table, which holds no row names.
pub(crate) fn rownames_refused() -> Form {
    Refused::RowNames.form(&RSyntax)
}

/// The R forms of a semi-structured value, the requirement of
/// `not_semi_structured`.
const SEMI_STRUCTURED_FORMS: &str =
    "NULL, a list, or one text, number, or logical, without NA, NaN, or Inf";

/// `not_semi_structured`: an R object that is no semi-structured value, given
/// within a `type_semi_structured()` value, described as `found`; `vector`,
/// whether it is an atomic vector of another length than one, whose
/// suggestion the core words.
fn not_semi_structured_found(found: Shown, vector: bool) -> Form {
    Form::problem(
        "not_semi_structured",
        rtemis_r8::problem::Problem::semi_structured(SEMI_STRUCTURED_FORMS, vector),
        Some(found),
    )
}

/// `not_semi_structured`: the R object `x`, which is no semi-structured value:
/// an atomic vector of another length than one, `NA`, a number that is not
/// finite, or another kind of object. A vector of another length than one without a class is
/// one whose list of items, `as.list(x)`, is a value of `type_semi_structured()`.
pub(crate) fn not_semi_structured(x: SEXP) -> Form {
    let found = match sexptype(x) {
        SEXPTYPE::LGLSXP | SEXPTYPE::INTSXP | SEXPTYPE::REALSXP | SEXPTYPE::STRSXP
            if xlen(x) != 1 =>
        {
            let vector = is_null(attr(x, sym_class()));
            let found = if vector {
                items_of(x).shown(xlen(x) as u64)
            } else {
                Shown::Kind(format!("{} of length {}", r_kind(x), xlen(x)))
            };
            return not_semi_structured_found(found, vector);
        }
        SEXPTYPE::REALSXP => {
            let v = real_elt(x, 0);
            match v {
                _ if is_na_real(v) => "NA",
                _ if v.is_nan() => "NaN",
                _ if v > 0.0 => "Inf",
                _ => "-Inf",
            }
            .to_string()
        }
        SEXPTYPE::LGLSXP | SEXPTYPE::INTSXP | SEXPTYPE::STRSXP => "NA".to_string(),
        _ => r_kind(x),
    };
    not_semi_structured_found(Shown::Kind(found), false)
}

/// The kind of an R object, as a message names it: "a character vector",
/// "a factor", "a list".
fn r_kind(x: SEXP) -> String {
    if inherits(x, "factor") {
        return "a factor".to_string();
    }
    if inherits(x, "Date") {
        return "a Date".to_string();
    }
    if inherits(x, "POSIXct") {
        return "a POSIXct".to_string();
    }
    for class in ["r8_civil_datetime", "r8_file", "r8_directory"] {
        if inherits(x, class) {
            return format!("an {class}");
        }
    }
    match sexptype(x) {
        SEXPTYPE::LGLSXP => "a logical vector",
        SEXPTYPE::INTSXP => "an integer vector",
        SEXPTYPE::REALSXP => "a numeric vector",
        SEXPTYPE::STRSXP => "a character vector",
        SEXPTYPE::VECSXP => "a list",
        SEXPTYPE::NILSXP => "NULL",
        SEXPTYPE::CLOSXP | SEXPTYPE::BUILTINSXP | SEXPTYPE::SPECIALSXP => "a function",
        _ => "another kind of R object",
    }
    .to_string()
}

/// What `x` is ([`r_kind()`]), with the kind of column that its values are, where it
/// is a column.
pub(crate) fn r_found(x: SEXP) -> Shown {
    match column_kind(x) {
        Some(kind) => Shown::values(kind, r_kind(x)),
        None => Shown::Kind(r_kind(x)),
    }
}

/// The kind of the items of the atomic vector `x` without a class.
fn items_of(x: SEXP) -> VectorItems {
    match sexptype(x) {
        SEXPTYPE::LGLSXP => VectorItems::Logicals,
        SEXPTYPE::STRSXP => VectorItems::Texts,
        _ => VectorItems::Numbers,
    }
}

fn unwrap_option(ft: &FieldType) -> &FieldType {
    match ft {
        FieldType::Option { inner, .. } => inner,
        other => other,
    }
}

/// The attributes an atomic vector of `ft` may carry.
fn allowed_attributes(ft: &FieldType) -> &'static [fn() -> SEXP] {
    match ft {
        FieldType::Date | FieldType::CivilDatetime => &[sym_class],
        FieldType::Posixct { .. } | FieldType::PosixctOpen { .. } => &[sym_class, sym_tzone],
        FieldType::File { .. } | FieldType::Directory { .. } => &[sym_class, sym_r8_record],
        _ => &[],
    }
}

thread_local! {
    /// Set while the layout of a list or a data frame reads its elements,
    /// which carry attributes such as names that a typed field excludes.
    static ATTRIBUTES_UNCHECKED: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
}

/// Runs `f` with the attribute check of [`extra_attributes`] off when `unchecked`, and
/// on otherwise, restoring the setting after.
fn with_attribute_check<R>(unchecked: bool, f: impl FnOnce() -> R) -> R {
    struct Reset(bool);
    impl Drop for Reset {
        fn drop(&mut self) {
            ATTRIBUTES_UNCHECKED.with(|c| c.set(self.0));
        }
    }
    let _reset = Reset(ATTRIBUTES_UNCHECKED.with(|c| c.replace(unchecked)));
    f()
}

/// Runs `f` with the attribute check of [`extra_attributes`] off, for reading the
/// elements of an object without an R8 type for display.
pub(crate) fn with_attribute_check_off<R>(f: impl FnOnce() -> R) -> R {
    with_attribute_check(true, f)
}

/// Runs `f` with the attribute check of [`extra_attributes`] on: R code that a layout
/// calls, such as a `Display` impl, validates the values it constructs.
pub(crate) fn with_attribute_check_on<R>(f: impl FnOnce() -> R) -> R {
    with_attribute_check(false, f)
}

/// The attributes `found` of a matrix or an array, and the names of the list
/// `dn` of the names of its dimensions, which its stored form leaves out.
fn with_dimnames_names(
    mut found: rtemis_r8::access::HostAttributes,
    dn: SEXP,
) -> rtemis_r8::access::HostAttributes {
    if !ATTRIBUTES_UNCHECKED.with(|c| c.get()) && !is_null(dn) && !is_null(attr(dn, sym_names())) {
        if found.attributes.is_empty() {
            found.removable = true;
        }
        found
            .attributes
            .push(rtemis_r8::access::HostAttribute::of("names", "dimnames"));
    }
    found
}

/// The attributes of `x` beyond `allowed`, which the validator refuses or
/// removes ([`rtemis_r8::access::Access::attributes`]); none while the layout
/// reads elements for display ([`with_attribute_check_off()`]).
fn extra_attributes(x: SEXP, allowed: &[fn() -> SEXP]) -> rtemis_r8::access::HostAttributes {
    let none = rtemis_r8::access::HostAttributes::default();
    if ATTRIBUTES_UNCHECKED.with(|c| c.get()) {
        return none;
    }
    let n = attrib_count(x);
    if n == 0 {
        return none;
    }
    let present = allowed.iter().filter(|s| !is_null(attr(x, s()))).count();
    if n <= present {
        return none;
    }
    let allowed_names: Vec<String> = allowed
        .iter()
        .map(|s| unsafe {
            let p = extendr_ffi::PRINTNAME(s());
            CStr::from_ptr(R_CHAR(p)).to_string_lossy().into_owned()
        })
        .collect();
    let names: Vec<String> = attribute_names(x)
        .into_iter()
        .filter(|a| !allowed_names.contains(a))
        .collect();
    let removable = removable_attributes(&names);
    rtemis_r8::access::HostAttributes {
        attributes: names
            .into_iter()
            .map(rtemis_r8::access::HostAttribute::new)
            .collect(),
        removable,
    }
}

/// The attributes and the S4 bit that `x`, an R8 value or a plain list given
/// for a value of a struct or an enum, carries beyond those of R8's values:
/// beyond `names` and `class` of an R8 value, and beyond `names` of a list
/// without a class. Each is removable, since R8's value holds its fields
/// alone. None for another object, such as a data frame, whose reads report
/// their own.
pub(crate) fn value_attributes(x: SEXP) -> rtemis_r8::access::HostAttributes {
    let none = rtemis_r8::access::HostAttributes::default;
    if sexptype(x) != SEXPTYPE::VECSXP {
        return none();
    }
    let allowed: &[fn() -> SEXP] = if inherits(x, "r8_value") {
        &[sym_names, sym_class]
    } else if is_null(attr(x, sym_class())) {
        &[sym_names]
    } else {
        return none();
    };
    let mut found = extra_attributes(x, allowed);
    if unsafe { extendr_ffi::Rf_isS4(x) } == extendr_ffi::Rboolean::TRUE {
        found
            .attributes
            .push(rtemis_r8::access::HostAttribute::bit("S4"));
    }
    found.removable = !found.attributes.is_empty();
    found
}

/// The classes of R's tables whose form a table field stores as a plain
/// `data.frame`, each with the attributes that it keeps beside the columns:
/// tibble's classes, dplyr's groups, readr's specification of the parse and
/// its problems, and data.table's self-reference, index, and key. A tibble
/// keeps readr's attributes after dplyr's `group_by()` and `rowwise()`
/// remove the class `spec_tbl_df`. The stored form drops them, which
/// `stored_as_data_frame` states.
const TABLE_CLASSES: &[(&str, &[&str])] = &[
    ("data.frame", &[]),
    ("tbl_df", &["spec", "problems"]),
    ("tbl", &[]),
    ("grouped_df", &["groups"]),
    ("rowwise_df", &["groups"]),
    ("spec_tbl_df", &["spec", "problems"]),
    ("data.table", &[".internal.selfref", "index", "sorted"]),
];

/// The class vector of `x`.
fn class_vector(x: SEXP) -> Vec<String> {
    let c = attr(x, sym_class());
    if sexptype(c) != SEXPTYPE::STRSXP {
        return Vec::new();
    }
    (0..xlen(c))
        .filter_map(|i| string_elt(c, i).map(Cow::into_owned))
        .collect()
}

/// The attributes of a data frame given for a table field beyond those of
/// its stored form and of the tables of `TABLE_CLASSES`: `class` for a class
/// of no such table, which makes it another kind of object, an attribute
/// that none of its classes keeps, and `row.names` other than 1 to n.
fn table_attributes(x: SEXP) -> rtemis_r8::access::HostAttributes {
    let classes = class_vector(x);
    let known = |c: &str| TABLE_CLASSES.iter().any(|(k, _)| *k == c);
    let foreign_class = classes.iter().any(|c| !known(c));
    let mut kept: Vec<&str> = vec!["names", "row.names", "class"];
    for (k, a) in TABLE_CLASSES {
        if classes.iter().any(|c| c == k) {
            // Each name once, so that the count of those present is exact.
            for n in a.iter() {
                if !kept.contains(n) {
                    kept.push(n);
                }
            }
        }
    }
    let mut found: Vec<rtemis_r8::access::HostAttribute> = Vec::new();
    if foreign_class {
        found.push(rtemis_r8::access::HostAttribute::new("class"));
    }
    let present = kept
        .iter()
        .filter(|k| !is_null(attrib_raw(x, symbol_of(k))))
        .count();
    if attrib_count(x) > present {
        for n in attribute_names(x) {
            if !kept.contains(&n.as_str()) {
                found.push(rtemis_r8::access::HostAttribute::new(n));
            }
        }
    }
    if table_rows(x).is_err() {
        found.push(rtemis_r8::access::HostAttribute::new("row.names"));
    }
    rtemis_r8::access::HostAttributes {
        attributes: found,
        removable: !foreign_class,
    }
}

/// The symbol of the name `n`.
pub(crate) fn symbol_of(n: &str) -> SEXP {
    let c = std::ffi::CString::new(n).unwrap_or_default();
    unsafe { extendr_ffi::Rf_install(c.as_ptr()) }
}

/// The form of a data frame of the classes of `TABLE_CLASSES` other than a
/// plain `data.frame`, which a table field stores as one: its name, and the
/// groups and the key that it declares over its columns. `None` for a plain
/// data frame.
fn table_form(x: SEXP) -> Option<rtemis_r8::access::HostTable> {
    use rtemis_r8::access::TableMeta;
    let classes = class_vector(x);
    if classes.iter().all(|c| c == "data.frame") {
        return None;
    }
    let has = |c: &str| classes.iter().any(|k| k == c);
    let form = if has("grouped_df") {
        "grouped tibble"
    } else if has("rowwise_df") {
        "rowwise tibble"
    } else if has("data.table") {
        "data.table"
    } else {
        "tibble"
    };
    let names_of = |v: SEXP| -> Vec<String> {
        if sexptype(v) != SEXPTYPE::STRSXP {
            return Vec::new();
        }
        (0..xlen(v))
            .filter_map(|i| string_elt(v, i).map(Cow::into_owned))
            .collect()
    };
    let mut dropped = Vec::new();
    if has("grouped_df") || has("rowwise_df") {
        let groups = attr(x, symbol_of("groups"));
        let by: Vec<String> = names_of(attr(groups, sym_names()))
            .into_iter()
            .filter(|n| n != ".rows")
            .collect();
        dropped.push(TableMeta::Groups(by));
    }
    if has("data.table") {
        let key = names_of(attr(x, symbol_of("sorted")));
        if !key.is_empty() {
            dropped.push(TableMeta::Key(key));
        }
    }
    Some(rtemis_r8::access::HostTable {
        form: form.to_string(),
        dropped,
    })
}

/// Whether R attributes of these names, beyond those of a stored form, leave
/// the values of the object without them: `class` makes it another kind of
/// object, such as a factor or a `difftime`, and `dim` a matrix or an array,
/// whose values differ from the vector without them.
pub(crate) fn removable_attributes(names: &[String]) -> bool {
    !names.iter().any(|n| n == "class" || n == "dim")
}

/// The object at the JSON Pointer `pointer` within the named list `x` of
/// the values given, through the members of lists by name or by position;
/// used on the error path only.
pub(crate) fn at_pointer(x: SEXP, pointer: &str) -> Option<SEXP> {
    let mut at = x;
    for raw in pointer.split('/').skip(1) {
        let key = raw.replace("~1", "/").replace("~0", "~");
        if sexptype(at) != SEXPTYPE::VECSXP {
            return None;
        }
        let names = attr(at, sym_names());
        let i = (0..xlen(at))
            .find(|&i| string_elt_opt(names, i).as_deref() == Some(key.as_str()))
            .or_else(|| key.parse::<usize>().ok().filter(|&i| i < xlen(at)))?;
        at = unsafe { VECTOR_ELT(at, i as R_xlen_t) };
    }
    Some(at)
}

/// The names of the attributes of `x`, through R's `attributes()`; used on
/// the error path only.
pub(crate) fn attribute_names(x: SEXP) -> Vec<String> {
    use extendr_api::prelude::*;
    let robj = unsafe { Robj::from_sexp(x) };
    let Ok(f) = R!("base::attributes") else {
        return Vec::new();
    };
    match f.as_function().map(|f| f.call(pairlist!(robj))) {
        Some(Ok(a)) => a
            .names()
            .map(|n| n.map(str::to_string).collect())
            .unwrap_or_default(),
        _ => Vec::new(),
    }
}

/// The R type and class an atomic vector of the scalar type `ft` has.
fn atomic_kind(x: SEXP, ft: &FieldType) -> Read<()> {
    let t = sexptype(x);
    let numeric = matches!(t, SEXPTYPE::REALSXP | SEXPTYPE::INTSXP);
    let ok = match ft {
        FieldType::Logical => t == SEXPTYPE::LGLSXP,
        FieldType::Integer(_) | FieldType::Position | FieldType::Double(_) => numeric,
        FieldType::Character(_) => t == SEXPTYPE::STRSXP,
        FieldType::Date => numeric && inherits(x, "Date"),
        FieldType::Posixct { .. } | FieldType::PosixctOpen { .. } => {
            numeric && inherits(x, "POSIXct")
        }
        FieldType::CivilDatetime => numeric && inherits(x, "r8_civil_datetime"),
        _ => false,
    };
    if ok && ft.is_posixct() {
        return tzone_form(x);
    }
    if ok {
        return Ok(());
    }
    // An instant and a civil date-time convert only in a zone, which the
    // refusal names.
    let want = match ft {
        FieldType::Logical => ValueKind::Logical,
        FieldType::Integer(_) => ValueKind::Integer,
        FieldType::Position => ValueKind::Position,
        FieldType::Double(_) => ValueKind::Double,
        FieldType::Character(_) => ValueKind::Character,
        FieldType::Date => ValueKind::Date,
        FieldType::Posixct { .. } | FieldType::PosixctOpen { .. } => ValueKind::Datetime {
            civil_given: inherits(x, "r8_civil_datetime"),
        },
        FieldType::CivilDatetime => ValueKind::CivilDatetime {
            instant_given: inherits(x, "POSIXct"),
        },
        _ => ValueKind::Atomic,
    };
    Err(Form::type_mismatch(r_kind_of(want), Some(r_found(x))))
}

/// The microseconds of an `r8_civil_datetime`, a double that R8 makes whole and that
/// is not `NaN`, a missing value; arithmetic on the double can make it a fraction,
/// which is refused (`invalid_civil_datetime`).
fn civil_micros(m: f64) -> Read<i64> {
    if m.is_finite() && m.fract() == 0.0 && m.abs() < 9.2e18 {
        Ok(m as i64)
    } else {
        Err(Form::problem(
            "invalid_civil_datetime",
            Problem::WholeMicroseconds,
            Some(Shown::number(m)),
        ))
    }
}

/// The days of a `Date`, a double that R holds whole and that is not `NaN`, a missing
/// value; a fraction of a day is refused (`date_fraction`).
fn date_days(d: f64) -> Read<i64> {
    if d.fract() != 0.0 {
        return Err(Form::problem(
            "date_fraction",
            Problem::WholeDays,
            Some(Shown::number(d)),
        ));
    }
    Ok(d as i64)
}

/// The element of a numeric vector as a double, `None` for `NA`.
pub(crate) fn number_elt(x: SEXP, i: usize) -> Option<f64> {
    match sexptype(x) {
        SEXPTYPE::REALSXP => {
            let d = real_elt(x, i);
            (!is_na_real(d)).then_some(d)
        }
        SEXPTYPE::INTSXP | SEXPTYPE::LGLSXP => {
            let v = int_elt(x, i);
            (v != NA_INT).then_some(f64::from(v))
        }
        _ => None,
    }
}

/// The kind of R's object that holds a map whose values are of the type
/// `inner`: a named list or a named vector, or a named list alone for values
/// that are not scalars.
pub(crate) fn map_kind(inner: &FieldType, ordered: bool) -> ValueKind {
    if inner.is_scalar() {
        ValueKind::Map { ordered }
    } else {
        ValueKind::NamedList
    }
}

/// The `tzone` of a `POSIXct` vector `x`, which R8 reads as its zone: absent,
/// or one string that is not `NA`. R writes one name; a vector whose `tzone`
/// holds several names or `NA` states no zone, and is refused.
fn tzone_form(x: SEXP) -> Read<()> {
    let tz = attr(x, sym_tzone());
    let one = is_null(tz)
        || (sexptype(tz) == SEXPTYPE::STRSXP && xlen(tz) == 1 && string_elt(tz, 0).is_some());
    if one {
        return Ok(());
    }
    Err(Form::type_mismatch(
        r_kind_of(ValueKind::ZoneAttribute),
        Some(Shown::Kind(rtemis_r8::problem::r::tzone_found(
            (sexptype(tz) == SEXPTYPE::STRSXP).then(|| xlen(tz) as u64),
        ))),
    ))
}

/// The zone that the `POSIXct` vector `x` states: `HostZone::Unset` for a
/// `tzone` of `""` or none, R's own reading of an instant in no stated zone,
/// and the name otherwise.
pub(crate) fn host_zone<'a>(x: SEXP) -> rtemis_r8::access::HostZone<'a> {
    match attr_string(x, sym_tzone()) {
        Some(z) if !z.is_empty() => rtemis_r8::access::HostZone::Named(Cow::Owned(z.into_owned())),
        _ => rtemis_r8::access::HostZone::Unset,
    }
}

/// The date-time type of the `POSIXct` vector `x`: its zone, unset for `""`
/// or no `tzone`, and its name otherwise. The open type is never inferred: a
/// name outside the IANA database gives a type that the vector's validation
/// refuses (`zone_unknown`).
pub(crate) fn posixct_type(x: SEXP) -> FieldType {
    FieldType::Posixct {
        zone: host_zone(x).name().map(|z| z.to_string().into_boxed_str()),
        round_to_microsecond: false,
    }
}

// ------------------------------------------------------------------ handle

/// The number from which R counts positions, which the binding adds to a
/// position from 0 that it hands to R and subtracts from one that it reads.
pub(crate) const R_POSITION_BASE: i64 = 1;

/// A handle into an R object.
#[derive(Debug, Clone, Copy)]
pub enum RView<'a> {
    /// An R object.
    Whole(SEXP),
    /// Element `i` of an atomic vector.
    Elem(SEXP, usize),
    /// Row `i` of a data.frame.
    Row(SEXP, usize),
    /// An absent member.
    Missing,
    /// The fields of a value under construction, a named list; the variant
    /// for an enum (`""` for a struct or a table); and for a table, the
    /// metadata that its columns take, by position, where it is made with
    /// them, such as the types given to `r8to_raven(types = )`.
    Draft(SEXP, &'a str, Option<&'a TableMetadata>),
    /// The fields of a constructor's call: a list of one element for each
    /// field of the declaration, in its order, named by the fields, `NULL`
    /// for a field without a value; and the variant for an enum (`""` for a
    /// struct). A field is read at its position.
    Fields(SEXP, &'a str),
    /// The new value of a change of an R8 value's fields.
    Changed(&'a ChangedFields<'a>),
}

/// The new value of a change: the fields of the R8 value `old`, with the
/// field at each position where `new` holds a value replaced by it, read
/// from `old` at the others; and the variant for an enum (`""` for a
/// struct). A field is read at its position, and by name among `fields`.
#[derive(Debug)]
pub struct ChangedFields<'a> {
    pub old: SEXP,
    pub new: &'a [Option<SEXP>],
    pub fields: &'a [FieldDef],
    pub variant: &'a str,
}

impl<'a> RView<'a> {
    /// The R object the view reads, shared: a whole object or a list
    /// element.
    pub(crate) fn robj(self) -> extendr_api::Result<extendr_api::Robj> {
        match self {
            RView::Whole(x) | RView::Draft(x, _, _) | RView::Fields(x, _) => {
                Ok(unsafe { extendr_api::Robj::from_sexp(x) })
            }
            RView::Changed(c) => Ok(unsafe { extendr_api::Robj::from_sexp(c.old) }),
            RView::Elem(x, i) if sexptype(x) == SEXPTYPE::VECSXP => {
                Ok(unsafe { extendr_api::Robj::from_sexp(VECTOR_ELT(x, i as R_xlen_t)) })
            }
            _ => Err(extendr_api::Error::Other(
                "a computed field names a value that is not an R object".to_string(),
            )),
        }
    }

    pub(crate) fn sexp(self) -> Option<SEXP> {
        match self {
            RView::Whole(x) | RView::Draft(x, _, _) | RView::Fields(x, _) => Some(x),
            RView::Changed(c) => Some(c.old),
            _ => None,
        }
    }

    fn found_form(self) -> &'static str {
        match self {
            RView::Whole(x) => match sexptype(x) {
                SEXPTYPE::NILSXP => "NULL",
                SEXPTYPE::LGLSXP => "a logical vector",
                SEXPTYPE::INTSXP => "an integer vector",
                SEXPTYPE::REALSXP => "a numeric vector",
                SEXPTYPE::STRSXP => "a character vector",
                SEXPTYPE::VECSXP => "a list",
                SEXPTYPE::RAWSXP => "a raw vector",
                _ => "an R object",
            },
            RView::Elem(..) => "a vector element",
            RView::Row(..) => "a table row",
            RView::Missing => "nothing",
            RView::Draft(..) | RView::Fields(..) | RView::Changed(..) => "a list",
        }
    }

    /// What the view reads, for a message: an object's class when it has a
    /// class attribute.
    pub(crate) fn description(self) -> String {
        match self.sexp().map(classes) {
            Some(c) if !c.is_empty() => format!("an object of class {c}"),
            _ => self.found_form().to_string(),
        }
    }

    /// A scalar: a length-one atomic vector of `ft` without other attributes
    /// than `ft` allows, not `NA`; or an element of a vector.
    fn scalar(self, ft: &FieldType) -> Read<(SEXP, usize)> {
        match self {
            RView::Whole(x) => {
                if xlen(x) != 1 {
                    return Err(scalar_length(xlen(x)));
                }
                // R's `NA` is the missing value of every atomic type, which a
                // field of no option refuses as a missing value.
                if !missing_one(x, ft) {
                    atomic_kind(x, ft)?;
                }
                if RView::Elem(x, 0).is_absent() {
                    return Err(Form::na_value(ft));
                }
                nan_refused(x, 0, ft)?;
                Ok((x, 0))
            }
            RView::Elem(x, i) => {
                atomic_kind(x, ft)?;
                nan_refused(x, i, ft)?;
                Ok((x, i))
            }
            _ => Err(Form::mismatch(ValueKind::Value, R, self.found_form())),
        }
    }
}

/// `(x, type) -> nothing, or the error`: whether `x` is a value of the type
/// `name` itself, of the registered declaration, which the codec of the type
/// does not refuse; a descendant's class vector also names its ancestors, so
/// `inherits()` does not decide it. A codec's refusal is the error under its
/// own code, such as `codec_state_build_failed`, from the one run of the codec
/// that decides it; any other error is [`not_named_type_error()`].
pub(crate) fn check_type(x: SEXP, name: &QualifiedName) -> Read<()> {
    let refused = if crate::value::type_name(x).is_some_and(|t| *t == *name.to_string().as_str()) {
        match crate::value::usable(x) {
            Ok(()) => return Ok(()),
            Err(refused) => refused,
        }
    } else {
        None
    };
    Err(match refused {
        Some(d) => {
            let entry = rtemis_r8::diagnostic::catalog::record_entry(&d.code);
            Form::new(entry.map_or("internal", |e| e.code), d.headline)
        }
        None => not_named_type_error(Some(x), name),
    })
}

/// How the object `x`, which is not a value of the named type `name`, relates
/// to one: a value of another declaration of `name`; a value of a descendant,
/// whose value of `name` an upcast gives; a table given for `R8::Raven`; and an
/// object that has the class of a value without being one. `None` for an
/// object of no such relation.
fn relation(x: SEXP, name: &QualifiedName) -> Option<ValueRelation> {
    let type_name = crate::value::type_name(x);
    if type_name
        .as_ref()
        .is_some_and(|t| **t == *name.to_string().as_str())
        && let Some(o) = crate::value::other(x)
    {
        return Some(ValueRelation::OtherDeclaration(Box::new(o)));
    }
    if !inherits(x, "r8_value") {
        return None;
    }
    match type_name {
        Some(table) if name.to_string() == "R8::Raven" && inherits(x, "r8_table") => {
            Some(ValueRelation::TableForRaven(table.to_string()))
        }
        Some(child) if inherits(x, &name.to_string()) => {
            Some(ValueRelation::Descendant(child.to_string()))
        }
        Some(_) => None,
        None => Some(ValueRelation::ClassAlone),
    }
}

/// The R object `x` where a value of a named type is expected: an R8 value's
/// one-line text (`Received::line()`), which is its content, and another
/// object's kind, its class, and its sizes in words, without the text that it
/// holds. The validator withholds either within a sensitive field.
fn found_object(x: SEXP) -> Shown {
    use rtemis_r8::diagnostic::{Object, Received};
    let r = crate::diagnostic::received_of(x);
    if r.object == Object::Value {
        let s = &rtemis_r8::problem::RSyntax;
        return Shown::content(r.line(s), r.words(s));
    }
    if r.object == Object::Variant {
        return Shown::Kind(format!(
            "{} without its fields",
            r.words(&rtemis_r8::problem::RSyntax)
        ));
    }
    Shown::Kind(Received { text: None, ..r }.words(&rtemis_r8::problem::RSyntax))
}

/// The error of a value that is not of the named type `name`: a value of
/// another declaration of the type is `declaration_changed`, and any other
/// object `type_mismatch`, with its relation to a value of the type
/// ([`relation`]) or the object found.
pub(crate) fn not_named_type_error(x: Option<SEXP>, name: &QualifiedName) -> Form {
    let value_of = |relation| Problem::ValueOf {
        of: name.clone(),
        form: R,
        relation,
    };
    let Some(x) = x else {
        return Form::type_mismatch(value_of(None), None);
    };
    match relation(x, name) {
        Some(r) if crate::value::other(x).is_some() => {
            Form::problem("declaration_changed", value_of(Some(r)), None)
        }
        Some(r) => Form::type_mismatch(value_of(Some(r)), None),
        None => Form::type_mismatch(value_of(None), Some(found_object(x))),
    }
}

/// Whether `x` is the missing value of one value of the scalar type `ft`: a
/// vector of length 1 whose element is `NA`, of `ft`'s kind with the
/// attributes that `ft` admits, or R's logical `NA` without attributes, which
/// R writes for a missing value of any type. A `NaN` is the missing value of every
/// type of numbers but a double, which stores it as it is.
pub(crate) fn missing_one(x: SEXP, ft: &FieldType) -> bool {
    if xlen(x) != 1 || sexptype(x) == SEXPTYPE::VECSXP {
        return false;
    }
    if !RView::Elem(x, 0).is_absent() && !is_nan_as_missing(x, 0, ft) {
        return false;
    }
    (sexptype(x) == SEXPTYPE::LGLSXP && attrib_count(x) == 0) || atomic_kind(x, ft).is_ok()
}

/// Whether the scalar type `ft` stores a `NaN` as `NA`: a type whose R form is a vector
/// of numbers, except a double, which stores a `NaN` as it is.
fn stores_nan_as_missing(ft: &FieldType) -> bool {
    matches!(
        ft,
        FieldType::Integer(_) | FieldType::Position | FieldType::Date | FieldType::CivilDatetime
    ) || ft.is_posixct()
}

/// Whether element `i` of `x` is a `NaN` that the type `ft` stores as `NA`.
fn is_nan_as_missing(x: SEXP, i: usize, ft: &FieldType) -> bool {
    stores_nan_as_missing(ft)
        && sexptype(x) == SEXPTYPE::REALSXP
        && number_elt(x, i).is_some_and(f64::is_nan)
}

/// Refuses element `i` of `x` as a missing value (`na_value`) where it is a `NaN` that
/// the type `ft` stores as `NA`.
fn nan_refused(x: SEXP, i: usize, ft: &FieldType) -> Read<()> {
    match is_nan_as_missing(x, i, ft) {
        true => Err(Form::missing_value(ft, Shown::number(f64::NAN))),
        false => Ok(()),
    }
}

/// Whether a vector of doubles may hold a `NaN` or an `NA`: false after one pass
/// without a branch on each element, which the vectors without either end at.
fn may_hold_nan(x: SEXP) -> bool {
    data::<f64>(x).is_none_or(|s| {
        s.chunks(WALK).any(|part| {
            crate::interrupt::tick_block();
            part.iter().fold(false, |any, d| any | d.is_nan())
        })
    })
}

#[cfg(feature = "oracle")]
thread_local! {
    /// The elements that [`nan_count()`] has read since the count was last taken
    /// (`r8_nan_cells_read()`), for R8's tests.
    pub(crate) static NAN_CELLS_READ: std::cell::Cell<usize> =
        const { std::cell::Cell::new(0) };
}

/// The number of `NaN` in a vector of doubles, without its `NA`; 0 of another vector.
/// It reads every element, so a caller that holds the changes of a check of `x` asks
/// those (`crate::construct::no_nan_in()`).
pub(crate) fn nan_count(x: SEXP) -> usize {
    let mut count = 0;
    #[cfg(feature = "oracle")]
    if sexptype(x) == SEXPTYPE::REALSXP {
        NAN_CELLS_READ.with(|c| c.set(c.get() + xlen(x)));
    }
    if sexptype(x) == SEXPTYPE::REALSXP && may_hold_nan(x) {
        for_reals(x, 0, xlen(x), |_, d| {
            count += usize::from(d.is_nan() && !is_na_real(d));
        });
    }
    count
}

/// Whether `x` is a logical vector without attributes whose every element is
/// `NA`, which R makes for missing values of any type, as `c(NA, NA)` and an
/// empty column of `read.csv()`.
pub(crate) fn all_missing_logical(x: SEXP) -> bool {
    attrib_count(x) == 0 && logical_na_alone(x)
}

/// Whether `x` is a logical vector whose every element is `NA`, whatever its
/// attributes, as a named vector for a map, `matrix(NA, 2, 2)` for a matrix,
/// and `c(a = NA)` for a vector, whose attributes the check of the attributes
/// reads.
pub(crate) fn logical_na_alone(x: SEXP) -> bool {
    if sexptype(x) != SEXPTYPE::LGLSXP {
        return false;
    }
    let mut all = true;
    for_ints(x, 0, xlen(x), |_, v| all &= v == NA_INT);
    all
}

/// Whether the factor type of the levels `declared` takes `x`, a logical
/// vector of `NA` alone, for its missing cells, as an atomic type does, and
/// `logical(0)` for no cell, also where it admits no missing cell. An open
/// factor type (`None`) has no levels to store them with.
pub(crate) fn factor_na_alone(x: SEXP, declared: Option<&[Box<str>]>) -> bool {
    declared.is_some() && logical_na_alone(x)
}

/// The items `start..end` of the logical vector `x` read as items of another
/// scalar type: `NA` is a missing item, and another value is no value of the
/// type, whose kind `expected` is.
fn logical_missing<T>(
    x: SEXP,
    start: usize,
    end: usize,
    mut f: impl FnMut(usize, Read<Option<T>>),
    expected: ValueKind,
) {
    for_ints(x, start, end, |i, v| {
        f(
            i,
            if v == NA_INT {
                Ok(None)
            } else {
                Err(mismatch(expected))
            },
        )
    });
}

impl<'a> Access<'a> for RView<'a> {
    const POSITION_BASE: i64 = R_POSITION_BASE;

    fn all_missing(self) -> bool {
        matches!(self, RView::Whole(x) if all_missing_logical(x))
    }

    fn is_null_of(self, inner: &FieldType) -> bool {
        match self {
            RView::Whole(x) => is_null(x) || (inner.is_scalar() && missing_one(x, inner)),
            RView::Elem(x, i) => self.is_absent() || is_nan_as_missing(x, i, inner),
            _ => self.is_absent(),
        }
    }

    /// An omitted member, or a `NULL` one: R's `NULL` is no value of an
    /// atomic type, and at an option of another type the default is `NULL`.
    fn is_omitted(self) -> bool {
        match self {
            RView::Missing => true,
            RView::Whole(x) | RView::Draft(x, _, _) | RView::Fields(x, _) => is_null(x),
            RView::Changed(_) => false,
            RView::Row(..) | RView::Elem(..) => false,
        }
    }

    fn is_absent(self) -> bool {
        match self {
            RView::Missing => true,
            RView::Whole(x) | RView::Draft(x, _, _) | RView::Fields(x, _) => is_null(x),
            RView::Changed(_) => false,
            RView::Row(..) => false,
            RView::Elem(x, i) => unsafe {
                match sexptype(x) {
                    SEXPTYPE::REALSXP => is_na_real(real_elt(x, i)),
                    SEXPTYPE::INTSXP | SEXPTYPE::LGLSXP => int_elt(x, i) == NA_INT,
                    SEXPTYPE::STRSXP => STRING_ELT(x, i as R_xlen_t) == R_NaString,
                    SEXPTYPE::VECSXP => is_null(VECTOR_ELT(x, i as R_xlen_t)),
                    _ => false,
                }
            },
        }
    }

    fn logical(self) -> Read<bool> {
        let (x, i) = self.scalar(&FieldType::Logical)?;
        Ok(int_elt(x, i) != 0)
    }

    fn integer(self) -> Read<i64> {
        let (x, i) = self.scalar(&FieldType::Integer(Default::default()))?;
        match sexptype(x) {
            SEXPTYPE::INTSXP => Ok(i64::from(int_elt(x, i))),
            _ => rtemis_r8::access::integer_of_double(real_elt(x, i)),
        }
    }

    fn double(self) -> Read<f64> {
        let (x, i) = self.scalar(&FieldType::Double(Default::default()))?;
        Ok(number_elt(x, i).unwrap_or(f64::NAN))
    }

    fn character(self) -> Read<Cow<'a, str>> {
        let (x, i) = self.scalar(&FieldType::Character(Default::default()))?;
        match crate::utf8::text(unsafe { STRING_ELT(x, i as R_xlen_t) }) {
            Ok(s) => Ok(s),
            Err(at) => Err(not_text(at)),
        }
    }

    fn date(self) -> Read<i64> {
        let (x, i) = self.scalar(&FieldType::Date)?;
        date_days(number_elt(x, i).unwrap_or(f64::NAN))
    }

    fn datetime(self) -> Read<i64> {
        let (x, i) = self.scalar(&FieldType::PosixctOpen {
            round_to_microsecond: false,
        })?;
        let seconds = number_elt(x, i).unwrap_or(f64::NAN);
        Ok(rtemis_r8::access::micros_nearest(seconds))
    }

    fn civil_datetime(self) -> Read<i64> {
        let (x, i) = self.scalar(&FieldType::CivilDatetime)?;
        civil_micros(number_elt(x, i).unwrap_or(f64::NAN))
    }

    /// A vector of doubles given for a type that `stores_nan_as_missing()`. R's text,
    /// logical, and factor take no vector of doubles.
    fn count_nan_as_missing(self, ty: &FieldType, _n: usize) -> usize {
        match (self, ty) {
            (RView::Whole(x), ty) if stores_nan_as_missing(ty) => nan_count(x),
            (RView::Elem(x, i), ty) => usize::from(is_nan_as_missing(x, i, ty)),
            _ => 0,
        }
    }

    /// The storage of a whole R vector: R holds a number, a date, and a
    /// date-time as an integer or a double, and a map as a named vector or a
    /// named list. An element reads its vector's, which the validator
    /// checks once for the vector.
    fn storage(self) -> Option<rtemis_r8::access::Storage> {
        use rtemis_r8::access::Storage;
        match self {
            RView::Whole(x) => match sexptype(x) {
                SEXPTYPE::INTSXP => Some(Storage::Integers),
                SEXPTYPE::REALSXP => Some(Storage::Doubles),
                SEXPTYPE::LGLSXP | SEXPTYPE::STRSXP | SEXPTYPE::CPLXSXP | SEXPTYPE::RAWSXP => {
                    Some(Storage::Atomic)
                }
                SEXPTYPE::VECSXP => Some(Storage::List),
                _ => None,
            },
            _ => None,
        }
    }

    /// The classes of a whole `Date`, `POSIXct`, or `r8_civil_datetime`
    /// vector where they differ from those of its stored form, which
    /// construction writes (`construct::set_stored_attributes()`): a subclass,
    /// such as `data.table`'s `c("IDate", "Date")` or `I()`'s `AsIs`, and
    /// `c("POSIXt", "POSIXct")`.
    fn held_class(self, ft: &FieldType) -> Option<rtemis_r8::access::HeldClass> {
        let RView::Whole(x) = self else {
            return None;
        };
        let stored: &[&str] = match ft {
            FieldType::Date => &["Date"],
            FieldType::Posixct { .. } | FieldType::PosixctOpen { .. } => &["POSIXct", "POSIXt"],
            FieldType::CivilDatetime => &["r8_civil_datetime"],
            _ => return None,
        };
        let given = class_vector(x);
        if given.is_empty() || given.iter().map(String::as_str).eq(stored.iter().copied()) {
            return None;
        }
        Some(rtemis_r8::access::HeldClass {
            given,
            stored: stored.iter().map(|c| c.to_string()).collect(),
        })
    }

    /// The items of a whole `POSIXct` vector of doubles that are not a whole
    /// number of microseconds: R's seconds hold finer times, which the
    /// stored form does not.
    fn sub_microsecond(self, n: usize) -> Option<(usize, usize, f64)> {
        let RView::Whole(x) = self else {
            return None;
        };
        if sexptype(x) != SEXPTYPE::REALSXP {
            return None;
        }
        let m = n.min(xlen(x));
        if unsafe { extendr_ffi::ALTREP(x) } == 0 {
            let cells = unsafe { slice(extendr_ffi::REAL(x) as *const f64, m) };
            if rtemis_r8::access::whole_seconds_or_na(cells, rtemis_r8::access::EXACT_SECONDS) {
                return None;
            }
        }
        let mut count = 0usize;
        let mut first: Option<(usize, f64)> = None;
        for_reals(x, 0, n.min(xlen(x)), |i, v| {
            if v.is_finite() && rtemis_r8::access::micros_of_seconds(v).is_none() {
                count += 1;
                first.get_or_insert((i, v));
            }
        });
        first.map(|(i, v)| (count, i, v))
    }

    /// The names of an R vector or list are in the order R holds them.
    fn has_ordered_names(self) -> bool {
        matches!(self, RView::Whole(_))
    }

    /// The zone of a whole `POSIXct` vector ([`host_zone()`]); an element
    /// reads its vector's, which the validator checks once for the vector.
    fn datetime_zone(self) -> Option<rtemis_r8::access::HostZone<'a>> {
        match self {
            RView::Whole(x) if inherits(x, "POSIXct") => Some(host_zone(x)),
            _ => None,
        }
    }

    /// Whether a whole `POSIXct` vector has no `tzone`, where another has an
    /// empty one, `tzone = ""`; both are a date-time of an unset zone, and a
    /// `.r8d` file records which (`rtemis_r8::r8d::Form`).
    fn is_datetime_zone_unstated(self) -> bool {
        matches!(self, RView::Whole(x) if inherits(x, "POSIXct") && is_null(attr(x, sym_tzone())))
    }

    /// The attributes beyond those of the stored form of `ft`, of the object
    /// that a read of `ft` checks: a whole scalar; a vector of scalars; a list
    /// given for `type_vec()`; a raw vector; a factor; a matrix or an array,
    /// and the names of its `dimnames`, or of the `Dimnames` of a `dgCMatrix`;
    /// and the row names of a data frame given for a table field.
    fn attributes(self, ft: &FieldType) -> rtemis_r8::access::HostAttributes {
        let none = rtemis_r8::access::HostAttributes::default;
        let Some(x) = self.sexp() else {
            return none();
        };
        let t = sexptype(x);
        // An instant given for a civil date-time, and the reverse, is refused
        // as the other kind (`atomic_kind()`), whose suggestion converts it,
        // and not by the attributes of its class.
        let scalar = match ft {
            FieldType::Vec { element, .. } => unwrap_option(element),
            _ => ft,
        };
        if matches!(
            scalar,
            FieldType::Posixct { .. } | FieldType::PosixctOpen { .. } | FieldType::CivilDatetime
        ) && (inherits(x, "POSIXct") || inherits(x, "r8_civil_datetime"))
            && atomic_kind(x, scalar).is_err()
        {
            return none();
        }
        let allowed: &[fn() -> SEXP] = match ft {
            _ if ft.is_scalar() => match self {
                RView::Whole(_) => allowed_attributes(ft),
                _ => return none(),
            },
            FieldType::Raw if t == SEXPTYPE::RAWSXP => &[],
            FieldType::File { .. } if inherits(x, "r8_file") => allowed_attributes(ft),
            FieldType::Directory { .. } if inherits(x, "r8_directory") => allowed_attributes(ft),
            FieldType::Vec { element, .. } => {
                let inner = unwrap_option(element);
                if inner.is_scalar() {
                    allowed_attributes(inner)
                } else if t == SEXPTYPE::VECSXP {
                    &[]
                } else {
                    return none();
                }
            }
            FieldType::Factor { .. } | FieldType::FactorOpen { .. }
                if t == SEXPTYPE::INTSXP && inherits(x, "factor") =>
            {
                &[sym_levels, sym_class]
            }
            // The texts of a factor's cells ([`Access::factor()`]).
            FieldType::Factor { .. } if t == SEXPTYPE::STRSXP && is_null(attr(x, sym_class())) => {
                &[]
            }
            // The missing cells of a factor, as R's logical `NA`.
            FieldType::Factor { .. } if logical_na_alone(x) => &[],
            // A matrix stores the names of its dimensions without their own
            // names. The cached factorizations of a `dgCMatrix`, which its
            // values determine, are not reported.
            FieldType::Matrix { .. } | FieldType::Array { .. } | FieldType::MatrixOf { .. }
                if sexptype(attr(x, sym_dim())) == SEXPTYPE::INTSXP =>
            {
                let found = extra_attributes(x, &[sym_dim, sym_dimnames]);
                return with_dimnames_names(found, attr(x, sym_dimnames()));
            }
            FieldType::SparseMatrix { .. } if inherits(x, "dgCMatrix") => {
                return with_dimnames_names(none(), attr(x, sym_dimnames_cap()));
            }
            // A table field holds a plain data frame with row names 1 to n:
            // the classes and attributes of R's tables other than those of
            // `TABLE_CLASSES`, and other row names, are reported.
            FieldType::Table { .. } | FieldType::TableOf { .. }
                if t == SEXPTYPE::VECSXP
                    && !matches!(
                        self,
                        RView::Draft(..) | RView::Fields(..) | RView::Changed(..)
                    )
                    && !is_table_value(x)
                    && inherits(x, "data.frame") =>
            {
                return if ATTRIBUTES_UNCHECKED.with(|c| c.get()) {
                    none()
                } else {
                    table_attributes(x)
                };
            }
            // A list of a value of `type_semi_structured()` holds its names, and an
            // atomic value nothing else.
            FieldType::SemiStructured => match self {
                RView::Whole(_) if t == SEXPTYPE::VECSXP => &[sym_names],
                RView::Whole(_) => &[],
                _ => return none(),
            },
            _ => return none(),
        };
        extra_attributes(x, allowed)
    }

    fn host_table(self) -> Option<rtemis_r8::access::HostTable> {
        let x = self.sexp()?;
        if matches!(
            self,
            RView::Draft(..) | RView::Fields(..) | RView::Changed(..)
        ) || sexptype(x) != SEXPTYPE::VECSXP
            || is_table_value(x)
            || !inherits(x, "data.frame")
            || ATTRIBUTES_UNCHECKED.with(|c| c.get())
        {
            return None;
        }
        table_form(x)
    }

    /// The type and metadata of a value of an R8 table type, its own rules
    /// included; an empty metadata where the value holds none.
    fn table_value(self) -> Option<(QualifiedName, Cow<'a, TableMetadata>)> {
        let RView::Whole(x) = self else {
            return None;
        };
        if !is_table_value(x) {
            return None;
        }
        let q = QualifiedName::parse(&crate::value::type_name(x)?).ok()?;
        let meta = match crate::value::table_metadata(x) {
            Some(m) => Cow::Borrowed(m),
            None => Cow::Owned(TableMetadata::empty(xlen(x))),
        };
        Some((q, meta))
    }

    fn file(self, ty: &FieldType) -> Read<Arc<OwnedFile>> {
        match crate::file_value::of(self.sexp().unwrap_or(nil()), ty)? {
            FileValue::File(x) => Ok(Arc::new(x)),
            FileValue::Directory(_) => unreachable!(),
        }
    }

    fn directory(self, ty: &FieldType) -> Read<Arc<OwnedDirectory>> {
        match crate::file_value::of(self.sexp().unwrap_or(nil()), ty)? {
            FileValue::Directory(x) => Ok(Arc::new(x)),
            FileValue::File(_) => unreachable!(),
        }
    }

    fn raw(self) -> Read<()> {
        match self.sexp() {
            Some(x) if sexptype(x) == SEXPTYPE::RAWSXP => Ok(()),
            _ => Err(mismatch(ValueKind::Raw)),
        }
    }

    fn bytes(self) -> Read<Cow<'a, [u8]>> {
        self.raw()?;
        let x = self.sexp().unwrap_or(nil());
        let n = xlen(x);
        if n == 0 {
            return Ok(Cow::Borrowed(&[]));
        }
        if let Some(s) = data::<u8>(x) {
            return Ok(Cow::Borrowed(s));
        }
        // An ALTREP raw vector: its bytes by region from its payload, which
        // `RAW()` would materialize.
        let p = payload(x).unwrap_or(x);
        let mut out = vec![0u8; n];
        let mut i = 0;
        while i < n {
            let got = unsafe {
                RAW_GET_REGION(
                    p,
                    i as R_xlen_t,
                    (n - i) as R_xlen_t,
                    out.as_mut_ptr().add(i),
                )
            } as usize;
            if got == 0 {
                break;
            }
            i += got;
        }
        Ok(Cow::Owned(out))
    }

    /// A node of a value of `type_semi_structured()` in R ([`semi_node`]); an omitted
    /// member reads as null.
    fn semi_structured(self) -> Read<SemiNode<'a, Self>> {
        match self {
            RView::Missing => Ok(SemiNode::Null),
            RView::Whole(x) => semi_node(x),
            _ => Err(not_semi_structured_found(
                Shown::Kind(self.description()),
                false,
            )),
        }
    }

    fn host_class(self, host: &str, class: &str, package: Option<&str>) -> Read<()> {
        match self.sexp() {
            Some(x) if host == "r" && HostObject::new(x).has_class(class, package) => Ok(()),
            _ => Err(Form::type_mismatch(
                Problem::HostClass {
                    class: class.to_string(),
                    package: package.map(str::to_string),
                },
                Some(Shown::Kind(
                    self.sexp()
                        .and_then(|x| Some((classes(x), s4_class_of(x)?.package)))
                        .filter(|_| package.is_some())
                        .map_or_else(
                            || self.description(),
                            |(class, of)| rtemis_r8::problem::s4_object_text(&class, &of),
                        ),
                )),
            )),
        }
    }

    fn vec(self, element: &FieldType) -> Read<usize> {
        let Some(x) = self.sexp() else {
            return Err(Form::mismatch(ValueKind::Vec, R, self.found_form()));
        };
        let inner = unwrap_option(element);
        if inner.is_scalar() {
            // A logical vector of `NA` alone is a vector of missing items of
            // any scalar type, which a type of no option refuses item by item.
            if !logical_na_alone(x) {
                atomic_kind(x, inner)?;
            }
            return Ok(xlen(x));
        }
        if sexptype(x) != SEXPTYPE::VECSXP {
            return Err(mismatch(ValueKind::UnnamedList));
        }
        Ok(xlen(x))
    }

    fn item(self, i: usize) -> Self {
        match self.sexp() {
            Some(x) if sexptype(x) == SEXPTYPE::VECSXP => {
                RView::Whole(unsafe { VECTOR_ELT(x, i as R_xlen_t) })
            }
            Some(x) => RView::Elem(x, i),
            None => RView::Missing,
        }
    }

    fn f64_slice(self) -> Option<&'a [f64]> {
        let x = self.sexp()?;
        (sexptype(x) == SEXPTYPE::REALSXP)
            .then(|| data(x))
            .flatten()
    }

    fn i32_slice(self) -> Option<&'a [i32]> {
        let x = self.sexp()?;
        (sexptype(x) == SEXPTYPE::INTSXP).then(|| data(x)).flatten()
    }

    fn f64_region(self, start: usize, buf: &mut [f64]) -> Option<usize> {
        // The payload: reading a base ALTREP wrapper by region materializes
        // the vector it wraps.
        let x = payload(self.sexp()?)?;
        if sexptype(x) != SEXPTYPE::REALSXP {
            return None;
        }
        if buf.is_empty() || start >= xlen(x) {
            return Some(0);
        }
        crate::interrupt::tick_block();
        Some(unsafe {
            REAL_GET_REGION(
                x,
                start as R_xlen_t,
                buf.len() as R_xlen_t,
                buf.as_mut_ptr(),
            )
        } as usize)
    }

    fn i32_region(self, start: usize, buf: &mut [i32]) -> Option<usize> {
        let x = payload(self.sexp()?)?;
        if sexptype(x) != SEXPTYPE::INTSXP {
            return None;
        }
        if buf.is_empty() || start >= xlen(x) {
            return Some(0);
        }
        crate::interrupt::tick_block();
        Some(unsafe {
            INTEGER_GET_REGION(
                x,
                start as R_xlen_t,
                buf.len() as R_xlen_t,
                buf.as_mut_ptr(),
            )
        } as usize)
    }

    fn text_keys(self, start: usize, out: &mut [usize]) -> bool {
        // R holds one object for the strings of one encoding and one text.
        // Where the join's scope has made the key of a string of another
        // encoding, the keys are the shared keys, which `shared_text_keys_at`
        // then admits, so that the strings of that encoding match in one pass.
        let Some(x) = self.sexp() else { return false };
        if sexptype(x) != SEXPTYPE::STRSXP || xlen(x) < start + out.len() {
            return false;
        }
        if crate::text_keys::with(|k| k.is_some_and(|k| k.made_any())) {
            let shared = self.shared_text_keys(start, out);
            if shared {
                crate::text_keys::with(|k| {
                    if let Some(k) = k {
                        k.note_shared(x);
                    }
                });
            }
            return shared;
        }
        let na = unsafe { R_NaString };
        let key = |c: SEXP| if c == na { 0 } else { c as usize };
        match data::<SEXP>(x) {
            Some(s) => {
                for (o, &c) in out.iter_mut().zip(&s[start..]) {
                    *o = key(c);
                }
            }
            None => {
                for (k, o) in out.iter_mut().enumerate() {
                    *o = key(unsafe { STRING_ELT(x, (start + k) as R_xlen_t) });
                }
            }
        }
        true
    }

    fn shared_text_keys(self, start: usize, out: &mut [usize]) -> bool {
        // R's cache of strings holds one object for each text and encoding,
        // and a text in ASCII is never marked: the object of a string in ASCII
        // or marked as UTF-8 is the one of its text in every vector. A string
        // in the native encoding or in Latin-1 has an object of its own, apart
        // from the same text marked as UTF-8, and takes the key of that object,
        // which the join's scope makes and keeps (`crate::text_keys`).
        let Some(x) = self.sexp() else { return false };
        if sexptype(x) != SEXPTYPE::STRSXP || xlen(x) < start + out.len() {
            return false;
        }
        let na = unsafe { R_NaString };
        crate::text_keys::with(|mut made| {
            let mut key = |c: SEXP| -> Option<usize> {
                if c == na {
                    Some(0)
                } else if char_is_ascii(c) || crate::utf8::is_marked_utf8(c) {
                    Some(c as usize)
                } else {
                    made.as_deref_mut()?.key(c)
                }
            };
            match data::<SEXP>(x) {
                Some(s) => {
                    for (o, &c) in out.iter_mut().zip(&s[start..]) {
                        let Some(k) = key(c) else { return false };
                        *o = k;
                    }
                }
                None => {
                    for (k, o) in out.iter_mut().enumerate() {
                        let c = unsafe { STRING_ELT(x, (start + k) as R_xlen_t) };
                        let Some(k) = key(c) else { return false };
                        *o = k;
                    }
                }
            }
            true
        })
    }

    fn shared_text_keys_at(self, rows: &[u32]) -> bool {
        // The key of `text_keys` is the shared key for a string in ASCII or
        // marked as UTF-8, and for `NA`; a string of another encoding takes
        // the key of its text's object in UTF-8 (`shared_text_keys`), which
        // `text_keys` wrote for every string of a vector that the scope notes.
        let Some(x) = self.sexp() else { return false };
        if sexptype(x) != SEXPTYPE::STRSXP {
            return false;
        }
        if crate::text_keys::with(|k| k.is_some_and(|k| k.wrote_shared(x))) {
            return true;
        }
        let na = unsafe { R_NaString };
        let shared = |c: SEXP| c == na || char_is_ascii(c) || crate::utf8::is_marked_utf8(c);
        let n = xlen(x);
        match data::<SEXP>(x) {
            Some(s) => rows
                .iter()
                .all(|&r| s.get(r as usize).is_some_and(|&c| shared(c))),
            None => rows
                .iter()
                .all(|&r| (r as usize) < n && shared(unsafe { STRING_ELT(x, r as R_xlen_t) })),
        }
    }

    fn sortedness_without_na(self) -> Option<bool> {
        // R's sortedness codes: 1 and 2 increasing, -1 and -2 decreasing, 0
        // unsorted, INT_MIN unknown (R_ext/Altrep.h). A base wrapper reports
        // unknown; its payload reports its own.
        let x = payload(self.sexp()?)?;
        let (sorted, no_na) = unsafe {
            match sexptype(x) {
                SEXPTYPE::INTSXP => (
                    extendr_ffi::INTEGER_IS_SORTED(x),
                    extendr_ffi::INTEGER_NO_NA(x),
                ),
                SEXPTYPE::REALSXP => (extendr_ffi::REAL_IS_SORTED(x), extendr_ffi::REAL_NO_NA(x)),
                _ => return None,
            }
        };
        if no_na == 0 {
            return None;
        }
        match sorted {
            1 | 2 => Some(true),
            -1 | -2 => Some(false),
            _ => None,
        }
    }

    fn each_double_in(self, start: usize, end: usize, mut f: impl FnMut(usize, Read<Option<f64>>)) {
        let Some(x) = self.sexp() else { return };
        match sexptype(x) {
            SEXPTYPE::REALSXP => for_reals(x, start, end, |i, d| {
                f(i, Ok((!is_na_real(d)).then_some(d)))
            }),
            SEXPTYPE::INTSXP => for_ints(x, start, end, |i, v| {
                f(i, Ok((v != NA_INT).then_some(f64::from(v))))
            }),
            SEXPTYPE::LGLSXP => logical_missing(x, start, end, f, ValueKind::Double),
            _ => (start..end).for_each(|i| f(i, Err(mismatch(ValueKind::Double)))),
        }
    }

    fn each_integer_in(
        self,
        start: usize,
        end: usize,
        mut f: impl FnMut(usize, Read<Option<i64>>),
    ) {
        let Some(x) = self.sexp() else { return };
        match sexptype(x) {
            SEXPTYPE::INTSXP => for_ints(x, start, end, |i, v| {
                f(i, Ok((v != NA_INT).then_some(i64::from(v))))
            }),
            // `NA` is a missing item, and so is a `NaN`, whose reason an integer does
            // not store (`count_nan_as_missing()`).
            SEXPTYPE::REALSXP => for_reals(x, start, end, |i, d| {
                f(
                    i,
                    if d.is_nan() {
                        Ok(None)
                    } else {
                        rtemis_r8::access::integer_of_double(d).map(Some)
                    },
                )
            }),
            SEXPTYPE::LGLSXP => logical_missing(x, start, end, f, ValueKind::Integer),
            _ => (start..end).for_each(|i| f(i, Err(mismatch(ValueKind::Integer)))),
        }
    }

    fn each_logical_in(
        self,
        start: usize,
        end: usize,
        mut f: impl FnMut(usize, Read<Option<bool>>),
    ) {
        let Some(x) = self.sexp() else { return };
        if sexptype(x) == SEXPTYPE::LGLSXP {
            for_ints(x, start, end, |i, v| {
                f(i, Ok((v != NA_INT).then_some(v != 0)))
            });
        }
    }

    fn each_character_in(
        self,
        start: usize,
        end: usize,
        mut f: impl FnMut(usize, Read<Option<Cow<'a, str>>>),
    ) {
        let Some(x) = self.sexp() else { return };
        if sexptype(x) == SEXPTYPE::LGLSXP {
            return logical_missing(x, start, end, f, ValueKind::Character);
        }
        if sexptype(x) == SEXPTYPE::STRSXP {
            let na = unsafe { R_NaString };
            for i in start..end.min(xlen(x)) {
                if i % 1024 == 0 {
                    crate::interrupt::tick_block();
                }
                let c = unsafe { STRING_ELT(x, i as R_xlen_t) };
                if c == na {
                    f(i, Ok(None));
                } else {
                    f(i, crate::utf8::text(c).map(Some).map_err(not_text));
                }
            }
        }
    }

    fn each_date_in(self, start: usize, end: usize, mut f: impl FnMut(usize, Read<Option<i64>>)) {
        let Some(x) = self.sexp() else { return };
        match sexptype(x) {
            // `NA` and `NaN` are missing cells (`count_nan_as_missing()`).
            SEXPTYPE::REALSXP => for_reals(x, start, end, |i, d| {
                f(
                    i,
                    if d.is_nan() {
                        Ok(None)
                    } else {
                        date_days(d).map(Some)
                    },
                )
            }),
            SEXPTYPE::INTSXP => for_ints(x, start, end, |i, v| {
                f(i, Ok((v != NA_INT).then_some(i64::from(v))))
            }),
            SEXPTYPE::LGLSXP => logical_missing(x, start, end, f, ValueKind::Date),
            _ => {}
        }
    }

    fn each_civil_datetime_in(
        self,
        start: usize,
        end: usize,
        mut f: impl FnMut(usize, Read<Option<i64>>),
    ) {
        let Some(x) = self.sexp() else { return };
        match sexptype(x) {
            // `NA` and `NaN` are missing cells (`count_nan_as_missing()`).
            SEXPTYPE::REALSXP => for_reals(x, start, end, |i, m| {
                f(
                    i,
                    if m.is_nan() {
                        Ok(None)
                    } else {
                        civil_micros(m).map(Some)
                    },
                )
            }),
            SEXPTYPE::INTSXP => for_ints(x, start, end, |i, v| {
                f(i, Ok((v != NA_INT).then_some(i64::from(v))))
            }),
            SEXPTYPE::LGLSXP => logical_missing(x, start, end, f, ValueKind::CIVIL_DATETIME),
            _ => {}
        }
    }

    fn each_datetime_in(
        self,
        start: usize,
        end: usize,
        mut f: impl FnMut(usize, Read<Option<i64>>),
    ) {
        let Some(x) = self.sexp() else { return };
        match sexptype(x) {
            // `NA` and `NaN` are missing cells (`count_nan_as_missing()`).
            SEXPTYPE::REALSXP => for_reals(x, start, end, |i, s| {
                f(
                    i,
                    Ok((!s.is_nan()).then(|| rtemis_r8::access::micros_nearest(s))),
                )
            }),
            SEXPTYPE::INTSXP => for_ints(x, start, end, |i, v| {
                f(i, Ok((v != NA_INT).then_some(i64::from(v) * 1_000_000)))
            }),
            SEXPTYPE::LGLSXP => logical_missing(x, start, end, f, ValueKind::DATETIME),
            _ => {}
        }
    }

    fn map(self, value: &FieldType, ordered: bool) -> Read<usize> {
        let inner = unwrap_option(value);
        let want = map_kind(inner, ordered);
        let Some(x) = self.sexp() else {
            return Err(Form::mismatch(want, R, self.found_form()));
        };
        let names = attr(x, sym_names());
        // `list()`, a zero-length list without names, is the empty map.
        if sexptype(x) == SEXPTYPE::VECSXP && xlen(x) == 0 && is_null(names) {
            return Ok(0);
        }
        if sexptype(names) != SEXPTYPE::STRSXP || xlen(names) != xlen(x) {
            return Err(Form::mismatch(want, R, self.found_form()));
        }
        if sexptype(x) != SEXPTYPE::VECSXP {
            if !inner.is_scalar() {
                return Err(Form::mismatch(want, R, self.found_form()));
            }
            // Values of `NA` alone are missing values of any scalar type.
            if !logical_na_alone(x) {
                atomic_kind(x, inner)?;
            }
        }
        Ok(xlen(x))
    }

    fn each_entry(
        self,
        _value: &FieldType,
        _ordered: bool,
        mut f: impl FnMut(usize, Read<(Cow<'a, str>, Self)>),
    ) {
        let Some(x) = self.sexp() else { return };
        let names = attr(x, sym_names());
        if sexptype(names) != SEXPTYPE::STRSXP {
            return;
        }
        let list = sexptype(x) == SEXPTYPE::VECSXP;
        for i in 0..xlen(x).min(xlen(names)) {
            if let Err(at) = crate::utf8::text(unsafe { STRING_ELT(names, i as R_xlen_t) }) {
                f(i, Err(not_text(at)));
                continue;
            }
            let k = string_elt(names, i).unwrap_or(Cow::Borrowed("NA"));
            let v = if list {
                RView::Whole(unsafe { VECTOR_ELT(x, i as R_xlen_t) })
            } else {
                RView::Elem(x, i)
            };
            f(i, Ok((k, v)));
        }
    }

    fn factor(self, declared: Option<&[Box<str>]>, ordered: bool) -> Read<Factor<'a, Self>> {
        let Some(x) = self.sexp() else {
            return Err(mismatch(ValueKind::Factor { ordered: None }));
        };
        // A character vector given for a factor of declared levels, ordered
        // or not: each text the label of its cell, `NA` a missing cell, which
        // the validator checks against the declared levels (`not_a_level`)
        // and reports as a change of storage (`stored_as_factor`). An open
        // factor takes a factor alone.
        if sexptype(x) == SEXPTYPE::STRSXP && declared.is_some() && is_null(attr(x, sym_class())) {
            return texts_as_factor(x);
        }
        // R's logical `NA`, one or several, given for a factor of declared
        // levels: each a missing cell, which the validator refuses
        // (`na_value`) where the type admits none. `logical(0)` holds none,
        // and is the empty factor of every such type.
        if factor_na_alone(x, declared) {
            return Ok(Factor {
                levels: Vec::new(),
                codes: Codes::Owned(vec![rtemis_r8::access::MISSING_CODE; xlen(x)]),
                problems: Vec::new(),
                stated: false,
            });
        }
        if sexptype(x) != SEXPTYPE::INTSXP || !inherits(x, "factor") {
            return Err(Form::type_mismatch(
                r_kind_of(ValueKind::Factor { ordered: None }),
                Some(Shown::Kind(r_kind(x))),
            ));
        }
        if inherits(x, "ordered") != ordered {
            let kind = |o: bool| ValueKind::Factor { ordered: Some(o) };
            return Err(Form::type_mismatch(
                r_kind_of(kind(ordered)),
                Some(Shown::Kind(kind(!ordered).noun(R).into_owned())),
            ));
        }
        // Each level read once: the first level that is no text refuses the
        // factor (`not_utf8`), and else an `NA` level does (`missing_level`).
        let l = attr(x, sym_levels());
        let mut levels = Vec::new();
        let mut missing = false;
        if sexptype(l) == SEXPTYPE::STRSXP {
            levels.reserve_exact(xlen(l));
            for i in 0..xlen(l) {
                let c = unsafe { STRING_ELT(l, i as R_xlen_t) };
                if c == unsafe { R_NaString } {
                    missing = true;
                } else {
                    levels.push(crate::utf8::text(c).map_err(not_text)?);
                }
            }
        }
        if missing {
            return Err(missing_level());
        }
        // The codes stay in place, read by the consumer; the validator
        // checks that each indexes the levels. R's factor states its levels,
        // which a fixed type's levels must equal.
        Ok(Factor {
            levels,
            codes: Codes::Host(RView::Whole(x), xlen(x)),
            problems: Vec::new(),
            stated: true,
        })
    }

    fn dense(self, element: &FieldType) -> Read<Dense<Self>> {
        let Some(x) = self.sexp() else {
            return Err(mismatch(ValueKind::Dense));
        };
        let dim = attr(x, sym_dim());
        if sexptype(dim) != SEXPTYPE::INTSXP {
            return Err(mismatch(ValueKind::Dense));
        }
        // Cells of `NA` alone, as `matrix(NA, 2, 2)`, are missing cells of
        // any scalar type.
        if !logical_na_alone(x) {
            atomic_kind(x, unwrap_option(element))?;
        }
        let shape: Vec<u64> = ints(dim).iter().map(|&d| d.max(0) as u64).collect();
        let mut problems = Vec::new();
        let dimnames = dimnames(attr(x, sym_dimnames()), &shape, &mut problems)?;
        Ok(Dense {
            shape,
            data: RView::Whole(x),
            len: xlen(x),
            dimnames,
            problems,
        })
    }

    fn sparse(self, _element: &FieldType) -> Read<Sparse<Self>> {
        let Some(x) = self.sexp() else {
            return Err(mismatch(ValueKind::Sparse));
        };
        if !inherits(x, "dgCMatrix") {
            return Err(mismatch(ValueKind::Sparse));
        }
        let slot = |s: SEXP, t: SEXPTYPE| {
            let v = attr(x, s);
            (sexptype(v) == t).then_some(v)
        };
        let (Some(dim), Some(p), Some(i), Some(xs)) = (
            slot(sym_dim_cap(), SEXPTYPE::INTSXP),
            slot(sym_p(), SEXPTYPE::INTSXP),
            slot(sym_i(), SEXPTYPE::INTSXP),
            slot(sym_x(), SEXPTYPE::REALSXP),
        ) else {
            return Err(Form::new(
                "sparse_form",
                "a dgCMatrix must have the slots Dim, p, i, and x",
            ));
        };
        let d = ints(dim);
        if d.len() != 2 {
            return Err(Form::new(
                "matrix_form",
                format!("a sparse matrix must have two dimensions, not {}", d.len()),
            )
            .at("/shape"));
        }
        let shape = [d[0].max(0) as u64, d[1].max(0) as u64];
        let mut problems = Vec::new();
        let dimnames = dimnames(attr(x, sym_dimnames_cap()), &shape, &mut problems)?;
        // The slots stay in place, read by the consumer; the validator
        // checks the compressed sparse column structure.
        Ok(Sparse {
            shape,
            data: RView::Whole(xs),
            len: xlen(xs),
            indptr: Indices {
                seq: RView::Whole(p),
                len: xlen(p),
            },
            indices: Indices {
                seq: RView::Whole(i),
                len: xlen(i),
            },
            dimnames,
            problems,
        })
    }

    /// A table in R. A table value read whole holds the names that R8 checked
    /// as text when it made the value or read it from a stream, which its
    /// identity covers under R's value semantics: its names are read without a
    /// check of their text, and its columns from its list of fields, the
    /// storage that R's dispatch of the list reads. A name written into the
    /// names in place, from C, is outside that guarantee: a name that is no
    /// UTF-8 text reads with U+FFFD in place of each byte that is no text
    /// ([`string_elt()`]), where the check of any other table refuses it.
    fn table<C: rtemis_r8::ir::Column>(self, _columns: &[C], _open: bool) -> Read<Table<'a, Self>> {
        let Some(x) = self.sexp() else {
            return Err(mismatch(ValueKind::Table));
        };
        let value = matches!(self, RView::Whole(_)) && is_table_value(x);
        // A value of a named table, and the columns that one is made from, are
        // lists of columns; a table field is a data frame.
        let named = matches!(
            self,
            RView::Draft(..) | RView::Fields(..) | RView::Changed(..)
        ) || is_table_value(x);
        if sexptype(x) != SEXPTYPE::VECSXP || !(named || inherits(x, "data.frame")) {
            // A type object given for a value is named.
            let object = crate::diagnostic::received_of(x).object;
            let found = matches!(object, rtemis_r8::diagnostic::Object::Type);
            return Err(Form::type_mismatch(
                r_kind_of(ValueKind::Table),
                found.then(|| found_object(x)),
            ));
        }
        let rows = if named {
            list_rows(x)
        } else {
            data_frame_rows(x)
        };
        let names = attr(x, sym_names());
        if !value {
            names_text(names)?;
        }
        if rows > MAX_ROWS {
            return Err(Refused::Rows(rows).form(&RSyntax));
        }
        // A value's columns, read from its list of fields.
        let x = if value { crate::value::fields(x) } else { x };
        let mut columns = Vec::with_capacity(xlen(x));
        for i in 0..xlen(x) {
            let Some(name) = string_elt(names, i) else {
                return Err(Form::new(
                    "column_name",
                    format!("the name of column {} is missing", i + 1),
                ));
            };
            columns.push((name, RView::Whole(unsafe { VECTOR_ELT(x, i as R_xlen_t) })));
        }
        Ok(Table::new(rows, columns, Vec::new()))
    }

    fn is_untyped_table(self) -> bool {
        self.sexp().is_some_and(|x| {
            sexptype(x) == SEXPTYPE::VECSXP && !is_table_value(x) && inherits(x, "data.frame")
        })
    }

    fn column_names(self) -> Option<Names<Self>> {
        let names = attr(self.sexp()?, sym_names());
        (sexptype(names) == SEXPTYPE::STRSXP).then(|| Names {
            seq: RView::Whole(names),
            len: xlen(names),
        })
    }

    fn column_kind(self, name: &str, cells: Self) -> Read<ColumnKind> {
        let col = match cells {
            RView::Whole(c) => c,
            _ => return Err(Form::mismatch(ValueKind::Vec, R, cells.found_form())),
        };
        column_kind(col).ok_or_else(|| {
            let class = attr(col, sym_class());
            let class = (!is_null(class)).then(|| string_elt(class, 0)).flatten();
            let refused = Refused::Column {
                name: name.to_string(),
                class: class.map(Cow::into_owned),
                list: sexptype(col) == SEXPTYPE::VECSXP,
            };
            refused.form(&RSyntax)
        })
    }

    /// The metadata of a table in R. A table value read as its own type has the
    /// metadata that its identity holds, built once when the value was made
    /// ([`build_metadata`]); the columns that a table is made of, the metadata
    /// made with them, where the draft holds it; any other table, and a value
    /// read as another type, the metadata of its vectors against the columns
    /// that the type read declares, with the types that the value's metadata
    /// stores and its facts, by name.
    fn table_metadata<C: rtemis_r8::ir::Column>(
        self,
        columns: &[C],
        table: &Table<'a, Self>,
    ) -> Read<Cow<'a, TableMetadata>> {
        let x = match self {
            RView::Whole(x) => Some(x),
            RView::Draft(_, _, Some(m)) if m.len() == table.columns.len() => {
                return Ok(Cow::Borrowed(m));
            }
            _ => None,
        };
        let held = x.and_then(crate::value::table_metadata);
        if let Some(x) = x
            && crate::value::is_value(x)
            && crate::value::declares(x, columns)
        {
            match held {
                Some(m) if m.len() == table.columns.len() => return Ok(Cow::Borrowed(m)),
                None => return Ok(Cow::Owned(TableMetadata::empty(table.columns.len()))),
                Some(_) => {}
            }
        }
        let at = |name: &str| Some((held?, crate::value::column_position(x?, name)?));
        Ok(Cow::Owned(build_metadata(
            columns,
            table.columns.iter().map(|(name, cells)| {
                let col = match cells {
                    RView::Whole(c) => Some(*c),
                    _ => None,
                };
                let (ty, facts) = at(name).map_or((None, None), |(m, i)| {
                    (m.stored_type(i).cloned(), m.facts(i).cloned())
                });
                (name.as_ref(), col, facts.unwrap_or_default(), ty)
            }),
        )))
    }

    /// The columns `names` of a table. A table value read as the type that
    /// its identity declares, whose identity holds the metadata of all its
    /// columns, is read by name: each name of `names` is looked for among the
    /// table's names to their end, an ASCII name by the pointer of its string
    /// and any other name as text ([`name_position()`]), and only the columns
    /// found are read, without a check of the names as text, which the value's
    /// identity covers ([`value_columns_by_name()`]). Any other view, and a
    /// value whose names R holds in no array or whose rows exceed
    /// [`MAX_ROWS`], is read whole ([`Access::table()`]), so that it is
    /// refused as `table()` refuses it.
    fn columns_by_name<C: rtemis_r8::ir::Column>(
        self,
        columns: &[C],
        open: bool,
        names: &[&str],
    ) -> Read<ColumnsByName<'a, Self>> {
        if let RView::Whole(x) = self
            && let Some(c) = value_columns_by_name(x, columns, names)
        {
            return Ok(c);
        }
        ColumnsByName::read_whole(self, columns, open, names)
    }

    fn none_absent(self, n: usize) -> Option<bool> {
        let RView::Whole(x) = self else {
            return None;
        };
        if unsafe { extendr_ffi::ALTREP(x) } != 0 || xlen(x) != n {
            return None;
        }
        match sexptype(x) {
            SEXPTYPE::STRSXP => {
                let na = unsafe { extendr_ffi::R_NaString };
                let cells = unsafe { slice(extendr_ffi::STRING_PTR_RO(x), n) };
                Some(cells.iter().all(|&c| c != na))
            }
            SEXPTYPE::LGLSXP | SEXPTYPE::INTSXP => {
                let cells = unsafe { slice(extendr_ffi::INTEGER(x) as *const i32, n) };
                Some(cells.iter().fold(true, |ok, &c| ok & (c != i32::MIN)))
            }
            // R's NA_real_ is a NaN; a held column holds no other NaN where
            // its type refuses a missing cell.
            SEXPTYPE::REALSXP => {
                let cells = unsafe { slice(extendr_ffi::REAL(x) as *const f64, n) };
                Some(cells.iter().fold(true, |ok, &c| ok & !c.is_nan()))
            }
            _ => None,
        }
    }

    fn holds_only(self, ty: &FieldType) -> bool {
        let RView::Whole(x) = self else {
            return false;
        };
        let held = matches!(
            (ty, sexptype(x)),
            (FieldType::Logical, SEXPTYPE::LGLSXP)
                | (FieldType::Integer(_), SEXPTYPE::INTSXP)
                | (FieldType::Double(_), SEXPTYPE::REALSXP)
        );
        // A character type without a pattern or a closed set of values admits
        // every text; a string that R marks as ASCII is one, read from its flag
        // alone. A vector with another string is read string by string.
        if let FieldType::Character(c) = ty {
            return c.pattern.is_none() && c.values.is_none() && ascii_or_missing(x);
        }
        // A double type without a closed set of values, whose bounds are absent
        // or an infinity, admits every finite number, and a column known to be
        // finite holds no other.
        let finite_suffices = matches!(
            ty,
            FieldType::Double(c) if c.values.is_none()
                && [c.lower, c.upper].iter().flatten().all(|b| b.value.is_infinite())
        );
        held && (rtemis_r8::validate::is_unconstrained(ty)
            || (finite_suffices && is_known_finite(x)))
    }

    fn row(self, i: usize) -> Self {
        match self.sexp() {
            Some(x) => RView::Row(x, i),
            None => RView::Missing,
        }
    }

    fn record(self, name: &QualifiedName) -> Read<()> {
        match self {
            RView::Draft(..) | RView::Fields(..) | RView::Changed(..) => Ok(()),
            RView::Whole(x) => check_type(x, name),
            other => Err(not_named_type_error(other.sexp(), name)),
        }
    }

    fn member(self, name: &str) -> Self {
        match self {
            RView::Row(x, i) => match list_member(x, name) {
                Some(col) if sexptype(col) != SEXPTYPE::VECSXP => RView::Elem(col, i),
                Some(col) => RView::Whole(unsafe { VECTOR_ELT(col, i as R_xlen_t) }),
                None => RView::Missing,
            },
            RView::Changed(c) => match c.fields.iter().position(|f| f.name.as_str() == name) {
                Some(i) => self.member_at(i, name),
                None => RView::Whole(c.old).member(name),
            },
            _ => match self.sexp().and_then(|x| list_member(x, name)) {
                Some(v) => RView::Whole(v),
                None => RView::Missing,
            },
        }
    }

    fn member_at(self, index: usize, name: &str) -> Self {
        match self {
            RView::Whole(x) | RView::Draft(x, _, _) => match list_member_at(x, index, name) {
                Some(v) => RView::Whole(v),
                None => RView::Missing,
            },
            RView::Fields(x, _) if index < xlen(x) => {
                RView::Whole(unsafe { VECTOR_ELT(x, index as R_xlen_t) })
            }
            RView::Changed(c) => match c.new.get(index) {
                Some(Some(v)) => RView::Whole(*v),
                _ => RView::Whole(c.old).member_at(index, name),
            },
            _ => self.member(name),
        }
    }

    fn members(self) -> Vec<Cow<'a, str>> {
        match self.sexp() {
            Some(x) if sexptype(x) == SEXPTYPE::VECSXP => strings(attr(x, sym_names()))
                .into_iter()
                .flatten()
                .collect(),
            _ => Vec::new(),
        }
    }

    fn members_in_order(self, fields: &[FieldDef]) -> bool {
        // The names are compared in place, with one read of the attribute.
        // A name that is `NA`, or held in another encoding, compares
        // unequal, and the validator then reads the members through
        // `members()`. A constructor's fields are the declaration's.
        if let RView::Fields(..) | RView::Changed(..) = self {
            return true;
        }
        match self.sexp() {
            Some(x) if sexptype(x) == SEXPTYPE::VECSXP => {
                let names = attr(x, sym_names());
                if sexptype(names) != SEXPTYPE::STRSXP {
                    return true;
                }
                let n = xlen(names);
                n <= fields.len()
                    && fields[..n]
                        .iter()
                        .enumerate()
                        .all(|(i, f)| name_is(names, i, f.name.as_str()))
            }
            _ => true,
        }
    }

    fn variant(self, name: &QualifiedName, _def: &EnumDef) -> Read<Cow<'a, str>> {
        match self {
            RView::Draft(_, v, _) | RView::Fields(_, v) => Ok(Cow::Borrowed(v)),
            RView::Changed(c) => Ok(Cow::Borrowed(c.variant)),
            RView::Whole(x) => {
                check_type(x, name)?;
                crate::value::variant(x).ok_or_else(|| {
                    Form::new("missing_tag", format!("the `{name}` value has no variant"))
                })
            }
            other => Err(not_named_type_error(other.sexp(), name)),
        }
    }

    fn implementor(
        self,
        _trait: &QualifiedName,
        _lookup: &dyn TypeLookup,
    ) -> Result<(QualifiedName, Option<String>), Unnamed> {
        self.value_type_name()
    }

    fn value_type_name(self) -> Result<(QualifiedName, Option<String>), Unnamed> {
        let ty = self.sexp().and_then(crate::value::type_name);
        self.sexp().into_iter().for_each(crate::value::meet);
        ty.and_then(|t| QualifiedName::parse(&t).ok())
            .map(|q| (q, None))
            .ok_or_else(|| Unnamed::NotValue(self.description()))
    }

    fn declaration_number(self) -> Option<usize> {
        self.sexp().and_then(crate::value::declaration_number)
    }

    fn ancestors(self) -> Option<Vec<String>> {
        self.sexp().and_then(crate::value::ancestors)
    }

    fn same(self, other: Self) -> bool {
        match (self, other) {
            (RView::Whole(a), RView::Whole(b)) => a == b,
            (RView::Elem(a, i), RView::Elem(b, j)) => a == b && i == j,
            _ => false,
        }
    }

    fn identical(self, other: Self) -> bool {
        match (self.sexp(), other.sexp()) {
            // Flags 16: identical()'s defaults.
            (Some(a), Some(b)) => unsafe {
                R_compute_identical(a, b, 16) == extendr_ffi::Rboolean::TRUE
            },
            _ => false,
        }
    }
}

/// Whether string `i` of a character vector is `name`, compared as bytes.
pub(crate) fn name_is(names: SEXP, i: usize, name: &str) -> bool {
    unsafe {
        let c = STRING_ELT(names, i as R_xlen_t);
        c != R_NaString
            && LENGTH(c) as usize == name.len()
            && std::slice::from_raw_parts(R_CHAR(c) as *const u8, name.len()) == name.as_bytes()
    }
}

/// The position of the first string of the character vector `names` whose
/// text is `name`. An ASCII `name` is found by the pointer of its string:
/// `Rf_mkCharLenCE()` gives an ASCII text the native mark, so R's global cache
/// holds one `CHARSXP` for each ASCII text, and a string of `names` that is
/// another `CHARSXP` holds another text. Any other `name` is compared as text
/// with each string read as UTF-8 ([`string_elt()`]), so a name marked latin1
/// equals its text marked UTF-8. `NA_STRING` is no name.
pub(crate) fn name_position(names: SEXP, name: &str) -> Option<usize> {
    if is_null(names) {
        return None;
    }
    if name.is_ascii() {
        let c = crate::strings::Str(mkchar(name));
        // SAFETY: `names` lives for the call, and nothing allocates while the
        // slice lives.
        if let Some(held) = unsafe { crate::strings::held(names) } {
            return held.iter().position(|&s| s == c);
        }
        return (0..xlen(names)).position(|i| unsafe { STRING_ELT(names, i as R_xlen_t) } == c.0);
    }
    (0..xlen(names)).position(|i| string_elt(names, i).as_deref() == Some(name))
}

/// The columns `names` of the table value `x`, found by name
/// ([`Access::columns_by_name()`]), where `x` is a value of a named table read
/// as the type whose columns its identity declares, `columns`, whose identity
/// holds no metadata or the metadata of all its columns, whose names are held
/// in an array of R, and whose rows are at most [`MAX_ROWS`]; `None`
/// otherwise. The names are not checked as text: a value's identity covers its
/// names, which R8 checked when it made the value or read it from a stream
/// (`r8_saved_table_check()`), under R's value semantics, which mark the names
/// not mutable; a write into the names vector in place, from C, is outside the
/// guarantee, as a write into a column is. Each name is looked for to the end
/// of the names ([`rtemis_r8::name_index::found_cached()`]) by the pointers of
/// its strings in R's cache ([`cached_forms()`]), or as text where
/// `cached_forms()` gives none, a string that is no UTF-8 matching no name.
/// The strings are held in one protected vector while the names are read
/// ([`names_found()`]), so that the string of a name that `x` lacks keeps its
/// address while the strings of the next names are made.
fn value_columns_by_name<'a, C: rtemis_r8::ir::Column>(
    x: SEXP,
    columns: &[C],
    names: &[&str],
) -> Option<ColumnsByName<'a, RView<'a>>> {
    if sexptype(x) != SEXPTYPE::VECSXP || !is_table_value(x) || !crate::value::declares(x, columns)
    {
        return None;
    }
    let (width, rows, held) = (xlen(x), list_rows(x), attr(x, sym_names()));
    let meta = match crate::value::table_metadata(x) {
        Some(m) if m.len() == width => Cow::Borrowed(m),
        None => Cow::Owned(TableMetadata::empty(width)),
        Some(_) => return None,
    };
    if rows > MAX_ROWS || sexptype(held) != SEXPTYPE::STRSXP || xlen(held) != width {
        return None;
    }
    let found = names_found(held, names);
    let cells = |i| RView::Whole(unsafe { VECTOR_ELT(x, i as R_xlen_t) });
    Some(ColumnsByName {
        rows,
        width,
        columns: found?
            .into_iter()
            .map(|f| (f, f.first().map(cells)))
            .collect(),
        meta,
    })
}

/// Where the character vector `held` holds each of `names`, each looked for to
/// the end of `held` ([`rtemis_r8::name_index::found_cached()`]) by the
/// pointers of its strings in R's cache ([`cached_forms()`]), or as text where
/// `cached_forms()` gives none; `None` where R holds `held` as ALTREP. The
/// strings are held in one character vector, protected once, so that the
/// protection stack holds one entry whatever the number of names.
pub(crate) fn names_found(held: SEXP, names: &[&str]) -> Option<Vec<rtemis_r8::name_index::Found>> {
    let forms: Vec<_> = names.iter().map(|n| cached_forms(n)).collect();
    let count = forms.iter().flatten().map(Vec::len).sum::<usize>();
    let keep = unsafe { Rf_protect(Rf_allocVector(SEXPTYPE::STRSXP, count as R_xlen_t)) };
    let mut at = 0;
    let mut make = |(b, ce): &(Cow<[u8]>, cetype_t)| unsafe {
        let c = Rf_mkCharLenCE(b.as_ptr().cast(), b.len() as i32, *ce);
        SET_STRING_ELT(keep, at, c);
        at += 1;
        c as usize
    };
    let keys: Vec<Option<Vec<usize>>> = forms
        .iter()
        .map(|f| Some(f.as_ref()?.iter().map(&mut make).collect()))
        .collect();
    // SAFETY: `held` lives for the call, and nothing allocates while the
    // slice lives; a `Str` is a pointer, which a `usize` holds.
    let found = unsafe { crate::strings::held(held) }.map(|s| {
        let at = unsafe { std::slice::from_raw_parts(s.as_ptr().cast::<usize>(), s.len()) };
        found_cached(at, &keys, |i, k| {
            crate::utf8::text(s[i].0).is_ok_and(|t| t == names[k])
        })
    });
    unsafe { Rf_unprotect(1) };
    found
}

/// The bytes and marks of the strings of R's cache that `utf8::text()` reads as
/// the text `n`, or `None` where `n` is compared as text.
///
/// R's cache holds one string of each pair of bytes and mark, so that a name
/// whose text is `n` is one of these strings, and the scan of names compares
/// pointers: for an ASCII text, its one string, which every mark shares; for
/// another text, where the native encoding is UTF-8, its UTF-8 bytes marked
/// UTF-8, native, and bytes, and its Latin-1 bytes marked Latin-1 where each
/// character is at most U+00FF. A text that holds a character of U+0080 to
/// U+009F, which Windows reads from Latin-1 as CP1252, and every other text
/// where the native encoding is no UTF-8, whose native strings
/// `Rf_translateCharUTF8()` translates, are compared as text.
fn cached_forms(n: &str) -> Option<Vec<(Cow<'_, [u8]>, cetype_t)>> {
    use cetype_t::{CE_BYTES, CE_LATIN1, CE_NATIVE, CE_UTF8};
    let b = n.as_bytes();
    let make = |ce| (Cow::Borrowed(b), ce);
    if n.is_ascii() {
        return Some(vec![make(CE_UTF8)]);
    }
    if !crate::utf8::native_is_utf8() || n.chars().any(|c| ('\u{80}'..='\u{9f}').contains(&c)) {
        return None;
    }
    let latin1: Option<Vec<u8>> = n.chars().map(|c| u8::try_from(c).ok()).collect();
    let mut forms = vec![make(CE_UTF8), make(CE_NATIVE), make(CE_BYTES)];
    forms.extend(latin1.map(|l| (Cow::Owned(l), CE_LATIN1)));
    Some(forms)
}

/// Where the names `names`, a character vector that R holds as an array, hold
/// each element of `from`, a character vector, by the address of each string
/// in R's cache ([`found_in_order()`] where `from` is `names` in order, as a
/// rename of every column in order gives, else [`found_interned()`]), which
/// holds one string for each ASCII text, whatever its mark; `None` for a
/// missing element. `None` in place of all where an element is a string that
/// is not ASCII, which is found by its text, or where R holds `names` as
/// ALTREP.
pub(crate) fn found_ascii(
    names: SEXP,
    from: SEXP,
) -> Option<Vec<Option<rtemis_r8::name_index::Found>>> {
    // SAFETY: the caller keeps `names` and `from` protected for the call.
    let held = unsafe { crate::strings::held(names) }?;
    let na = unsafe { R_NaString };
    let keys = (0..xlen(from))
        .map(|k| match unsafe { STRING_ELT(from, k as R_xlen_t) } {
            c if c == na => Some(None),
            c => char_is_ascii(c).then_some(Some(c as usize)),
        })
        .collect::<Option<Vec<Option<usize>>>>()?;
    let names = unsafe { std::slice::from_raw_parts(held.as_ptr().cast::<usize>(), held.len()) };
    found_in_order(names, &keys).or_else(|| Some(found_interned(names, &keys)))
}

/// The member `name` of a named list.
pub(crate) fn list_member(x: SEXP, name: &str) -> Option<SEXP> {
    list_member_at(x, usize::MAX, name)
}

/// The element `i` of a list, and `NULL` for an object without one, for which
/// `VECTOR_ELT()` raises an R error, a jump through the Rust frames that called
/// it. A class that a user sets by hand states no form of the object, so a
/// reader that knows its object by its class reads a member through this
/// function, [`list_member()`], or [`first_string()`].
pub(crate) fn list_elt(x: SEXP, i: usize) -> SEXP {
    if sexptype(x) == SEXPTYPE::VECSXP && i < xlen(x) {
        unsafe { VECTOR_ELT(x, i as R_xlen_t) }
    } else {
        nil()
    }
}

/// The member `name` of a named list, looked for at `hint` first.
pub(crate) fn list_member_at(x: SEXP, hint: usize, name: &str) -> Option<SEXP> {
    if sexptype(x) != SEXPTYPE::VECSXP {
        return None;
    }
    let names = attr(x, sym_names());
    if sexptype(names) != SEXPTYPE::STRSXP {
        return None;
    }
    let n = xlen(names);
    let i = if hint < n && name_is(names, hint, name) {
        Some(hint)
    } else {
        (0..n).find(|&i| name_is(names, i, name))
    };
    // A constructor passes its frame, `as.list(environment())`, where a
    // missing argument is R's missing-argument symbol: an absent field.
    i.map(|i| unsafe { VECTOR_ELT(x, i as R_xlen_t) }).map(|v| {
        if v == unsafe { extendr_ffi::R_MissingArg } {
            nil()
        } else {
            v
        }
    })
}

/// The number of rows of a data.frame with automatic row names: the compact
/// form `c(NA, -n)` or `c(NA, n)`, or `1:n`.
/// Whether `x` is a value of a named table.
pub(crate) fn is_table_value(x: SEXP) -> bool {
    crate::value::is_value(x) && inherits(x, "r8_table")
}

/// The number of rows of a list of columns: the count of its compact row names,
/// which a table of no columns holds, and otherwise the length of the first
/// column.
pub(crate) fn list_rows(x: SEXP) -> u64 {
    if sexptype(x) != SEXPTYPE::VECSXP {
        return 0;
    }
    if let Some(n) = compact_rows(x) {
        return n;
    }
    if xlen(x) == 0 {
        return 0;
    }
    xlen(unsafe { VECTOR_ELT(x, 0) }) as u64
}

/// The count of the compact row names of `x`, `c(NA, -n)` or `c(NA, n)`, read
/// without expanding them.
pub(crate) fn compact_rows(x: SEXP) -> Option<u64> {
    let rn = attrib_raw(x, sym_row_names());
    (sexptype(rn) == SEXPTYPE::INTSXP && xlen(rn) == 2 && int_elt(rn, 0) == NA_INT)
        .then(|| u64::from(int_elt(rn, 1).unsigned_abs()))
}

/// Sets on `x` the compact row names of `rows` rows, at most [`MAX_ROWS`].
pub(crate) fn set_rows(x: SEXP, rows: u64) {
    unsafe {
        let rn = extendr_ffi::Rf_protect(extendr_ffi::Rf_allocVector(SEXPTYPE::INTSXP, 2));
        *INTEGER(rn) = NA_INT;
        *INTEGER(rn).add(1) = -(rows.min(MAX_ROWS) as i32);
        extendr_ffi::Rf_setAttrib(x, sym_row_names(), rn);
        extendr_ffi::Rf_unprotect(1);
    }
}

/// The number of rows of a data frame, read from its row names; a table field
/// refuses row names other than 1 to n, or removes them, before it reads the
/// rows ([`RView::attributes`]).
pub(crate) fn data_frame_rows(x: SEXP) -> u64 {
    table_rows(x).unwrap_or_else(|_| xlen(attrib_raw(x, sym_row_names())) as u64)
}

/// The rows of a data frame whose row names are automatic, 1 to n; any row
/// names count them while the layout reads for display. Other row names are
/// refused (`rownames_refused`).
pub(crate) fn table_rows(x: SEXP) -> Read<u64> {
    let rn = attrib_raw(x, sym_row_names());
    if is_null(rn) {
        return Ok(0);
    }
    if sexptype(rn) == SEXPTYPE::INTSXP {
        let n = xlen(rn);
        if n == 2 && int_elt(rn, 0) == NA_INT {
            return Ok(int_elt(rn, 1).unsigned_abs() as u64);
        }
    }
    // For display, any row names count the rows, without a pass over them.
    if ATTRIBUTES_UNCHECKED.with(|c| c.get()) {
        return Ok(xlen(rn) as u64);
    }
    if sexptype(rn) == SEXPTYPE::INTSXP {
        let n = xlen(rn);
        let mut sequential = true;
        for_ints(rn, 0, n, |i, v| sequential &= v == i as i32 + 1);
        if sequential {
            return Ok(n as u64);
        }
    }
    Err(rownames_refused())
}

#[allow(improper_ctypes)]
unsafe extern "C" {
    /// R's flag of a `CHARSXP` that holds ASCII alone, set when R makes it.
    fn Rf_charIsASCII(c: SEXP) -> extendr_ffi::Rboolean;
}

/// Whether R marks the `CHARSXP` `c` as ASCII.
pub(crate) fn char_is_ascii(c: SEXP) -> bool {
    (unsafe { Rf_charIsASCII(c) }) != extendr_ffi::Rboolean::FALSE
}

/// Whether every element of `x`, a character vector that R holds in memory, is
/// `NA` or a string that R marks as ASCII, read through its array of string
/// pointers; `false` for another vector, which is then read string by string.
fn ascii_or_missing(x: SEXP) -> bool {
    if sexptype(x) != SEXPTYPE::STRSXP || unsafe { extendr_ffi::ALTREP(x) } != 0 {
        return false;
    }
    let n = xlen(x);
    let na = unsafe { extendr_ffi::R_NaString };
    let from = unsafe { slice(extendr_ffi::STRING_PTR_RO(x), n) };
    from.iter().all(|&c| c == na || char_is_ascii(c))
}

thread_local! {
    /// The double vectors of the call in progress that hold only finite
    /// numbers and missing cells, by address.
    static KNOWN_FINITE: std::cell::RefCell<Vec<usize>> = std::cell::RefCell::default();
}

/// Runs `f` with `columns` as the double vectors known to hold only finite
/// numbers and missing cells, such as the columns that `calc()` computed and
/// found so, and restores those of the caller.
pub(crate) fn with_known_finite<T>(columns: &[SEXP], f: impl FnOnce() -> T) -> T {
    let known: Vec<usize> = columns.iter().map(|&c| c as usize).collect();
    let before = KNOWN_FINITE.with(|k| k.replace(known));
    let out = f();
    KNOWN_FINITE.with(|k| k.replace(before));
    out
}

/// Whether the vector `x` is known to hold only finite numbers and missing
/// cells.
fn is_known_finite(x: SEXP) -> bool {
    KNOWN_FINITE.with(|k| k.borrow().contains(&(x as usize)))
}

/// The kind of the column `col`, from its class and its storage: a factor,
/// a `Date`, a `POSIXct`, an `r8_civil_datetime`, or a logical, integer,
/// double, or character vector
/// without another class; `None` for a vector that is no column, such as a
/// `difftime` or a list.
pub(crate) fn column_kind(col: SEXP) -> Option<ColumnKind> {
    // A vector of another class, such as a `difftime` or an `integer64`, has a
    // meaning that its numbers alone do not have.
    if !is_null(attr(col, sym_class())) {
        return if inherits(col, "factor") {
            Some(ColumnKind::Factor {
                ordered: inherits(col, "ordered"),
            })
        } else if inherits(col, "Date") {
            Some(ColumnKind::Date)
        } else if inherits(col, "POSIXct") {
            Some(ColumnKind::DateTime)
        } else if inherits(col, "r8_civil_datetime") {
            Some(ColumnKind::CivilDatetime)
        } else {
            None
        };
    }
    match sexptype(col) {
        SEXPTYPE::LGLSXP => Some(ColumnKind::Logical),
        SEXPTYPE::INTSXP => Some(ColumnKind::Integer),
        SEXPTYPE::REALSXP => Some(ColumnKind::Double),
        SEXPTYPE::STRSXP => Some(ColumnKind::Character),
        _ => None,
    }
}

/// The metadata of a table in R whose columns are `columns`, each a name, its
/// vector, its facts, and its type where one is given, against the columns
/// `declared` of its type. A declared column stores no type and no facts: its
/// type is its declaration, which states its unit and description. Any other
/// column stores the type given, or that of its vector ([`vector_type`]),
/// where it differs from the default of its kind, and its facts; a type
/// given of another kind than the vector's is stored as given, for the check of
/// the column to refuse or the value's stored form to convert
/// (`rtemis_r8::metadata::Builder::push_given`).
/// The one build of a table's metadata from R's vectors: a table value holds
/// the result in its identity from the moment it is made.
pub(crate) fn build_metadata<'n, C: rtemis_r8::ir::Column>(
    declared: &[C],
    columns: impl ExactSizeIterator<
        Item = (
            &'n str,
            Option<SEXP>,
            rtemis_r8::access::ColumnFacts,
            Option<FieldType>,
        ),
    >,
) -> TableMetadata {
    let mut b = TableMetadata::builder(columns.len());
    let index = rtemis_r8::name_index::NameIndex::new(declared.len());
    for (i, (name, col, facts, given)) in columns.enumerate() {
        // The declared columns lead the columns of a value of their type.
        let is_declared = declared
            .get(i)
            .is_some_and(|c| c.field().name.as_str() == name)
            || index.find(name, |j| declared[j].field().name.as_str())
                != rtemis_r8::name_index::Found::Absent;
        if is_declared {
            b.push(None, rtemis_r8::access::ColumnFacts::default());
            continue;
        }
        match given {
            Some(t) => {
                // A column of `NA` alone is of the kind of a type that admits
                // missing cells of a scalar type or of a factor of declared
                // levels.
                let missing = unwrap_option(&t).takes_untyped_missing()
                    && col.is_some_and(all_missing_logical);
                let held = col.filter(|_| !missing).and_then(column_kind);
                b.push_given(t, held, facts)
            }
            None => b.push(col.and_then(vector_type), facts),
        }
    }
    b.finish()
}

/// The facts in `facts`, a named list by column of lists of `unit`,
/// `description`, `of`, and `source_name`, each a string, or `NULL`, and of
/// `sensitive`, `TRUE` for a sensitive column, by the name of their column.
pub(crate) fn facts_by_name(
    facts: SEXP,
) -> std::collections::HashMap<String, rtemis_r8::access::ColumnFacts> {
    let mut out = std::collections::HashMap::new();
    if sexptype(facts) != SEXPTYPE::VECSXP {
        return out;
    }
    let names = attr(facts, sym_names());
    for i in 0..xlen(facts) {
        let of = unsafe { VECTOR_ELT(facts, i as R_xlen_t) };
        let Some(name) = string_elt(names, i).filter(|_| sexptype(of) == SEXPTYPE::VECSXP) else {
            continue;
        };
        let text = |k: &str| {
            list_member(of, k)
                .and_then(|s| string_elt(s, 0))
                .map(Cow::into_owned)
        };
        let mut f = rtemis_r8::access::ColumnFacts::default();
        f.unit = text("unit");
        f.description = text("description");
        f.of = text("of");
        f.source_name = text("source_name");
        f.sensitive = list_member(of, "sensitive").is_some_and(|s| {
            sexptype(s) == SEXPTYPE::LGLSXP
                && xlen(s) == 1
                && unsafe { extendr_ffi::LOGICAL_ELT(s, 0) } == 1
        });
        out.insert(name.into_owned(), f);
    }
    out
}

/// The type that the vector `col` gives a column that the table's type does
/// not declare and that no type is given for, where it can differ from the
/// default of its kind: that of a factor, of its levels and flag, or of a
/// date-time, of its zone ([`infer_column`]). `None` for a vector of another
/// kind, which holds the default of its kind.
pub(crate) fn vector_type(col: SEXP) -> Option<FieldType> {
    match column_kind(col) {
        Some(ColumnKind::Factor { .. } | ColumnKind::DateTime) => infer_column(col),
        _ => None,
    }
}

/// The type that the vector `col` gives a raven's column, as the core infers
/// it from the vector ([`rtemis_r8::access::infer_column_type`]): R's own type
/// for a logical, an integer, a double, a text, and a date; a factor of
/// exactly its levels, unused ones included, or the open factor where its
/// levels make no type, whose check of the cells refuses those levels; a
/// date-time of its zone; each with `allow_missing = TRUE`. `None` for a vector
/// that is no column.
pub(crate) fn infer_column(col: SEXP) -> Option<FieldType> {
    let v = RView::Whole(col);
    rtemis_r8::access::infer_column_type(v, "", v)
}

/// The name `i` of `names`, a character vector, if it has one that is not
/// `NA`.
fn string_elt_opt<'a>(names: SEXP, i: usize) -> Option<Cow<'a, str>> {
    (sexptype(names) == SEXPTYPE::STRSXP && i < xlen(names)).then(|| string_elt(names, i))?
}

/// The node of `x`, a value of `type_semi_structured()` in R: `NULL`; a length-one
/// logical, integer, double, or character vector that is not `NA`, a double
/// finite; an unnamed list, a list; and a list with names, a map, each
/// element with its name in the list's order. Another object, an atomic
/// vector of another length than one, and a name that is `NA` are refused
/// (`not_semi_structured`), and a text that is not UTF-8 as `not_text`.
fn semi_node<'a>(x: SEXP) -> Read<SemiNode<'a, RView<'a>>> {
    let t = sexptype(x);
    match t {
        SEXPTYPE::NILSXP => Ok(SemiNode::Null),
        SEXPTYPE::VECSXP => {
            let names = attr(x, sym_names());
            if sexptype(names) != SEXPTYPE::STRSXP {
                return Ok(SemiNode::List(xlen(x)));
            }
            names_text(names)?;
            (0..xlen(x))
                .map(|i| {
                    let k = string_elt(names, i).ok_or_else(|| {
                        not_semi_structured_found(Shown::MissingName(i as i64), false)
                    })?;
                    Ok((k, RView::Whole(unsafe { VECTOR_ELT(x, i as R_xlen_t) })))
                })
                .collect::<Read<Vec<_>>>()
                .map(SemiNode::Map)
        }
        SEXPTYPE::LGLSXP | SEXPTYPE::INTSXP | SEXPTYPE::REALSXP | SEXPTYPE::STRSXP => {
            if xlen(x) != 1 {
                return Err(not_semi_structured(x));
            }
            if let Some((_, at)) = crate::utf8::invalid(x) {
                return Err(not_text(at));
            }
            let node = match t {
                SEXPTYPE::LGLSXP => {
                    (int_elt(x, 0) != NA_INT).then(|| SemiNode::Logical(int_elt(x, 0) != 0))
                }
                SEXPTYPE::INTSXP => {
                    (int_elt(x, 0) != NA_INT).then(|| SemiNode::Integer(int_elt(x, 0)))
                }
                SEXPTYPE::REALSXP => {
                    let v = real_elt(x, 0);
                    v.is_finite().then_some(SemiNode::Double(v))
                }
                _ => string_elt(x, 0).map(SemiNode::Character),
            };
            node.ok_or_else(|| not_semi_structured(x))
        }
        _ => Err(not_semi_structured(x)),
    }
}

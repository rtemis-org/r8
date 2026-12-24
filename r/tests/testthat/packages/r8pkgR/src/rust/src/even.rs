//! A Rust-stored struct whose codec refuses a value that R8 accepts:
//! `pkgr::Count`, whose field `n` is an [`Even`], an integer that the codec
//! refuses where it is odd, with the package's code `pkgr_odd`, at
//! construction, at a write of the field, at a read of a document, and at an
//! upcast of a `pkgr::Batch`, which extends it; and `pkgr::Tally`, whose codec
//! reads its `Count` through R8's values of the host; and `pkgr::Score`, whose
//! fields give R another storage than their types declare. [`runs()`] counts the
//! reads of an [`Even`], one for each run of the codec of a `Count`.

use std::sync::atomic::{AtomicI32, Ordering};

use rtemis_r8::R8;
use rtemis_r8::derive::FieldValue;
use rtemis_r8::ir::FieldType;
use rtemis_r8_api as r8;
use rtemis_r8_api::SubtypeValue;
use rtemis_r8_api::sys::SEXP;

/// An even integer, which R8 declares as an integer.
#[derive(Clone, Copy)]
pub struct Even(pub i32);

/// The calls of [`Even::of()`].
static RUNS: AtomicI32 = AtomicI32::new(0);

/// `() -> count`: the integers that the codecs read as an [`Even`] so far.
pub fn runs() -> i32 {
    RUNS.load(Ordering::Relaxed)
}

impl Even {
    /// `n -> Even`: `n`, refused with the code `pkgr_odd` where it is odd.
    fn of(n: i32) -> r8::Result<Self> {
        RUNS.fetch_add(1, Ordering::Relaxed);
        if n % 2 == 0 {
            Ok(Even(n))
        } else {
            Err(r8::Error::new(
                "pkgr_odd",
                format!("`n` of `pkgr::Count` is even, and {n} is odd"),
            ))
        }
    }
}

impl FieldValue for Even {
    fn field_type() -> FieldType {
        <i32 as FieldValue>::field_type()
    }
    fn to_literal(&self) -> Result<rtemis_r8::ir::Literal, String> {
        self.0.to_literal()
    }
    fn from_literal(l: rtemis_r8::ir::Literal) -> Result<Self, String> {
        i32::from_literal(l).map(Even)
    }
}

impl r8::Field for Even {
    const SCALAR: bool = true;
    fn missing_r() -> r8::Result<SEXP> {
        <i32 as r8::Field>::missing_r()
    }
    unsafe fn from_r(x: SEXP) -> r8::Result<Self> {
        Even::of(unsafe { <i32 as r8::Field>::from_r(x) }?)
    }
    fn from_node<'a>(r: &r8::Reader<'a>, n: r8::Node<'a>) -> r8::Result<Self> {
        Even::of(<i32 as r8::Field>::from_node(r, n)?)
    }
    fn to_r(&self, owner: SEXP) -> r8::Result<SEXP> {
        self.0.to_r(owner)
    }
}

/// A count of pairs.
#[derive(R8, Clone)]
#[r8(namespace = "pkgr", version = 1, storage = "rust", extensible)]
pub struct Count {
    /// The count, even.
    pub n: Even,
}

/// A labeled count, whose upcast to `Count` calls the codec of `Count`.
#[derive(R8, Clone)]
#[r8(namespace = "pkgr", version = 1, storage = "rust")]
pub struct Batch {
    #[r8(extends)]
    pub base: Count,
    /// The label.
    pub label: String,
}

// Its codec reads the count as an R value that R8 builds through the codec
// of `Count`.
/// A tally of one count of any subtype.
#[derive(R8, Clone)]
#[r8(namespace = "pkgr", version = 1, storage = "rust")]
pub struct Tally {
    /// The count.
    pub count: SubtypeValue<Count>,
    /// A note, a field that holds no value.
    #[r8(default = None)]
    pub note: Option<String>,
}

/// Whole points, which R8 declares as a double and [`r8::Field::to_r()`] gives
/// as an integer, a fault of the package's code.
#[derive(Clone, Copy)]
pub struct Points(pub i32);

impl FieldValue for Points {
    fn field_type() -> FieldType {
        <f64 as FieldValue>::field_type()
    }
    fn to_literal(&self) -> Result<rtemis_r8::ir::Literal, String> {
        f64::from(self.0).to_literal()
    }
    fn from_literal(l: rtemis_r8::ir::Literal) -> Result<Self, String> {
        f64::from_literal(l).map(|x| Points(x as i32))
    }
}

impl r8::Field for Points {
    const SCALAR: bool = true;
    fn missing_r() -> r8::Result<SEXP> {
        <f64 as r8::Field>::missing_r()
    }
    unsafe fn from_r(x: SEXP) -> r8::Result<Self> {
        unsafe { <f64 as r8::Field>::from_r(x) }.map(|x| Points(x as i32))
    }
    fn from_node<'a>(r: &r8::Reader<'a>, n: r8::Node<'a>) -> r8::Result<Self> {
        <f64 as r8::Field>::from_node(r, n).map(|x| Points(x as i32))
    }
    fn to_r(&self, owner: SEXP) -> r8::Result<SEXP> {
        self.0.to_r(owner)
    }
}

/// A grade, which R8 declares as a factor and [`r8::Field::to_r()`] gives as a
/// text, a fault of the package's code.
#[derive(Clone)]
pub struct Grade(pub String);

impl FieldValue for Grade {
    fn field_type() -> FieldType {
        FieldType::Factor {
            levels: ["pass".into(), "fail".into()].into(),
            ordered: false,
            missing: false,
        }
    }
    fn to_literal(&self) -> Result<rtemis_r8::ir::Literal, String> {
        self.0.to_literal()
    }
    fn from_literal(l: rtemis_r8::ir::Literal) -> Result<Self, String> {
        String::from_literal(l).map(Grade)
    }
}

impl r8::Field for Grade {
    const SCALAR: bool = true;
    fn missing_r() -> r8::Result<SEXP> {
        <String as r8::Field>::missing_r()
    }
    unsafe fn from_r(x: SEXP) -> r8::Result<Self> {
        unsafe { <String as r8::Field>::from_r(x) }.map(Grade)
    }
    fn from_node<'a>(r: &r8::Reader<'a>, n: r8::Node<'a>) -> r8::Result<Self> {
        <String as r8::Field>::from_node(r, n).map(Grade)
    }
    fn to_r(&self, owner: SEXP) -> r8::Result<SEXP> {
        self.0.to_r(owner)
    }
}

/// The score of a test.
#[derive(R8, Clone)]
#[r8(namespace = "pkgr", version = 1, storage = "rust")]
pub struct Score {
    /// The points.
    pub points: Points,
    /// The grade.
    pub grade: Grade,
}

/// A score of 2 points and the grade `"pass"`, whose fields have other storage
/// than their types declare.
#[r8::function]
pub fn score() -> Score {
    Score {
        points: Points(2),
        grade: Grade("pass".to_string()),
    }
}

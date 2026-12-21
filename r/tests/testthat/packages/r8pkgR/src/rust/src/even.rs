//! A Rust-stored struct whose codec refuses a value that R8 accepts:
//! `pkgr::Count`, whose field `n` is an [`Even`], an integer that the codec
//! refuses where it is odd, with the package's code `pkgr_odd`, at
//! construction, at a write of the field, at a read of a document, and at an
//! upcast of a `pkgr::Batch`, which extends it; and `pkgr::Tally`, whose codec
//! reads its `Count` through R8's values of the host.

use rtemis_r8::R8;
use rtemis_r8::derive::Encode;
use rtemis_r8::derive::serde_json::Value;
use rtemis_r8::ir::FieldType;
use rtemis_r8_api as r8;
use rtemis_r8_api::SubtypeValue;
use rtemis_r8_api::sys::SEXP;

/// An even integer, which R8 declares as an integer.
#[derive(Clone, Copy)]
pub struct Even(pub i32);

impl Even {
    /// `n -> Even`: `n`, refused with the code `pkgr_odd` where it is odd.
    fn of(n: i32) -> r8::Result<Self> {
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

impl Encode for Even {
    fn field_type() -> FieldType {
        <i32 as Encode>::field_type()
    }
    fn encode(&self) -> Result<Value, String> {
        self.0.encode()
    }
    fn decode(v: &Value) -> Result<Self, String> {
        i32::decode(v).map(Even)
    }
    fn to_literal(&self) -> Result<rtemis_r8::ir::Literal, String> {
        self.0.to_literal()
    }
    fn from_literal(l: &rtemis_r8::ir::Literal) -> Result<Self, String> {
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
}

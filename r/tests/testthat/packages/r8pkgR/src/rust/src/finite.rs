//! Structs without bounds or rules, and functions that make values of them
//! with numbers that their types refuse: `pkgr::Reading`, of one double, and
//! `pkgr::Readings`, of ten, which [`reading()`] and [`readings()`] make from
//! a quotient, `NaN` for `0 / 0` and an infinity for `1 / 0`;
//! [`reading_series()`], which puts it into the values of a `pkgr::Signal`; and
//! `pkgr::Marks`, of an integer, a vector of integers, and a vector of
//! logicals, which [`marked()`] makes with R's missing value among them, and of
//! an optional double; and `pkgr::Station`, which holds a `Reading`.

use rtemis_r8::R8;
use rtemis_r8_api as r8;
use rtemis_r8_api::{Buffer, Logical};

/// One number.
#[derive(R8, Clone)]
#[r8(namespace = "pkgr", version = 1, storage = "rust")]
pub struct Reading {
    /// The number.
    pub value: f64,
}

/// Ten numbers.
#[derive(R8, Clone)]
#[r8(namespace = "pkgr", version = 1, storage = "rust")]
pub struct Readings {
    /// The number `a`.
    pub a: f64,
    /// The number `b`.
    pub b: f64,
    /// The number `c`.
    pub c: f64,
    /// The number `d`.
    pub d: f64,
    /// The number `e`.
    pub e: f64,
    /// The number `f`.
    pub f: f64,
    /// The number `g`.
    pub g: f64,
    /// The number `h`.
    pub h: f64,
    /// The number `i`.
    pub i: f64,
    /// The number `j`.
    pub j: f64,
}

/// An integer, integers, and logicals.
#[derive(R8, Clone)]
#[r8(namespace = "pkgr", version = 1, storage = "rust")]
pub struct Marks {
    /// The integer.
    pub n: i32,
    /// The integers.
    pub index: Buffer<i32>,
    /// The logicals.
    pub mask: Buffer<Logical>,
    /// The part, where there is one.
    pub part: Option<f64>,
}

/// A place with its reading.
#[derive(R8, Clone)]
#[r8(namespace = "pkgr", version = 1, storage = "rust")]
pub struct Station {
    /// The reading.
    pub reading: Reading,
}

/// The quotient of `part` and `whole`.
#[r8::function]
pub fn reading(part: f64, whole: f64) -> Reading {
    Reading {
        value: part / whole,
    }
}

/// Nine times `part`, and in `j` the quotient of `part` and `whole`.
#[r8::function]
pub fn readings(part: f64, whole: f64) -> Readings {
    Readings {
        a: part,
        b: part,
        c: part,
        d: part,
        e: part,
        f: part,
        g: part,
        h: part,
        i: part,
        j: part / whole,
    }
}

/// A signal of `part` and the quotient of `part` and `whole`.
#[r8::function]
pub fn reading_series(part: f64, whole: f64) -> crate::Signal {
    crate::Signal {
        name: "quotient".to_string(),
        values: vec![part, part / whole].into(),
    }
}

/// A station with the quotient of `part` and `whole`.
#[r8::function]
pub fn station(part: f64, whole: f64) -> Station {
    Station {
        reading: reading(part, whole),
    }
}

/// Marks with R's missing value in the field `at`, `"n"`, `"index"`, or
/// `"mask"`, with `NaN` in `"part"`, or with neither and no part.
#[r8::function]
pub fn marked(at: &str) -> Marks {
    let missing = |field: &str| if at == field { i32::MIN } else { 1 };
    Marks {
        n: missing("n"),
        index: vec![1, missing("index")].into(),
        mask: vec![Logical(1), Logical(missing("mask"))].into(),
        part: (at == "part").then_some(f64::NAN),
    }
}

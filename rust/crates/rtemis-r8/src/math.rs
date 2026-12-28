//! The library of the powers, exponentials, and logarithms of R8's expressions.
//!
//! The platform's library, by default, gives the results of R on the same
//! machine, which may differ in their last bit between platforms; the
//! portable one, the crate `libm`, gives the same bits on every platform and in
//! every host.
//!
//! `x^3` and `x^4` are the doubles nearest to the exact powers, with either
//! library and on every platform: products that carry their rounding errors
//! ([`cube()`], [`fourth_power()`]). R 4.6 and later round each product, so
//! their last bits may differ.
//!
//! The host sets the library of a session ([`set_library()`]), and every
//! thread of a call reads it.
//!
//! The power of the platform is the host's where the host gives one
//! ([`set_host_power()`]). Rust's `f64::powf()` for Windows with the GNU
//! toolchain links `pow()` of MinGW-w64, which multiplies doubles repeatedly
//! for a whole power, up to 175 units in the last place from the exact power
//! at exponents up to 400. R computes in the extended precision of `powl()`
//! there, which R's binding gives, and a host that gives no function takes the
//! portable library.

use std::sync::atomic::{AtomicPtr, AtomicU8, Ordering};

/// The library of the powers, exponentials, and logarithms of expressions.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub enum MathLibrary {
    /// The platform's library, as R uses it.
    #[default]
    Platform,
    /// The crate `libm`, the same bits on every platform.
    Portable,
}

impl MathLibrary {
    /// The library named `name`: `"platform"` or `"portable"`.
    pub fn parse(name: &str) -> Option<MathLibrary> {
        match name {
            "platform" => Some(MathLibrary::Platform),
            "portable" => Some(MathLibrary::Portable),
            _ => None,
        }
    }

    /// The library's name.
    pub fn name(self) -> &'static str {
        match self {
            MathLibrary::Platform => "platform",
            MathLibrary::Portable => "portable",
        }
    }
}

static LIBRARY: AtomicU8 = AtomicU8::new(0);

/// Sets the library of the session.
pub fn set_library(library: MathLibrary) {
    LIBRARY.store(library as u8, Ordering::Relaxed);
}

/// The library of the session.
pub fn library() -> MathLibrary {
    match LIBRARY.load(Ordering::Relaxed) {
        1 => MathLibrary::Portable,
        _ => MathLibrary::Platform,
    }
}

/// A power function of the host, `(x, y) -> x^y`: any thread calls it, several
/// at a time.
pub type HostPower = extern "C" fn(f64, f64) -> f64;

/// The host's power function, null for none.
static HOST_POWER: AtomicPtr<()> = AtomicPtr::new(std::ptr::null_mut());

/// Sets the power function of the platform's library to the host's, for the
/// process.
pub fn set_host_power(power: HostPower) {
    HOST_POWER.store(power as *mut (), Ordering::Release);
}

/// The power function of a call: a caller reads it once ([`power()`]) and
/// applies it to each cell.
#[derive(Debug, Clone, Copy)]
pub enum Power {
    /// `f64::powf()`, the platform's.
    Platform,
    /// The host's, for the platform's library.
    Host(HostPower),
    /// The crate `libm`.
    Portable,
}

impl Power {
    /// `x` to the power `y`.
    #[inline]
    pub fn of(self, x: f64, y: f64) -> f64 {
        match self {
            Power::Platform => x.powf(y),
            Power::Host(power) => power(x, y),
            Power::Portable => libm::pow(x, y),
        }
    }
}

/// The power function of the session's library.
pub fn power() -> Power {
    if library() == MathLibrary::Portable {
        return Power::Portable;
    }
    let host = HOST_POWER.load(Ordering::Acquire);
    if !host.is_null() {
        // SAFETY: `set_host_power()` alone stores a pointer, a `HostPower`.
        return Power::Host(unsafe { std::mem::transmute::<*mut (), HostPower>(host) });
    }
    if cfg!(all(windows, target_env = "gnu")) {
        Power::Portable
    } else {
        Power::Platform
    }
}

/// The least `|x|` whose fourth power has exact error terms, 2^-229: the last
/// bit of a term is 2^-106 times the power or more, and 2^-916 * 2^-106 is
/// 2^-1022, the least normal double.
const LEAST: f64 = f64::from_bits((1023 - 229) << 52);

/// The greatest such `|x|`, 2^255, whose fourth power, 2^1020, is finite.
const GREATEST: f64 = f64::from_bits((1023 + 255) << 52);

/// Whether [`cube()`] and [`fourth_power()`] take `x`: `|x|` from 2^-229 to
/// 2^255, which leaves out 0, the infinities, and every `NaN`.
#[inline]
pub fn has_exact_products(x: f64) -> bool {
    // Both comparisons, without a branch, so that a loop over cells vectorizes.
    (x.abs() >= LEAST) & (x.abs() <= GREATEST)
}

/// Whether `x` is a number outside the range of [`has_exact_products()`]: 0, an
/// infinity, or an `|x|` beyond either end. `false` for a `NaN`, whose products
/// are `NaN`.
#[inline]
pub(crate) fn is_beyond_exact_products(x: f64) -> bool {
    // As many comparisons as in `has_exact_products()`: a loop over cells takes
    // a missing cell without a test of its own.
    (x.abs() < LEAST) | (x.abs() > GREATEST)
}

/// `a * b` as two doubles, the rounded product and its rounding error, whose
/// sum is the exact product.
///
/// A fused multiply-add gives the error where every CPU of the build's target
/// has the instruction. Elsewhere `f64::mul_add()` calls a function for each
/// cell, and the splitting of Dekker and Veltkamp gives the same number.
#[inline]
fn product(a: f64, b: f64) -> (f64, f64) {
    if cfg!(any(target_arch = "aarch64", target_feature = "fma")) {
        product_fused(a, b)
    } else {
        product_split(a, b)
    }
}

#[inline]
fn product_fused(a: f64, b: f64) -> (f64, f64) {
    let p = a * b;
    (p, a.mul_add(b, -p))
}

/// The error by sums and products alone: each factor is split into two halves
/// of at most 26 bits, whose products are exact.
#[inline]
fn product_split(a: f64, b: f64) -> (f64, f64) {
    #[inline]
    fn halves(x: f64) -> (f64, f64) {
        // 2^27 + 1.
        let t = 134_217_729.0 * x;
        let high = t - (t - x);
        (high, x - high)
    }
    let p = a * b;
    let ((ah, al), (bh, bl)) = (halves(a), halves(b));
    (p, ((ah * bh - p) + ah * bl + al * bh) + al * bl)
}

/// `x^3`, for an `x` that [`has_exact_products()`] admits.
///
/// With `x * x = h + l` and `h * x = p + e` exactly, the cube is
/// `p + (e + l * x)`. The roundings of `l * x` and of the inner sum are at most
/// 1.5 * 2^-105 of the result, 1.5 * 2^-52 units in its last place, so the
/// result is within 0.5 + 2^-50 units of the exact cube.
#[inline]
pub fn cube(x: f64) -> f64 {
    let (h, l) = product(x, x);
    let (p, e) = product(h, x);
    p + (e + l * x)
}

/// `x^4`, for an `x` that [`has_exact_products()`] admits.
///
/// With `x * x = h + l` and `h * h = p + e` exactly, the power is
/// `p + (e + 2 * h * l)` and `l * l`, which is left out. That term and the
/// roundings of the inner sum are at most 6 * 2^-106 of the result, 6 * 2^-53
/// units in its last place, so the result is within 0.5 + 2^-50 units of the
/// exact power.
#[inline]
pub fn fourth_power(x: f64) -> f64 {
    let (h, l) = product(x, x);
    let (p, e) = product(h, h);
    p + (e + 2.0 * h * l)
}

/// `e` to the power `x`.
pub fn exp(x: f64) -> f64 {
    match library() {
        MathLibrary::Platform => x.exp(),
        MathLibrary::Portable => libm::exp(x),
    }
}

/// The natural logarithm of `x`.
pub fn log(x: f64) -> f64 {
    match library() {
        MathLibrary::Platform => x.ln(),
        MathLibrary::Portable => libm::log(x),
    }
}

/// The logarithm of `x` to base 10.
pub fn log10(x: f64) -> f64 {
    match library() {
        MathLibrary::Platform => x.log10(),
        MathLibrary::Portable => libm::log10(x),
    }
}

/// The logarithm of `x` to base 2.
pub fn log2(x: f64) -> f64 {
    match library() {
        MathLibrary::Platform => x.log2(),
        MathLibrary::Portable => libm::log2(x),
    }
}

/// The natural logarithm of `1 + x`, exact for `x` near 0.
pub fn log1p(x: f64) -> f64 {
    match library() {
        MathLibrary::Platform => x.ln_1p(),
        MathLibrary::Portable => libm::log1p(x),
    }
}

/// The rounding and the precision of the x87 unit of a thread, which a thread
/// that computes takes from the thread that starts it.
///
/// On Windows with the GNU toolchain, `exp()`, `log()`, and `powl()` compute on
/// the x87 unit. R's main thread runs it at 64 bits of precision, and Windows
/// starts a new thread at 53, at which a result can differ in its last bit, so
/// a result would depend on the number of threads. Every other platform
/// computes doubles without the unit, and the state is empty there.
#[derive(Debug, Clone, Copy)]
pub struct FloatControl {
    #[cfg(all(windows, target_arch = "x86_64", target_env = "gnu"))]
    x87: u16,
}

impl FloatControl {
    /// The state of the calling thread.
    pub fn current() -> FloatControl {
        #[cfg(all(windows, target_arch = "x86_64", target_env = "gnu"))]
        {
            let mut x87 = 0u16;
            // SAFETY: `fnstcw` writes the control word, two bytes, to `x87`.
            unsafe {
                std::arch::asm!("fnstcw word ptr [{}]", in(reg) &mut x87, options(nostack, preserves_flags));
            }
            FloatControl { x87 }
        }
        #[cfg(not(all(windows, target_arch = "x86_64", target_env = "gnu")))]
        FloatControl {}
    }

    /// Gives the calling thread this state.
    pub fn apply(self) {
        #[cfg(all(windows, target_arch = "x86_64", target_env = "gnu"))]
        // SAFETY: `fldcw` reads a control word that `fnstcw` wrote. The thread
        // runs R8's work alone, and its end discards the state.
        unsafe {
            std::arch::asm!("fldcw word ptr [{}]", in(reg) &self.x87, options(nostack, preserves_flags, readonly));
        }
    }
}

/// The powers of ten that a double holds exactly, from 10^0 to 10^22.
const TENS: [f64; 23] = [
    1e0, 1e1, 1e2, 1e3, 1e4, 1e5, 1e6, 1e7, 1e8, 1e9, 1e10, 1e11, 1e12, 1e13, 1e14, 1e15, 1e16,
    1e17, 1e18, 1e19, 1e20, 1e21, 1e22,
];

/// `x` rounded to `digits` decimal places, or for negative `digits` to a multiple of a
/// power of ten: the double nearest to the decimal number nearest to `x`. The number that
/// the double holds decides, and an exact half goes to the even digit: `(2.675, 2)` gives
/// 2.67, since the double is below 2.675, `(0.125, 2)` 0.12, and `(250.0, -2)` 200. A
/// `NaN`, with its bits, and an infinity stay as they are, and the result keeps the sign
/// of `x`. A result beyond the largest double is an infinity.
#[inline]
pub fn round_to(x: f64, digits: i32) -> f64 {
    let Some(&scale) = TENS.get(digits.unsigned_abs() as usize) else {
        return round_to_far(x, digits);
    };
    let up = digits >= 0;
    let scaled = if up { x * scale } else { x / scale };
    // From 2^53 on, the doubles around `x` lie farther apart than the decimal numbers, so
    // `x` is the double nearest to its own rounding.
    if scaled.is_nan() || scaled.abs() >= 9_007_199_254_740_992.0 {
        return x;
    }
    let low = scaled.floor();
    let mut whole = scaled.round_ties_even();
    if scaled - low == 0.5 {
        // `scaled` is rounded, so its half can stand for a number just beside one.
        let beside = if up {
            product(x, scale).1
        } else {
            let (back, error) = product(scaled, scale);
            (x - back) - error
        };
        if beside != 0.0 {
            whole = if beside > 0.0 { low + 1.0 } else { low };
        }
    }
    // Both numbers are exact, so the one operation gives the double nearest to the result.
    let rounded = if up { whole / scale } else { whole * scale };
    rounded.copysign(x)
}

/// [`round_to()`] of more than 22 digits on either side, whose power of ten no double
/// holds exactly: by the decimal digits of `x`, of a whole one for negative `digits`, since
/// a smaller number is far from a half.
#[cold]
fn round_to_far(x: f64, digits: i32) -> f64 {
    // The least double above 0 is 4.9e-324, and the largest one 1.8e308.
    if !x.is_finite() || digits > 323 {
        return x;
    }
    if digits < -308 {
        return 0f64.copysign(x);
    }
    let read = |text: String| text.parse::<f64>().expect("a decimal number");
    if digits > 0 {
        return read(format!("{x:.*}", digits as usize));
    }
    let places = digits.unsigned_abs() as usize;
    let whole = format!("{:0>width$.0}", x.abs(), width = places + 1);
    let (head, tail) = whole.split_at(whole.len() - places);
    // From 2^53 multiples on, `x` is the double nearest to its own rounding.
    let Some(head) = head.parse::<u64>().ok().filter(|h| *h < 1 << 53) else {
        return x;
    };
    let half = format!("5{}", "0".repeat(places - 1));
    let above = match tail.cmp(half.as_str()) {
        std::cmp::Ordering::Less => 0,
        std::cmp::Ordering::Equal => head % 2,
        std::cmp::Ordering::Greater => 1,
    };
    read(format!("{}e{places}", head + above)).copysign(x)
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Each `(x, digits, the result)`, where the double of `x` decides.
    #[test]
    fn a_number_rounds_by_what_its_double_holds() {
        let cases = [
            (2.675, 2, 2.67),
            (1.005, 2, 1.0),
            (2322.455, 2, 2322.45),
            (0.125, 2, 0.12),
            (0.375, 2, 0.38),
            (-0.125, 2, -0.12),
            (-0.375, 2, -0.38),
            (0.15, 1, 0.1),
            (0.25, 1, 0.2),
            (0.35, 1, 0.3),
            (2.5, 0, 2.0),
            (250.0, -2, 200.0),
            (350.0, -2, 400.0),
            (-250.0, -2, -200.0),
            (250.000_000_000_000_03, -2, 300.0),
            (249.999_999_999_999_97, -2, 200.0),
            (5e22, -23, 0.0),
            (1.5e23, -23, 2e23),
            (2.5e24, -24, 3e24),
            (4e-324, 323, 0.0),
            (1.7e308, -308, f64::INFINITY),
            (1.7e308, -309, 0.0),
            (1e300, -2, 1e300),
            (1e300, 2, 1e300),
            (1.5e-30, 30, 1e-30),
            (0.1, i32::MAX, 0.1),
            (0.1, i32::MIN, 0.0),
        ];
        for (x, digits, expected) in cases {
            let found = round_to(x, digits);
            assert_eq!(
                found.to_bits(),
                f64::to_bits(expected),
                "{x} to {digits}: {found}"
            );
        }
        for digits in [-400, -23, -2, 0, 2, 23, 400] {
            assert_eq!(round_to(f64::INFINITY, digits), f64::INFINITY);
            assert_eq!(round_to(f64::NEG_INFINITY, digits), f64::NEG_INFINITY);
            let missing = f64::from_bits(0x7FF0_0000_0000_07A2);
            assert_eq!(round_to(missing, digits).to_bits(), missing.to_bits());
            assert!(round_to(-0.0, digits).is_sign_negative());
            assert!(round_to(-1e-9, -digits.abs()).is_sign_negative());
        }
    }

    /// The decimal digits that the standard library writes, exact and with a half to the
    /// even digit, give the same number as the scaling, over numbers beside a half among
    /// others.
    #[test]
    fn rounding_agrees_with_the_decimal_digits() {
        let mut state = 7u64;
        let mut next = || {
            state = state
                .wrapping_mul(6_364_136_223_846_793_005)
                .wrapping_add(1_442_695_040_888_963);
            state >> 11
        };
        for i in 0..200_000u64 {
            let digits = (next() % 23) as i32;
            let whole = (next() % 20_000_001) as f64 - 1e7;
            let x = match i % 4 {
                // A number that ends in 5 behind the last digit kept, and its neighbors.
                0 | 1 => {
                    let digits = digits % 9;
                    let x = (whole * 10.0 + 5.0) / TENS[digits as usize + 1];
                    let x = f64::from_bits(x.to_bits() + next() % 3 - 1);
                    let expected = format!("{x:.*}", digits as usize).parse::<f64>().unwrap();
                    assert_eq!(
                        round_to(x, digits).to_bits(),
                        expected.to_bits(),
                        "{x} to {digits}"
                    );
                    // The same distance from a multiple of a power of ten.
                    let y = whole * 10.0 + 5.0;
                    let by_text = round_to_far(y, -1);
                    assert_eq!(round_to(y, -1).to_bits(), by_text.to_bits(), "{y} to -1");
                    continue;
                }
                2 => whole / 8.0,
                // Of any exponent.
                _ => f64::from_bits((next() << 11) ^ next()),
            };
            if !x.is_finite() {
                continue;
            }
            let expected = format!("{x:.*}", digits as usize).parse::<f64>().unwrap();
            assert_eq!(
                round_to(x, digits).to_bits(),
                expected.to_bits(),
                "{x} to {digits}"
            );
            if digits > 0 {
                let x = x.trunc();
                let by_text = round_to_far(x, -digits);
                assert_eq!(
                    round_to(x, -digits).to_bits(),
                    by_text.to_bits(),
                    "{x} to -{digits}"
                );
            }
        }
    }

    #[test]
    fn each_library_gives_its_results() {
        set_library(MathLibrary::Portable);
        assert_eq!(library(), MathLibrary::Portable);
        assert_eq!(exp(1.0).to_bits(), libm::exp(1.0).to_bits());
        set_library(MathLibrary::Platform);
        assert_eq!(log(2.0).to_bits(), 2f64.ln().to_bits());
        assert_eq!(MathLibrary::parse("portable"), Some(MathLibrary::Portable));
        assert_eq!(MathLibrary::parse("fast"), None);
    }

    /// The bits of `x`, of `y`, and of the double nearest to `x^y`, computed in
    /// 400 bits: of whole powers from 3 to 400, those that repeated
    /// multiplication in doubles misses by the most among them, and of
    /// fractional powers.
    const NEAREST: [(u64, u64, u64); 50] = [
        (0x3fe2d05a51221907, 0x4010000000000000, 0x3fbe9691aca27897),
        (0x3fea966d6179da3f, 0x4010000000000000, 0x3fde7ff3144c4479),
        (0x3ff90582b9d62ff7, 0x4010000000000000, 0x4017ec9072634bf7),
        (0x3fea59a0bd883346, 0x4010000000000000, 0x3fdd6caed467c97b),
        (0x3ffa43dbe733ee47, 0x4010000000000000, 0x401d0bead81e5824),
        (0x3fe833c69b7c51ba, 0x4010000000000000, 0x3fd4f0f6f367c5ee),
        (0x3ffd64a2962e68bd, 0x4008000000000000, 0x4018cc93ea4a3e6d),
        (0x3fec6b69bc94a3ed, 0x4008000000000000, 0x3fe66a6e08241637),
        (0x3feebbf06703b928, 0x4008000000000000, 0x3fec59c496e1f2fb),
        (0x3ff0618cb0c1bcb8, 0x4010000000000000, 0x3ff1945c39e3971b),
        (0x3ff0e9855d07b8d4, 0x4024000000000000, 0x3ffbdb23ad446fca),
        (0x3fe74d3f8e4fdad7, 0x4022000000000000, 0x3fad78f6a628509d),
        (0x3ff9be601d5f118c, 0x4024000000000000, 0x405d11dea427eb64),
        (0x3feb9aef38458327, 0x4024000000000000, 0x3fcd374d94263dc9),
        (0x3fe121f1461466ba, 0x4022000000000000, 0x3f6d9c4e9b83501f),
        (0x3fe6b5476d39244c, 0x4022000000000000, 0x3fa75d3c6d5a55cf),
        (0x3ffd09d0d206e12d, 0x4022000000000000, 0x406ab43a717c4cf1),
        (0x3ff83f8b2f25df90, 0x4024000000000000, 0x404ff509611f554d),
        (0x3ff47b8cf61b9a86, 0x4024000000000000, 0x4027a45d8a45c2a1),
        (0x3ff7907d3e058c2c, 0x4014000000000000, 0x401bb77ff2cb46b8),
        (0x3ff04236860a7d8f, 0x4041800000000000, 0x3ffc0bcc67392730),
        (0x3ff044837eddaf07, 0x4042800000000000, 0x3ffd8ef2193e4bb1),
        (0x3ff35684f75cf991, 0x4042000000000000, 0x408ca9b11486a725),
        (0x3fe8013fdc952884, 0x4043800000000000, 0x3eec58198bb19a26),
        (0x3fe8acdfc9c5260d, 0x4042000000000000, 0x3f169fe9d324c6d3),
        (0x3ffaf428e8a3e626, 0x4041000000000000, 0x4187f3ba5b560132),
        (0x3ffef2b16bdfbed1, 0x4041000000000000, 0x41f48a3644d90dc4),
        (0x3ffa4c611610a8e1, 0x4037000000000000, 0x40f6737df568a707),
        (0x3ffedfb55a006aa6, 0x4040000000000000, 0x41d45651dc44001c),
        (0x3ffd3ff47db56019, 0x4038000000000000, 0x413d9ef5bf4c1283),
        (0x3fe8ef6b22f691b2, 0x4077d00000000000, 0x375d832ef37303ff),
        (0x3fed7d74e25c7dcb, 0x4077e00000000000, 0x3d1fa5afec98e910),
        (0x3ff0450be0bac7ee, 0x4074500000000000, 0x406c99c533ba1b28),
        (0x3ff89c31ae6c9da4, 0x4078500000000000, 0x4f08eb88e2214652),
        (0x3ff9b21271304322, 0x4073c00000000000, 0x4d6f56edbbc95b0a),
        (0x3ff6eb178db70fca, 0x4071500000000000, 0x48e856490bc44491),
        (0x3fe66831e9f77bf9, 0x405a800000000000, 0x3c86ad19385061a3),
        (0x3feba325b7976a15, 0x4079000000000000, 0x3aa55fc383e75ef1),
        (0x3ff45170b4efba41, 0x4069000000000000, 0x443ead53802f8fe7),
        (0x3ffd46f3a919c7c6, 0x4057800000000000, 0x450eb2fc8cec90f7),
        (0x3ffad9d10dff7a29, 0x3ffb333333333333, 0x40034a0a0f744e41),
        (0x3ff6ba8278ec58ed, 0x3ffb333333333333, 0x3ffd0f3b0fdf479f),
        (0x3ff278b43dbd2d11, 0x3ffb333333333333, 0x3ff46ce45677c1a2),
        (0x3fff9a93d180d31e, 0x3ffb333333333333, 0x400972883084a9f1),
        (0x3ff14b93fcab9776, 0x3ffb333333333333, 0x3ff243871039d879),
        (0x3fe0f8f20e44133c, 0x40266c0b8a7a06e8, 0x3f4ac8a0d1791d39),
        (0x3ff66e969bec6d93, 0x4027f6ed9c44d1b7, 0x404caa1562d4d2eb),
        (0x3ffdf4d4a830fb8c, 0x4021748aa7be62e7, 0x406dc9cacf011389),
        (0x3fe8afb8230c61d6, 0x3fda26a4359ea066, 0x3fecc7e324105ab7),
        (0x3fe7b9e020ff6485, 0x3ff2b150d5f69d08, 0x3fe68fa6be9799ea),
    ];

    #[test]
    fn a_power_is_within_one_unit_of_the_nearest_double() {
        for power in [super::power(), Power::Portable] {
            for (x, y, nearest) in NEAREST {
                let (x, y) = (f64::from_bits(x), f64::from_bits(y));
                let units = power.of(x, y).to_bits().abs_diff(nearest);
                assert!(units <= 1, "{x:e}^{y} by {power:?}: {units} units off");
            }
        }
    }

    /// The bits of `x` and of the doubles nearest to `x^3` and `x^4`, computed
    /// in exact fractions; `x` from 2^-229 to 2^255.
    const PRODUCTS: &[(u64, u64, u64)] = &[
        (0x4014cccccccccccd, 0x40619374bc6a7efa, 0x4086d94af4f0d846),
        (0xc014cccccccccccd, 0xc0619374bc6a7efa, 0x4086d94af4f0d846),
        (0x3fb999999999999a, 0x3f50624dd2f1a9fd, 0x3f1a36e2eb1c432e),
        (0xbffb333333333333, 0xc013a6e978d4fdf3, 0x4020b4467381d7db),
        (0x3fd5555555555555, 0x3fa2f684bda12f67, 0x3f8948b0fcd6e9df),
        (0x3ff0000000000001, 0x3ff0000000000003, 0x3ff0000000000004),
        (0x3fffffffffffffff, 0x401ffffffffffffd, 0x402ffffffffffffc),
        (0x31a3ceb3ff2f6ea1, 0x150e5b237b32738e, 0x06c2ca328570c412),
        (0xb1a5eb561bd4f6b8, 0x9514919d2c3b8796, 0x06cc2da7b0fc19d5),
        (0x34ba02f34b296572, 0x1e512fd87f9f0dcc, 0x131bf0eb21d73af6),
        (0xbc39b0892206bdf4, 0xb4d08e7eaaa72a59, 0x311a9553434cbd5e),
        (0x3fc42650651a0072, 0x3f6ff4f1c3914ee0, 0x3f441f5a42a6894d),
        (0xbff3116243fdc528, 0xbffb14ce1374a5d0, 0x40002310924906d1),
        (0xbff8a7d43bac44ac, 0xc00d46094737bc54, 0x40168e0e9c69a84e),
        (0x3ff65aa9c94733f0, 0x4005d146c66ffab2, 0x400e7b6203e7df2f),
        (0x4003b5f3d9450c74, 0x402de9e5ee217504, 0x40426cf775337e39),
        (0xc27de38379da071b, 0xc79a132ae5edfa57, 0x4a285ac1fa707ae1),
        (0x477bdc2ae807c150, 0x56951e1bb3308d6d, 0x5e2262b2ae44a74b),
        (0x4c728ce6f38436c1, 0x6578ef836868f36e, 0x71fce90b81cc4e26),
        (0x4fd4d1fe098f6630, 0x6fa1a0a1a3b7f40f, 0x7f86f0242c9ee225),
        (0xcfdd2d5845bb2662, 0xefb841a84a2b0940, 0x7fa61ddfc1498885),
        (0x31a0000000000000, 0x1500000000000000, 0x06b0000000000000),
        (0x4fe0000000000000, 0x6fc0000000000000, 0x7fb0000000000000),
    ];

    #[test]
    fn a_third_and_a_fourth_power_are_the_nearest_doubles() {
        for &(x, third, fourth) in PRODUCTS {
            let x = f64::from_bits(x);
            assert!(has_exact_products(x), "{x:e}");
            assert_eq!(cube(x).to_bits(), third, "{x:e}^3");
            assert_eq!(fourth_power(x).to_bits(), fourth, "{x:e}^4");
        }
        for x in [
            LEAST.next_down(),
            GREATEST.next_up(),
            0.0,
            f64::INFINITY,
            f64::NAN,
        ] {
            assert!(!has_exact_products(x) && !has_exact_products(-x), "{x:e}");
        }
    }

    /// The two ways to the error of a product give the same bits, for the
    /// products that [`cube()`] and [`fourth_power()`] take. `mul_add()` calls a
    /// function that gives the instruction's result where a CPU lacks it.
    #[test]
    fn the_split_and_the_fused_error_of_a_product_are_the_same() {
        let mut state = 0x9e37_79b9_7f4a_7c15u64;
        for i in 0..200_000u64 {
            state ^= state << 13;
            state ^= state >> 7;
            state ^= state << 17;
            // Any sign and fraction, with each exponent from -229 to 254.
            let exponent = 1023 - 229 + i % 484;
            let x = f64::from_bits((state & !(0x7ff << 52)) | (exponent << 52));
            let h = x * x;
            for (a, b) in [(x, x), (h, x), (h, h)] {
                let (p, e) = product_fused(a, b);
                let (q, f) = product_split(a, b);
                assert_eq!(p.to_bits(), q.to_bits(), "{a:e} * {b:e}");
                assert_eq!(e.to_bits(), f.to_bits(), "{a:e} * {b:e}");
            }
        }
    }

    #[test]
    fn the_power_of_the_platform_is_the_one_that_the_host_gives() {
        // Within one unit of the nearest double, so that a test that runs at
        // the same time passes with it.
        extern "C" fn host(x: f64, y: f64) -> f64 {
            libm::pow(x, y)
        }
        set_host_power(host);
        assert!(matches!(power(), Power::Host(_) | Power::Portable));
        assert_eq!(Power::Host(host).of(3.0, 4.0), 81.0);
        HOST_POWER.store(std::ptr::null_mut(), Ordering::Release);
    }
}

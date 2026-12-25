//! The library of the powers, exponentials, and logarithms of R8's expressions.
//!
//! The platform's library, by default, gives the results of R on the same
//! machine, which may differ in their last bit between platforms; the
//! portable one, the crate `libm`, gives the same bits on every platform and in
//! every host. The host sets the library of a session ([`set_library()`]),
//! and every thread of a call reads it.
//!
//! spec: R8/raven#the-reviews-fixes-of-2026-11-28

use std::sync::atomic::{AtomicU8, Ordering};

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

/// `x` to the power `y`.
pub fn pow(x: f64, y: f64) -> f64 {
    match library() {
        MathLibrary::Platform => x.powf(y),
        MathLibrary::Portable => libm::pow(x, y),
    }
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
/// On Windows with the GNU toolchain, `exp()`, `log()`, and `pow()` compute on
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

#[cfg(test)]
mod tests {
    use super::*;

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
}

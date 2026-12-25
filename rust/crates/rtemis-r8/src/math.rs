//! The library of the powers, exponentials, and logarithms of R8's expressions.
//!
//! The platform's library, by default, gives the results of R on the same
//! machine, which may differ in their last bit between platforms; the
//! portable one, the crate `libm`, gives the same bits on every platform and in
//! every host. R computes `x^3` and `x^4` by products, whose last bits may
//! differ from the power of either library, which is nearer to the exact one.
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

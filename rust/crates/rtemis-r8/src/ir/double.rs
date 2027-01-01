//! A double of the IR: an `f64` compared and hashed by its bits.

use std::fmt;
use std::hash::{Hash, Hasher};

/// The bits of the one NaN that a [`Double`] holds: the quiet NaN of
/// positive sign and zero payload, `f64::NAN`.
const QUIET_NAN: u64 = 0x7FF8_0000_0000_0000;

/// A double of the IR, equal to another and hashed by its bits, so that a
/// type that holds one derives `Eq` and `Hash`: `-0.0` and `0.0` are two
/// doubles, and every NaN that a constructor gives is one. The equality of
/// R8's values ([`crate::equal`]) reads a double as a number, and takes
/// `-0.0` as `0.0`.
///
/// Its three constructors decide its form. [`Double::of_expression`] holds a
/// constant of an expression, such as a rule's: any number, an infinity, or NaN, `-0.0`
/// held as `0.0`, so that one number has one form. [`Double::constant`] holds the same
/// for a place that takes finite numbers alone; the bounds and the admitted values of a
/// [`super::DoubleType`] are `f64`s, as that type states. [`Double::value`] holds a value,
/// such as a default: `-0.0` kept, which equality, the hash, and documents
/// take as zero, and every NaN held as the quiet NaN of `f64::NAN`. Whether a
/// type admits a NaN or an infinity is its validator's check.
#[derive(Clone, Copy)]
pub struct Double(f64);

/// Why a number is no constant of the IR, which [`Double::constant`] refuses.
/// Its text is that of a number in a value of `type_semi_structured()`, the
/// refusal that shows it ([`super::literal::Reason::Constant`]).
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
#[non_exhaustive]
pub enum ConstantError {
    /// The number is a NaN.
    Nan,
    /// The number is an infinity: `true` for the positive one.
    Infinite(bool),
}

impl fmt::Display for ConstantError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            ConstantError::Nan => f.write_str("type_semi_structured() does not admit NaN"),
            ConstantError::Infinite(true) => {
                f.write_str("type_semi_structured() does not admit Inf")
            }
            ConstantError::Infinite(false) => {
                f.write_str("type_semi_structured() does not admit -Inf")
            }
        }
    }
}

impl std::error::Error for ConstantError {}

impl Double {
    /// A constant of an expression: `x` as [`Double::value`] holds it, and `0.0` for
    /// `-0.0`.
    pub fn of_expression(x: f64) -> Double {
        // The sum of `-0.0` and `0.0` is `0.0`, and that of another number is the number.
        Double::value(x + 0.0)
    }

    /// A constant of a value of `type_semi_structured()`: `x` where it is
    /// finite, `0.0` for `-0.0`, and [`ConstantError`] for a NaN or an
    /// infinity.
    pub fn constant(x: f64) -> Result<Double, ConstantError> {
        if x.is_nan() {
            Err(ConstantError::Nan)
        } else if x.is_infinite() {
            Err(ConstantError::Infinite(x > 0.0))
        } else if x == 0.0 {
            Ok(Double(0.0))
        } else {
            Ok(Double(x))
        }
    }

    /// A value, such as a default: `x` with its sign, `-0.0` included, an
    /// infinity as itself, and every NaN as the quiet NaN of `f64::NAN`.
    pub fn value(x: f64) -> Double {
        if x.is_nan() {
            Double(f64::from_bits(QUIET_NAN))
        } else {
            Double(x)
        }
    }

    /// The number.
    pub fn get(self) -> f64 {
        self.0
    }

    /// The bits of the number, which equality and the hash compare.
    pub fn to_bits(self) -> u64 {
        self.0.to_bits()
    }

    /// The double of the bits `bits` where a constructor gives that form:
    /// where `bits` are those of [`Double::value`] of their number. A reader
    /// of a binary form takes the one encoding of each double through it.
    pub fn from_bits(bits: u64) -> Option<Double> {
        let x = f64::from_bits(bits);
        (Double::value(x).to_bits() == bits).then_some(Double(x))
    }
}

impl PartialEq for Double {
    fn eq(&self, other: &Self) -> bool {
        self.0.to_bits() == other.0.to_bits()
    }
}

impl Eq for Double {}

impl Hash for Double {
    fn hash<H: Hasher>(&self, state: &mut H) {
        self.0.to_bits().hash(state);
    }
}

impl fmt::Debug for Double {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt::Debug::fmt(&self.0, f)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::collections::hash_map::DefaultHasher;

    fn hash(d: Double) -> u64 {
        let mut h = DefaultHasher::new();
        d.hash(&mut h);
        h.finish()
    }

    #[test]
    fn a_constant_is_finite_and_writes_negative_zero_as_zero() {
        assert_eq!(Double::constant(1.5).unwrap().get(), 1.5);
        assert_eq!(Double::constant(-2.0).unwrap().get(), -2.0);
        let z = Double::constant(-0.0).unwrap();
        assert_eq!(z.to_bits(), 0.0f64.to_bits());
        assert_eq!(z, Double::constant(0.0).unwrap());
        assert_eq!(Double::constant(f64::NAN), Err(ConstantError::Nan));
        assert_eq!(
            Double::constant(f64::INFINITY),
            Err(ConstantError::Infinite(true))
        );
        assert_eq!(
            Double::constant(f64::NEG_INFINITY),
            Err(ConstantError::Infinite(false))
        );
        assert_eq!(
            ConstantError::Infinite(false).to_string(),
            "type_semi_structured() does not admit -Inf"
        );
    }

    #[test]
    fn a_constant_of_an_expression_is_any_double_with_one_zero_and_one_nan() {
        for x in [1.5, -2.0, f64::INFINITY, f64::NEG_INFINITY] {
            assert_eq!(Double::of_expression(x).get(), x);
        }
        assert_eq!(Double::of_expression(-0.0).to_bits(), 0);
        let nan = f64::from_bits(crate::abi::NA_DOUBLE_BITS);
        assert_eq!(Double::of_expression(nan).to_bits(), QUIET_NAN);
    }

    #[test]
    fn a_value_keeps_negative_zero_and_holds_one_nan() {
        let neg = Double::value(-0.0);
        assert_eq!(neg.to_bits(), (-0.0f64).to_bits());
        assert_ne!(neg, Double::value(0.0), "values differ by bits");
        assert_eq!(Double::value(f64::INFINITY).get(), f64::INFINITY);
        // R's `NA_real_`, a NaN of payload 1954, a negative NaN, and a
        // signaling NaN are one NaN.
        let na = f64::from_bits(crate::abi::NA_DOUBLE_BITS);
        let negative = f64::from_bits(0xFFF8_0000_0000_0000);
        let signaling = f64::from_bits(0x7FF0_0000_0000_0001);
        for x in [na, negative, signaling, f64::NAN] {
            let d = Double::value(x);
            assert_eq!(d.to_bits(), QUIET_NAN, "{:#x}", x.to_bits());
            assert_eq!(d, Double::value(f64::NAN), "two NaNs are equal");
        }
    }

    #[test]
    fn equality_and_the_hash_read_the_bits() {
        let pairs = [
            (Double::value(1.0), Double::value(1.0), true),
            (Double::value(-0.0), Double::value(0.0), false),
            (Double::value(f64::NAN), Double::value(-f64::NAN), true),
            (Double::value(0.1 + 0.2), Double::value(0.3), false),
        ];
        for (a, b, same) in pairs {
            assert_eq!(a == b, same, "{a:?} {b:?}");
            assert_eq!(hash(a) == hash(b), same, "{a:?} {b:?}");
        }
        // A set holds `-0.0` and `0.0` apart and every NaN once.
        let set: std::collections::HashSet<Double> = [-0.0, 0.0, f64::NAN, -f64::NAN]
            .into_iter()
            .map(Double::value)
            .collect();
        assert_eq!(set.len(), 3);
    }

    #[test]
    fn bits_read_back_only_in_their_one_form() {
        for d in [
            Double::value(2.5),
            Double::value(-0.0),
            Double::value(f64::NAN),
            Double::value(f64::NEG_INFINITY),
        ] {
            assert_eq!(Double::from_bits(d.to_bits()), Some(d));
        }
        assert_eq!(Double::from_bits(crate::abi::NA_DOUBLE_BITS), None);
        assert_eq!(Double::from_bits(0xFFF8_0000_0000_0000), None);
    }
}

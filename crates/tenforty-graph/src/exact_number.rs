use crate::canonical_float::CanonicalDecimal;
use crate::eval::EvalError;
use crate::exact::{is_positive_integer, is_signed_integer, RatioText, ScalarEncode};
use crate::exact_limits::{OperationSite, WorkMeter};
use crate::operation_math::Scalar;
use num_bigint::BigInt;
use num_rational::BigRational;
use num_traits::ToPrimitive;
use num_traits::{One, Zero};
use serde::Serializer;
use std::cmp::Ordering;

#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) struct Exact(BigRational);

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum NumberError {
    Invalid,
    Limit,
}

impl Exact {
    pub fn from_ratio(wire: &RatioText, meter: &WorkMeter) -> Result<Self, NumberError> {
        let digits = wire
            .n
            .strip_prefix('-')
            .unwrap_or(&wire.n)
            .len()
            .max(wire.d.len());
        let digits = u64::try_from(digits).map_err(|_| NumberError::Limit)?;
        if digits > meter.limits.integer_digits {
            return Err(NumberError::Limit);
        }
        if !is_signed_integer(&wire.n) || !is_positive_integer(&wire.d) {
            return Err(NumberError::Invalid);
        }
        let estimate = digits
            .checked_mul(3322)
            .ok_or(NumberError::Limit)?
            .div_ceil(1000);
        meter.charge_estimate(estimate).ok_or(NumberError::Limit)?;
        let numerator = wire.n.parse().map_err(|_| NumberError::Invalid)?;
        let denominator = wire.d.parse().map_err(|_| NumberError::Invalid)?;
        Self::normalize(numerator, denominator, meter)
    }

    pub fn from_decimal(decimal: CanonicalDecimal, meter: &WorkMeter) -> Result<Self, NumberError> {
        let power = decimal.power10.unsigned_abs();
        if power > meter.limits.decimal_exponent {
            return Err(NumberError::Limit);
        }
        let power_bits = (u64::from(power) * 3322).div_ceil(1000) + 1;
        let coefficient_bits = u64::from(u64::BITS - decimal.coefficient.leading_zeros());
        let estimate = if decimal.power10 >= 0 {
            power_bits
                .checked_add(coefficient_bits)
                .ok_or(NumberError::Limit)?
        } else {
            power_bits.max(coefficient_bits)
        };
        if estimate > meter.limits.value_bits {
            return Err(NumberError::Limit);
        }
        meter.charge_estimate(estimate).ok_or(NumberError::Limit)?;
        let coefficient = BigInt::from(decimal.coefficient);
        let coefficient = if decimal.negative {
            -coefficient
        } else {
            coefficient
        };
        let scale = BigInt::from(10u8).pow(u32::from(power));
        let (numerator, denominator) = if decimal.power10 >= 0 {
            (coefficient * scale, BigInt::one())
        } else {
            (coefficient, scale)
        };
        Self::normalize(numerator, denominator, meter)
    }

    pub fn normalize(
        numerator: BigInt,
        denominator: BigInt,
        meter: &WorkMeter,
    ) -> Result<Self, NumberError> {
        if denominator.sign() != num_bigint::Sign::Plus {
            return Err(NumberError::Invalid);
        }
        let width = numerator.bits().max(denominator.bits());
        if width > meter.limits.value_bits {
            return Err(NumberError::Limit);
        }
        meter.charge_estimate(width).ok_or(NumberError::Limit)?;
        Ok(Self(BigRational::new(numerator, denominator)))
    }

    /// An exact integer.
    #[cfg(any(feature = "python", feature = "wasm"))]
    pub fn from_integer(value: i64) -> Self {
        Self(BigRational::from_integer(BigInt::from(value)))
    }

    /// The whole number nearest, halves rounding up: floor(x + 1/2), the
    /// graph's `round` quantizer at a $1 step.
    #[cfg(feature = "python")]
    pub fn round_half_up(&self) -> BigInt {
        let half = BigRational::new(BigInt::one(), BigInt::from(2));
        (&self.0 + half).floor().to_integer()
    }

    /// The nearest binary64, ties to even; overflow is `float_overflow`.
    #[cfg(any(test, feature = "python", feature = "wasm"))]
    pub fn to_f64(&self, meter: &WorkMeter) -> Result<f64, &'static str> {
        // Conversion may align an operand to the IEEE subnormal range
        // before dividing and rounding the significand.
        self.bits()
            .checked_add(1076)
            .and_then(|bits| meter.charge_estimate(bits))
            .ok_or("resource_limit")?;
        self.0
            .to_f64()
            .filter(|number| number.is_finite())
            .ok_or("float_overflow")
    }

    pub fn wire(&self) -> RatioText {
        RatioText {
            n: self.0.numer().to_string(),
            d: self.0.denom().to_string(),
        }
    }

    pub fn is_negative(&self) -> bool {
        self.0.numer().sign() == num_bigint::Sign::Minus
    }

    pub fn valid_quantizer_step(&self) -> bool {
        self.0.is_integer() && self.0.numer().sign() == num_bigint::Sign::Plus
    }

    pub fn bits(&self) -> u64 {
        self.0.numer().bits().max(self.0.denom().bits())
    }

    fn meter<'a>(site: OperationSite<'a>) -> Result<&'a WorkMeter, EvalError> {
        site.meter.ok_or_else(|| site.limit())
    }

    fn charge(site: OperationSite<'_>, estimate: Option<u64>) -> Result<&WorkMeter, EvalError> {
        let meter = Self::meter(site)?;
        estimate
            .and_then(|bits| meter.charge_width(bits))
            .ok_or_else(|| site.limit())?;
        Ok(meter)
    }

    fn finish(
        result: BigRational,
        site: OperationSite<'_>,
        meter: &WorkMeter,
    ) -> Result<Self, EvalError> {
        let result = Self(result);
        if result.bits() > meter.limits.value_bits {
            return Err(site.limit());
        }
        Ok(result)
    }

    fn cross_width(&self, rhs: &Self) -> Option<u64> {
        Some(
            self.0
                .numer()
                .bits()
                .checked_add(rhs.0.denom().bits())?
                .max(rhs.0.numer().bits().checked_add(self.0.denom().bits())?),
        )
    }

    /// Both numerators, when both values are integers: an integer result is
    /// already in lowest terms, so the rational's gcd reduction can be skipped.
    fn integers<'a>(&'a self, rhs: &'a Self) -> Option<(&'a BigInt, &'a BigInt)> {
        (self.0.is_integer() && rhs.0.is_integer()).then(|| (self.0.numer(), rhs.0.numer()))
    }

    fn sum_width(&self, rhs: &Self) -> Option<u64> {
        Some(
            self.cross_width(rhs)?
                .checked_add(1)?
                .max(self.0.denom().bits().checked_add(rhs.0.denom().bits())?),
        )
    }
}

impl ScalarEncode for Exact {
    fn write_scalar<S: Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        self.wire().write_scalar(serializer)
    }
}

impl Scalar for Exact {
    fn safe_integer(&self) -> Option<i128> {
        let limit = crate::fact::INTEGER_LIMIT;
        self.0
            .is_integer()
            .then(|| self.0.numer().to_i128())
            .flatten()
            .filter(|integer| (-limit + 1..limit).contains(integer))
    }

    fn zero() -> Self {
        Self(BigRational::zero())
    }
    fn one() -> Self {
        Self(BigRational::one())
    }
    fn half() -> Self {
        Self(BigRational::new_raw(1.into(), 2.into()))
    }

    fn add(&self, other: &Self, site: OperationSite<'_>) -> Result<Self, EvalError> {
        let meter = Self::charge(site, self.sum_width(other))?;
        let sum = match self.integers(other) {
            Some((left, right)) => BigRational::from_integer(left + right),
            None => &self.0 + &other.0,
        };
        Self::finish(sum, site, meter)
    }

    fn sub(&self, other: &Self, site: OperationSite<'_>) -> Result<Self, EvalError> {
        let meter = Self::charge(site, self.sum_width(other))?;
        let difference = match self.integers(other) {
            Some((left, right)) => BigRational::from_integer(left - right),
            None => &self.0 - &other.0,
        };
        Self::finish(difference, site, meter)
    }

    fn mul(&self, other: &Self, site: OperationSite<'_>) -> Result<Self, EvalError> {
        let bound = self
            .0
            .numer()
            .bits()
            .checked_add(other.0.numer().bits())
            .zip(self.0.denom().bits().checked_add(other.0.denom().bits()))
            .map(|(numerator, denominator)| numerator.max(denominator));
        let meter = Self::charge(site, bound)?;
        let product = match self.integers(other) {
            Some((left, right)) => BigRational::from_integer(left * right),
            None => &self.0 * &other.0,
        };
        Self::finish(product, site, meter)
    }

    fn quotient(&self, other: &Self, site: OperationSite<'_>) -> Result<Self, EvalError> {
        let meter = Self::charge(site, self.cross_width(other))?;
        if other.0.is_zero() {
            return Err(EvalError::DivisionByZero(site.node));
        }
        Self::finish(&self.0 / &other.0, site, meter)
    }

    fn neg(&self, site: OperationSite<'_>) -> Result<Self, EvalError> {
        let meter = Self::charge(site, Some(self.bits()))?;
        Self::finish(-&self.0, site, meter)
    }

    fn floor(&self, site: OperationSite<'_>) -> Result<Self, EvalError> {
        let meter = Self::charge(site, self.bits().checked_add(1))?;
        Self::finish(self.0.floor(), site, meter)
    }

    fn compare(
        &self,
        other: &Self,
        site: OperationSite<'_>,
    ) -> Result<Option<Ordering>, EvalError> {
        Self::charge(site, self.cross_width(other))?;
        Ok(Some(self.0.cmp(&other.0)))
    }

    fn is_finite(&self) -> bool {
        true
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::exact_limits::ExactLimits;

    /// Integer operands take a shortcut past the gcd; the result must be the
    /// value, numerator and denominator the general rational arithmetic gives.
    #[test]
    fn integer_shortcut_matches_the_reduced_rational() {
        let limits = ExactLimits::default();
        let meter = WorkMeter::new(limits, limits.eval_work);
        let site = OperationSite {
            node: 0,
            meter: Some(&meter),
        };
        let values = [-1_000_003_i64, -12, -1, 0, 1, 2, 7, 100, 4_096, i64::MAX];
        for &left in &values {
            for &right in &values {
                let exact = |value: i64| Exact(BigRational::from_integer(BigInt::from(value)));
                let (a, b) = (exact(left), exact(right));
                let general = [&a.0 + &b.0, &a.0 - &b.0, &a.0 * &b.0];
                let shortcut = [
                    a.add(&b, site).unwrap(),
                    a.sub(&b, site).unwrap(),
                    a.mul(&b, site).unwrap(),
                ];
                for (general, shortcut) in general.iter().zip(&shortcut) {
                    assert_eq!(shortcut.0.numer(), general.numer(), "{left} {right}");
                    assert_eq!(shortcut.0.denom(), general.denom(), "{left} {right}");
                }
            }
        }
    }
}

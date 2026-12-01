#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(crate) struct CanonicalDecimal {
    pub(crate) negative: bool,
    pub(crate) coefficient: u64,
    pub(crate) power10: i16,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(crate) struct NonFiniteFloat;

/// Converts a finite binary64 to its canonical shortest round-trip decimal.
/// Ryu chooses the closest candidate, with an even coefficient at a tie.
/// The coefficient has at most 17 digits and no trailing zeros.
pub(crate) fn canonical_f64_decimal(value: f64) -> Result<CanonicalDecimal, NonFiniteFloat> {
    if !value.is_finite() {
        return Err(NonFiniteFloat);
    }
    if value == 0.0 {
        return Ok(CanonicalDecimal {
            negative: false,
            coefficient: 0,
            power10: 0,
        });
    }

    let mut buffer = ryu::Buffer::new();
    let text = buffer.format_finite(value.abs());
    let (mantissa, exponent) = text
        .split_once('e')
        .map_or((text, 0), |(mantissa, exponent)| {
            (
                mantissa,
                exponent.parse::<i16>().expect("Ryu binary64 exponent"),
            )
        });
    let fractional_digits = mantissa
        .split_once('.')
        .map_or(0, |(_, fraction)| fraction.len() as i16);
    let significant = mantissa.trim_end_matches(['0', '.']);
    let trailing_zeros = mantissa[significant.len()..]
        .bytes()
        .filter(|&byte| byte == b'0')
        .count() as i16;
    let coefficient = significant
        .bytes()
        .filter(|&byte| byte != b'.')
        .fold(0, |coefficient, byte| {
            coefficient * 10 + u64::from(byte - b'0')
        });

    Ok(CanonicalDecimal {
        negative: value.is_sign_negative(),
        coefficient,
        power10: exponent - fractional_digits + trailing_zeros,
    })
}

#[cfg(test)]
mod tests {
    use super::{canonical_f64_decimal, CanonicalDecimal, NonFiniteFloat};

    fn assert_decimal(value: f64, negative: bool, coefficient: u64, power10: i16) {
        assert_eq!(
            canonical_f64_decimal(value),
            Ok(CanonicalDecimal {
                negative,
                coefficient,
                power10,
            }),
            "binary64 {:#018x}",
            value.to_bits()
        );
    }

    #[test]
    fn normalizes_sign_zero_and_trailing_zeros() {
        for (value, negative, coefficient, power10) in [
            (0.0, false, 0, 0),
            (-0.0, false, 0, 0),
            (-0.25, true, 25, -2),
            (1_000.0, false, 1, 3),
            (1e16, false, 1, 16),
            (0.000_012_3, false, 123, -7),
            (1e-300, false, 1, -300),
            (-1e300, true, 1, 300),
        ] {
            assert_decimal(value, negative, coefficient, power10);
        }
    }

    #[test]
    fn selects_shortest_candidates_at_binary64_and_decimal_boundaries() {
        // Each coefficient and scale was derived by searching the exact dyadic
        // rounding interval for the fewest decimal digits, then minimizing its
        // distance to the binary value. Neither Rust nor a formatter supplied
        // the expected values.
        for (bits, coefficient, power10) in [
            (0x0000_0000_0000_0001, 5, -324),
            (0x000f_ffff_ffff_ffff, 2_225_073_858_507_201, -323),
            (0x0010_0000_0000_0000, 22_250_738_585_072_014, -324),
            (0x0010_0000_0000_0001, 2_225_073_858_507_202, -323),
            (0x7fef_ffff_ffff_ffff, 17_976_931_348_623_157, 292),
            (0x3fb9_9999_9999_9999, 9_999_999_999_999_999, -17),
            (0x3fb9_9999_9999_999a, 1, -1),
            (0x3fb9_9999_9999_999b, 10_000_000_000_000_002, -17),
            (0x3fd3_3333_3333_3334, 30_000_000_000_000_004, -17),
        ] {
            let value = f64::from_bits(bits);
            assert_decimal(value, false, coefficient, power10);
            assert_decimal(-value, true, coefficient, power10);
        }
    }

    #[test]
    fn chooses_the_even_coefficient_at_an_exact_decimal_distance_tie() {
        // Exact value 1000000000000.03125, midpoint distance 1/16384.
        // The last digits 0312 and 0313 are equally close, 1/20000 away.
        // The nearest 16-digit candidates are outside the interval.
        let tie = f64::from_bits(0x426d_1a94_a200_0100);
        assert_decimal(tie, false, 10_000_000_000_000_312, -4);
        assert_decimal(-tie, true, 10_000_000_000_000_312, -4);
    }

    #[test]
    fn rejects_infinities_and_nan_payloads() {
        for value in [
            f64::INFINITY,
            f64::NEG_INFINITY,
            f64::NAN,
            f64::from_bits(0x7ff0_0000_0000_0001),
            f64::from_bits(0xfff8_0000_0000_0001),
        ] {
            assert_eq!(canonical_f64_decimal(value), Err(NonFiniteFloat));
        }
    }

    #[test]
    fn sampled_binary64_words_round_trip_with_bounded_coefficients() {
        let mut bits = 0x31a1_485c_d1c0_75b7_u64;
        for _ in 0..8_192 {
            bits ^= bits << 13;
            bits ^= bits >> 7;
            bits ^= bits << 17;
            let value = f64::from_bits(bits);
            if !value.is_finite() {
                assert_eq!(canonical_f64_decimal(value), Err(NonFiniteFloat));
                continue;
            }

            let decimal = canonical_f64_decimal(value).unwrap();
            assert!(decimal.coefficient < 100_000_000_000_000_000);
            assert_ne!(decimal.coefficient % 10, 0);
            let sign = if decimal.negative { "-" } else { "" };
            let text = format!("{sign}{}e{}", decimal.coefficient, decimal.power10);
            assert_eq!(
                text.parse::<f64>().unwrap().to_bits(),
                bits,
                "decimal {text}, original binary64 {bits:#018x}"
            );
        }
    }
}

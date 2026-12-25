//! The legal search range of a natural solve beside special-rate gains.
use super::*;

const SHORT_TERM_GAIN: &str = "short_term_capital_gains";
const LONG_TERM_GAIN: &str = "long_term_capital_gains";
const SPECIAL_GAIN_PARTS: [&str; 2] = ["collectibles_gain", "unrecaptured_section_1250_gain"];

/// Refuse a search domain that reaches amounts the public model refuses.
///
/// collectibles_gain and unrecaptured_section_1250_gain are parts of
/// long_term_capital_gains, and neither may be positive beside a short-term
/// loss. On a special part's axis the upper end may not pass the long-term
/// gain less the other part, nor 0 beside a short-term loss. When the parts'
/// sum is positive, the short-term total may not go below 0 and the
/// long-term total may not go below the sum; with both parts zero the signed
/// totals keep their whole domain. Amounts are read as the model reads them
/// (the canonical shortest decimal of each float); an absent amount is zero.
#[cfg_attr(not(feature = "python"), allow(dead_code))]
pub(super) fn check_special_gain_domain(
    raw: &[(&str, Amount)],
    axis: &str,
    lower: f64,
    upper: f64,
    site: OperationSite<'_>,
    meter: &WorkMeter,
) -> Result<(), Failure> {
    let read = |name: &str| -> Result<Exact, Failure> {
        raw.iter()
            .find(|(raw_name, _)| *raw_name == name)
            .map_or(Ok(Exact::zero()), |(_, amount)| amount.read(site, meter))
    };
    if let Some(other) = SPECIAL_GAIN_PARTS
        .iter()
        .find(|&&part| part != axis)
        .filter(|_| SPECIAL_GAIN_PARTS.contains(&axis))
    {
        if upper > 0.0 {
            let upper = candidate(upper, site, meter)?;
            let loss = read(SHORT_TERM_GAIN)?.lt(&Exact::zero(), site)?;
            let room = read(LONG_TERM_GAIN)?.sub(&read(other)?, site)?;
            if loss || room.lt(&upper, site)? {
                return Err(invalid("invalid_config"));
            }
        }
        return Ok(());
    }
    let special = read(SPECIAL_GAIN_PARTS[0])?.add(&read(SPECIAL_GAIN_PARTS[1])?, site)?;
    if !Exact::zero().lt(&special, site)? {
        return Ok(());
    }
    let floor = match axis {
        SHORT_TERM_GAIN => Exact::zero(),
        LONG_TERM_GAIN => special,
        _ => return Ok(()),
    };
    if candidate(lower, site, meter)?.lt(&floor, site)? {
        return Err(invalid("invalid_config"));
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::exact_limits::ExactLimits;

    fn amount(value: f64) -> Amount {
        Amount::F64 {
            bits: format!("{:016x}", value.to_bits()),
        }
    }

    fn check(raw: &[(&str, f64)], axis: &str, lower: f64, upper: f64) -> bool {
        let limits = ExactLimits::default();
        let meter = WorkMeter::new(limits, limits.eval_work);
        let site = OperationSite {
            node: 0,
            meter: Some(&meter),
        };
        let raw: Vec<_> = raw
            .iter()
            .map(|&(name, value)| (name, amount(value)))
            .collect();
        check_special_gain_domain(&raw, axis, lower, upper, site, &meter).is_ok()
    }

    const COLLECTIBLES: &str = "collectibles_gain";
    const UNRECAPTURED: &str = "unrecaptured_section_1250_gain";

    #[test]
    fn short_term_loss_is_refused_beside_either_part() {
        for part in [COLLECTIBLES, UNRECAPTURED] {
            let raw = [(LONG_TERM_GAIN, 100_000.0), (part, 40_000.0)];
            assert!(!check(&raw, SHORT_TERM_GAIN, -1000.0, -1000.0));
            assert!(!check(&raw, SHORT_TERM_GAIN, -0.01, 50_000.0));
            assert!(check(&raw, SHORT_TERM_GAIN, 0.0, 50_000.0));
        }
    }

    #[test]
    fn long_term_gain_stops_at_the_parts() {
        for part in [COLLECTIBLES, UNRECAPTURED] {
            let raw = [(part, 40_000.0)];
            assert!(!check(&raw, LONG_TERM_GAIN, 39_999.99, 100_000.0));
            assert!(!check(&raw, LONG_TERM_GAIN, -1000.0, 100_000.0));
            assert!(check(&raw, LONG_TERM_GAIN, 40_000.0, 100_000.0));
        }
        let both = [(COLLECTIBLES, 0.16), (UNRECAPTURED, 1.48)];
        assert!(check(&both, LONG_TERM_GAIN, 1.64, 10.0));
    }

    #[test]
    fn signed_totals_keep_their_domain_with_no_part() {
        for raw in [&[][..], &[(COLLECTIBLES, 0.0), (UNRECAPTURED, 0.0)][..]] {
            assert!(check(raw, LONG_TERM_GAIN, -1000.0, -1000.0));
            assert!(check(raw, SHORT_TERM_GAIN, -1000.0, 1000.0));
        }
    }

    #[test]
    fn a_part_stops_at_the_long_term_gain_less_the_other() {
        let raw = [(LONG_TERM_GAIN, 100_000.0), (UNRECAPTURED, 30_000.0)];
        assert!(check(&raw, COLLECTIBLES, 0.0, 70_000.0));
        assert!(!check(&raw, COLLECTIBLES, 0.0, 70_000.01));
        let loss = [(LONG_TERM_GAIN, 100_000.0), (SHORT_TERM_GAIN, -1.0)];
        assert!(check(&loss, COLLECTIBLES, 0.0, 0.0));
        assert!(!check(&loss, COLLECTIBLES, 0.0, 1.0));
    }
}

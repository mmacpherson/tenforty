use super::{Config, Failure};

#[derive(Clone, Copy)]
pub(super) enum Coordinates {
    Binary64,
    #[cfg(any(test, feature = "python"))]
    Cents,
}

impl Coordinates {
    pub(super) fn validate(self, config: &Config) -> Result<(), Failure> {
        match self {
            Self::Binary64 => Ok(()),
            #[cfg(any(test, feature = "python"))]
            Self::Cents => {
                // At most 500 million cents. Both endpoints and their sum in
                // cents are exact integers below 2^53. Recovering cents from
                // the canonical dollar float costs much less than half a cent.
                let on_grid = |x: f64| (0.0..=5_000_000.0).contains(&x) && self.probe(x) == x;
                if !matches!(config.mode, super::Mode::Discover | super::Mode::Bisection)
                    || !on_grid(config.seed)
                    || !config.lower.is_some_and(on_grid)
                    || !config.upper.is_some_and(on_grid)
                {
                    return Err(super::invalid("invalid_config"));
                }
                Ok(())
            }
        }
    }

    // Canonicalize generated probes before evaluation. A trial and its
    // reported endpoint must always refer to the very same coordinate.
    pub(super) fn probe(self, value: f64) -> f64 {
        match self {
            Self::Binary64 => value,
            #[cfg(any(test, feature = "python"))]
            Self::Cents => (value * 100.0).round() / 100.0,
        }
    }

    pub(super) fn interior(self, lower: f64, upper: f64) -> Option<f64> {
        match self {
            Self::Binary64 => {
                let adjacent = lower.next_up();
                if adjacent >= upper {
                    return None;
                }
                let midpoint = lower.midpoint(upper);
                Some(if midpoint > lower && midpoint < upper {
                    midpoint
                } else {
                    adjacent
                })
            }
            #[cfg(any(test, feature = "python"))]
            Self::Cents => {
                let lo = (lower * 100.0).round();
                let hi = (upper * 100.0).round();
                (hi - lo > 1.0).then(|| (lo + hi).div_euclid(2.0) / 100.0)
            }
        }
    }
}

use crate::eval::EvalError;
use crate::graph::NodeId;
use serde::Deserialize;
use std::cell::Cell;

#[derive(Debug, Clone, Copy, Deserialize)]
#[serde(default, deny_unknown_fields)]
pub(crate) struct ExactLimits {
    pub graph_bytes: usize,
    pub integer_digits: u64,
    pub value_bits: u64,
    /// Width cap for arithmetic intermediates. Load/set use raw value bits.
    pub intermediate_bits: u64,
    pub decimal_exponent: u16,
    pub load_work: u64,
    pub set_work: u64,
    pub eval_work: u64,
    pub depth: usize,
}

impl Default for ExactLimits {
    fn default() -> Self {
        Self {
            graph_bytes: 16 * 1024 * 1024,
            integer_digits: 1234,
            value_bits: 4096,
            intermediate_bits: 8193,
            decimal_exponent: 4096,
            load_work: 1 << 34,
            set_work: 1 << 31,
            eval_work: 1 << 32,
            depth: 512,
        }
    }
}

pub(crate) struct WorkMeter {
    pub limits: ExactLimits,
    remaining: Cell<u64>,
    #[cfg(any(
        test,
        feature = "python",
        all(target_arch = "wasm32", feature = "exact-runtime-qa")
    ))]
    allowance: u64,
}

impl WorkMeter {
    #[cfg(any(
        test,
        feature = "python",
        feature = "wasm",
        all(target_arch = "wasm32", feature = "exact-runtime-qa")
    ))]
    pub fn new(limits: ExactLimits, allowance: u64) -> Self {
        Self {
            limits,
            remaining: Cell::new(allowance),
            #[cfg(any(
                test,
                feature = "python",
                all(target_arch = "wasm32", feature = "exact-runtime-qa")
            ))]
            allowance,
        }
    }

    pub fn charge(&self, work: u64) -> Option<()> {
        let remaining = self.remaining.get().checked_sub(work)?;
        self.remaining.set(remaining);
        Some(())
    }

    #[cfg(any(
        test,
        feature = "python",
        feature = "wasm",
        all(target_arch = "wasm32", feature = "exact-runtime-qa")
    ))]
    pub fn charge_width(&self, bits: u64) -> Option<()> {
        if bits > self.limits.intermediate_bits {
            return None;
        }
        self.charge_estimate(bits)
    }

    #[cfg(any(
        test,
        feature = "python",
        feature = "wasm",
        all(target_arch = "wasm32", feature = "exact-runtime-qa")
    ))]
    pub fn charge_estimate(&self, bits: u64) -> Option<()> {
        let limbs = bits.div_ceil(64).checked_add(1)?;
        let work = 8u64
            .checked_mul(bits.checked_add(1)?)?
            .checked_mul(limbs.checked_mul(limbs)?)?;
        self.charge(work)
    }

    #[cfg(any(
        test,
        feature = "python",
        all(target_arch = "wasm32", feature = "exact-runtime-qa")
    ))]
    pub fn spent(&self) -> u64 {
        self.allowance - self.remaining.get()
    }
}

#[derive(Clone, Copy)]
pub(crate) struct OperationSite<'a> {
    pub node: NodeId,
    #[cfg_attr(
        not(any(
            test,
            feature = "python",
            feature = "wasm",
            all(target_arch = "wasm32", feature = "exact-runtime-qa")
        )),
        allow(dead_code)
    )]
    pub meter: Option<&'a WorkMeter>,
}

impl OperationSite<'static> {
    pub fn unmetered(node: NodeId) -> Self {
        Self { node, meter: None }
    }
}

impl OperationSite<'_> {
    pub fn limit(self) -> EvalError {
        EvalError::ResourceLimit(self.node)
    }
}

#[cfg(any(
    test,
    feature = "python",
    feature = "wasm",
    all(target_arch = "wasm32", feature = "exact-runtime-qa")
))]
impl ExactLimits {
    pub fn valid(self) -> bool {
        let maximum = Self::default();
        self.graph_bytes <= maximum.graph_bytes
            && self.integer_digits <= maximum.integer_digits
            && (1..=maximum.value_bits).contains(&self.value_bits)
            && self.intermediate_bits <= maximum.intermediate_bits
            && self.decimal_exponent <= maximum.decimal_exponent
            && self.load_work <= maximum.load_work
            && self.set_work <= maximum.set_work
            && self.eval_work <= maximum.eval_work
            && self.depth <= maximum.depth
    }
}

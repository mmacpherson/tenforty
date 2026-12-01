use crate::canonical_float::canonical_f64_decimal;
use crate::eval::{EvalError, EvaluationGraph, Runtime};
#[cfg(test)]
use crate::exact::RatioText;
use crate::exact_graph::{ExactGraph, ExactGraphData};
use crate::exact_limits::{ExactLimits, WorkMeter};
use crate::exact_number::{Exact, NumberError};
use crate::graph::{Bracket, FilingStatus, NodeId, Op, TableId};
use crate::operations::{BracketView, Tables};
use std::collections::HashMap;

impl BracketView<Exact> for Bracket<Exact, Option<Exact>> {
    fn threshold(&self) -> Option<&Exact> {
        self.threshold.as_ref()
    }

    fn rate(&self) -> &Exact {
        &self.rate
    }
}

impl Tables<Exact> for ExactGraphData {
    type Bracket = Bracket<Exact, Option<Exact>>;

    fn brackets(&self, status: FilingStatus, table: &TableId) -> Option<&[Self::Bracket]> {
        self.tables
            .get(table)
            .map(|table| table.brackets.get(status).as_slice())
    }
}

impl EvaluationGraph<Exact> for ExactGraphData {
    const METERED: bool = true;
    fn validate_active(_: &Op<Exact>, _: NodeId) -> Result<(), EvalError> {
        // The bounded loader validates every exact operation before execution.
        Ok(())
    }
}

#[cfg(any(test, all(target_arch = "wasm32", feature = "exact-runtime-qa")))]
#[derive(Debug, thiserror::Error)]
#[error("{kind} at {node:?} for {name}")]
pub(crate) struct SetError {
    pub kind: &'static str,
    pub node: Option<NodeId>,
    pub name: String,
}

pub(crate) struct ExactRuntime<'g> {
    graph: &'g ExactGraph,
    status: FilingStatus,
    limits: ExactLimits,
    inputs: HashMap<NodeId, Exact>,
}

#[cfg(any(test, all(target_arch = "wasm32", feature = "exact-runtime-qa")))]
pub(crate) struct Evaluation {
    pub result: Result<Vec<Exact>, EvalError>,
    pub requests: Option<Vec<NodeId>>,
    pub cache: Vec<NodeId>,
    pub work: u64,
    pub peak_value_bits: u64,
}

impl<'g> ExactRuntime<'g> {
    pub fn new(graph: &'g ExactGraph, status: FilingStatus) -> Self {
        Self {
            graph,
            status,
            limits: graph.limits,
            inputs: HashMap::new(),
        }
    }

    #[cfg(test)]
    pub fn set_ratio(&mut self, name: &str, ratio: &RatioText) -> Result<(), SetError> {
        self.set_value(name, |meter| {
            Exact::from_ratio(ratio, meter).map_err(|error| match error {
                NumberError::Invalid => "invalid_scalar",
                NumberError::Limit => "resource_limit",
            })
        })
    }

    #[cfg(any(test, all(target_arch = "wasm32", feature = "exact-runtime-qa")))]
    pub fn set_f64(&mut self, name: &str, value: f64) -> Result<(), SetError> {
        self.set_value(name, |meter| convert_f64(value, meter))
    }

    #[cfg(any(test, all(target_arch = "wasm32", feature = "exact-runtime-qa")))]
    fn set_value(
        &mut self,
        name: &str,
        read: impl FnOnce(&WorkMeter) -> Result<Exact, &'static str>,
    ) -> Result<(), SetError> {
        let id = self
            .graph
            .data
            .node_id_by_name(name)
            .ok_or_else(|| SetError {
                kind: "unknown_input",
                node: None,
                name: name.to_string(),
            })?;
        let meter = WorkMeter::new(self.limits, self.limits.set_work);
        let value = read(&meter).map_err(|kind| SetError {
            kind,
            node: Some(id),
            name: name.to_string(),
        })?;
        if self.graph.data.has_fact_schema() {
            self.graph
                .data
                .validate_set(id, &value)
                .map_err(|error| SetError {
                    kind: match error {
                        EvalError::StubWrite { .. } => "stub_write",
                        EvalError::FactValueDomain { .. } => "fact_value_domain",
                        _ => "non_writable_node",
                    },
                    node: Some(id),
                    name: name.to_owned(),
                })?;
        }
        self.inputs.insert(id, value);
        Ok(())
    }

    #[cfg(any(test, all(target_arch = "wasm32", feature = "exact-runtime-qa")))]
    pub fn evaluate(&self, outputs: &[NodeId], trace: bool) -> Evaluation {
        let meter = WorkMeter::new(self.limits, self.limits.eval_work);
        let mut traversal =
            Runtime::with_inputs(&self.graph.data, self.status, self.inputs.clone(), &meter);
        traversal.requests = trace.then(Vec::new);
        let result = outputs.iter().map(|id| traversal.resolve(*id)).collect();
        let mut cache: Vec<_> = if trace {
            traversal.point_cache().keys().copied().collect()
        } else {
            Vec::new()
        };
        cache.sort_unstable();
        let peak_value_bits = if trace {
            traversal
                .point_cache()
                .values()
                .map(Exact::bits)
                .max()
                .unwrap_or(0)
        } else {
            0
        };
        Evaluation {
            result,
            requests: traversal.requests,
            cache,
            work: meter.spent(),
            peak_value_bits,
        }
    }
}

fn convert_f64(value: f64, meter: &WorkMeter) -> Result<Exact, &'static str> {
    let decimal = canonical_f64_decimal(value).map_err(|_| "nonfinite_input")?;
    Exact::from_decimal(decimal, meter).map_err(|error| match error {
        NumberError::Invalid => "invalid_scalar",
        NumberError::Limit => "resource_limit",
    })
}

#[cfg(test)]
mod oracle;

#[cfg(any(test, all(target_arch = "wasm32", feature = "exact-runtime-qa")))]
mod benchmark;

#[cfg(any(test, all(target_arch = "wasm32", feature = "exact-runtime-qa")))]
mod directional;

#[cfg(any(test, all(target_arch = "wasm32", feature = "exact-runtime-qa")))]
#[path = "exact_runtime/directional_benchmark.rs"]
mod directional_benchmark;

#[cfg(any(test, feature = "natural-solve-qa"))]
pub(crate) mod solver;

#[cfg(test)]
#[path = "exact_runtime/ms_exact_require_tests.rs"]
mod ms_exact_require_tests;

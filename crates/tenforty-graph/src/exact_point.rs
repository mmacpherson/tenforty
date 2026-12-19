//! Exact point evaluation shared by the Python and browser bindings.
//!
//! A float input is read as its canonical shortest round-trip decimal, every
//! value is an exact rational, and each returned float is the nearest binary64
//! to the exact result (ties to even).
use std::collections::HashMap;

use crate::canonical_float::canonical_f64_decimal;
use crate::eval::{EvalError, Runtime};
use crate::exact_graph::ExactGraph;
use crate::exact_limits::WorkMeter;
use crate::exact_number::{Exact, NumberError};
use crate::graph::{FilingStatus, NodeId};

pub(crate) enum PointFailure {
    Eval(EvalError),
    /// Reading an input exceeded a size or work limit.
    Ingress(&'static str),
    /// An exact result has no finite binary64 (`float_overflow`) or its
    /// conversion exceeded the work limit (`resource_limit`).
    NoFloatView(NodeId, &'static str),
}

impl From<EvalError> for PointFailure {
    fn from(error: EvalError) -> Self {
        Self::Eval(error)
    }
}

/// The canonical exact reading of a finite float.
pub(crate) fn exact_from_f64(value: f64, meter: &WorkMeter) -> Result<Exact, &'static str> {
    let decimal = canonical_f64_decimal(value).map_err(|_| "nonfinite_input")?;
    Exact::from_decimal(decimal, meter).map_err(|error| match error {
        NumberError::Invalid => "invalid_scalar",
        NumberError::Limit => "resource_limit",
    })
}

/// Read one input value, checked against the node's fact schema as the float
/// runtime's `set` checks it.
pub(crate) fn read_input(
    graph: &ExactGraph,
    id: NodeId,
    name: &str,
    value: f64,
) -> Result<Exact, PointFailure> {
    let meter = WorkMeter::new(graph.limits, graph.limits.set_work);
    let exact = exact_from_f64(value, &meter).map_err(|kind| {
        if kind == "nonfinite_input" {
            PointFailure::Eval(EvalError::NonFiniteInput {
                name: name.to_owned(),
                value,
            })
        } else {
            PointFailure::Ingress(kind)
        }
    })?;
    if graph.data.has_fact_schema() {
        graph.data.validate_set(id, &exact)?;
    }
    Ok(exact)
}

/// Evaluate outputs in one traversal, reusing and returning the point cache.
pub(crate) fn evaluate(
    graph: &ExactGraph,
    status: FilingStatus,
    inputs: &HashMap<NodeId, Exact>,
    cache: HashMap<NodeId, Exact>,
    outputs: &[NodeId],
) -> (HashMap<NodeId, Exact>, Result<Vec<f64>, PointFailure>) {
    let meter = WorkMeter::new(graph.limits, graph.limits.eval_work);
    let mut point = Runtime::with_inputs(&graph.data, status, inputs.clone(), &meter);
    point.seed_cache(cache);
    let mut views = Vec::with_capacity(outputs.len());
    for &id in outputs {
        let value = match point.resolve(id) {
            Ok(value) => value,
            Err(error) => return (HashMap::new(), Err(error.into())),
        };
        match value.to_f64(&meter) {
            Ok(view) => views.push(view),
            Err(kind) => return (HashMap::new(), Err(PointFailure::NoFloatView(id, kind))),
        }
    }
    (point.take_cache(), Ok(views))
}

/// Check the requested Require invariants on the exact values.
pub(crate) fn check_invariants(
    graph: &ExactGraph,
    status: FilingStatus,
    inputs: &HashMap<NodeId, Exact>,
    ids: &[&str],
) -> Result<(), EvalError> {
    let meter = WorkMeter::new(graph.limits, graph.limits.eval_work);
    Runtime::with_inputs(&graph.data, status, inputs.clone(), &meter).check_require(ids)
}

//! Exact point evaluation shared by the Python and browser bindings.
//!
//! A float input is read as its canonical shortest round-trip decimal, every
//! value is an exact rational, and each returned float is the nearest binary64
//! to the exact result (ties to even).
use crate::canonical_float::canonical_f64_decimal;
use crate::eval::{EvalError, NodeMap, Runtime};
use crate::exact_graph::ExactGraph;
use crate::exact_limits::{OperationSite, WorkMeter};
use crate::exact_number::{Exact, NumberError};
use crate::graph::{FilingStatus, NodeId};
use crate::operation_math::Scalar;

fn cloned(inputs: &NodeMap<Exact>) -> impl Iterator<Item = (NodeId, Exact)> + '_ {
    inputs.iter().map(|(&id, value)| (id, value.clone()))
}

type Evaluated<T> = (NodeMap<Exact>, Result<Vec<T>, PointFailure>);

pub(crate) enum PointFailure {
    Eval(EvalError),
    /// Reading an input exceeded a size or work limit.
    Ingress(&'static str),
    /// An exact result has no finite binary64 (`float_overflow`) or its
    /// conversion exceeded the work limit (`resource_limit`).
    NoFloatView(Option<NodeId>, &'static str),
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
    inputs: &NodeMap<Exact>,
    cache: NodeMap<Exact>,
    outputs: &[NodeId],
) -> Evaluated<f64> {
    let meter = WorkMeter::new(graph.limits, graph.limits.eval_work);
    let mut point = Runtime::with_inputs(&graph.data, status, cloned(inputs), &meter);
    point.seed_cache(cache);
    let mut views = Vec::with_capacity(outputs.len());
    for &id in outputs {
        let value = match point.resolve(id) {
            Ok(value) => value,
            Err(error) => return (NodeMap::default(), Err(error.into())),
        };
        match value.to_f64(&meter) {
            Ok(view) => views.push(view),
            Err(kind) => {
                return (
                    NodeMap::default(),
                    Err(PointFailure::NoFloatView(Some(id), kind)),
                )
            }
        }
    }
    (point.take_cache(), Ok(views))
}

/// Check the requested Require invariants on the exact values.
pub(crate) fn check_invariants(
    graph: &ExactGraph,
    status: FilingStatus,
    inputs: &NodeMap<Exact>,
    ids: &[&str],
) -> Result<(), EvalError> {
    let meter = WorkMeter::new(graph.limits, graph.limits.eval_work);
    Runtime::with_inputs(&graph.data, status, cloned(inputs), &meter).check_require(ids)
}

#[cfg(feature = "python")]
/// Read `minuend - subtrahend` for one input, each operand through the
/// canonical ingress, so the difference is that of the two decimals.
pub(crate) fn read_difference(
    graph: &ExactGraph,
    id: NodeId,
    name: &str,
    minuend: f64,
    subtrahend: f64,
) -> Result<Exact, PointFailure> {
    let meter = WorkMeter::new(graph.limits, graph.limits.set_work);
    let read = |value: f64| {
        exact_from_f64(value, &meter).map_err(|kind| {
            if kind == "nonfinite_input" {
                PointFailure::Eval(EvalError::NonFiniteInput {
                    name: name.to_owned(),
                    value,
                })
            } else {
                PointFailure::Ingress(kind)
            }
        })
    };
    let site = OperationSite {
        node: id,
        meter: Some(&meter),
    };
    let exact = read(minuend)?.sub(&read(subtrahend)?, site)?;
    if graph.data.has_fact_schema() {
        graph.data.validate_set(id, &exact)?;
    }
    Ok(exact)
}

#[cfg(feature = "python")]
/// The canonical decimal of a finite float, rounded half up to a whole number.
pub(crate) fn whole_dollars(value: f64) -> Option<num_bigint::BigInt> {
    let meter = WorkMeter::new(
        crate::exact_limits::ExactLimits::default(),
        crate::exact_limits::ExactLimits::default().set_work,
    );
    exact_from_f64(value, &meter)
        .ok()
        .map(|exact| exact.round_half_up())
}

/// A value derived from evaluated nodes, computed exactly and converted once.
#[derive(serde::Deserialize)]
#[serde(rename_all = "snake_case", deny_unknown_fields)]
pub(crate) enum Derived {
    /// Sum of integer multiples of node values.
    Linear(Vec<(String, i64)>),
    /// numerator / denominator x 100; none unless the denominator is positive.
    RatioPercent {
        numerator: Vec<(String, i64)>,
        denominator: Vec<(String, i64)>,
    },
}

fn linear<'g>(
    point: &mut Runtime<'g, Exact, Option<Exact>, &'g WorkMeter>,
    graph: &ExactGraph,
    terms: &[(String, i64)],
    meter: &'g WorkMeter,
) -> Result<Exact, PointFailure> {
    let mut total = Exact::zero();
    for (name, coefficient) in terms {
        let id = graph
            .node_id(name)
            .ok_or_else(|| EvalError::NodeNameNotFound(name.clone()))?;
        let site = OperationSite {
            node: id,
            meter: Some(meter),
        };
        let value = point.resolve(id)?;
        let term = value.mul(&Exact::from_integer(*coefficient), site)?;
        total = total.add(&term, site)?;
    }
    Ok(total)
}

/// Evaluate derived values exactly in one traversal, reusing the point cache.
pub(crate) fn evaluate_derived(
    graph: &ExactGraph,
    status: FilingStatus,
    inputs: &NodeMap<Exact>,
    cache: NodeMap<Exact>,
    specs: &[Derived],
) -> Evaluated<Option<f64>> {
    let meter = WorkMeter::new(graph.limits, graph.limits.eval_work);
    let mut point = Runtime::with_inputs(&graph.data, status, cloned(inputs), &meter);
    point.seed_cache(cache);
    let mut views = Vec::with_capacity(specs.len());
    for spec in specs {
        let value = match spec {
            Derived::Linear(terms) => linear(&mut point, graph, terms, &meter).map(Some),
            Derived::RatioPercent {
                numerator,
                denominator,
            } => (|| {
                let top = linear(&mut point, graph, numerator, &meter)?;
                let bottom = linear(&mut point, graph, denominator, &meter)?;
                let site = OperationSite {
                    node: 0,
                    meter: Some(&meter),
                };
                if !bottom.gt(&Exact::zero(), site)? {
                    return Ok(None);
                }
                let ratio = top.quotient(&bottom, site)?;
                Ok(Some(ratio.mul(&Exact::from_integer(100), site)?))
            })(),
        };
        let converted = value.and_then(|value| {
            value
                .map(|value| {
                    value
                        .to_f64(&meter)
                        .map_err(|kind| PointFailure::NoFloatView(None, kind))
                })
                .transpose()
        });
        match converted {
            Ok(view) => views.push(view),
            Err(failure) => return (NodeMap::default(), Err(failure)),
        }
    }
    (point.take_cache(), Ok(views))
}

/// A structured record for a point failure at the given stage.
pub(crate) fn record(
    stage: crate::structured_error::ErrorStage,
    failure: PointFailure,
) -> crate::structured_error::StructuredError {
    use crate::structured_error::{ErrorKind, ErrorStage, StructuredError};
    match failure {
        PointFailure::Eval(error) => StructuredError::from_eval(stage, error),
        PointFailure::Ingress(kind) => StructuredError::new(
            ErrorKind::from_code(kind).unwrap_or(ErrorKind::InternalError),
            ErrorStage::Set,
            "An input value exceeds the exact runtime's limits.".into(),
        ),
        PointFailure::NoFloatView(node, kind) => {
            let mut record = StructuredError::new(
                ErrorKind::from_code(kind).unwrap_or(ErrorKind::InternalError),
                ErrorStage::Output,
                "An exact result has no finite float view.".into(),
            );
            record.node = node;
            record
        }
    }
}

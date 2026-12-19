//! The exact engine behind the public Python evaluate paths.
//!
//! Gradients and the legacy float solver keep using `python::Runtime`.
use pyo3::prelude::*;
use pyo3::types::PyDict;
#[cfg(feature = "parallel")]
use rayon::prelude::*;
use std::collections::HashMap;
use std::sync::Arc;

use crate::eval::EvalError;
use crate::exact_graph::ExactGraph as Loaded;
use crate::exact_limits::ExactLimits;
use crate::exact_number::Exact;
use crate::exact_point::{self, PointFailure};
use crate::graph::{FilingStatus as RsFilingStatus, NodeId};
use crate::python::{parse_filing_status, python_input_number, FilingStatus};
use crate::structured_error::{ErrorKind, ErrorStage, StructuredError};

type Columns = (
    Vec<String>,
    HashMap<String, Vec<f64>>,
    HashMap<String, Vec<f64>>,
);

fn raise(record: StructuredError) -> PyErr {
    Python::attach(|py| {
        crate::python::structured_error_py::to_py_err(py, &record).unwrap_or_else(|failure| failure)
    })
}

fn record(stage: ErrorStage, failure: PointFailure) -> Box<StructuredError> {
    Box::new(match failure {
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
            record.node = Some(node);
            record
        }
    })
}

fn eval_error(stage: ErrorStage, error: EvalError) -> PyErr {
    raise(StructuredError::from_eval(stage, error))
}

fn input_node(graph: &Loaded, name: &str) -> PyResult<NodeId> {
    graph
        .data
        .node_id_by_name(name)
        .ok_or_else(|| eval_error(ErrorStage::Set, EvalError::InputNotSet(name.to_owned())))
}

fn output_nodes(graph: &Loaded, names: &[String]) -> PyResult<Vec<NodeId>> {
    names
        .iter()
        .map(|name| {
            graph.data.node_id_by_name(name).ok_or_else(|| {
                eval_error(
                    ErrorStage::Point,
                    EvalError::NodeNameNotFound(name.to_owned()),
                )
            })
        })
        .collect()
}

/// A packaged graph loaded for exact evaluation.
#[pyclass(name = "_ExactGraph", frozen)]
pub struct ExactGraph {
    inner: Arc<Loaded>,
}

#[pymethods]
impl ExactGraph {
    #[staticmethod]
    fn from_json(json: &str) -> PyResult<Self> {
        let graph = Loaded::load(json, ExactLimits::default()).map_err(|error| {
            match StructuredError::from_load(error) {
                Ok(record) => raise(record),
                Err(kind) => pyo3::exceptions::PyValueError::new_err(format!(
                    "Unhandled graph load failure: {}",
                    kind.0
                )),
            }
        })?;
        Ok(Self {
            inner: Arc::new(graph),
        })
    }

    fn node_names(&self) -> Vec<String> {
        self.inner
            .data
            .nodes
            .values()
            .filter_map(|node| node.name.clone())
            .collect()
    }

    /// Evaluate zipped rows in parallel; row `i` reads `inputs[name][i]`
    /// (None leaves the input unset) under `statuses[i]`.
    ///
    /// Returns (status_col, input_cols, output_cols) like the float
    /// `Graph.eval_scenarios_zip`. Each row's values equal what `_ExactRuntime`
    /// returns for the same row; the lowest failing row raises, its `row` set.
    fn eval_scenarios_zip(
        &self,
        inputs: Bound<'_, PyDict>,
        statuses: Vec<String>,
        outputs: Vec<String>,
    ) -> PyResult<Columns> {
        let graph = &self.inner;
        let rows = statuses.len();
        let parsed: Vec<RsFilingStatus> = statuses
            .iter()
            .map(|status| parse_filing_status(status))
            .collect::<PyResult<_>>()?;
        let mut columns = Vec::new();
        for (key, column) in inputs.iter() {
            let name: String = key.extract()?;
            let id = input_node(graph, &name)?;
            let spec = graph
                .data
                .writable_fact(id)
                .map_err(|error| eval_error(ErrorStage::Set, error))?;
            let mut values = Vec::with_capacity(rows);
            for value in column.try_iter()? {
                let value = value?;
                values.push(if value.is_none() {
                    None
                } else {
                    Some(
                        python_input_number(spec, &name, &value)?
                            .map_err(|error| eval_error(ErrorStage::Set, error))?,
                    )
                });
            }
            if values.len() != rows {
                return Err(pyo3::exceptions::PyValueError::new_err(format!(
                    "Input '{}' has length {} but statuses has length {}",
                    name,
                    values.len(),
                    rows
                )));
            }
            columns.push((name, id, values));
        }
        let output_ids = output_nodes(graph, &outputs)?;

        let run = |row: usize| -> Result<Vec<f64>, Box<StructuredError>> {
            let mut set = HashMap::new();
            for (name, id, values) in &columns {
                if let Some(value) = values[row] {
                    let exact = exact_point::read_input(graph, *id, name, value)
                        .map_err(|failure| record(ErrorStage::Set, failure))?;
                    set.insert(*id, exact);
                }
            }
            exact_point::evaluate(graph, parsed[row], &set, HashMap::new(), &output_ids)
                .1
                .map_err(|failure| record(ErrorStage::Point, failure))
        };
        let results: Vec<_> = inputs.py().detach(|| {
            #[cfg(feature = "parallel")]
            let iter = (0..rows).into_par_iter();
            #[cfg(not(feature = "parallel"))]
            let iter = 0..rows;
            iter.map(run).collect()
        });
        let mut output_cols: HashMap<String, Vec<f64>> = outputs
            .iter()
            .map(|name| (name.clone(), Vec::with_capacity(rows)))
            .collect();
        for (row, result) in results.into_iter().enumerate() {
            let values = result.map_err(|mut failure| {
                failure.row = Some(row);
                raise(*failure)
            })?;
            for (name, value) in outputs.iter().zip(values) {
                output_cols
                    .get_mut(name)
                    .expect("requested output")
                    .push(value);
            }
        }
        let input_cols = columns
            .into_iter()
            .map(|(name, _, values)| {
                (
                    name,
                    values
                        .into_iter()
                        .map(|value| value.unwrap_or(0.0))
                        .collect(),
                )
            })
            .collect();
        let status_col = parsed
            .iter()
            .map(|status| {
                serde_json::to_value(status)
                    .ok()
                    .and_then(|value| value.as_str().map(str::to_owned))
                    .expect("status name")
            })
            .collect();
        Ok((status_col, input_cols, output_cols))
    }
}

/// Exact point evaluation of one return, with the float `Runtime`'s
/// set/unset/check_invariants/eval surface.
#[pyclass(name = "_ExactRuntime")]
pub struct ExactRuntime {
    graph: Arc<Loaded>,
    status: RsFilingStatus,
    inputs: HashMap<NodeId, Exact>,
    cache: HashMap<NodeId, Exact>,
}

#[pymethods]
impl ExactRuntime {
    #[new]
    fn new(graph: &ExactGraph, filing_status: &FilingStatus) -> Self {
        Self {
            graph: Arc::clone(&graph.inner),
            status: filing_status.0,
            inputs: HashMap::new(),
            cache: HashMap::new(),
        }
    }

    fn set(&mut self, name: &str, value: Bound<'_, PyAny>) -> PyResult<()> {
        let id = input_node(&self.graph, name)?;
        let spec = self
            .graph
            .data
            .writable_fact(id)
            .map_err(|error| eval_error(ErrorStage::Set, error))?;
        let amount = python_input_number(spec, name, &value)?
            .map_err(|error| eval_error(ErrorStage::Set, error))?;
        let exact = exact_point::read_input(&self.graph, id, name, amount)
            .map_err(|failure| raise(*record(ErrorStage::Set, failure)))?;
        self.inputs.insert(id, exact);
        self.cache.clear();
        Ok(())
    }

    fn unset(&mut self, name: &str) -> PyResult<()> {
        let id = input_node(&self.graph, name)?;
        self.graph
            .data
            .writable_fact(id)
            .map_err(|error| eval_error(ErrorStage::Set, error))?;
        self.inputs.remove(&id);
        self.cache.clear();
        Ok(())
    }

    fn check_invariants(&mut self, ids: Vec<String>) -> PyResult<()> {
        let ids: Vec<&str> = ids.iter().map(String::as_str).collect();
        exact_point::check_invariants(&self.graph, self.status, &self.inputs, &ids)
            .map_err(|error| eval_error(ErrorStage::Invariant, error))
    }

    fn eval(&mut self, name: &str) -> PyResult<f64> {
        Ok(self.eval_many(vec![name.to_owned()])?[0])
    }

    /// Evaluate several outputs in one traversal.
    fn eval_many(&mut self, names: Vec<String>) -> PyResult<Vec<f64>> {
        let ids = output_nodes(&self.graph, &names)?;
        let cache = std::mem::take(&mut self.cache);
        let (cache, views) =
            exact_point::evaluate(&self.graph, self.status, &self.inputs, cache, &ids);
        self.cache = cache;
        views.map_err(|failure| raise(*record(ErrorStage::Point, failure)))
    }
}

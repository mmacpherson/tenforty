//! The exact engine behind the public Python evaluate paths.
//!
//! Public rates use exact planning tangents. The legacy solver uses `python::Runtime`.
use pyo3::prelude::*;
use pyo3::types::PyDict;
#[cfg(feature = "parallel")]
use rayon::prelude::*;
use std::collections::HashMap;
use std::sync::Arc;

use crate::eval::{EvalError, NodeMap};
use crate::exact_graph::ExactGraph as Loaded;
use crate::exact_limits::ExactLimits;
use crate::exact_number::Exact;
use crate::exact_point::{self, PointFailure};
use crate::graph::{FilingStatus as RsFilingStatus, NodeId};
use crate::python::{parse_filing_status, python_input_number, FilingStatus};
use crate::structured_error::{ErrorStage, StructuredError};

type Differences = Option<HashMap<String, (Vec<f64>, Vec<f64>)>>;
type Columns = (
    Vec<String>,
    HashMap<String, Vec<f64>>,
    HashMap<String, Vec<f64>>,
    Vec<Vec<Option<f64>>>,
);

fn raise(record: StructuredError) -> PyErr {
    Python::attach(|py| {
        crate::python::structured_error_py::to_py_err(py, &record).unwrap_or_else(|failure| failure)
    })
}

fn record(stage: ErrorStage, failure: PointFailure) -> Box<StructuredError> {
    Box::new(exact_point::record(stage, failure))
}

fn derived_specs(spec: &str) -> PyResult<Vec<exact_point::Derived>> {
    serde_json::from_str(spec).map_err(|error| {
        pyo3::exceptions::PyValueError::new_err(format!("Invalid derived specification: {error}"))
    })
}

/// The canonical decimal of a finite float, rounded half up to whole dollars,
/// as the engine reads and rounds it, at any size; None for a non-finite value.
#[pyfunction]
pub(crate) fn _exact_whole_dollars(py: Python<'_>, value: f64) -> PyResult<Option<Py<PyAny>>> {
    exact_point::whole_dollars(value)
        .map(|whole| {
            // Decimal text crosses the boundary; Python's int has no width.
            Ok(py
                .get_type::<pyo3::types::PyInt>()
                .call1((whole.to_string(),))?
                .unbind())
        })
        .transpose()
}

fn eval_error(stage: ErrorStage, error: EvalError) -> PyErr {
    raise(StructuredError::from_eval(stage, error))
}

fn input_node(graph: &Loaded, name: &str) -> PyResult<NodeId> {
    graph
        .node_id(name)
        .ok_or_else(|| eval_error(ErrorStage::Set, EvalError::InputNotSet(name.to_owned())))
}

fn output_nodes(graph: &Loaded, names: &[String]) -> PyResult<Vec<NodeId>> {
    names
        .iter()
        .map(|name| {
            graph.node_id(name).ok_or_else(|| {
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
    ///
    /// `differences` maps an input to two columns (minuend, subtrahend), read
    /// as the difference of their canonical decimals. `derived` is a JSON list
    /// of derived values; the fourth element holds them per row.
    #[pyo3(signature = (inputs, statuses, outputs, differences=None, derived=None))]
    fn eval_scenarios_zip(
        &self,
        inputs: Bound<'_, PyDict>,
        statuses: Vec<String>,
        outputs: Vec<String>,
        differences: Differences,
        derived: Option<String>,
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
        let mut pairs = Vec::new();
        for (name, (minuends, subtrahends)) in differences.unwrap_or_default() {
            if minuends.len() != rows || subtrahends.len() != rows {
                return Err(pyo3::exceptions::PyValueError::new_err(format!(
                    "Difference '{name}' must have one pair per row"
                )));
            }
            let id = input_node(graph, &name)?;
            pairs.push((name, id, minuends, subtrahends));
        }
        let specs = derived
            .as_deref()
            .map(derived_specs)
            .transpose()?
            .unwrap_or_default();

        type Row = (Vec<f64>, Vec<Option<f64>>);
        let run = |row: usize| -> Result<Row, Box<StructuredError>> {
            let mut set = NodeMap::default();
            for (name, id, values) in &columns {
                if let Some(value) = values[row] {
                    let exact = exact_point::read_input(graph, *id, name, value)
                        .map_err(|failure| record(ErrorStage::Set, failure))?;
                    set.insert(*id, exact);
                }
            }
            for (name, id, minuends, subtrahends) in &pairs {
                let exact =
                    exact_point::read_difference(graph, *id, name, minuends[row], subtrahends[row])
                        .map_err(|failure| record(ErrorStage::Set, failure))?;
                set.insert(*id, exact);
            }
            let (cache, values) =
                exact_point::evaluate(graph, parsed[row], &set, NodeMap::default(), &output_ids);
            let values = values.map_err(|failure| record(ErrorStage::Point, failure))?;
            let derived = exact_point::evaluate_derived(graph, parsed[row], &set, cache, &specs)
                .1
                .map_err(|failure| record(ErrorStage::Output, failure))?;
            Ok((values, derived))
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
        let mut derived_rows = Vec::with_capacity(rows);
        for (row, result) in results.into_iter().enumerate() {
            let (values, derived) = result.map_err(|mut failure| {
                failure.row = Some(row);
                raise(*failure)
            })?;
            derived_rows.push(derived);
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
        Ok((status_col, input_cols, output_cols, derived_rows))
    }
}

/// Exact point evaluation of one return, with the float `Runtime`'s
/// set/unset/check_invariants/eval surface.
#[pyclass(name = "_ExactRuntime")]
pub struct ExactRuntime {
    graph: Arc<Loaded>,
    status: RsFilingStatus,
    inputs: NodeMap<Exact>,
    cache: NodeMap<Exact>,
}

#[pymethods]
impl ExactRuntime {
    #[new]
    fn new(graph: &ExactGraph, filing_status: &FilingStatus) -> Self {
        Self {
            graph: Arc::clone(&graph.inner),
            status: filing_status.0,
            inputs: NodeMap::default(),
            cache: NodeMap::default(),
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

    /// Set `name` to `minuend - subtrahend`, the difference of the two
    /// canonical decimals, independent of any Python Decimal context.
    fn set_difference(&mut self, name: &str, minuend: f64, subtrahend: f64) -> PyResult<()> {
        let id = input_node(&self.graph, name)?;
        let exact = exact_point::read_difference(&self.graph, id, name, minuend, subtrahend)
            .map_err(|failure| raise(*record(ErrorStage::Set, failure)))?;
        self.inputs.insert(id, exact);
        self.cache.clear();
        Ok(())
    }

    /// Derived values (a JSON list), each computed exactly and converted once.
    fn eval_derived(&mut self, spec: &str) -> PyResult<Vec<Option<f64>>> {
        let specs = derived_specs(spec)?;
        let cache = std::mem::take(&mut self.cache);
        let (cache, views) =
            exact_point::evaluate_derived(&self.graph, self.status, &self.inputs, cache, &specs);
        self.cache = cache;
        views.map_err(|failure| raise(*record(ErrorStage::Output, failure)))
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

    /// Internal 2026 search on an already admitted federal point.
    fn _solve_2026(&self, request: &str) -> PyResult<String> {
        crate::exact_runtime::solver::development::run(
            &self.graph,
            self.status,
            &self.inputs,
            request,
        )
        .map_err(|error| raise(*error))
    }

    /// Increasing unit direction across the named inputs. Sum the output
    /// tangents before rounding the result once to binary64.
    fn _planning_rate(&self, outputs: Vec<String>, axes: Vec<String>) -> PyResult<f64> {
        if outputs.is_empty() || axes.is_empty() {
            return Err(pyo3::exceptions::PyValueError::new_err(
                "Supply at least one output and one axis",
            ));
        }
        let limits = self.graph.limits;
        let meter = crate::exact_limits::WorkMeter::new(limits, limits.eval_work);
        let rate = crate::decisions::planning_sum(
            &self.graph,
            self.status,
            &self.inputs,
            &meter,
            &output_nodes(&self.graph, &outputs)?,
            &output_nodes(&self.graph, &axes)?,
        )
        .map_err(|e| eval_error(ErrorStage::Point, e))?;
        rate.to_f64(&meter).map_err(|kind| {
            raise(*record(
                ErrorStage::Output,
                PointFailure::NoFloatView(None, kind),
            ))
        })
    }

    /// One exact point and an independent planning budget per group.
    fn _planning_rates(
        &self,
        outputs: Vec<String>,
        groups: Vec<Vec<String>>,
    ) -> PyResult<Vec<Option<f64>>> {
        if outputs.is_empty() {
            return Err(pyo3::exceptions::PyValueError::new_err(
                "Supply at least one output",
            ));
        }
        let outputs = output_nodes(&self.graph, &outputs)?;
        let groups: Vec<_> = groups
            .iter()
            .map(|axes| {
                // Empty groups represent unavailable directions. Never seed
                // only the known members of a composed input.
                axes.iter()
                    .map(|name| self.graph.node_id(name))
                    .collect::<Option<Vec<_>>>()
                    .unwrap_or_default()
            })
            .collect();
        Ok(crate::decisions::planning_rates(
            &self.graph,
            self.status,
            &self.inputs,
            &outputs,
            &groups,
        ))
    }

    /// Decision records by node and pass. Empty axes request point decisions only.
    fn _decision_trace(
        &self,
        output: &str,
        axes: Vec<String>,
    ) -> PyResult<crate::decisions::Trace> {
        let limits = self.graph.limits;
        let meter = crate::exact_limits::WorkMeter::new(limits, limits.eval_work);
        crate::decisions::trace(
            &self.graph.data,
            self.status,
            &self.inputs,
            &meter,
            output,
            &axes,
        )
        .map_err(|e| eval_error(ErrorStage::Point, e))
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

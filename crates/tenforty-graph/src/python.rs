use ouroboros::self_referencing;
use pyo3::exceptions::PyValueError;
use pyo3::prelude::*;
use pyo3::types::{PyBool, PyDict, PyFloat, PyInt};
#[cfg(feature = "parallel")]
use rayon::prelude::*;
use std::collections::HashMap;
use std::sync::Arc;

use crate::eval::{eval_named_scenario, BatchRowError, EvalError, Runtime as RsRuntime};
use crate::fact::{ComparisonOp, FactSpec, FactUnit, INTEGER_LIMIT};
use crate::graph::{FilingStatus as RsFilingStatus, Graph as RsGraph};
use crate::{autodiff, solver, viz};

#[pyclass(from_py_object)]
#[derive(Clone)]
pub struct FilingStatus(pub(crate) RsFilingStatus);

#[pymethods]
impl FilingStatus {
    #[staticmethod]
    fn single() -> Self {
        FilingStatus(RsFilingStatus::Single)
    }

    #[staticmethod]
    fn married_joint() -> Self {
        FilingStatus(RsFilingStatus::MarriedJoint)
    }

    #[staticmethod]
    fn married_separate() -> Self {
        FilingStatus(RsFilingStatus::MarriedSeparate)
    }

    #[staticmethod]
    fn head_of_household() -> Self {
        FilingStatus(RsFilingStatus::HeadOfHousehold)
    }

    #[staticmethod]
    fn qualifying_widow() -> Self {
        FilingStatus(RsFilingStatus::QualifyingWidow)
    }

    #[staticmethod]
    fn from_str(s: &str) -> PyResult<Self> {
        match s.to_lowercase().replace(['-', ' '], "_").as_str() {
            "single" => Ok(FilingStatus(RsFilingStatus::Single)),
            "married_joint" | "married_filing_jointly" | "mfj" => {
                Ok(FilingStatus(RsFilingStatus::MarriedJoint))
            }
            "married_separate" | "married_filing_separately" | "mfs" => {
                Ok(FilingStatus(RsFilingStatus::MarriedSeparate))
            }
            "head_of_household" | "hoh" => Ok(FilingStatus(RsFilingStatus::HeadOfHousehold)),
            "qualifying_widow" | "qw" => Ok(FilingStatus(RsFilingStatus::QualifyingWidow)),
            _ => Err(PyValueError::new_err(format!(
                "Unknown filing status: {}",
                s
            ))),
        }
    }

    fn __str__(&self) -> String {
        self.__repr__()
    }

    fn __repr__(&self) -> String {
        match self.0 {
            RsFilingStatus::Single => "FilingStatus.single".to_string(),
            RsFilingStatus::MarriedJoint => "FilingStatus.married_joint".to_string(),
            RsFilingStatus::MarriedSeparate => "FilingStatus.married_separate".to_string(),
            RsFilingStatus::HeadOfHousehold => "FilingStatus.head_of_household".to_string(),
            RsFilingStatus::QualifyingWidow => "FilingStatus.qualifying_widow".to_string(),
        }
    }
}

pub(crate) fn parse_filing_status(s: &str) -> PyResult<RsFilingStatus> {
    match s.to_lowercase().replace(['-', ' '], "_").as_str() {
        "single" => Ok(RsFilingStatus::Single),
        "married_joint" | "married_filing_jointly" | "mfj" => Ok(RsFilingStatus::MarriedJoint),
        "married_separate" | "married_filing_separately" | "mfs" => {
            Ok(RsFilingStatus::MarriedSeparate)
        }
        "head_of_household" | "hoh" => Ok(RsFilingStatus::HeadOfHousehold),
        "qualifying_widow" | "qw" => Ok(RsFilingStatus::QualifyingWidow),
        _ => Err(PyValueError::new_err(format!(
            "Unknown filing status: {}",
            s
        ))),
    }
}

#[pyclass]
pub struct Graph {
    inner: Arc<RsGraph>,
}

type ScenarioColumns = (
    Vec<String>,
    HashMap<String, Vec<f64>>,
    HashMap<String, Vec<f64>>,
);
type ScenarioInputs = Result<HashMap<String, f64>, EvalError>;
type ScenarioRow = (usize, RsFilingStatus, ScenarioInputs);
type ColumnValue = Result<Option<f64>, EvalError>;
type EvaluatedRow = (
    usize,
    RsFilingStatus,
    HashMap<String, f64>,
    HashMap<String, f64>,
);

pub(crate) fn python_input_number(
    spec: Option<&FactSpec>,
    name: &str,
    value: &Bound<'_, PyAny>,
) -> PyResult<Result<f64, EvalError>> {
    let Some(spec) = spec else {
        return value.extract().map(Ok);
    };
    let invalid = || EvalError::FactValueDomain {
        name: name.to_owned(),
        domain: spec.unit,
    };
    if value.is_instance_of::<PyBool>() && spec.unit != FactUnit::Bool {
        return Ok(Err(invalid()));
    }
    if spec.requires_integer() && !value.is_instance_of::<PyFloat>() {
        let integer = value.extract::<i128>().ok().or_else(|| {
            let whole = value.py().get_type::<PyInt>().call1((value,)).ok()?;
            if !value.eq(&whole).ok()? {
                return None;
            }
            whole.extract().ok()
        });
        return Ok(integer
            .filter(|integer| spec.accepts_integer(*integer))
            .map(|integer| integer as f64)
            .ok_or_else(invalid));
    }
    Ok(value.extract::<f64>().map_err(|_| invalid()))
}

fn fact_value(graph: &RsGraph, name: &str, value: &Bound<'_, PyAny>) -> PyResult<f64> {
    if !graph.has_fact_schema() {
        return value.extract();
    }
    let py = value.py();
    let node = graph
        .node_id_by_name(name)
        .ok_or_else(|| fact_error_to_py(py, EvalError::InputNotSet(name.to_owned())))?;
    let spec = graph
        .writable_fact(node)
        .map_err(|error| fact_error_to_py(py, error))?;
    python_input_number(spec, name, value)?.map_err(|error| fact_error_to_py(py, error))
}

fn fact_error_to_py(py: Python<'_>, error: EvalError) -> PyErr {
    let result = PyValueError::new_err(error.to_string());
    let exception = result.value(py);
    let (code, identifier) = match &error {
        EvalError::RequiredFact(name) => ("required_fact", name),
        EvalError::StubWrite { name, .. } => ("stub_write", name),
        EvalError::FactValueDomain { name, .. } => ("fact_value_domain", name),
        EvalError::NonWritableNode(name) => ("non_writable_node", name),
        EvalError::DiscreteAxis(name) => ("discrete_axis", name),
        EvalError::UnknownInvariant(id) => ("unknown_invariant", id),
        EvalError::InvariantFailed { id, .. } => ("invariant_failed", id),
        EvalError::InvariantIntegerDomain { id, .. } => ("invariant_integer_domain", id),
        EvalError::InvariantResourceLimit(id) => ("resource_limit", id),
        _ => return result,
    };
    let details = PyDict::new(py);
    if let EvalError::InvariantFailed {
        left, right, op, ..
    } = error
    {
        let operation = match op {
            ComparisonOp::Le => "le",
            ComparisonOp::Lt => "lt",
            ComparisonOp::Eq => "eq",
        };
        for (name, value) in [("left", left), ("right", right)] {
            if (-INTEGER_LIMIT + 1..INTEGER_LIMIT).contains(&value) {
                let _ = details.set_item(name, value);
            } else {
                let _ = details.set_item(name, value.to_string());
            }
        }
        let _ = details.set_item("op", operation);
    }
    let _ = exception.setattr("code", code);
    let _ = exception.setattr("identifier", identifier);
    let _ = exception.setattr("details", details);
    result
}

fn solve_error_to_py(error: solver::SolveError) -> PyErr {
    let record = crate::structured_error::StructuredError::from_solve(error);
    Python::attach(|py| {
        structured_error_py::to_py_err(py, &record).unwrap_or_else(|failure| failure)
    })
}

fn batch_row_error_to_py(err: BatchRowError) -> PyErr {
    PyValueError::new_err(err.to_string())
}

type PlacedRow = Option<(RsFilingStatus, HashMap<String, f64>, HashMap<String, f64>)>;

fn place_by_row(evaluated: Vec<EvaluatedRow>, row_count: usize) -> Vec<PlacedRow> {
    let mut results: Vec<PlacedRow> = vec![None; row_count];
    for (idx, stat, scen_inputs, output_vals) in evaluated {
        results[idx] = Some((stat, scen_inputs, output_vals));
    }
    results
}

fn lowest_row_error(errors: impl IntoIterator<Item = BatchRowError>) -> Option<BatchRowError> {
    errors.into_iter().min_by_key(|err| err.row)
}

fn gather_scenario_inputs<'a>(
    values: impl Iterator<Item = (&'a String, &'a ColumnValue)>,
) -> ScenarioInputs {
    let mut inputs = HashMap::new();
    for (name, value) in values {
        if let Some(value) = value.clone()? {
            inputs.insert(name.clone(), value);
        }
    }
    Ok(inputs)
}

impl Graph {
    fn read_input_columns(
        &self,
        inputs: Bound<'_, PyDict>,
    ) -> PyResult<Vec<(String, Vec<ColumnValue>)>> {
        inputs
            .iter()
            .map(|(key, column)| {
                let name: String = key.extract()?;
                let values = if self.inner.has_fact_schema() {
                    let spec = self
                        .inner
                        .node_id_by_name(&name)
                        .and_then(|node| self.inner.writable_fact(node).ok().flatten());
                    column
                        .try_iter()?
                        .map(|value| {
                            let value = value?;
                            if value.is_none() {
                                return Ok(Ok(None));
                            }
                            python_input_number(spec, &name, &value).map(|value| value.map(Some))
                        })
                        .collect::<PyResult<_>>()?
                } else {
                    column
                        .extract::<Vec<f64>>()?
                        .into_iter()
                        .map(|value| Ok(Some(value)))
                        .collect()
                };
                Ok((name, values))
            })
            .collect()
    }

    fn eval_scenarios_interpreter(
        &self,
        scenarios: Vec<ScenarioRow>,
        outputs: &[String],
    ) -> Result<Vec<EvaluatedRow>, BatchRowError> {
        let graph = &self.inner;
        #[cfg(feature = "parallel")]
        let iter = scenarios.into_par_iter();
        #[cfg(not(feature = "parallel"))]
        let iter = scenarios.into_iter();

        // Unset inputs default to 0 in eval, so only the provided ones need
        // setting — no per-scenario zero-fill over all ~800 graph inputs.
        let evaluated: Vec<Result<EvaluatedRow, BatchRowError>> = iter
            .map(|(idx, status, inputs)| {
                inputs
                    .and_then(|input_vals| {
                        eval_named_scenario(
                            graph,
                            status,
                            &input_vals,
                            outputs.iter().map(String::as_str),
                        )
                        .map(|output_vals| (idx, status, input_vals, output_vals))
                    })
                    .map_err(|source| BatchRowError { row: idx, source })
            })
            .collect();

        let mut rows = Vec::with_capacity(evaluated.len());
        let mut errors = Vec::new();
        for result in evaluated {
            match result {
                Ok(row) => rows.push(row),
                Err(err) => errors.push(err),
            }
        }
        match lowest_row_error(errors) {
            Some(err) => Err(err),
            None => Ok(rows),
        }
    }

    fn evaluate_and_columnize(
        &self,
        scenarios: Vec<ScenarioRow>,
        input_names: &[&String],
        outputs: &[String],
    ) -> PyResult<ScenarioColumns> {
        let results = {
            let row_count = scenarios.len();
            let evaluated = self
                .eval_scenarios_interpreter(scenarios, outputs)
                .map_err(batch_row_error_to_py)?;
            place_by_row(evaluated, row_count)
        };

        // Build column-oriented data
        let status_col: Vec<String> = results
            .iter()
            .map(|r| {
                let (s, _, _) = r.as_ref().expect("missing scenario result");
                match s {
                    RsFilingStatus::Single => "single".to_string(),
                    RsFilingStatus::MarriedJoint => "married_joint".to_string(),
                    RsFilingStatus::MarriedSeparate => "married_separate".to_string(),
                    RsFilingStatus::HeadOfHousehold => "head_of_household".to_string(),
                    RsFilingStatus::QualifyingWidow => "qualifying_widow".to_string(),
                }
            })
            .collect();

        // Input columns
        let mut input_cols: HashMap<String, Vec<f64>> = HashMap::new();
        for input_name in input_names {
            let values: Vec<f64> = results
                .iter()
                .map(|r| {
                    let (_, inputs, _) = r.as_ref().expect("missing scenario result");
                    inputs.get(*input_name).copied().unwrap_or(0.0)
                })
                .collect();
            input_cols.insert((*input_name).clone(), values);
        }

        // Output columns
        let mut output_cols: HashMap<String, Vec<f64>> = HashMap::new();
        for output_name in outputs {
            let values: Vec<f64> = results
                .iter()
                .map(|r| {
                    let (_, _, outputs) = r.as_ref().expect("missing scenario result");
                    *outputs
                        .get(output_name)
                        .expect("evaluated row missing a requested output")
                })
                .collect();
            output_cols.insert(output_name.clone(), values);
        }

        Ok((status_col, input_cols, output_cols))
    }
}

#[pymethods]
impl Graph {
    #[staticmethod]
    fn from_json(json: &str) -> PyResult<Self> {
        let graph = RsGraph::from_json(json)
            .map_err(|e| PyValueError::new_err(format!("Failed to parse graph: {}", e)))?;
        Ok(Graph {
            inner: Arc::new(graph),
        })
    }

    fn to_json(&self) -> PyResult<String> {
        self.inner
            .to_json()
            .map_err(|e| PyValueError::new_err(format!("Failed to serialize graph: {}", e)))
    }

    fn to_dot(&self) -> String {
        viz::to_dot(&self.inner)
    }

    fn node_names(&self) -> Vec<String> {
        self.inner
            .nodes
            .values()
            .filter_map(|n| n.name.clone())
            .collect()
    }

    fn input_names(&self) -> Vec<String> {
        self.inner
            .inputs
            .iter()
            .filter_map(|id| self.inner.nodes.get(id).and_then(|n| n.name.clone()))
            .collect()
    }

    fn output_names(&self) -> Vec<String> {
        self.inner
            .outputs
            .iter()
            .filter_map(|id| self.inner.nodes.get(id).and_then(|n| n.name.clone()))
            .collect()
    }

    fn imports(&self) -> Vec<(String, String, u16)> {
        self.inner
            .imports
            .iter()
            .map(|i| (i.form.clone(), i.line.clone(), i.year))
            .collect()
    }

    /// Evaluate scenarios defined by outer product of input ranges.
    ///
    /// Args:
    ///     inputs: Dict of input_name -> list of values to try
    ///     statuses: List of filing status strings
    ///     outputs: List of output node names to evaluate
    ///
    /// Returns:
    ///     Tuple of (status_col, input_cols, output_cols) where:
    ///       - status_col: list[str] of filing status strings
    ///       - input_cols: dict[str, list[float]] of input column data
    ///       - output_cols: dict[str, list[float]] of output column data
    fn eval_scenarios(
        &self,
        inputs: Bound<'_, PyDict>,
        statuses: Vec<String>,
        outputs: Vec<String>,
    ) -> PyResult<ScenarioColumns> {
        // Extract inputs dict to HashMap
        let inputs = self.read_input_columns(inputs)?;

        // Parse filing statuses
        let parsed_statuses: Vec<RsFilingStatus> = statuses
            .iter()
            .map(|s| parse_filing_status(s))
            .collect::<PyResult<Vec<_>>>()?;

        // Build cartesian product of all inputs × statuses
        let input_names: Vec<&String> = inputs.iter().map(|(name, _)| name).collect();
        let input_values: Vec<_> = inputs.iter().map(|(_, values)| values.as_slice()).collect();

        fn cartesian_rows(
            columns: &[&[ColumnValue]],
            statuses: &[RsFilingStatus],
            names: &[&String],
            current: &mut Vec<ColumnValue>,
            scenarios: &mut Vec<ScenarioRow>,
        ) {
            if let Some((column, rest)) = columns.split_first() {
                for value in *column {
                    current.push(value.clone());
                    cartesian_rows(rest, statuses, names, current, scenarios);
                    current.pop();
                }
                return;
            }
            let inputs = gather_scenario_inputs(names.iter().copied().zip(current.iter()));
            for &status in statuses {
                scenarios.push((scenarios.len(), status, inputs.clone()));
            }
        }

        let mut scenarios = Vec::new();
        cartesian_rows(
            &input_values,
            &parsed_statuses,
            &input_names,
            &mut Vec::new(),
            &mut scenarios,
        );

        self.evaluate_and_columnize(scenarios, &input_names, &outputs)
    }

    /// Evaluate scenarios defined by zipping input columns (not crossing).
    ///
    /// All input vectors and statuses must have the same length N. Each row i
    /// is evaluated with inputs[i] and statuses[i].
    #[pyo3(signature = (inputs, statuses, outputs))]
    fn eval_scenarios_zip(
        &self,
        inputs: Bound<'_, PyDict>,
        statuses: Vec<String>,
        outputs: Vec<String>,
    ) -> PyResult<ScenarioColumns> {
        let n = statuses.len();

        // Extract and validate inputs
        let inputs = self.read_input_columns(inputs)?;

        for (name, values) in &inputs {
            if values.len() != n {
                return Err(PyValueError::new_err(format!(
                    "Input '{}' has length {} but statuses has length {}",
                    name,
                    values.len(),
                    n
                )));
            }
        }

        // Parse per-row filing statuses
        let parsed_statuses: Vec<RsFilingStatus> = statuses
            .iter()
            .map(|s| parse_filing_status(s))
            .collect::<PyResult<Vec<_>>>()?;

        // Build scenarios by zipping
        let input_names: Vec<&String> = inputs.iter().map(|(name, _)| name).collect();
        let scenarios = parsed_statuses
            .into_iter()
            .enumerate()
            .map(|(row, status)| {
                let values = inputs.iter().map(|(name, values)| (name, &values[row]));
                (row, status, gather_scenario_inputs(values))
            })
            .collect();

        self.evaluate_and_columnize(scenarios, &input_names, &outputs)
    }
}

#[self_referencing]
struct OwnedRuntime {
    graph: Arc<RsGraph>,
    #[borrows(graph)]
    #[covariant]
    runtime: RsRuntime<'this>,
}

#[pyclass]
pub struct Runtime {
    inner: OwnedRuntime,
}

#[pymethods]
impl Runtime {
    #[new]
    fn new(graph: &Graph, filing_status: &FilingStatus) -> Self {
        let graph_arc = Arc::clone(&graph.inner);
        let status = filing_status.0;
        Runtime {
            inner: OwnedRuntimeBuilder {
                graph: graph_arc,
                runtime_builder: |graph: &Arc<RsGraph>| RsRuntime::new(graph, status),
            }
            .build(),
        }
    }

    fn set(&mut self, name: &str, value: Bound<'_, PyAny>) -> PyResult<()> {
        self.inner.with_runtime_mut(|rt| {
            let amount = fact_value(rt.graph(), name, &value)?;
            rt.set(name, amount)
                .map_err(|error| fact_error_to_py(value.py(), error))
        })
    }

    fn unset(&mut self, py: Python<'_>, name: &str) -> PyResult<()> {
        self.inner
            .with_runtime_mut(|rt| rt.unset(name).map_err(|error| fact_error_to_py(py, error)))
    }

    fn set_filing_status(&mut self, status: &FilingStatus) {
        self.inner
            .with_runtime_mut(|rt| rt.set_filing_status(status.0));
    }

    fn check_invariants(&mut self, py: Python<'_>, ids: Vec<String>) -> PyResult<()> {
        let ids: Vec<_> = ids.iter().map(String::as_str).collect();
        self.inner.with_runtime_mut(|rt| {
            rt.check_invariants(&ids)
                .map_err(|error| fact_error_to_py(py, error))
        })
    }

    /// The gradient method for this output and seed group, with a cold cache.
    fn _gradient_method(&self, output: &str, axes: Vec<String>) -> PyResult<&'static str> {
        self.inner
            .with_runtime(|rt| {
                let graph = rt.graph();
                let lookup = |name: &str| {
                    graph
                        .node_id_by_name(name)
                        .ok_or_else(|| EvalError::NodeNameNotFound(name.to_owned()))
                };
                let inputs = axes
                    .iter()
                    .map(|n| lookup(n))
                    .collect::<Result<Vec<_>, _>>()?;
                let mut cold = RsRuntime::with_inputs(
                    graph,
                    rt.filing_status(),
                    rt.trace_inputs().iter().map(|(&i, &v)| (i, v)),
                    (),
                );
                autodiff::gradient_method(&mut cold, lookup(output)?, &inputs)
            })
            .map_err(|e| PyValueError::new_err(e.to_string()))
    }

    /// Decision records by node and pass. Empty axes request point decisions only.
    fn _decision_trace(
        &self,
        output: &str,
        axes: Vec<String>,
    ) -> PyResult<crate::decisions::Trace> {
        self.inner
            .with_runtime(|rt| {
                crate::decisions::trace(
                    rt.graph(),
                    rt.filing_status(),
                    rt.trace_inputs(),
                    (),
                    output,
                    &axes,
                )
            })
            .map_err(|e| PyValueError::new_err(e.to_string()))
    }

    fn eval(&mut self, py: Python<'_>, name: &str) -> PyResult<f64> {
        self.inner
            .with_runtime_mut(|rt| rt.eval(name).map_err(|error| fact_error_to_py(py, error)))
    }

    fn gradient(&mut self, output: &str, input: &str) -> PyResult<f64> {
        self.inner.with_runtime_mut(|rt| {
            let output_id = rt
                .graph()
                .node_id_by_name(output)
                .ok_or_else(|| PyValueError::new_err(format!("Node not found: {}", output)))?;
            let input_id = rt
                .graph()
                .node_id_by_name(input)
                .ok_or_else(|| PyValueError::new_err(format!("Node not found: {}", input)))?;

            autodiff::gradient(rt, output_id, input_id)
                .map_err(|e| PyValueError::new_err(format!("{}", e)))
        })
    }

    /// Total derivative of `output` with respect to a quantity written into
    /// several input nodes at once.
    ///
    /// A natural input such as wage income reaches more than one node, so its
    /// derivative is the sum of the partials over every node it is written to.
    /// Ordinary smooth paths cost one backward pass regardless of how many
    /// are named; table quantization composes planning tangents. Nodes absent
    /// from the graph contribute nothing, which lets callers pass the full
    /// fan-out without first checking which forms are present in the graph.
    fn gradient_multi(&mut self, output: &str, inputs: Vec<String>) -> PyResult<f64> {
        self.inner.with_runtime_mut(|rt| {
            let output_id = rt
                .graph()
                .node_id_by_name(output)
                .ok_or_else(|| PyValueError::new_err(format!("Node not found: {}", output)))?;
            let input_ids: Vec<_> = inputs
                .iter()
                .filter_map(|name| rt.graph().node_id_by_name(name))
                .collect();
            if input_ids.is_empty() {
                return Err(PyValueError::new_err(format!(
                    "None of the input nodes were found: {}",
                    inputs.join(", ")
                )));
            }

            autodiff::gradient_sum(rt, output_id, &input_ids)
                .map_err(|e| PyValueError::new_err(format!("{}", e)))
        })
    }

    /// Total derivative of the sum of `outputs` with respect to a quantity
    /// written into several input nodes.
    fn gradient_multi_output(
        &mut self,
        outputs: Vec<String>,
        inputs: Vec<String>,
    ) -> PyResult<f64> {
        self.inner.with_runtime_mut(|rt| {
            if outputs.is_empty() {
                return Err(PyValueError::new_err(
                    "At least one output node is required",
                ));
            }
            let output_ids = outputs
                .iter()
                .map(|name| {
                    rt.graph()
                        .node_id_by_name(name)
                        .ok_or_else(|| PyValueError::new_err(format!("Node not found: {}", name)))
                })
                .collect::<PyResult<Vec<_>>>()?;
            let input_ids: Vec<_> = inputs
                .iter()
                .filter_map(|name| rt.graph().node_id_by_name(name))
                .collect();
            if input_ids.is_empty() {
                return Err(PyValueError::new_err(format!(
                    "None of the input nodes were found: {}",
                    inputs.join(", ")
                )));
            }

            autodiff::gradient_sum_outputs(rt, &output_ids, &input_ids)
                .map_err(|e| PyValueError::new_err(format!("{}", e)))
        })
    }

    /// Grouped total derivatives of the sum of `outputs`.
    ///
    /// Each inner input vector is one natural input's complete graph fan-out.
    /// Smooth groups share one reverse traversal per output; groups crossing
    /// an active kink preserve `gradient_multi_output`'s composed right-hand
    /// derivative convention.
    fn gradients_multi_output(
        &mut self,
        outputs: Vec<String>,
        input_groups: Vec<Vec<String>>,
    ) -> PyResult<Vec<f64>> {
        self.inner.with_runtime_mut(|rt| {
            if outputs.is_empty() {
                return Err(PyValueError::new_err(
                    "At least one output node is required",
                ));
            }
            let output_ids = outputs
                .iter()
                .map(|name| {
                    rt.graph()
                        .node_id_by_name(name)
                        .ok_or_else(|| PyValueError::new_err(format!("Node not found: {}", name)))
                })
                .collect::<PyResult<Vec<_>>>()?;
            let input_ids = input_groups
                .iter()
                .map(|inputs| {
                    let ids: Vec<_> = inputs
                        .iter()
                        .filter_map(|name| rt.graph().node_id_by_name(name))
                        .collect();
                    if ids.is_empty() {
                        Err(PyValueError::new_err(format!(
                            "None of the input nodes were found: {}",
                            inputs.join(", ")
                        )))
                    } else {
                        Ok(ids)
                    }
                })
                .collect::<PyResult<Vec<_>>>()?;

            autodiff::gradient_sums_outputs(rt, &output_ids, &input_ids)
                .map_err(|e| PyValueError::new_err(format!("{}", e)))
        })
    }

    /// Solve for the value of a quantity written into several input nodes.
    ///
    /// Each Newton step assigns the trial value to every named node and steps
    /// on their combined derivative. See `gradient_multi` for why.
    #[pyo3(signature = (output, target, for_inputs, initial_guess=None))]
    fn solve_multi(
        &mut self,
        output: &str,
        target: f64,
        for_inputs: Vec<String>,
        initial_guess: Option<f64>,
    ) -> PyResult<f64> {
        let guess = initial_guess.unwrap_or(target);
        self.inner.with_runtime_mut(|rt| {
            let output_id = rt
                .graph()
                .node_id_by_name(output)
                .ok_or_else(|| PyValueError::new_err(format!("Node not found: {}", output)))?;
            let input_ids: Vec<_> = for_inputs
                .iter()
                .filter_map(|name| rt.graph().node_id_by_name(name))
                .collect();
            if input_ids.is_empty() {
                return Err(PyValueError::new_err(format!(
                    "None of the input nodes were found: {}",
                    for_inputs.join(", ")
                )));
            }

            solver::solve_multi(rt, output_id, target, &input_ids, guess).map_err(solve_error_to_py)
        })
    }

    /// Solve for an input quantity against the sum of several output nodes.
    /// `max_iterations` caps Newton's iterations (default: the solver's own).
    #[pyo3(signature = (outputs, target, for_inputs, initial_guess=None, max_iterations=None))]
    fn solve_multi_output(
        &mut self,
        outputs: Vec<String>,
        target: f64,
        for_inputs: Vec<String>,
        initial_guess: Option<f64>,
        max_iterations: Option<u32>,
    ) -> PyResult<f64> {
        let guess = initial_guess.unwrap_or(target);
        self.inner.with_runtime_mut(|rt| {
            if outputs.is_empty() {
                return Err(PyValueError::new_err(
                    "At least one output node is required",
                ));
            }
            let output_ids = outputs
                .iter()
                .map(|name| {
                    rt.graph()
                        .node_id_by_name(name)
                        .ok_or_else(|| PyValueError::new_err(format!("Node not found: {}", name)))
                })
                .collect::<PyResult<Vec<_>>>()?;
            let input_ids: Vec<_> = for_inputs
                .iter()
                .filter_map(|name| rt.graph().node_id_by_name(name))
                .collect();
            if input_ids.is_empty() {
                return Err(PyValueError::new_err(format!(
                    "None of the input nodes were found: {}",
                    for_inputs.join(", ")
                )));
            }

            let config = solver::SolverConfig {
                max_iterations: max_iterations
                    .unwrap_or(solver::SolverConfig::default().max_iterations),
                ..solver::SolverConfig::default()
            };
            solver::solve_multi_output_with_config(
                rt,
                &output_ids,
                target,
                &input_ids,
                guess,
                &config,
            )
            .map_err(solve_error_to_py)
        })
    }

    #[pyo3(signature = (output, target, for_input, initial_guess=None))]
    fn solve(
        &mut self,
        output: &str,
        target: f64,
        for_input: &str,
        initial_guess: Option<f64>,
    ) -> PyResult<f64> {
        let guess = initial_guess.unwrap_or(target);
        self.inner.with_runtime_mut(|rt| {
            let graph = rt.graph();
            let output_id = graph
                .node_id_by_name(output)
                .ok_or_else(|| PyValueError::new_err(format!("Node not found: {}", output)))?;
            let input_id = graph
                .node_id_by_name(for_input)
                .ok_or_else(|| PyValueError::new_err(format!("Node not found: {}", for_input)))?;

            solver::solve(rt, output_id, target, input_id, guess).map_err(solve_error_to_py)
        })
    }
}

#[pyfunction]
fn _qa_natural_federal(py: Python<'_>, graph: &str, request: &str) -> PyResult<String> {
    match crate::exact_runtime::solver::run_federal(graph, request) {
        Ok(reply) => Ok(reply),
        Err(error) => Err(structured_error_py::to_py_err(py, &error)?),
    }
}

#[pyfunction]
fn _qa_ms_prepared(py: Python<'_>, graph: &str, request: &str) -> PyResult<String> {
    match crate::exact_runtime::solver::run_ms_prepared(graph, request) {
        Ok(reply) => Ok(reply),
        Err(error) => Err(structured_error_py::to_py_err(py, &error)?),
    }
}

#[pyfunction]
fn _qa_shadow_prepare(request: &str) -> PyResult<String> {
    crate::shadow_prep::shadow_prepare_json(request).map_err(PyValueError::new_err)
}

#[pymodule]
fn graphlib(m: &Bound<'_, PyModule>) -> PyResult<()> {
    m.add_class::<FilingStatus>()?;
    m.add_class::<Graph>()?;
    m.add_class::<Runtime>()?;
    m.add_class::<crate::python_exact::ExactGraph>()?;
    m.add_class::<crate::python_exact::ExactRuntime>()?;
    m.add_function(wrap_pyfunction!(
        crate::python_exact::_exact_whole_dollars,
        m
    )?)?;
    structured_error_py::register(m)?;
    m.add_function(wrap_pyfunction!(_qa_natural_federal, m)?)?;
    m.add_function(wrap_pyfunction!(_qa_ms_prepared, m)?)?;
    m.add_function(wrap_pyfunction!(_qa_shadow_prepare, m)?)?;
    Ok(())
}

// Raises native structured failures as tenforty.errors classes. The public
// Runtime solve methods use it; `_qa_raise_structured` lets tests build any
// record without a graph.
pub(crate) mod structured_error_py {
    use super::*;
    use crate::structured_error::{ErrorKind, ErrorStage, StructuredError};
    use pyo3::types::PyList;
    use pyo3::IntoPyObjectExt;
    use serde_json::Value;

    fn json_value(py: Python<'_>, value: &Value) -> PyResult<Py<PyAny>> {
        match value {
            Value::Null => Ok(py.None()),
            Value::Bool(value) => value.into_py_any(py),
            Value::Number(value) => {
                if let Some(value) = value.as_i64() {
                    value.into_py_any(py)
                } else if let Some(value) = value.as_u64() {
                    value.into_py_any(py)
                } else {
                    value.as_f64().expect("finite JSON number").into_py_any(py)
                }
            }
            Value::String(value) => value.into_py_any(py),
            Value::Array(values) => {
                let list = PyList::empty(py);
                for value in values {
                    list.append(json_value(py, value)?)?;
                }
                Ok(list.into_any().unbind())
            }
            Value::Object(values) => {
                let dict = PyDict::new(py);
                for (key, value) in values {
                    dict.set_item(key, json_value(py, value)?)?;
                }
                Ok(dict.into_any().unbind())
            }
        }
    }

    pub(crate) fn to_py_err(py: Python<'_>, error: &StructuredError) -> PyResult<PyErr> {
        let record = json_value(py, &error.as_record())?;
        let exception = py
            .import("tenforty.errors")?
            .getattr("_from_record")?
            .call1((record,))?;
        Ok(PyErr::from_value(exception))
    }

    #[pyfunction]
    #[pyo3(signature = (code, stage, node=None, operand=None))]
    fn _qa_raise_structured(
        py: Python<'_>,
        code: &str,
        stage: &str,
        node: Option<u32>,
        operand: Option<u32>,
    ) -> PyResult<()> {
        let kind = ErrorKind::from_code(code)
            .ok_or_else(|| PyValueError::new_err("unknown QA error code"))?;
        let stage = ErrorStage::from_name(stage)
            .ok_or_else(|| PyValueError::new_err("unknown QA error stage"))?;
        let mut error = match (kind, stage, node) {
            (ErrorKind::DivisionByZero, stage, Some(node)) => {
                StructuredError::from_eval(stage, crate::eval::EvalError::DivisionByZero(node))
            }
            (ErrorKind::NonfiniteInput, stage, None) => StructuredError::from_eval(
                stage,
                crate::eval::EvalError::NonFiniteInput {
                    name: "qa".into(),
                    value: f64::NAN,
                },
            ),
            (ErrorKind::ResourceLimit, ErrorStage::Directional, None) => {
                StructuredError::shape_limit()
            }
            _ => StructuredError::new(kind, stage, "QA structured graph failure".into()),
        };
        error.node = node;
        error.operand = operand;
        if kind == ErrorKind::InvariantFailed {
            error.set_invariant_comparison(9_007_199_254_740_993, 9_007_199_254_740_992, "<=");
        }
        Err(to_py_err(py, &error)?)
    }

    pub(super) fn register(module: &Bound<'_, PyModule>) -> PyResult<()> {
        module.add_function(wrap_pyfunction!(_qa_raise_structured, module)?)
    }
}

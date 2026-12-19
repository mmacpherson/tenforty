use std::rc::Rc;
use wasm_bindgen::prelude::*;

use ouroboros::self_referencing;

use std::collections::HashMap;

use crate::eval::{EvalError, Runtime as RsRuntime};
use crate::exact_graph::ExactGraph;
use crate::exact_limits::ExactLimits;
use crate::exact_number::Exact;
use crate::exact_point::{self, PointFailure};
use crate::fact::{ComparisonOp, FactUnit, INTEGER_LIMIT};
use crate::graph::NodeId;
use crate::graph::{FilingStatus as RsFilingStatus, Graph as RsGraph};
use crate::structured_error::{ErrorStage, StructuredError};
use crate::{autodiff, solver};

fn eval_error_to_js(error: EvalError) -> JsValue {
    let exception = js_sys::Error::new(&error.to_string());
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
        _ => return exception.into(),
    };
    let set = |object: &JsValue, name, value: JsValue| {
        let _ = js_sys::Reflect::set(object, &JsValue::from_str(name), &value);
    };
    let integer = |value: i128| {
        if (-INTEGER_LIMIT + 1..INTEGER_LIMIT).contains(&value) {
            JsValue::from_f64(value as f64)
        } else {
            // Decimal text preserves wide comparison details across JavaScript engines.
            JsValue::from_str(&value.to_string())
        }
    };
    set(exception.as_ref(), "code", JsValue::from_str(code));
    set(
        exception.as_ref(),
        "identifier",
        JsValue::from_str(identifier),
    );
    let details = js_sys::Object::new();
    if let EvalError::InvariantFailed {
        left, right, op, ..
    } = error
    {
        let operation = match op {
            ComparisonOp::Le => "le",
            ComparisonOp::Lt => "lt",
            ComparisonOp::Eq => "eq",
        };
        set(details.as_ref(), "left", integer(left));
        set(details.as_ref(), "right", integer(right));
        set(details.as_ref(), "op", JsValue::from_str(operation));
    }
    set(exception.as_ref(), "details", details.into());
    exception.into()
}

#[wasm_bindgen(inline_js = "export function coerceRuntimeNumber(value) { return +value; }")]
extern "C" {
    #[wasm_bindgen(catch, js_name = coerceRuntimeNumber)]
    fn coerce_runtime_number(value: &JsValue) -> Result<f64, JsValue>;
}

#[wasm_bindgen]
extern "C" {
    #[wasm_bindgen(typescript_type = "number")]
    pub type RuntimeNumber;
}

#[wasm_bindgen]
#[derive(Clone, Copy)]
pub struct FilingStatus(RsFilingStatus);

#[wasm_bindgen]
impl FilingStatus {
    pub fn single() -> Self {
        FilingStatus(RsFilingStatus::Single)
    }

    pub fn married_joint() -> Self {
        FilingStatus(RsFilingStatus::MarriedJoint)
    }

    pub fn married_separate() -> Self {
        FilingStatus(RsFilingStatus::MarriedSeparate)
    }

    pub fn head_of_household() -> Self {
        FilingStatus(RsFilingStatus::HeadOfHousehold)
    }

    pub fn qualifying_widow() -> Self {
        FilingStatus(RsFilingStatus::QualifyingWidow)
    }

    #[wasm_bindgen(js_name = fromString)]
    pub fn from_string(s: &str) -> Result<FilingStatus, JsError> {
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
            _ => Err(JsError::new(&format!("Unknown filing status: {}", s))),
        }
    }

    #[wasm_bindgen(js_name = toString)]
    pub fn format_status(&self) -> String {
        match self.0 {
            RsFilingStatus::Single => "single".to_string(),
            RsFilingStatus::MarriedJoint => "married_joint".to_string(),
            RsFilingStatus::MarriedSeparate => "married_separate".to_string(),
            RsFilingStatus::HeadOfHousehold => "head_of_household".to_string(),
            RsFilingStatus::QualifyingWidow => "qualifying_widow".to_string(),
        }
    }
}

/// A graph for both engines: values are evaluated exactly, slopes and
/// solves on floats.
#[wasm_bindgen]
pub struct Graph {
    inner: Rc<RsGraph>,
    exact: Rc<ExactGraph>,
}

/// A JavaScript Error carrying the structured code, category, stage and node.
fn structured_to_js(record: &crate::structured_error::StructuredError) -> JsValue {
    crate::structured_error_wasm::error_object(record)
        .unwrap_or_else(|_| JsError::new(&record.message).into())
}

fn point_failure_to_js(stage: ErrorStage, failure: PointFailure) -> JsValue {
    match failure {
        PointFailure::Eval(error) => exact_eval_error_to_js(stage, error),
        failure => structured_to_js(&exact_point::record(stage, failure)),
    }
}

/// An evaluation failure on the exact engine: the established JavaScript
/// error (its code, identifier and numeric details where it has them), with
/// the structured code, category, stage and node added.
fn exact_eval_error_to_js(stage: ErrorStage, error: EvalError) -> JsValue {
    let record = StructuredError::from_eval(stage, error.clone());
    let exception = eval_error_to_js(error);
    let set = |name: &str, value: JsValue| {
        let _ = js_sys::Reflect::set(&exception, &JsValue::from_str(name), &value);
    };
    let present = |name: &str| {
        js_sys::Reflect::get(&exception, &JsValue::from_str(name))
            .is_ok_and(|value| !value.is_undefined())
    };
    if !present("code") {
        set("code", JsValue::from_str(record.code()));
    }
    let category = serde_json::to_value(record.category())
        .ok()
        .and_then(|value| value.as_str().map(str::to_owned))
        .unwrap_or_default();
    set("category", JsValue::from_str(&category));
    let stage = serde_json::to_value(record.stage)
        .ok()
        .and_then(|value| value.as_str().map(str::to_owned))
        .unwrap_or_default();
    set("stage", JsValue::from_str(&stage));
    if let Some(node) = record.node {
        set("node", JsValue::from_f64(f64::from(node)));
    }
    exception
}

#[wasm_bindgen]
impl Graph {
    #[wasm_bindgen(js_name = fromJson)]
    pub fn from_json(json: &str) -> Result<Graph, JsValue> {
        let graph = RsGraph::from_json(json)
            .map_err(|e| JsValue::from(JsError::new(&format!("Failed to parse graph: {}", e))))?;
        let exact = ExactGraph::load(json, ExactLimits::default()).map_err(|error| {
            match StructuredError::from_load(error) {
                Ok(record) => structured_to_js(&record),
                Err(kind) => {
                    JsError::new(&format!("Failed to load exact graph: {}", kind.0)).into()
                }
            }
        })?;
        Ok(Graph {
            inner: Rc::new(graph),
            exact: Rc::new(exact),
        })
    }

    #[wasm_bindgen(js_name = toJson)]
    pub fn to_json(&self) -> Result<String, JsError> {
        self.inner
            .to_json()
            .map_err(|e| JsError::new(&format!("Failed to serialize graph: {}", e)))
    }

    #[wasm_bindgen(js_name = inputNames)]
    pub fn input_names(&self) -> Vec<String> {
        self.inner
            .inputs
            .iter()
            .filter_map(|id| self.inner.nodes.get(id).and_then(|n| n.name.clone()))
            .collect()
    }

    #[wasm_bindgen(js_name = outputNames)]
    pub fn output_names(&self) -> Vec<String> {
        self.inner
            .outputs
            .iter()
            .filter_map(|id| self.inner.nodes.get(id).and_then(|n| n.name.clone()))
            .collect()
    }
}

#[self_referencing]
struct OwnedRuntime {
    graph: Rc<RsGraph>,
    #[borrows(graph)]
    #[covariant]
    runtime: RsRuntime<'this>,
}

/// One return. `eval` and `checkInvariants` read the exact engine; the
/// gradient and solve methods read the float engine over the same inputs.
#[wasm_bindgen]
pub struct Runtime {
    inner: OwnedRuntime,
    exact: Rc<ExactGraph>,
    exact_inputs: HashMap<NodeId, Exact>,
    exact_cache: HashMap<NodeId, Exact>,
}

#[wasm_bindgen]
impl Runtime {
    #[wasm_bindgen(constructor)]
    pub fn new(graph: &Graph, filing_status: &FilingStatus) -> Self {
        let graph_rc = Rc::clone(&graph.inner);
        let status = filing_status.0;
        Runtime {
            inner: OwnedRuntimeBuilder {
                graph: graph_rc,
                runtime_builder: |graph: &Rc<RsGraph>| RsRuntime::new(graph, status),
            }
            .build(),
            exact: Rc::clone(&graph.exact),
            exact_inputs: HashMap::new(),
            exact_cache: HashMap::new(),
        }
    }

    pub fn set(&mut self, name: &str, value: &RuntimeNumber) -> Result<(), JsValue> {
        self.inner
            .with_runtime_mut(|rt| {
                let value: &JsValue = value.as_ref();
                let id = rt
                    .graph()
                    .node_id_by_name(name)
                    .ok_or_else(|| eval_error_to_js(EvalError::InputNotSet(name.to_owned())))?;
                let amount =
                    if let Some(spec) = rt.graph().writable_fact(id).map_err(eval_error_to_js)? {
                        value
                            .as_f64()
                            .or_else(|| {
                                (spec.unit == FactUnit::Bool)
                                    .then(|| {
                                        value
                                            .as_bool()
                                            .map(|boolean| if boolean { 1.0 } else { 0.0 })
                                    })
                                    .flatten()
                            })
                            .ok_or_else(|| {
                                eval_error_to_js(EvalError::FactValueDomain {
                                    name: name.to_owned(),
                                    domain: spec.unit,
                                })
                            })?
                    } else {
                        coerce_runtime_number(value)?
                    };
                rt.set(name, amount).map_err(eval_error_to_js)?;
                Ok((id, amount))
            })
            .and_then(|(id, amount)| {
                let exact = exact_point::read_input(&self.exact, id, name, amount)
                    .map_err(|failure| point_failure_to_js(ErrorStage::Set, failure))?;
                self.exact_inputs.insert(id, exact);
                self.exact_cache.clear();
                Ok(())
            })
    }

    pub fn unset(&mut self, name: &str) -> Result<(), JsValue> {
        self.inner
            .with_runtime_mut(|rt| rt.unset(name).map_err(eval_error_to_js))?;
        if let Some(id) = self.exact.data.node_id_by_name(name) {
            self.exact_inputs.remove(&id);
        }
        self.exact_cache.clear();
        Ok(())
    }

    #[wasm_bindgen(js_name = setFilingStatus)]
    pub fn set_filing_status(&mut self, status: &FilingStatus) {
        self.inner
            .with_runtime_mut(|rt| rt.set_filing_status(status.0));
        self.exact_cache.clear();
    }

    #[wasm_bindgen(js_name = checkInvariants)]
    pub fn check_invariants(&mut self, ids: Vec<String>) -> Result<(), JsValue> {
        let ids: Vec<_> = ids.iter().map(String::as_str).collect();
        let status = self.inner.borrow_runtime().filing_status();
        exact_point::check_invariants(&self.exact, status, &self.exact_inputs, &ids)
            .map_err(|error| exact_eval_error_to_js(ErrorStage::Invariant, error))
    }

    /// The nearest float to the exact value of a named node.
    pub fn eval(&mut self, name: &str) -> Result<f64, JsValue> {
        let id = self.exact.data.node_id_by_name(name).ok_or_else(|| {
            exact_eval_error_to_js(
                ErrorStage::Point,
                EvalError::NodeNameNotFound(name.to_owned()),
            )
        })?;
        let status = self.inner.borrow_runtime().filing_status();
        let cache = std::mem::take(&mut self.exact_cache);
        let (cache, views) =
            exact_point::evaluate(&self.exact, status, &self.exact_inputs, cache, &[id]);
        self.exact_cache = cache;
        Ok(views.map_err(|failure| point_failure_to_js(ErrorStage::Point, failure))?[0])
    }

    /// Derived values (a JSON list of `linear` / `ratio_percent`), each
    /// computed exactly and converted once; `null` where a ratio's
    /// denominator is not positive.
    #[wasm_bindgen(js_name = evalDerived)]
    pub fn eval_derived(&mut self, spec: &str) -> Result<Vec<JsValue>, JsValue> {
        let specs: Vec<exact_point::Derived> = serde_json::from_str(spec).map_err(|error| {
            JsValue::from(JsError::new(&format!(
                "Invalid derived specification: {error}"
            )))
        })?;
        let status = self.inner.borrow_runtime().filing_status();
        let cache = std::mem::take(&mut self.exact_cache);
        let (cache, views) =
            exact_point::evaluate_derived(&self.exact, status, &self.exact_inputs, cache, &specs);
        self.exact_cache = cache;
        let views = views.map_err(|failure| point_failure_to_js(ErrorStage::Output, failure))?;
        Ok(views
            .into_iter()
            .map(|view| view.map_or(JsValue::NULL, JsValue::from_f64))
            .collect())
    }

    pub fn gradient(&mut self, output: &str, input: &str) -> Result<f64, JsError> {
        self.inner.with_runtime_mut(|rt| {
            let output_id = rt
                .graph()
                .node_id_by_name(output)
                .ok_or_else(|| JsError::new(&format!("Node not found: {}", output)))?;
            let input_id = rt
                .graph()
                .node_id_by_name(input)
                .ok_or_else(|| JsError::new(&format!("Node not found: {}", input)))?;
            autodiff::gradient(rt, output_id, input_id).map_err(|e| JsError::new(&format!("{}", e)))
        })
    }

    /// Grouped total derivatives of the sum of `outputs`.
    ///
    /// `input_nodes` contains every graph node written by the public inputs,
    /// flattened group by group. `group_lengths` restores those public-input
    /// groups without requiring nested-array conversion at the WASM boundary.
    #[wasm_bindgen(js_name = gradientVector)]
    pub fn gradient_vector(
        &mut self,
        outputs: Vec<String>,
        input_nodes: Vec<String>,
        group_lengths: Vec<u32>,
    ) -> Result<Vec<f64>, JsError> {
        self.inner.with_runtime_mut(|rt| {
            if outputs.is_empty() {
                return Err(JsError::new("At least one output node is required"));
            }
            let output_ids = outputs
                .iter()
                .map(|name| {
                    rt.graph()
                        .node_id_by_name(name)
                        .ok_or_else(|| JsError::new(&format!("Node not found: {}", name)))
                })
                .collect::<Result<Vec<_>, _>>()?;

            let expected_nodes: usize = group_lengths.iter().map(|length| *length as usize).sum();
            if expected_nodes != input_nodes.len() {
                return Err(JsError::new(&format!(
                    "Input group lengths describe {} nodes, received {}",
                    expected_nodes,
                    input_nodes.len()
                )));
            }

            let mut offset = 0;
            let input_ids = group_lengths
                .iter()
                .map(|length| {
                    let end = offset + *length as usize;
                    let names = &input_nodes[offset..end];
                    offset = end;
                    if names.is_empty() {
                        return Err(JsError::new("Input groups cannot be empty"));
                    }
                    names
                        .iter()
                        .map(|name| {
                            rt.graph()
                                .node_id_by_name(name)
                                .ok_or_else(|| JsError::new(&format!("Node not found: {}", name)))
                        })
                        .collect::<Result<Vec<_>, _>>()
                })
                .collect::<Result<Vec<_>, _>>()?;

            autodiff::gradient_sums_outputs(rt, &output_ids, &input_ids)
                .map_err(|e| JsError::new(&format!("{}", e)))
        })
    }

    /// Solve on the float engine. On success the solved input is written to
    /// both engines; on failure both keep the input as it was set.
    pub fn solve(
        &mut self,
        output: &str,
        target: f64,
        for_input: &str,
        initial_guess: Option<f64>,
    ) -> Result<f64, JsValue> {
        let guess = initial_guess.unwrap_or(target);
        let (input_id, original, result) = self.inner.with_runtime_mut(|rt| {
            let output_id = rt
                .graph()
                .node_id_by_name(output)
                .ok_or_else(|| JsError::new(&format!("Node not found: {}", output)))?;
            let input_id = rt
                .graph()
                .node_id_by_name(for_input)
                .ok_or_else(|| JsError::new(&format!("Node not found: {}", for_input)))?;
            let original = rt.input_value(input_id);
            let result = solver::solve(rt, output_id, target, input_id, guess);
            if result.is_err() {
                rt.restore_input(input_id, original);
            }
            Ok::<_, JsError>((input_id, original, result))
        })?;
        let solved =
            result.map_err(|error| structured_to_js(&StructuredError::from_solve(error)))?;
        match exact_point::read_input(&self.exact, input_id, for_input, solved) {
            Ok(exact) => {
                self.exact_inputs.insert(input_id, exact);
                self.exact_cache.clear();
                Ok(solved)
            }
            Err(_) => {
                self.inner
                    .with_runtime_mut(|rt| rt.restore_input(input_id, original));
                Err(JsError::new(
                    "The solved input could not be read exactly; both engines keep the input as set",
                )
                .into())
            }
        }
    }
}

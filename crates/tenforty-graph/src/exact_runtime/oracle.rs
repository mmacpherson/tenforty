use super::*;
use crate::eval::EvalError;
use crate::graph::GraphError;
use crate::operations::{certified::DirectionError, Mode};
use serde::Deserialize;
use serde_json::{json, Value};
use std::collections::HashSet;
use std::fs::File;
use std::io::{BufRead, BufReader, BufWriter, Write};

#[derive(Deserialize)]
struct Request {
    id: Value,
    #[serde(default)]
    limits: ExactLimits,
    #[serde(flatten)]
    action: Action,
}

#[derive(Deserialize)]
#[serde(tag = "action", rename_all = "snake_case")]
enum Action {
    Eval {
        graph: Value,
        filing_status: FilingStatus,
        #[serde(default)]
        sets: Vec<Assignment>,
        output: NodeId,
        #[serde(default)]
        trace: bool,
    },
    Directional {
        graph: Value,
        filing_status: FilingStatus,
        #[serde(default)]
        sets: Vec<Assignment>,
        output: NodeId,
        group: Vec<NodeId>,
        mode: DirectionalMode,
        #[serde(default)]
        trace: bool,
        #[serde(default)]
        tangent_only: bool,
    },
    DirectionalBatch {
        graph: Value,
        filing_status: FilingStatus,
        #[serde(default)]
        sets: Vec<Assignment>,
        outputs: Vec<NodeId>,
        groups: Vec<Vec<NodeId>>,
        mode: DirectionalMode,
        #[serde(default)]
        trace: bool,
        #[serde(default)]
        tangent_only: bool,
    },
    RoundtripGraph {
        graph: Value,
    },
    EvalBatch {
        graph: Value,
        rows: Vec<BatchRow>,
    },
    ConvertF64 {
        f64_bits: String,
    },
    ExactToF64Bits {
        exact: RatioText,
    },
}

#[derive(Deserialize)]
struct BatchRow {
    id: Value,
    filing_status: FilingStatus,
    sets: Vec<Assignment>,
    outputs: Vec<NodeId>,
}

#[derive(Deserialize)]
struct Assignment {
    name: String,
    #[serde(flatten)]
    value: Input,
}

#[derive(Deserialize)]
#[serde(rename_all = "snake_case")]
enum Input {
    Exact(RatioText),
    F64Bits(String),
}

#[derive(Deserialize)]
#[serde(rename_all = "snake_case")]
enum DirectionalMode {
    True,
    Planning,
}

fn decode_bits(bits: &str) -> f64 {
    assert_eq!(bits.len(), 16, "expected 16 hexadecimal binary64 digits");
    f64::from_bits(u64::from_str_radix(bits, 16).expect("invalid f64 bits"))
}

fn error(stage: &str, kind: &str, node: Option<NodeId>, name: Option<String>) -> Value {
    let mut response = json!({"ok": false, "stage": stage, "kind": kind});
    if let Some(node) = node {
        response["node"] = json!(node);
    }
    if let Some(name) = name {
        response["name"] = json!(name);
    }
    response
}

fn load(graph: &Value, limits: ExactLimits) -> Result<ExactGraph, Value> {
    ExactGraph::load(&graph.to_string(), limits).map_err(|err| {
        let shared_table = err.status.and(err.name.clone());
        let mut response = error("load", err.kind, err.node, err.name);
        if let (Some(status), Some(table), Some(bracket)) = (err.status, shared_table, err.bracket)
        {
            response["status"] = json!(status);
            response["table"] = json!(table);
            response["bracket"] = json!(bracket);
        }
        if let Some(field) = err.field {
            response["field"] = json!(field);
        }
        response
    })
}

pub(super) fn eval_error(err: EvalError) -> Value {
    let (kind, node, name) = match err {
        EvalError::RequiredFact(name) => ("required_fact", None, Some(name)),
        EvalError::NonWritableNode(name) => ("non_writable_node", None, Some(name)),
        EvalError::StubWrite { name, .. } => ("stub_write", None, Some(name)),
        EvalError::FactValueDomain { name, .. } => ("fact_value_domain", None, Some(name)),
        EvalError::DiscreteAxis(name) => ("discrete_axis", None, Some(name)),
        EvalError::UnknownInvariant(id) => ("unknown_invariant", None, Some(id)),
        EvalError::InvariantFailed { id, .. } => ("invariant_failed", None, Some(id)),
        EvalError::InvariantIntegerDomain { id, node } => {
            ("invariant_integer_domain", node, Some(id))
        }
        EvalError::InvariantResourceLimit(id) => ("resource_limit", None, Some(id)),
        EvalError::InputNotSet(name) => ("unknown_input", None, Some(name)),
        EvalError::NonFiniteInput { name, .. } => ("nonfinite_input", None, Some(name)),
        EvalError::NodeNotFound(id) | EvalError::Graph(GraphError::NodeNotFound(id)) => {
            ("node_not_found", Some(id), None)
        }
        EvalError::NodeNameNotFound(name) => ("node_name_not_found", None, Some(name)),
        EvalError::TableNotFound(name) => ("table_not_found", None, Some(name)),
        EvalError::DivisionByZero(id) => ("division_by_zero", Some(id), None),
        EvalError::ResourceLimit(id) => ("resource_limit", Some(id), None),
        EvalError::CycleDetected(_) | EvalError::Graph(GraphError::CycleDetected(_)) => {
            ("cycle", None, None)
        }
        EvalError::Graph(GraphError::InvalidTaxTableQuantize(id)) => {
            ("invalid_quantizer", Some(id), None)
        }
    };
    error("eval", kind, node, name)
}

fn directional_value(value: super::directional::DirectionalValue) -> Value {
    let mut result = json!({
        "ok": true,
        "point": value.point.wire(),
        "tangent": value.tangent.as_ref().map(Exact::wire),
    });
    if let Some(germ) = value.germ {
        result["limit"] = json!(germ.limit.wire());
        result["motion"] = json!(germ.motion.label());
        result["affine_slope"] = json!(germ.affine.as_ref().map(Exact::wire));
    }
    result
}

fn directional_error(err: DirectionError) -> Value {
    let (kind, node, operand) = match err {
        DirectionError::Evaluation(eval) => {
            let mut result = eval_error(eval);
            result["stage"] = json!("directional");
            return result;
        }
        DirectionError::UnresolvedSide { node, operand } => {
            ("unresolved_side", node, Some(operand))
        }
        DirectionError::UnresolvedLimit { node, operand } => {
            ("unresolved_limit", node, Some(operand))
        }
        DirectionError::InvalidSeed(node) => ("invalid_seed", node, None),
    };
    let mut result = error("directional", kind, Some(node), None);
    if let Some(operand) = operand {
        result["operand"] = json!(operand);
    }
    result
}

fn set_inputs(runtime: &mut ExactRuntime<'_>, sets: Vec<Assignment>) -> Result<(), Value> {
    for set in sets {
        match set.value {
            Input::Exact(ratio) => runtime.set_ratio(&set.name, &ratio),
            Input::F64Bits(bits) => runtime.set_f64(&set.name, decode_bits(&bits)),
        }
        .map_err(|err| error("set", err.kind, err.node, Some(err.name)))?;
    }
    Ok(())
}

fn action(action: Action, limits: ExactLimits) -> Result<Value, Value> {
    match action {
        Action::Eval {
            graph,
            filing_status,
            sets,
            output,
            trace,
        } => {
            let graph = load(&graph, limits)?;
            let mut runtime = ExactRuntime::new(&graph, filing_status);
            set_inputs(&mut runtime, sets)?;
            let evaluation = runtime.evaluate(&[output], trace);
            let mut response = match evaluation.result {
                Ok(values) => json!({"ok": true, "value": values[0].wire()}),
                Err(err) => eval_error(err),
            };
            if let Some(requests) = evaluation.requests {
                response["requests"] = json!(requests);
                response["cache"] = json!(evaluation.cache);
                response["work"] = json!(evaluation.work);
                response["peak_value_bits"] = json!(evaluation.peak_value_bits);
            }
            Ok(response)
        }
        Action::Directional {
            graph,
            filing_status,
            sets,
            output,
            group,
            mode,
            trace,
            tangent_only,
        } => {
            let graph = load(&graph, limits)?;
            let mut runtime = ExactRuntime::new(&graph, filing_status);
            set_inputs(&mut runtime, sets)?;
            let mode = match mode {
                DirectionalMode::True => Mode::True,
                DirectionalMode::Planning => Mode::Planning,
            };
            let response =
                super::directional::query(&runtime, output, &group, mode, trace, tangent_only);
            let mut output = match response.result {
                Ok(value) => directional_value(value),
                Err(super::directional::QueryError::ShapeResourceLimit) => {
                    error("directional", "resource_limit", None, None)
                }
                Err(super::directional::QueryError::Point(err)) => eval_error(err),
                Err(super::directional::QueryError::Direction(err)) => directional_error(err),
            };
            if let Some(trace) = response.trace {
                output["trace"] = json!(trace);
            }
            Ok(output)
        }
        Action::DirectionalBatch {
            graph,
            filing_status,
            sets,
            outputs,
            groups,
            mode,
            trace,
            tangent_only,
        } => {
            let graph = load(&graph, limits)?;
            let mut runtime = ExactRuntime::new(&graph, filing_status);
            set_inputs(&mut runtime, sets)?;
            let mode = match mode {
                DirectionalMode::True => Mode::True,
                DirectionalMode::Planning => Mode::Planning,
            };
            let response = super::directional::query_batch(
                &runtime,
                &outputs,
                &groups,
                mode,
                trace,
                tangent_only,
            );
            let mut output = match response.result {
                Ok(rows) => {
                    let results: Vec<Vec<_>> = rows
                        .into_iter()
                        .map(|row| row.into_iter().map(directional_value).collect())
                        .collect();
                    json!({"ok": true, "results": results})
                }
                Err(super::directional::QueryError::ShapeResourceLimit) => {
                    error("directional", "resource_limit", None, None)
                }
                Err(super::directional::QueryError::Point(err)) => eval_error(err),
                Err(super::directional::QueryError::Direction(err)) => directional_error(err),
            };
            if let Some(trace) = response.trace {
                output["trace"] = json!(trace);
            }
            Ok(output)
        }
        Action::EvalBatch { graph, rows } => {
            let graph = load(&graph, limits)?;
            let mut ids = HashSet::new();
            let rows: Vec<_> = rows
                .into_iter()
                .map(|row| {
                    assert!(ids.insert(row.id.clone()), "duplicate batch row id");
                    let mut runtime = ExactRuntime::new(&graph, row.filing_status);
                    let mut result = if let Err(error) = set_inputs(&mut runtime, row.sets) {
                        error
                    } else {
                        match runtime.evaluate(&row.outputs, false).result {
                            Ok(values) => json!({
                                "ok": true,
                                "values": values.iter().map(Exact::wire).collect::<Vec<_>>(),
                            }),
                            Err(error) => eval_error(error),
                        }
                    };
                    result["id"] = row.id;
                    result
                })
                .collect();
            Ok(json!({"ok": true, "rows": rows}))
        }
        Action::RoundtripGraph { graph } => {
            let graph = load(&graph, limits)?;
            let canonical = graph.encode().expect("serialize exact graph");
            let graph = ExactGraph::load(&canonical, limits).expect("reload canonical exact graph");
            let output: Value =
                serde_json::from_str(&graph.encode().expect("serialize reloaded graph"))
                    .expect("parse canonical JSON");
            Ok(json!({"ok": true, "graph": output}))
        }
        Action::ConvertF64 { f64_bits } => {
            if !limits.valid() {
                return Err(error("set", "invalid_limits", None, None));
            }
            let meter = WorkMeter::new(limits, limits.set_work);
            let exact = convert_f64(decode_bits(&f64_bits), &meter)
                .map_err(|kind| error("set", kind, None, None))?;
            Ok(json!({"ok": true, "value": exact.wire()}))
        }
        Action::ExactToF64Bits { exact } => {
            if !limits.valid() {
                return Err(error("set", "invalid_limits", None, None));
            }
            let meter = WorkMeter::new(limits, limits.set_work);
            let exact = Exact::from_ratio(&exact, &meter).map_err(|err| {
                let kind = match err {
                    NumberError::Invalid => "invalid_scalar",
                    NumberError::Limit => "resource_limit",
                };
                error("set", kind, None, None)
            })?;
            let bits = exact
                .to_f64(&meter)
                .map_err(|kind| error("output", kind, None, None))?
                .to_bits();
            Ok(json!({"ok": true, "f64_bits": format!("{bits:016x}")}))
        }
    }
}

#[test]
#[ignore = "run explicitly with independent JSONL requests"]
fn jsonl() {
    let input = std::env::var_os("TENFORTY_EXACT_ORACLE_IN").expect("set oracle input file");
    let output = std::env::var_os("TENFORTY_EXACT_ORACLE_OUT").expect("set oracle response file");
    let input = BufReader::new(File::open(input).expect("open oracle input"));
    let mut output = BufWriter::new(File::create(output).expect("create oracle response file"));
    let mut ids = HashSet::new();
    for line in input.lines() {
        let request: Request =
            serde_json::from_str(&line.expect("read request")).expect("decode JSONL request");
        assert!(
            request.id.is_string() || request.id.is_i64() || request.id.is_u64(),
            "invalid id"
        );
        assert!(ids.insert(request.id.clone()), "duplicate request id");
        let mut response = action(request.action, request.limits).unwrap_or_else(|error| error);
        response["id"] = request.id;
        serde_json::to_writer(&mut output, &response).expect("encode response");
        writeln!(output).expect("separate JSONL responses");
    }
    output.flush().expect("flush oracle responses");
}

#[path = "directional_tests.rs"]
mod directional_tests;

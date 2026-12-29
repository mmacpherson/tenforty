use super::*;
use serde::Deserialize;
use serde_json::{json, Value};
use std::fs::File;
use std::io::{BufRead, BufReader, BufWriter, Write};

#[derive(Deserialize)]
struct Assignment {
    node: NodeId,
    value: RatioText,
}

#[derive(Deserialize)]
struct Request {
    graph: Value,
    status: FilingStatus,
    #[serde(default)]
    inputs: Vec<Assignment>,
    outputs: Vec<NodeId>,
    axes: Vec<NodeId>,
    seed_bits: String,
    lower_bits: Option<String>,
    upper_bits: Option<String>,
    target: Amount,
    tolerance: Amount,
    policy: Policy,
    mode: Mode,
    max_trials: Option<u32>,
    work: Option<u64>,
}

fn response(request: Request) -> Value {
    match run_request(request) {
        Ok(Outcome {
            result,
            stats,
            work,
        }) => match result {
            Ok(trial) => report(trial_json(&trial), Value::Null, stats, work),
            Err(error) => report(Value::Null, failure_json(error), stats, work),
        },
        Err(error) => report(Value::Null, failure_json(error), Stats::default(), 0),
    }
}

fn run_request(request: Request) -> Result<Outcome, Failure> {
    let limits = ExactLimits::default();
    let graph = ExactGraph::load(&request.graph.to_string(), limits).map_err(Failure::Load)?;
    let mut runtime = ExactRuntime::new(&graph, request.status);
    for Assignment { node, value } in request.inputs {
        if !matches!(
            graph.data.nodes.get(&node).map(|node| &node.op),
            Some(Op::Input | Op::Fact { .. })
        ) {
            return Err(Failure::Invalid("invalid_axis", Some(node))
                .at_stage(crate::structured_error::ErrorStage::Prepare));
        }
        let meter = WorkMeter::new(limits, limits.set_work);
        let normalized = Amount::Ratio(value)
            .read(
                OperationSite {
                    node,
                    meter: Some(&meter),
                },
                &meter,
            )
            .map_err(|error| error.at_stage(crate::structured_error::ErrorStage::Prepare))?;
        graph
            .data
            .validate_set(node, &normalized)
            .map_err(|error| {
                Failure::from(error).at_stage(crate::structured_error::ErrorStage::Prepare)
            })?;
        runtime.inputs.insert(node, normalized);
    }
    let config = Config {
        coordinates: Coordinates::Binary64,
        seed: decode_bits(&request.seed_bits)?,
        lower: request.lower_bits.as_deref().map(decode_bits).transpose()?,
        upper: request.upper_bits.as_deref().map(decode_bits).transpose()?,
        target: request.target,
        tolerance: request.tolerance,
        policy: request.policy,
        mode: request.mode,
        max_trials: request.max_trials.unwrap_or(100),
        work: request.work.unwrap_or(limits.eval_work),
    };
    Ok(solve(&runtime, &request.outputs, &request.axes, config))
}

fn trial_json(trial: &Trial) -> Value {
    json!({
        "bits": format!("{:016x}", trial.bits),
        "coordinate": trial.coordinate.wire(),
        "residual": trial.residual.wire(),
    })
}

fn failure_json(error: Failure) -> Value {
    use crate::structured_error::{ErrorKind, ErrorStage, StructuredError};
    let record = error.into_structured().unwrap_or_else(|code| {
        let mut record = StructuredError::new(
            ErrorKind::InternalError,
            ErrorStage::Internal,
            format!("Unmapped native solver failure: {code}"),
        );
        record.details.insert("unmapped_code".into(), json!(code));
        record
    });
    let mut response = json!({"kind": record.code(), "stage": record.stage});
    if let Some(node) = record.node {
        response["node"] = json!(node);
    }
    if let Some(operand) = record.operand {
        response["guard"] = json!(operand);
    }
    if let Some(name) = record.name {
        response["name"] = json!(name);
    }
    if let Some(field) = record.field {
        response["field"] = json!(field);
    }
    for key in ["status", "bracket"] {
        if let Some(value) = record.details.get(key) {
            response[key] = value.clone();
        }
    }
    if let Some(endpoints) = record.details.get("endpoints") {
        response["endpoints"] = endpoints.clone();
    }
    response
}

fn report(result: Value, error: Value, stats: Stats, work: u64) -> Value {
    json!({"result": result, "error": error, "work": work, "trials": stats.trials,
           "replays": stats.replays, "work_before_replay": stats.work_before_replay})
}

#[test]
#[ignore = "requires private exact solver request and response paths"]
fn exact_solver_jsonl() {
    let read = File::open(std::env::var_os("TENFORTY_EXACT_SOLVER_REQUESTS").unwrap()).unwrap();
    let write = File::create(std::env::var_os("TENFORTY_EXACT_SOLVER_RESPONSES").unwrap()).unwrap();
    let mut output = BufWriter::new(write);
    for line in BufReader::new(read).lines() {
        let request = serde_json::from_str(&line.unwrap()).unwrap();
        writeln!(output, "{}", response(request)).unwrap();
    }
    output.flush().unwrap();
}

fn fixture() -> Value {
    json!({
        "graph": {
            "meta": {"schema_version": 2},
            "nodes": {
                "0": {"id": 0, "name": "x", "op": {"type": "input"}},
                "1": {"id": 1, "op": {"type": "literal", "value": {"n":"18014398509481984","d":"1"}}},
                "2": {"id": 2, "op": {"type": "literal", "value": {"n":"1","d":"1"}}},
                "3": {"id": 3, "op": {"type": "literal", "value": {"n":"-18014398509481984","d":"1"}}}
            },
            "outputs": [0, 1, 2, 3]
        },
        "status": "single", "outputs": [1, 2, 3], "axes": [0],
        "seed_bits": "8000000000000000", "target": {"n":"1","d":"1"},
        "tolerance": {"n":"0","d":"1"}, "policy": "inclusive", "mode": "newton"
    })
}

fn solve_fixture(request: Value) -> Value {
    response(serde_json::from_value(request).unwrap())
}

#[test]
fn exact_depth_limit_evaluates_and_solves_on_a_small_stack() {
    std::thread::Builder::new()
        .stack_size(128 * 1024)
        .spawn(|| {
            for alternating in [false, true] {
                let mut nodes = serde_json::Map::new();
                nodes.insert("0".into(), json!({"id": 0, "name": "x", "op": {"type": "input"}}));
                let mut sign = 1;
                for id in 1..512 {
                    let op = if alternating && id % 2 == 0 {
                        json!({"type": "if_positive", "cond": 0, "then": id - 1, "otherwise": id - 1})
                    } else {
                        sign = -sign;
                        json!({"type": "neg", "arg": id - 1})
                    };
                    nodes.insert(id.to_string(), json!({"id": id, "op": op}));
                }
                let graph = ExactGraph::load(
                    &json!({"meta": {"schema_version": 2}, "nodes": nodes, "outputs": [511]}).to_string(),
                    ExactLimits::default(),
                ).unwrap();
                let mut runtime = ExactRuntime::new(&graph, FilingStatus::Single);
                runtime.set_f64("x", 1.0).unwrap();
                assert_eq!(runtime.evaluate(&[511], false).result.unwrap()[0].wire().n, sign.to_string());
                for mode in [DirectionalMode::True, DirectionalMode::Planning] {
                    let value = directional::query(&runtime, 511, &[0], mode, false, false)
                        .result.ok().expect("directional evaluation at depth limit");
                    assert_eq!(value.point.wire().n, sign.to_string());
                    assert_eq!(value.tangent.unwrap().wire().n, sign.to_string());
                }
                let result = solve(&runtime, &[511], &[0], Config {
                    coordinates: Coordinates::Binary64,
                    seed: 1.0,
                    lower: None,
                    upper: None,
                    target: Amount::Ratio(RatioText { n: (sign * 3).to_string(), d: "1".into() }),
                    tolerance: Amount::Ratio(RatioText { n: "0".into(), d: "1".into() }),
                    policy: Policy::Inclusive,
                    mode: Mode::Newton,
                    max_trials: 2,
                    work: runtime.limits.eval_work,
                });
                assert_eq!(result.result.ok().expect("solve at depth limit").bits, 3.0f64.to_bits());
                assert_eq!(result.stats.replays, 1);
            }
        }).unwrap().join().unwrap();
}

#[test]
fn exact_solver_ordered_sum_replays_negative_zero() {
    let result = solve_fixture(fixture());
    assert_eq!(result["error"], Value::Null);
    assert_eq!(
        result["result"],
        json!({
            "bits": "8000000000000000", "coordinate":{"n":"0","d":"1"},
            "residual":{"n":"0","d":"1"}
        })
    );
    assert_eq!(result["replays"], 1);
}

#[test]
fn exact_solver_rejects_duplicate_axes_before_trials() {
    let mut request = fixture();
    request["axes"] = json!([0, 0]);
    let result = solve_fixture(request);
    assert_eq!(result["error"]["kind"], "duplicate_axis");
    assert_eq!(result["trials"], 0);
}

#[test]
fn exact_solver_charges_replay_to_the_same_ledger() {
    let mut request = fixture();
    let sufficient = solve_fixture(request.clone());
    assert_eq!(sufficient["error"], Value::Null);
    request["work"] = sufficient["work_before_replay"].clone();
    let limited = solve_fixture(request.clone());
    assert_eq!(limited["error"]["kind"], "resource_limit");
    assert_eq!(limited["trials"], 1);
    assert_eq!(limited["replays"], 1);

    // After the accepted trial, enough work for output serialization alone
    // still cannot replace an actual fresh evaluation.
    // Each 0/1 output has one value bit and costs 8×(1+1)×(1+1)^2.
    request["work"] = json!(sufficient["work_before_replay"].as_u64().unwrap() + 128);
    let serialization_only = solve_fixture(request.clone());
    assert_eq!(serialization_only["error"]["kind"], "resource_limit");
    assert_eq!(serialization_only["error"]["stage"], "replay");
    assert_eq!(serialization_only["replays"], 1);

    // The last charged unit fails during mandatory replay output reservation.
    request["work"] = json!(sufficient["work"].as_u64().unwrap() - 1);
    let last_unit = solve_fixture(request);
    assert_eq!(last_unit["error"]["kind"], "resource_limit");
    assert_eq!(last_unit["error"]["stage"], "replay");
    assert_eq!(last_unit["result"], Value::Null);
}

#[test]
fn exact_solver_tolerance_boundary_is_explicit() {
    let mut request = fixture();
    request["target"]["n"] = json!("0");
    request["tolerance"]["n"] = json!("1");
    let inclusive = solve_fixture(request.clone());
    assert_eq!(inclusive["result"]["residual"], json!({"n":"1","d":"1"}));
    request["policy"] = json!("strict");
    assert_eq!(solve_fixture(request)["error"]["kind"], "no_progress");
}

#[test]
fn exact_solver_extreme_bounds_preserve_midpoint_and_trial_limits() {
    let mut request = fixture();
    request["outputs"] = json!([0]);
    request["mode"] = json!("bisection");
    request["lower_bits"] = json!("ffefffffffffffff");
    request["upper_bits"] = json!("7fefffffffffffff");
    request["target"]["n"] = json!("0");
    request["max_trials"] = json!(2);
    let limited = solve_fixture(request.clone());
    assert_eq!(limited["error"]["kind"], "iteration_limit");
    assert_eq!(limited["trials"], 2);
    request["max_trials"] = json!(3);
    let accepted = solve_fixture(request);
    assert_eq!(
        accepted["result"]["coordinate"],
        json!({"n": "0", "d": "1"})
    );
    assert_eq!(accepted["trials"], 3);
    assert_eq!(accepted["replays"], 1);
}

#[test]
fn exact_solver_trial_overrides_do_not_change_snapshot() {
    let request = fixture();
    let graph = ExactGraph::load(&request["graph"].to_string(), ExactLimits::default()).unwrap();
    let mut runtime = ExactRuntime::new(&graph, FilingStatus::Single);
    runtime.set_f64("x", 7.0).unwrap();
    let config = |work| Config {
        coordinates: Coordinates::Binary64,
        seed: 0.0,
        lower: None,
        upper: None,
        target: Amount::Ratio(RatioText {
            n: "3".into(),
            d: "1".into(),
        }),
        tolerance: Amount::Ratio(RatioText {
            n: "0".into(),
            d: "1".into(),
        }),
        policy: Policy::Inclusive,
        mode: Mode::Newton,
        max_trials: 2,
        work,
    };
    let outcome = solve(&runtime, &[0], &[0], config(runtime.limits.eval_work));
    let trial = outcome.result.ok().expect("solve identity graph");
    assert_eq!(trial.bits, 3.0f64.to_bits());
    assert_eq!(outcome.stats.trials, 2);
    let failed = solve(
        &runtime,
        &[0],
        &[0],
        config(outcome.stats.work_before_replay.unwrap()),
    );
    let failure = failed
        .result
        .err()
        .expect("replay exhausts")
        .into_structured()
        .unwrap();
    assert_eq!(failure.code(), "resource_limit");
    assert_eq!(failure.stage, crate::structured_error::ErrorStage::Replay);
    assert_eq!(failure.node, Some(0));
    assert_eq!(
        runtime.evaluate(&[0], false).result.unwrap()[0].wire().n,
        "7"
    );
}

#[test]
fn exact_solver_newton_sums_all_output_tangents() {
    let mut request = fixture();
    request["graph"]["nodes"]["4"] = json!({
        "id": 4, "op": {"type": "add", "left": 0, "right": 0}
    });
    request["outputs"] = json!([0, 4]);
    request["target"]["n"] = json!("3");
    request["max_trials"] = json!(2);
    let reply = solve_fixture(request);
    assert_eq!(reply["result"]["bits"], "3ff0000000000000");
    assert_eq!(reply["trials"], 2);
}

#[test]
fn solver_failure_records_keep_actual_point_and_replay_stage() {
    let mut domain = fixture();
    domain["graph"]["nodes"]["4"] =
        json!({"id":4,"op":{"type":"literal","value":{"n":"0","d":"1"}}});
    domain["graph"]["nodes"]["5"] = json!({"id":5,"op":{"type":"div","left":2,"right":4}});
    domain["outputs"] = json!([5]);
    let failure = solve_fixture(domain);
    assert_eq!(failure["error"]["kind"], "division_by_zero");
    assert_eq!(failure["error"]["node"], 5);
    assert_eq!(failure["error"]["stage"], "point");

    let mut replay = fixture();
    let accepted = solve_fixture(replay.clone());
    replay["work"] = accepted["work_before_replay"].clone();
    let exhausted = solve_fixture(replay);
    assert_eq!(exhausted["error"]["kind"], "resource_limit");
    assert_eq!(exhausted["error"]["stage"], "replay");
    assert_eq!(exhausted["result"], Value::Null);
}

#[test]
fn solver_tagged_errors_convert_without_text_matching() {
    use crate::structured_error::{ErrorCategory, ErrorStage};
    let error = Failure::Eval(EvalError::ResourceLimit(7))
        .at_stage(ErrorStage::Prepare)
        .into_structured()
        .unwrap();
    assert_eq!(error.category(), ErrorCategory::Resource);
    assert_eq!(error.code(), "resource_limit");
    assert_eq!(error.stage, ErrorStage::Prepare);
    assert_eq!(error.node, Some(7));
    let error = Failure::Invalid("replay_mismatch", None)
        .at_stage(ErrorStage::Replay)
        .into_structured()
        .unwrap();
    assert_eq!(error.category(), ErrorCategory::Solver);
    assert_eq!(error.code(), "replay_mismatch");
    assert_eq!(error.stage, ErrorStage::Replay);
}

#[test]
fn solver_unmapped_failure_returns_an_internal_error() {
    let error = failure_json(Failure::Invalid("unmapped_test_code", None));
    assert_eq!(error["kind"], "internal_error");
    assert_eq!(error["stage"], "internal");
}

#[test]
fn solver_initial_assignment_failures_are_preparation_errors() {
    let mut invalid = fixture();
    invalid["inputs"] = json!([{"node": 0, "value": {"n": "1", "d": "0"}}]);
    let result = solve_fixture(invalid);
    assert_eq!(result["error"]["kind"], "invalid_scalar");
    assert_eq!(result["error"]["node"], 0);
    assert_eq!(result["error"]["stage"], "prepare");
    assert_eq!(result["trials"], 0);
    let mut bad_node = fixture();
    bad_node["inputs"] = json!([{"node": 99, "value": {"n": "1", "d": "1"}}]);
    let result = solve_fixture(bad_node);
    assert_eq!(result["error"]["kind"], "invalid_axis");
    assert_eq!(result["error"]["node"], 99);
    assert_eq!(result["error"]["stage"], "prepare");
    assert_eq!(result["trials"], 0);
}

#[test]
fn exact_solver_candidates_obey_whole_dollar_setter_domain() {
    for (coordinate, numer, denom, allowed) in [
        (2.0_f64, "2", "1", true),
        (1.5, "3", "2", false),
        ((1_u64 << 53) as f64, "9007199254740992", "1", false),
    ] {
        let mut request = fixture();
        request["graph"]["meta"]["schema_version"] = json!(3);
        request["graph"]["inputs"] = json!([0]);
        request["graph"]["nodes"]["0"]["op"] = json!({
            "type": "fact", "unit": "Dollars", "whole_dollars": true,
            "policies": [{"status": "single", "absence": "zero"}]
        });
        request["outputs"] = json!([0]);
        request["seed_bits"] = json!(format!("{:016x}", coordinate.to_bits()));
        request["target"] = json!({"n": numer, "d": denom});
        let result = solve_fixture(request);
        if allowed {
            assert_eq!(result["error"], Value::Null);
            assert_eq!(result["replays"], 1);
        } else {
            assert_eq!(result["error"]["kind"], "fact_value_domain");
            assert_eq!(result["result"], Value::Null);
            assert_eq!(result["replays"], 0);
        }
    }
}

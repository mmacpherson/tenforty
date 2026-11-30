use super::*;
use serde::Deserialize;
use serde_json::{json, Value};
use std::fs::File;
use std::io::{BufRead, BufReader, BufWriter, Write};

#[derive(Clone, Copy, Deserialize)]
#[serde(rename_all = "snake_case")]
enum Policy {
    Strict,
    Inclusive,
}

#[derive(Clone, Copy, Deserialize)]
#[serde(rename_all = "snake_case")]
enum Mode {
    Newton,
    Bisection,
}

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
    target: RatioText,
    tolerance: RatioText,
    policy: Policy,
    mode: Mode,
    max_trials: Option<u32>,
    work: Option<u64>,
}

fn response(request: Request) -> Value {
    let Request {
        graph,
        status,
        inputs,
        outputs,
        axes,
        seed_bits,
        lower_bits,
        upper_bits,
        target,
        tolerance,
        policy,
        mode,
        max_trials,
        work,
    } = request;
    for Assignment { node, value } in inputs {
        let _ = (node, value);
    }
    let _ = (
        graph, status, outputs, axes, seed_bits, lower_bits, upper_bits, target, tolerance, policy,
        mode, max_trials, work,
    );
    json!({"result": null, "error": {"kind": "solver_unimplemented"},
           "work": 0, "trials": 0, "replays": 0, "work_before_replay": null})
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
    let limited = solve_fixture(request);
    assert_eq!(limited["error"]["kind"], "resource_limit");
    assert_eq!(limited["trials"], 1);
    assert_eq!(limited["replays"], 1);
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

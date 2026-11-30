use super::{action, Request};
use serde_json::{json, Value};

fn integer(value: i64) -> Value {
    json!({"n": value.to_string(), "d":"1"})
}

fn lit(value: i64) -> Value {
    json!({"type":"literal","value":integer(value)})
}

fn bin(kind: &str, left: u32, right: u32) -> Value {
    json!({"type":kind,"left":left,"right":right})
}

fn conditional(cond: u32, yes: u32, no: u32) -> Value {
    json!({"type":"if_positive","cond":cond,"then":yes,"otherwise":no})
}

fn quantize(arg: u32) -> Value {
    json!({"type":"tax_table_quantize","arg":arg,"step":integer(1),"output_offset":integer(0),"mode":"floor"})
}

fn query(ops: &[Value], mode: &str, work: Option<u64>) -> Value {
    let nodes: serde_json::Map<String, Value> = ops
        .iter()
        .enumerate()
        .map(|(id, op)| (id.to_string(), json!({"id":id,"op":op})))
        .collect();
    let output = ops.len() - 1;
    let mut request = json!({
        "id": 1, "action":"directional",
        "graph":{"meta":{"schema_version":2},"nodes":nodes,"inputs":[0],"outputs":[output]},
        "filing_status":"single","output":output,"group":[0],"mode":mode,"trace":true
    });
    if let Some(work) = work {
        request["limits"] = json!({"eval_work": work});
    }
    let request: Request = serde_json::from_value(request).unwrap();
    action(request.action, request.limits).unwrap_or_else(|error| error)
}

#[test]
fn exact_derivative_does_not_imply_affinity() {
    let ops = [json!({"type":"input"}), bin("mul", 0, 0), bin("add", 0, 1)];
    let result = query(&ops, "true", None);
    assert_eq!(result["point"], integer(0));
    assert_eq!(result["limit"], integer(0));
    assert_eq!(result["tangent"], integer(1));
    assert_eq!(result["motion"], "above");
    assert_eq!(result["affine_slope"], Value::Null);
}

#[test]
fn flat_below_guard_never_probes_on_positive_planning_motion() {
    let ops = [
        json!({"type":"input"}),
        quantize(0),
        bin("mul", 0, 0),
        bin("sub", 1, 2),
        bin("add", 0, 0),
        conditional(3, 4, 0),
    ];
    let result = query(&ops, "planning", None);
    assert_eq!(result["tangent"], integer(1));
    assert_eq!(result["trace"]["probe_requests"], json!([]));
}

#[test]
fn planning_extremum_uses_the_surrogate_tie_break() {
    let ops = [
        json!({"type":"input"}),
        quantize(0),
        lit(2),
        bin("div", 0, 2),
        bin("max", 1, 3),
    ];
    let true_result = query(&ops, "true", None);
    let planning = query(&ops, "planning", None);
    assert_eq!(true_result["tangent"], json!({"n":"1","d":"2"}));
    assert_eq!(planning["tangent"], integer(1));
    assert_eq!(planning["affine_slope"], json!({"n":"1","d":"2"}));
}

#[test]
fn optional_probe_errors_leave_the_legal_tangent_and_resource_limit_is_fatal() {
    // The candidates fail with division by zero, unresolved limit, and
    // unresolved side respectively. Each candidate is shared by two probes.
    let candidates = [bin("div", 0, 2), bin("div", 3, 0), conditional(5, 2, 0)];
    for candidate in candidates {
        let ops = [
            json!({"type":"input"}),
            quantize(0),
            lit(0),
            bin("mul", 0, 0),
            bin("mul", 0, 0),
            bin("sub", 3, 4),
            candidate,
            conditional(1, 6, 0),
            conditional(1, 6, 0),
            bin("add", 7, 8),
        ];
        let result = query(&ops, "planning", None);
        assert_eq!(result["tangent"], integer(2));
        assert_eq!(result["trace"]["probe_requests"], json!([6, 6]));
        let work = result["trace"]["work"].as_u64().unwrap();
        let exhausted = query(&ops, "planning", Some(work - 1));
        assert_eq!(exhausted["kind"], "resource_limit");
    }
}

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
    query_with_route(ops, mode, work, false)
}

fn query_with_route(ops: &[Value], mode: &str, work: Option<u64>, tangent_only: bool) -> Value {
    query_with_tables(ops, mode, work, tangent_only, json!({}))
}

fn query_with_tables(
    ops: &[Value],
    mode: &str,
    work: Option<u64>,
    tangent_only: bool,
    tables: Value,
) -> Value {
    let nodes: serde_json::Map<String, Value> = ops
        .iter()
        .enumerate()
        .map(|(id, op)| (id.to_string(), json!({"id":id,"op":op})))
        .collect();
    let output = ops.len() - 1;
    let mut request = json!({
        "id": 1, "action":"directional",
        "graph":{"meta":{"schema_version":2},"nodes":nodes,"inputs":[0],"outputs":[output],"tables":tables},
        "filing_status":"single","output":output,"group":[0],"mode":mode,"trace":true,
        "tangent_only":tangent_only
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
        for cache in ["true_cache", "planning_cache"] {
            let keys = result["trace"][cache].as_array().unwrap();
            for rejected in 2..=6 {
                assert!(!keys.contains(&json!(rejected)), "{cache}: {result}");
            }
        }
        let before_probe = result["trace"]["probe_work"][0].as_u64().unwrap();
        let exhausted = query(&ops, "planning", Some(before_probe));
        assert_eq!(exhausted["stage"], "directional");
        assert_eq!(exhausted["kind"], "resource_limit");
        assert_eq!(exhausted["node"], 6);
        assert_eq!(exhausted["trace"]["probe_requests"], json!([6]));
    }
}

#[test]
fn tangent_only_admits_smooth_reverse_but_routes_masked_jumps_to_composition() {
    let smooth = [json!({"type":"input"}), lit(3), bin("mul", 1, 0)];
    let result = query_with_route(&smooth, "true", None, true);
    assert_eq!(result["tangent"], integer(3));
    assert_eq!(result["trace"]["route"], "smooth");
    assert_eq!(result["trace"]["true_requests"], json!([]));
    assert_eq!(result["tangent"], query(&smooth, "true", None)["tangent"]);

    let masked = [
        json!({"type":"input"}),
        lit(1),
        lit(0),
        conditional(0, 1, 2),
        bin("mul", 0, 3),
    ];
    let result = query_with_route(&masked, "true", None, true);
    assert_eq!(result["tangent"], integer(1));
    assert_eq!(result["trace"]["route"], "composed");
}

#[test]
fn signed_raw_bracket_threshold_can_jump_at_the_origin() {
    let table = crate::graph::ByStatus::uniform(json!([
        {"threshold":integer(-1),"rate":{"n":"1","d":"2"}},
        {"threshold":null,"rate":integer(1)}
    ]));
    let tables = json!({"raw":{"brackets":table}});
    let bracket = |income| json!({"type":"bracket_tax","income":income,"table":"raw"});
    let ops = [json!({"type":"input"}), bracket(0)];
    let result = query_with_tables(&ops, "true", None, false, tables.clone());
    assert_eq!(result["point"], integer(0));
    assert_eq!(result["limit"], json!({"n":"1","d":"2"}));
    assert_eq!(result["tangent"], integer(1));

    let ops = [
        json!({"type":"input"}),
        bin("mul", 0, 0),
        bin("mul", 0, 0),
        bin("sub", 1, 2),
        bracket(3),
    ];
    let result = query_with_tables(&ops, "true", None, false, tables);
    assert_eq!(result["kind"], "unresolved_side");
    assert_eq!(result["node"], 4);
}

#[test]
fn raw_brackets_keep_sequential_threshold_selection() {
    let bracket = |income| json!({"type":"bracket_tax","income":income,"table":"raw"});
    let ops = [
        json!({"type":"input"}),
        lit(10),
        bin("add", 0, 1),
        bracket(2),
    ];
    for (second_threshold, expected_limit) in [(5, json!({"n":"3","d":"2"})), (10, integer(1))] {
        let table = crate::graph::ByStatus::uniform(json!([
            {"threshold":integer(10),"rate":{"n":"1","d":"10"}},
            {"threshold":integer(second_threshold),"rate":{"n":"1","d":"5"}},
            {"threshold":null,"rate":{"n":"3","d":"10"}}
        ]));
        let result =
            query_with_tables(&ops, "true", None, false, json!({"raw":{"brackets":table}}));
        // At 10 the first band contributes 1. Immediately above 10,
        // the second band contributes (threshold - 10) / 5 and the
        // final band contributes (10 - threshold) * 3/10 to the limit.
        assert_eq!(result["point"], integer(1));
        assert_eq!(result["limit"], expected_limit);
        assert_eq!(result["tangent"], json!({"n":"3","d":"10"}));
    }
}

#[test]
fn directional_batch_charges_shape_before_allocating_results() {
    let run = |outputs: Value, groups: Value, budget: u64| {
        let request: Request = serde_json::from_value(json!({
            "id":1, "action":"directional_batch",
            "graph":{"meta":{"schema_version":2},"nodes":{"0":{"id":0,"op":{"type":"input"}}},
                     "inputs":[0],"outputs":[0],"tables":{}},
            "filing_status":"single","outputs":outputs,"groups":groups,
            "mode":"true","trace":true,"limits":{"eval_work":budget}
        }))
        .unwrap();
        action(request.action, request.limits).unwrap_or_else(|error| error)
    };
    for (outputs, groups, budget) in [
        (json!([]), json!([]), 0),
        (json!([]), json!([[], [], []]), 3),
        (json!([0, 0]), json!([[], []]), 8),
    ] {
        let result = run(outputs, groups, budget);
        assert_eq!(result["stage"], "directional");
        assert_eq!(result["kind"], "resource_limit");
        assert!(result.get("node").is_none());
        assert!(result.get("results").is_none());
        assert_eq!(result["trace"]["point_requests"], json!([]));
    }
    let result = run(json!([]), json!([[], [], []]), 4);
    assert_eq!(result["results"], json!([[], [], []]));
    assert_eq!(result["trace"]["work"], 4);
}

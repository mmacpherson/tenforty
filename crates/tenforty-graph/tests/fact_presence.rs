use graphlib::{eval_batch, gradient, FilingStatus, Graph, Runtime, Scenario};
use std::collections::HashMap;
use std::sync::Arc;

const GRAPH: &str = r#"{
  "meta": {"schema_version": 3},
  "nodes": {
    "0": {"id": 0, "name": "required", "op": {
      "type": "fact", "unit": "Count", "whole_dollars": false,
      "policies": [
        {"status": "single", "absence": "required"},
        {"status": "married_joint", "absence": "zero"}
      ]
    }},
    "1": {"id": 1, "name": "present", "op": {"type": "present", "fact": 0}},
    "2": {"id": 2, "name": "gap", "op": {
      "type": "unimplemented", "bead": "contract-fixture", "reason": "fixture gap"
    }},
    "3": {"id": 3, "name": "zero", "op": {"type": "literal", "value": {"n": "0", "d": "1"}}},
    "4": {"id": 4, "name": "bad", "op": {"type": "div", "left": 3, "right": 3}},
    "5": {"id": 5, "name": "reference", "op": {"type": "input"}}
  },
  "inputs": [0, 5],
  "outputs": [0, 1, 2, 3, 4],
  "invariants": [
    {"type": "monotonic", "input": "absent", "output": "absent"},
    {"type": "require", "id": "sum", "owner": "fixture", "statuses": ["single"],
     "when_present": [0], "when_true": [], "message": "sum mismatch", "predicates": [
      {"op": "le", "left": {"type": "subtract",
        "left": {"type": "sum", "terms": [{"type": "node", "node": 0}, {"type": "integer", "value": "4"}]},
        "right": {"type": "node", "node": 5}}, "right": {"type": "integer", "value": "4"}}
     ]},
    {"type": "require", "id": "bad", "owner": "fixture", "statuses": ["single"],
     "when_present": [], "when_true": [], "message": "wrong failure", "predicates": [
      {"op": "eq", "left": {"type": "node", "node": 4}, "right": {"type": "integer", "value": "0"}}
     ]}
  ]
}"#;

#[test]
fn required_presence_and_gap_are_distinct_across_raw_setters() {
    let graph = Arc::new(Graph::from_json(GRAPH).unwrap());
    let mut runtime = Runtime::new(&graph, FilingStatus::Single);
    assert_eq!(runtime.eval("present").unwrap(), 0.0);
    assert!(runtime
        .eval("required")
        .unwrap_err()
        .to_string()
        .contains("Required"));
    assert_eq!(runtime.eval("gap").unwrap(), 0.0);
    assert!(runtime.set("gap", 9.0).is_err());
    assert!(runtime.set_by_id(1, 1.0).is_err());
    assert!(runtime.set_by_id(2, 9.0).is_err());
    assert!(runtime.set_by_id(0, f64::NAN).is_err());
    assert_eq!(runtime.eval("present").unwrap(), 0.0);

    runtime.set_by_id(0, 0.0).unwrap();
    assert_eq!(runtime.eval("present").unwrap(), 1.0);
    assert_eq!(runtime.eval("required").unwrap(), 0.0);
    assert!(runtime.set_by_id(0, -1.0).is_err());
    assert_eq!(runtime.eval("present").unwrap(), 1.0);
    assert!(gradient(&mut runtime, 0, 0).is_err());

    runtime.unset_by_id(0).unwrap();
    runtime.set_filing_status(FilingStatus::MarriedJoint);
    assert_eq!(runtime.eval("required").unwrap(), 0.0);
    runtime.set_filing_status(FilingStatus::HeadOfHousehold);
    runtime.set_by_id(0, 7.0).unwrap();
    assert_eq!(runtime.eval("required").unwrap(), 7.0);
    runtime.unset("required").unwrap();
    assert_eq!(runtime.eval("required").unwrap(), 0.0);

    let rows = [Scenario {
        filing_status: FilingStatus::Single,
        inputs: HashMap::from([(2, 9.0)]),
    }];
    assert!(eval_batch(&graph, &rows, &[2])[0].is_err());
}

#[test]
fn require_is_ordered_lazy_and_uses_integer_intermediates() {
    let graph = Graph::from_json(GRAPH).unwrap();
    let mut runtime = Runtime::new(&graph, FilingStatus::Single);
    runtime.check_invariants(&["sum"]).unwrap(); // Presence guard avoids demanded Required.
    assert_eq!(runtime.eval("zero").unwrap(), 0.0); // Metadata and other rules stay dormant.
    assert!(runtime
        .check_invariants(&["absent"])
        .unwrap_err()
        .to_string()
        .contains("Unknown"));
    assert!(runtime
        .check_invariants(&["bad"])
        .unwrap_err()
        .to_string()
        .contains("Division by zero"));

    let limit = (1_u64 << 53) as f64;
    runtime.set("required", limit - 1.0).unwrap();
    runtime.set("reference", limit - 1.0).unwrap();
    runtime.check_invariants(&["sum"]).unwrap(); // Integer sum alone exceeds the binary64 safe range.
    runtime.set("reference", limit - 2.0).unwrap();
    let error = runtime.check_invariants(&["sum"]).unwrap_err();
    assert!(matches!(
        error,
        graphlib::eval::EvalError::InvariantFailed {
            left: 5,
            right: 4,
            ..
        }
    ));
    runtime.set_filing_status(FilingStatus::MarriedJoint);
    runtime.check_invariants(&["sum"]).unwrap();
    runtime.set_filing_status(FilingStatus::Single);
    assert!(runtime.check_invariants(&["sum"]).is_err());
}

#[test]
fn invariant_literal_wire_is_lossless_and_bounded() {
    let max = "9007199254740991";
    let accepted = GRAPH.replace(r#""value": "4""#, &format!(r#""value": "{max}""#));
    let graph = Graph::from_json(&accepted).unwrap();
    assert!(graph.to_json().unwrap().contains(max));
    for spelling in ["9007199254740992", "-9007199254740992", "+4", "04", "-0"] {
        let json = GRAPH.replace(r#""value": "4""#, &format!(r#""value": "{spelling}""#));
        assert!(Graph::from_json(&json)
            .unwrap_err()
            .to_string()
            .contains("canonical decimal"));
    }
}

#[test]
fn whole_dollar_setters_preserve_smooth_dollar_planning() {
    let graph = Graph::from_json(
        r#"{
        "meta": {"schema_version": 3},
        "nodes": {
            "0": {"id": 0, "name": "amount", "op": {
                "type": "fact", "unit": "Dollars", "whole_dollars": true,
                "policies": [{"status": "single", "absence": "zero"}]
            }},
            "1": {"id": 1, "name": "sum", "op": {"type": "add", "left": 0, "right": 0}}
        },
        "inputs": [0],
        "outputs": [1]
    }"#,
    )
    .unwrap();
    let mut runtime = Runtime::new(&graph, FilingStatus::Single);
    runtime.set("amount", 7.0).unwrap();
    assert_eq!(gradient(&mut runtime, 1, 0).unwrap(), 2.0);
    assert!(runtime.set("amount", 7.5).is_err());
    assert_eq!(runtime.eval("amount").unwrap(), 7.0);
}

use crate::Graph;
use serde_json::json;

#[test]
fn exact_graph_serializes_the_reduced_source_literal() {
    let source = json!({
        "meta": {"schema_version": 2},
        "nodes": {
            "17": {"id": 17, "op": {"type": "literal", "value": {"n": "22", "d": "500"}}},
            "18": {"id": 18, "op": {"type": "literal", "value": {"n": "0", "d": "400"}}}
        },
        "outputs": [17, 18]
    });
    let graph = Graph::from_json(&source.to_string()).unwrap();
    let serialized: serde_json::Value = serde_json::from_str(&graph.to_json().unwrap()).unwrap();
    assert_eq!(
        serialized["nodes"]["17"]["op"]["value"],
        json!({"n": "11", "d": "250"})
    );
    assert_eq!(
        serialized["nodes"]["18"]["op"]["value"],
        json!({"n": "0", "d": "1"})
    );
}

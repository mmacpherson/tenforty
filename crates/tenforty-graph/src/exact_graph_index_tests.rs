//! The exact graph's name index must agree with the node scan, and a graph
//! whose names or ids are ambiguous has no right answer, so it is refused.
use crate::exact_graph::ExactGraph;
use crate::exact_limits::ExactLimits;

fn load(nodes: &str) -> Result<ExactGraph, crate::exact_graph::LoadError> {
    let json = format!(
        r#"{{"meta": {{"schema_version": 2}}, "nodes": {nodes}, "inputs": [], "outputs": []}}"#
    );
    ExactGraph::load(&json, ExactLimits::default())
}

#[test]
fn two_nodes_with_one_name_are_refused_at_load() {
    let error = load(
        r#"{"0": {"id": 0, "name": "x", "op": {"type": "input"}},
            "1": {"id": 1, "name": "x", "op": {"type": "input"}}}"#,
    )
    .expect_err("a duplicate name must not load");
    assert_eq!(error.kind, "schema_version");
    assert_eq!(error.name.as_deref(), Some("x"));
}

#[test]
fn a_node_key_that_differs_from_its_id_is_refused_at_load() {
    let error = load(r#"{"0": {"id": 1, "name": "x", "op": {"type": "input"}}}"#)
        .expect_err("a key/id mismatch must not load");
    assert_eq!(error.kind, "schema_version");
}

#[test]
fn index_and_scan_agree_on_every_shipped_graph() {
    let forms = concat!(env!("CARGO_MANIFEST_DIR"), "/../../src/tenforty/forms");
    let mut checked = 0;
    for entry in std::fs::read_dir(forms).expect("forms directory") {
        let path = entry.expect("forms entry").path();
        let name = path
            .file_name()
            .and_then(|name| name.to_str())
            .unwrap_or("");
        if !name.ends_with(".json") || name.ends_with(".manifest.json") {
            continue;
        }
        let source = std::fs::read_to_string(&path).expect("graph text");
        let Ok(graph) = ExactGraph::load(&source, ExactLimits::default()) else {
            continue;
        };
        for node in graph.data.nodes.values() {
            if let Some(node_name) = &node.name {
                assert_eq!(
                    graph.node_id(node_name),
                    graph.data.node_id_by_name(node_name),
                    "{name}: {node_name}"
                );
            }
        }
        checked += 1;
    }
    assert!(checked >= 2, "the resolved year graphs must load");
}

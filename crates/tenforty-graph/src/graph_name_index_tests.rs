//! `Graph::node_by_name` must give the answer of a scan over every node,
//! whichever way the graph was built and however its nodes changed since.
use crate::eval::Runtime;
use crate::fact::{Absence, FactUnit};
use crate::graph::{FilingStatus, Graph, Node, NodeId, Op};
use std::collections::{HashMap, HashSet};

fn scan<S, T>(graph: &Graph<S, T>, name: &str) -> Option<NodeId> {
    graph
        .nodes
        .values()
        .find(|node| node.name.as_deref() == Some(name))
        .map(|node| node.id)
}

fn assert_lookup_matches_scan<S, T>(graph: &Graph<S, T>, absent: &[&str]) {
    let names: HashSet<&str> = graph
        .nodes
        .values()
        .filter_map(|node| node.name.as_deref())
        .collect();
    for name in names.iter().chain(absent) {
        assert_eq!(graph.node_id_by_name(name), scan(graph, name), "{name}");
        assert_eq!(
            graph.node_by_name(name).map(|node| node.id),
            scan(graph, name),
            "{name}"
        );
    }
}

fn node(id: NodeId, name: &str) -> Node {
    Node {
        id,
        op: Op::Input,
        name: Some(name.to_owned()),
    }
}

fn graph_of(nodes: impl IntoIterator<Item = Node>) -> Graph {
    let nodes: HashMap<NodeId, Node> = nodes.into_iter().map(|node| (node.id, node)).collect();
    Graph {
        meta: None,
        imports: vec![],
        nodes: nodes.into(),
        tables: HashMap::new(),
        inputs: vec![],
        outputs: vec![],
        invariants: vec![],
    }
}

const SMALL_JSON: &str = r#"{
    "meta": {"schema_version": 2},
    "nodes": {
        "0": {"id": 0, "name": "a", "op": {"type": "input"}},
        "1": {"id": 1, "name": "b", "op": {"type": "input"}},
        "2": {"id": 2, "op": {"type": "add", "left": 0, "right": 1}},
        "3": {"id": 3, "name": "c", "op": {"type": "neg", "arg": 2}}
    },
    "inputs": [0, 1],
    "outputs": [3]
}"#;

#[test]
fn every_construction_path_agrees_with_the_scan() {
    let absent = ["", "missing", "node_2"];
    let loaded = Graph::from_json(SMALL_JSON).unwrap();
    assert_lookup_matches_scan(&loaded, &absent);
    assert_eq!(loaded.node_id_by_name("c"), Some(3));

    let deserialized: Graph = serde_json::from_str(SMALL_JSON).unwrap();
    assert_lookup_matches_scan(&deserialized, &absent);

    let literal = graph_of([node(0, "a"), node(5, "b"), node(9, "c")]);
    assert_lookup_matches_scan(&literal, &absent);
    assert_eq!(literal.node_id_by_name("b"), Some(5));

    let collected = Graph {
        nodes: [(7, node(7, "z"))].into_iter().collect(),
        ..graph_of([])
    };
    assert_lookup_matches_scan(&collected, &absent);
    assert_eq!(collected.node_id_by_name("z"), Some(7));

    let cloned = loaded.clone();
    assert_lookup_matches_scan(&cloned, &absent);

    let round_trip = Graph::from_json(&loaded.to_json().unwrap()).unwrap();
    assert_lookup_matches_scan(&round_trip, &absent);

    let empty = graph_of([]);
    assert_lookup_matches_scan(&empty, &absent);
}

#[test]
fn every_mutation_keeps_lookup_equal_to_the_scan() {
    let mut graph = graph_of([node(0, "a"), node(1, "b")]);
    // Look up first, so any index built here must not survive the edits below.
    assert_lookup_matches_scan(&graph, &["c"]);

    graph.nodes.insert(2, node(2, "c"));
    assert_eq!(graph.node_id_by_name("c"), Some(2));
    assert_lookup_matches_scan(&graph, &["d"]);

    graph.nodes.get_mut(&0).unwrap().name = Some("renamed".to_owned());
    assert_eq!(graph.node_id_by_name("a"), None);
    assert_eq!(graph.node_id_by_name("renamed"), Some(0));
    assert_lookup_matches_scan(&graph, &["a"]);

    graph.nodes.get_mut(&1).unwrap().name = None;
    assert_eq!(graph.node_id_by_name("b"), None);
    assert_lookup_matches_scan(&graph, &["b"]);

    graph.nodes.insert(2, node(2, "replaced"));
    assert_eq!(graph.node_id_by_name("c"), None);
    assert_eq!(graph.node_id_by_name("replaced"), Some(2));
    assert_lookup_matches_scan(&graph, &["c"]);

    graph.nodes.remove(&2);
    assert_eq!(graph.node_id_by_name("replaced"), None);
    assert_lookup_matches_scan(&graph, &["replaced"]);

    graph.nodes.insert(3, node(3, "renamed"));
    assert_lookup_matches_scan(&graph, &[]);
    assert!(matches!(graph.node_id_by_name("renamed"), Some(0 | 3)));

    graph.nodes.remove(&0);
    assert_eq!(graph.node_id_by_name("renamed"), Some(3));
    assert_lookup_matches_scan(&graph, &[]);
}

#[test]
fn a_shared_name_resolves_to_the_node_the_scan_finds() {
    let graph = graph_of([node(0, "x"), node(1, "x"), node(2, "y")]);
    assert_lookup_matches_scan(&graph, &["z"]);
    assert!(matches!(graph.node_id_by_name("x"), Some(0 | 1)));
    assert_eq!(graph.node_id_by_name("y"), Some(2));

    let loaded = Graph::from_json(
        r#"{"meta": {"schema_version": 2},
            "nodes": {"0": {"id": 0, "name": "x", "op": {"type": "input"}},
                      "1": {"id": 1, "name": "x", "op": {"type": "input"}}},
            "outputs": []}"#,
    )
    .expect("a graph without the fact schema may repeat a name");
    assert_lookup_matches_scan(&loaded, &[]);
}

/// The scan's answer for a shared name is the first match in the node map's
/// iteration order, which the map's per-instance random state decides. So
/// there is no fixed "right" node to index; lookup has to defer to the scan.
#[test]
fn the_scan_answer_for_a_shared_name_varies_between_graphs() {
    let answers: HashSet<_> = (0..64)
        .map(|_| graph_of([node(0, "x"), node(1, "x")]).node_id_by_name("x"))
        .collect();
    assert_eq!(answers, HashSet::from([Some(0), Some(1)]));
}

fn shipped_graphs() -> Vec<(String, String)> {
    let forms = concat!(env!("CARGO_MANIFEST_DIR"), "/../../src/tenforty/forms");
    let mut graphs = Vec::new();
    for entry in std::fs::read_dir(forms).expect("forms directory") {
        let path = entry.expect("forms entry").path();
        let name = path
            .file_name()
            .and_then(|name| name.to_str())
            .unwrap_or("")
            .to_owned();
        if name.ends_with(".json") && !name.ends_with(".manifest.json") {
            graphs.push((name, std::fs::read_to_string(&path).expect("graph text")));
        }
    }
    graphs
}

#[test]
fn shipped_graphs_have_unique_names_and_lookup_matches_the_scan() {
    let mut checked = 0;
    for (file, source) in shipped_graphs() {
        let Ok(graph) = Graph::from_json(&source) else {
            continue;
        };
        let mut seen = HashSet::new();
        for node in graph.nodes.values() {
            if let Some(name) = &node.name {
                assert!(seen.insert(name.as_str()), "{file}: {name} is repeated");
                assert_eq!(graph.node_id_by_name(name), Some(node.id), "{file}: {name}");
            }
        }
        checked += 1;
    }
    assert!(checked >= 2, "the resolved year graphs must load");
}

/// SplitMix64: a fixed, dependency-free stream for varied scenarios.
struct Stream(u64);

impl Stream {
    fn next(&mut self) -> u64 {
        self.0 = self.0.wrapping_add(0x9e37_79b9_7f4a_7c15);
        let mut z = self.0;
        z = (z ^ (z >> 30)).wrapping_mul(0xbf58_476d_1ce4_e5b9);
        z = (z ^ (z >> 27)).wrapping_mul(0x94d0_49bb_1331_11eb);
        z ^ (z >> 31)
    }

    fn below(&mut self, bound: u64) -> u64 {
        self.next() % bound
    }
}

fn input_value(graph: &Graph, id: NodeId, stream: &mut Stream) -> f64 {
    let dollars = |stream: &mut Stream| match stream.below(10) {
        0 => 0.0,
        1 => stream.below(2_000) as f64,
        _ => stream.below(30_000_000) as f64 / 100.0,
    };
    match &graph.nodes[&id].op {
        Op::Fact { spec } => match spec.unit {
            FactUnit::Bool => stream.below(2) as f64,
            FactUnit::Count => stream.below(4) as f64,
            FactUnit::Dollars if spec.whole_dollars => dollars(stream).floor(),
            FactUnit::Dollars => dollars(stream),
        },
        _ => dollars(stream),
    }
}

/// Setting and reading by name gives bit-for-bit the results of the same
/// evaluation done by node id, where each id comes from the scan.
#[test]
fn evaluation_by_name_is_bit_identical_to_evaluation_by_scanned_id() {
    const STATUSES: [FilingStatus; 5] = [
        FilingStatus::Single,
        FilingStatus::MarriedJoint,
        FilingStatus::MarriedSeparate,
        FilingStatus::HeadOfHousehold,
        FilingStatus::QualifyingWidow,
    ];
    let path = concat!(
        env!("CARGO_MANIFEST_DIR"),
        "/../../src/tenforty/forms/us_tax_graph_2025.json"
    );
    let graph = Graph::from_json(&std::fs::read_to_string(path).unwrap()).unwrap();
    let named = |ids: &[NodeId]| -> Vec<(String, NodeId)> {
        ids.iter()
            .filter_map(|id| {
                let name = graph.nodes[id].name.clone()?;
                Some((name.clone(), scan(&graph, &name)?))
            })
            .collect()
    };
    let inputs: Vec<_> = named(&graph.inputs)
        .into_iter()
        .filter(|(_, id)| matches!(graph.nodes[id].op, Op::Input | Op::Fact { .. }))
        .collect();
    let outputs = named(&graph.outputs);
    assert!(inputs.len() > 100 && outputs.len() > 100);

    let mut stream = Stream(0x5eed);
    let (mut agreed, mut values) = (0, 0);
    for row in 0..2_000 {
        let status = STATUSES[row % STATUSES.len()];
        let mut chosen: Vec<(&str, NodeId, f64)> = Vec::new();
        for (name, id) in &inputs {
            let required = matches!(
                &graph.nodes[id].op,
                Op::Fact { spec } if matches!(spec.absence(status), Absence::Required)
            );
            if required || stream.below(40) == 0 {
                chosen.push((name, *id, input_value(&graph, *id, &mut stream)));
            }
        }
        let requested: Vec<&(String, NodeId)> = (0..24)
            .map(|_| &outputs[stream.below(outputs.len() as u64) as usize])
            .collect();

        let mut by_name = Runtime::new(&graph, status);
        let mut by_id = Runtime::new(&graph, status);
        for &(name, id, value) in &chosen {
            let left = by_name
                .set(name, value)
                .map_err(|error| format!("{error:?}"));
            let right = by_id
                .set_by_id(id, value)
                .map_err(|error| format!("{error:?}"));
            assert_eq!(left, right, "row {row}: set {name}");
        }
        for (name, id) in requested {
            let left = by_name.eval(name).map_err(|error| format!("{error:?}"));
            let right = by_id.eval_node(*id).map_err(|error| format!("{error:?}"));
            match (&left, &right) {
                (Ok(left), Ok(right)) => {
                    assert_eq!(left.to_bits(), right.to_bits(), "row {row}: {name}");
                    values += 1;
                }
                _ => assert_eq!(left, right, "row {row}: {name}"),
            }
            agreed += 1;
        }
    }
    assert_eq!(agreed, 2_000 * 24);
    assert!(
        values * 2 > agreed,
        "most evaluations must produce a value, not an error: {values} of {agreed}"
    );
}

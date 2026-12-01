use super::*;
use crate::operations::certified::Motion;

fn graph() -> ExactGraph {
    ExactGraph::load(
        r#"{"meta":{"schema_version":2},"nodes":{
            "0":{"id":0,"op":{"type":"input"}},
            "1":{"id":1,"op":{"type":"add","left":0,"right":0}}
        },"inputs":[0],"outputs":[0,1]}"#,
        ExactLimits::default(),
    )
    .unwrap()
}

fn jumped() -> SourceSide {
    SourceSide {
        limit: Exact::one(),
        true_tangent: Some(Exact::zero()),
        motion: Motion::Const,
        affine: Some(Exact::zero()),
        planning_tangent: Some(Exact::one()),
        side_present: true,
    }
}

#[test]
fn prepared_jump_keeps_point_and_uses_side_in_smooth_composition() {
    let graph = graph();
    let runtime = ExactRuntime::new(&graph, FilingStatus::Single);
    let meter = WorkMeter::new(graph.limits, graph.limits.eval_work);
    let prepared = PreparedDirection(vec![(0, jumped())]);
    let response = query_prepared_with_meter(
        &runtime,
        &[1],
        &prepared,
        Mode::Planning,
        true,
        true,
        &meter,
    );
    let mut result = response.result.ok().unwrap();
    let value = result.remove(0);
    assert_eq!(value.point.wire().n, "0");
    assert_eq!(value.germ.unwrap().limit.wire().n, "2");
    assert_eq!(value.tangent.unwrap().wire().n, "2");
}

#[test]
fn prepared_metadata_conflicts_are_rejected_before_traversal() {
    let graph = graph();
    let runtime = ExactRuntime::new(&graph, FilingStatus::Single);
    let meter = WorkMeter::new(graph.limits, graph.limits.eval_work);
    let mut bad = jumped();
    bad.affine = Some(Exact::one());
    let prepared = PreparedDirection(vec![(0, bad)]);
    assert!(
        query_prepared_with_meter(&runtime, &[1], &prepared, Mode::True, false, false, &meter)
            .result
            .is_err()
    );
}

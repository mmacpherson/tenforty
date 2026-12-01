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

fn fact_graph() -> ExactGraph {
    let mut spec: serde_json::Value = serde_json::from_str(&graph().encode().unwrap()).unwrap();
    spec["meta"]["schema_version"] = serde_json::json!(3);
    spec["nodes"]["2"] = serde_json::json!({"id":2,"name":"fact","op":{"type":"fact","unit":"Bool","whole_dollars":false,"policies":[{"status":"single","absence":"baseline","value":true}]}});
    spec["nodes"]["3"] = serde_json::json!({"id":3,"op":{"type":"present","fact":2}});
    spec["inputs"] = serde_json::json!([0, 2]);
    spec["outputs"] = serde_json::json!([2, 3]);
    ExactGraph::load(&spec.to_string(), ExactLimits::default()).unwrap()
}

#[test]
fn fact_presence_and_default_are_distinct_at_point_and_side() {
    let graph = fact_graph();
    let runtime = ExactRuntime::new(&graph, FilingStatus::Single);
    let meter = WorkMeter::new(graph.limits, graph.limits.eval_work);
    let mut side = jumped();
    side.limit = Exact::zero();
    side.planning_tangent = Some(Exact::zero());
    let response = query_prepared_with_meter(
        &runtime,
        &[2, 3],
        &PreparedDirection(vec![(2, side)]),
        Mode::True,
        false,
        false,
        &meter,
    );
    let result = response.result.ok().unwrap();
    assert_eq!(result[0].point.wire().n, "1");
    assert_eq!(result[0].germ.as_ref().unwrap().limit.wire().n, "0");
    assert_eq!(result[1].point.wire().n, "0");
    assert_eq!(result[1].germ.as_ref().unwrap().limit.wire().n, "1");

    let mut runtime = ExactRuntime::new(&graph, FilingStatus::Single);
    runtime.inputs.insert(2, Exact::zero());
    let mut side = jumped();
    side.side_present = false;
    side.planning_tangent = Some(Exact::zero());
    let response = query_prepared_with_meter(
        &runtime,
        &[2, 3],
        &PreparedDirection(vec![(2, side)]),
        Mode::True,
        false,
        false,
        &meter,
    );
    let result = response.result.ok().unwrap();
    assert_eq!(result[0].point.wire().n, "0");
    assert_eq!(result[0].germ.as_ref().unwrap().limit.wire().n, "1");
    assert_eq!(result[1].point.wire().n, "1");
    assert_eq!(result[1].germ.as_ref().unwrap().limit.wire().n, "0");
}

#[test]
fn prepared_rejects_sign_duplicate_and_fatal_budget() {
    let graph = graph();
    let runtime = ExactRuntime::new(&graph, FilingStatus::Single);
    let meter = WorkMeter::new(graph.limits, graph.limits.eval_work);
    let mut side = jumped();
    side.true_tangent = Some(Exact::one());
    side.affine = Some(Exact::one());
    assert!(query_prepared_with_meter(
        &runtime,
        &[1],
        &PreparedDirection(vec![(0, side)]),
        Mode::True,
        false,
        false,
        &meter
    )
    .result
    .is_err());
    assert!(query_prepared_with_meter(
        &runtime,
        &[1],
        &PreparedDirection(vec![(0, jumped()), (0, jumped())]),
        Mode::True,
        false,
        false,
        &meter
    )
    .result
    .is_err());
    let exhausted = WorkMeter::new(graph.limits, 0);
    assert!(matches!(
        query_prepared_with_meter(
            &runtime,
            &[1],
            &PreparedDirection(vec![(0, jumped())]),
            Mode::True,
            false,
            false,
            &exhausted
        )
        .result,
        Err(QueryError::Direction(DirectionError::Evaluation(
            EvalError::ResourceLimit(_)
        )))
    ));
}

#[test]
fn prepared_rejects_discrete_motion_and_invalid_fact_value() {
    let graph = fact_graph();
    let runtime = ExactRuntime::new(&graph, FilingStatus::Single);
    let meter = WorkMeter::new(graph.limits, graph.limits.eval_work);
    let mut side = jumped();
    side.true_tangent = Some(Exact::one());
    side.affine = Some(Exact::one());
    side.motion = Motion::Above;
    assert!(query_prepared_with_meter(
        &runtime,
        &[2],
        &PreparedDirection(vec![(2, side)]),
        Mode::True,
        false,
        false,
        &meter
    )
    .result
    .is_err());
    let mut side = jumped();
    let site = OperationSite {
        node: 2,
        meter: Some(&meter),
    };
    side.limit = Exact::one().add(&Exact::one(), site).unwrap();
    assert!(matches!(
        query_prepared_with_meter(
            &runtime,
            &[2],
            &PreparedDirection(vec![(2, side)]),
            Mode::True,
            false,
            false,
            &meter
        )
        .result,
        Err(QueryError::Direction(DirectionError::Evaluation(
            EvalError::FactValueDomain { .. }
        )))
    ));
}

#[test]
fn zero_affine_requires_constant_motion() {
    let graph = graph();
    let runtime = ExactRuntime::new(&graph, FilingStatus::Single);
    let meter = WorkMeter::new(graph.limits, graph.limits.eval_work);
    for motion in [Motion::Above, Motion::Below] {
        let mut side = jumped();
        side.motion = motion;
        assert!(query_prepared_with_meter(
            &runtime,
            &[1],
            &PreparedDirection(vec![(0, side)]),
            Mode::True,
            false,
            false,
            &meter
        )
        .result
        .is_err());
    }
}

#[test]
fn whole_dollar_fact_refuses_continuous_true_motion() {
    let mut spec: serde_json::Value =
        serde_json::from_str(&fact_graph().encode().unwrap()).unwrap();
    spec["nodes"]["2"]["op"] = serde_json::json!({"type":"fact","unit":"Dollars","whole_dollars":true,"policies":[{"status":"single","absence":"zero"}]});
    let graph = ExactGraph::load(&spec.to_string(), ExactLimits::default()).unwrap();
    let runtime = ExactRuntime::new(&graph, FilingStatus::Single);
    let meter = WorkMeter::new(graph.limits, graph.limits.eval_work);
    let mut side = jumped();
    side.true_tangent = Some(Exact::one());
    side.affine = Some(Exact::one());
    side.motion = Motion::Above;
    assert!(query_prepared_with_meter(
        &runtime,
        &[2],
        &PreparedDirection(vec![(2, side)]),
        Mode::True,
        false,
        false,
        &meter
    )
    .result
    .is_err());
}

#[test]
fn prepared_snapshot_clone_reserves_work_before_allocating() {
    let graph = graph();
    let mut runtime = ExactRuntime::new(&graph, FilingStatus::Single);
    runtime.inputs.insert(0, Exact::one());
    let meter = WorkMeter::new(graph.limits, 1);
    let result = query_prepared_with_meter(
        &runtime,
        &[1],
        &PreparedDirection(vec![]),
        Mode::True,
        true,
        false,
        &meter,
    );
    assert!(matches!(
        result.result,
        Err(QueryError::Direction(DirectionError::Evaluation(
            EvalError::ResourceLimit(0)
        )))
    ));
    assert!(result.trace.unwrap().point_requests.is_empty());
}

#[test]
fn whole_dollar_fact_can_have_planning_motion_when_true_side_is_constant() {
    let mut spec: serde_json::Value =
        serde_json::from_str(&fact_graph().encode().unwrap()).unwrap();
    spec["nodes"]["2"]["op"] = serde_json::json!({"type":"fact","unit":"Dollars","whole_dollars":true,"policies":[{"status":"single","absence":"zero"}]});
    let graph = ExactGraph::load(&spec.to_string(), ExactLimits::default()).unwrap();
    let runtime = ExactRuntime::new(&graph, FilingStatus::Single);
    let meter = WorkMeter::new(graph.limits, graph.limits.eval_work);
    let response = query_prepared_with_meter(
        &runtime,
        &[2],
        &PreparedDirection(vec![(2, jumped())]),
        Mode::Planning,
        false,
        false,
        &meter,
    );
    assert_eq!(
        response.result.ok().unwrap()[0]
            .tangent
            .as_ref()
            .unwrap()
            .wire()
            .n,
        "1"
    );
}

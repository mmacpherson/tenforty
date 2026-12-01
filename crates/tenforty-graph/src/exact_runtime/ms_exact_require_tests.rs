//! Shipped MS facts checked by the shared metered exact Require evaluator.
//! This does not assert that the private solver invokes the checker.

use super::*;
use crate::exact::RatioText;
use std::collections::HashMap;

const GRAPH: &str = include_str!("../../../../src/tenforty/forms/us_tax_graph_2025.json");

fn prepared(graph: &ExactGraph, values: &[(&str, i64)]) -> HashMap<NodeId, Exact> {
    let meter = WorkMeter::new(graph.limits, graph.limits.set_work);
    values
        .iter()
        .map(|(name, value)| {
            let id = graph.data.node_id_by_name(name).expect("named graph input");
            let amount = Exact::from_ratio(
                &RatioText {
                    n: value.to_string(),
                    d: "1".into(),
                },
                &meter,
            )
            .unwrap();
            graph.data.validate_set(id, &amount).unwrap();
            (id, amount)
        })
        .collect()
}

fn shipped() -> ExactGraph {
    ExactGraph::load(GRAPH, ExactLimits::default()).expect("shipped exact graph loads")
}

#[test]
fn qss_exact_require_rejects_then_accepts_a_real_dependent() {
    let graph = shipped();
    let meter = WorkMeter::new(graph.limits, graph.limits.eval_work);
    let facts = [
        ("ms_80105_L38_wages", 25_775),
        ("ms_80105_HeadOfFamilyEligible", 1),
        ("ms_80105_Dependents", 0),
    ];
    let mut invalid = Runtime::with_inputs(
        &graph.data,
        FilingStatus::QualifyingWidow,
        prepared(&graph, &facts),
        &meter,
    );
    assert!(matches!(
        invalid.check_require(&["ms_head_of_family_dependent"]),
        Err(EvalError::InvariantFailed { id, .. }) if id == "ms_head_of_family_dependent"
    ));
    let valid = [facts[0], facts[1], ("ms_80105_Dependents", 1)];
    let mut runtime = Runtime::with_inputs(
        &graph.data,
        FilingStatus::QualifyingWidow,
        prepared(&graph, &valid),
        &meter,
    );
    runtime
        .check_require(&["ms_head_of_family_dependent"])
        .unwrap();
    let output = graph
        .data
        .node_id_by_name("ms_80105_L17_ms_computed_tax")
        .unwrap();
    assert_eq!(runtime.resolve(output).unwrap().wire().n, "127");
    assert_eq!(runtime.resolve(output).unwrap().wire().d, "1");
}

#[test]
fn joint_exact_require_rejects_inconsistent_columns_and_accepts_legal_zero() {
    let graph = shipped();
    let meter = WorkMeter::new(graph.limits, graph.limits.eval_work);
    let facts = [
        ("ms_80105_L38_wages", 29_475),
        ("ms_80105_TaxpayerAGI", 29_475),
        ("ms_80105_SpouseAGI", 100),
    ];
    let mut invalid = Runtime::with_inputs(
        &graph.data,
        FilingStatus::MarriedJoint,
        prepared(&graph, &facts),
        &meter,
    );
    assert!(matches!(
        invalid.check_require(&["ms_agi_fact_consistency"]),
        Err(EvalError::InvariantFailed { id, .. }) if id == "ms_agi_fact_consistency"
    ));
    let valid = [facts[0], facts[1], ("ms_80105_SpouseAGI", 0)];
    let mut runtime = Runtime::with_inputs(
        &graph.data,
        FilingStatus::MarriedJoint,
        prepared(&graph, &valid),
        &meter,
    );
    runtime.check_require(&["ms_agi_fact_consistency"]).unwrap();
    let output = graph
        .data
        .node_id_by_name("ms_80105_L17_ms_computed_tax")
        .unwrap();
    assert_eq!(runtime.resolve(output).unwrap().wire().n, "127");
    assert_eq!(runtime.resolve(output).unwrap().wire().d, "1");
}

#[test]
fn exact_require_and_point_evaluation_share_a_fatal_budget() {
    let graph = shipped();
    let facts = [
        ("ms_80105_L38_wages", 25_775),
        ("ms_80105_HeadOfFamilyEligible", 1),
        ("ms_80105_Dependents", 1),
    ];
    let inputs = prepared(&graph, &facts);
    let full = WorkMeter::new(graph.limits, graph.limits.eval_work);
    let mut baseline = Runtime::with_inputs(
        &graph.data,
        FilingStatus::QualifyingWidow,
        inputs.clone(),
        &full,
    );
    baseline
        .check_require(&["ms_head_of_family_dependent"])
        .unwrap();
    let preflight_work = full.spent();
    let exhausted = WorkMeter::new(graph.limits, preflight_work);
    let mut runtime = Runtime::with_inputs(
        &graph.data,
        FilingStatus::QualifyingWidow,
        inputs,
        &exhausted,
    );
    runtime
        .check_require(&["ms_head_of_family_dependent"])
        .unwrap();
    let output = graph
        .data
        .node_id_by_name("ms_80105_L17_ms_computed_tax")
        .unwrap();
    assert!(matches!(
        runtime.resolve(output),
        Err(EvalError::ResourceLimit(_))
    ));
    let zero = WorkMeter::new(graph.limits, 0);
    let mut refusal = Runtime::with_inputs(
        &graph.data,
        FilingStatus::QualifyingWidow,
        HashMap::new(),
        &zero,
    );
    assert!(matches!(
        refusal.check_require(&["ms_head_of_family_dependent"]),
        Err(EvalError::InvariantResourceLimit(id)) if id == "ms_head_of_family_dependent"
    ));
}

#[test]
fn head_of_household_baseline_still_requires_a_dependent() {
    let graph = shipped();
    let meter = WorkMeter::new(graph.limits, graph.limits.eval_work);
    let wages = ("ms_80105_L38_wages", 25_775);
    let invalid = [wages, ("ms_80105_Dependents", 0)];
    let mut runtime = Runtime::with_inputs(
        &graph.data,
        FilingStatus::HeadOfHousehold,
        prepared(&graph, &invalid),
        &meter,
    );
    assert!(matches!(
        runtime.check_require(&["ms_head_of_family_dependent"]),
        Err(EvalError::InvariantFailed { id, .. }) if id == "ms_head_of_family_dependent"
    ));
    let valid = [wages, ("ms_80105_Dependents", 1)];
    let mut runtime = Runtime::with_inputs(
        &graph.data,
        FilingStatus::HeadOfHousehold,
        prepared(&graph, &valid),
        &meter,
    );
    runtime
        .check_require(&["ms_head_of_family_dependent"])
        .unwrap();
    let output = graph
        .data
        .node_id_by_name("ms_80105_L17_ms_computed_tax")
        .unwrap();
    let tax = runtime.resolve(output).unwrap().wire();
    assert_eq!((tax.n.as_str(), tax.d.as_str()), ("127", "1"));
}

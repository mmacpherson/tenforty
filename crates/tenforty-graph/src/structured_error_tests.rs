//! Tests-first native error-record preservation; no public dispatch is enabled.
use crate::eval::EvalError;
use crate::exact_graph::LoadError;
use crate::graph::FilingStatus;
use crate::operations::certified::DirectionError;
use crate::structured_error::{ErrorCategory, ErrorStage, StructuredError};
use serde_json::json;

#[test]
fn native_eval_and_direction_keep_kind_stage_and_node() {
    let domain = StructuredError::from_eval(ErrorStage::Point, EvalError::DivisionByZero(7));
    assert_eq!(domain.code(), "division_by_zero");
    assert_eq!(domain.category(), ErrorCategory::Domain);
    assert_eq!(domain.stage, ErrorStage::Point);
    assert_eq!(domain.node, Some(7));
    let side = StructuredError::from_direction(DirectionError::UnresolvedSide {
        node: 7,
        operand: 4,
    });
    assert_eq!(side.code(), "unresolved_side");
    assert_eq!(side.category(), ErrorCategory::Directional);
    assert_eq!(side.node, Some(7));
    assert_eq!(side.operand, Some(4));
    let limit = StructuredError::from_direction(DirectionError::UnresolvedLimit {
        node: 8,
        operand: 5,
    });
    assert_eq!(limit.code(), "unresolved_limit");
    assert_eq!(limit.operand, Some(5));
    let resource = StructuredError::shape_limit();
    assert_eq!(resource.code(), "resource_limit");
    assert_eq!(resource.stage, ErrorStage::Directional);
    assert_eq!(resource.node, None);
}

#[test]
fn load_fields_are_independent_and_unknown_kind_is_explicit() {
    let load = LoadError {
        kind: "invalid_phase_out",
        node: Some(5),
        name: None,
        status: Some(FilingStatus::Single),
        bracket: None,
        field: Some("base"),
    };
    let record = StructuredError::from_load(load).unwrap();
    assert_eq!(record.code(), "invalid_phase_out");
    assert_eq!(record.node, Some(5));
    assert_eq!(record.field.as_deref(), Some("base"));
    assert_eq!(record.details["status"], "single");
    let unknown = LoadError {
        kind: "new_unmapped_native_error",
        node: None,
        name: None,
        status: None,
        bracket: None,
        field: None,
    };
    assert!(StructuredError::from_load(unknown).is_err());
}

#[test]
fn native_mapping_is_exhaustive_for_eval_variants() {
    use crate::graph::GraphError;
    let cases = [
        (EvalError::InputNotSet("x".into()), "unknown_input"),
        (
            EvalError::NonFiniteInput {
                name: "x".into(),
                value: f64::NAN,
            },
            "nonfinite_input",
        ),
        (EvalError::NodeNotFound(1), "node_not_found"),
        (
            EvalError::NodeNameNotFound("x".into()),
            "node_name_not_found",
        ),
        (EvalError::TableNotFound("t".into()), "table_not_found"),
        (EvalError::DivisionByZero(2), "division_by_zero"),
        (EvalError::ResourceLimit(3), "resource_limit"),
        (EvalError::CycleDetected(vec!["x".into()]), "cycle"),
        (
            EvalError::Graph(GraphError::CycleDetected(vec!["x".into()])),
            "cycle",
        ),
        (
            EvalError::Graph(GraphError::NodeNotFound(4)),
            "node_not_found",
        ),
        (
            EvalError::Graph(GraphError::InvalidTaxTableQuantize(5)),
            "invalid_quantizer",
        ),
    ];
    for (error, code) in cases {
        assert_eq!(
            StructuredError::from_eval(ErrorStage::Point, error).code(),
            code
        );
    }
}

#[test]
fn nonfinite_input_record_omits_non_json_numeric_value() {
    for value in [f64::NAN, f64::INFINITY, f64::NEG_INFINITY] {
        let record = StructuredError::from_eval(
            ErrorStage::Set,
            EvalError::NonFiniteInput {
                name: "x".into(),
                value,
            },
        )
        .as_record();
        assert_eq!(record["code"], "nonfinite_input");
        assert_eq!(record["name"], "x");
        assert_eq!(record["details"], json!({}));
        let serialized = serde_json::to_string(&record).unwrap();
        assert!(serde_json::from_str::<serde_json::Value>(&serialized).is_ok());
    }
}

#[test]
fn unrelated_known_kind_is_not_accepted_as_a_load_error() {
    let load = LoadError {
        kind: "no_bracket",
        node: None,
        name: None,
        status: None,
        bracket: None,
        field: None,
    };
    assert_eq!(
        StructuredError::from_load(load).unwrap_err().0,
        "no_bracket"
    );
}

#[test]
fn public_stage_vocabulary_is_explicit() {
    for name in [
        "load",
        "set",
        "prepare",
        "point",
        "directional",
        "invariant",
        "solve",
        "replay",
        "output",
        "internal",
    ] {
        assert!(ErrorStage::from_name(name).is_some(), "{name}");
    }
    assert!(ErrorStage::from_name("eval").is_none());
}

#[test]
fn batch_failure_selection_uses_original_expanded_row_not_finish_order() {
    use crate::structured_error::{earliest_row, ErrorKind, StructuredRowError};
    let make = |row, kind| StructuredRowError {
        row,
        error: StructuredError::new(kind, ErrorStage::Point, "synthetic".into()),
    };
    for failures in [
        vec![
            make(7, ErrorKind::DivisionByZero),
            make(2, ErrorKind::ResourceLimit),
        ],
        vec![
            make(2, ErrorKind::ResourceLimit),
            make(7, ErrorKind::DivisionByZero),
        ],
    ] {
        let first = earliest_row(failures).unwrap();
        assert_eq!(first.code(), "resource_limit");
        assert_eq!(first.row, Some(2));
        assert_eq!(first.stage, ErrorStage::Point);
    }
    assert!(earliest_row(Vec::new()).is_none());
}

#[test]
fn invariant_i128_details_remain_exact_decimal_strings() {
    use crate::structured_error::ErrorKind;
    let mut error = StructuredError::new(
        ErrorKind::InvariantFailed,
        ErrorStage::Invariant,
        "predicate failed".into(),
    );
    error.set_invariant_comparison(9_007_199_254_740_993, 9_007_199_254_740_992, "<=");
    let record = error.as_record();
    assert_eq!(record["details"]["left"], "9007199254740993");
    assert_eq!(record["details"]["right"], "9007199254740992");
    assert_eq!(record["details"]["op"], "<=");
}

#[test]
fn fact_and_invariant_errors_keep_identity_and_wide_details() {
    use crate::fact::{ComparisonOp, FactUnit};
    let cases = [
        (EvalError::RequiredFact("x".into()), "required_fact"),
        (EvalError::NonWritableNode("x".into()), "non_writable_node"),
        (EvalError::DiscreteAxis("x".into()), "discrete_axis"),
        (EvalError::UnknownInvariant("x".into()), "unknown_invariant"),
        (
            EvalError::StubWrite {
                name: "x".into(),
                bead: "b".into(),
            },
            "stub_write",
        ),
        (
            EvalError::FactValueDomain {
                name: "x".into(),
                domain: FactUnit::Count,
            },
            "fact_value_domain",
        ),
        (
            EvalError::InvariantIntegerDomain {
                id: "x".into(),
                node: Some(7),
            },
            "invariant_integer_domain",
        ),
        (
            EvalError::InvariantResourceLimit("x".into()),
            "resource_limit",
        ),
        (
            EvalError::InvariantFailed {
                id: "x".into(),
                message: "bad".into(),
                left: i128::MAX,
                right: i128::MIN,
                op: ComparisonOp::Le,
            },
            "invariant_failed",
        ),
    ];
    for (error, code) in cases {
        let record = StructuredError::from_eval(ErrorStage::Point, error);
        assert_eq!(record.code(), code);
        assert_eq!(record.identifier.as_deref(), Some("x"));
        if code == "invariant_failed" {
            assert_eq!(record.details["left"], i128::MAX.to_string());
            assert_eq!(record.details["right"], i128::MIN.to_string());
            assert_eq!(record.details["op"], "le");
        }
        if matches!(
            code,
            "unknown_invariant"
                | "invariant_failed"
                | "invariant_integer_domain"
                | "resource_limit"
        ) {
            assert_eq!(record.stage, ErrorStage::Invariant);
        }
        if code == "resource_limit" {
            assert_eq!(record.node, None);
        }
    }
}

#[test]
fn float_solver_failures_map_to_solver_kinds_at_the_solve_stage() {
    use crate::solver::SolveError;
    for (error, code) in [
        (SolveError::NoConvergence(100), "iteration_limit"),
        (SolveError::ZeroGradient, "no_progress"),
        (SolveError::RepeatedIterate, "no_progress"),
        (SolveError::UnattainableTarget, "no_progress"),
    ] {
        let record = StructuredError::from_solve(error);
        assert_eq!(record.code(), code);
        assert_eq!(record.category(), ErrorCategory::Solver);
        assert_eq!(record.stage, ErrorStage::Solve);
        assert!(record.message.contains("between two steps"));
        assert_eq!(record.node, None);
    }
}

#[test]
fn an_uncertified_bisection_collapse_is_not_reported_as_bracket_exhaustion() {
    use crate::graph::{FilingStatus, Graph};
    use crate::solver::{solve_bisection, SolveError};
    // y = x on [0, 1] never reaches 2: both endpoints sit below the target, so
    // the interval collapses without ever bracketing it.
    let graph: Graph = serde_json::from_value(json!({
        "nodes": {
            "0": {"id": 0, "name": "x", "op": {"type": "input"}},
            "1": {"id": 1, "name": "y", "op": {"type": "add", "left": 0, "right": 2}},
            "2": {"id": 2, "op": {"type": "literal", "value": {"n": "0", "d": "1"}}}
        },
        "inputs": [0],
        "outputs": [1]
    }))
    .unwrap();
    let mut runtime = crate::eval::Runtime::new(&graph, FilingStatus::Single);
    let error = solve_bisection(&mut runtime, 1, 2.0, 0, 0.0, 1.0, 1e-6, 2_000).unwrap_err();
    assert!(matches!(error, SolveError::UnattainableTarget));
    let record = StructuredError::from_solve(error);
    assert_eq!(record.code(), "no_progress");
    assert_ne!(record.code(), "bracket_exhausted");
}

#[test]
fn evaluation_failure_inside_a_float_solve_keeps_its_kind() {
    use crate::solver::SolveError;
    let record = StructuredError::from_solve(SolveError::Eval(EvalError::DivisionByZero(7)));
    assert_eq!(record.code(), "division_by_zero");
    assert_eq!(record.category(), ErrorCategory::Domain);
    assert_eq!(record.stage, ErrorStage::Solve);
    assert_eq!(record.node, Some(7));
}

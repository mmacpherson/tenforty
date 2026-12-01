use crate::exact_graph::ExactGraph;
use crate::exact_limits::ExactLimits;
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
    let graph = ExactGraph::load(&source.to_string(), ExactLimits::default()).unwrap();
    let serialized: serde_json::Value = serde_json::from_str(&graph.encode().unwrap()).unwrap();
    assert_eq!(
        serialized["nodes"]["17"]["op"]["value"],
        json!({"n": "11", "d": "250"})
    );
    assert_eq!(
        serialized["nodes"]["18"]["op"]["value"],
        json!({"n": "0", "d": "1"})
    );
}

#[test]
fn limits_keep_source_width_separate_from_arithmetic_intermediates() {
    let source = json!({
        "meta": {"schema_version": 2},
        "nodes": {
            "0": {"id": 0, "op": {"type": "literal", "value": {"n": "255", "d": "1"}}},
            "1": {"id": 1, "op": {"type": "mul", "left": 0, "right": 0}}
        },
        "outputs": [0, 1]
    })
    .to_string();
    let limits = ExactLimits {
        value_bits: 8,
        intermediate_bits: 8,
        ..ExactLimits::default()
    };
    let graph = ExactGraph::load(&source, limits).unwrap();
    let runtime = crate::exact_runtime::ExactRuntime::new(&graph, crate::FilingStatus::Single);
    assert!(matches!(
        runtime.evaluate(&[1], true).result,
        Err(crate::eval::EvalError::ResourceLimit(1))
    ));
    assert_eq!(
        runtime.evaluate(&[0], true).result.unwrap()[0].wire().n,
        "255"
    );

    let limits = ExactLimits {
        value_bits: 0,
        ..limits
    };
    assert_eq!(
        ExactGraph::load(&source, limits).unwrap_err().kind,
        "invalid_limits"
    );
}

#[test]
fn approximate_output_rounds_ties_even_and_reports_overflow() {
    use crate::exact::RatioText;
    use crate::exact_limits::WorkMeter;
    use crate::exact_number::Exact;
    use num_bigint::BigInt;

    let limits = ExactLimits::default();
    let meter = WorkMeter::new(limits, limits.set_work);
    let binary64 = |numerator: BigInt, denominator: BigInt| {
        Exact::from_ratio(
            &RatioText {
                n: numerator.to_string(),
                d: denominator.to_string(),
            },
            &meter,
        )
        .unwrap()
        .to_f64(&meter)
        .map(f64::to_bits)
    };
    let one = BigInt::from(1);
    assert_eq!(
        binary64(9_007_199_254_740_993u64.into(), one.clone()),
        Ok(9_007_199_254_740_992f64.to_bits())
    );
    assert_eq!(
        binary64(9_007_199_254_740_995u64.into(), one.clone()),
        Ok(9_007_199_254_740_996f64.to_bits())
    );
    let half_subnormal_denominator = &one << 1075usize;
    assert_eq!(
        binary64(one.clone(), half_subnormal_denominator.clone()),
        Ok(0)
    );
    assert_eq!(binary64(3.into(), half_subnormal_denominator), Ok(2));
    assert_eq!(binary64(&one << 1024usize, one), Err("float_overflow"));
}

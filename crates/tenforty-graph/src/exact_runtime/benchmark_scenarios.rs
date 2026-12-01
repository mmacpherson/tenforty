use super::{
    time, ExactGraph, ExactLimits, ExactRuntime, FilingStatus, Graph, Runtime, INTEREST, OUTPUTS,
    WAGES,
};
use crate::eval::EvalError;
use crate::Op;
use serde_json::{json, Value};
use std::hint::black_box;

const PA_S8: &[(&str, f64)] = &[
    (WAGES, 60_000.0),
    ("us_form_8959_L1_medicare_wages", 60_000.0),
    ("pa_40_L1a_gross_compensation", 60_000.0),
    (INTEREST, 3_000.0),
    ("us_form_8960_L1_taxable_interest", 3_000.0),
    ("pa_40_L2_interest_income", 3_000.0),
    ("us_1040_L3b_ordinary_dividends", 2_000.0),
    ("us_form_8960_L2_ordinary_dividends", 2_000.0),
    ("pa_40_L3_dividend_income", 2_000.0),
];
const MS_TIE: &[(&str, f64)] = &[
    (WAGES, 21_175.0),
    ("us_form_8959_L1_medicare_wages", 21_175.0),
    ("ms_80105_L38_wages", 21_175.0),
];

pub(super) fn run(legacy: &Graph, exact: &ExactGraph, n: usize, now: &impl Fn() -> f64) -> Value {
    let is_2025 = legacy.meta.as_ref().and_then(|meta| meta.year) == Some(2025);
    json!({
        "pa_s8_wages_interest_dividends": fixture(legacy, exact, PA_S8,
            &[OUTPUTS[0], "pa_40_L12_pa_tax_liability"], n, now),
        "ms_2025_half_dollar_tie": is_2025.then(|| fixture(legacy, exact, MS_TIE,
            &[OUTPUTS[0], "ms_80105_L21_tax_after_credits"], n, now)),
        "arithmetic_stress": is_2025.then(|| stress(n, now)),
    })
}

fn fixture(
    legacy: &Graph,
    exact: &ExactGraph,
    inputs: &[(&str, f64)],
    output_names: &[&str],
    n: usize,
    now: &impl Fn() -> f64,
) -> Value {
    let outputs: Vec<_> = output_names
        .iter()
        .map(|name| legacy.node_id_by_name(name).unwrap())
        .collect();
    assert_eq!(
        outputs,
        output_names
            .iter()
            .map(|name| exact.data.node_id_by_name(name).unwrap())
            .collect::<Vec<_>>()
    );
    let mut legacy_runtime = Runtime::new(legacy, FilingStatus::Single);
    let mut exact_runtime = ExactRuntime::new(exact, FilingStatus::Single);
    let legacy_time = time(n, now, |_| {
        for &(name, value) in inputs {
            legacy_runtime.set(name, value).unwrap();
        }
        for &output in &outputs {
            black_box(legacy_runtime.eval_node(output).unwrap());
        }
    });
    let mut exact_row = |trace| {
        for &(name, value) in inputs {
            exact_runtime.set_f64(name, value).unwrap();
        }
        exact_runtime.evaluate(&outputs, trace)
    };
    let exact_time = time(n, now, |_| {
        black_box(exact_row(false).result.unwrap());
    });
    let trace = exact_row(true);
    assert!(trace.result.is_ok());
    json!({
        "inputs": inputs, "outputs": output_names, "f64": legacy_time, "exact": exact_time,
        "telemetry": {
            "requests": trace.requests.unwrap().len(),
            "cache_nodes": trace.cache.len(),
            "division_nodes": trace.cache.iter().filter(|id| matches!(exact.data.nodes[id].op, Op::Div { .. })).count(),
            "peak_value_bits": trace.peak_value_bits,
            "work": trace.work,
        }
    })
}

fn arithmetic_graph(squaring: bool, steps: u32) -> String {
    let mut nodes = serde_json::Map::new();
    nodes.insert(
        "0".to_string(),
        json!({
            "id": 0, "op": {"type": "literal", "value": {"n": "1", "d": "3"}}
        }),
    );
    nodes.insert(
        "1".to_string(),
        json!({
            "id": 1, "op": {"type": "literal", "value": {"n": "3", "d": "1"}}
        }),
    );
    for step in 0..steps {
        let id = step + 2;
        let left = if step == 0 { 0 } else { id - 1 };
        let op = if squaring {
            json!({"type":"mul", "left":left, "right":left})
        } else {
            json!({"type":"div", "left":left, "right":1})
        };
        nodes.insert(id.to_string(), json!({"id": id, "op": op}));
    }
    json!({"meta":{"schema_version":2}, "nodes":nodes, "outputs":[steps + 1]}).to_string()
}

fn stress(n: usize, now: &impl Fn() -> f64) -> Value {
    let limits = ExactLimits::default();
    let division = arithmetic_graph(false, 80);
    let float = Graph::from_json(&division).unwrap();
    let exact = ExactGraph::load(&division, limits).unwrap();
    let work = ExactRuntime::new(&exact, FilingStatus::Single);
    let f64_times = time(n, now, |_| {
        let mut runtime = Runtime::new(&float, FilingStatus::Single);
        black_box(runtime.eval_node(81).unwrap());
    });
    let exact_times = time(n, now, |_| {
        black_box(work.evaluate(&[81], false).result.unwrap());
    });
    let trace = work.evaluate(&[81], true);
    let growth = ExactGraph::load(&arithmetic_graph(true, 12), limits).unwrap();
    let growth = ExactRuntime::new(&growth, FilingStatus::Single);
    let refuse = |trace| {
        let observed = growth.evaluate(&[13], trace);
        assert!(matches!(observed.result, Err(EvalError::ResourceLimit(13))));
        observed
    };
    let refused = time((n / 32).max(1), now, |_| {
        black_box(refuse(false));
    });
    let growth = refuse(true);
    json!({
        "division_chain_80": {
            "f64": f64_times, "exact": exact_times, "work": trace.work,
            "requests": trace.requests.unwrap().len(), "peak_value_bits": trace.peak_value_bits,
        },
        "repeated_squares_limit": {
            "exact": refused, "work": growth.work, "node": 13,
            "requests": growth.requests.unwrap().len(),
            "peak_cached_value_bits": growth.peak_value_bits,
        }
    })
}

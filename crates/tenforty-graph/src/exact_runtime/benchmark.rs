use super::{ExactGraph, ExactLimits, ExactRuntime, FilingStatus};
use crate::{Graph, Runtime};
use serde_json::{json, Value};
use std::hint::black_box;

#[path = "benchmark_scenarios.rs"]
mod scenarios;

const OUTPUTS: [&str; 3] = [
    "us_1040_L24_total_tax",
    "us_1040_L11_agi",
    "us_1040_L15_taxable_income",
];
const WAGES: &str = "us_1040_L1a_wages";
const INTEREST: &str = "us_1040_L2b_taxable_interest";
const BATCH_SIZE: usize = 64;

pub(super) fn time(n: usize, clock: &impl Fn() -> f64, mut run: impl FnMut(usize)) -> Value {
    run(0);
    let start = clock();
    for index in 0..n {
        run(index);
    }
    let micros = (clock() - start) * 1000.0;
    let (_, allocations) = crate::qa_alloc::measure(|| run(0));
    json!({
        "iterations": n,
        "microseconds_per_iteration": micros / n as f64,
        "allocation_calls_per_iteration": allocations.calls,
        "allocated_bytes_per_iteration": allocations.requested_bytes,
    })
}

fn benchmark(source: &str, n: usize, now: impl Fn() -> f64) -> Value {
    assert!(n > 0);
    let limits = ExactLimits::default();
    let f64_load = || Graph::from_json(source).expect("load f64 graph");
    let exact_load = || ExactGraph::load(source, limits).expect("load exact graph");
    let cold_f64 = time((n / 32).max(1), &now, |_| {
        black_box(f64_load());
    });
    let cold_exact = time((n / 32).max(1), &now, |_| {
        black_box(exact_load());
    });
    let float_graph = f64_load();
    let exact_graph = exact_load();
    let outputs = OUTPUTS.map(|name| float_graph.node_id_by_name(name).unwrap());
    assert_eq!(
        outputs,
        OUTPUTS.map(|name| exact_graph.data.node_id_by_name(name).unwrap())
    );

    let mut float_runtime = Runtime::new(&float_graph, FilingStatus::Single);
    let mut exact_runtime = ExactRuntime::new(&exact_graph, FilingStatus::Single);
    let mut float_row = |index, outputs: &[u32]| {
        float_runtime
            .set(WAGES, 120_000.0 + (index % BATCH_SIZE) as f64)
            .unwrap();
        float_runtime.set(INTEREST, 250.1).unwrap();
        for &output in outputs {
            black_box(float_runtime.eval_node(output).unwrap());
        }
    };
    let mut exact_row = |index, outputs: &[u32], trace| {
        exact_runtime
            .set_f64(WAGES, 120_000.0 + (index % BATCH_SIZE) as f64)
            .unwrap();
        exact_runtime.set_f64(INTEREST, 250.1).unwrap();
        exact_runtime.evaluate(outputs, trace)
    };
    let warm_float = time(n, &now, |index| float_row(index, &outputs[..1]));
    let warm_exact = time(n, &now, |index| {
        black_box(exact_row(index, &outputs[..1], false).result.unwrap());
    });
    let batch_float = time((n / BATCH_SIZE).max(1), &now, |_| {
        for row in 0..BATCH_SIZE {
            float_row(row, &outputs);
        }
    });
    let batch_exact = time((n / BATCH_SIZE).max(1), &now, |_| {
        for row in 0..BATCH_SIZE {
            black_box(exact_row(row, &outputs, false).result.unwrap());
        }
    });
    let mut requests = Vec::new();
    let mut work = Vec::new();
    let mut value_bits = Vec::new();
    for row in 0..BATCH_SIZE {
        let exact = exact_row(row, &outputs, true);
        assert!(exact.result.is_ok());
        requests.push(exact.requests.unwrap().len());
        work.push(exact.work);
        value_bits.push(exact.peak_value_bits);
    }
    json!({
        "batch_rows": BATCH_SIZE,
        "additional_workloads": scenarios::run(&float_graph, &exact_graph, n, &now),
        "f64": {"cold": cold_f64, "warm": warm_float, "batch": batch_float},
        "exact": {"cold": cold_exact, "warm": warm_exact, "batch": batch_exact},
        "exact_batch_row_telemetry": {
            "requests": requests, "work": work, "peak_value_bits": value_bits,
        }
    })
}

#[cfg(test)]
#[test]
#[ignore = "native exact-lane benchmark, run in release with no competing sweeps"]
fn native() {
    let source = std::env::var_os("TENFORTY_EXACT_BENCH_GRAPH").expect("graph file");
    let target = std::env::var_os("TENFORTY_EXACT_BENCH_OUT").expect("result file");
    let n = std::env::var("TENFORTY_EXACT_BENCH_REPS")
        .map_or(512, |n| n.parse().expect("iteration count"));
    let data = std::fs::read_to_string(source).expect("read graph file");
    let start = std::time::Instant::now();
    let result = benchmark(&data, n, || start.elapsed().as_secs_f64() * 1000.0);
    let result = serde_json::to_vec_pretty(&result).expect("encode result");
    std::fs::write(target, result).expect("write result");
}

#[cfg(all(target_arch = "wasm32", feature = "exact-runtime-qa"))]
mod wasm {
    use super::benchmark;
    use wasm_bindgen::prelude::*;

    #[wasm_bindgen]
    extern "C" {
        #[wasm_bindgen(js_namespace = performance, js_name = now)]
        fn now() -> f64;
    }

    #[wasm_bindgen]
    pub fn exact_value_benchmark(graph: &str, repetitions: usize) -> String {
        benchmark(graph, repetitions, now).to_string()
    }
}

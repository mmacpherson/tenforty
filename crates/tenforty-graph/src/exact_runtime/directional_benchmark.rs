use super::{
    benchmark::time, directional::query_batch, ExactGraph, ExactLimits, ExactRuntime, FilingStatus,
};
use crate::{
    autodiff::{benchmark_directional, gradient_sums},
    operations::Mode,
    Graph, Runtime,
};
use serde_json::{json, Value};
use std::hint::black_box;

struct Fixture<'a> {
    name: &'a str,
    values: &'a [(&'a str, f64)],
    outputs: &'a [&'a str],
    groups: &'a [&'a [&'a str]],
    tangent_only: bool,
}

const WAGES: &str = "us_1040_L1a_wages";
const MEDICARE: &str = "us_form_8959_L1_medicare_wages";
const FEDERAL: &str = "us_1040_L24_total_tax";
const PA_WAGES: &str = "pa_40_L1a_gross_compensation";
const MS_WAGES: &str = "ms_80105_L38_wages";
const INTEREST: &str = "us_1040_L2b_taxable_interest";
const NIIT_INTEREST: &str = "us_form_8960_L1_taxable_interest";
const PA_INTEREST: &str = "pa_40_L2_interest_income";

fn benchmark(source: &str, n: usize, exact_first: bool, now: impl Fn() -> f64) -> Value {
    assert!(n > 0);
    let legacy = Graph::from_json(source).expect("load f64 graph");
    let exact = ExactGraph::load(source, ExactLimits::default()).expect("load exact graph");
    let year = legacy.meta.as_ref().and_then(|meta| meta.year);
    let fixtures = [
        Fixture {
            name: "smooth_wages",
            values: &[(WAGES, 120000.0)],
            outputs: &["us_1040_L1z_total_wages"],
            groups: &[&[WAGES]],
            tangent_only: true,
        },
        Fixture {
            name: "federal_ordinary_formula",
            values: &[(WAGES, 120000.0), (MEDICARE, 120000.0), (INTEREST, 250.1)],
            outputs: &[FEDERAL],
            groups: &[&[WAGES, MEDICARE], &[INTEREST, NIIT_INTEREST]],
            tangent_only: false,
        },
        Fixture {
            name: "pa_s8_two_outputs_two_groups",
            values: &[
                (WAGES, 60_000.0),
                (MEDICARE, 60_000.0),
                (PA_WAGES, 60_000.0),
                (INTEREST, 3_000.0),
                (NIIT_INTEREST, 3_000.0),
                (PA_INTEREST, 3_000.0),
                ("us_1040_L3b_ordinary_dividends", 2_000.0),
                ("us_form_8960_L2_ordinary_dividends", 2_000.0),
                ("pa_40_L3_dividend_income", 2_000.0),
            ],
            outputs: &[FEDERAL, "pa_40_L12_pa_tax_liability"],
            groups: &[
                &[WAGES, MEDICARE, PA_WAGES],
                &[INTEREST, NIIT_INTEREST, PA_INTEREST],
            ],
            tangent_only: false,
        },
        Fixture {
            name: "ms_two_outputs_half_dollar_tie",
            values: &[
                (WAGES, 120_000.5),
                (MEDICARE, 120_000.5),
                (MS_WAGES, 120_000.5),
            ],
            outputs: &[FEDERAL, "ms_80105_L21_tax_after_credits"],
            groups: &[&[WAGES, MEDICARE, MS_WAGES]],
            tangent_only: false,
        },
    ];
    let rows: Vec<_> = fixtures
        .iter()
        .flat_map(|fixture| {
            [Mode::True, Mode::Planning]
                .map(|mode| run(&legacy, &exact, fixture, mode, n, exact_first, &now))
        })
        .collect();
    json!({"year": year, "exact_first": exact_first, "rows": rows})
}

fn run(
    legacy: &Graph,
    exact: &ExactGraph,
    fixture: &Fixture<'_>,
    mode: Mode,
    n: usize,
    exact_first: bool,
    now: &impl Fn() -> f64,
) -> Value {
    let id = |name: &str| {
        let legacy_id = legacy.node_id_by_name(name).unwrap();
        assert_eq!(Some(legacy_id), exact.data.node_id_by_name(name));
        legacy_id
    };
    let outputs: Vec<_> = fixture.outputs.iter().map(|name| id(name)).collect();
    let groups: Vec<Vec<_>> = fixture
        .groups
        .iter()
        .map(|group| group.iter().map(|name| id(name)).collect())
        .collect();
    let mut legacy_runtime = Runtime::new(legacy, FilingStatus::Single);
    let mut exact_runtime = ExactRuntime::new(exact, FilingStatus::Single);
    let set_f64 = |runtime: &mut Runtime<'_>| {
        for &(name, value) in fixture.values {
            runtime.set(name, value).unwrap();
        }
    };
    let mut exact_row = |trace| {
        for &(name, value) in fixture.values {
            exact_runtime.set_f64(name, value).unwrap();
        }
        query_batch(
            &exact_runtime,
            &outputs,
            &groups,
            mode,
            trace,
            fixture.tangent_only,
        )
    };
    let measure_paired = |legacy_runtime: &mut Runtime<'_>| {
        time(n, now, |_| {
            set_f64(legacy_runtime);
            let _ = black_box(benchmark_directional(
                legacy_runtime,
                &outputs,
                &groups,
                mode,
            ));
        })
    };
    let measure_baseline = |legacy_runtime: &mut Runtime<'_>| {
        (mode == Mode::Planning).then(|| {
            time(n, now, |_| {
                set_f64(legacy_runtime);
                for &output in &outputs {
                    let _ = black_box(gradient_sums(legacy_runtime, output, &groups));
                }
            })
        })
    };
    let mut measure_exact = || {
        time(n, now, |_| {
            let _ = black_box(exact_row(false));
        })
    };
    let (paired, baseline, exact_time) = if exact_first {
        let exact = measure_exact();
        let paired = measure_paired(&mut legacy_runtime);
        let baseline = measure_baseline(&mut legacy_runtime);
        (paired, baseline, exact)
    } else {
        let baseline = measure_baseline(&mut legacy_runtime);
        let paired = measure_paired(&mut legacy_runtime);
        let exact = measure_exact();
        (paired, baseline, exact)
    };
    set_f64(&mut legacy_runtime);
    let legacy_values = benchmark_directional(&mut legacy_runtime, &outputs, &groups, mode)
        .map(|values| {
            values
                .into_iter()
                .map(|(limit, tangent)| {
                    json!({
                        "limit": limit, "tangent": tangent.0,
                    })
                })
                .collect::<Vec<_>>()
        })
        .map_err(|error| error.to_string());
    set_f64(&mut legacy_runtime);
    let public_values = (mode == Mode::Planning).then(|| {
        outputs
            .iter()
            .map(|&output| {
                gradient_sums(&mut legacy_runtime, output, &groups)
                    .map_err(|error| error.to_string())
            })
            .collect::<Vec<_>>()
    });
    let response = exact_row(true);
    let values = match response.result {
        Ok(rows) => json!({"ok": true, "cells": rows.into_iter().flatten().map(|value| json!({
            "point": value.point.wire(),
            "tangent": value.tangent.as_ref().map(|value| value.wire()),
            "limit": value.germ.as_ref().map(|germ| germ.limit.wire()),
            "motion": value.germ.as_ref().map(|germ| germ.motion.label()),
        })).collect::<Vec<_>>() }),
        Err(error) => {
            let cause = match error {
                super::directional::QueryError::ShapeResourceLimit => "shape resource limit".into(),
                super::directional::QueryError::Point(error) => error.to_string(),
                super::directional::QueryError::Direction(error) => error.to_string(),
            };
            json!({"ok": false, "error": cause})
        }
    };
    json!({
        "name": fixture.name, "mode": format!("{mode:?}").to_lowercase(),
        "outputs": fixture.outputs, "groups": fixture.groups, "values": fixture.values,
        "f64_composed": paired, "f64_public_gradient": baseline, "exact": exact_time,
        "f64_composed_values": legacy_values, "f64_public_values": public_values,
        "exact_values": values, "trace": response.trace,
    })
}

#[cfg(test)]
#[test]
#[ignore = "isolated release native directional timing"]
fn native() {
    let source = std::env::var_os("TENFORTY_EXACT_BENCH_GRAPH").expect("graph file");
    let target = std::env::var_os("TENFORTY_EXACT_BENCH_OUT").expect("result file");
    let n = std::env::var("TENFORTY_EXACT_BENCH_REPS")
        .map_or(512, |n| n.parse().expect("iteration count"));
    let data = std::fs::read_to_string(source).expect("read graph file");
    let start = std::time::Instant::now();
    let exact_first = std::env::var("TENFORTY_EXACT_BENCH_EXACT_FIRST").as_deref() == Ok("1");
    let result = benchmark(&data, n, exact_first, || {
        start.elapsed().as_secs_f64() * 1000.0
    });
    std::fs::write(target, serde_json::to_vec_pretty(&result).unwrap()).expect("write result");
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
    pub fn exact_directional_benchmark(
        graph: &str,
        repetitions: usize,
        exact_first: bool,
    ) -> String {
        benchmark(graph, repetitions, exact_first, now).to_string()
    }
}

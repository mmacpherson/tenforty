use super::{natural::*, *};
use crate::structured_error::ErrorStage;

fn amount(n: &str) -> Amount {
    Amount::Ratio(RatioText {
        n: n.into(),
        d: "1".into(),
    })
}

fn graph() -> ExactGraph {
    let graph = r#"{
      "meta": {"schema_version": 2},
      "nodes": {
        "0": {"id": 0, "op": {"type": "input"}},
        "1": {"id": 1, "op": {"type": "input"}},
        "2": {"id": 2, "op": {"type": "input"}},
        "3": {"id": 3, "op": {"type": "input"}},
        "4": {"id": 4, "op": {"type": "input"}},
        "5": {"id": 5, "op": {"type": "add", "left": 1, "right": 4}},
        "6": {"id": 6, "op": {"type": "add", "left": 2, "right": 3}}
      },
      "outputs": [4, 5, 6]
    }"#;
    ExactGraph::load(graph, ExactLimits::default()).unwrap()
}

fn bindings() -> Bindings {
    Bindings {
        wages: 0,
        self_employment: 1,
        qualified_dividends: 2,
        ordinary_dividends: 3,
        se_wages: 4,
        filer_profit: None,
        spouse_profit: None,
    }
}

fn config(lower: f64, upper: f64, target: &str, work: u64) -> Config {
    Config {
        coordinates: Coordinates::Binary64,
        seed: lower,
        lower: Some(lower),
        upper: Some(upper),
        target: amount(target),
        tolerance: amount("0"),
        policy: Policy::Inclusive,
        mode: Mode::Bisection,
        max_trials: 64,
        work,
    }
}

#[test]
fn se_activation_reprepares_wages_and_preserves_joint_aggregate_policy() {
    let graph = graph();
    let inputs = [(0, amount("10"))];
    let solve = |status, output, upper, target| {
        solve_natural(
            NaturalRow {
                graph: &graph,
                status,
                inputs: &inputs,
                bindings: bindings(),
                require: &[],
                federal: None,
                state: None,
            },
            &[output],
            1,
            config(0.0, upper, target, u64::MAX),
        )
    };
    // Synthetic result SE + prepared wages: non-joint 0 at zero, 10 + SE otherwise.
    let active = solve(FilingStatus::Single, 5, 4.0, "12");
    assert_eq!(active.result.ok().unwrap().candidate(), 2.0);
    assert_eq!(active.stats.trials, 3);
    assert_eq!(active.stats.replays, 1);
    let joint = solve(FilingStatus::MarriedJoint, 5, 4.0, "2");
    assert_eq!(joint.result.ok().unwrap().candidate(), 2.0);
    // At the two adjacent coordinates straddling activation, the wage carrier
    // takes 0 and 10. A sign bracket alone cannot attain 5.
    let jump = solve(FilingStatus::Single, 4, 0.0f64.next_up(), "5");
    let failure = jump.result.err().unwrap().into_structured().unwrap();
    assert_eq!(failure.code(), "bracket_exhausted");
}

#[test]
fn dividend_clamp_reuses_original_ordinary_amount_on_every_trial() {
    let graph = graph();
    let inputs = [(2, amount("9")), (3, amount("2"))];
    // Synthetic tax = q + max(original ordinary, q).
    // Trials q=0,8,4,2. At the tie q=2 the exact value is 4.
    let row = NaturalRow {
        graph: &graph,
        status: FilingStatus::Single,
        inputs: &inputs,
        bindings: bindings(),
        require: &[],
        federal: None,
        state: None,
    };
    let result = solve_natural(row, &[6], 2, config(0.0, 8.0, "4", u64::MAX));
    let trial = result.result.ok().unwrap();
    assert_eq!(trial.candidate(), 2.0);
    assert_eq!(trial.residual.wire().n, "0");
    assert_eq!(result.stats.trials, 4);
    assert_eq!(result.stats.replays, 1);
}

#[test]
fn preparation_work_accumulates_and_accepted_trial_can_fail_fresh_replay() {
    let graph = graph();
    let inputs = [(0, amount("10"))];
    let run = |work| {
        solve_natural(
            NaturalRow {
                graph: &graph,
                status: FilingStatus::Single,
                inputs: &inputs,
                bindings: bindings(),
                require: &[],
                federal: None,
                state: None,
            },
            &[5],
            1,
            config(0.0, 4.0, "12", work),
        )
    };
    let full = run(u64::MAX);
    assert!(full.result.is_ok());
    let before_replay = full.stats.work_before_replay.unwrap();
    let trial_failure = run(before_replay - 1);
    assert_eq!(trial_failure.stats.trials, 3);
    assert_eq!(trial_failure.stats.replays, 0);
    assert_eq!(
        trial_failure
            .result
            .err()
            .unwrap()
            .into_structured()
            .unwrap()
            .code(),
        "resource_limit"
    );

    // Under some replay allowance we reach W2 ingress, then exhaust there.
    // Its source node differs from the candidate/point/projection site (5).
    let replay_wage_failure = (before_replay..full.work).any(|work| {
        let attempt = run(work);
        let failure = attempt.result.err().unwrap().into_structured().unwrap();
        failure.code() == "resource_limit"
            && failure.stage == ErrorStage::Replay
            && failure.node == Some(0)
            && attempt.stats.replays == 1
    });
    assert!(
        replay_wage_failure,
        "replay must re-ingest the frozen W2 amount"
    );
}

#[test]
fn standalone_point_and_solve_share_validation_and_preparation() {
    use serde_json::json;

    let mut spec: serde_json::Value = serde_json::from_str(&graph().encode().unwrap()).unwrap();
    spec["meta"]["schema_version"] = json!(3);
    spec["inputs"] = json!([0, 1, 2, 3, 4, 7]);
    spec["nodes"]["7"] = json!({
        "id": 7, "name": "fixed_count",
        "op": {"type":"fact", "unit":"Count", "whole_dollars": false,
               "policies":[{"status":"single", "absence":"zero"}]}
    });
    spec["nodes"]["8"] = json!({"id":8,"op":{"type":"present","fact":7}});
    spec["outputs"].as_array_mut().unwrap().push(json!(8));
    spec["invariants"] = json!([{
        "type":"require","id":"count_matches_prepared_wages","owner":"fixture",
        "statuses":["single"],"when_present":[7],"when_true":[],
        "predicates":[{"op":"eq","left":{"type":"node","node":7},"right":{"type":"node","node":4}}],
        "message":"count must equal prepared wages"
    }]);
    let graph = ExactGraph::load(&spec.to_string(), ExactLimits::default()).unwrap();
    let inputs = [(0, amount("10")), (1, amount("2")), (7, amount("0"))];
    let require = ["count_matches_prepared_wages"];
    let row = |inputs| NaturalRow {
        graph: &graph,
        status: FilingStatus::Single,
        inputs,
        bindings: bindings(),
        require: &require,
        federal: None,
        state: None,
    };

    for (raw, present) in [(&inputs[..2], "0"), (&inputs[..], "1")] {
        let row = row(raw);
        let limits = graph.limits;
        let meter = WorkMeter::new(limits, limits.eval_work);
        let unchecked = NaturalRow {
            require: &[],
            ..row
        };
        assert_eq!(
            unchecked.point(&[8], &meter).ok().unwrap().wire().n,
            present
        );
        let point = row.point(&[5], &meter);
        if present == "0" {
            assert_eq!(point.ok().unwrap().wire().n, "12");
        } else {
            let error = point.err().unwrap().into_structured().unwrap();
            assert_eq!(error.code(), "invariant_failed");
            assert_eq!(error.stage, ErrorStage::Invariant);
            assert_eq!(error.identifier.as_deref(), Some(require[0]));
        }

        let result = solve_natural(row, &[5], 1, config(2.0, 4.0, "12", u64::MAX));
        if present == "0" {
            assert_eq!(result.result.ok().unwrap().candidate(), 2.0);
            assert_eq!(result.stats.replays, 1);
        } else {
            let error = result.result.err().unwrap().into_structured().unwrap();
            assert_eq!(error.code(), "invariant_failed");
            assert_eq!(error.stage, ErrorStage::Invariant);
            assert_eq!(error.identifier.as_deref(), Some(require[0]));
        }
    }
    spec["nodes"]["7"]["op"]["policies"][0]["absence"] = json!("required");
    let required_graph = ExactGraph::load(&spec.to_string(), ExactLimits::default()).unwrap();
    let invalid = [(7, amount("-1"))];
    let duplicate = [(7, amount("0")), (7, amount("0"))];
    for (inputs, code, stage) in [
        (&[][..], "required_fact", ErrorStage::Point),
        (&invalid[..], "fact_value_domain", ErrorStage::Prepare),
        (&duplicate[..], "invalid_config", ErrorStage::Prepare),
    ] {
        let row = NaturalRow {
            graph: &required_graph,
            status: FilingStatus::Single,
            inputs,
            bindings: bindings(),
            require: &[],
            federal: None,
            state: None,
        };
        let meter = WorkMeter::new(required_graph.limits, required_graph.limits.eval_work);
        let point = row.point(&[7], &meter);
        let solve = solve_natural(row, &[7], 1, config(0.0, 2.0, "0", u64::MAX));
        for failure in [point.err().unwrap(), solve.result.err().unwrap()] {
            let error = failure.into_structured().unwrap();
            assert_eq!(error.code(), code);
            assert_eq!(error.stage, stage);
        }
        assert_eq!(solve.stats.replays, 0);
    }
}

#[test]
fn pilot_refuses_newton_and_a_derived_axis() {
    let graph = graph();
    let row = || NaturalRow {
        graph: &graph,
        status: FilingStatus::Single,
        inputs: &[],
        bindings: bindings(),
        require: &[],
        federal: None,
        state: None,
    };
    let run = |axis, mode| {
        let mut cfg = config(0.0, 1.0, "0", u64::MAX);
        cfg.mode = mode;
        let attempt = solve_natural(row(), &[5], axis, cfg);
        assert_eq!(attempt.stats.trials, 0);
        attempt.result.err().unwrap().into_structured().unwrap()
    };
    assert_eq!(run(4, Mode::Bisection).code(), "invalid_axis");
    assert_eq!(run(1, Mode::Newton).code(), "invalid_config");
}

#[test]
fn wage_axis_changes_only_active_se_carrier() {
    let graph = graph();
    for (se, target) in [("0", "0"), ("3", "6")] {
        let inputs = [(1, amount(se))];
        let row = NaturalRow {
            graph: &graph,
            status: FilingStatus::Single,
            inputs: &inputs,
            bindings: bindings(),
            require: &[],
            federal: None,
            state: None,
        };
        let solved = solve_natural(row, &[5], 0, config(2.0, 4.0, target, u64::MAX));
        let coordinate = if se == "0" { 2.0 } else { 3.0 };
        assert_eq!(solved.result.ok().unwrap().candidate(), coordinate);
        assert_eq!(solved.stats.replays, 1);
    }
}

#[test]
fn ordinary_axis_can_accept_plateau_or_leave_it() {
    let graph = graph();
    let inputs = [(2, amount("3")), (3, amount("100"))];
    let row = || NaturalRow {
        graph: &graph,
        status: FilingStatus::Single,
        inputs: &inputs,
        bindings: bindings(),
        require: &[],
        federal: None,
        state: None,
    };
    for (target, candidate) in [("6", 0.0), ("7", 4.0)] {
        let result = solve_natural(row(), &[6], 3, config(0.0, 8.0, target, u64::MAX));
        assert_eq!(result.result.ok().unwrap().candidate(), candidate);
        assert_eq!(result.stats.replays, 1);
    }
}

#[test]
fn frozen_wage_preparation_replays_wrong_root_at_se_activation() {
    let graph = graph();
    let inputs = [(0, amount("10")), (1, amount("0"))];
    let row = || NaturalRow {
        graph: &graph,
        status: FilingStatus::Single,
        inputs: &inputs,
        bindings: bindings(),
        require: &[],
        federal: None,
        state: None,
    };
    let meter = WorkMeter::new(graph.limits, graph.limits.eval_work);
    let frozen_row = row();
    let frozen = frozen_row.prepare(None, &meter).ok().unwrap();
    // Graph output SE + wages, where the frozen zero-SE row has zero wage carrier.
    let old = solve(&frozen, &[5], &[1], config(0.0, 16.0, "12", u64::MAX));
    let old = old.result.ok().unwrap();
    assert_eq!(old.candidate(), 12.0);
    let old_raw = [(0, amount("10")), (1, amount("12"))];
    let old_fresh = NaturalRow {
        inputs: &old_raw,
        ..row()
    }
    .point(&[5], &meter);
    assert_eq!(old_fresh.ok().unwrap().wire().n, "22");
    let corrected = solve_natural(row(), &[5], 1, config(0.0, 16.0, "12", u64::MAX));
    assert_eq!(corrected.result.ok().unwrap().candidate(), 2.0);
}

#[test]
fn shipped_federal_schedules_agree_on_fresh_and_solved_wage_carrier() {
    for source in [
        include_str!("../../../../../src/tenforty/forms/us_tax_graph_2024.json"),
        include_str!("../../../../../src/tenforty/forms/us_tax_graph_2025.json"),
    ] {
        let graph = ExactGraph::load(source, ExactLimits::default()).unwrap();
        let id = |name| graph.data.node_id_by_name(name).unwrap();
        let bindings = Bindings {
            wages: id("us_1040_L1a_wages"),
            self_employment: id("us_schedule_se_L2_business_profit"),
            qualified_dividends: id("us_1040_L3a_qualified_dividends"),
            ordinary_dividends: id("us_1040_L3b_ordinary_dividends"),
            se_wages: id("us_schedule_se_L5_w2_ss_wages"),
            filer_profit: None,
            spouse_profit: None,
        };
        let inputs = [(bindings.self_employment, amount("40000"))];
        let row = |inputs| NaturalRow {
            graph: &graph,
            status: FilingStatus::Single,
            inputs,
            bindings,
            require: &[],
            federal: None,
            state: None,
        };
        let solve = solve_natural(
            row(&inputs),
            &[bindings.se_wages],
            bindings.wages,
            config(160000.0, 164000.0, "162000", u64::MAX),
        );
        assert_eq!(solve.result.ok().unwrap().candidate(), 162000.0);
        assert_eq!(solve.stats.trials, 3);
        assert_eq!(solve.stats.replays, 1);

        let raw = [
            (bindings.self_employment, amount("40000")),
            (bindings.wages, amount("162000")),
        ];
        let meter = WorkMeter::new(graph.limits, graph.limits.eval_work);
        let se_tax = id("us_schedule_se_L10_se_tax");
        assert_eq!(
            row(&raw)
                .point(&[bindings.se_wages], &meter)
                .ok()
                .unwrap()
                .wire()
                .n,
            "162000"
        );
        // Structural comparison of two routes through the same shipped schedule.
        // The manually installed graph inputs express the declared carrier rule,
        // and neither route supplies an expected tax figure to the other.
        let mut explicit = ExactRuntime::new(&graph, FilingStatus::Single);
        for (name, value) in [
            ("us_1040_L1a_wages", 162000.0),
            ("us_schedule_se_L2_business_profit", 40000.0),
            ("us_schedule_se_L5_w2_ss_wages", 162000.0),
        ] {
            explicit.set_f64(name, value).unwrap();
        }
        let mapped = row(&raw).point(&[se_tax], &meter).ok().unwrap();
        let expected_route = explicit.evaluate(&[se_tax], false).result.unwrap();
        assert_eq!(mapped.wire().n, expected_route[0].wire().n);
        assert_eq!(mapped.wire().d, expected_route[0].wire().d);
    }
}

#[test]
fn candidate_replaces_original_axis_before_ingress() {
    let graph = graph();
    let inputs = [(2, amount("3")), (3, amount("not-an-integer"))];
    let row = || NaturalRow {
        graph: &graph,
        status: FilingStatus::Single,
        inputs: &inputs,
        bindings: bindings(),
        require: &[],
        federal: None,
        state: None,
    };
    let meter = WorkMeter::new(graph.limits, graph.limits.eval_work);
    let malformed = row()
        .point(&[6], &meter)
        .err()
        .unwrap()
        .into_structured()
        .unwrap();
    assert_eq!(malformed.code(), "invalid_scalar");
    assert_eq!(malformed.node, Some(3));
    let result = solve_natural(row(), &[6], 3, config(0.0, 8.0, "7", u64::MAX));
    assert_eq!(result.result.ok().unwrap().candidate(), 4.0);
}

#[test]
fn pilot_rejects_negative_tolerance_strict_mode_and_aliases() {
    let graph = graph();
    let row = || NaturalRow {
        graph: &graph,
        status: FilingStatus::Single,
        inputs: &[],
        bindings: bindings(),
        require: &[],
        federal: None,
        state: None,
    };
    let config = || config(0.0, 8.0, "0", u64::MAX);
    let error = |result: Outcome| {
        assert_eq!(result.stats.trials, 0);
        result.result.err().unwrap().into_structured().unwrap()
    };
    let mut negative = config();
    negative.tolerance = amount("-1");
    assert_eq!(
        error(solve_natural(row(), &[5], 0, negative)).code(),
        "invalid_config"
    );
    let mut strict = config();
    strict.policy = Policy::Strict;
    assert_eq!(
        error(solve_natural(row(), &[5], 0, strict)).code(),
        "invalid_config"
    );
    let mut aliased = row();
    aliased.bindings.wages = aliased.bindings.ordinary_dividends;
    assert_eq!(
        error(solve_natural(aliased, &[5], 3, config())).code(),
        "invalid_axis"
    );
}

#[test]
fn exact_federal_point_and_solve_fan_out_raw_slots() {
    use super::federal::*;
    for year in [2024, 2025] {
        let graph = federal_graph(year).ok().unwrap();
        let id = |name| graph.data.node_id_by_name(name).unwrap();
        let raw = [
            ("w2_income", amount("8")),
            ("self_employment_income", amount("2")),
            ("ordinary_dividends", amount("3")),
            ("qualified_dividends", amount("4")),
        ];
        let details = Details::default();
        let row = FederalRow {
            graph: &graph,
            year,
            routes: fixture_routes(year),
            ms: None,
            formless_outputs: &[],
            status: FilingStatus::Single,
            raw: &raw,
            details: &details,
            require: &[],
        };
        for (axis, outputs, target, original_value) in [
            (
                "w2_income",
                vec![
                    id("us_1040_L1a_wages"),
                    id("us_form_8959_L1_medicare_wages"),
                    id("us_schedule_se_L5_w2_ss_wages"),
                ],
                "18",
                "24",
            ),
            (
                "self_employment_income",
                vec![
                    id("us_schedule_1_L3_business_income"),
                    id("us_schedule_se_L2_business_profit"),
                    id("us_form_8995_L1_qbi_business_1"),
                ],
                "18",
                "6",
            ),
            (
                "ordinary_dividends",
                vec![
                    id("us_1040_L3b_ordinary_dividends"),
                    id("us_form_8960_L2_ordinary_dividends"),
                ],
                "12",
                "8",
            ),
            (
                "qualified_dividends",
                vec![
                    id("us_1040_L3a_qualified_dividends"),
                    id("us_1040_L3b_ordinary_dividends"),
                    id("us_form_8960_L2_ordinary_dividends"),
                ],
                "18",
                "12",
            ),
        ] {
            assert_eq!(
                row.point(&outputs, u64::MAX).ok().unwrap().wire().n,
                original_value
            );
            let outcome = row.solve(&outputs, axis, config(0.0, 12.0, target, u64::MAX));
            assert_eq!(outcome.result.ok().unwrap().candidate(), 6.0);
            assert_eq!(outcome.stats.trials, 3);
            assert_eq!(outcome.stats.replays, 1);
        }
    }
}

fn ratio(n: &str, d: &str) -> Amount {
    Amount::Ratio(RatioText {
        n: n.into(),
        d: d.into(),
    })
}

fn failure_code(failure: Failure) -> String {
    failure.into_structured().unwrap().code().to_string()
}

#[test]
fn exact_federal_split_prepares_each_owner_and_derives_the_household_total() {
    use super::federal::*;
    for year in [2024, 2025] {
        let graph = federal_graph(year).ok().unwrap();
        let id = |name| graph.data.node_id_by_name(name).unwrap();
        let split = Details {
            split: true,
            ..Details::default()
        };
        let raw = [
            ("w2_income", amount("0")),
            ("schedule_se_filer_profit", ratio("-201", "4")),
            ("spouse_self_employment_income", ratio("61", "2")),
            ("schedule_se_ss_wages", amount("4")),
            ("spouse_social_security_wages", amount("5")),
        ];
        let row = FederalRow {
            graph: &graph,
            year,
            routes: fixture_routes(year),
            ms: None,
            formless_outputs: &[],
            status: FilingStatus::MarriedJoint,
            raw: &raw,
            details: &split,
            require: &[],
        };
        let at = |name| match row.point(&[id(name)], u64::MAX) {
            Ok(value) => value.wire(),
            Err(error) => panic!("{name}: {}", failure_code(error)),
        };
        // Each owner's profit, of either sign, reaches only that owner's
        // Schedule SE and Form 8995 line; the household is the exact sum.
        for (name, value) in [
            ("us_schedule_1_L3_business_income", ("-79", "4")),
            ("us_schedule_se_L2_business_profit", ("-201", "4")),
            ("us_form_8995_L1_qbi_business_1", ("-201", "4")),
            ("us_schedule_se_b_L2_business_profit", ("61", "2")),
            ("us_form_8995_L2_qbi_business_2", ("61", "2")),
            ("us_schedule_se_L5_w2_ss_wages", ("4", "1")),
            ("us_schedule_se_b_L5_w2_ss_wages", ("5", "1")),
        ] {
            let wire = at(name);
            assert_eq!((wire.n.as_str(), wire.d.as_str()), value, "{name}");
        }

        let solve = |outputs: &[NodeId], axis, lower, upper, target| {
            row.solve(outputs, axis, config(lower, upper, target, u64::MAX))
        };
        for (axis, output, lower, upper, target, root) in [
            // The filer's profit moves the derived household total.
            (
                "filer_self_employment_income",
                "us_schedule_1_L3_business_income",
                -41.0,
                0.0,
                "10",
                -20.5,
            ),
            (
                "spouse_self_employment_income",
                "us_schedule_1_L3_business_income",
                0.0,
                60.5,
                "-20",
                30.25,
            ),
            (
                "spouse_self_employment_income",
                "us_form_8995_L2_qbi_business_2",
                -60.0,
                0.0,
                "-30",
                -30.0,
            ),
            (
                "filer_social_security_wages",
                "us_schedule_se_L5_w2_ss_wages",
                0.0,
                12.0,
                "6",
                6.0,
            ),
            (
                "spouse_social_security_wages",
                "us_schedule_se_b_L5_w2_ss_wages",
                0.0,
                12.0,
                "6",
                6.0,
            ),
        ] {
            let outcome = solve(&[id(output)], axis, lower, upper, target);
            assert_eq!(outcome.result.ok().unwrap().candidate(), root, "{axis}");
        }

        // A negative covered-wage candidate is refused on both owners' axes.
        for (axis, output) in [
            (
                "filer_social_security_wages",
                "us_schedule_se_L5_w2_ss_wages",
            ),
            (
                "spouse_social_security_wages",
                "us_schedule_se_b_L5_w2_ss_wages",
            ),
        ] {
            let outcome = solve(&[id(output)], axis, -12.0, 0.0, "-6");
            assert_eq!(
                failure_code(outcome.result.err().unwrap()),
                "invalid_scalar",
                "{axis}"
            );
        }

        // The household and the preparation's own routes are never axes.
        for axis in [
            "self_employment_income",
            "schedule_se_filer_profit",
            "schedule_se_ss_wages",
        ] {
            let outcome = solve(&[id("us_1040_L11_agi")], axis, 0.0, 12.0, "6");
            assert_eq!(outcome.stats.trials, 0, "{axis}");
            assert_eq!(
                failure_code(outcome.result.err().unwrap()),
                "invalid_axis",
                "{axis}"
            );
        }

        // Negative covered wages are refused as raw amounts, and a household
        // total sent with the pair is refused rather than replaced.
        let agi = id("us_1040_L11_agi");
        for refused in [
            ("schedule_se_ss_wages", amount("-1"), "invalid_scalar"),
            (
                "spouse_social_security_wages",
                amount("-1"),
                "invalid_scalar",
            ),
            (
                "self_employment_income",
                ratio("-79", "4"),
                "invalid_config",
            ),
            ("self_employment_income", amount("0"), "invalid_config"),
        ] {
            let (field, value, code) = refused;
            let mut raw = vec![
                ("schedule_se_filer_profit", ratio("-201", "4")),
                ("spouse_self_employment_income", ratio("61", "2")),
            ];
            raw.retain(|(name, _)| *name != field);
            raw.push((field, value));
            let row = FederalRow { raw: &raw, ..row };
            assert_eq!(
                failure_code(row.point(&[agi], u64::MAX).err().unwrap()),
                code,
                "{field}"
            );
        }

        // Only a joint return splits.
        let single = FederalRow {
            status: FilingStatus::Single,
            ..row
        };
        assert_eq!(
            failure_code(single.point(&[agi], u64::MAX).err().unwrap()),
            "invalid_config"
        );
    }
}

#[test]
fn exact_federal_unsplit_keeps_the_legacy_fan_out_and_refuses_owner_fields() {
    use super::federal::*;
    for year in [2024, 2025] {
        let graph = federal_graph(year).ok().unwrap();
        let id = |name| graph.data.node_id_by_name(name).unwrap();
        let details = Details::default();
        let raw = [
            ("w2_income", amount("8")),
            ("self_employment_income", amount("-7")),
        ];
        let row = FederalRow {
            graph: &graph,
            year,
            routes: fixture_routes(year),
            ms: None,
            formless_outputs: &[],
            status: FilingStatus::MarriedJoint,
            raw: &raw,
            details: &details,
            require: &[],
        };
        for (name, value) in [
            ("us_schedule_1_L3_business_income", "-7"),
            ("us_schedule_se_L2_business_profit", "-7"),
            ("us_form_8995_L1_qbi_business_1", "-7"),
            ("us_schedule_se_b_L2_business_profit", "0"),
            ("us_form_8995_L2_qbi_business_2", "0"),
            ("us_schedule_se_b_L5_w2_ss_wages", "0"),
        ] {
            assert_eq!(
                row.point(&[id(name)], u64::MAX).ok().unwrap().wire().n,
                value,
                "{name}"
            );
        }
        let outcome = row.solve(
            &[id("us_schedule_se_L2_business_profit")],
            "self_employment_income",
            config(0.0, 12.0, "6", u64::MAX),
        );
        assert_eq!(outcome.result.ok().unwrap().candidate(), 6.0);

        // Outside the split the owner routes are zero placeholders: never an
        // axis, and never a raw input, whatever the sign or value.
        let agi = id("us_1040_L11_agi");
        for axis in [
            "filer_self_employment_income",
            "spouse_self_employment_income",
            "filer_social_security_wages",
            "spouse_social_security_wages",
            "schedule_se_filer_profit",
            "schedule_se_ss_wages",
        ] {
            let outcome = row.solve(&[agi], axis, config(0.0, 12.0, "6", u64::MAX));
            assert_eq!(outcome.stats.trials, 0, "{axis}");
            assert_eq!(
                failure_code(outcome.result.err().unwrap()),
                "invalid_axis",
                "{axis}"
            );
        }
        // A zero placeholder is accepted and ignored; any other value of an
        // owner field is refused, of either sign.
        let profit = id("us_schedule_se_L2_business_profit");
        for field in [
            "schedule_se_filer_profit",
            "spouse_self_employment_income",
            "schedule_se_ss_wages",
            "spouse_social_security_wages",
        ] {
            let zero = [
                ("self_employment_income", amount("-7")),
                (field, amount("0")),
            ];
            let row = FederalRow { raw: &zero, ..row };
            assert_eq!(
                row.point(&[profit], u64::MAX).ok().unwrap().wire().n,
                "-7",
                "{field}"
            );
            for value in ["1", "-1"] {
                let raw = [(field, amount(value))];
                let row = FederalRow { raw: &raw, ..row };
                assert_eq!(
                    failure_code(row.point(&[agi], u64::MAX).err().unwrap()),
                    "invalid_config",
                    "{field}={value}"
                );
            }
        }
    }
}

#[test]
fn federal_itemized_difference_retains_precision_and_validates_raw_admission() {
    use super::federal::*;
    let graph = federal_graph(2024).ok().unwrap();
    let difference = graph
        .data
        .node_id_by_name("us_form_6251_ItemizedAmtDifference")
        .unwrap();
    let details = Details {
        itemized: Some(Itemized {
            regular: amount("9007199254740993"),
            amt: amount("9007199254740992"),
        }),
        ..Details::default()
    };
    let row = FederalRow {
        graph: &graph,
        year: 2024,
        routes: fixture_routes(2024),
        ms: None,
        formless_outputs: &[],
        status: FilingStatus::Single,
        raw: &[],
        details: &details,
        require: &[],
    };
    assert_eq!(
        row.point(&[difference], u64::MAX).ok().unwrap().wire().n,
        "1"
    );
    assert_eq!(
        row.solve(&[difference], "w2_income", config(0.0, 4.0, "1", u64::MAX))
            .result
            .ok()
            .unwrap()
            .candidate(),
        0.0
    );
    let age = graph.data.node_id_by_name("us_1040_Filer65").unwrap();
    let pre_schedule_1a_zero = [("qualified_tips", amount("0"))];
    let old_year = FederalRow {
        raw: &pre_schedule_1a_zero,
        ..row
    };
    assert_eq!(old_year.point(&[age], u64::MAX).ok().unwrap().wire().n, "0");
    let wage = graph.data.node_id_by_name("us_1040_L1a_wages").unwrap();
    let outcome = row.solve(
        &[wage, difference],
        "w2_income",
        config(0.0, 12.0, "7", u64::MAX),
    );
    assert_eq!(outcome.result.ok().unwrap().candidate(), 6.0);
    assert_eq!(outcome.stats.replays, 1);
    for (raw, year) in [
        (&[("qualified_tips", amount("1"))][..], 2024),
        (&[("unknown", amount("0"))][..], 2024),
        (&[][..], 2023),
    ] {
        assert!(FederalRow { raw, year, ..row }
            .point(&[difference], u64::MAX)
            .is_err());
    }
}

#[test]
fn federal_binder_keeps_fixed_selectors_counts_and_eic_refusal() {
    use super::federal::*;
    let graph = federal_graph(2025).ok().unwrap();
    let id = |name| graph.data.node_id_by_name(name).unwrap();
    let details = Details {
        dependents: 3,
        ctc_dependents: Some(1),
        eic_eligible: Some(true),
        deduction_choice: -1,
        filer_65: true,
        sstb: true,
        ..Details::default()
    };
    let row = FederalRow {
        graph: &graph,
        year: 2025,
        routes: fixture_routes(2025),
        ms: None,
        formless_outputs: &[],
        status: FilingStatus::Single,
        raw: &[],
        details: &details,
        require: &[],
    };
    for (name, value) in [
        ("us_1040_DeductionChoice", "-1"),
        ("us_1040_Filer65", "1"),
        ("us_form_8995_A_SSTB", "1"),
        ("us_form_8812_L1_num_qualifying_children", "1"),
        ("us_form_8812_L3_num_other_dependents", "2"),
    ] {
        assert_eq!(
            row.point(&[id(name)], u64::MAX).ok().unwrap().wire().n,
            value
        );
    }
    let eic = id("us_schedule_eic_EITC");
    let refused = row.solve(&[eic], "w2_income", config(0.0, 10.0, "0", u64::MAX));
    assert_eq!(refused.stats.trials, 0);
    let error = refused.result.err().unwrap().into_structured().unwrap();
    assert_eq!(error.code(), "required_fact");
    assert_eq!(error.identifier.as_deref(), Some("num_eitc_children"));

    let supplied = Details {
        eic_children: Some(2),
        eic_eligible: Some(true),
        ..Details::default()
    };
    let supplied = FederalRow {
        details: &supplied,
        ..row
    };
    assert_eq!(
        supplied
            .point(&[id("us_schedule_eic_NUM_QC")], u64::MAX)
            .ok()
            .unwrap()
            .wire()
            .n,
        "2"
    );
    assert_eq!(
        supplied
            .point(&[id("us_schedule_eic_ELIGIBLE")], u64::MAX)
            .ok()
            .unwrap()
            .wire()
            .n,
        "1"
    );
}

#[test]
fn ms_state_recipe_uses_prepared_carrier_and_original_presence() {
    use super::state_recipe::{Carrier, StateRecipe};

    let graph = super::federal::federal_graph(2024).ok().unwrap();
    let id = |name| graph.data.node_id_by_name(name).unwrap();
    let source = id("us_1040_L3b_ordinary_dividends");
    let target = id("ms_80105_L44_dividend_income");
    let axis = id("us_1040_L3a_qualified_dividends");
    let recipe = |supplied| StateRecipe {
        conditional: Vec::new(),
        carriers: vec![Carrier {
            source,
            target,
            supplied,
        }],
    };
    let meter = WorkMeter::new(graph.limits, graph.limits.eval_work);
    for (prepared, supplied, varied, expected) in [
        (None, false, None, None),
        (Some(Exact::zero()), false, Some(axis), None),
        (Some(Exact::one()), false, Some(axis), Some("1")),
        (Some(Exact::zero()), true, Some(axis), Some("0")),
        (Some(Exact::zero()), false, Some(source), Some("0")),
    ] {
        let mut values = HashMap::new();
        values.extend(prepared.map(|value| (source, value)));
        recipe(supplied)
            .apply(&graph, &mut values, varied, &meter)
            .ok()
            .unwrap();
        assert_eq!(
            values.get(&target).map(|value| value.wire().n),
            expected.map(str::to_owned)
        );
    }

    let mut values = HashMap::from([(source, Exact::one())]);
    let exhausted = WorkMeter::new(graph.limits, 0);
    let error = recipe(false)
        .apply(&graph, &mut values, Some(axis), &exhausted)
        .err()
        .unwrap()
        .into_structured()
        .unwrap();
    assert_eq!(error.code(), "resource_limit");
    assert_eq!(error.node, Some(target));
    assert!(!values.contains_key(&target));
}

#[test]
fn ms_state_recipe_checks_native_setter_and_collision() {
    use super::state_recipe::{Carrier, StateRecipe};

    let graph = super::federal::federal_graph(2024).ok().unwrap();
    let id = |name| graph.data.node_id_by_name(name).unwrap();
    let source = id("us_1040_L3b_ordinary_dividends");
    let target = id("ms_80105_HeadOfFamilyEligible");
    let recipe = StateRecipe {
        conditional: Vec::new(),
        carriers: vec![Carrier {
            source,
            target,
            supplied: true,
        }],
    };
    let meter = WorkMeter::new(graph.limits, graph.limits.eval_work);
    let two = Exact::one()
        .add(
            &Exact::one(),
            OperationSite {
                node: source,
                meter: Some(&meter),
            },
        )
        .unwrap();
    let mut invalid = HashMap::from([(source, two)]);
    let error = recipe
        .apply(&graph, &mut invalid, None, &meter)
        .err()
        .unwrap()
        .into_structured()
        .unwrap();
    assert_eq!(error.code(), "fact_value_domain");
    assert!(!invalid.contains_key(&target));

    let mut preexisting = HashMap::from([(source, Exact::one()), (target, Exact::zero())]);
    let error = recipe
        .apply(&graph, &mut preexisting, None, &meter)
        .err()
        .unwrap()
        .into_structured()
        .unwrap();
    assert_eq!(error.code(), "invalid_config");
    assert_eq!(preexisting[&target].wire().n, "0");
}

#[test]
fn ms_state_recipe_runs_in_shared_point_candidate_and_replay() {
    use super::state_recipe::{Carrier, StateRecipe};

    let graph = super::federal::federal_graph(2024).ok().unwrap();
    let id = |name| graph.data.node_id_by_name(name).unwrap();
    let bindings = Bindings {
        wages: id("us_1040_L1a_wages"),
        self_employment: id("us_schedule_se_L2_business_profit"),
        qualified_dividends: id("us_1040_L3a_qualified_dividends"),
        ordinary_dividends: id("us_1040_L3b_ordinary_dividends"),
        se_wages: id("us_schedule_se_L5_w2_ss_wages"),
        filer_profit: None,
        spouse_profit: None,
    };
    let output = id("ms_80105_L44_dividend_income");
    let recipe = StateRecipe {
        conditional: Vec::new(),
        carriers: vec![Carrier {
            source: bindings.ordinary_dividends,
            target: output,
            supplied: true,
        }],
    };
    let inputs = [
        (bindings.ordinary_dividends, amount("2")),
        (bindings.qualified_dividends, amount("10")),
    ];
    let row = || NaturalRow {
        graph: &graph,
        status: FilingStatus::Single,
        inputs: &inputs,
        bindings,
        require: &[],
        federal: None,
        state: Some(&recipe),
    };

    let meter = WorkMeter::new(graph.limits, graph.limits.eval_work);
    assert_eq!(row().point(&[output], &meter).ok().unwrap().wire().n, "10");
    let solve = |work| {
        solve_natural(
            row(),
            &[output],
            bindings.qualified_dividends,
            config(-0.0, 4.0, "2", work),
        )
    };
    let result = solve(u64::MAX);
    assert_eq!(result.result.ok().unwrap().bits, (-0.0f64).to_bits());
    assert_eq!(result.stats.replays, 1);
    let failed = solve(result.stats.work_before_replay.unwrap());
    let error = failed.result.err().unwrap().into_structured().unwrap();
    assert_eq!(error.code(), "resource_limit");
    assert_eq!(error.stage, ErrorStage::Replay);
}

#[cfg(feature = "python")]
#[test]
fn ms_immutable_binding_rejects_duplicate_targets_with_absent_sources() {
    use super::{federal::*, ms_natural::*};

    let source = include_str!("../../../../../src/tenforty/forms/us_tax_graph_2024.json");
    let graph = federal_graph(2024).ok().unwrap();
    let mut form = super::qa::authenticated_ms_form(source, 2024).ok().unwrap();
    let declarations = form["facts"].as_array_mut().unwrap();
    let wages = declarations
        .iter()
        .find(|fact| fact["concept"] == "wages")
        .unwrap()
        .clone();
    declarations.push(wages);
    let output = graph.data.node_id_by_name("us_1040_L1a_wages").unwrap();
    let duplicate = graph.data.node_id_by_name("ms_80105_L38_wages").unwrap();
    let context = MsContext {
        form: &form,
        inputs: &MsInputs {
            supplied: vec![],
            naturals: vec![],
            facts: vec![],
        },
    };
    let row = FederalRow {
        graph: &graph,
        year: 2024,
        status: FilingStatus::Single,
        raw: &[],
        details: &Details::default(),
        require: &[],
        routes: fixture_routes(2024),
        ms: Some(&context),
        formless_outputs: &[],
    };

    let outcome = row.solve(&[output], "w2_income", config(0.0, 4.0, "0", u64::MAX));
    assert_eq!(outcome.stats.trials, 0);
    let error = outcome.result.err().unwrap().into_structured().unwrap();
    assert_eq!(error.code(), "invalid_config");
    assert_eq!(error.stage, ErrorStage::Prepare);
    assert_eq!(error.node, Some(duplicate));
}

#[test]
fn natural_direction_se_activation_has_displaced_limit_and_signed_axis() {
    use super::natural_direction::Direction;

    let graph = graph();
    let inputs = [(0, amount("10"))];
    let row = NaturalRow {
        graph: &graph,
        status: FilingStatus::Single,
        inputs: &inputs,
        bindings: bindings(),
        require: &[],
        federal: None,
        state: None,
    };
    for sign in [Direction::Positive, Direction::Negative] {
        let meter = WorkMeter::new(graph.limits, graph.limits.eval_work);
        let result = row.prepare_direction(1, sign, &meter).ok().unwrap();
        assert_eq!(result.point.inputs[&4].wire().n, "0");
        assert_eq!(result.sides[&4].limit.wire().n, "10");
        assert_eq!(result.sides[&4].slope, 0);
        assert!(result.sides[&4].present);
        assert!(!result.point.inputs.contains_key(&1));
        assert_eq!(result.sides[&1].slope, sign.unit());
    }

    let inputs = [(0, amount("10")), (1, amount("2"))];
    let active = NaturalRow {
        inputs: &inputs,
        ..row
    };
    let meter = WorkMeter::new(graph.limits, graph.limits.eval_work);
    let direction = active
        .prepare_direction(0, Direction::Positive, &meter)
        .ok()
        .unwrap();
    assert_eq!(direction.sides[&4].limit.wire().n, "10");
    assert_eq!(direction.sides[&4].slope, 1);

    let joint = NaturalRow {
        status: FilingStatus::MarriedJoint,
        ..active
    };
    let direction = joint
        .prepare_direction(0, Direction::Positive, &meter)
        .ok()
        .unwrap();
    assert_eq!(direction.point.inputs[&4].wire().n, "0");
    assert!(!direction.sides.contains_key(&4));
}

#[test]
fn natural_direction_dividend_max_uses_the_original_values() {
    use super::natural_direction::Direction::{Negative, Positive};

    let graph = graph();
    for (ordinary, qualified, axis, sign, expected) in [
        ("5", "5", 3, Positive, 1),
        ("5", "5", 3, Negative, 0),
        ("5", "5", 2, Positive, 1),
        ("5", "5", 2, Negative, 0),
        ("2", "5", 3, Positive, 0),
        ("2", "5", 2, Negative, -1),
        ("5", "2", 2, Positive, 0),
        ("5", "2", 3, Negative, -1),
    ] {
        let inputs = [(2, amount(qualified)), (3, amount(ordinary))];
        let row = NaturalRow {
            graph: &graph,
            status: FilingStatus::Single,
            inputs: &inputs,
            bindings: bindings(),
            require: &[],
            federal: None,
            state: None,
        };
        let meter = WorkMeter::new(graph.limits, graph.limits.eval_work);
        let result = row.prepare_direction(axis, sign, &meter).ok().unwrap();
        assert_eq!(result.point.inputs[&3].wire().n, "5");
        assert_eq!(result.sides.get(&3).map_or(0, |side| side.slope), expected);
    }
}

#[test]
fn natural_direction_routes_all_authenticated_federal_wage_copies_once() {
    use super::federal::*;
    use super::natural_direction::Direction;

    let graph = federal_graph(2025).ok().unwrap();
    let details = Details {
        eic_eligible: Some(false),
        ..Details::default()
    };
    let inputs = [
        ("w2_income", amount("10")),
        ("self_employment_income", amount("2")),
    ];
    let routes = fixture_routes(2025);
    let row = FederalRow {
        graph: &graph,
        year: 2025,
        status: FilingStatus::Single,
        raw: &inputs,
        details: &details,
        require: &[],
        routes,
        ms: None,
        formless_outputs: &[],
    };
    let wage_routes = &routes["w2_income"];
    assert!(wage_routes.len() > 1);
    let outputs = wage_routes
        .iter()
        .map(|name| graph.data.node_id_by_name(name).unwrap())
        .collect::<Vec<_>>();
    let meter = WorkMeter::new(graph.limits, graph.limits.eval_work);
    row.with_prepared_direction(
        &outputs,
        "w2_income",
        Direction::Positive,
        &meter,
        |result| {
            for &id in &outputs {
                assert_eq!(result.sides[&id].slope, 1);
                assert_eq!(result.sides[&id].limit.wire().n, "10");
            }
            let values = result
                .query(&outputs, DirectionalMode::True, &meter)
                .ok()
                .unwrap();
            assert_eq!(values.len(), outputs.len());
            for value in values {
                assert_eq!(value.point.wire().n, "10");
                let germ = value.germ.unwrap();
                assert_eq!(germ.limit.wire().n, "10");
                assert_eq!(germ.tangent.unwrap().wire().n, "1");
            }
        },
    )
    .ok()
    .unwrap();
}

#[test]
fn natural_direction_ms_presence_and_constant_require() {
    use super::natural_direction::Direction::{Negative, Positive};
    use super::state_recipe::{Carrier, StateRecipe};
    use crate::fact::{Comparison, ComparisonOp, IntegerExpr};
    use crate::graph::Invariant;

    let mut graph = super::federal::federal_graph(2025).ok().unwrap();
    let id = |name| graph.data.node_id_by_name(name).unwrap();
    let bind = Bindings {
        wages: id("us_1040_L1a_wages"),
        self_employment: id("us_schedule_se_L2_business_profit"),
        qualified_dividends: id("us_1040_L3a_qualified_dividends"),
        ordinary_dividends: id("us_1040_L3b_ordinary_dividends"),
        se_wages: id("us_schedule_se_L5_w2_ss_wages"),
        filer_profit: None,
        spouse_profit: None,
    };
    let target = id("ms_80105_L44_dividend_income");
    let count = id("ms_80105_Dependents");
    let head = id("ms_80105_HeadOfFamilyEligible");
    graph.data.invariants.push(Invariant::Require {
        id: "test_guard".into(),
        owner: "test".into(),
        statuses: vec![FilingStatus::Single],
        when_present: vec![target],
        when_true: vec![],
        predicates: vec![Comparison {
            op: ComparisonOp::Eq,
            left: IntegerExpr::Node { node: target },
            right: IntegerExpr::Integer { value: 0 },
        }],
        message: "Guarded point must equal zero.".into(),
    });

    graph.data.invariants.push(Invariant::Require {
        id: "test_false_guard".into(),
        owner: "test".into(),
        statuses: vec![FilingStatus::Single],
        when_present: vec![],
        when_true: vec![head],
        predicates: vec![Comparison {
            op: ComparisonOp::Eq,
            left: IntegerExpr::Node { node: target },
            right: IntegerExpr::Integer { value: 1 },
        }],
        message: "This predicate must remain inactive.".into(),
    });

    let recipe = StateRecipe {
        conditional: Vec::new(),
        carriers: vec![Carrier {
            source: bind.ordinary_dividends,
            target,
            supplied: false,
        }],
    };
    let row = NaturalRow {
        graph: &graph,
        status: FilingStatus::Single,
        inputs: &[],
        bindings: bind,
        require: &[],
        federal: None,
        state: Some(&recipe),
    };
    let meter = WorkMeter::new(graph.limits, graph.limits.eval_work);
    let right = row
        .prepare_direction(bind.qualified_dividends, Positive, &meter)
        .ok()
        .unwrap();
    assert!(!right.point.inputs.contains_key(&target));
    assert!(right.sides[&target].present);
    assert_eq!(right.sides[&target].limit.wire().n, "0");
    assert_eq!(right.sides[&target].slope, 1);
    let left = row
        .prepare_direction(bind.qualified_dividends, Negative, &meter)
        .ok()
        .unwrap();
    assert!(!left.sides.contains_key(&target));

    let checked = NaturalRow {
        require: &["test_guard"],
        ..row
    };
    let error = checked
        .prepare_direction(bind.qualified_dividends, Positive, &meter)
        .err()
        .unwrap()
        .into_structured()
        .unwrap();
    assert_eq!(error.code(), "unresolved_side");
    assert_eq!(error.identifier.as_deref(), Some("test_guard"));
    assert_eq!(error.node, Some(target));
    assert!(checked
        .prepare_direction(bind.qualified_dividends, Negative, &meter)
        .is_ok());

    let explicit = StateRecipe {
        conditional: Vec::new(),
        carriers: vec![Carrier {
            supplied: true,
            ..recipe.carriers[0]
        }],
    };
    let inputs = [(bind.ordinary_dividends, amount("0"))];
    let checked_zero = NaturalRow {
        inputs: &inputs,
        state: Some(&explicit),
        ..checked
    };
    let stable_meter = WorkMeter::new(graph.limits, graph.limits.eval_work);
    let fixed = checked_zero
        .prepare_direction(bind.qualified_dividends, Negative, &stable_meter)
        .ok()
        .unwrap();
    assert!(fixed.point.inputs.contains_key(&target));
    assert!(!fixed.sides.contains_key(&target));
    let tight_meter = WorkMeter::new(graph.limits, stable_meter.spent() - 1);
    let error = checked_zero
        .prepare_direction(bind.qualified_dividends, Negative, &tight_meter)
        .err()
        .unwrap()
        .into_structured()
        .unwrap();
    assert_eq!(error.code(), "resource_limit");
    assert_eq!(error.stage, ErrorStage::Invariant);
    assert_eq!(error.identifier.as_deref(), Some("test_guard"));

    let error = checked_zero
        .prepare_direction(bind.qualified_dividends, Positive, &meter)
        .err()
        .unwrap()
        .into_structured()
        .unwrap();
    assert_eq!(error.code(), "unresolved_side");
    assert_eq!(error.identifier.as_deref(), Some("test_guard"));

    let false_guard_inputs = [(head, amount("0"))];
    let skipped = NaturalRow {
        inputs: &false_guard_inputs,
        require: &["test_false_guard"],
        ..row
    };
    assert!(skipped
        .prepare_direction(bind.qualified_dividends, Positive, &meter)
        .is_ok());

    let nonzero = [(bind.ordinary_dividends, amount("1"))];
    let failing_point = NaturalRow {
        inputs: &nonzero,
        ..checked_zero
    };
    let error = failing_point
        .prepare_direction(bind.ordinary_dividends, Positive, &meter)
        .err()
        .unwrap()
        .into_structured()
        .unwrap();
    assert_eq!(error.code(), "invariant_failed");
    assert_eq!(error.stage, ErrorStage::Invariant);

    let duplicate = StateRecipe {
        conditional: Vec::new(),
        carriers: vec![recipe.carriers[0], recipe.carriers[0]],
    };
    let collision = NaturalRow {
        state: Some(&duplicate),
        ..row
    };
    let error = collision
        .prepare_direction(bind.qualified_dividends, Negative, &meter)
        .err()
        .unwrap()
        .into_structured()
        .unwrap();
    assert_eq!(error.code(), "invalid_config");
    assert_eq!(error.node, Some(target));

    let taxpayer_agi = graph.data.node_id_by_name("ms_80105_TaxpayerAGI").unwrap();
    for integer_target in [count, taxpayer_agi] {
        let integer_recipe = StateRecipe {
            conditional: Vec::new(),
            carriers: vec![Carrier {
                target: integer_target,
                ..recipe.carriers[0]
            }],
        };
        let invalid = NaturalRow {
            state: Some(&integer_recipe),
            require: &[],
            ..checked_zero
        };
        let error = invalid
            .prepare_direction(bind.qualified_dividends, Positive, &meter)
            .err()
            .unwrap()
            .into_structured()
            .unwrap();
        assert_eq!(error.code(), "unresolved_side");
        assert_eq!(error.node, Some(integer_target));
    }
}

#[test]
fn natural_direction_proves_a_computed_require_operand_with_constant_sources() {
    use super::natural_direction::Direction;
    use crate::fact::{Comparison, ComparisonOp, IntegerExpr};
    use crate::graph::Invariant;

    // Node 7 rounds wages, which do not move when self-employment income does
    // (axis 1); the closure of node 5 = 1 + 4 does move. One Require each.
    let mut graph = ExactGraph::load(
        r#"{
      "meta": {"schema_version": 2},
      "nodes": {
        "0": {"id": 0, "op": {"type": "input"}},
        "1": {"id": 1, "op": {"type": "input"}},
        "2": {"id": 2, "op": {"type": "input"}},
        "3": {"id": 3, "op": {"type": "input"}},
        "4": {"id": 4, "op": {"type": "input"}},
        "5": {"id": 5, "op": {"type": "add", "left": 1, "right": 4}},
        "6": {"id": 6, "op": {"type": "add", "left": 2, "right": 3}},
        "7": {"id": 7, "op": {"type": "tax_table_quantize", "arg": 0,
              "step": {"n": "1", "d": "1"}, "output_offset": {"n": "0", "d": "1"},
              "mode": "round"}}
      },
      "outputs": [4, 5, 6, 7]
    }"#,
        ExactLimits::default(),
    )
    .unwrap();
    for (id, node) in [("constant", 7), ("moving", 5)] {
        graph.data.invariants.push(Invariant::Require {
            id: id.into(),
            owner: "test".into(),
            statuses: vec![FilingStatus::Single],
            when_present: vec![],
            when_true: vec![],
            predicates: vec![Comparison {
                op: ComparisonOp::Le,
                left: IntegerExpr::Integer { value: 0 },
                right: IntegerExpr::Node { node },
            }],
            message: "Expected a nonnegative operand.".into(),
        });
    }
    let inputs = [(0, amount("10"))];
    let row = |require| NaturalRow {
        graph: &graph,
        status: FilingStatus::Single,
        inputs: &inputs,
        bindings: bindings(),
        require,
        federal: None,
        state: None,
    };
    let meter = WorkMeter::new(graph.limits, graph.limits.eval_work);
    assert!(row(&["constant"])
        .prepare_direction(1, Direction::Positive, &meter)
        .is_ok());
    let error = row(&["constant", "moving"])
        .prepare_direction(1, Direction::Positive, &meter)
        .err()
        .unwrap()
        .into_structured()
        .unwrap();
    assert_eq!(error.code(), "unresolved_side");
    assert_eq!(error.identifier.as_deref(), Some("moving"));
    assert_eq!(error.node, Some(5));
}

#[test]
fn natural_direction_computed_require_operand_stays_outside_constant_proof() {
    use super::natural_direction::Direction;
    use crate::fact::{Comparison, ComparisonOp, IntegerExpr};
    use crate::graph::Invariant;

    let mut graph = graph();
    graph.data.invariants.push(Invariant::Require {
        id: "computed".into(),
        owner: "test".into(),
        statuses: vec![FilingStatus::Single],
        when_present: vec![],
        when_true: vec![],
        predicates: vec![Comparison {
            op: ComparisonOp::Eq,
            left: IntegerExpr::Node { node: 5 },
            right: IntegerExpr::Integer { value: 0 },
        }],
        message: "Expected zero at the point.".into(),
    });
    let row = NaturalRow {
        graph: &graph,
        status: FilingStatus::Single,
        inputs: &[],
        bindings: bindings(),
        require: &["computed"],
        federal: None,
        state: None,
    };
    let meter = WorkMeter::new(graph.limits, graph.limits.eval_work);
    let error = row
        .prepare_direction(1, Direction::Positive, &meter)
        .err()
        .unwrap()
        .into_structured()
        .unwrap();
    assert_eq!(error.code(), "unresolved_side");
    assert_eq!(error.identifier.as_deref(), Some("computed"));
    assert_eq!(error.node, Some(5));
}

#[cfg(feature = "python")]
#[test]
fn natural_direction_authenticated_ms_joint_checks_point_before_ownership_refusal() {
    use super::natural_direction::Direction;
    use super::{federal::*, ms_natural::*};

    let graph = federal_graph(2025).ok().unwrap();
    let source = include_str!("../../../../../src/tenforty/forms/us_tax_graph_2025.json");
    let form = super::qa::authenticated_ms_form(source, 2025).ok().unwrap();
    let output = graph
        .data
        .node_id_by_name("ms_80105_L21_tax_after_credits")
        .unwrap();
    let require = form["invariants"]
        .as_array()
        .unwrap()
        .iter()
        .map(|rule| rule["id"].as_str().unwrap())
        .collect::<Vec<_>>();
    let details = Details {
        eic_eligible: Some(false),
        ..Details::default()
    };
    let raw = [("w2_income", amount("10"))];
    let f64_amount = |value: f64| Amount::F64 {
        bits: format!("{:016x}", value.to_bits()),
    };
    for (taxpayer, expected, identifier) in [
        (1.0, "invariant_failed", "ms_agi_fact_consistency"),
        (10.0, "planning_needs_owner", "ms_perturbation_ownership"),
    ] {
        let inputs = MsInputs {
            supplied: vec!["w2_income".into()],
            naturals: vec![],
            facts: vec![
                ("ms_80105_TaxpayerAGI".into(), f64_amount(taxpayer)),
                ("ms_80105_SpouseAGI".into(), f64_amount(0.0)),
            ],
        };
        let context = MsContext {
            form: &form,
            inputs: &inputs,
        };
        let row = FederalRow {
            graph: &graph,
            year: 2025,
            status: FilingStatus::MarriedJoint,
            raw: &raw,
            details: &details,
            require: &require,
            routes: fixture_routes(2025),
            ms: Some(&context),
            formless_outputs: &[],
        };
        let meter = WorkMeter::new(graph.limits, graph.limits.eval_work);
        let error = row
            .with_prepared_direction(&[output], "w2_income", Direction::Positive, &meter, |_| {
                panic!("an unowned joint perturbation must not yield a certificate")
            })
            .err()
            .unwrap()
            .into_structured()
            .unwrap();
        assert_eq!(error.code(), expected);
        assert_eq!(error.identifier.as_deref(), Some(identifier));
    }
}

#[test]
fn natural_direction_composition_keeps_point_limit_and_right_slope_distinct() {
    use super::natural_direction::Direction;

    let graph = graph();
    let inputs = [(0, amount("10"))];
    let row = NaturalRow {
        graph: &graph,
        status: FilingStatus::Single,
        inputs: &inputs,
        bindings: bindings(),
        require: &[],
        federal: None,
        state: None,
    };
    let outputs = [4, 5];
    let meter = WorkMeter::new(graph.limits, graph.limits.eval_work);
    let prepared = row
        .prepare_direction(1, Direction::Positive, &meter)
        .ok()
        .unwrap();
    let preparation_work = meter.spent();
    let values = prepared
        .query(&outputs, DirectionalMode::True, &meter)
        .ok()
        .unwrap();
    // SE wage carrier: 0 at the point and 10 throughout the right side.
    // Sum with the SE axis: 0 at the point and 10+h on the right side.
    for (value, expected_slope) in values.iter().zip(["0", "1"]) {
        assert_eq!(value.point.wire().n, "0");
        let germ = value.germ.as_ref().unwrap();
        assert_eq!(germ.limit.wire().n, "10");
        assert_eq!(germ.tangent.as_ref().unwrap().wire().n, expected_slope);
    }
    assert!(meter.spent() > preparation_work);

    let exhausted = WorkMeter::new(graph.limits, preparation_work);
    let prepared = row
        .prepare_direction(1, Direction::Positive, &exhausted)
        .ok()
        .unwrap();
    let error = prepared
        .query(&outputs, DirectionalMode::True, &exhausted)
        .err()
        .unwrap()
        .into_structured()
        .unwrap();
    assert_eq!(error.code(), "resource_limit");
}

#[cfg(feature = "python")]
#[test]
fn natural_direction_composes_authenticated_ms_dividend_presence() {
    use super::natural_direction::Direction;
    use super::{federal::*, ms_natural::*};

    let graph = federal_graph(2025).ok().unwrap();
    let source = include_str!("../../../../../src/tenforty/forms/us_tax_graph_2025.json");
    let form = super::qa::authenticated_ms_form(source, 2025).ok().unwrap();
    let target = graph
        .data
        .node_id_by_name("ms_80105_L44_dividend_income")
        .unwrap();
    let require = form["invariants"]
        .as_array()
        .unwrap()
        .iter()
        .map(|rule| rule["id"].as_str().unwrap())
        .collect::<Vec<_>>();
    let context = MsContext {
        form: &form,
        inputs: &MsInputs {
            supplied: vec!["qualified_dividends".into()],
            naturals: vec![],
            facts: vec![],
        },
    };
    let raw = [("qualified_dividends", amount("0"))];
    let details = Details {
        eic_eligible: Some(false),
        ..Details::default()
    };
    let row = FederalRow {
        graph: &graph,
        year: 2025,
        status: FilingStatus::Single,
        raw: &raw,
        details: &details,
        require: &require,
        routes: fixture_routes(2025),
        ms: Some(&context),
        formless_outputs: &[],
    };
    let meter = WorkMeter::new(graph.limits, graph.limits.eval_work);
    let outputs = [target];
    row.with_prepared_direction(
        &outputs,
        "qualified_dividends",
        Direction::Positive,
        &meter,
        |prepared| {
            assert!(!prepared.point.inputs.contains_key(&target));
            assert!(prepared.sides[&target].present);
            let values = prepared
                .query(&outputs, DirectionalMode::True, &meter)
                .ok()
                .unwrap();
            let value = &values[0];
            assert_eq!(value.point.wire().n, "0");
            let germ = value.germ.as_ref().unwrap();
            assert_eq!(germ.limit.wire().n, "0");
            assert_eq!(germ.tangent.as_ref().unwrap().wire().n, "1");
        },
    )
    .ok()
    .unwrap();
}

/// Discovery on the synthetic joint row, whose output 5 is the SE amount itself.
fn discover(seed: f64, lower: f64, upper: f64, target: (&str, &str)) -> Outcome {
    let graph = graph();
    let inputs = [(0, amount("10"))];
    solve_natural(
        NaturalRow {
            graph: &graph,
            status: FilingStatus::MarriedJoint,
            inputs: &inputs,
            bindings: bindings(),
            require: &[],
            federal: None,
            state: None,
        },
        &[5],
        1,
        Config {
            seed,
            target: Amount::Ratio(RatioText {
                n: target.0.into(),
                d: target.1.into(),
            }),
            mode: Mode::Discover,
            max_trials: 2400,
            ..config(lower, upper, "0", u64::MAX)
        },
    )
}

#[test]
fn discovery_probes_outward_then_bisects_the_first_sign_change() {
    // Probes 0, 1, 2, 4, ..., 64 bracket 75/2 in [32, 64]; bisection lands on it.
    let found = discover(0.0, 0.0, 1000.0, ("75", "2"));
    let trial = found.result.ok().unwrap();
    assert_eq!(trial.candidate(), 37.5);
    assert_eq!(found.stats.replays, 1);
    // Above the target the downward side is probed first: 100, 99, 101, 98, ...
    let below = discover(100.0, 0.0, 1000.0, ("3", "1"));
    assert_eq!(below.result.ok().unwrap().candidate(), 3.0);
}

#[test]
fn discovery_keeps_a_side_open_while_steps_are_below_float_spacing() {
    // At 2^60 one ulp is 256: steps 1 to 128 move nothing, which is not the
    // domain edge.
    let seed = 2f64.powi(60);
    let found = discover(seed, 0.0, 2f64.powi(61), ("1152921504606848000", "1"));
    assert_eq!(found.result.ok().unwrap().candidate(), seed + 1024.0);
}

#[test]
fn discovery_reports_no_bracket_after_both_domain_edges() {
    let outcome = discover(3.0, 0.0, 8.0, ("-1", "1"));
    let failure = outcome.result.err().unwrap().into_structured().unwrap();
    assert_eq!(failure.code(), "no_bracket");
    // 3, then 2 and 4, 1 and 5, 0 (edge) and 7, then 8 (edge).
    assert_eq!(outcome.stats.trials, 8);
    assert_eq!(outcome.stats.replays, 0);
}

#[test]
fn cent_discovery_reports_consecutive_cents_and_preserves_binary_search() {
    let graph = graph();
    let runtime = ExactRuntime::new(&graph, FilingStatus::Single);
    let run = |coordinates| {
        let mut settings = config(0.15, 4.0, "0", u64::MAX);
        settings.coordinates = coordinates;
        settings.mode = Mode::Discover;
        settings.target = Amount::Ratio(RatioText {
            n: "229".into(),
            d: "200".into(),
        });
        solve(&runtime, &[4], &[4], settings).result
    };
    let Err(Failure::BracketExhausted(pair)) = run(Coordinates::Cents) else {
        panic!("expected adjacent cents");
    };
    assert_eq!(pair[0].candidate(), 1.14);
    assert_eq!(pair[1].candidate(), 1.15);
    assert_eq!(
        run(Coordinates::Binary64)
            .ok()
            .expect("binary hit")
            .candidate(),
        1.145
    );
}

#[test]
fn cent_midpoint_rounds_down_and_rejects_off_grid_configuration() {
    let cents = Coordinates::Cents;
    assert_eq!(cents.interior(0.0, 0.01), None);
    assert_eq!(
        cents.interior(4_999_999.97, 5_000_000.0),
        Some(4_999_999.98)
    );
    let graph = graph();
    let runtime = ExactRuntime::new(&graph, FilingStatus::Single);
    for (seed, lower, upper) in [
        (0.005, 0.0, 1.0),
        (0.5, 0.001, 1.0),
        (0.5, 0.0, 0.999),
        (0.5, -0.01, 1.0),
        (0.5, 0.0, 5_000_000.01),
    ] {
        let settings = Config {
            seed,
            coordinates: cents,
            ..config(lower, upper, "0", u64::MAX)
        };
        let outcome = solve(&runtime, &[4], &[4], settings);
        assert!(matches!(
            outcome.result,
            Err(Failure::Invalid("invalid_config", _))
        ));
        assert_eq!(outcome.stats.trials, 0);
    }
}

#[test]
fn separate_parent_route_binds_eligibility_or_names_the_next_fact() {
    use super::federal::*;
    let graph = federal_graph(2025).ok().unwrap();
    let eic = graph.data.node_id_by_name("us_schedule_eic_EITC").unwrap();
    let raw = [("w2_income", amount("20000"))];
    let yes = Some(true);
    let no = Some(false);
    for (eligible, children, apart, document, homes, missing, positive) in [
        (None, None, None, None, None, Some("eitc_eligible"), false),
        (
            yes,
            None,
            None,
            None,
            None,
            Some("num_eitc_children"),
            false,
        ),
        (
            yes,
            Some(1),
            None,
            None,
            None,
            Some("apart_last_six_months"),
            false,
        ),
        (
            yes,
            Some(1),
            no,
            None,
            None,
            Some("separation_agreement_or_decree"),
            false,
        ),
        (
            yes,
            Some(1),
            no,
            yes,
            None,
            Some("separate_homes_at_year_end"),
            false,
        ),
        (yes, Some(1), yes, None, None, None, true),
        (yes, Some(1), no, yes, yes, None, true),
        (yes, Some(1), no, no, None, None, false),
        (yes, Some(1), no, None, no, None, false),
        (yes, Some(0), yes, None, None, None, false),
        (no, None, None, None, None, None, false),
    ] {
        let details = Details {
            eic_children: children,
            eic_eligible: eligible,
            apart_last_six_months: apart,
            separation_agreement_or_decree: document,
            separate_homes_at_year_end: homes,
            ..Details::default()
        };
        let row = FederalRow {
            graph: &graph,
            year: 2025,
            routes: fixture_routes(2025),
            ms: None,
            formless_outputs: &[],
            status: FilingStatus::MarriedSeparate,
            raw: &raw,
            details: &details,
            require: &[],
        };
        let result = row.point(&[eic], u64::MAX);
        if let Some(field) = missing {
            let error = result.err().unwrap().into_structured().unwrap();
            assert_eq!(error.code(), "required_fact");
            assert_eq!(error.identifier.as_deref(), Some(field));
        } else {
            assert_eq!(result.ok().unwrap().wire().n != "0", positive);
        }
    }
}

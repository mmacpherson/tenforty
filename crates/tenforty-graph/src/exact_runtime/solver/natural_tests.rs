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
    }
}

fn config(lower: f64, upper: f64, target: &str, work: u64) -> Config {
    Config {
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

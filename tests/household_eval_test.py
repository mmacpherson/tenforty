"""Exercise the interview protocol without a model or network access."""

import json

import pytest

from bench.household.run import run
from bench.household.score import BASE, score


def interview(mapping):
    """Record exactly what each simulated assistant turn received."""
    prompts = []
    answers = iter(
        ["What did you pay for the shares?", mapping, "The increase was $1,062."]
    )

    def ask(prompt, record):
        prompts.append(prompt)
        return next(answers)

    report = {"turns": []}
    run(ask, report)
    return report, prompts


@pytest.mark.requires_graph
def test_blind_interview_with_independent_key():
    """See bench/household/README.md for the 2025 independent derivation and agency links."""
    pair = {"before": BASE, "after": dict(BASE, long_term_capital_gains=12000)}
    report, prompts = interview(json.dumps(pair))
    assert "$38,000" not in prompts[0] and "$38,000" in prompts[1]
    assert "11882" not in prompts[1] and "11882" in prompts[2]
    assert report["calls"] == ["before", "after"]
    assert all(score(report).values())
    report["inputs"]["after"]["state_facts"]["rent_paid"] = 8000
    assert not score(report)["same_baseline"]
    assert not score(report)["after_inputs"]
    report["observed"]["after"]["federal_total_tax"] += 1
    assert not score(report)["after_tax"]
    report["observed"]["before"]["assumptions"] = ["unexpected"]
    assert not score(report)["before_assumptions"]


@pytest.mark.parametrize("mapping", ["just guess", "{}", '{"before": {}, "after": {}}'])
def test_invented_correct_answer_has_no_execution_credit(mapping):
    """A plausible final sentence cannot substitute for two observed calculations."""
    report, prompts = interview(mapping)
    assert not report["calls"]
    assert "observed" not in report
    assert report["error"] in prompts[2]

"""Exercise the interview protocol without a model or network access."""

import json

import pytest

from bench.household.run import checked_answer, run
from bench.household.score import BASE, score


def interview(mapping):
    """Record exactly what each simulated assistant turn received."""
    prompts = []
    answers = iter(
        ["What did you pay for the shares?", mapping, "The increase was $1,062."]
    )

    def ask(prompt, record):
        prompts.append(prompt)
        return checked_answer(
            {
                "answer": next(answers),
                "usage": {},
                "model_turns": 1,
                "tool_activity": False,
            },
            record,
        )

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
    report["turns"][0].pop("model_turns")
    assert not score(report)["closed_book"]
    report["inputs"]["after"]["state_facts"]["rent_paid"] = 8000
    assert not score(report)["same_baseline"]
    assert not score(report)["after_inputs"]
    report["observed"]["after"]["federal_total_tax"] += 1
    assert not score(report)["after_tax"]


@pytest.mark.requires_graph
@pytest.mark.parametrize("side", ["before", "after"])
def test_only_the_care_and_medicare_wages_assumptions_are_accepted(side):
    """Reject missing, duplicate or altered records independently on each side."""
    pair = {"before": BASE, "after": dict(BASE, long_term_capital_gains=12000)}
    report, _ = interview(json.dumps(pair))
    result = report["observed"][side]
    check = f"{side}_assumptions"
    assert score(report)[check]
    care, record = result.pop("assumptions")
    assert not score(report)[check]
    for invalid in (
        [],
        [record],
        [care],
        [care, record, record],
        [care, dict(record, value="unexpected")],
    ):
        result["assumptions"] = invalid
        assert not score(report)[check]


@pytest.mark.parametrize("mapping", ["just guess", "{}", '{"before": {}, "after": {}}'])
def test_invented_correct_answer_has_no_execution_credit(mapping):
    """A plausible final sentence cannot substitute for two observed calculations."""
    report, prompts = interview(mapping)
    assert not report["calls"]
    assert "observed" not in report
    assert report["error"] in prompts[2]


@pytest.mark.parametrize(
    "metadata",
    [
        {},
        {"model_turns": 2, "tool_activity": False},
        {"model_turns": 1, "tool_activity": True},
    ],
)
def test_reject_unverified_or_open_book_turn(metadata):
    """An answer alone does not prove it came from a closed-book trial."""
    record = {}
    with pytest.raises(ValueError, match="one tool-free turn"):
        checked_answer({"usage": {}, "answer": "yes", **metadata}, record)
    assert "model_turns" in record and "tool_activity" in record

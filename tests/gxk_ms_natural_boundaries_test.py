"""Independent private MS natural preparation and replay boundary witnesses.

Assertions concern presence and raw carrier arithmetic, not expected tax values.
"""

import importlib.util
import os
from pathlib import Path

import pytest

from tenforty import state_facts
from tenforty.errors import GraphInputError, GraphResourceError
from tenforty.models import UnsupportedInputError

pytestmark = pytest.mark.skipif(
    "TENFORTY_GXK_QA_LIBRARY" not in os.environ,
    reason="requires private MS natural-solve QA",
)


@pytest.fixture
def qa(monkeypatch):
    """Run the adapter using only the separately compiled QA extension."""
    from tenforty import _exact_federal_qa

    spec = importlib.util.spec_from_file_location(
        "graphlib", Path(os.environ["TENFORTY_GXK_QA_LIBRARY"])
    )
    native = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(native)
    monkeypatch.setattr(
        _exact_federal_qa, "_native", lambda: native._qa_natural_federal
    )
    return _exact_federal_qa.run


def options(status, dependents):
    """One point and a federal output still carry an entire MS context."""
    return {
        "year": 2025,
        "state": "MS",
        "allow_unvalidated": True,
        "filing_status": status,
        "num_dependents": dependents,
        "eitc_eligible": False,
        "w2_income": 10.0,
        "for_input": "w2_income",
        "qa_bounds": (10.0, 10.0),
        "qa_outputs": ("us_1040_L1a_wages",),
    }


def test_qss_missing_false_and_true_are_distinct_even_for_federal_output(qa):
    """An omitted required state fact is not the same as supplied false."""
    base = options("Widow(er)", 0)
    with pytest.raises(UnsupportedInputError) as missing:
        qa(10.0, **base)
    assert missing.value.code == "required_fact"
    answer = qa(10.0, state_facts=state_facts.MS(head_of_family_eligible=False), **base)
    assert answer["result"]["bits"] == "4024000000000000"
    with pytest.raises(GraphInputError) as invalid:
        qa(10.0, state_facts=state_facts.MS(head_of_family_eligible=True), **base)
    assert invalid.value.code == "invariant_failed"
    assert invalid.value.identifier == "ms_head_of_family_dependent"


def test_hoh_absent_eligibility_uses_true_baseline(qa):
    """The absent HoH selector still guards against zero dependents."""
    with pytest.raises(GraphInputError) as invalid:
        qa(10.0, **options("Head_of_House", 0))
    assert invalid.value.identifier == "ms_head_of_family_dependent"
    answer = qa(10.0, **options("Head_of_House", 1))
    assert answer["result"]["bits"] == "4024000000000000"


def test_mfj_federal_output_still_demands_both_ms_agi_facts(qa):
    """An unrequested MS output does not remove the context's presence rules."""
    with pytest.raises(UnsupportedInputError) as missing:
        qa(
            10.0,
            state_facts=state_facts.MS(taxpayer_adjusted_gross_income=10),
            **options("Married/Joint", 0),
        )
    assert missing.value.code == "required_fact"


def test_accepted_candidate_replays_nontrivial_ms_require_on_shared_meter(qa):
    """The accepted HoH candidate cannot escape a fresh replay Require."""
    args = options("Head_of_House", 1)
    answer = qa(10.0, **args)
    assert answer["replays"] == 1
    assert (
        answer["work_before_replay"]
        < answer["work_before_replay_require"]
        < answer["work"]
    )
    with pytest.raises(GraphResourceError) as exhausted:
        qa(10.0, qa_work=answer["work_before_replay_require"], **args)
    assert exhausted.value.stage == "replay"
    assert exhausted.value.identifier == "ms_head_of_family_dependent"
    assert exhausted.value.node is None

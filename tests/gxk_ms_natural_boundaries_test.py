"""Private MS natural preparation, replay and independently derived point values."""

import pytest

from tenforty import state_facts
from tenforty.errors import GraphInputError, GraphResourceError
from tenforty.models import UnsupportedInputError

from .fixtures.helpers import native_graph_module

pytestmark = pytest.mark.requires_graph


@pytest.fixture
def qa(monkeypatch):
    """Run the adapter on the extension carrying the natural-solve transport."""
    from tenforty import _exact_federal_qa

    native = native_graph_module()
    monkeypatch.setattr(
        _exact_federal_qa, "_native", lambda: native._qa_natural_federal
    )
    return _exact_federal_qa.run


def _first_ms_require(status):
    """Return the first declared MS Require for a status: replay checks in order.

    Read from the 2025 manifest's invariant inventory, so a rule added ahead of
    the Head of Family rule (as #542 did) moves the exhaustion point with it.
    """
    from tenforty.backends.graph import _forms_dir
    from tenforty.form_manifest import verify_graph_artifact

    _, manifest = verify_graph_artifact(_forms_dir(), 2025)
    form = next(item for item in manifest["forms"] if item["jurisdiction"] == "MS")
    return next(rule["id"] for rule in form["invariants"] if status in rule["statuses"])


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
    assert exhausted.value.identifier == _first_ms_require("Head_of_House")
    assert exhausted.value.node is None


@pytest.mark.parametrize(
    ("status", "wages", "dependents", "facts"),
    [
        pytest.param("Single", 21_175, 0, None, id="single"),
        pytest.param("Married/Sep", 21_175, 0, None, id="mfs"),
        pytest.param(
            "Married/Joint",
            29_475,
            0,
            state_facts.MS(
                taxpayer_adjusted_gross_income=29_475, spouse_adjusted_gross_income=0
            ),
            id="mfj",
        ),
        pytest.param(
            "Head_of_House",
            25_775,
            1,
            state_facts.MS(head_of_family_eligible=True),
            id="hoh",
        ),
        pytest.param(
            "Widow(er)",
            25_775,
            1,
            state_facts.MS(head_of_family_eligible=True),
            id="qss",
        ),
    ],
)
def test_official_ms_2025_wage_ties_from_natural_points(
    qa, status, wages, dependents, facts
):
    """Exercise the five frozen legal wage scenarios through natural preparation."""
    # Independent derivation, 2026-11-30, on #502:
    # docs/validation/derivations/ms-2025-se-and-status-witnesses.md.
    for line, expected in (
        ("L13_ms_agi", wages),
        ("L16_ms_taxable_income", 12_875),
        ("L17_ms_computed_tax", 127),
        ("L21_tax_after_credits", 127),
    ):
        answer = qa(
            0,
            year=2025,
            state="MS",
            allow_unvalidated=True,
            filing_status=status,
            w2_income=wages,
            num_dependents=dependents,
            eitc_eligible=False,
            standard_or_itemized="Standard",
            state_facts=facts,
            qa_outputs=(f"ms_80105_{line}",),
        )
        assert answer["provenance"] == "raw_arguments"
        assert answer["point"] == {"n": str(expected), "d": "1"}, line


def test_official_ms_2025_self_employment_from_natural_point(qa):
    """Derive the federal SE adjustment and the frozen Mississippi lines."""
    # Independent derivation, 2026-11-30, on #502:
    # docs/validation/derivations/ms-2025-se-and-status-witnesses.md.
    for line, expected in (
        ("L61_self_employment_tax_deduction", 16_275),
        ("L13_ms_agi", 383_725),
        ("L16_ms_taxable_income", 375_425),
        ("L17_ms_computed_tax", 16_079),
        ("L21_tax_after_credits", 16_079),
    ):
        answer = qa(
            0,
            year=2025,
            state="MS",
            allow_unvalidated=True,
            filing_status="Single",
            self_employment_income=400_000,
            eitc_eligible=False,
            standard_or_itemized="Standard",
            qa_outputs=(f"ms_80105_{line}",),
        )
        assert answer["provenance"] == "raw_arguments"
        assert answer["point"] == {"n": str(expected), "d": "1"}, line

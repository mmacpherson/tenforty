"""Private MS prepared-row preflight, before public exact activation.

Legal line arithmetic was frozen in the source-only 2025 MS review on
2026-11-30; the 2,875 balance produces 127 under the official 4.4% rule.
"""

import json

import pytest

from tenforty import state_facts
from tenforty.errors import GraphInputError, GraphResourceError
from tenforty.models import TaxReturnInput, UnsupportedInputError

from .fixtures.helpers import native_graph_module

pytestmark = pytest.mark.requires_graph


@pytest.fixture
def native_qa():
    """Return the extension carrying the private MS prepared-row entry point."""
    return native_graph_module()


@pytest.fixture
def qa(monkeypatch, native_qa):
    """Inject the native prepared-row entrypoint into the private selector."""
    from tenforty import _exact_ms_preflight_qa

    monkeypatch.setattr(
        _exact_ms_preflight_qa, "_native", lambda: native_qa._qa_ms_prepared
    )
    return _exact_ms_preflight_qa.run


def model(status, wages, dependents=0):
    """Use explicit no-EIC inputs; this is a prepared-point witness."""
    return TaxReturnInput(
        year=2025,
        state="MS",
        filing_status=status,
        w2_income=wages,
        num_dependents=dependents,
        eitc_eligible=False,
    )


def test_qss_requires_presence_before_any_output_and_enforces_exact_rule(qa):
    """Federal-only output does not waive state-context requirements."""
    with pytest.raises(UnsupportedInputError) as missing:
        qa(model("Widow(er)", 25775, 1), qa_outputs=("us_1040_L1a_wages",))
    assert missing.value.code == "required_fact"
    facts = state_facts.MS(head_of_family_eligible=True)
    with pytest.raises(GraphInputError) as bad:
        qa(model("Widow(er)", 25775, 0), state_facts=facts)
    assert (bad.value.code, bad.value.identifier) == (
        "invariant_failed",
        "ms_head_of_family_dependent",
    )
    good = qa(model("Widow(er)", 25775, 1), state_facts=facts)
    assert good["values"] == [{"n": "127", "d": "1"}]


def test_hoh_absent_head_fact_uses_baseline_in_exact_checker(qa):
    """Absent head eligibility still implies the documented true baseline."""
    with pytest.raises(GraphInputError) as bad:
        qa(model("Head_of_House", 25775, 0))
    assert bad.value.identifier == "ms_head_of_family_dependent"
    assert qa(model("Head_of_House", 25775, 1))["values"] == [{"n": "127", "d": "1"}]


def test_joint_zero_is_present_and_column_consistency_is_enforced(qa):
    """Both actual columns are required; supplied zero is not omission."""
    row = model("Married/Joint", 29475)
    with pytest.raises(UnsupportedInputError) as missing:
        qa(row, state_facts=state_facts.MS(taxpayer_adjusted_gross_income=29475))
    assert missing.value.code == "required_fact"
    facts = state_facts.MS(
        taxpayer_adjusted_gross_income=29475, spouse_adjusted_gross_income=0
    )
    assert qa(row, state_facts=facts)["values"] == [{"n": "127", "d": "1"}]
    inconsistent = state_facts.MS(
        taxpayer_adjusted_gross_income=29475, spouse_adjusted_gross_income=100
    )
    with pytest.raises(GraphInputError) as bad:
        qa(row, state_facts=inconsistent)
    assert bad.value.identifier == "ms_agi_fact_consistency"


def test_shared_budget_failure_is_fatal(qa):
    """A valid row with insufficient work never returns a partial point."""
    row = model("Head_of_House", 25775, 1)
    baseline = qa(row)
    assert (
        baseline["work_before_require"]
        < baseline["work_before_projection"]
        < baseline["work"]
    )
    for allowance in (
        1,
        baseline["work_before_require"],
        baseline["work_before_projection"],
    ):
        with pytest.raises(GraphResourceError):
            qa(row, qa_work=allowance)


def test_verified_graph_identity_rejects_tampering(qa, monkeypatch, tmp_path):
    """The selector must not accept changed graph bytes or mismatched year."""
    from tenforty import _exact_ms_preflight_qa

    directory = _exact_ms_preflight_qa._forms_dir()
    for name in ("us_tax_graph_2025.json", "us_tax_graph_2025.manifest.json"):
        (tmp_path / name).write_bytes((directory / name).read_bytes())
    graph = tmp_path / "us_tax_graph_2025.json"
    graph.write_bytes(graph.read_bytes() + b" ")
    monkeypatch.setattr(_exact_ms_preflight_qa, "_forms_dir", lambda: tmp_path)
    with pytest.raises(ValueError, match="identity"):
        qa(model("Single", 21175))


def test_native_refuses_missing_or_forged_ms_invariant_inventory(native_qa):
    """Direct private calls cannot bypass the complete MS rule inventory."""
    from tenforty import _exact_ms_preflight_qa

    graph, payload = _exact_ms_preflight_qa._prepare(
        model("Head_of_House", 25775, 1),
        None,
        ("ms_80105_L17_ms_computed_tax",),
        1 << 30,
    )
    for rules in ([], ["ms_head_of_family_dependent"], ["forged"]):
        modified = dict(payload, require=rules)
        with pytest.raises(GraphInputError):
            native_qa._qa_ms_prepared(graph, json.dumps(modified))
    modified = dict(payload, year=2024)
    with pytest.raises(GraphInputError):
        native_qa._qa_ms_prepared(graph, json.dumps(modified))
    with pytest.raises(GraphInputError):
        native_qa._qa_ms_prepared(graph + " ", json.dumps(payload))


def test_single_still_authenticates_full_inventory(qa):
    """No applicable rule still requires the authenticated full inventory."""
    assert qa(model("Single", 21175))["values"] == [{"n": "127", "d": "1"}]


def test_wrong_status_state_fact_is_rejected_by_public_projection(qa):
    """Reuse the public projection rule for a supplied state fact."""
    with pytest.raises(UnsupportedInputError):
        qa(
            model("Single", 21175),
            state_facts=state_facts.MS(head_of_family_eligible=True),
        )


def test_native_required_presence_cannot_be_bypassed(native_qa):
    """Raw QA requests cannot turn a missing required fact into a false guard."""
    from tenforty import _exact_ms_preflight_qa

    graph, payload = _exact_ms_preflight_qa._prepare(
        model("Widow(er)", 25775, 1),
        state_facts.MS(head_of_family_eligible=True),
        ("ms_80105_L17_ms_computed_tax",),
        1 << 30,
    )
    payload["inputs"] = [
        pair for pair in payload["inputs"] if pair[0] != "ms_80105_HeadOfFamilyEligible"
    ]
    with pytest.raises(GraphInputError) as missing:
        native_qa._qa_ms_prepared(graph, json.dumps(payload))
    assert missing.value.code == "required_fact"


def test_native_rejects_unprepared_arbitrary_graph_input(native_qa):
    """The narrow wage-only seam refuses inputs outside its prepared descriptor."""
    from tenforty import _exact_ms_preflight_qa

    graph, payload = _exact_ms_preflight_qa._prepare(
        model("Single", 21175), None, ("ms_80105_L17_ms_computed_tax",), 1 << 30
    )
    payload["inputs"].append(("ms_80105_L50_ira", {"n": "1", "d": "1"}))
    with pytest.raises(GraphInputError):
        native_qa._qa_ms_prepared(graph, json.dumps(payload))


def test_native_refuses_more_than_64_prepared_inputs(native_qa):
    """The prepared-input transport cap is 64: a 65-entry request is refused."""
    from tenforty import _exact_ms_preflight_qa

    graph, payload = _exact_ms_preflight_qa._prepare(
        model("Single", 21175), None, ("ms_80105_L17_ms_computed_tax",), 1 << 30
    )
    payload["inputs"] = [payload["inputs"][0]] * 65
    with pytest.raises(GraphInputError) as refused:
        native_qa._qa_ms_prepared(graph, json.dumps(payload))
    assert refused.value.code == "invalid_config"

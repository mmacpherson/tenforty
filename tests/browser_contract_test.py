"""The browser contract must stay aligned with Python and the resolved graphs."""

import json
import re
import subprocess
import sys
from pathlib import Path

import pytest

from tenforty.backends.graph import GraphBackend
from tenforty.form_manifest import manifest_years
from tenforty.mappings import NATURAL_TO_NODES, STATE_FORM_NAMES
from tenforty.models import OTSFilingStatus, OTSState, TaxReturnInput

ROOT = Path(__file__).resolve().parents[1]
CONTRACT_PATH = ROOT / "crates/tenforty-graph/demo/browser_contract.json"
CONTRACT = json.loads(CONTRACT_PATH.read_text(encoding="utf-8"))
APP_PATH = ROOT / "crates/tenforty-graph/demo/app.js"
CALCULATOR_PATH = ROOT / "crates/tenforty-graph/demo/calculator.js"
BROWSER_BOUNDARY_PATH = ROOT / "crates/tenforty-graph/demo/browser_contract.js"

FILING_STATUSES = {
    "single": OTSFilingStatus.SINGLE,
    "married_joint": OTSFilingStatus.MARRIED_JOINT,
    "married_separate": OTSFilingStatus.MARRIED_SEPARATE,
    "head_of_household": OTSFilingStatus.HEAD_OF_HOUSEHOLD,
    "qualifying_widow": OTSFilingStatus.WIDOW_WIDOWER,
}


def test_checked_in_browser_contract_is_current():
    """The checked-in JSON must be the generator's current semantic output."""
    subprocess.run(
        [sys.executable, "scripts/generate_browser_contract.py", "--check"],
        cwd=ROOT,
        check=True,
    )


def test_self_employment_input_discloses_the_joint_reading():
    """The browser shows no assumption record for it, so the input says it.

    A joint return figures one Schedule SE: all business income one spouse's,
    all wages the other's (federal.schedule_se.joint_one_schedule_se).
    """
    description = CONTRACT["inputs"]["self_employment_income"]["description"]
    assert "On a joint return, we treat all business income as one spouse's" in (
        description
    )
    assert "and all wages as the other's" in description
    assert "both run businesses or the same spouse also earns wages" in description


def test_browser_contract_covers_the_declared_backend_surface():
    """Years, statuses, jurisdictions, and graph fingerprints stay explicit."""
    assert CONTRACT["supported_years"] == list(manifest_years())
    assert set(CONTRACT["filing_statuses"]) == set(FILING_STATUSES)
    assert set(CONTRACT["jurisdictions"]) == {
        "US",
        *(state.value for state in STATE_FORM_NAMES),
    }
    assert set(CONTRACT["inputs"]) < set(NATURAL_TO_NODES)
    for year in CONTRACT["supported_years"]:
        assert re.fullmatch(
            r"[0-9a-f]{64}", CONTRACT["graph"]["metadata"][str(year)]["sha256"]
        )


def test_browser_contract_exposes_known_limitations():
    """Known exclusions remain user-visible; no state input lacks its year's node.

    The state-slope limitation is listed exactly while state planning is closed.
    """
    from tenforty.backends.graph import STATE_PLANNING_DEFECT

    limitation_ids = {limitation["id"] for limitation in CONTRACT["limitations"]}
    expected = {
        "tax-years",
        "dependents-and-credits",
        "state-specific-adjustments",
        "calculation-scope",
        "validated-jurisdictions",
    }
    if STATE_PLANNING_DEFECT is not None:
        expected.add("state-slopes")
    assert limitation_ids == expected


def test_browser_refuses_what_python_refuses_on_the_graph():
    """The raw-graph browser path carries Python's refusals (contract probes).

    Mississippi needs facts the browser cannot supply for Married/Joint and
    Widow(er), and a dependent for Head_of_House. Schedule 1 income and
    itemized deductions need Mississippi facts the browser has no input for,
    so it declines them, as Python's graph path requires the facts.
    """
    for year in ("2024", "2025"):
        ms = CONTRACT["jurisdictions"]["MS"]
        assert set(ms["refused_statuses"][year]) == {
            "married_joint",
            "qualifying_widow",
            "head_of_household",
        }
        for refusal in ms["refused_statuses"][year].values():
            assert "Python library" in refusal["message"]
            assert "state_facts" not in refusal["message"]
            assert refusal["detail"]
        required = {
            fact["field"]: fact["inputs"] for fact in ms["required_facts"][year]
        }
        assert "schedule_1_income" in required["state_facts.MS.taxable_other_income"]
        assert "itemized_deductions" in required["state_facts.MS.itemized_deductions"]
        for code in ("US", "IL", "OR", "TX"):
            spec = CONTRACT["jurisdictions"][code]
            assert spec["refused_statuses"][year] == {}, code
            assert spec["unsupported_inputs"][year] == [], code


def test_browser_declines_indiana_until_it_collects_the_county_code():
    """Every Indiana status is refused: the calculator has no county_code input.

    county_code is required on every Indiana graph return (the maintainer,
    2026-12-18); docs/states/IN.md and the CHANGELOG say the browser declines
    Indiana until it collects the code.
    """
    message = (
        "Indiana returns with this filing status need information this "
        "calculator doesn't collect yet; the Python library supports them."
    )
    for year in ("2024", "2025"):
        refused = CONTRACT["jurisdictions"]["IN"]["refused_statuses"][year]
        assert set(refused) == {
            "single",
            "married_joint",
            "married_separate",
            "head_of_household",
            "qualifying_widow",
        }
        for refusal in refused.values():
            assert refusal["message"] == message
            assert "county_code" in refusal["detail"]


def test_browser_ui_uses_the_public_calculation_boundary():
    """The DOM layer must not regress to form-node bindings or silent zeros."""
    app_source = APP_PATH.read_text(encoding="utf-8")
    calculator_source = CALCULATOR_PATH.read_text(encoding="utf-8")
    browser_boundary_source = BROWSER_BOUNDARY_PATH.read_text(encoding="utf-8")

    assert not re.search(r"\bus_[a-z0-9_]+", app_source)
    assert not re.search(r"\bus_[a-z0-9_]+", calculator_source)
    assert "BrowserTaxRuntime" in calculator_source
    assert "gradientVector(" in browser_boundary_source
    assert "Reclassify $1 of ordinary dividends as qualified" in calculator_source
    assert "safeEval" not in app_source
    assert "safeGradient" not in app_source


@pytest.mark.parametrize("case", CONTRACT["parity_cases"], ids=lambda case: case["id"])
def test_browser_parity_cases_match_python_graph_backend(case):
    """Pinned browser results agree with the Python graph backend."""
    state = (
        OTSState.NONE
        if case["jurisdiction"] == "US"
        else OTSState(case["jurisdiction"])
    )
    tax_input = TaxReturnInput(
        year=case["year"],
        state=state,
        filing_status=FILING_STATUSES[case["filing_status"]],
        **case["inputs"],
    )
    result = GraphBackend().evaluate(tax_input, allow_unvalidated=True)

    for name, expected in case["expected"].items():
        assert getattr(result, name) == pytest.approx(expected, abs=1e-6)
    if case.get("expected_assumptions"):
        from tenforty import evaluate_return

        public = evaluate_return(
            year=case["year"],
            state=state.value or None,
            filing_status=FILING_STATUSES[case["filing_status"]].value,
            backend="graph",
            allow_unvalidated=True,
            **case["inputs"],
        )
        assert set(case["expected_assumptions"]) <= {
            record.id for record in public.assumptions
        }


def test_browser_contract_carries_the_reported_assumptions():
    """The page can show every assumption the graph reports by a line."""
    from tenforty.form_manifest import jurisdiction_form

    for code, specification in CONTRACT["jurisdictions"].items():
        for year in CONTRACT["supported_years"]:
            declared = jurisdiction_form(year, code) if code != "US" else None
            expected = sorted(
                convention["id"]
                for convention in (declared or {}).get("line_conventions", ())
            )
            if code == "WA":
                expected.append("wa.capital_gains_excise_tax_not_included")
            if code == "VA":
                ident = "va.itemized_deductions.zero_assumed"
                expected = sorted([*expected, ident])
                (record,) = (r for r in declared["reported_when"] if r["id"] == ident)
                assert {
                    "id": ident,
                    "text": record["message"],
                    "forced_itemized": True,
                } in specification["reported_assumptions"][str(year)]
            carried = sorted(
                note["id"]
                for note in specification.get("reported_assumptions", {}).get(
                    str(year), ()
                )
            )
            assert carried == expected, (code, year)
    nj = CONTRACT["jurisdictions"]["NJ"]["reported_assumptions"]["2025"]
    assert {
        "nj.nj_1040.line_29.retirement_facts_assumed",
        "nj.nj_1040.line_28a.pension_exclusion_not_applied",
    } <= {note["id"] for note in nj}


@pytest.mark.parametrize(
    "case", CONTRACT["gradient_cases"], ids=lambda case: case["id"]
)
def test_browser_gradient_regions_match_python_graph_backend(case):
    """Pinned vectors cover the browser's consequential derivative regions."""
    state = (
        OTSState.NONE
        if case["jurisdiction"] == "US"
        else OTSState(case["jurisdiction"])
    )
    tax_input = TaxReturnInput(
        year=case["year"],
        state=state,
        filing_status=FILING_STATUSES[case["filing_status"]],
        **case["inputs"],
    )
    backend = GraphBackend()
    vectors = {
        "federal": backend.gradients(
            tax_input, "federal_total_tax", allow_unvalidated=True
        ),
        "total": backend.gradients(tax_input, "total_tax", allow_unvalidated=True),
    }
    vectors["state"] = (
        backend.gradients(tax_input, "state_total_tax", allow_unvalidated=True)
        if state != OTSState.NONE
        else {name: 0.0 for name in vectors["federal"]}
    )

    for input_name, expected_parts in case["expected"].items():
        for part, expected in expected_parts.items():
            assert vectors[part][input_name] == pytest.approx(expected, abs=1e-6)


def test_contract_marks_exactly_the_graph_scope_as_validated():
    """The browser offers what Python's graph scope admits, year by year."""
    from tenforty.graph_scope import exclusion_reasons, graph_state_in_scope

    for code, specification in CONTRACT["jurisdictions"].items():
        state = None if code == "US" else OTSState(code)
        for year in CONTRACT["supported_years"]:
            assert specification["validated"][str(year)] == graph_state_in_scope(
                state, year
            ), (code, year)
            assert specification["exclusion_reasons"][str(year)] == list(
                exclusion_reasons(state, year)
            ), (code, year)


def test_contract_offers_state_slopes_exactly_when_python_allows_state_planning():
    """State slopes are offered exactly when Python allows state planning."""
    from tenforty.backends.graph import STATE_PLANNING_DEFECT

    assert CONTRACT["state_slopes"]["available"] is (STATE_PLANNING_DEFECT is None)
    assert CONTRACT["state_slopes"]["tracking"] == STATE_PLANNING_DEFECT

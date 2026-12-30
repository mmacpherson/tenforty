"""Python's federal input mapping and the manifest's federal lowering agree.

The released manifests declare, per year, which concept or internal derivation
each federal graph input is lowered from (``federal.facts``) and how derived
and normalized values are computed (``derivations``). Python still lowers
federal inputs with its own mapping (``mappings.py`` and ``_input_runtime``);
the Rust shadow preparer reads the manifest. These tests pin that both reach
the same nodes with the same values, so the manifest can replace the mapping.
"""

from __future__ import annotations

import json
from fractions import Fraction
from pathlib import Path
from typing import Any
from unittest.mock import patch

import pytest
from hypothesis import example, given, settings
from hypothesis import strategies as st

from tenforty.backends.graph import _input_runtime
from tenforty.form_manifest import manifest_for, manifest_years
from tenforty.mappings import NATURAL_TO_NODES, federal_nodes_for
from tenforty.models import FederalItemized, OTSFilingStatus, TaxReturnInput

RELEASED_YEARS = (2024, 2025)
INTERNAL_DERIVATION_NATURALS = {
    "federal.deduction-choice": "standard_or_itemized",
    "federal.itemized-amt-difference": "itemized_amt_difference",
}
STATUSES = [status.value for status in OTSFilingStatus]
BROWSER_CONTRACT = (
    Path(__file__).resolve().parents[1]
    / "crates/tenforty-graph/demo/browser_contract.json"
)


def _natural_for(manifest: dict, fact: dict) -> str:
    if fact["kind"] == "derived":
        return INTERNAL_DERIVATION_NATURALS[fact["derivation"]]
    (field,) = [c["field"] for c in manifest["concepts"] if c["id"] == fact["concept"]]
    return field


def test_released_years_are_the_manifest_years():
    """The agreement covers every year that ships a manifest."""
    assert manifest_years() == RELEASED_YEARS


@pytest.mark.parametrize("year", RELEASED_YEARS)
def test_federal_facts_reach_the_nodes_python_maps(year):
    """Each natural reaches the same federal nodes through the manifest as in Python."""
    manifest = manifest_for(year)
    facts = manifest["federal"]["facts"]
    nodes = [fact["node"] for fact in facts]
    assert len(nodes) == len(set(nodes)) == (53 if year == 2025 else 50)
    assert nodes == sorted(nodes)
    assert manifest["federal"]["write"] == "nonzero"

    declared: dict[str, set[str]] = {}
    for fact in facts:
        declared.setdefault(_natural_for(manifest, fact), set()).add(fact["node"])
    python = {
        natural: set(federal_nodes_for(natural, year))
        for natural in NATURAL_TO_NODES
        if federal_nodes_for(natural, year)
    }
    assert declared == python


@pytest.mark.parametrize("year", RELEASED_YEARS)
def test_federal_facts_offer_the_browser_only_what_its_contract_offers(year):
    """Browser exposure stays gated by the browser contract: no new browser inputs."""
    contract = json.loads(BROWSER_CONTRACT.read_text(encoding="utf-8"))
    offered = {
        node
        for section in ("inputs", "derived_inputs")
        for entry in contract[section].values()
        for node in entry["federal_nodes"]
    }
    browser = {
        fact["node"]
        for fact in manifest_for(year)["federal"]["facts"]
        if "Browser" in fact["surfaces"]
    }
    assert browser == offered
    assert all(
        {"Python", "Raw"} <= set(fact["surfaces"])
        for fact in manifest_for(year)["federal"]["facts"]
    )


def _exact(value: Any) -> str:
    if isinstance(value, bool):
        return "1" if value else "0"
    frac = value if isinstance(value, Fraction) else Fraction(str(value))
    if frac.denominator == 1:
        return str(frac.numerator)
    return f"{frac.numerator}/{frac.denominator}"


class _FederalWrites:
    """Records the federal node writes `_input_runtime` hands the exact runtime."""

    def __init__(self, recorded: dict[str, str]) -> None:
        self._recorded = recorded

    def set(self, node: str, value: Any) -> None:
        if node.startswith("us_"):
            self._recorded[node] = _exact(value)

    def set_difference(self, node: str, left: float, right: float) -> None:
        if node.startswith("us_"):
            self._recorded[node] = _exact(Fraction(str(left)) - Fraction(str(right)))


def _python_federal_writes(tax_input: TaxReturnInput) -> dict[str, str]:
    from tenforty.graphlib import graphlib as native

    recorded: dict[str, str] = {}
    with patch.object(
        native, "_ExactRuntime", side_effect=lambda *_: _FederalWrites(recorded)
    ):
        _input_runtime(tax_input)
    return recorded


def _rust_federal_inputs(
    year: int, status: str, choice: str, naturals: dict[str, Any]
) -> dict:
    from tenforty.graphlib import graphlib as native

    payload = {
        "year": year,
        "jurisdiction": "US",
        "status": status,
        "standard_or_itemized": choice,
        "naturals": naturals,
        "supplied_naturals": sorted(naturals),
    }
    return json.loads(native._qa_shadow_prepare(json.dumps(payload)))


_cents = st.integers(min_value=0, max_value=50_000_000).map(lambda c: c / 100)
_signed_cents = st.integers(min_value=-5_000_000, max_value=50_000_000).map(
    lambda c: c / 100
)
_zero_or = st.one_of(st.just(0), st.just(0.0))


@st.composite
def federal_returns(draw):
    """Draw a valid public federal return over every input the federal lowering reads."""
    year = draw(st.sampled_from(RELEASED_YEARS))
    status = draw(st.sampled_from(STATUSES))
    choice = draw(st.sampled_from(["Auto", "Standard", "Itemized"]))
    naturals: dict[str, Any] = {}

    def maybe(name: str, values) -> None:
        if draw(st.booleans()):
            naturals[name] = draw(st.one_of(_zero_or, values))

    for name in (
        "w2_income",
        "taxable_interest",
        "tax_exempt_interest",
        "qualified_dividends",
        "ordinary_dividends",
        "qbi_w2_wages",
        "qbi_ubia",
        "state_and_local_taxes",
    ):
        maybe(name, _cents)
    for name in (
        "short_term_capital_gains",
        "long_term_capital_gains",
        "self_employment_income",
        "rental_income",
        "schedule_1_income",
        "incentive_stock_option_gains",
    ):
        maybe(name, _signed_cents)
    for name in ("social_security_benefits", "unemployment_compensation"):
        maybe(name, _cents)
    for gross, taxable in (
        ("ira_distributions", "taxable_ira_distributions"),
        ("pensions", "taxable_pensions"),
    ):
        if draw(st.booleans()):
            amount = draw(_cents)
            naturals[gross] = amount
            if amount > 0 or draw(st.booleans()):
                naturals[taxable] = draw(
                    st.sampled_from([0.0, amount, round(amount / 2, 2)])
                )
    if status == "Married/Sep" and naturals.get("social_security_benefits"):
        naturals["lived_with_spouse"] = draw(st.booleans())
    elif status == "Married/Sep" and draw(st.booleans()):
        naturals["lived_with_spouse"] = draw(st.booleans())
    if year >= 2025:
        for name in ("qualified_tips", "qualified_overtime", "vehicle_loan_interest"):
            maybe(name, _cents)
    long_term = naturals.get("long_term_capital_gains", 0)
    # A positive part beside a short-term loss is refused (special_rate_gain_with_loss).
    short_term = naturals.get("short_term_capital_gains", 0)
    if long_term > 0 and short_term >= 0 and draw(st.booleans()):
        cents = round(long_term * 100)
        collectibles = draw(st.integers(min_value=0, max_value=cents))
        naturals["collectibles_gain"] = collectibles / 100
        naturals["unrecaptured_section_1250_gain"] = (
            draw(st.integers(min_value=0, max_value=cents - collectibles)) / 100
        )
    if draw(st.booleans()):
        naturals["qbi_is_sstb"] = draw(st.booleans())
    if draw(st.booleans()):
        naturals["filer_65_or_older"] = draw(st.booleans())
    if status in ("Married/Joint", "Married/Sep") and draw(st.booleans()):
        naturals["spouse_65_or_older"] = draw(st.booleans())
    if draw(st.booleans()):
        naturals["filer_blind"] = draw(st.booleans())
    if status in ("Married/Joint", "Married/Sep") and draw(st.booleans()):
        naturals["spouse_blind"] = draw(st.booleans())
    itemized = draw(st.sampled_from(["none", "legacy", "object"]))
    if itemized == "legacy":
        naturals["itemized_deductions"] = draw(_cents)
    elif itemized == "object":
        naturals["federal_itemized"] = {
            "regular_tax": draw(_cents),
            "amt": draw(_cents),
        }
    if draw(st.booleans()):
        naturals["num_dependents"] = draw(st.integers(min_value=0, max_value=6))
    if draw(st.booleans()):
        naturals["num_ctc_dependents"] = draw(
            st.integers(min_value=0, max_value=naturals.get("num_dependents", 0))
        )
    if draw(st.booleans()):
        naturals["num_eitc_children"] = draw(st.integers(min_value=0, max_value=4))
    if draw(st.booleans()):
        naturals["eitc_eligible"] = draw(st.booleans())
    if status == "Married/Sep":
        for fact in (
            "apart_last_six_months",
            "separation_agreement_or_decree",
            "separate_homes_at_year_end",
        ):
            if draw(st.booleans()):
                naturals[fact] = draw(st.booleans())
    no_dependents = not naturals.get("num_dependents") and not (
        naturals.get("eitc_eligible") is True and naturals.get("num_eitc_children") == 0
    )
    if no_dependents and status != "Widow(er)" and draw(st.booleans()):
        naturals["filer_claimable_as_dependent"] = draw(st.booleans())
    if no_dependents and status == "Married/Joint" and draw(st.booleans()):
        naturals["spouse_claimable_as_dependent"] = draw(st.booleans())
    return year, status, choice, naturals


def _model_kwargs(naturals: dict[str, Any]) -> dict[str, Any]:
    kwargs = dict(naturals)
    if "federal_itemized" in kwargs:
        kwargs["federal_itemized"] = FederalItemized(**kwargs["federal_itemized"])
    return kwargs


@pytest.mark.requires_graph
@settings(
    max_examples=300
)  # oracle: two preparers per example; agreement, not corner-hunting
@given(case=federal_returns())
@example(
    case=(2025, "Married/Sep", "Auto", {"num_eitc_children": 1, "eitc_eligible": True})
)
def test_python_and_manifest_lower_the_same_federal_inputs(case):
    """Python's `_input_runtime` writes and the Rust manifest lowering agree."""
    year, status, choice, naturals = case
    tax_input = TaxReturnInput(
        year=year,
        filing_status=status,
        standard_or_itemized=choice,
        **_model_kwargs(naturals),
    )
    rust = _rust_federal_inputs(year, status, choice, naturals)
    assert rust["outcome"] == "ok", rust
    assert rust["federal_inputs"] == _python_federal_writes(tax_input)


@pytest.mark.requires_graph
@pytest.mark.parametrize("year", RELEASED_YEARS)
def test_manifest_lowering_refuses_more_ctc_children_than_dependents(year):
    """The federal.invariants bound refuses the request before any derivation.

    It is a request validation error with no field, as Python's model
    validator refuses the same input.
    """
    rust = _rust_federal_inputs(
        year,
        "Married/Joint",
        "Auto",
        {"num_dependents": 1, "num_ctc_dependents": 2},
    )
    assert rust["outcome"] == "error"
    assert (rust["error"]["kind"], rust["error"]["field"]) == (
        "validation_error",
        None,
    )


@pytest.mark.requires_graph
def test_manifest_lowering_refuses_a_supplied_derived_field():
    """A caller cannot override a derived concept."""
    rust = _rust_federal_inputs(
        2025, "Single", "Auto", {"schedule_8812_qualifying_children": 2}
    )
    assert rust["outcome"] == "error"
    assert (rust["error"]["kind"], rust["error"]["field"]) == (
        "unsupported_input",
        "schedule_8812_qualifying_children",
    )

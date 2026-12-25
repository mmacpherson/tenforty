"""Inputs, refusals, records and invariants for retirement and unemployment income.

Value evidence lives in retirement_income_fixture_test.py and
schedule_r_fixture_test.py. The tests here are structural: the input
contract, the typed refusals and their texts, the assumption records, the
planning entry points, and properties that hold for every return.
"""

from __future__ import annotations

import csv
from pathlib import Path

import pytest
from hypothesis import given
from hypothesis import strategies as st
from pydantic import ValidationError

import tenforty
from tenforty.backends.graph import SCHEDULE_R_CREDIT_NODE, GraphBackend
from tenforty.models import TaxReturnInput, UnsupportedInputError
from tenforty.state_facts import VA

CASES = {
    row["id"]: row
    for row in csv.DictReader(
        (Path(__file__).parent / "fixtures" / "retirement-income" / "cases.csv").open(
            newline="", encoding="utf-8"
        )
    )
}
TAXABLE_SS = "us_1040_L6b_social_security_taxable"


def _graph(**kwargs) -> tenforty.InterpretedTaxReturn:
    return tenforty.evaluate_return(backend="graph", **kwargs)


def _node(node: str, **kwargs) -> float:
    evaluator, _ = GraphBackend()._create_evaluator(TaxReturnInput(**kwargs))
    return evaluator.eval(node)


# --- the input contract -----------------------------------------------------


@pytest.mark.parametrize(
    ("kwargs", "message"),
    [
        (
            dict(pensions=1000.0),
            (
                "taxable_pensions is required when pensions is positive "
                "(pensions=1000.0): tenforty does not assume a distribution is fully "
                "taxable. Pass the taxable amount (Form 1099-R box 2a, or as worked "
                "out), 0 if none is taxable."
            ),
        ),
        (
            dict(ira_distributions=500.0),
            (
                "taxable_ira_distributions is required when ira_distributions is "
                "positive (ira_distributions=500.0)"
            ),
        ),
        (
            dict(taxable_ira_distributions=5.0),
            (
                "taxable_ira_distributions=5.0 has no ira_distributions: pass the "
                "gross distribution (Form 1099-R box 1) as ira_distributions."
            ),
        ),
        (
            dict(pensions=1000.0, taxable_pensions=2000.0),
            (
                "taxable_pensions=2000.0 exceeds pensions=1000.0: the taxable amount "
                "is part of the gross distribution."
            ),
        ),
        (
            dict(lived_with_spouse=True),
            (
                "lived_with_spouse applies only to Married/Sep; filing status "
                "'Single' does not use it."
            ),
        ),
        (dict(social_security_benefits=-1.0), "greater than or equal to 0"),
        (dict(unemployment_compensation=-1.0), "greater than or equal to 0"),
        (dict(pensions=-1.0, taxable_pensions=0.0), "greater than or equal to 0"),
    ],
)
def test_the_input_contract_refuses_with_the_rule(kwargs, message):
    """Each rule names its input; nothing is assumed taxable."""
    with pytest.raises(ValidationError, match=_literal(message)):
        TaxReturnInput(year=2025, filing_status="Single", **kwargs)


def _literal(text: str) -> str:
    import re

    return re.escape(text)


def test_explicit_zero_taxable_is_accepted_and_none_taxable_reads_as_zero():
    """A gross distribution with taxable 0 is a valid return (a rollover, say)."""
    result = _graph(
        year=2024, ira_distributions=10_000.0, taxable_ira_distributions=0.0
    )
    assert result.federal_adjusted_gross_income == 0


@pytest.mark.requires_graph
def test_a_separate_filer_with_benefits_must_say_whether_they_lived_together():
    """No default: the base amount is $25,000 or $0."""
    with pytest.raises(UnsupportedInputError) as caught:
        _graph(
            year=2025, filing_status="Married/Sep", social_security_benefits=20_000.0
        )
    assert caught.value.code == "required_fact"
    assert caught.value.identifier == "lived_with_spouse"
    assert str(caught.value).startswith(
        "A Married/Sep return with social_security_benefits needs lived_with_spouse"
    )
    apart = _graph(
        year=2025,
        filing_status="Married/Sep",
        social_security_benefits=20_000.0,
        w2_income=10_000.0,
        lived_with_spouse=False,
    )
    together = _graph(
        year=2025,
        filing_status="Married/Sep",
        social_security_benefits=20_000.0,
        w2_income=10_000.0,
        lived_with_spouse=True,
    )
    # Lived apart: provisional income 20,000 is under the $25,000 base. Lived
    # together: 85% of line 7 (20,000) is 17,000, under 85% of the benefits.
    assert apart.federal_adjusted_gross_income == 10_000
    assert together.federal_adjusted_gross_income == 27_000


@pytest.mark.requires_graph
def test_schedule_r_asks_lived_with_spouse_only_where_it_changes_the_credit():
    """Ask Married/Sep, 65 or older, no benefits only for a positive lived-apart credit.

    A forced itemized return with tax is such a case.
    """
    base = dict(
        year=2024,
        filing_status="Married/Sep",
        filer_65_or_older=True,
        w2_income=5_000.0,
        standard_or_itemized="Itemized",
    )
    with pytest.raises(UnsupportedInputError) as caught:
        _graph(**base)
    assert caught.value.code == "required_fact"
    assert "credit for the elderly (Schedule R)" in str(caught.value)
    apart = _graph(**base, lived_with_spouse=False)
    together = _graph(**base, lived_with_spouse=True)
    assert apart.federal_total_tax < together.federal_total_tax
    # Standard deduction: tax is zero, the credit is zero either way, no question.
    _graph(**{**base, "standard_or_itemized": "Auto"})


@pytest.mark.requires_graph
def test_batch_refuses_like_the_scalar_path():
    """A batch row missing lived_with_spouse refuses with its row number."""
    with pytest.raises(UnsupportedInputError, match="Row 1: A Married/Sep"):
        tenforty.evaluate_returns(
            year=[2024, 2024],
            filing_status=["Single", "Married/Sep"],
            social_security_benefits=[1.0, 1.0],
            mode="zip",
        )


# --- OTS ----------------------------------------------------------------------


@pytest.mark.requires_ots
@pytest.mark.parametrize(
    ("name", "kwargs"),
    [
        ("social_security_benefits", dict(social_security_benefits=1.0)),
        (
            "ira_distributions",
            dict(ira_distributions=1.0, taxable_ira_distributions=1.0),
        ),
        ("pensions", dict(pensions=1.0, taxable_pensions=1.0)),
        ("unemployment_compensation", dict(unemployment_compensation=1.0)),
    ],
)
@pytest.mark.parametrize("year", [2018, 2023])
def test_ots_years_refuse_retirement_income(name, kwargs, year):
    """OTS 2018-2023 is not used for these inputs; the refusal names the year."""
    with pytest.raises(UnsupportedInputError) as caught:
        tenforty.evaluate_return(year=year, backend="ots", **kwargs)
    message = str(caught.value)
    assert (
        f"OTS cannot compute {name}=1.0 completely on the {year} federal return"
        in message
    )
    assert "OTS is not used for retirement income before 2024" in message


# --- records ------------------------------------------------------------------


@pytest.mark.requires_graph
def test_taxable_distributions_record_the_no_additional_tax_assumption():
    """A positive taxable pension records that no additional tax is added."""
    result = _graph(year=2025, pensions=20_000.0, taxable_pensions=20_000.0)
    (record,) = [a for a in result.assumptions if a.id.startswith("federal.retirement")]
    assert record.id == "federal.retirement_distributions.no_additional_tax"
    assert record.value == "qualified"
    none_taxable = _graph(year=2025, pensions=20_000.0, taxable_pensions=0.0)
    assert not [
        a for a in none_taxable.assumptions if a.id.startswith("federal.retirement")
    ]


def _state_records(**kwargs):
    result = _graph(**kwargs)
    return [
        a for a in result.assumptions if a.id == "state.retirement_income.not_applied"
    ]


@pytest.mark.requires_graph
def test_states_record_their_retirement_provisions_as_not_applied():
    """A state starting from federal AGI records its provisions as not applied."""
    (record,) = _state_records(
        year=2024, state="CA", social_security_benefits=30_000.0, w2_income=5_000.0
    )
    assert record.state == "CA"
    assert record.text.startswith(
        "social_security_benefits reach CA income only as federally taxed"
    )
    assert "provisional" in record.text
    # New York subtracts Form 1040 line 6b (IT-201 line 27): no record.
    assert not _state_records(
        year=2025, state="NY", social_security_benefits=30_000.0, w2_income=30_000.0
    )
    (ny,) = _state_records(
        year=2025,
        state="NY",
        ira_distributions=1_000.0,
        taxable_ira_distributions=900.0,
        w2_income=30_000.0,
    )
    assert ny.text.startswith("taxable_ira_distributions reach NY income")
    # Pennsylvania builds its own income.
    (pa,) = _state_records(year=2024, state="PA", unemployment_compensation=3_000.0)
    assert pa.text.startswith("unemployment_compensation not included in PA income")
    # No income tax, nothing to record.
    assert not _state_records(year=2024, state="TX", social_security_benefits=30_000.0)


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    ("state", "kwargs", "message"),
    [
        (
            "NJ",
            dict(pensions=1_000.0, taxable_pensions=1_000.0),
            "NJ 2024 cannot take taxable_pensions=1000.0: NJ-1040 line 20a",
        ),
        (
            "MS",
            dict(unemployment_compensation=3_000.0),
            "MS 2024 cannot take unemployment_compensation=3000.0: Form 80-105",
        ),
    ],
)
def test_states_that_would_drop_the_income_refuse(state, kwargs, message):
    """NJ and MS refuse the income their returns would leave out."""
    with pytest.raises(UnsupportedInputError, match=_literal(message)):
        _graph(year=2024, state=state, w2_income=5_000.0, **kwargs)


@pytest.mark.requires_graph
def test_virginia_refuses_social_security_given_twice():
    """Virginia refuses benefits given both as an input and as its fact."""
    common = dict(
        year=2024,
        state="VA",
        social_security_benefits=20_000.0,
        schedule_1_income=8_000.0,
    )
    with pytest.raises(UnsupportedInputError, match="both carry Social Security"):
        _graph(
            **common,
            state_facts=VA(taxable_other_income=0, taxable_social_security=8_000),
        )
    _graph(
        **common, state_facts=VA(taxable_other_income=8_000, taxable_social_security=0)
    )


# --- planning -----------------------------------------------------------------


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    ("row", "multiplier"),
    [
        ("2024-B-S-b06_tier-1", 1.5),
        ("2024-B-S-b08_tier+1", 1.85),
        ("2024-B-S-b10_cap-", 1.85),
        ("2024-B-S-b11_cap+", 1.0),
    ],
)
def test_marginal_rate_carries_the_benefit_phase_in(row, multiplier):
    """The marginal rate is 12% times the row's benefit tier multiplier.

    Each row is a 2024 Single return with $24,000 of benefits and a fully
    taxable pension, taxable income in the 12% bracket (Rev. Proc. 2023-34,
    $11,600 to $47,150). Its worksheet lines say which tier the next pension
    dollar falls in: below line 10 it adds 50 cents of taxable benefits (line
    13), past line 10 85 cents (line 15), and past the line 17 cap none. So the
    rate is 12% x 1.5, 12% x 1.85 or 12%.
    """
    case = CASES[row]
    pension = float(case["in_pension_taxable"])
    lines = {name: float(case[name]) for name in ("SSWS_L11", "SSWS_L16", "SSWS_L17")}
    if multiplier == 1.5:
        assert lines["SSWS_L11"] == 0
    elif multiplier == 1.85:
        assert lines["SSWS_L11"] > 0 and lines["SSWS_L16"] < lines["SSWS_L17"]
    else:
        assert lines["SSWS_L16"] > lines["SSWS_L17"]
    assert 11_600 < float(case["L15"]) < 47_150
    rate = tenforty.marginal_rate(
        year=2024,
        social_security_benefits=24_000.0,
        pensions=pension,
        taxable_pensions=pension,
        wrt="taxable_pensions",
    )
    assert rate == pytest.approx(0.12 * multiplier, abs=1e-12)


@pytest.mark.requires_graph
def test_solve_for_income_with_benefits_lands_on_the_target():
    """Solving wages for a target tax with benefits on the return."""
    case = CASES["2024-F-S-ue8000-w30000-ss24000"]
    target = float(case["L24"])
    common = dict(
        year=2024, social_security_benefits=24_000.0, unemployment_compensation=8_000.0
    )
    wages = tenforty.solve_for_income(target_tax=target, **common)
    tax = _graph(**common, w2_income=wages).federal_total_tax
    assert tax == pytest.approx(target, abs=0.01)


# --- properties -----------------------------------------------------------------

_amounts = st.integers(min_value=0, max_value=20_000_000).map(lambda cents: cents / 100)
_statuses = st.sampled_from(
    ["Single", "Married/Joint", "Married/Sep", "Head_of_House", "Widow(er)"]
)


@st.composite
def _retirement_returns(draw):
    status = draw(_statuses)
    kwargs = dict(
        year=draw(st.sampled_from([2024, 2025])),
        filing_status=status,
        social_security_benefits=draw(_amounts),
        w2_income=draw(_amounts),
        tax_exempt_interest=draw(_amounts),
        unemployment_compensation=draw(_amounts),
        filer_65_or_older=draw(st.booleans()),
    )
    pension = draw(_amounts)
    if pension:
        kwargs["pensions"] = pension
        kwargs["taxable_pensions"] = draw(st.sampled_from([0.0, pension]))
    if status == "Married/Sep":
        kwargs["lived_with_spouse"] = draw(st.booleans())
    return kwargs


@pytest.mark.requires_graph
@given(kwargs=_retirement_returns())
def test_taxable_benefits_stay_between_zero_and_85_percent(kwargs):
    """Line 6b is never negative and never above 85% of line 6a."""
    taxable = _node(TAXABLE_SS, **kwargs)
    assert 0 <= taxable <= 0.85 * kwargs["social_security_benefits"] + 1e-9


@pytest.mark.requires_graph
@given(kwargs=_retirement_returns(), more=_amounts)
def test_taxable_benefits_never_fall_as_other_income_rises(kwargs, more):
    """More wages never lower the taxable benefits."""
    before = _node(TAXABLE_SS, **kwargs)
    after = _node(TAXABLE_SS, **{**kwargs, "w2_income": kwargs["w2_income"] + more})
    assert after >= before - 1e-9


_TABLE_1_AGI_LIMIT = {
    ("Single", 1): 17_500,
    ("Head_of_House", 1): 17_500,
    ("Widow(er)", 1): 17_500,
    ("Married/Joint", 1): 20_000,
    ("Married/Joint", 2): 25_000,
    ("Married/Sep", 1): 12_500,
}


@pytest.mark.requires_graph
@given(
    kwargs=_retirement_returns(),
    spouse_65=st.booleans(),
    itemize=st.booleans(),
)
def test_the_credit_for_the_elderly_respects_its_limits(kwargs, spouse_65, itemize):
    """Keep the credit within line 20, the tax before credits and Table 1.

    Zero at or above the Schedule R instructions' Table 1 AGI limit (2024 p.7,
    2025 p.6).
    """
    status = kwargs["filing_status"]
    if status in ("Married/Joint", "Married/Sep"):
        kwargs["spouse_65_or_older"] = spouse_65
    if itemize:
        kwargs["standard_or_itemized"] = "Itemized"
    evaluator, _ = GraphBackend()._create_evaluator(TaxReturnInput(**kwargs))
    credit = evaluator.eval(SCHEDULE_R_CREDIT_NODE)
    assert credit >= 0
    assert credit <= evaluator.eval("us_schedule_r_L20_tentative_credit") + 1e-9
    assert credit <= evaluator.eval("us_1040_L18_total_tax_before_credits") + 1e-9
    qualified = kwargs["filer_65_or_older"] + (
        status == "Married/Joint" and bool(kwargs.get("spouse_65_or_older"))
    )
    if not qualified:
        assert credit == 0
        return
    limit = _TABLE_1_AGI_LIMIT.get(
        (status, qualified if status == "Married/Joint" else 1)
    )
    if evaluator.eval("us_1040_L11_agi") >= limit:
        assert credit == 0

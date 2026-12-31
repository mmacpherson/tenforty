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
from tenforty.state_facts import IN, MA, VA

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
    """A state starting from federal AGI records its provisions, in either direction."""
    (record,) = _state_records(
        year=2024,
        state="CA",
        pensions=10000,
        taxable_pensions=10000,
        social_security_benefits=30_000.0,
        w2_income=5_000.0,
    )
    assert record.state == "CA"
    assert record.value == "federal_treatment"
    assert record.text.startswith(
        "taxable_pensions reach CA income at their federal taxable amounts"
    )
    assert "different taxable amount or basis" in record.text
    assert "may be overstated or understated" in record.text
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
    assert "The part of ira_distributions that is not federally taxable" in ny.text
    # Pennsylvania builds its own income: nothing is carried, either way.
    (pa,) = _state_records(year=2024, state="PA", unemployment_compensation=3_000.0)
    assert pa.value == "not_included"
    assert pa.text.startswith("unemployment_compensation not included in PA income")
    assert "understated or overstated" in pa.text
    # No income tax, nothing to record.
    assert not _state_records(year=2024, state="TX", social_security_benefits=30_000.0)


@pytest.mark.requires_graph
@pytest.mark.parametrize("year", [2024, 2025])
def test_a_gross_distribution_with_no_federal_taxable_amount_is_recorded(year):
    """State taxability of the untaxed part is unknown, so it is disclosed."""
    (record,) = _state_records(
        year=year,
        state="CA",
        w2_income=30_000.0,
        pensions=10_000.0,
        taxable_pensions=0.0,
    )
    assert record.text.startswith(
        "The part of pensions that is not federally taxable does not reach CA income"
    )
    assert "may be understated" in record.text


@pytest.mark.requires_graph
def test_mississippi_discloses_early_distributions():
    """Mississippi exempts qualified retirement income, not early distributions."""
    (record,) = _state_records(
        year=2024,
        state="MS",
        w2_income=30_000.0,
        ira_distributions=5_000.0,
        taxable_ira_distributions=5_000.0,
    )
    assert record.value == "not_included"
    assert "early (nonqualified) distribution is taxable" in record.text
    assert "Mississippi tax can be understated if any of it was early" in record.text
    # Social Security has no Form 80-105 line and Mississippi exempts it.
    assert not _state_records(
        year=2024, state="MS", w2_income=30_000.0, social_security_benefits=9_000.0
    )


@pytest.mark.requires_graph
def test_massachusetts_record_names_its_own_lines():
    """MA: pensions line 4, IRAs Schedule X line 2 (line 9), unemployment line 8a."""
    (record,) = _state_records(
        year=2025,
        state="MA",
        w2_income=30_000.0,
        pensions=5_000.0,
        taxable_pensions=5_000.0,
        ira_distributions=1_000.0,
        taxable_ira_distributions=1_000.0,
        unemployment_compensation=2_000.0,
    )
    assert "pensions on Form 1 line 4" in record.text
    assert "IRA distributions on Schedule X line 2 (Form 1 line 9)" in record.text
    assert "unemployment compensation on line 8a" in record.text
    assert "federal adjusted gross income" not in record.text
    assert not _state_records(
        year=2025, state="MA", w2_income=30_000.0, social_security_benefits=9_000.0
    )


def _ma_lines(year: int, **kwargs) -> dict[str, float]:
    tax_input = TaxReturnInput(year=year, state="MA", **kwargs)
    evaluator, _ = GraphBackend()._create_evaluator(tax_input)
    return {line: evaluator.eval(f"ma_1_{line}") for line in ("L4_pensions", "SchX_L2")}


@pytest.mark.requires_graph
@pytest.mark.parametrize("year", [2024, 2025])
def test_massachusetts_rounds_pensions_and_iras_on_their_own_lines(year):
    """Form 1 line 4 and Schedule X line 2 are separate whole-dollar entries.

    Under half a dollar on each line is 0 on each; rounding their sum would
    give 1.
    """
    lines = _ma_lines(
        year,
        filing_status="Single",
        w2_income=30_000.0,
        pensions=0.4,
        taxable_pensions=0.4,
        ira_distributions=0.4,
        taxable_ira_distributions=0.4,
    )
    assert lines == {"L4_pensions": 0, "SchX_L2": 0}


@pytest.mark.requires_graph
def test_massachusetts_ira_does_not_count_against_the_other_income_bound():
    """taxable_other_income is bounded by schedule_1_income alone."""
    result = _graph(
        year=2025,
        state="MA",
        filing_status="Single",
        w2_income=30_000.0,
        schedule_1_income=1_000.0,
        ira_distributions=5_000.0,
        taxable_ira_distributions=5_000.0,
        state_facts=MA(taxable_other_income=1_000),
    )
    assert result.state_total_tax > 0


# Massachusetts values (No Tax Status, the limited income credit, Social
# Security, pensions, IRAs and unemployment) come from the independent rows in
# form_8812_schedule_r_fixture_test.py. What stays here is structural: a gross
# distribution with no taxable amount leaves the return as it was.
@pytest.mark.requires_graph
@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize(
    "extra",
    [
        dict(pensions=1.0, taxable_pensions=0.0),
        dict(ira_distributions=1.0, taxable_ira_distributions=0.0),
    ],
)
def test_massachusetts_untaxed_distribution_leaves_the_return_unchanged(year, extra):
    """A gross pension or IRA amount with taxable 0 adds no Massachusetts income."""
    common = dict(year=year, state="MA", filing_status="Single", w2_income=7_000.0)
    assert _graph(**common, **extra).state_total_tax == (
        _graph(**common).state_total_tax
    )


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


# --- Schedule 8812 after Schedule R ------------------------------------------

# Schedule 3 lines 1, 2, 3, 4, 6d and 6f; lines 2, 3 and 6d are their source
# forms' nodes (Form 2441 line 11, Form 8863 line 19, Schedule R line 22).
_CLW_A_PRIOR = (
    "us_schedule_3_L1_foreign_tax_credit",
    "us_form_2441_L11_dependent_care_credit",
    "us_form_8863_L19_nonrefundable_education",
    "us_schedule_3_L4_retirement_savings",
    SCHEDULE_R_CREDIT_NODE,
    "us_schedule_3_L6f_qualified_plug_in",
)


def _credit_lines(**kwargs) -> dict[str, float]:
    evaluator, _ = GraphBackend()._create_evaluator(TaxReturnInput(**kwargs))
    nodes = {
        "tax": "us_1040_L18_total_tax_before_credits",
        "after_phaseout": "us_form_8812_L11_credit_after_phaseout",
        "limit": "us_form_8812_L12_tax_liability",
        "credit": "us_form_8812_L14_ctc_odc",
        "excess": "us_form_8812_L15_excess_ctc",
        "elderly": SCHEDULE_R_CREDIT_NODE,
    }
    lines = {key: evaluator.eval(node) for key, node in nodes.items()}
    lines["prior"] = sum(evaluator.eval(node) for node in _CLW_A_PRIOR)
    return lines


def _assert_credit_limit_worksheet_a(lines: dict[str, float]) -> None:
    # Credit Limit Worksheet A (Schedule 8812 instructions, 2024 and 2025 p.4):
    # line 1 is Form 1040 line 18, line 2 the Schedule 3 credits taken first,
    # line 3 their difference; the credit is the smaller of line 12 and that.
    limit = max(0.0, lines["tax"] - lines["prior"])
    assert lines["limit"] == pytest.approx(limit, abs=1e-9)
    assert lines["credit"] == pytest.approx(
        min(lines["after_phaseout"], limit), abs=1e-9
    )
    assert lines["excess"] == pytest.approx(
        lines["after_phaseout"] - lines["credit"], abs=1e-9
    )
    assert lines["credit"] + lines["elderly"] <= lines["tax"] + 1e-9


@pytest.mark.requires_graph
@pytest.mark.parametrize("year", [2024, 2025])
def test_child_credit_uses_only_the_tax_schedule_r_leaves(year):
    """The review's witness: Single 65+, forced itemized, $10,000 wages, one child."""
    lines = _credit_lines(
        year=year,
        filing_status="Single",
        filer_65_or_older=True,
        standard_or_itemized="Itemized",
        w2_income=10_000.0,
        num_dependents=1,
        num_ctc_dependents=1,
    )
    assert lines["elderly"] > 0
    _assert_credit_limit_worksheet_a(lines)


@given(
    year=st.sampled_from([2024, 2025]),
    status=st.sampled_from(["Single", "Married/Joint", "Head_of_House"]),
    wages=st.integers(0, 60_000).map(float),
    pension=st.integers(0, 40_000).map(float),
    children=st.integers(1, 3),
    itemize=st.booleans(),
    spouse_65=st.booleans(),
)
@pytest.mark.requires_graph
def test_child_credit_and_elderly_credit_never_share_tax(
    year, status, wages, pension, children, itemize, spouse_65
):
    """Credit Limit Worksheet A holds on every 65+ return with children."""
    lines = _credit_lines(
        year=year,
        filing_status=status,
        filer_65_or_older=True,
        spouse_65_or_older=spouse_65 and status == "Married/Joint",
        standard_or_itemized="Itemized" if itemize else "Auto",
        w2_income=wages,
        pensions=pension,
        taxable_pensions=pension,
        num_dependents=children,
        num_ctc_dependents=children,
    )
    _assert_credit_limit_worksheet_a(lines)


# --- planning and batches ask like evaluate_return ---------------------------

_MFS_SENIOR = dict(
    year=2024,
    filing_status="Married/Sep",
    filer_65_or_older=True,
    standard_or_itemized="Itemized",
    w2_income=5_000.0,
)


@pytest.mark.requires_graph
def test_marginal_rates_ask_for_lived_with_spouse_like_evaluate_return():
    """Both marginal APIs refuse where the Schedule R slope depends on the fact."""
    with pytest.raises(UnsupportedInputError) as scalar:
        tenforty.marginal_rate(**_MFS_SENIOR, wrt="w2_income")
    assert scalar.value.code == "required_fact"
    assert scalar.value.identifier == "lived_with_spouse"
    assert "Schedule R line 20" in str(scalar.value)
    with pytest.raises(UnsupportedInputError) as vector:
        tenforty.marginal_rates(**_MFS_SENIOR)
    assert vector.value.identifier == "lived_with_spouse"
    with pytest.raises(UnsupportedInputError):
        tenforty.evaluate_return(**_MFS_SENIOR)
    for lived in (True, False):
        tenforty.marginal_rate(**_MFS_SENIOR, lived_with_spouse=lived, wrt="w2_income")
        tenforty.marginal_rates(**_MFS_SENIOR, lived_with_spouse=lived)


@pytest.mark.requires_graph
def test_mixed_year_batch_names_the_row_that_needs_the_fact():
    """Only the second row (2025, $5,000 wages) needs lived_with_spouse."""
    with pytest.raises(UnsupportedInputError) as refused:
        tenforty.evaluate_returns(
            year=[2024, 2025],
            filing_status="Married/Sep",
            filer_65_or_older=True,
            standard_or_itemized="Itemized",
            w2_income=[100_000.0, 5_000.0],
            mode="zip",
        )
    assert refused.value.details["row_index"] == 1
    assert str(refused.value).startswith("Row 1: ")


# --- with the per-spouse, special-gain and dependent-filer inputs ------------

_RETIREMENT = dict(
    social_security_benefits=20_000.0,
    pensions=10_000.0,
    taxable_pensions=10_000.0,
    ira_distributions=5_000.0,
    taxable_ira_distributions=5_000.0,
    unemployment_compensation=4_000.0,
)
_PER_SPOUSE = {
    row["id"]: row
    for row in csv.DictReader(
        (
            Path(__file__).parent
            / "fixtures"
            / "joint-per-spouse-se-states"
            / "cases.csv"
        ).open(newline="")
    )
}
_PA_ROWS = [row for row in _PER_SPOUSE.values() if row["section"] == "PA"]
_MA_ROWS = [row for row in _PER_SPOUSE.values() if row["section"] == "MA"]


def _evaluator(**kwargs):
    evaluator, _ = GraphBackend()._create_evaluator(TaxReturnInput(**kwargs))
    return evaluator


@pytest.mark.requires_graph
@pytest.mark.parametrize("year", [2024, 2025])
def test_split_joint_return_feeds_both_se_deductions_to_the_worksheet(year):
    """Worksheet line 6 takes Schedule 1 line 15, both spouses' Schedules SE."""
    evaluator = _evaluator(
        year=year,
        filing_status="Married/Joint",
        filer_self_employment_income=60_000.0,
        spouse_self_employment_income=30_000.0,
        social_security_benefits=24_000.0,
        eitc_eligible=False,
    )
    filer = evaluator.eval("us_schedule_se_L11_se_tax_deduction")
    spouse = evaluator.eval("us_schedule_se_b_L11_se_tax_deduction")
    assert filer > 0 and spouse > 0
    assert evaluator.eval("us_schedule_1_L15_self_employment_tax_deduction") == (
        pytest.approx(filer + spouse, abs=1e-9)
    )
    assert evaluator.eval("us_schedule_1_SSWorksheetAdjustments") == pytest.approx(
        filer + spouse, abs=1e-9
    )


@pytest.mark.requires_graph
@pytest.mark.parametrize("year", [2024, 2025])
def test_split_with_one_owner_is_the_aggregate_return_with_benefits(year):
    """One spouse's business split by owner is the household return, benefits and all."""
    common = dict(
        year=year,
        filing_status="Married/Joint",
        social_security_benefits=24_000.0,
        eitc_eligible=False,
    )
    split = _graph(
        **common,
        filer_self_employment_income=60_000.0,
        spouse_self_employment_income=0.0,
    )
    aggregate = _graph(**common, self_employment_income=60_000.0)
    for field in (
        "federal_adjusted_gross_income",
        "federal_taxable_income",
        "federal_total_tax",
    ):
        assert getattr(split, field) == getattr(aggregate, field)
    assert _node(
        TAXABLE_SS,
        **common,
        filer_self_employment_income=60_000.0,
        spouse_self_employment_income=0.0,
    ) == _node(TAXABLE_SS, **common, self_employment_income=60_000.0)


@pytest.mark.requires_graph
@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize(
    "extra",
    [
        dict(pensions=5_000.0, taxable_pensions=5_000.0),
        dict(ira_distributions=5_000.0, taxable_ira_distributions=5_000.0),
        dict(unemployment_compensation=3_000.0),
        dict(social_security_benefits=9_000.0),
    ],
    ids=["pension", "ira", "unemployment", "social_security"],
)
def test_dependent_worksheet_earned_income_leaves_out_retirement_income(year, extra):
    """Worksheet line 1 is earned income: line 1z and Schedule 1 lines 3, 6, 8r less 15."""
    common = dict(
        year=year,
        filing_status="Single",
        w2_income=4_000.0,
        filer_claimable_as_dependent=True,
    )
    plain = _evaluator(**common)
    with_income = _evaluator(**common, **extra)
    for node in ("us_1040_DepWs_L1", "us_1040_L12Final_deduction_amount"):
        assert with_income.eval(node) == plain.eval(node)
    assert plain.eval("us_1040_DepWs_L1") == 4_000.0


@pytest.mark.requires_graph
@pytest.mark.parametrize("year", [2024, 2025])
def test_special_rate_gain_split_leaves_the_benefit_worksheet_alone(year):
    """Collectibles are part of the long-term gain, so AGI and line 6b do not move."""
    common = dict(
        year=year,
        filing_status="Single",
        w2_income=30_000.0,
        long_term_capital_gains=40_000.0,
        social_security_benefits=20_000.0,
        filer_65_or_older=True,
    )
    plain = _evaluator(**common)
    special = _evaluator(**common, collectibles_gain=20_000.0)
    for node in (TAXABLE_SS, "us_1040_L11_agi"):
        assert special.eval(node) == plain.eval(node)
    assert special.eval("us_1040_L16_tax") > plain.eval("us_1040_L16_tax")


@pytest.mark.requires_graph
@pytest.mark.parametrize("year", [2024, 2025])
def test_schedule_r_is_limited_by_the_schedule_d_worksheet_tax(year):
    """The credit limit is line 18 with the 28% gain taxed; the credit never exceeds it.

    Schedule A is elected at zero so that a return under the credit's $17,500
    AGI ceiling still has taxable income (the 2025 senior deduction applies
    either way).
    """
    common = dict(
        year=year,
        filing_status="Single",
        long_term_capital_gains=17_000.0,
        filer_65_or_older=True,
        standard_or_itemized="Itemized",
    )
    plain = _evaluator(**common)
    special = _evaluator(**common, collectibles_gain=17_000.0)
    assert plain.eval("us_1040_L18_total_tax_before_credits") == 0
    assert plain.eval(SCHEDULE_R_CREDIT_NODE) == 0
    limit = special.eval("us_schedule_r_L21_credit_limit")
    assert limit == special.eval("us_1040_L18_total_tax_before_credits") > 0
    assert special.eval(SCHEDULE_R_CREDIT_NODE) == min(
        special.eval("us_schedule_r_L20_tentative_credit"), limit
    )
    assert special.eval(SCHEDULE_R_CREDIT_NODE) > 0


@pytest.mark.requires_graph
@pytest.mark.parametrize("row", _PA_ROWS, ids=[row["id"] for row in _PA_ROWS])
def test_pennsylvania_split_rows_take_no_retirement_income(row):
    """None of the four reaches the PA-40, so each per-spouse row keeps its lines."""
    inputs = dict(
        year=int(row["year"]),
        filing_status="Married/Joint",
        state="PA",
        eitc_eligible=False,
        filer_self_employment_income=float(row["filer_profit"]),
        spouse_self_employment_income=float(row["spouse_profit"]),
        **_RETIREMENT,
    )
    evaluator = _evaluator(**inputs)
    for node, column in (
        ("pa_40_L4Net_business_income_line", "pa40_line4"),
        ("pa_40_L9_total_pa_taxable_income", "pa40_line9_total_pa_taxable_income"),
        ("pa_40_L11_adjusted_pa_taxable_income", "pa40_line11"),
        ("pa_40_L12_pa_tax_liability", "pa40_line12_tax"),
    ):
        assert evaluator.eval(node) == pytest.approx(float(row[column]), abs=1e-8)
    ids = {record.id for record in _graph(**inputs).assumptions}
    assert "state.retirement_income.not_applied" in ids


@pytest.mark.requires_graph
@pytest.mark.parametrize("row", _MA_ROWS, ids=[row["id"] for row in _MA_ROWS])
def test_massachusetts_split_rows_keep_line_11_with_retirement_income(row):
    """Line 11 is each spouse's own; retirement income lands on lines 4 and 9."""
    filer_wages = float(row["filer_wages"])
    spouse_wages = float(row["spouse_wages"])
    evaluator = _evaluator(
        year=int(row["year"]),
        filing_status="Married/Joint",
        state="MA",
        eitc_eligible=False,
        filer_self_employment_income=float(row["filer_profit"]),
        spouse_self_employment_income=float(row["spouse_profit"]),
        w2_income=filer_wages + spouse_wages,
        filer_social_security_wages=filer_wages,
        spouse_social_security_wages=spouse_wages,
        **_RETIREMENT,
    )
    for node, column in (
        ("ma_1_L11a_contribution_deduction_filer", "ma_line11a"),
        ("ma_1_L11b_contribution_deduction_spouse", "ma_line11b"),
        ("ma_1_L11_contribution_deduction", "ma_line11_total"),
    ):
        assert evaluator.eval(node) == pytest.approx(float(row[column]), abs=1e-8)
    assert evaluator.eval("ma_1_L4_pensions") == _RETIREMENT["taxable_pensions"]
    assert evaluator.eval("ma_1_SchX_L2") == _RETIREMENT["taxable_ira_distributions"]


@pytest.mark.requires_graph
@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize(
    "state", ["AZ", "CA", "IL", "IN", "ME", "NC", "OH", "OR", "VA"]
)
def test_state_subtracts_taxable_benefits(year, state):
    """Structural check at fixed wages, away from federal AGI phaseouts.

    Oregon's federal income tax subtraction is already at its cap here.
    """
    common = dict(year=year, state=state, w2_income=90_000)
    if state == "IN":
        common["state_facts"] = IN(county_code=49)
    benefits = [0, 12_000]
    without, with_ss = [
        _graph(**common, social_security_benefits=value) for value in benefits
    ]
    assert with_ss.federal_adjusted_gross_income > without.federal_adjusted_gross_income
    assert with_ss.state_taxable_income == without.state_taxable_income
    assert not _state_records(**common, social_security_benefits=benefits[1])
    batch = tenforty.evaluate_returns(
        backend="graph", **common, social_security_benefits=benefits
    )
    assert batch["state_taxable_income"].to_list() == [
        without.state_taxable_income,
        with_ss.state_taxable_income,
    ]


@pytest.mark.requires_graph
@pytest.mark.parametrize("year", [2024, 2025])
def test_virginia_excludes_benefits_before_age_phaseout(year):
    """Only federal AGI crosses the Virginia age deduction threshold."""
    common = dict(year=year, state="VA", w2_income=49_000, filer_65_or_older=True)
    without = _graph(**common)
    with_ss = _graph(**common, social_security_benefits=24_000)
    assert (
        without.federal_adjusted_gross_income
        < 50_000
        < with_ss.federal_adjusted_gross_income
    )
    assert with_ss.state_adjusted_gross_income == without.state_adjusted_gross_income


@pytest.mark.requires_graph
@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize(
    "income", ["pensions", "ira_distributions", "unemployment_compensation"]
)
def test_maine_pension_notice_is_specific_to_retirement_income(year, income):
    """The pension worksheet cap matters only for pension and IRA income."""
    amounts = {income: 10_000}
    retirement = income != "unemployment_compensation"
    if retirement:
        amounts[f"taxable_{income}"] = 10_000
    (notice,) = _state_records(
        year=year, state="ME", social_security_benefits=20_000, **amounts
    )
    assert ("Schedule 1S line 4" in notice.text) is retirement
    assert ("taxable or not" in notice.text) is retirement


@pytest.mark.requires_graph
@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize("amount", [0, 2_000, -500])
def test_ca_confirms_schedule_ca_excludes_benefits(year, amount):
    """A supplied signed total must exclude the new automatic entry."""
    case = dict(
        year=year, state="CA", w2_income=80_000, social_security_benefits=24_000
    )
    name = "income_subtractions_exclude_social_security"
    for answer in (None, False):
        facts = tenforty.state_facts.CA(
            income_subtractions=amount,
            income_subtractions_exclude_social_security=answer,
        )
        for fn in (
            tenforty.evaluate_return,
            tenforty.evaluate_returns,
            tenforty.marginal_rate,
        ):
            with pytest.raises(UnsupportedInputError, match=name) as failure:
                fn(**case, state_facts=facts)
            assert failure.value.identifier == f"state_facts.CA.{name}"
        with pytest.raises(UnsupportedInputError, match=name):
            tenforty.solve_for_income(target_tax=1000, **case, state_facts=facts)
    net = tenforty.state_facts.CA(
        income_subtractions=amount, income_subtractions_exclude_social_security=True
    )
    assert (
        _graph(**case, state_facts=net).state_adjusted_gross_income
        == _graph(**case).state_adjusted_gross_income - amount
    )
    _graph(
        year=year,
        state="CA",
        w2_income=80_000,
        state_facts=tenforty.state_facts.CA(income_subtractions=amount),
    )


@pytest.mark.requires_graph
@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize(
    "state,axis",
    [
        ("AZ", "az_140_L25_sub_ss_benefits"),
        ("IL", "il_1040_L5_retirement_subtraction"),
        ("ME", "me_1040me_L10_me_sub_social_security"),
        ("OR", "or_40_L15_or_sub_socsec"),
        ("VA", "va_760_L5_social_security"),
    ],
)
def test_raw_benefits_axis_with_automatic_subtraction(year, state, axis):
    """The raw subtraction can only be varied without a benefit input."""
    case = dict(year=year, state=state, w2_income=80_000, eitc_eligible=False)
    tenforty.marginal_rate(**case, wrt=axis)
    case["social_security_benefits"] = 24_000
    for fn, kwargs in [
        (tenforty.marginal_rate, dict(wrt=axis)),
        (
            tenforty.solve_for_income,
            dict(target_tax=1000, for_input=axis, output="state_total_tax"),
        ),
    ]:
        with pytest.raises(
            UnsupportedInputError, match="social_security_benefits"
        ) as refusal:
            fn(**case, **kwargs)
        assert refusal.value.code == "invalid_axis"
        assert refusal.value.identifier == axis
        if state == "IL":
            assert "other retirement income" in str(refusal.value)

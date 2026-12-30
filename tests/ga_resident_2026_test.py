"""Structural checks for the private resident path. No derived dollar answers."""

from datetime import date

import pytest

from tenforty import FederalItemized
from tests.development_runner import DevelopmentRefusalError
from tests.fixtures.georgia_2026 import evaluate_georgia

pytestmark = pytest.mark.requires_graph

SINGLE = dict(
    year=2026, filing_status="Single", w2_income=60000, standard_or_itemized="Standard"
)
FACTS = dict(
    ordinary_resident=True,
    filer_birth=date(1985, 7, 1),
    filer_disability=False,
    children=0,
    low_credit=False,
)
JOINT = SINGLE | dict(
    filing_status="Married/Joint",
    taxable_pensions=50000,
    pensions=50000,
    filer_65_or_older=True,
)
COUPLE = FACTS | dict(
    filer_birth=date(1959, 7, 1),
    spouse_birth=date(1985, 7, 1),
    spouse_disability=False,
    private_retirement=True,
    filer_share=dict(w2_income=30000, taxable_pensions=50000),
)
ITEM = SINGLE | dict(
    standard_or_itemized="Itemized",
    federal_itemized=FederalItemized(regular_tax=20000, amt=20000),
    state_and_local_taxes=16000,
)


@pytest.mark.parametrize(
    ("federal", "facts", "field"),
    [
        (SINGLE, FACTS | dict(ordinary_resident=False), "ordinary_resident"),
        (SINGLE, FACTS | dict(filer_birth=None), "filer_birth"),
        (SINGLE, FACTS | dict(filer_disability=None), "filer_disability"),
        (SINGLE, FACTS | dict(filer_birth=date(1950, 1, 1)), "filer_65_or_older"),
        (SINGLE, FACTS | dict(children=1), "children"),
        (SINGLE | dict(taxable_interest=100), FACTS, "treasury"),
        (SINGLE | dict(tax_exempt_interest=100), FACTS, "other_muni"),
        (SINGLE | dict(taxable_interest=100), FACTS | dict(treasury=101), "treasury"),
        (SINGLE | dict(qualified_tips=1), FACTS, "qualified_tips"),
        (SINGLE | dict(filing_status="Married/Sep"), FACTS, "spouse_itemizes"),
        (
            SINGLE | dict(filing_status="Married/Sep"),
            FACTS | dict(spouse_itemizes=True),
            "spouse_itemizes",
        ),
        (
            SINGLE | dict(filing_status="Married/Sep", w2_income=19000),
            FACTS | dict(spouse_itemizes=False, low_credit=True),
            "joint_limit",
        ),
        (JOINT, COUPLE | dict(filer_share={}), "filer_share.w2_income"),
        (
            JOINT,
            COUPLE | dict(filer_share=dict(w2_income=30000)),
            "filer_share.taxable_pensions",
        ),
        (JOINT, COUPLE | dict(private_retirement=False), "private_retirement"),
        (ITEM, FACTS, "ga_or_sales_only"),
        (
            ITEM,
            FACTS | dict(ga_or_sales_only=True, itemizer_claim=301),
            "itemizer_claim",
        ),
    ],
)
def test_refusal(federal, facts, field):
    """Require the allocation, eligibility and deduction answers by name."""
    with pytest.raises(DevelopmentRefusalError) as error:
        evaluate_georgia(federal, facts)
    assert error.value.field == field


def test_swap_owner():
    """Moving the pension to the younger spouse changes only state exclusions."""
    older = evaluate_georgia(JOINT, COUPLE)
    younger = evaluate_georgia(
        JOINT, COUPLE | dict(filer_share=dict(w2_income=30000, taxable_pensions=0))
    )
    assert older["L8"] == younger["L8"]
    assert older["RetirementA"] > younger["RetirementA"]
    assert older["L10"] < younger["L10"]


def test_blindness_and_disability():
    """Keep the federal blindness box separate from Georgia disability."""
    base = evaluate_georgia(SINGLE, FACTS)
    assert evaluate_georgia(SINGLE | dict(filer_blind=True), FACTS) == base
    disabled = evaluate_georgia(
        SINGLE | dict(w2_income=0, pensions=60000, taxable_pensions=60000),
        FACTS | dict(filer_disability=date(2020, 1, 1), private_retirement=True),
    )
    assert disabled["L8"] == base["L8"]
    assert disabled["L10"] < base["L10"]


def test_interest_classes():
    """Direct Treasury and Georgia municipal interest stay out of Georgia income."""
    base = evaluate_georgia(SINGLE, FACTS)
    treasury = evaluate_georgia(
        SINGLE | dict(taxable_interest=5000), FACTS | dict(treasury=5000)
    )
    muni = evaluate_georgia(
        SINGLE | dict(tax_exempt_interest=5000), FACTS | dict(other_muni=0)
    )
    outside = evaluate_georgia(
        SINGLE | dict(tax_exempt_interest=5000), FACTS | dict(other_muni=5000)
    )
    assert treasury["L10"] == base["L10"] == muni["L10"] < outside["L10"]


def test_itemizer_credit():
    """Only a resident itemizer with tax uses the credit."""
    facts = FACTS | dict(ga_or_sales_only=True)
    record = "ga.itemizer_credit_claimed_in_full"
    result = evaluate_georgia(ITEM, facts)
    assert result["L23"] < result["L16"]
    assert result["L12a"] > result["L12c"]
    assert record in result["readings"]
    assert record not in evaluate_georgia(ITEM | dict(w2_income=0), facts)["readings"]
    assert record not in evaluate_georgia(SINGLE, FACTS)["readings"]


def test_disability_requires_income():
    """An onset within the year needs a separate allocation."""
    assert evaluate_georgia(
        SINGLE | dict(w2_income=0), FACTS | dict(filer_disability=None)
    )
    with pytest.raises(DevelopmentRefusalError) as error:
        evaluate_georgia(SINGLE, FACTS | dict(filer_disability=date(2026, 7, 1)))
    assert error.value.field == "filer_disability"


def test_credit_child_and_settlement():
    """Qualifying children differ from other dependents on the credit worksheet."""
    household = SINGLE | dict(num_dependents=1, w2_income=19000)
    facts = FACTS | dict(low_credit=True)
    parent = evaluate_georgia(household, facts)
    child = evaluate_georgia(household, facts | dict(children=1))
    assert parent["L14"] == child["L14"]
    assert parent["L17c"] < child["L17c"]
    due = evaluate_georgia(SINGLE, FACTS)
    paid = evaluate_georgia(SINGLE, FACTS | dict(withheld=due["L23"]))
    assert paid["L23"] == due["L23"] and paid["L29"] == paid["L30"]


def test_age_and_low_credit_relevance():
    """Wages can use the earned-income part of the retirement exclusion."""
    facts = dict(
        ordinary_resident=True, filer_age_band="under62", filer_disability=False
    )
    assert evaluate_georgia(SINGLE, facts) == evaluate_georgia(SINGLE, FACTS)
    senior = evaluate_georgia(
        SINGLE, dict(ordinary_resident=True, filer_age_band="62-64")
    )
    assert senior["L10"] < evaluate_georgia(SINGLE, facts)["L10"]
    assert evaluate_georgia(
        SINGLE | dict(w2_income=0), dict(ordinary_resident=True, low_credit=False)
    )
    key = "ga.low_income_credit.not_claimed"
    income = SINGLE | dict(w2_income=19999)
    omitted = evaluate_georgia(income, facts)
    assert key in omitted["readings"]
    assert (
        key not in evaluate_georgia(income, facts | dict(low_credit=False))["readings"]
    )
    assert (
        key not in evaluate_georgia(SINGLE | dict(w2_income=20000), facts)["readings"]
    )
    assert key not in evaluate_georgia(SINGLE | dict(w2_income=0), facts)["readings"]


@pytest.mark.parametrize("source", ["w2_income", "self_employment_income"])
def test_earned_only_assumption(source):
    """Earnings alone use a disclosed estimate until the age tier is supplied."""
    f = SINGLE | {"w2_income": 0, source: 60000}
    resident = dict(ordinary_resident=True)
    omitted = evaluate_georgia(f, resident)
    explicit = evaluate_georgia(f, FACTS)
    assert "ga.retirement.filer_earned" in omitted["readings"]
    assert "ga.retirement.filer_earned" not in explicit["readings"]
    assert omitted["L23"] == explicit["L23"]
    older = evaluate_georgia(f | dict(filer_65_or_older=True), resident)
    assert "ga.retirement.filer_earned" not in older["readings"]
    assert older["L23"] < omitted["L23"]
    small = evaluate_georgia(f | {source: 3000}, resident | dict(low_credit=False))
    assert "ga.retirement.filer_earned" not in small["readings"]


def test_ownership_only_where_exclusion_can_change():
    """Both unspecified adults have the same earned-income convention."""
    f = SINGLE | dict(filing_status="Married/Joint")
    resident = dict(ordinary_resident=True)
    assert set(evaluate_georgia(f, resident)["readings"]) == {
        "ga.retirement.filer_earned",
        "ga.retirement.spouse_earned",
    }
    with pytest.raises(DevelopmentRefusalError) as error:
        evaluate_georgia(f | dict(spouse_65_or_older=True), resident)
    assert error.value.field == "filer_share.w2_income"


@pytest.mark.parametrize(
    "name", ["rental_income", "ordinary_dividends", "long_term_capital_gains"]
)
def test_unearned_needs_tier(name):
    """The bounded earned convention never supplies a retirement or investment tier."""
    with pytest.raises(DevelopmentRefusalError) as error:
        evaluate_georgia(SINGLE | {name: 1000}, dict(ordinary_resident=True))
    assert error.value.field == "filer_birth"

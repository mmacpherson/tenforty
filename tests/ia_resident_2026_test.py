"""Structural checks for the private Iowa resident graph."""

import pytest

from tests.development_runner import DevelopmentRefusalError
from tests.fixtures.iowa_2026 import DISTRICTS, evaluate_iowa

pytestmark = pytest.mark.requires_graph
SINGLE = dict(year=2026, filing_status="Single", w2_income=100000, eitc_eligible=False)
POLK = dict(resident=True, county="77", district="1737")


@pytest.mark.parametrize(
    ("request_fields", "facts", "field"),
    [
        ({}, {"county": None}, "county"),
        ({}, {"district": "3141"}, "district"),
        ({"filing_status": "Married/Sep"}, {}, "partner_senior"),
        ({"taxable_interest": 500}, {}, "treasury"),
        ({"tax_exempt_interest": 500}, {}, "municipal"),
        ({"pensions": 10000, "taxable_pensions": 10000}, {}, "eligible_pension"),
        ({"filer_65_or_older": True}, {}, "senior_dec31"),
        ({"eitc_eligible": None}, {}, "eitc_eligible"),
        ({"self_employment_income": 3000}, {}, "self_employment_income"),
        ({}, {"textbooks": 500}, "textbooks"),
    ],
)
def test_refuse(request_fields, facts, field):
    """Missing allocations and unsupported claims must stay visible."""
    with pytest.raises(DevelopmentRefusalError) as error:
        evaluate_iowa(SINGLE | request_fields, POLK | facts)
    assert error.value.field == field


def test_signed_transfer():
    """A negative reconstructed federal amount absorbs an Iowa addition."""
    base = evaluate_iowa(
        SINGLE | dict(w2_income=1000, tax_exempt_interest=500),
        POLK | dict(municipal=500),
    )
    assert base["L2"] < base["L4"] < 0
    assert base["L20"] == 0


def test_district():
    """Moving to another district changes the surtax only after line 18."""
    assert len(DISTRICTS) == 736
    a = evaluate_iowa(SINGLE, POLK)
    b = evaluate_iowa(SINGLE, POLK | dict(county="52", district="3141"))
    assert a["L18"] == b["L18"]
    assert a["L20"] < b["L20"]


def test_joint_credits():
    """Blindness is counted separately for each spouse."""
    family = SINGLE | dict(filing_status="Married/Joint", num_dependents=1)
    a = evaluate_iowa(family, POLK)
    b = evaluate_iowa(family | dict(spouse_blind=True), POLK)
    c = evaluate_iowa(family | dict(filer_blind=True, spouse_blind=True), POLK)
    assert a["L8"] < b["L8"] < c["L8"]


def test_separate_income():
    """The partner's worksheet amounts affect the alternate computation only."""
    f = SINGLE | dict(filing_status="Married/Sep", w2_income=40000)
    facts = POLK | dict(
        partner_senior=False, partner_income=10000, partner_taxable=-6100
    )
    a = evaluate_iowa(f, facts)
    b = evaluate_iowa(f, facts | dict(partner_income=50000, partner_taxable=33900))
    assert a["Regular"] == b["Regular"]
    assert a["Alternate"] < b["Alternate"]


def test_refundable():
    """A child credit recipient can have negative net liability."""
    f = SINGLE | dict(
        w2_income=15000, eitc_eligible=True, num_eitc_children=1, num_dependents=1
    )
    r = evaluate_iowa(f, POLK)
    assert r["L25"] > 0 and r["Net"] < 0


def test_separate_spouse_income_irrelevance():
    """The regular amount is invariant under partner wage changes here."""
    federal = SINGLE | dict(filing_status="Married/Sep", w2_income=26000)
    facts = POLK | dict(partner_senior=False)
    unknown = evaluate_iowa(federal, facts)
    assert "Exempt" not in unknown and "Alternate" not in unknown
    for income in (0, 13500, 16100, 50000):
        result = evaluate_iowa(
            federal, facts | dict(partner_income=income, partner_taxable=income - 16100)
        )
        for k in ("L5", "L12", "L19", "L20", "L25", "Net"):
            assert result[k] == unknown[k]
    with pytest.raises(DevelopmentRefusalError) as error:
        evaluate_iowa(federal, facts | dict(partner_senior=True))
    assert error.value.field == "partner_income"


def test_separated_parent():
    """Neither annual residence nor a separation agreement alone establishes Rule 3."""
    f = SINGLE | dict(
        filing_status="Married/Sep",
        w2_income=15000,
        eitc_eligible=True,
        num_eitc_children=1,
        num_dependents=1,
    )
    s = POLK | dict(partner_senior=False)
    with pytest.raises(DevelopmentRefusalError) as refusal:
        evaluate_iowa(f, s)
    assert refusal.value.field == "apart_last_six_months"
    written = s | dict(separation_agreement_or_decree=True)
    with pytest.raises(DevelopmentRefusalError) as refusal:
        evaluate_iowa(f, written)
    assert refusal.value.field == "apart_last_six_months"
    a = evaluate_iowa(f, s | dict(apart_last_six_months=True))
    b = evaluate_iowa(f, written | dict(separate_homes_at_year_end=True))
    assert a["L25"] == b["L25"] > 0
    assert "ia.separated_spouse_eic" in a["readings"]
    assert "ia.rule_3.apart" in a["readings"]
    assert "ia.rule_3.document" in b["readings"]
    assert evaluate_iowa(f | dict(apart_last_six_months=True), s) == a
    with pytest.raises(DevelopmentRefusalError) as conflict:
        evaluate_iowa(
            f | dict(apart_last_six_months=True),
            s | dict(apart_last_six_months=False),
        )
    assert conflict.value.field == "apart_last_six_months"
    for answer in (
        dict(apart_last_six_months=False, separation_agreement_or_decree=False),
        dict(apart_last_six_months=False, separate_homes_at_year_end=False),
    ):
        result = evaluate_iowa(f, s | answer)
        assert result["L25"] == 0
        assert "ia.rule_3_eic_barred" in result["readings"]

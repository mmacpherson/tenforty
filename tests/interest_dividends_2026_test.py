"""Schedule B on the private 2026 wage graph."""

from dataclasses import replace
from decimal import Decimal

import pytest

from tests.development_runner import (
    DevelopmentRefusalError,
    DevelopmentReturnRequest,
    admit_and_prepare,
    evaluate_development_return,
    load_development_year,
)

pytestmark = pytest.mark.requires_graph
VARIANT = "interest_dividends"


def _request(loaded, status, boxes, interest, dividends, qualified):
    household = next(
        h for h in loaded.coverage["households"] if h["filing_status"] == status
    )
    return DevelopmentReturnRequest(
        filing_status=status,
        route="Ordinary",
        variant=VARIANT,
        confirmations=dict.fromkeys(household[VARIANT]["confirm_true"], True),
        spouse_confirmations=dict.fromkeys(household["spouse_confirm_true"], True),
        exclusions=dict.fromkeys(household["exclude_true"], True),
        w2_boxes=boxes,
        variant_amounts={
            "return": {
                "taxable_interest": interest,
                "ordinary_dividends": dividends,
                "qualified_dividends": qualified,
            }
        },
    )


def test_investment_contract():
    """Every box is required, including zero qualified dividends."""
    loaded = load_development_year(2026)
    single, joint, head = loaded.coverage["households"]
    assert VARIANT not in head
    for household, ceiling in ((single, 200000), (joint, 250000)):
        policy = household[VARIANT]
        assert policy["max_agi"] == ceiling
        assert set(policy["confirm_true"]) == (
            set(household["confirm_true"]) - {"WagesOnly"}
        ) | {
            "WagesAndOrdinaryInvestmentIncomeOnly",
            "OneDomesticPayerPerTypeAtMost",
            "NoExemptInterestOrAdjustments",
            "NoForeignAccountOrTrust",
            "NoNomineeAmounts",
            "NoCapitalGainDistributions",
            "MAGIEqualsAGI",
        }
        assert policy["whole_cents"] and policy["amounts_whole_cents"]
        assert (
            set(household["inactive_investment_zero"])
            == policy["required_amounts"].keys()
        )
        assert not policy["inactive_investment_zero"]
    req = _request(loaded, "Single", {"primary": {1: 75000, 5: 75000}}, 0, 0, 0)
    admit_and_prepare(loaded, req)
    for name in req.confirmations:
        with pytest.raises(DevelopmentRefusalError):
            admit_and_prepare(
                loaded, replace(req, confirmations={**req.confirmations, name: False})
            )
    for name in req.variant_amounts["return"]:
        rest = dict(req.variant_amounts["return"])
        del rest[name]
        for amounts in (
            rest,
            {**rest, name: -1},
            {**rest, name: Decimal("0.01000000000000000000000000000001")},
        ):
            with pytest.raises(DevelopmentRefusalError):
                admit_and_prepare(
                    loaded, replace(req, variant_amounts={"return": amounts})
                )


@pytest.mark.parametrize("status", ["Single", "Married/Joint"])
def test_investment_split(status):
    """Splitting the same cents between payers leaves ordinary tax unchanged."""
    loaded = load_development_year(2026)
    boxes = {"primary": {1: 69000, 5: 69000}}
    if status == "Married/Joint":
        boxes["spouse"] = {1: 40000, 5: 40000}
    totals = [
        evaluate_development_return(loaded, _request(loaded, status, boxes, i, d, 0))
        for i, d in [(1500, 0), (0, 1500), (Decimal("1111.11"), Decimal("388.89"))]
    ]
    assert len(set(totals)) == 1


@pytest.mark.parametrize(
    ("status", "primary", "spouse"),
    [("Single", 198000, None), ("Married/Joint", 40000, 208000)],
)
def test_niit_boundary(status, primary, spouse):
    """Admit equality and reject the first additional cent irrespective of payer."""
    loaded = load_development_year(2026)
    boxes = {"primary": {1: primary, 5: primary}}
    if spouse is not None:
        boxes["spouse"] = {1: spouse, 5: spouse}
    exact = _request(loaded, status, boxes, Decimal("1420.11"), Decimal("579.89"), 0)
    evaluate_development_return(loaded, exact)
    for field in ("ordinary_dividends", "taxable_interest"):
        amounts = dict(exact.variant_amounts["return"])
        amounts[field] += Decimal("0.01")
        with pytest.raises(DevelopmentRefusalError) as error:
            evaluate_development_return(
                loaded, replace(exact, variant_amounts={"return": amounts})
            )
        assert (error.value.stage, error.value.field) == ("evaluate", "wages_OverNIIT")

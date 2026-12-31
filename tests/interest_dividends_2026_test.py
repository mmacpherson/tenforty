"""Schedule B on the private 2026 wage graph."""

import csv
from dataclasses import replace
from decimal import Decimal
from pathlib import Path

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
    single, joint, head, separate, survivor = loaded.coverage["households"]
    assert VARIANT not in separate
    assert VARIANT not in survivor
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
        with pytest.raises(DevelopmentRefusalError) as refusal:
            admit_and_prepare(
                loaded, replace(req, confirmations={**req.confirmations, name: False})
            )
        assert refusal.value.field == f"confirmations.{name}"
    for name in req.variant_amounts["return"]:
        rest = dict(req.variant_amounts["return"])
        del rest[name]
        for amounts in (
            rest,
            {**rest, name: -1},
            {**rest, name: Decimal("0.01000000000000000000000000000001")},
        ):
            with pytest.raises(DevelopmentRefusalError) as refusal:
                admit_and_prepare(
                    loaded, replace(req, variant_amounts={"return": amounts})
                )
            assert refusal.value.field == f"variant_amounts.return.{name}"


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


REFUSALS = {
    "S3-hi": ("evaluate", "wages_OverNIIT"),
    "J3-hi": ("evaluate", "wages_OverNIIT"),
    "S4-wage": ("admit", "box1"),
    "J4-wage": ("admit", "box1"),
    "S4-qdiv": ("admit", "wages_L3a"),
}

LINES = {
    "SB_L2": "us_schedule_b_L2_total_interest",
    "SB_L3": "us_schedule_b_L3_excluded",
    "SB_L4": "us_schedule_b_L4_taxable_interest",
    "SB_L6": "us_schedule_b_L6_dividends",
    "F1040_L1a": "wages_L1a_wages",
    "F1040_L1z": "wages_L1z_earned",
    "F1040_L2b": "wages_L2b_interest",
    "F1040_L3a": "wages_L3a_qualified",
    "F1040_L3b": "wages_L3b_dividends",
    "F1040_L9": "wages_L9_income",
    "F1040_L11a": "us_1040_L11a_agi",
    "F1040_L12e": "wages_L12e_deduction",
    "F1040_L14": "us_1040_L14_deductions",
    "F1040_L15": "us_1040_L15_taxable_income",
    "F1040_L16": "us_1040_L16_ordinary_tax",
    "F1040_L17": "us_1040_L17_additional_income_tax",
    "F1040_L18": "us_1040_L18_tax_before_credits",
    "F1040_L22": "us_1040_L22_tax_after_credits",
    "F1040_L23": "us_schedule_2_L21_other_taxes",
    "F8959_L4": "us_form_8959_L4_total_medicare_wages",
    "F8959_L12": "us_form_8959_L12_additional_medicare_wages_rrta",
    **{f"F6251_L{i}": f"us_form_6251_A{i}" for i in (4, 5, 6, 7, 10, 11)},
}
with (Path(__file__).parent / "fixtures/interest-dividends-2026/cases.csv").open(
    encoding="utf-8"
) as stream:
    CASES = list(csv.DictReader(stream))


def test_investment_inventory():
    """Pin all 31 distinct cases and the five exclusions."""
    assert len(CASES) == len({row["id"] for row in CASES}) == 31
    assert {row["id"] for row in CASES if row["admit"] == "no"} == REFUSALS.keys()


@pytest.mark.parametrize("row", CASES, ids=lambda r: r["id"])
def test_investment_case(row):
    """Verify carries through total tax or the specific scope refusal."""
    from tenforty.graphlib import FilingStatus

    loaded = load_development_year(2026)
    status = {"single": "Single", "joint": "Married/Joint"}[row["status"]]
    boxes = {"primary": {n: Decimal(row["wages_primary"]) for n in (1, 5)}}
    if status == "Married/Joint":
        boxes["spouse"] = {n: Decimal(row["wages_spouse"]) for n in (1, 5)}
    req = _request(
        loaded,
        status,
        boxes,
        Decimal(row["interest"]),
        Decimal(row["ordinary_dividends"]),
        Decimal(row["qualified_dividends"]),
    )
    if row["admit"] == "no":
        with pytest.raises(DevelopmentRefusalError) as exc:
            evaluate_development_return(loaded, req)
        assert (exc.value.stage, exc.value.field) == REFUSALS[row["id"]]
        return
    assert row["admit"] == "yes"
    assert evaluate_development_return(loaded, req) == pytest.approx(
        float(row["F1040_L24a"]), abs=1e-8, rel=0
    )
    runtime = loaded.graph.runtime(
        FilingStatus.single() if status == "Single" else FilingStatus.married_joint(),
    )
    for name, value in admit_and_prepare(loaded, req).node_inputs.items():
        runtime.set(name, value)
    for column, node in LINES.items():
        assert runtime.eval(node) == pytest.approx(
            float(row[column]), abs=1e-8, rel=0
        ), column

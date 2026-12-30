"""Separate-filer wages. Independent arithmetic in fixtures/mfs-wages-2026/evidence.md."""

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
STATUS = "Married/Sep"
EXTRA = {
    "EligibleForBasicDeductionOnly",
    "SpouseDoesNotItemize",
    "NoCommunityDomicile",
    "NoElectiveCommunityRegime",
    "NoRegisteredDomesticPartnership",
    "NoForm8958Allocation",
    "NoLine12fCharity",
    "NoCarLoanInterest",
}
LINES = {
    "F1040_L1a": "wages_L1a_wages",
    "F1040_L1z": "wages_L1z_earned",
    "F1040_L9": "wages_L9_income",
    "F1040_L11a": "us_1040_L11a_agi",
    "F1040_L11b": "us_1040_L11a_agi",
    "F1040_L12e": "wages_L12e_deduction",
    "F1040_L14": "us_1040_L14_deductions",
    "F1040_L15": "us_1040_L15_taxable_income",
    "F1040_L16": "us_1040_L16_ordinary_tax",
    "F1040_L17": "us_1040_L17_additional_income_tax",
    "F1040_L18": "us_1040_L18_tax_before_credits",
    "F1040_L22": "us_1040_L22_tax_after_credits",
    "F1040_L23": "us_schedule_2_L21_other_taxes",
    "F1040_L24a": "us_1040_L24a_total_tax",
    "F6251_L2a": "wages_L12e_deduction",
    **{
        f"F6251_L{k}": f"us_form_6251_A{k}"
        for k in ("1a", "1b", "4", "5", "6", "7", "9", "10", "11")
    },
    "F8959_L1": "wages_Medicare",
    "F8959_L4": "us_form_8959_L4_total_medicare_wages",
    "F8959_L5": "us_form_8959_L5_threshold",
    "F8959_L6": "us_form_8959_L6_excess_wages",
    "F8959_L7": "us_form_8959_L7_additional_medicare_wages",
    "F8959_L12": "us_form_8959_L12_additional_medicare_wages_rrta",
}


def _request(loaded, box1, box5):
    policy = next(
        h for h in loaded.coverage["households"] if h["filing_status"] == STATUS
    )
    return DevelopmentReturnRequest(
        filing_status=STATUS,
        route="Ordinary",
        confirmations=dict.fromkeys(policy["confirm_true"], True),
        exclusions=dict.fromkeys(policy["exclude_true"], True),
        w2_boxes={"primary": {1: box1, 5: box5}},
    )


def test_separate_policy():
    """Require one W-2 for the filer and every separate-return confirmation."""
    loaded = load_development_year(2026)
    policies = {h["filing_status"]: h for h in loaded.coverage["households"]}
    policy = policies[STATUS]
    single = policies["Single"]
    assert set(policy["confirm_true"]) == set(single["confirm_true"]) | EXTRA
    assert EXTRA <= loaded.coverage["confirmation_descriptions"].keys()
    assert policy["exclude_true"] == single["exclude_true"]
    assert policy["spouse_confirm_true"] == []
    assert policy["required_boxes"] == single["required_boxes"]
    assert policy["whole_cents"] is True
    assert "p596.pdf" in policy["box1"]["min_source"]
    for box, low in (("box1", 1), ("box5", 0)):
        assert policy[box]["total_min_inclusive"] == low
        assert policy[box]["total_max_inclusive"] == 125000
    request = _request(loaded, 75000, 0)
    admit_and_prepare(loaded, request)
    for name in request.confirmations.keys() | request.exclusions.keys():
        bucket = "confirmations" if name in request.confirmations else "exclusions"
        facts = dict(getattr(request, bucket))
        del facts[name]
        for changes in ({}, {name: False}, {name: None}):
            with pytest.raises(DevelopmentRefusalError) as err:
                admit_and_prepare(loaded, replace(request, **{bucket: facts | changes}))
            assert err.value.field == f"{bucket}.{name}"
    variants = {
        key
        for h in policies.values()
        for key, val in h.items()
        if isinstance(val, dict) and "required_amounts" in val
    }
    assert variants and not variants.intersection(policy)
    for variant in variants:
        with pytest.raises(DevelopmentRefusalError) as err:
            admit_and_prepare(loaded, replace(request, variant=variant))
        assert err.value.field == "variant"
    for expected_field, bad in (
        ("route", replace(request, route="Preferential")),
        (
            "w2_boxes.spouse",
            replace(request, w2_boxes={**request.w2_boxes, "spouse": {1: 0, 5: 0}}),
        ),
        ("w2_boxes.primary.1", _request(loaded, Decimal("75000.001"), 0)),
        ("w2_boxes.primary.5", _request(loaded, 75000, Decimal("0.001"))),
    ):
        with pytest.raises(DevelopmentRefusalError) as refusal:
            admit_and_prepare(loaded, bad)
        assert refusal.value.field == expected_field


def test_separate_cases():
    """Compare admitted lines with the independent CSV and pin refusal fields."""
    from tenforty.graphlib import FilingStatus

    loaded = load_development_year(2026)
    with (Path(__file__).parent / "fixtures/mfs-wages-2026/cases.csv").open(
        encoding="utf-8"
    ) as stream:
        rows = list(csv.DictReader(stream))
    assert len({r["id"] for r in rows}) == len(rows) == 41
    assert sum(r["admit"] == "yes" for r in rows) == 32
    for row in rows:
        request = _request(loaded, Decimal(row["box1"]), Decimal(row["box5"]))
        if row["taxable_interest"]:
            request = replace(
                request,
                variant="interest_dividends",
                variant_amounts={
                    "return": {
                        "taxable_interest": Decimal(row["taxable_interest"]),
                        "ordinary_dividends": 0,
                        "qualified_dividends": 0,
                    }
                },
            )
        if row["admit"] == "no":
            field = {"G1": "box1", "G2": "box5", "C1": "box1", "C2": "variant"}[
                row["group"]
            ]
            with pytest.raises(DevelopmentRefusalError) as err:
                evaluate_development_return(loaded, request)
            assert (err.value.stage, err.value.field) == ("admit", field), row["id"]
            continue
        assert evaluate_development_return(loaded, request) == pytest.approx(
            float(row["F1040_L24a"]), abs=1e-8, rel=0
        ), row["id"]
        runtime = loaded.graph.runtime(FilingStatus.married_separate())
        for node, value in admit_and_prepare(loaded, request).node_inputs.items():
            runtime.set(node, value)
        for column, node in LINES.items():
            assert runtime.eval(node) == pytest.approx(
                float(row[column]), abs=1e-8, rel=0
            ), (row["id"], column)

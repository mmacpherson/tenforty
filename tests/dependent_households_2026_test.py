"""Schedule 8812 Part I on the private wage graph. No refundable credit."""

import csv
import json
from dataclasses import replace
from decimal import Decimal
from pathlib import Path

import pytest

from tests.development_runner import (
    DEVELOPMENT_DIR,
    DevelopmentRefusalError,
    DevelopmentReturnRequest,
    admit_and_prepare,
    evaluate_development_return,
    load_development_year,
)


def test_dependent_policy():
    """Pin dependent declarations, especially the narrower Head of Household scope."""
    manifest = DEVELOPMENT_DIR / "us_tax_graph_2026.manifest.json"
    households = json.loads(manifest.read_bytes())["coverage"]["households"]
    base = households[0]
    facts = set(base["confirm_true"]) - {"NoDependents", "NoCredits"}
    exclusions = set(base["exclude_true"]) - {"NoQualifyingChildForEIC"}
    for household in households:
        status = household["filing_status"]
        if status == "Married/Sep":
            assert "dependents" not in household
            continue
        policy = household["dependents"]
        assert (
            household.get("required_variant")
            == ["dependents", "care", "eic_children", "eic_three"]
        ) == (status == "Head_of_House")
        survivor = status == "Widow(er)"
        extra = (
            {
                "SpouseDiedIn2024Or2025",
                "JointEligibleInDeathYear",
                "NotRemarriedByYearEnd",
                "PaidOverHalfHomeCosts",
                "ClaimedChildOrStepchild",
                "SameChildHomeAllYear",
            }
            if survivor
            else set()
        )
        assert set(policy["confirm_true"]) == facts | extra | {
            "FilingStatusConfirmed",
            "EligibleDependentsOnly",
            "RequiredIDsValid",
            "NoDoubleCounting",
            "NoOtherEICChildren",
            "NoOtherCreditsClaimed",
            "NoExcludedPuertoRicoIncome",
            "NoForm4563",
            "ProvisionalLimitConfirmed",
        }
        assert set(policy["exclude_true"]) == exclusions
        assert policy["whole_cents"] is True
        assert policy["amounts_nonnegative"] is True
        assert policy["amounts_whole_cents"] is False
        assert "provisional" in policy
        assert policy["box1"]["total_min_inclusive"] == (
            70244 if status == "Married/Joint" else 62974
        )
        assert (
            policy["box1"]["total_max_inclusive"]
            == household["box1"]["total_max_inclusive"]
        )
        assert policy["count_total"] == {
            "keys": ["us_form_8812_L4", "us_form_8812_L6"],
            "min": 1,
            "max": 3,
        }
        assert policy["required_amounts"] == {
            "us_form_8812_" + k: {
                "owner": "return",
                "field": field,
                **({"require_zero": True} if survivor and k == "L6" else {}),
                **({"provisional_item": "ChildCreditLimit"} if k == "L13" else {}),
            }
            for k, field in [
                ("L4", "qualifying_children"),
                ("L6", "other_dependents"),
                ("L13", "supplied_limit"),
            ]
        }
        assert not policy["inactive_dependents_zero"]
        assert (
            set(household["inactive_dependents_zero"])
            == policy["required_amounts"].keys()
        )


def _dependent_amounts(row):
    return {
        field: Decimal(row[k])
        for field, k in [
            ("qualifying_children", "n_qualifying_children"),
            ("other_dependents", "n_other_dependents"),
            ("supplied_limit", "S8812_L13"),
        ]
        if row[k]
    }


@pytest.mark.requires_graph
def test_survivor_households():
    """Joint ordinary tax, personal Medicare wages and nonjoint Schedule 8812."""
    from tenforty.graphlib import FilingStatus

    loaded = load_development_year(2026)
    path = Path(__file__).parent / "fixtures/qss-wages-2026/cases.csv"
    with path.open(encoding="utf-8") as stream:
        rows = list(csv.DictReader(stream))
    assert len(rows) == len({row["id"] for row in rows}) == 29
    assert {r["id"] for r in rows if r["admit"] == "no"} == {
        "G1-62974-lo",
        "G1-200000-hi",
        "G3-b5-200000.01",
    }
    with path.with_name("controls.csv").open(encoding="utf-8") as stream:
        controls = list(csv.DictReader(stream))
    assert len(controls) == 6
    for row in controls:
        assert row["admit"] == "no"
        box1, box5 = Decimal(row["box1"]), Decimal(row["box5"])
        request = replace(
            _request(loaded, "Widow(er)", {"primary": box1}, _dependent_amounts(row)),
            w2_boxes={"primary": {1: box1, 5: box5}},
        )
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
        with pytest.raises(DevelopmentRefusalError) as err:
            evaluate_development_return(loaded, request)
        field = {"C1": "box1", "C2": "variant"}[row["group"]]
        assert (err.value.stage, err.value.field) == ("admit", field), row["id"]
    lines = {
        "F1040_L12e": "wages_L12e_deduction",
        "F1040_L15": "us_1040_L15_taxable_income",
        "F1040_L16": "us_1040_L16_ordinary_tax",
        "F1040_L19": "us_form_8812_L14_credit",
        "F1040_L22": "us_1040_L22_tax_after_credits",
        "S8812_L9": "us_form_8812_L9_threshold",
        "F6251_L5": "us_form_6251_A5",
        "F6251_L11": "us_form_6251_A11",
        "F8959_L4": "us_form_8959_L4_total_medicare_wages",
        "F8959_L5": "us_form_8959_L5_threshold",
        "F8959_L12": "us_form_8959_L12_additional_medicare_wages_rrta",
    }
    for row in rows:
        box1, box5 = Decimal(row["box1"]), Decimal(row["box5"])
        amounts = _dependent_amounts(row)
        request = replace(
            _request(loaded, "Widow(er)", {"primary": box1}, amounts),
            w2_boxes={"primary": {1: box1, 5: box5}},
        )
        if row["admit"] == "no":
            with pytest.raises(DevelopmentRefusalError) as err:
                evaluate_development_return(loaded, request)
            field = "box5" if box5 > 200000 else "box1"
            assert (err.value.stage, err.value.field) == ("admit", field), row["id"]
            continue
        assert row["admit"] == "yes"
        assert evaluate_development_return(loaded, request) == pytest.approx(
            float(row["F1040_L24a"]), abs=1e-8, rel=0
        ), row["id"]
        runtime = loaded.graph.runtime(FilingStatus.qualifying_widow())
        for node, value in admit_and_prepare(loaded, request).node_inputs.items():
            runtime.set(node, value)
        for column, node in lines.items():
            assert runtime.eval(node) == pytest.approx(
                float(row[column]), abs=1e-8, rel=0
            ), (row["id"], column)


def _request(loaded, status, wages, amounts):
    (household,) = [
        h for h in loaded.coverage["households"] if h["filing_status"] == status
    ]
    policy = household["dependents"]
    return DevelopmentReturnRequest(
        filing_status=status,
        route="Ordinary",
        confirmations=dict.fromkeys(policy["confirm_true"], True),
        spouse_confirmations=dict.fromkeys(household["spouse_confirm_true"], True),
        exclusions=dict.fromkeys(policy["exclude_true"], True),
        w2_boxes={owner: {1: amount, 5: amount} for owner, amount in wages.items()},
        variant="dependents",
        variant_amounts={"return": amounts},
    )


@pytest.mark.requires_graph
def test_survivor_refusals():
    """Require the same qualifying child for the home and dependent tests."""
    loaded = load_development_year(2026)
    amounts = {"qualifying_children": 1, "other_dependents": 0, "supplied_limit": 0}
    request = _request(loaded, "Widow(er)", {"primary": 75000}, amounts)
    assert not request.spouse_confirmations
    admit_and_prepare(loaded, request)
    for name in request.confirmations:
        remaining = dict(request.confirmations)
        del remaining[name]
        for override in ({}, {name: False}, {name: None}):
            with pytest.raises(DevelopmentRefusalError) as exc:
                admit_and_prepare(
                    loaded, replace(request, confirmations=remaining | override)
                )
            assert exc.value.field == f"confirmations.{name}"
    for children, others, expected_field in [
        (0, 0, "count_total"),
        (0, 1, "us_form_8812_L6"),
        (1, 1, "us_form_8812_L6"),
        (4, 0, "count_total"),
        (1.5, 0, "us_form_8812_L4"),
    ]:
        invalid = amounts | {
            "qualifying_children": children,
            "other_dependents": others,
        }
        with pytest.raises(DevelopmentRefusalError) as refusal:
            admit_and_prepare(
                loaded, replace(request, variant_amounts={"return": invalid})
            )
        assert refusal.value.field == expected_field
    for variant in (
        None,
        "care",
        "saver_credit",
        "hsa",
        "self_employment",
        "interest_dividends",
    ):
        with pytest.raises(DevelopmentRefusalError) as exc:
            admit_and_prepare(loaded, replace(request, variant=variant))
        assert exc.value.field == "variant"
    with pytest.raises(DevelopmentRefusalError) as exc:
        admit_and_prepare(
            loaded,
            replace(request, w2_boxes={**request.w2_boxes, "spouse": {1: 0, 5: 0}}),
        )
    assert exc.value.field == "w2_boxes.spouse"


@pytest.mark.requires_graph
def test_dependent_refusals():
    """A missing count, overlapping eligibility or an unverified limit cannot silently pass."""
    loaded = load_development_year(2026)
    amounts = {"qualifying_children": 1, "other_dependents": 0, "supplied_limit": 0}
    request = _request(loaded, "Head_of_House", {"primary": 75000}, amounts)
    with pytest.raises(DevelopmentRefusalError) as exc:
        evaluate_development_return(loaded, request)
    assert (exc.value.stage, exc.value.field) == ("evaluate", "us_form_8812_Mismatch")
    for variant in (None, "saver_credit", "hsa"):
        with pytest.raises(DevelopmentRefusalError) as exc:
            admit_and_prepare(loaded, replace(request, variant=variant))
        assert exc.value.field == "variant"
    for fact in request.confirmations:
        for missing in (True, False):
            flags = dict(request.confirmations)
            if missing:
                del flags[fact]
            else:
                flags[fact] = False
            with pytest.raises(DevelopmentRefusalError) as exc:
                admit_and_prepare(loaded, replace(request, confirmations=flags))
            assert exc.value.field == "confirmations." + fact
    for field in amounts:
        partial = dict(amounts)
        del partial[field]
        with pytest.raises(DevelopmentRefusalError) as exc:
            admit_and_prepare(
                loaded, replace(request, variant_amounts={"return": partial})
            )
        assert exc.value.field == "variant_amounts.return." + field
    for children, others in [
        (0, 0),
        (1, 3),
        (1.5, 0),
        (True, 0),
        (-1, 2),
        (0, Decimal("1.00000000000000000001")),
    ]:
        invalid = dict(amounts, qualifying_children=children, other_dependents=others)
        with pytest.raises(DevelopmentRefusalError) as exc:
            admit_and_prepare(
                loaded, replace(request, variant_amounts={"return": invalid})
            )
        assert exc.value.stage == "admit"


@pytest.mark.requires_graph
def test_dependent_households():
    """Exercise all three filing statuses from independent cases, including refusals."""
    loaded = load_development_year(2026)
    path = Path(__file__).parent / "fixtures/dependent-households-2026/cases.csv"
    with path.open(encoding="utf-8") as stream:
        rows = list(csv.DictReader(stream))
    assert len(rows) == len({row["id"] for row in rows}) == 33
    assert {r["id"] for r in rows if r["admit"] == "REFUSE"} == {
        f"{prefix}-{suffix}" for prefix in "SHJ" for suffix in ("A0", "D2")
    }
    statuses = {"single": "Single", "mfj": "Married/Joint", "hoh": "Head_of_House"}
    for row in rows:
        key = row["id"]
        status = statuses[row["status"]]
        wages = {"primary": Decimal(row["W2_box1_primary"])}
        if status == "Married/Joint":
            wages["spouse"] = Decimal(row["W2_box1_spouse"])
        amounts = _dependent_amounts(row)
        request = _request(loaded, status, wages, amounts)
        for owner, boxes in request.w2_boxes.items():
            assert boxes[5] == Decimal(row[f"W2_box5_{owner}"])
        if row["admit"] == "REFUSE":
            with pytest.raises(DevelopmentRefusalError) as exc:
                evaluate_development_return(loaded, request)
            assert (exc.value.stage, exc.value.field) == ("admit", "box1"), key
            continue
        assert row["admit"] == "ADMIT"
        result = evaluate_development_return(loaded, request)
        assert result == pytest.approx(float(row["F1040_L24a"]), abs=1e-8, rel=0), key
        amounts["supplied_limit"] += Decimal("0.0001")
        with pytest.raises(DevelopmentRefusalError) as exc:
            evaluate_development_return(loaded, request)
        assert (exc.value.stage, exc.value.field) == (
            "evaluate",
            "us_form_8812_Mismatch",
        ), key

"""Joint development returns with care, saver and child credits."""

import csv
from copy import deepcopy
from dataclasses import replace
from decimal import Decimal, localcontext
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


def _joint(coverage):
    (joint,) = [
        h for h in coverage["households"] if h["filing_status"] == "Married/Joint"
    ]
    return joint


def _request(loaded, boxes, amounts):
    policy = _joint(loaded.coverage)["care_saver"]
    return DevelopmentReturnRequest(
        filing_status="Married/Joint",
        route="Ordinary",
        confirmations=dict.fromkeys(policy["confirm_true"], True),
        spouse_confirmations=dict.fromkeys(policy["spouse_confirm_true"], True),
        exclusions=dict.fromkeys(policy["exclude_true"], True),
        w2_boxes=boxes,
        variant="care_saver",
        variant_amounts=amounts,
    )


def _probe(loaded):
    # Admission only. The synthetic limit is for checking decimal preservation.
    return _request(
        loaded,
        {o: {1: 40000, 5: 40000} for o in ("primary", "spouse")},
        {
            **{
                o: {
                    "w2_box10": 0,
                    "roth_ira": 0,
                    "w2_box12_code_d": 0,
                    "prior_distributions_owner_only": 0,
                }
                for o in ("primary", "spouse")
            },
            "both": {"prior_distributions_joint_years": 0},
            "return": {
                "qualifying_children": 1,
                "other_dependents": 0,
                "qualifying_persons": 1,
                "qualified_expenses": 2500,
                "supplied_limit": Decimal("1.2345"),
            },
        },
    )


def test_care_saver_policy():
    """Require both owners and replace mutually exclusive credit confirmations."""
    loaded = load_development_year(2026)
    households = loaded.coverage["households"]
    assert [h["filing_status"] for h in households if "care_saver" in h] == [
        "Married/Joint"
    ]
    joint = _joint(loaded.coverage)
    policy = joint["care_saver"]
    care = joint["care"]
    saver = joint["saver_credit"]
    assert set(policy["confirm_true"]) == (
        (set(care["confirm_true"]) | set(saver["confirm_true"]))
        - {"CareAndDependentCreditsOnly", "NoOtherCredits", "NoDependents"}
    ) | {"CareSaverAndDependentCreditsOnly"}
    assert policy["spouse_confirm_true"] == saver["spouse_confirm_true"]
    for key in (
        "box1",
        "whole_cents",
        "exclude_true",
        "count_total",
        "inactive_care_zero",
        "inactive_dependents_zero",
    ):
        assert policy[key] == care[key]
    assert policy["inactive_saver_zero"] == []
    expected = deepcopy(care["required_amounts"])
    expected["us_form_8812_L13"]["whole_cents"] = False
    expected.update(
        {k: {**v, "whole_cents": True} for k, v in saver["required_amounts"].items()}
    )
    assert policy["required_amounts"] == expected
    req = _probe(loaded)
    for bucket in ("confirmations", "spouse_confirmations"):
        for key in getattr(req, bucket):
            flags = dict(getattr(req, bucket))
            for bad in (False, None):
                if bad is None:
                    del flags[key]
                else:
                    flags[key] = bad
                with pytest.raises(DevelopmentRefusalError) as exc:
                    admit_and_prepare(loaded, replace(req, **{bucket: flags}))
                assert exc.value.field == f"{bucket}.{key}"
    for owner, fields in req.variant_amounts.items():
        for name in fields:
            partial = deepcopy(req.variant_amounts)
            del partial[owner][name]
            with pytest.raises(DevelopmentRefusalError) as exc:
                admit_and_prepare(loaded, replace(req, variant_amounts=partial))
            assert exc.value.field == f"variant_amounts.{owner}.{name}"


def test_per_amount_cent_policy():
    """Exercise both override directions and inheritance independently of tax values."""
    loaded = load_development_year(2026)
    req = _probe(loaded)
    nodes = loaded.coverage["input_nodes"]
    values = admit_and_prepare(loaded, req).node_inputs
    assert values[nodes["us_form_8812_L13"]] == 1.2345
    assert values[nodes["us_form_8880_L1a"]] == 0
    modified = replace(loaded, coverage=deepcopy(loaded.coverage))
    policy = _joint(modified.coverage)["care_saver"]
    rules = policy["required_amounts"]
    assert policy["amounts_whole_cents"] is True
    del rules["us_form_8812_L13"]["whole_cents"]
    with pytest.raises(DevelopmentRefusalError) as exc:
        admit_and_prepare(modified, req)
    assert exc.value.field == "variant_amounts.return.supplied_limit"
    policy["amounts_whole_cents"] = False
    admit_and_prepare(modified, req)
    bad = deepcopy(req.variant_amounts)
    bad["primary"]["roth_ira"] = Decimal("10.01000000000000000000000000000001")
    with localcontext() as ctx:
        ctx.prec = 3
        with pytest.raises(DevelopmentRefusalError) as exc:
            admit_and_prepare(modified, replace(req, variant_amounts=bad))
    assert exc.value.field == "variant_amounts.primary.roth_ira"
    for invalid in (0, 1, None, "false"):
        rules["us_form_8880_L1a"]["whole_cents"] = invalid
        with pytest.raises(DevelopmentRefusalError) as exc:
            admit_and_prepare(modified, req)
        assert (exc.value.stage, exc.value.field) == (
            "admit",
            "care_saver.required_amounts",
        )


def _case(loaded, row):
    owners = ("primary", "spouse")
    boxes = {o: {n: Decimal(row[f"W2_box{n}_{o}"]) for n in (1, 5)} for o in owners}
    amounts = {
        o: {
            "w2_box10": 0,
            "roth_ira": Decimal(row["Roth_" + o]),
            "w2_box12_code_d": Decimal(row["W2_box12D_" + o]),
            "prior_distributions_owner_only": Decimal(row["dist_only_" + o]),
        }
        for o in owners
    }
    amounts["both"] = {"prior_distributions_joint_years": Decimal(row["dist_shared"])}
    amounts["return"] = {
        "qualifying_children": int(row["n_qualifying_children"]),
        "other_dependents": 0,
        "qualifying_persons": int(row["n_care_persons"]),
        "qualified_expenses": Decimal(row["total_qualified_expenses"]),
        "supplied_limit": Decimal(row["S8812_L13"]),
    }
    return _request(loaded, boxes, amounts)


def test_joint_credit_order():
    """Check intermediate credits even when a different split could give the same total."""
    from tenforty.graphlib import FilingStatus, Runtime

    loaded = load_development_year(2026)
    path = Path(__file__).parent / "fixtures/care-saver-households-2026/cases.csv"
    with path.open(encoding="utf-8") as stream:
        rows = list(csv.DictReader(stream))
    assert [row["id"] for row in rows] == [f"CS{i}" for i in range(1, 9)]
    nodes = {
        "F8880_L4a": "us_form_8880_L4a_distributions_a",
        "F8880_L4b": "us_form_8880_L4b_distributions_b",
        "F8880_L7": "us_form_8880_L7_credit_base",
        "F8880_L9": "us_form_8880_L9_per_dollar",
        "F8880_L10": "us_form_8880_L10_tentative_credit",
        "F8880_L11": "us_form_8880_L11_tax_limit",
        "F8880_L12": "us_form_8880_L12_savers_credit",
        "S3_L2": "us_schedule_3_L2_care",
        "S3_L4": "us_schedule_3_L4_saver_credit",
        "S3_L8": "us_schedule_3_L8_credits",
        "F8959_L1": "wages_Medicare",
    }
    for row in rows:
        key = row["id"]
        req = _case(loaded, row)
        result = evaluate_development_return(loaded, req)
        assert result == pytest.approx(float(row["F1040_L24a"]), abs=1e-8, rel=0), key
        runtime = Runtime(loaded.graph, FilingStatus.married_joint())
        for name, value in admit_and_prepare(loaded, req).node_inputs.items():
            runtime.set(name, value)
        stop = ""
        if runtime.eval(nodes["F8880_L7"]) == 0:
            stop = "line 7 zero"
        elif runtime.eval(nodes["F8880_L9"]) == 0:
            stop = "line 9 zero"
        assert stop == row["F8880_stop"], key
        for field, name in nodes.items():
            if row[field]:
                assert runtime.eval(name) == pytest.approx(
                    float(row[field]), abs=1e-8, rel=0
                ), (key, field)
        if Decimal(row["S3_L4"]) > 0:
            # Leaving the saver offset out of the provisional limit must refuse.
            req.variant_amounts["return"]["supplied_limit"] = Decimal(
                row["F1040_L18"]
            ) - Decimal(row["S3_L2"])
            with pytest.raises(DevelopmentRefusalError) as exc:
                evaluate_development_return(loaded, req)
            assert (exc.value.stage, exc.value.field) == (
                "evaluate",
                "us_form_8812_Mismatch",
            ), key

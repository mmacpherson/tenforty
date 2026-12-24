"""One Schedule C on a joint development return with one or two W-2s."""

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
from tests.fixtures.se_lines_2026 import MIXED_LINES

pytestmark = pytest.mark.requires_graph
OWNERS = ("primary", "spouse")
BOXES = {
    "primary": {1: 175000, 3: 184500, 5: 185000},
    "spouse": {1: 60000, 3: 70000, 5: 70000},
}


def _request(loaded, owner, boxes, profit, supplied):
    (joint,) = [
        h
        for h in loaded.coverage["households"]
        if h["filing_status"] == "Married/Joint"
    ]
    jobs = "both" if len(boxes) == 2 else next(iter(boxes))
    variant = f"se_{owner}_{jobs}_w2"
    policy = joint[variant]
    return DevelopmentReturnRequest(
        filing_status="Married/Joint",
        route="Ordinary",
        variant=variant,
        confirmations=dict.fromkeys(policy["confirm_true"], True),
        spouse_confirmations=dict.fromkeys(policy["spouse_confirm_true"], True),
        exclusions=dict.fromkeys(joint["exclude_true"], True),
        w2_boxes=boxes,
        variant_amounts={
            owner: {"schedule_c_profit": profit},
            "return": {"provisional_line_13b": supplied},
        },
    )


@pytest.mark.parametrize("owner", OWNERS)
@pytest.mark.parametrize("workers", [OWNERS, ("primary",), ("spouse",)])
def test_only_business_owner_consumes_social_security_base(owner, workers):
    """Exercise both ownership directions and every explicitly declared job pattern."""
    loaded = load_development_year(2026)
    boxes = {k: BOXES[k] for k in workers}
    # A sentinel for preparation only, never an expected tax value.
    req = _request(loaded, owner, boxes, 10000, 1)
    for person, flags in zip(
        OWNERS, (req.confirmations, req.spouse_confirmations), strict=True
    ):
        expected = (
            "OneW2"
            if person in workers
            else ("NoW2" if person == owner else "NoIncome")
        )
        assert set(flags) & {"OneW2", "NoIncome", "NoW2"} == {expected}
        assert {"Under65", "NotBlind", "NotClaimable"} <= flags.keys()
    assert {
        "SoleOwnerOnly",
        "NoJointVenture",
        "NoCommunityAllocation",
        "NoOtherBusiness",
    } <= req.confirmations.keys()
    prepared = admit_and_prepare(loaded, req)
    assert prepared.node_inputs["us_schedule_se_L8a_w2_ss_wages"] == (
        boxes[owner][3] if owner in boxes else 0
    )
    for person, key in zip(OWNERS, ("First", "Second"), strict=True):
        for num, suffix in [(1, ""), (5, "Med")]:
            assert prepared.node_inputs[f"wages_{key}{suffix}"] == (
                boxes[person][num] if person in workers else 0
            )
    for attr in ("confirmations", "spouse_confirmations"):
        flags = getattr(req, attr)
        for flag in flags:
            with pytest.raises(DevelopmentRefusalError):
                admit_and_prepare(
                    loaded,
                    replace(
                        req, **{attr: {k: v for k, v in flags.items() if k != flag}}
                    ),
                )
    for worker in workers:
        for key in (1, 3, 5):
            partial = {k: v for k, v in boxes[worker].items() if k != key}
            with pytest.raises(DevelopmentRefusalError):
                admit_and_prepare(
                    loaded, replace(req, w2_boxes=boxes | {worker: partial})
                )
        with pytest.raises(DevelopmentRefusalError):
            admit_and_prepare(
                loaded, replace(req, w2_boxes=boxes | {worker: boxes[worker] | {3: 0}})
            )
    other = "spouse" if owner == "primary" else "primary"
    extra = {other: {"schedule_c_profit": 10000}}
    for invalid in (
        replace(req, variant=None),
        replace(req, w2_boxes={}),
        replace(req, variant_amounts=req.variant_amounts | extra),
        replace(req, variant_amounts=extra | {"return": {"provisional_line_13b": 1}}),
    ):
        with pytest.raises(DevelopmentRefusalError):
            admit_and_prepare(loaded, invalid)
    with pytest.raises(DevelopmentRefusalError) as err:
        evaluate_development_return(loaded, req)
    assert err.value.field == "se_scope_Mismatch"


def test_joint_box_bounds():
    """Check wage limits on the combined return and covered wages per person."""
    loaded = load_development_year(2026)
    req = _request(loaded, "primary", BOXES, 10000, 1)
    for amount in (Decimal("26819.99"), Decimal("300000.01"), Decimal("26820.001")):
        wage = max(amount, Decimal(30000))
        with pytest.raises(DevelopmentRefusalError):
            admit_and_prepare(
                loaded,
                _request(
                    loaded,
                    "spouse",
                    {"primary": {1: amount, 3: min(wage, 184500), 5: wage}},
                    10000,
                    1,
                ),
            )
    for spouse in (
        {1: 60000, 3: 140000.01, 5: 140000.01},
        {1: 60000, 3: 59000, 5: 59000},
    ):
        with pytest.raises(DevelopmentRefusalError):
            admit_and_prepare(loaded, replace(req, w2_boxes=BOXES | {"spouse": spouse}))


def test_joint_se_manifest():
    """Keep ownership, guard exceptions and numeric bounds explicit on every joint variant."""
    loaded = load_development_year(2026)
    (joint,) = [
        h
        for h in loaded.coverage["households"]
        if h["filing_status"] == "Married/Joint"
    ]
    for owner in OWNERS:
        for jobs in (*OWNERS, "both"):
            policy = joint[f"se_{owner}_{jobs}_w2"]
            binding = policy["box3"]
            assert binding["input"] == "us_schedule_se_L8a"
            assert binding["box5_cap"] == 184500
            assert binding["owner_from"] == "us_schedule_1_L3"
            assert policy["required_amounts"][binding["owner_from"]]["owner"] == owner
            assert binding["w2_owners"] == (list(OWNERS) if jobs == "both" else [jobs])
            assert policy["scope"]["max_amt_line6"] == 244500
            assert policy["scope"]["max_pre_qbi_taxable"] == 403500
            assert policy["scope"]["min_se_earnings"] == 400
            assert (
                policy["box1"]["total_min_inclusive"]
                == policy["scope"]["min_agi"]
                == 26820
            )
            assert policy["box1"]["total_max_inclusive"] == 300000
            assert policy["box5"]["total_max_inclusive"] == 325000
            assert policy["whole_cents"] is True
    req = _request(loaded, "spouse", BOXES, 10000, 1)
    joint[req.variant]["box3"]["owner_from"] = "se_scope_Supplied"
    with pytest.raises(DevelopmentRefusalError, match="Invalid business"):
        admit_and_prepare(loaded, req)


with (Path(__file__).parent / "fixtures/joint-one-business-2026/cases.csv").open(
    encoding="utf-8"
) as stream:
    CASES = list(csv.DictReader(stream))


REFUSALS = {
    "G5-1lo": ("admit", "box1"),
    "G6-1": ("evaluate", "se_scope_LowSE_earnings"),
    **dict.fromkeys(("G6-2", "G6-1n", "G6-P4lo"), ("evaluate", "se_scope_Minimum")),
    "G7-P2hi": ("evaluate", "se_scope_Ceiling"),
    "G7-P3hi": ("evaluate", "us_form_6251_OverBand"),
    "G8-2": ("admit", "box5"),
    "G8-2v": ("admit", "w2_boxes.spouse.3"),
    "G8-3": ("admit", "box1"),
}


def _read_case(row):
    # Only the wage and ceiling refusals omit the supplied line.
    # A sentinel lets us check that the earlier guard wins.
    if not row["QBI_stipulated_value"]:
        assert row["id"] in {"G5-1lo", "G7-P2hi", "G8-2", "G8-2v", "G8-3"}
    boxes = {}
    for person, suffix in zip(OWNERS, ("A", "B"), strict=True):
        if row["w2_" + suffix] == "yes":
            boxes[person] = {n: Decimal(row[f"box{n}_{suffix}"]) for n in (1, 3, 5)}
    owner = {"A": "primary", "B": "spouse"}[row["owner"]]
    return (
        owner,
        boxes,
        Decimal(row["profit"]),
        Decimal(row["QBI_stipulated_value"] or "1"),
    )


def test_inventory():
    """Retain all cases and distinguish every refusal."""
    assert len(CASES) == len({row["id"] for row in CASES}) == 48
    assert {row["id"] for row in CASES if row["admit"] == "no"} == REFUSALS.keys()


@pytest.mark.parametrize("row", CASES, ids=lambda row: row["id"])
def test_joint_se_return(row):
    """Check both Medicare components, Schedule SE and total tax or the precise refusal."""
    from tenforty.graphlib import FilingStatus, Runtime

    loaded = load_development_year(2026)
    owner, boxes, profit, supplied = _read_case(row)
    req = _request(loaded, owner, boxes, profit, supplied)
    if row["admit"] == "no":
        with pytest.raises(DevelopmentRefusalError) as exc:
            evaluate_development_return(loaded, req)
        assert (exc.value.stage, exc.value.field) == REFUSALS[row["id"]]
        return
    assert evaluate_development_return(loaded, req) == pytest.approx(
        float(row["F1040_L24a"]), abs=1e-8, rel=0
    )
    runtime = Runtime(loaded.graph, FilingStatus.married_joint())
    for name, amount in admit_and_prepare(loaded, req).node_inputs.items():
        runtime.set(name, amount)
    for field, node in MIXED_LINES.items():
        if (
            field in ("SE_L9", "SE_L10")
            and owner in boxes
            and boxes[owner][3] >= 184500
        ):
            assert row[field] == ""
            continue
        assert runtime.eval(node) == pytest.approx(
            float(row[field]), abs=1e-8, rel=0
        ), field
    req.variant_amounts["return"]["provisional_line_13b"] += Decimal("0.00000001")
    with pytest.raises(DevelopmentRefusalError) as exc:
        evaluate_development_return(loaded, req)
    assert exc.value.field == "se_scope_Mismatch"

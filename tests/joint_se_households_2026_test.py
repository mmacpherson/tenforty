"""One or two Schedules C on a joint development return with one or two W-2s."""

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
    profits = profit if owner == "both" else {owner: profit}
    return DevelopmentReturnRequest(
        filing_status="Married/Joint",
        route="Ordinary",
        variant=variant,
        confirmations=dict.fromkeys(policy["confirm_true"], True),
        spouse_confirmations=dict.fromkeys(policy["spouse_confirm_true"], True),
        exclusions=dict.fromkeys(joint["exclude_true"], True),
        w2_boxes=boxes,
        variant_amounts={
            **{
                person: {"schedule_c_profit": value}
                for person, value in profits.items()
            },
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
            with pytest.raises(DevelopmentRefusalError) as refusal:
                admit_and_prepare(
                    loaded,
                    replace(
                        req, **{attr: {k: v for k, v in flags.items() if k != flag}}
                    ),
                )
            assert refusal.value.field == f"{attr}.{flag}"
    for worker in workers:
        for key in (1, 3, 5):
            partial = {k: v for k, v in boxes[worker].items() if k != key}
            with pytest.raises(DevelopmentRefusalError) as refusal:
                admit_and_prepare(
                    loaded, replace(req, w2_boxes=boxes | {worker: partial})
                )
            assert refusal.value.field == f"w2_boxes.{worker}.{key}"
        with pytest.raises(DevelopmentRefusalError) as refusal:
            admit_and_prepare(
                loaded, replace(req, w2_boxes=boxes | {worker: boxes[worker] | {3: 0}})
            )
        assert refusal.value.field == f"w2_boxes.{worker}.3"
    other = "spouse" if owner == "primary" else "primary"
    extra = {other: {"schedule_c_profit": 10000}}
    for expected_field, invalid in (
        ("confirmations.NoAdditionalDeductions", replace(req, variant=None)),
        ("w2_boxes." + sorted(workers)[0], replace(req, w2_boxes={})),
        (
            f"variant_amounts.{other}",
            replace(req, variant_amounts=req.variant_amounts | extra),
        ),
        (
            f"variant_amounts.{owner}",
            replace(
                req, variant_amounts=extra | {"return": {"provisional_line_13b": 1}}
            ),
        ),
    ):
        with pytest.raises(DevelopmentRefusalError) as refusal:
            admit_and_prepare(loaded, invalid)
        assert refusal.value.field == expected_field
    with pytest.raises(DevelopmentRefusalError) as err:
        evaluate_development_return(loaded, req)
    assert err.value.field == "se_scope_Mismatch"


def test_joint_box_bounds():
    """Check wage limits on the combined return and covered wages per person."""
    loaded = load_development_year(2026)
    req = _request(loaded, "primary", BOXES, 10000, 1)
    for amount in (Decimal("26819.99"), Decimal("300000.01"), Decimal("26820.001")):
        wage = max(amount, Decimal(30000))
        with pytest.raises(DevelopmentRefusalError) as refusal:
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
        assert refusal.value.field == (
            "w2_boxes.primary.1" if amount.as_tuple().exponent < -2 else "box1"
        )
    for spouse in (
        {1: 60000, 3: 140000.01, 5: 140000.01},
        {1: 60000, 3: 59000, 5: 59000},
    ):
        with pytest.raises(DevelopmentRefusalError) as refusal:
            admit_and_prepare(loaded, replace(req, w2_boxes=BOXES | {"spouse": spouse}))
        assert refusal.value.field == (
            "box5" if spouse[5] > spouse[1] else "w2_boxes.spouse.5"
        )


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
            assert binding["owner_from"] == {
                "us_schedule_se_L8a": "us_schedule_1_FirstBusiness"
            }
            assert binding["box5_cap"] == 184500
            assert (
                policy["required_amounts"]["us_schedule_1_FirstBusiness"]["owner"]
                == owner
            )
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
    joint[req.variant]["box3"]["owner_from"]["us_schedule_se_L8a"] = "se_scope_Supplied"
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


with (Path(__file__).parent / "fixtures/joint-two-business-2026/cases.csv").open(
    encoding="utf-8"
) as stream:
    DUAL_CASES = list(csv.DictReader(stream))

DUAL_REFUSALS = {
    "G2-4n5": ("admit", "box5"),
    "G2-4n1": ("admit", "box1"),
    "G4-1lo": ("admit", "box1"),
    **dict.fromkeys(("G5-1", "G5-1s"), ("evaluate", "se_scope_LowSE_earnings")),
    **dict.fromkeys(
        ("G5-4", "G5-P4lo", "G5-P5lo", "G5-P5hi"), ("evaluate", "se_scope_Minimum")
    ),
    "G6-P2hi": ("evaluate", "se_scope_Ceiling"),
    "G6-P3hi": ("evaluate", "us_form_6251_OverBand"),
}


def _read_case(row):
    # Only the wage and ceiling refusals omit the supplied line.
    # A sentinel lets us check that the earlier guard wins.
    if not row["QBI_stipulated_value"] and "owner" in row:
        assert row["id"] in {"G5-1lo", "G7-P2hi", "G8-2", "G8-2v", "G8-3"}
    boxes = {}
    for person, suffix in zip(OWNERS, ("A", "B"), strict=True):
        assert row["w2_" + suffix] in ("yes", "no", "no (confirmed absent)")
        if row["w2_" + suffix] == "yes":
            boxes[person] = {n: Decimal(row[f"box{n}_{suffix}"]) for n in (1, 3, 5)}
    if "profit_B" in row:
        profits = {
            person: Decimal(row[f"profit_{suffix}"])
            for person, suffix in zip(OWNERS, ("A", "B"), strict=True)
        }
        assert row["QBI_stipulated_value"] or row["admit"] == "no"
        return "both", boxes, profits, Decimal(row["QBI_stipulated_value"] or "1")
    owner = {"A": "primary", "B": "spouse"}[row["owner"]]
    return (
        owner,
        boxes,
        Decimal(row["profit"]),
        Decimal(row["QBI_stipulated_value"] or "1"),
    )


def test_inventory():
    """Retain all cases and distinguish every refusal."""
    assert len(DUAL_CASES) == len({row["id"] for row in DUAL_CASES}) == 51
    assert {
        row["id"] for row in DUAL_CASES if row["admit"] == "no"
    } == DUAL_REFUSALS.keys()
    assert len(CASES) == len({row["id"] for row in CASES}) == 48
    assert {row["id"] for row in CASES if row["admit"] == "no"} == REFUSALS.keys()


@pytest.mark.parametrize(
    "row",
    CASES + DUAL_CASES,
    ids=lambda row: ("dual-" if "profit_B" in row else "one-") + row["id"],
)
def test_joint_se_return(row):
    """Check both Medicare components, Schedule SE and total tax or the precise refusal."""
    from tenforty.graphlib import FilingStatus

    loaded = load_development_year(2026)
    owner, boxes, profit, supplied = _read_case(row)
    req = _request(loaded, owner, boxes, profit, supplied)
    if row["admit"] == "no":
        with pytest.raises(DevelopmentRefusalError) as exc:
            evaluate_development_return(loaded, req)
        assert (exc.value.stage, exc.value.field) == (
            DUAL_REFUSALS if owner == "both" else REFUSALS
        )[row["id"]]
        return
    assert evaluate_development_return(loaded, req) == pytest.approx(
        float(row["F1040_L24a"]), abs=1e-8, rel=0
    )
    runtime = loaded.graph.runtime(FilingStatus.married_joint())
    for name, amount in admit_and_prepare(loaded, req).node_inputs.items():
        runtime.set(name, amount)
    for field, node in MIXED_LINES.items():
        if field.startswith("SE_"):
            schedules = (
                [(owner, "", "us_schedule_se")]
                if owner != "both"
                else [
                    ("primary", "_A", "us_schedule_se"),
                    ("spouse", "_B", "us_schedule_se_b"),
                ]
            )
            for who, suffix, form in schedules:
                column = field + suffix
                if (
                    field in ("SE_L9", "SE_L10")
                    and who in boxes
                    and boxes[who][3] >= 184500
                ):
                    assert row[column] == ""
                    continue
                assert runtime.eval(
                    node.replace("us_schedule_se", form)
                ) == pytest.approx(float(row[column]), abs=1e-8, rel=0), column
            continue
        assert runtime.eval(node) == pytest.approx(
            float(row[field]), abs=1e-8, rel=0
        ), field
    req.variant_amounts["return"]["provisional_line_13b"] += Decimal("0.00000001")
    with pytest.raises(DevelopmentRefusalError) as exc:
        evaluate_development_return(loaded, req)
    assert exc.value.field == "se_scope_Mismatch"


@pytest.mark.parametrize("workers", [OWNERS, ("primary",), ("spouse",)])
def test_two_business_ownership(workers):
    """Require both profits and bind each W-2 only to its own business."""
    loaded = load_development_year(2026)
    boxes = {k: BOXES[k] for k in workers}
    req = _request(loaded, "both", boxes, {"primary": 10000, "spouse": 20000}, 1)
    prepared = admit_and_prepare(loaded, req)
    assert {
        "SeparateSoleOwners",
        "NoJointVenture",
        "NoCommunityAllocation",
        "OneActiveDomesticQualifiedNonSSTBEach",
    } <= req.confirmations.keys()
    for who, label, prefix, flags in [
        ("primary", "First", "us_schedule_se", req.confirmations),
        ("spouse", "Second", "us_schedule_se_b", req.spouse_confirmations),
    ]:
        assert ("OneW2" if who in workers else "NoW2") in flags
        assert prepared.node_inputs[f"{prefix}_L8a_w2_ss_wages"] == (
            boxes[who][3] if who in workers else 0
        )
        assert (
            prepared.node_inputs[f"us_schedule_1_{label}Business"]
            == req.variant_amounts[who]["schedule_c_profit"]
        )
        for bad in (None, 0, Decimal("10000.001")):
            amounts = dict(req.variant_amounts)
            if bad is None:
                del amounts[who]
            else:
                amounts[who] = {"schedule_c_profit": bad}
            with pytest.raises(DevelopmentRefusalError) as refusal:
                admit_and_prepare(loaded, replace(req, variant_amounts=amounts))
            assert refusal.value.field == (
                f"variant_amounts.{who}"
                if bad is None
                else f"us_schedule_1_{label}Business"
                if bad == 0
                else f"variant_amounts.{who}.schedule_c_profit"
            )
    joint = next(
        h
        for h in loaded.coverage["households"]
        if h["filing_status"] == "Married/Joint"
    )
    bindings = joint[req.variant]["box3"]["owner_from"]
    assert bindings == {
        "us_schedule_se_L8a": "us_schedule_1_FirstBusiness",
        "us_schedule_se_b_L8a": "us_schedule_1_SecondBusiness",
    }
    bindings["us_schedule_se_b_L8a"] = bindings["us_schedule_se_L8a"]
    with pytest.raises(DevelopmentRefusalError, match="Invalid business"):
        admit_and_prepare(loaded, req)

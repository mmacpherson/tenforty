"""Single with one W-2 and one active Schedule C business."""

import csv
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
from tests.fixtures.se_lines_2026 import MIXED_LINES

pytestmark = pytest.mark.requires_graph
VARIANT = "self_employment_w2"
WAGE_TAX = "us_form_8959_L12_additional_medicare_wages_rrta"


def _single(loaded):
    (single,) = [
        h for h in loaded.coverage["households"] if h["filing_status"] == "Single"
    ]
    return single


def _request(loaded, boxes, profit, supplied):
    single = _single(loaded)
    return DevelopmentReturnRequest(
        filing_status="Single",
        route="Ordinary",
        variant=VARIANT,
        confirmations=dict.fromkeys(single[VARIANT]["confirm_true"], True),
        exclusions=dict.fromkeys(single["exclude_true"], True),
        w2_boxes={"primary": boxes},
        variant_amounts={
            "primary": {"schedule_c_profit": profit},
            "return": {"provisional_line_13b": supplied},
        },
    )


def _probe(loaded):
    # Distinct boxes exercise the bindings. The line 13b sentinel is for
    # preparation only and must never be used as an expected deduction.
    return _request(loaded, {1: 180000, 3: 184500, 5: 205000}, 10000, 1)


def test_mixed_contract():
    """Keep the wage Medicare exception local to the mixed path."""
    loaded = load_development_year(2026)
    coverage = loaded.coverage
    assert coverage["wage_medicare_guard"] == WAGE_TAX
    assert WAGE_TAX in coverage["require_zero"]
    for h in coverage["households"]:
        assert (VARIANT in h) == (h["filing_status"] == "Single")
        exceptions = {VARIANT} if h["filing_status"] == "Single" else set()
        if h["filing_status"] == "Married/Joint":
            exceptions = {
                f"se_{owner}_{jobs}_w2"
                for owner in ("primary", "spouse", "both")
                for jobs in ("primary", "spouse", "both")
            }
        expected = {key: [WAGE_TAX] for key in exceptions}
        if h["filing_status"] != "Married/Sep":
            expected.update(
                {v: ["us_schedule_1_LowAGI_eic"] for v in ("eic_children", "eic_three")}
            )
        if h["filing_status"] in ("Single", "Married/Joint"):
            expected["eic_childless"] = ["us_schedule_1_LowAGI_eic"]
        assert {
            k: v["allow_nonzero"]
            for k, v in h.items()
            if isinstance(v, dict) and "allow_nonzero" in v
        } == expected
    single = _single(loaded)
    mixed = single[VARIANT]
    se = single["self_employment"]
    assert mixed["allow_nonzero"] == [WAGE_TAX]
    assert mixed["required_amounts"] == se["required_amounts"]
    assert mixed["whole_cents"] is True
    assert set(mixed["confirm_true"]) == (
        set(se["confirm_true"]) - {"NoW2", "ScheduleCLine31Only"}
    ) | {
        "OneW2",
        "W2AndScheduleCLine31Only",
        "NoTips",
        "OrdinaryCoveredWagesOnly",
        "DeferralsAlreadyExcludedFromBox1",
    }
    assert mixed["scope"]["min_agi"] == mixed["box1"]["total_min_inclusive"] == 19540
    assert mixed["scope"]["min_se_earnings"] == 400
    assert mixed["scope"]["max_pre_qbi_taxable"] == 201750
    assert mixed["box1"]["total_max_inclusive"] == 220000
    assert mixed["box5"]["total_max_inclusive"] == 225000
    assert mixed["box5"]["at_least_box1"] is True
    assert mixed["box3"]["box5_cap"] == 184500
    assert mixed["box3"]["owner_from"] == {
        "us_schedule_se_L8a": "us_schedule_1_FirstBusiness"
    }
    assert mixed["inactive_social_security_zero"] == ["us_schedule_se_b_L8a"]
    assert single["inactive_social_security_zero"] == [
        "us_schedule_se_L8a",
        "us_schedule_se_b_L8a",
    ]
    prepared = admit_and_prepare(loaded, _probe(loaded))
    assert prepared.allow_nonzero == (WAGE_TAX,)
    assert {k: v for k, v in prepared.node_inputs.items() if v} == {
        "wages_First": 180000,
        "wages_FirstMed": 205000,
        "us_schedule_se_L8a_w2_ss_wages": 184500,
        "us_schedule_1_FirstBusiness": 10000,
        "se_scope_Supplied": 1,
    }


def test_require_covered_w2():
    """Require actual wage boxes and reject inconsistent wages before evaluation."""
    loaded = load_development_year(2026)
    req = _probe(loaded)
    boxes = req.w2_boxes["primary"]

    def reject(values):
        with pytest.raises(DevelopmentRefusalError) as error:
            admit_and_prepare(loaded, replace(req, w2_boxes={"primary": values}))
        assert error.value.stage == "admit"

    for number in boxes:
        reject({k: v for k, v in boxes.items() if k != number})
    for changes in (
        {3: 184499.99},
        {3: 184500.01},
        {3: 180000, 5: 180001},
        {3: 179999, 5: 179999},
        {5: 225000.01},
        {1: 220000.01, 5: 225000},
        {1: 19539.99},
        {7: 1},
        {3: True},
        {5: float("inf")},
    ):
        reject(boxes | changes)
    with localcontext() as ctx:
        ctx.prec = 3
        for number, v in boxes.items():
            reject(boxes | {number: Decimal(f"{v}.00000000000000000000001")})
    for name in req.confirmations:
        flags = dict(req.confirmations)
        del flags[name]
        for change in (flags, flags | {name: False}):
            with pytest.raises(DevelopmentRefusalError) as refusal:
                admit_and_prepare(loaded, replace(req, confirmations=change))
            assert refusal.value.field == f"confirmations.{name}"
    for amounts in (
        {"primary": {"schedule_c_profit": 10000}},
        {"return": {"provisional_line_13b": 1}},
    ):
        with pytest.raises(DevelopmentRefusalError) as refusal:
            admit_and_prepare(loaded, replace(req, variant_amounts=amounts))
        assert refusal.value.field == (
            "variant_amounts.return"
            if "primary" in amounts
            else "variant_amounts.primary"
        )
    for profit in (0, -1, Decimal("1.001")):
        with pytest.raises(DevelopmentRefusalError) as refusal:
            admit_and_prepare(loaded, _request(loaded, boxes, profit, 1))
        assert refusal.value.field == (
            "us_schedule_1_FirstBusiness"
            if profit == 0
            else "variant_amounts.primary.schedule_c_profit"
        )


def test_guard_exception_cannot_exempt_amt_or_another_variant():
    """Mutating the manifest cannot waive arbitrary post-evaluation checks."""
    loaded = load_development_year(2026)
    req = _probe(loaded)
    policy = _single(loaded)[VARIANT]
    policy["allow_nonzero"] = ["us_form_6251_A11"]
    with pytest.raises(DevelopmentRefusalError, match="wage Medicare"):
        admit_and_prepare(loaded, req)
    _single(loaded)["self_employment"]["allow_nonzero"] = [WAGE_TAX]
    with pytest.raises(DevelopmentRefusalError, match="wage Medicare"):
        admit_and_prepare(loaded, replace(req, variant="self_employment"))


def test_medicare_exception_preserves_qbi_check():
    """Removing the exception must stop the same mixed request one guard earlier."""
    loaded = load_development_year(2026)
    req = _probe(loaded)
    with pytest.raises(DevelopmentRefusalError) as error:
        evaluate_development_return(loaded, req)
    assert (error.value.stage, error.value.field) == ("evaluate", "se_scope_Mismatch")
    del _single(loaded)[VARIANT]["allow_nonzero"]
    with pytest.raises(DevelopmentRefusalError) as error:
        evaluate_development_return(loaded, req)
    assert (error.value.stage, error.value.field) == ("evaluate", WAGE_TAX)


REFUSALS = {
    "C7": ("admit", "box1"),
    "E2": ("admit", "box5"),
    "C3": ("evaluate", "se_scope_LowSE_earnings"),
    "C4": ("evaluate", "se_scope_Minimum"),
    "C5": ("evaluate", "se_scope_Minimum"),
    "A5": ("evaluate", "se_scope_Ceiling"),
    "D2-hi": ("evaluate", "se_scope_Ceiling"),
}
with (Path(__file__).parent / "fixtures/se-w2-households-2026/cases.csv").open(
    encoding="utf-8"
) as stream:
    CASES = list(csv.DictReader(stream))


def test_case_inventory():
    """Keep every independently derived boundary and refusal."""
    assert len(CASES) == len({r["id"] for r in CASES}) == 31
    assert {r["id"] for r in CASES if r["admit"] == "no"} == REFUSALS.keys()


@pytest.mark.parametrize("row", CASES, ids=lambda r: r["id"])
def test_mixed_return(row):
    """Verify the two distinct Medicare carries, QBI, AMT and total or the exact refusal."""
    from tenforty.graphlib import FilingStatus

    loaded = load_development_year(2026)
    boxes = {i: Decimal(row[f"box{i}"]) for i in (1, 3, 5)}
    req = _request(
        loaded, boxes, Decimal(row["profit"]), Decimal(row["QBI_stipulated_value"])
    )
    if row["admit"] == "no":
        with pytest.raises(DevelopmentRefusalError) as exc:
            evaluate_development_return(loaded, req)
        assert (exc.value.stage, exc.value.field) == REFUSALS[row["id"]]
        return
    assert row["QBI_deduction_basis"] == "stipulated"
    assert evaluate_development_return(loaded, req) == pytest.approx(
        float(row["F1040_L24a"]), abs=1e-8, rel=0
    )
    runtime = loaded.graph.runtime(FilingStatus.single())
    for name, amount in admit_and_prepare(loaded, req).node_inputs.items():
        runtime.set(name, amount)
    for field, node in MIXED_LINES.items():
        if field in ("SE_L9", "SE_L10") and boxes[3] >= 184500:
            assert row[field] == ""
            continue
        assert runtime.eval(node) == pytest.approx(
            float(row[field]), abs=1e-8, rel=0
        ), field
    req.variant_amounts["return"]["provisional_line_13b"] += Decimal("0.00000001")
    with pytest.raises(DevelopmentRefusalError) as exc:
        evaluate_development_return(loaded, req)
    assert exc.value.field == "se_scope_Mismatch"

"""Confirmed wage households only. Credits remain separate from line 24a."""

import csv
from dataclasses import replace
from decimal import Decimal, localcontext
from pathlib import Path

import pytest

from tests.development_runner import (
    DevelopmentRefusalError,
    DevelopmentReturnRequest,
    _filing_status_to_runtime,
    admit_and_prepare,
    evaluate_development_lines,
    load_development_year,
)

pytestmark = pytest.mark.requires_graph
FIXTURES = Path(__file__).parent / "fixtures/eic-actc-2026"


def _records(file):
    with (FIXTURES / file).open(encoding="utf-8") as stream:
        return list(csv.DictReader(stream))


def _request_for(loaded, row):
    status = {
        "single": "Single",
        "mfj": "Married/Joint",
        "hoh": "Head_of_House",
        "qss": "Widow(er)",
    }[row["status"]]
    children = int(row["child_count"])
    variant = {0: "eic_childless", 3: "eic_three"}.get(children, "eic_children")
    h = next(h for h in loaded.coverage["households"] if h["filing_status"] == status)
    v = h[variant]
    owners = {"primary": "p"}
    if status == "Married/Joint":
        owners["spouse"] = "s"
    amounts = {}
    if children:
        amounts["return"] = {
            "qualifying_children": children,
            "supplied_limit": Decimal(row["s8812_L13"]),
            "provisional_earned_income": Decimal(row["W"]),
        }
    if children == 3:
        for owner, prefix in owners.items():
            amounts[owner] = {
                f"w2_box{i}": Decimal(row[f"{prefix}_box{i}"]) for i in (4, 6)
            }
    return DevelopmentReturnRequest(
        filing_status=status,
        route="Ordinary",
        variant=variant,
        confirmations=dict.fromkeys(v["confirm_true"], True),
        spouse_confirmations=dict.fromkeys(v["spouse_confirm_true"], True),
        exclusions=dict.fromkeys(v["exclude_true"], True),
        w2_boxes={
            owner: {i: Decimal(row[f"{p}_box{i}"]) for i in (1, 5)}
            for owner, p in owners.items()
        },
        variant_amounts=amounts,
    )


def test_refundable_households_describe_all_required_facts():
    """Require wording for both filers and each exclusion in every EIC variant."""
    coverage = load_development_year(2026).coverage
    descriptions = coverage["confirmation_descriptions"]
    variants = [
        policy
        for household in coverage["households"]
        for name, policy in household.items()
        if name.startswith("eic_")
    ]
    assert len(variants) == 10
    for policy in variants:
        for group in ("confirm_true", "spouse_confirm_true", "exclude_true"):
            for flag in policy[group]:
                assert descriptions[flag].strip(), flag
    payroll = descriptions["EachW2Boxes1And3And5Equal"]
    for condition in ("each W-2", "1, 3 and 5", "6.2%", "1.45%", "half up"):
        assert condition in payroll


def test_refundable_lines_and_stops():
    """Check individual lines only where the independent worksheet completed them."""
    loaded = load_development_year(2026)
    rows = _records("cases.csv")
    branches = _records("branches.csv")
    assert len(rows) == len({r["id"] for r in rows}) == 209
    assert {
        (r["status"], int(r["child_count"])) for r in rows if r["admit"] == "yes"
    } == {
        (status, count)
        for status in ("single", "mfj", "hoh", "qss")
        for count in range(4)
        if count or status in ("single", "mfj")
    }
    assert [r["W"] for r in rows if r["admit"] == "no"] == ["0.99"]
    for row, branch in zip(rows, branches, strict=True):
        assert row["id"] == branch["id"]
        request = _request_for(loaded, row)
        if row["admit"] == "no":
            with pytest.raises(DevelopmentRefusalError) as exc:
                evaluate_development_lines(loaded, request)
            assert "box1" in exc.value.field
            continue
        lines = evaluate_development_lines(loaded, request)
        assert lines.keys() == {"L24a", "L27a", "L28"}
        for line, value in lines.items():
            assert value == pytest.approx(
                float(row["f1040_" + line]), abs=1e-8, rel=0
            ), (row["id"], line)
        prepared = admit_and_prepare(loaded, request)
        runtime = loaded.graph.runtime(_filing_status_to_runtime(request.filing_status))
        for key, value in prepared.node_inputs.items():
            runtime.set(key, value)
        assert runtime.eval("refunds_IIB") == int(
            row["s8812_partIIB_taken"] == "yes"
        ), row["id"]
        for line in ("4", "6", "7", "10", "11"):
            assert runtime.eval("us_form_6251_A" + line) == pytest.approx(
                float(row["f6251_L" + line]), abs=1e-8, rel=0
            ), (row["id"], "6251", line)
        for line, node in {
            "16a": "unused",
            "16b": "cap",
            "17": "available",
            "19": "excess",
            "20": "earned_credit",
            "21": "withheld",
            "22": "other",
            "23": "taxes",
            "24": "offset",
            "25": "net",
            "26": "larger",
            "27": "additional",
        }.items():
            expected = row["s8812_L" + line]
            if expected:
                assert runtime.eval("refunds_L" + line + "_" + node) == pytest.approx(
                    float(expected), abs=1e-8, rel=0
                ), (row["id"], line)


def test_only_confirmed_variants_can_use_the_lower_floor():
    """Remove each required fact and amount, including explicit zero amounts."""
    loaded = load_development_year(2026)
    for row in _records("cases.csv"):
        if row["W"] != "15000":
            continue
        req = _request_for(loaded, row)
        assert {
            "EmploymentSSNByDueDate",
            "USMainHomeAllYear",
            "NotAnEICChild",
            "NoDisallowanceOrForm8862",
            "ResidentAllYear",
            "ClaimApplicableRefundableCredits",
        } <= req.confirmations.keys()
        if row["child_count"] == "0":
            assert "AtLeastOneFilerAge25Through64" in req.confirmations
        else:
            assert {
                "SameChildrenForCTCAndEIC",
                "NoChildJointReturnOrCompetingClaim",
            } <= req.confirmations.keys()
        for bucket in ("confirmations", "exclusions", "spouse_confirmations"):
            flags = getattr(req, bucket)
            for key in flags:
                for invalid in (
                    dict(flags, **{key: False}),
                    {k: v for k, v in flags.items() if k != key},
                ):
                    with pytest.raises(DevelopmentRefusalError) as err:
                        admit_and_prepare(loaded, replace(req, **{bucket: invalid}))
                    assert key in err.value.field
        with pytest.raises(DevelopmentRefusalError) as refusal:
            admit_and_prepare(loaded, replace(req, variant=None))
        assert refusal.value.field == (
            "confirmations.NoCredits"
            if req.filing_status in ("Single", "Married/Joint")
            else "variant"
        )
        for owner, fields in req.variant_amounts.items():
            for key in fields:
                broken = dict(req.variant_amounts)
                broken[owner] = {k: v for k, v in fields.items() if k != key}
                with pytest.raises(DevelopmentRefusalError) as refusal:
                    admit_and_prepare(loaded, replace(req, variant_amounts=broken))
                assert refusal.value.field == f"variant_amounts.{owner}.{key}"
        if row["child_count"] != "0":
            for name, value in [
                ("provisional_earned_income", Decimal("15000.01")),
                ("qualifying_children", 0),
                ("qualifying_children", 2 if req.variant == "eic_three" else 3),
                ("supplied_limit", 1),
            ]:
                broken = dict(req.variant_amounts)
                broken["return"] = dict(broken["return"], **{name: value})
                with pytest.raises(DevelopmentRefusalError) as refusal:
                    evaluate_development_lines(
                        loaded, replace(req, variant_amounts=broken)
                    )
                assert (
                    refusal.value.field
                    == (
                        {
                            "provisional_earned_income": "refunds_L18a",
                            "qualifying_children": "count_total",
                            "supplied_limit": "us_form_8812_Mismatch",
                        }[name]
                    )
                )


def test_eic_lookup_matches_every_published_interval():
    """Published Pub. 1040 pp. 16-27 rows including all eight split intervals.

    Test lookup after eligibility. For separate filers stipulate the
    separated-spouse exception and at least one qualifying child.
    """
    loaded = load_development_year(2026)
    inputs = loaded.coverage["input_nodes"]
    table = FIXTURES.parent / "eic_table/eic_table_2026.csv"
    with table.open(encoding="utf-8") as stream:
        rows = list(csv.DictReader(stream))
    assert len(rows) == 1413
    for status in (
        "Single",
        "Married/Joint",
        "Head_of_House",
        "Widow(er)",
        "Married/Sep",
    ):
        runtime = loaded.graph.runtime(_filing_status_to_runtime(status))
        for node in loaded.graph.input_names():
            runtime.set(node, 0)
        if status == "Married/Sep":
            runtime.set(inputs["refunds_Apart"], 1)
        for count in range(1 if status == "Married/Sep" else 0, 4):
            column = ("mfj" if status == "Married/Joint" else "single") + f"_{count}"
            runtime.set(inputs["us_form_8812_L4"], count)
            for row in rows:
                lo, hi = int(row["at_least"]), int(row["but_less_than"])
                for wage in (lo, (lo + hi) / 2, hi - 0.01):
                    runtime.set(inputs["wages_First"], wage)
                    assert runtime.eval("refunds_L27a_eic") == int(row[column]), (
                        status,
                        count,
                        wage,
                    )


def test_three_child_payroll_uses_each_earners_own_wages():
    """Reject implausible withholding and payments attributed to the wrong earner."""
    loaded = load_development_year(2026)
    row = next(r for r in _records("cases.csv") if r["id"] == "MFJ3_15000")
    request = _request_for(loaded, row)
    assert "EachW2Boxes1And3And5Equal" in request.confirmations
    with localcontext() as ctx:
        ctx.prec = 3
        admit_and_prepare(loaded, request)
    for owner in ("primary", "spouse"):
        boxes = dict(request.w2_boxes)
        boxes[owner] = {**boxes[owner], 5: boxes[owner][5] + Decimal("0.01")}
        with pytest.raises(DevelopmentRefusalError, match="payroll"):
            admit_and_prepare(loaded, replace(request, w2_boxes=boxes))
        for key in ("w2_box4", "w2_box6"):
            for value in (
                Decimal("100000"),
                Decimal("0"),
                request.variant_amounts[owner][key] + Decimal("0.01"),
            ):
                amounts = dict(request.variant_amounts)
                amounts[owner] = {**amounts[owner], key: value}
                with pytest.raises(DevelopmentRefusalError, match="payroll"):
                    admit_and_prepare(loaded, replace(request, variant_amounts=amounts))
    # A correct household sum cannot make an ownership swap valid.
    amounts = dict(request.variant_amounts)
    amounts["primary"], amounts["spouse"] = amounts["spouse"], amounts["primary"]
    with pytest.raises(DevelopmentRefusalError, match="payroll"):
        admit_and_prepare(loaded, replace(request, variant_amounts=amounts))

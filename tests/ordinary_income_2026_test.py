"""Replay independent 2026 ordinary-income evidence, including worksheet controls."""

import csv
from dataclasses import replace
from decimal import Decimal
from pathlib import Path

import pytest

from tests.development_runner import (
    DevelopmentRefusalError,
    _evaluate_prepared,
    load_development_year,
)
from tests.fixtures.development_preparation import (
    SCALAR,
    OrdinaryFacts,
    _prepare,
    evaluate_returns_2026,
    result_2026,
)
from tests.fixtures.ordinary_lines_2026 import NODES

pytestmark = pytest.mark.requires_graph
ROOT = Path(__file__).parent / "fixtures/ordinary-2026"
STATUS = dict(
    S="Single", J="Married/Joint", M="Married/Sep", Q="Widow(er)", H="Head_of_House"
)
# Under $2^21, forty binary64 operations at a full ulp each cost < $1e-8.
ABS = 1e-8


def _rows():
    for group, size in (("signed", 43), ("1a", 62), ("age-blind", 60), ("wages", 161)):
        with (ROOT / group / "cases.csv").open(encoding="utf-8") as stream:
            rows = list(csv.DictReader(stream))
        assert len(rows) == size
        for row in rows:
            prefix = "provisional-" if row.get("PROV_f1040_24a") else ""
            yield pytest.param(row, id=prefix + row["id"])


@pytest.fixture(scope="module")
def loaded():
    """Share the private graph across the four evidence sets."""
    return load_development_year(2026)


def _request(loaded, row):
    status = STATUS[row.get("status") or row["filing_status"]]

    def amount(name):
        return Decimal(row.get(name) or "0")

    def aged(person):
        dob = row.get(person + "_dob")
        return bool(dob and dob < "1962-01-02")

    def boxes(key):
        return [Decimal(v) for v in row.get(key, row["W"]).split("|")]

    args = dict(
        year=2026,
        filing_status=status,
        w2_income=amount("W"),
        eitc_eligible=False,
        rental_income=amount("rental_income"),
        schedule_1_income=amount("schedule_1_8z"),
        taxable_interest=amount("taxable_interest"),
        ordinary_dividends=amount("ordinary_dividends"),
        tax_exempt_interest=amount("tax_exempt_interest"),
        qualified_tips=amount("tips") or amount("tips_in_W"),
        qualified_overtime=amount("overtime") or amount("overtime_in_W"),
        vehicle_loan_interest=amount("car_interest"),
        filer_65_or_older=aged("filer"),
        spouse_65_or_older=aged("spouse"),
        filer_blind=row.get("filer_blind") == "1",
        spouse_blind=row.get("spouse_blind") == "1",
    )
    confirmations = dict.fromkeys(
        loaded.coverage["ordinary_income"]["confirmations"], True
    )
    if status == "Married/Sep":
        confirmations["SpouseNotItemizing"] = True
        if args["spouse_65_or_older"] or args["spouse_blind"]:
            confirmations["SpouseNoGrossIncomeNotFilingNotClaimable"] = True
    joint = status == "Married/Joint"
    return OrdinaryFacts(
        confirmations,
        boxes("w2_box5")[0],
        [*boxes("w2_box1"), 0][1] if joint else None,
        [*boxes("w2_box5"), 0][1] if joint else None,
    ), args


def _expected(row):
    return {
        (
            ("f1040_" + key[1:])
            if key.startswith("L")
            else key.lower().replace("sch1_", "s1_").replace("sch2_", "s2_")
        ): value
        for key, value in row.items()
    }


def _prepare_case(loaded, facts, args):
    bound = SCALAR.bind(**args)
    bound.apply_defaults()
    return _prepare(loaded, facts, bound.arguments)


def _control(loaded, facts, args, field, node):
    # Exercise the line arithmetic separately, without admitting a return.
    with pytest.raises(DevelopmentRefusalError) as refusal:
        result_2026(loaded, facts, **args)
    assert refusal.value.field == field
    neutral = args | {field: 0}
    base = _prepare_case(loaded, facts, neutral)
    return replace(
        base,
        node_inputs=base.node_inputs
        | {loaded.coverage["input_nodes"][node]: float(args[field])},
    )


@pytest.mark.parametrize("row", list(_rows()))
def test_ordinary_lines(loaded, row):
    """Compare each numeric cell on the implemented lines, preserving skipped lines."""
    facts, args = _request(loaded, row)
    expected = _expected(row)
    provisional = bool(row.get("PROV_f1040_24a"))
    if provisional:
        assert not expected["f1040_24a"]
        prepared = _control(loaded, facts, args, "w2_income", "wages_First")
    elif args["schedule_1_income"] < 0:
        prepared = _control(
            loaded, facts, args, "schedule_1_income", "us_schedule_1_L8z"
        )
    elif args["filing_status"] == "Married/Sep" and args["qualified_tips"]:
        prepared = _control(loaded, facts, args, "qualified_tips", "us_schedule_1a_L4a")
    elif args["filing_status"] == "Married/Sep" and args["qualified_overtime"]:
        prepared = _control(
            loaded, facts, args, "qualified_overtime", "us_schedule_1a_L16a"
        )
    else:
        prepared = _prepare_case(loaded, facts, args)
        result = result_2026(loaded, facts, **args)
        assert result.federal_earned_income_credit == 0
        assert result.federal_total_tax == pytest.approx(
            float(expected["f1040_24a"]), abs=ABS, rel=0
        )
    lines = _evaluate_prepared(loaded, prepared, additional_outputs=NODES)
    lines["f1040_24a"] = lines.pop("L24a")
    for line, value in lines.items():
        cell = expected.get(line)
        if provisional and not cell:
            cell = expected.get("prov_" + line)
        if cell:
            assert value == pytest.approx(float(cell), abs=ABS, rel=0), line


def test_ordinary_batch_and_guards(loaded):
    """Exercise signed income in zip order and refuse missing attestations."""
    with (ROOT / "signed/cases.csv").open(encoding="utf-8") as stream:
        rows = [r for r in csv.DictReader(stream) if float(r["schedule_1_8z"]) >= 0]
    inputs = [_request(loaded, row) for row in rows]
    columns = {
        key: [
            float(a[key]) if isinstance(a[key], Decimal) else a[key] for _, a in inputs
        ]
        for key in inputs[0][1]
    }
    df = evaluate_returns_2026(
        loaded, [facts for facts, _ in inputs], mode="zip", **columns
    )
    assert df["federal_total_tax"].to_list() == pytest.approx(
        [float(r["f1040_24a"]) for r in rows], abs=ABS, rel=0
    )
    facts, args = inputs[0]
    assert evaluate_returns_2026(loaded, facts, **(args | {"w2_income": []})).is_empty()
    for name in facts.confirmations:
        for value in (False, None):
            flags = dict(facts.confirmations)
            if value is None:
                del flags[name]
            else:
                flags[name] = value
            with pytest.raises(DevelopmentRefusalError) as refusal:
                result_2026(loaded, replace(facts, confirmations=flags), **args)
            assert refusal.value.field == "confirmations." + name
    for key, value in (
        ("eitc_eligible", None),
        ("filer_blind", 1),
        ("num_dependents", 1),
        ("qualified_tips", 0.001),
        ("spouse_blind", True),
    ):
        with pytest.raises(DevelopmentRefusalError) as refusal:
            result_2026(loaded, facts, **(args | {key: value}))
        assert refusal.value.field == key


def test_separate_spouse_boxes_need_both_confirmations(loaded):
    """Refuse a spouse box when either separate-return condition is missing."""
    with (ROOT / "age-blind/cases.csv").open(encoding="utf-8") as stream:
        row = next(
            r
            for r in csv.DictReader(stream)
            if r["status"] == "M" and r["spouse_blind"] == "1"
        )
    facts, args = _request(loaded, row)
    for key in ("SpouseNotItemizing", "SpouseNoGrossIncomeNotFilingNotClaimable"):
        flags = dict(facts.confirmations)
        del flags[key]
        with pytest.raises(DevelopmentRefusalError) as refusal:
            result_2026(loaded, replace(facts, confirmations=flags), **args)
        assert refusal.value.field == "confirmations." + key


def test_ordinary_scope_boundaries(loaded):
    """Refuse unsupported amounts before executing any batch row."""
    with (ROOT / "wages/cases.csv").open(encoding="utf-8") as stream:
        facts, args = _request(loaded, next(csv.DictReader(stream)))
    for key, value, error in (
        ("w2_income", 1_500_000.01, "w2_income"),
        ("qualified_overtime", 1, "w2_income"),
        ("qualified_dividends", 1, "qualified_dividends"),
        ("rental_income", -61_000.01, "rental_income"),
        ("filer_65_or_older", True, "income"),
        ("tax_exempt_interest", -0.01, "tax_exempt_interest"),
    ):
        with pytest.raises(DevelopmentRefusalError) as refusal:
            evaluate_returns_2026(
                loaded, facts, mode="zip", **(args | {key: [args.get(key, 0), value]})
            )
        assert refusal.value.field == error
        assert refusal.value.row_index == 1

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


def _lines(prefix, nodes):
    return {prefix + k: v for k, v in nodes.items()}


NODES = {
    **_lines(
        "f1040_",
        {
            "1a": "wages_L1a_wages",
            "1z": "wages_L1z_earned",
            "2a": "wages_L2a_exempt_interest",
            "2b": "wages_L2b_interest",
            "3a": "wages_L3a_qualified",
            "3b": "wages_L3b_dividends",
            "8": "us_schedule_1_L10_other_income",
            "9": "wages_L9_income",
            "10": "us_schedule_1_L26_adjustments",
            "11a": "us_1040_L11a_agi",
            "11b": "us_1040_L11a_agi",
            "12d_boxes": "wages_L12d_boxes",
            "12e": "wages_L12e_deduction",
            "12f": "us_1040_L12f_charity",
            "13a": "us_schedule_1a_L44_additional",
            "13b": "se_scope_Supplied",
            "14": "us_1040_L14_deductions",
            "15": "us_1040_L15_taxable_income",
            "16": "us_1040_L16_ordinary_tax",
            "17": "us_1040_L17_additional_income_tax",
            "18": "us_1040_L18_tax_before_credits",
            "19": "us_form_8812_L14_credit",
            "20": "us_schedule_3_L8_credits",
            "21": "us_1040_L21_credits",
            "22": "us_1040_L22_tax_after_credits",
            "23": "us_schedule_2_L21_other_taxes",
        },
    ),
    **_lines(
        "s1_",
        {
            "3": "us_schedule_1_L3_business",
            "5": "us_schedule_1_L5_rental",
            "8z": "us_schedule_1_L8z_other",
            "9": "us_schedule_1_L9_total_other",
            "10": "us_schedule_1_L10_other_income",
            "15": "us_schedule_1_L15_half_se",
            "26": "us_schedule_1_L26_adjustments",
        },
    ),
    **_lines(
        "s2_",
        {
            "2": "us_form_6251_A11",
            "3": "us_schedule_2_L3_additional_tax",
            "4": "us_schedule_2_L4_se_tax",
            "11": "us_form_8959_L18_additional_medicare_se",
            "15": "us_schedule_2_L15_subtotal",
            "17b": "us_form_8959_L12_additional_medicare_wages_rrta",
            "17d": "us_schedule_2_L17d_medicare_total",
            "20": "us_schedule_2_L20_subtotal_two",
            "21": "us_schedule_2_L21_other_taxes",
        },
    ),
    **{
        "f6251_" + line: "us_form_6251_A" + line
        for line in "1a 1b 4 5 6 7 9 10 11".split()
    },
    "f6251_2a": "wages_L12e_deduction",
    "f8959_1": "wages_Medicare",
    "f8959_15": "us_form_8959_L4_total_medicare_wages",
    **{
        "f8959_" + key.split("_")[0]: "us_form_8959_L" + key
        for key in "2_unreported_tips 3_wages_8919 4_total_medicare_wages 5_threshold 6_excess_wages 7_additional_medicare_wages 8_rrta_compensation 9_threshold_rrta 10_excess_rrta 11_additional_medicare_rrta 12_additional_medicare_wages_rrta 13_se_income 14_threshold_se 16_remaining_threshold 17_se_subject_to_tax 18_additional_medicare_se".split()
    },
    **{
        "s1a_" + key.split("_")[0]: "us_schedule_1a_L" + key
        for key in "3_magi 9_tips_cap 13_tips_steps 14_tips_reduction 15_tips 21_overtime_cap 25_overtime_steps 26_overtime_reduction 27_overtime 30_vehicle_cap 34_vehicle_steps 35_vehicle_reduction 36_vehicle 40_senior_reduction 41_per_senior 42a_filer 42b_spouse 43_senior 44_additional".split()
    },
    "s1a_1": "us_1040_L11a_agi",
    **{
        "schb_" + key[0]: "us_schedule_b_L" + key
        for key in "2_total_interest 3_excluded 4_taxable_interest 6_dividends".split()
    },
}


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

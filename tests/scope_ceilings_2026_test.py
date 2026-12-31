"""Exercise the independent C1-C3 boundaries on the combined development graph."""

import csv
from dataclasses import replace
from decimal import Decimal
from fractions import Fraction
from pathlib import Path

import pytest

from tests.development_runner import (
    DevelopmentRefusalError,
    _evaluate_prepared,
    load_development_year,
)
from tests.fixtures.business_lines_2026 import phase_in_lines
from tests.fixtures.development_preparation import (
    SCALAR,
    BusinessPolicy,
    CombinedFacts,
    WageOwners,
    _prepare,
    result_2026,
)
from tests.fixtures.development_projection import project_2026
from tests.fixtures.projection_replay import range_inputs

pytestmark = pytest.mark.requires_graph
FILE = Path(__file__).parent / "fixtures/remaining-range-2026/cases.csv"
with FILE.open(encoding="utf-8") as stream:
    ROWS = list(csv.DictReader(stream))

ADJUSTMENT = "us_form_6251_SeparateAdjustment"
LINES = phase_in_lines()
LINES.update(
    {k.replace("seF_l", "sse_"): v for k, v in LINES.items() if k.startswith("seF_l")}
)
LINES.update(f6251_4_pre_mfs="us_form_6251_Before", f6251_4_mfs_addback=ADJUSTMENT)


@pytest.fixture(scope="module")
def loaded():
    """Use the exact development runtime."""
    return load_development_year(2026)


def _request(loaded, row):
    args = range_inputs(row)
    del args["num_eitc_children"]
    # Each row fails the income, investment or separate-filer test.
    args["eitc_eligible"] = False
    joint = row["in_status"] == "J"
    itemized = row["in_itemize"] == "yes"
    gains = bool(args["long_term_capital_gains"])
    prefix = "preferential" if gains else "ordinary"
    policy = loaded.coverage[prefix + ("_itemized" if itemized else "_income")]
    flags = dict.fromkeys(policy["confirmations"], True)
    if row["in_status"] == "M":
        flags["SpouseItemizes" if itemized else "SpouseNotItemizing"] = True
    if row["in_rental_trade_or_business"] == "no":
        flags["RentalNotBusiness461"] = True
    business = None
    if Decimal(row["in_schc_net_profit"]):
        del flags["NoQBIOrCarryovers"]
        active = dict.fromkeys(
            loaded.coverage["business_extension"]["confirmations"], True
        )
        if not joint:
            active["CoveredWagesEqualCappedBox1"] = True
        business = BusinessPolicy(active, False)
    facts = CombinedFacts(
        WageOwners(
            Decimal(row["w2_p_box5"]),
            Decimal(row["w2_s_box1"]) if joint else None,
            Decimal(row["w2_s_box5"]) if joint else None,
        ),
        ordinary=flags,
        itemized={k: flags.pop(k) for k in policy["deduction_confirmations"]}
        if itemized
        else None,
        business=business,
        gains=dict.fromkeys(policy["gain_confirmations"], True) if gains else None,
    )
    return facts, args


def _expected(row):
    return {
        key: float(Fraction(value.removeprefix("PROV_")))
        for key, value in row.items()
        if value and key in LINES
    }


@pytest.mark.parametrize("row", ROWS, ids=lambda r: "provisional-" + r["case_id"])
def test_scope(loaded, row):
    """Check every reached mapped line, including both sides of each MFS crossing."""
    facts, args = _request(loaded, row)
    if row["in_rental_trade_or_business"] == "yes":
        with pytest.raises(DevelopmentRefusalError) as error:
            result_2026(loaded, facts, **args)
        assert error.value.field == "rental_income"
        return
    expected = _expected(row)
    bound = SCALAR.bind(**args)
    bound.apply_defaults()
    prepared = _prepare(loaded, facts, bound.arguments)
    result = result_2026(loaded, facts, **args)
    assert result.federal_total_tax == expected["f1040_24a"]
    actual = _evaluate_prepared(
        loaded, prepared, additional_outputs={k: LINES[k] for k in expected}
    )
    for key, value in expected.items():
        assert actual[key] == value, key


@pytest.mark.parametrize("status, threshold", [("S", 256000), ("J", 512000)])
@pytest.mark.parametrize("delta", [Decimal("-0.01"), Decimal("0"), Decimal("0.01")])
def test_business_loss_without_rental(loaded, status, threshold, delta):
    """Apply the Form 461 line 15 threshold to Schedule C itself."""
    row = next(r for r in ROWS if r["case_id"] == f"C3-{status}-W90000-F-100000")
    facts, args = _request(loaded, row)
    field = (
        "self_employment_income" if status == "S" else "filer_self_employment_income"
    )
    args[field] = -threshold - delta
    if delta > 0:
        with pytest.raises(DevelopmentRefusalError) as error:
            result_2026(loaded, facts, **args)
        assert error.value.field == field
    else:
        result_2026(loaded, facts, **args)


def test_joint_split_must_preserve_the_cent(loaded):
    """Both supplied wages fit the transport. Their difference loses a cent."""
    row = next(r for r in ROWS if r["case_id"] == "C1-J-W5000000")
    facts, args = _request(loaded, row)
    args["w2_income"] = 10**15
    facts = replace(facts, owners=WageOwners(10**15, Decimal("0.01"), Decimal("0.01")))
    with pytest.raises(DevelopmentRefusalError) as error:
        result_2026(loaded, facts, **args)
    assert error.value.field == "primary_box1"


@pytest.mark.parametrize(
    "status, standard, start, base, medicare",
    [
        ("Single", 16100, 640600, "192979.25", 200000),
        ("Head_of_House", 24150, 640600, "191171", 200000),
        ("Married/Joint", 32200, 768700, "206583.50", 250000),
        ("Widow(er)", 32200, 768700, "206583.50", 200000),
    ],
)
def test_far_above_wage_boundary(status, standard, start, base, medicare):
    """Independent derivation in remaining-range-2026/evidence.md, wage-only tail."""
    wages = 50_000_000
    taxable = wages - standard
    regular = Decimal(base) + Decimal("0.37") * (taxable - start)
    tentative = Decimal("0.28") * wages - Decimal("0.02") * 244500
    assert regular > tentative
    additional = Decimal("0.009") * (wages - medicare)
    result = project_2026(year=2026, filing_status=status, w2_income=wages)
    assert result.total_tax == float(regular + additional)


def test_separate_line_four_published_example(loaded):
    """Published worked example, 2026 i6251 p. 9, line 4 (mfs-amt-2026/evidence.md)."""
    row = next(r for r in ROWS if r["case_id"] == "C1-M-W640200")
    facts, args = _request(loaded, row)
    args["w2_income"] = 660200
    facts = replace(facts, owners=WageOwners(660200))
    bound = SCALAR.bind(**args)
    bound.apply_defaults()
    lines = _evaluate_prepared(
        loaded,
        _prepare(loaded, facts, bound.arguments),
        additional_outputs={
            "before": "us_form_6251_Before",
            "after": "us_form_6251_A4",
        },
    )
    assert (lines["before"], lines["after"]) == (660200, 670200)

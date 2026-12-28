"""Owner-specific Schedule SE with family credits, distributions and benefits."""

import csv
from dataclasses import replace
from datetime import date
from decimal import Decimal
from pathlib import Path

import pytest

from tenforty import UnsupportedReturnError
from tenforty import evaluate_return as project_2026
from tests import qbi_property_2026_test as property_cases
from tests.development_runner import (
    DevelopmentRefusalError,
    _evaluate_prepared,
    load_development_year,
)
from tests.family_credits_2026_test import LINES, _key
from tests.fixtures.benefit_lines_2026 import NAMES
from tests.fixtures.development_preparation import (
    SCALAR,
    BusinessPolicy,
    CombinedFacts,
    FamilyCredits,
    WageOwners,
    _prepare,
    evaluate_returns_2026,
    result_2026,
)
from tests.fixtures.development_rates import marginal_rates_2026
from tests.fixtures.ordinary_lines_2026 import STATUS

pytestmark = pytest.mark.requires_graph
FILE = Path(__file__).parent / "fixtures/active-business-2026/composition/cases.csv"
with FILE.open(encoding="utf-8") as stream:
    ROWS = list(csv.DictReader(stream))
CASES = [r for r in ROWS if not r["in_overtime_reading"].startswith("A:")]


@pytest.fixture(scope="module")
def loaded():
    """Share one compiled year."""
    return load_development_year(2026)


def _request(loaded, row):
    """Use each earner's W-2 and Schedule C, preserving an explicit zero."""

    def amount(key):
        return Decimal(row[key] or 0)

    status = STATUS[row["in_filing_status"]]
    joint = status == "Married/Joint"
    count = int(row["in_qualifying_children_age8"])
    primary, spouse = amount("w2_P_box1"), amount("w2_S_box1")
    args = dict(
        year=2026,
        filing_status=status,
        w2_income=primary + spouse,
        num_dependents=count,
        num_ctc_dependents=count,
        num_eitc_children=count,
        standard_or_itemized="Standard",
        filer_65_or_older=amount("in_age_primary") >= 65,
        spouse_65_or_older=amount("in_age_spouse") >= 65,
        pensions=amount("in_pension_gross"),
        taxable_pensions=amount("in_pension_taxable")
        if amount("in_pension_gross")
        else None,
        social_security_benefits=amount("in_ss_net_benefits_primary"),
        qualified_overtime=amount("in_qualified_overtime"),
        qualified_tips=amount("in_qualified_tips_box7_primary"),
        vehicle_loan_interest=amount("in_qualified_car_interest"),
        incentive_stock_option_gains=amount("in_iso_amt_adjustment"),
    )
    cov = loaded.coverage
    ordinary = dict.fromkeys(cov["ordinary_income"]["confirmations"], True)
    del ordinary["NoCreditsBeyondAgeOrOtherTaxes"]
    first, second = amount("in_F_filer_schC_l31"), amount("in_F_spouse_schC_l31")
    business = None
    if first or second:
        del ordinary["NoQBIOrCarryovers"]
        business = BusinessPolicy(
            dict.fromkeys(cov["business_extension"]["confirmations"], True),
            spouse_business=bool(second),
            filer_business=bool(first),
        )
        args.update(
            filer_self_employment_income=first,
            spouse_self_employment_income=second,
            filer_social_security_wages=amount("w2_P_box3") + amount("w2_P_box7"),
            spouse_social_security_wages=amount("w2_S_box3") + amount("w2_S_box7"),
            qbi_is_sstb=False,
        )
    retirement = None
    if args["pensions"] or args["social_security_benefits"]:
        retirement = dict.fromkeys(cov["retirement"]["confirmations"], True)
        if args["social_security_benefits"]:
            del ordinary["NoDisabilityOrNontaxableBenefits"]
            retirement.update(
                dict.fromkeys(cov["retirement"]["benefit_confirmations"], True)
            )
    flags = dict.fromkeys(cov["investment_eic"]["confirmations"], True)
    for name in (
        "OnlySameEligibleChildrenForCTCAndEIC",
        "ChildrenInUSHomeAllYear",
        "EachW2Boxes1And3And5Equal",
        "NoAdditionalMedicareOrRailroadWithholding",
    ):
        del flags[name]
    family = cov["family_credits"]
    flags[family["payroll_confirmation"]] = True
    policy = FamilyCredits(
        flags,
        date(2026 - int(row["in_age_primary"]), 1, 2),
        date(2026 - int(row["in_age_spouse"]), 1, 2) if joint else None,
        family_confirmations=dict.fromkeys(family["confirmations"], True),
    )
    return CombinedFacts(
        WageOwners(
            amount("w2_P_box5"),
            spouse if joint else None,
            amount("w2_S_box5") if joint else None,
        ),
        ordinary=ordinary,
        business=business,
        retirement=retirement,
        investment_eic=policy,
    ), args


OUTPUTS = NAMES | LINES
ALIASES = {
    "q8995_l1i": "f8995_1i_c",
    "q8995_l1ii": "f8995_1ii_c",
    "eic_wsB_1d": "s1_15",
    "eic_wsB_4a": "f1040_1z",
    "eic_wsB_4b": "eic_earned_income",
    "eic_wsB_6": "eic_earned_income",
    "eic_wsB_7": "eic_first_lookup",
    "eic_wsB_8": "f1040_11a",
    "eic_wsB_10": "eic_agi_lookup",
    "eic_wsB_11": "f1040_27a",
}


def _expected(row):
    for column, cell in row.items():
        if not cell:
            continue
        name = (
            ALIASES.get(column, column)
            .replace("se_P_", "seF_")
            .replace("se_S_", "seB_")
            .replace("q8995_l", "f8995_")
            .replace("ssw_l", "ssb_l")
            .replace("schR_l", "schr_")
            .replace("s1a_l", "s1a_")
            .replace("s3_l", "s3_")
        )
        key = _key(name)
        if key in OUTPUTS:
            yield column, (OUTPUTS[key], float(cell.removeprefix("PROV_")))


@pytest.mark.parametrize("row", CASES, ids=lambda r: "provisional-" + r["in_case_id"])
def test_composition(loaded, row):
    """Compare owner and household amounts with the primary derivation."""
    facts, args = _request(loaded, row)
    assert args["w2_income"] == Decimal(
        row["in_W_boxes_1_and_5_before_overtime_addition"]
    )
    bound = SCALAR.bind(**args)
    bound.apply_defaults()
    prepared = _prepare(loaded, facts, bound.arguments)
    expected = dict(_expected(row))
    assert {
        "f1040_l11a",
        "f1040_l15",
        "f1040_l16",
        "f6251_l11",
        "f1040_l19",
        "f1040_l24a",
        "f1040_l27a",
        "f1040_l28",
    } <= expected.keys()
    if row["in_group"] == "B3":
        assert {"f1040_l6b", "f1040_l13a", "ssw_l18", "schR_l22"} <= expected.keys()
    else:
        assert {"q8995_l17", "f1040_l13b", "s1_l15"} <= expected.keys()
        assert ("f8959_l13" in expected) == any(
            row[f"se_{owner}_required"] == "yes" for owner in "PS"
        )
    actual = _evaluate_prepared(
        loaded, prepared, additional_outputs={k: v[0] for k, v in expected.items()}
    )
    for key, (_, amount) in expected.items():
        assert actual[key] == amount, key


def _scalar(row, args):
    eligible = bool(args["num_eitc_children"]) or any(
        25 <= int(row[k]) < 65 for k in ("in_age_primary", "in_age_spouse") if row[k]
    )
    return args | {"eitc_eligible": eligible}


def test_reading_and_batch(loaded):
    """Use only the included-overtime reading for every paired variant."""
    ids = {r["in_case_id"] for r in CASES}
    assert len(ROWS) == 86 and len(ids) == 62
    alternatives = {
        r["in_case_id"] for r in ROWS if r["in_overtime_reading"].startswith("A:")
    }
    assert len(alternatives) == 24
    assert {k + "-readingB" for k in alternatives} == {
        k for k in ids if k.endswith("-readingB")
    }
    requests = [_request(loaded, r) for r in CASES]
    frame = evaluate_returns_2026(
        loaded,
        [facts for facts, _ in requests],
        mode="zip",
        **{
            k: [a.get(k, SCALAR.parameters[k].default) for _, a in requests]
            for k in set().union(*(a for _, a in requests))
        },
    )
    for field, line in (
        ("federal_total_tax", "24a"),
        ("federal_earned_income_credit", "27a"),
        ("federal_child_tax_credit", "19"),
    ):
        assert frame[field].to_list() == [
            float(r["f1040_l" + line].removeprefix("PROV_")) for r in CASES
        ]


def test_covered_wages_are_per_person(loaded):
    """Multi-employer totals exhaust only the named owner's wage base."""
    for row in CASES:
        if row["in_group"] != "B1":
            continue
        facts, args = _request(loaded, row)
        owner = row["in_business_owner"]
        other = "spouse" if owner == "filer" else "filer"
        rates = marginal_rates_2026(loaded, facts, **args)
        assert owner + "_self_employment_income" in rates
        assert other + "_self_employment_income" not in rates
        scalar = _scalar(row, args)
        # Line 9 cannot fall below zero when box 3 plus box 7 exceeds line 7.
        capped = scalar | {owner + "_social_security_wages": 184500}
        more = capped | {owner + "_social_security_wages": 200000}
        assert project_2026(**capped).total_tax == project_2026(**more).total_tax
        with pytest.raises(DevelopmentRefusalError) as error:
            result_2026(
                loaded, facts, **(args | {owner + "_social_security_wages": 200000})
            )
        assert error.value.field == owner + "_social_security_wages"


def test_joint_zero_wages():
    """Omitted covered wages with no wages are zeros for either owner."""
    for owner, other in (("filer", "spouse"), ("spouse", "filer")):
        for profit in (100000, -10000):
            split = {
                "year": 2026,
                "filing_status": "Married/Joint",
                owner + "_self_employment_income": profit,
                other + "_self_employment_income": 0,
            }
            assert project_2026(**split) == project_2026(
                **split, filer_social_security_wages=0, spouse_social_security_wages=0
            )


@pytest.mark.parametrize("service", [True, False])
def test_sole_spouse_property(loaded, service):
    """Exchange both wage records and the sole business, retaining its property."""
    row = next(
        r
        for r in property_cases.ROWS
        if r["status"] == "J"
        and (r["sstb"] == "Y") == service
        and r["route_qbi_form"] == "8995-A"
        and Decimal(r["in_Y"])
        and Decimal(r["in_U"])
    )
    facts, args = property_cases._request(loaded, row)
    swapped = replace(
        facts,
        owners=WageOwners(
            facts.owners.spouse_box5,
            args["w2_income"] - facts.owners.spouse_box1,
            facts.owners.primary_box5,
        ),
        business=replace(facts.business, spouse_business=True, filer_business=False),
    )
    reverse = args.copy()
    for field in ("self_employment_income", "social_security_wages"):
        first, second = "filer_" + field, "spouse_" + field
        reverse[first], reverse[second] = args[second], args[first]
    before = result_2026(loaded, facts, **args)
    after = result_2026(loaded, swapped, **reverse)
    assert before.federal_qbi_deduction == after.federal_qbi_deduction
    assert before.total_tax == after.total_tax
    assert project_2026(**args).total_tax == project_2026(**reverse).total_tax
    before_rates = marginal_rates_2026(loaded, facts, **args)
    after_rates = marginal_rates_2026(loaded, swapped, **reverse)
    for name in ("qbi_w2_wages", "qbi_ubia"):
        assert before_rates[name] == after_rates[name]
    assert (
        before_rates["filer_self_employment_income"]
        == after_rates["spouse_self_employment_income"]
    )
    del reverse["qbi_is_sstb"]
    with pytest.raises(UnsupportedReturnError) as error:
        project_2026(**reverse)
    assert error.value.identifier == "qbi_is_sstb"


def test_owner_declarations(loaded):
    """Require at least one owner and refuse profit on an undeclared business."""
    facts, args = _request(loaded, CASES[0])
    for primary, spouse, field in (
        (False, False, "filer_business"),
        (False, True, "filer_self_employment_income"),
        (1, False, "filer_business"),
        (True, 0, "spouse_business"),
    ):
        policy = replace(facts.business, filer_business=primary, spouse_business=spouse)
        with pytest.raises(DevelopmentRefusalError) as error:
            result_2026(loaded, replace(facts, business=policy), **args)
        assert error.value.field == field

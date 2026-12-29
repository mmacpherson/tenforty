"""Independent 2026 family cases with deductions, capital gains and high wages."""

import csv
from datetime import date
from decimal import Decimal
from pathlib import Path

import pytest

from tests.development_runner import (
    DevelopmentRefusalError,
    _evaluate_prepared,
    load_development_year,
)
from tests.fixtures.business_lines_2026 import phase_in_lines
from tests.fixtures.child_lines_2026 import child_lines
from tests.fixtures.development_preparation import (
    SCALAR,
    BatchRefusal,
    BusinessPolicy,
    CombinedFacts,
    FamilyCredits,
    WageOwners,
    _prepare,
    evaluate_returns_2026,
    result_2026,
)
from tests.fixtures.development_rates import marginal_rate_2026, marginal_rates_2026
from tests.fixtures.ordinary_lines_2026 import AGE, STATUS

pytestmark = pytest.mark.requires_graph
with (Path(__file__).parent / "fixtures/family-credits-2026/gaps/cases.csv").open(
    encoding="utf-8"
) as stream:
    ROWS = list(csv.DictReader(stream))


@pytest.fixture(scope="module")
def loaded():
    """Load the private year for the full grid."""
    return load_development_year(2026)


def _request(loaded, row):
    def amount(key):
        return Decimal(row.get("in_" + key) or 0)

    status = STATUS[row["in_status"]]
    joint = status == "Married/Joint"
    separate = status == "Married/Sep"
    ages = [int(n) for n in row["in_kids"].strip("()").split(",") if n]
    # The primary-only joint controls leave the second W-2 blank.
    owners = WageOwners(
        Decimal(row["w2_p_box5"]),
        Decimal(row["w2_s_box1"] or 0) if joint else None,
        Decimal(row["w2_s_box5"] or 0) if joint else None,
    )
    apart = row["in_m_res"] == "apart"
    args = dict(
        year=2026,
        filing_status=status,
        w2_income=amount("W"),
        taxable_interest=amount("I"),
        long_term_capital_gains=amount("LT"),
        collectibles_gain=amount("sd18"),
        unrecaptured_section_1250_gain=amount("sd19"),
        qualified_tips=amount("tips"),
        qualified_overtime=amount("ot"),
        vehicle_loan_interest=amount("veh"),
        incentive_stock_option_gains=amount("X"),
        rental_income=amount("P"),
        schedule_1_income=amount("o8z") + amount("farm"),
        num_dependents=len(ages),
        num_ctc_dependents=sum(a < 17 for a in ages),
        num_eitc_children=sum(a < 19 for a in ages),
        standard_or_itemized="Standard",
        filer_65_or_older=row["in_p65"] == "yes",
        spouse_65_or_older=row["in_s65"] == "yes",
        filer_blind=row["in_pblind"] == "yes",
        spouse_blind=row["in_sblind"] == "yes",
        lived_with_spouse=not apart if separate else None,
    )
    cover = loaded.coverage
    policy = cover["preferential_income" if amount("LT") else "ordinary_income"]
    ordinary = dict.fromkeys(policy["confirmations"], True)
    del ordinary["NoCreditsBeyondAgeOrOtherTaxes"]
    if separate:
        ordinary["SpouseNotItemizing"] = True
    business = None
    if amount("F"):
        del ordinary["NoQBIOrCarryovers"]
        active = dict.fromkeys(cover["business_extension"]["confirmations"], True)
        if joint:
            args.update(
                filer_self_employment_income=amount("F"),
                spouse_self_employment_income=0,
                filer_social_security_wages=Decimal(row["w2_p_box3"]),
                spouse_social_security_wages=Decimal(row["w2_s_box3"] or 0),
            )
        else:
            active["CoveredWagesEqualCappedBox1"] = True
            args["self_employment_income"] = amount("F")
        business = BusinessPolicy(active, False)
    credit = dict.fromkeys(cover["investment_eic"]["confirmations"], True)
    del (
        credit["OnlySameEligibleChildrenForCTCAndEIC"],
        credit["ChildrenInUSHomeAllYear"],
        credit["EachW2Boxes1And3And5Equal"],
    )
    if args["num_ctc_dependents"] < 3 or amount("W") > 125000:
        del credit["NoAdditionalMedicareOrRailroadWithholding"]
    credit[cover["family_credits"]["payroll_confirmation"]] = True
    flags = dict.fromkeys(cover["family_credits"]["confirmations"], True)
    if amount("farm") or (
        row["in_o8z_char"] == "unknown" and row["in_alt"] != "nonearned"
    ):
        del flags["OtherLine9NonEarned"]
    return CombinedFacts(
        owners,
        ordinary=ordinary,
        business=business,
        gains=dict.fromkeys(policy["gain_confirmations"], True)
        if amount("LT")
        else None,
        investment_eic=FamilyCredits(
            credit,
            date(1961 if args["filer_65_or_older"] else 1986, 1, 2),
            date(1961 if args["spouse_65_or_older"] else 1986, 1, 2) if joint else None,
            shared_last_six_months=not apart if separate else None,
            apart_at_year_end=apart if separate else None,
            family_confirmations=flags,
        ),
    ), args


LINES = (
    phase_in_lines()
    | AGE
    | child_lines()
    | {
        "f1040_24a": "us_1040_L24a_total_tax",
        "f1040_27a": "refunds_L27a_eic",
        "f1040_28": "refunds_L28_actc",
        "eic_investment_income": "refunds_Investment",
        "eic_earned_income": "refunds_Earned",
        "eic_ws_earned_lookup": "refunds_A2",
        "eic_ws_agi_lookup": "refunds_A5",
        "f8960_4a": "us_form_8960_L4a_combined",
        "f8960_4b": "us_form_8960_L4b_excluded",
    }
)


def _cells(row):
    for key, v in row.items():
        if not v:
            continue
        prefix, _, line = key.partition("_l")
        name = key
        if line[:1].isdigit():
            prefix = {"schD": "sd", "schR": "schr", "se_p": "seF"}.get(prefix, prefix)
            name = f"{prefix}_{'l' if prefix == 'seF' else ''}{line}"
        if name in LINES:
            yield name, float(v.removeprefix("PROV_"))


def _refusal(row):
    if row["in_farm"] or (
        row["in_o8z_char"] == "unknown" and row["in_alt"] != "nonearned"
    ):
        return "admit", "confirmations.OtherLine9NonEarned"
    if row["in_status"] == "M":
        if row["in_tips"]:
            return "prepare", "qualified_tips"
        if row["in_ot"]:
            return "prepare", "qualified_overtime"
    return None


@pytest.mark.parametrize("row", ROWS, ids=lambda r: "provisional-" + r["case_id"])
def test_family_gaps(loaded, row):
    """Check the entered lines, named scope controls and result projection."""
    facts, args = _request(loaded, row)
    refusal = _refusal(row)
    if refusal:
        with pytest.raises(DevelopmentRefusalError) as err:
            result_2026(loaded, facts, **args)
        assert (err.value.stage, err.value.field) == refusal
        return
    bound = SCALAR.bind(**args)
    bound.apply_defaults()
    prepared = _prepare(loaded, facts, bound.arguments)
    cells = dict(_cells(row))
    assert {
        "f1040_" + k
        for k in ("11a", "12e", "13a", "15", "16", "18", "19", "23", "24a", "27a", "28")
    } <= cells.keys()
    actual = _evaluate_prepared(
        loaded,
        prepared,
        additional_outputs={k: LINES[k] for k in cells} | {"branch": "refunds_IIB"},
    )
    for k, v in cells.items():
        assert actual[k] == v, (k, row["case_id"], actual[k], v)
    assert actual["branch"] == int(bool(row["s8812_l21"]))
    result = result_2026(loaded, facts, **args)
    assert result.federal_total_tax == cells["f1040_24a"]
    assert result.federal_earned_income_credit == cells["f1040_27a"]


@pytest.mark.parametrize("status", ["S", "J"])
def test_high_wage_loss_bound(loaded, status):
    """Hold wages above $125,000 and move line 20 across the three-child cap.

    $36,500 earned gives ($36,500 - $2,500) times 15% = $5,100.
    Even one cent lower can require payroll facts outside this route.
    """
    row = next(
        r for r in ROWS if r["case_id"] == f"P2.5-{status}-c3-W125000.00-F-75000"
    )
    changes = {"in_W": "125000.01", "in_F": "-88500.01"}
    for box in ("box1", "box3", "box5"):
        key = "w2_p_" + box
        changes[key] = str(Decimal(row[key]) + Decimal("0.01"))
    facts, args = _request(loaded, row | changes)
    key = "self_employment_income" if status == "S" else "filer_self_employment_income"
    result_2026(loaded, facts, **args)
    with pytest.raises(DevelopmentRefusalError) as err:
        result_2026(loaded, facts, **(args | {key: Decimal("-88500.02")}))
    assert err.value.field == "confirmations.NoAdditionalMedicareOrRailroadWithholding"


def test_family_zip_other_income_character(loaded):
    """An unknown or earned aggregate must fail even beside an equal confirmed one."""
    rows = [
        next(r for r in ROWS if r["case_id"] == "P2.4-S-W5000-c3-F10000-" + label)
        for label in ("rtaa5000", "8zunknown5000-alt-nonearned", "8zunknown5000")
    ]
    requests = [_request(loaded, row) for row in rows]
    args = requests[0][1]
    assert all(other == args for _, other in requests)

    def batch(n):
        return evaluate_returns_2026(
            loaded,
            [f for f, _ in requests[:n]],
            mode="zip",
            **(args | {"schedule_1_income": [args["schedule_1_income"]] * n}),
        )

    assert batch(2)["federal_earned_income_credit"].to_list() == [
        dict(_cells(r))["f1040_27a"] for r in rows[:2]
    ]
    with pytest.raises(BatchRefusal) as err:
        batch(3)
    assert (err.value.row_index, err.value.field) == (
        2,
        "confirmations.OtherLine9NonEarned",
    )


@pytest.mark.parametrize(
    "case,axis",
    [
        ("P2.2-S-W45000-c3-combo", "qualified_tips"),
        ("P2.2-S-W45000-c3-combo", "qualified_overtime"),
        ("P2.2-S-W45000-c3-combo", "vehicle_loan_interest"),
        ("P2.3-S-W20000-c3-X0-LT10000-4000-0", "collectibles_gain"),
        ("P2.3-S-W20000-c3-X0-LT10000-0-6000", "unrecaptured_section_1250_gain"),
    ],
)
def test_family_rate_directions(loaded, case, axis):
    """Check that the admitted directions participate in both planning interfaces."""
    facts, args = _request(loaded, next(r for r in ROWS if r["case_id"] == case))
    assert marginal_rates_2026(loaded, facts, **args)[axis] == marginal_rate_2026(
        loaded, facts, wrt=axis, **args
    )

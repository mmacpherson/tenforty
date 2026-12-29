"""Independent dependent-count, phase-out and payroll cases for 2026."""

import csv
from dataclasses import replace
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
    BusinessPolicy,
    CombinedFacts,
    FamilyCredits,
    WageOwners,
    _prepare,
    evaluate_returns_2026,
    result_2026,
)
from tests.fixtures.ordinary_lines_2026 import NODES, STATUS

pytestmark = pytest.mark.requires_graph


def _read(group):
    path = Path(__file__).parent / "fixtures/family-credits-2026" / group / "cases.csv"
    with path.open(encoding="utf-8") as stream:
        return list(csv.DictReader(stream))


CHILDREN = _read("children")
PAYROLL = _read("payroll")
ROWS = CHILDREN + PAYROLL


@pytest.fixture(scope="module")
def loaded():
    """Load the development graph once for the credit families."""
    return load_development_year(2026)


def _request(loaded, r):
    payroll = "row_kind" in r

    def amount(key):
        return Decimal(r.get(key) or 0)

    status = STATUS[r.get("status") or r["filing_status"]]
    joint = status == "Married/Joint"
    owner = WageOwners(amount("f_box5" if payroll else "w2_filer_box1"))
    if joint:
        spouse = amount("s_box1" if payroll else "w2_spouse_box1")
        owner = replace(
            owner,
            spouse_box1=spouse,
            spouse_box5=amount("s_box5") if payroll else spouse,
        )
    ages = [
        int(a)
        for a in (r.get("in_child_ages") or r.get("child_ages") or "")
        .replace(";", "/")
        .split("/")
        if a
    ]
    args = dict(
        year=2026,
        filing_status=status,
        w2_income=amount("W" if payroll else "in_W"),
        taxable_interest=amount("in_interest"),
        ordinary_dividends=amount("in_qdiv"),
        qualified_dividends=amount("in_qdiv"),
        long_term_capital_gains=amount("in_ltcg"),
        incentive_stock_option_gains=amount("in_X"),
        rental_income=amount("rent_passive_schE"),
        schedule_1_income=amount("other_income_s1_8z_nonearned"),
        state_and_local_taxes=amount("in_T"),
        num_dependents=len(ages) + int(r.get("in_parent_dependent") == "yes"),
        num_ctc_dependents=sum(a < 17 for a in ages),
        num_eitc_children=sum(a < 19 for a in ages),
    )
    itemized = r.get("in_itemize_forced") == "yes"
    args["standard_or_itemized"] = "Itemized" if itemized else "Standard"
    gains = bool(amount("in_ltcg") or amount("in_qdiv"))
    cover = loaded.coverage
    policy = cover[
        ("preferential" if gains else "ordinary")
        + ("_itemized" if itemized else "_income")
    ]
    flags = dict.fromkeys(policy["confirmations"], True)
    del flags["NoCreditsBeyondAgeOrOtherTaxes"]
    together = r.get("in_M_lived_together") == "yes_all_year"
    if together:
        flags["SpouseNotItemizing"] = True
    deduction = (
        {k: flags.pop(k) for k in policy["deduction_confirmations"]}
        if itemized
        else None
    )
    business = None
    if (payroll and (r["F"] or r["B"])) or amount("in_F"):
        del flags["NoQBIOrCarryovers"]
        active = dict.fromkeys(cover["business_extension"]["confirmations"], True)
        profit = amount("F" if payroll else "in_F")
        if joint:
            args.update(
                filer_self_employment_income=profit,
                spouse_self_employment_income=amount("B"),
                filer_social_security_wages=amount("f_box3")
                if payroll
                else min(owner.primary_box5, 184500),
                spouse_social_security_wages=amount("s_box3")
                if payroll
                else min(owner.spouse_box5, 184500),
            )
        else:
            active["CoveredWagesEqualCappedBox1"] = True
            args["self_employment_income"] = profit
        business = BusinessPolicy(active, bool(r.get("B")))
    credit_flags = dict.fromkeys(cover["investment_eic"]["confirmations"], True)
    del (
        credit_flags["OnlySameEligibleChildrenForCTCAndEIC"],
        credit_flags["ChildrenInUSHomeAllYear"],
        credit_flags["EachW2Boxes1And3And5Equal"],
    )
    if args["num_ctc_dependents"] < 3:
        del credit_flags["NoAdditionalMedicareOrRailroadWithholding"]
    credit_flags[cover["family_credits"]["payroll_confirmation"]] = True
    eic = FamilyCredits(
        credit_flags,
        date(1986, 1, 2),
        date(1986, 1, 2) if joint else None,
        shared_last_six_months=True if together else None,
        apart_at_year_end=False if together else None,
        family_confirmations=dict.fromkeys(
            cover["family_credits"]["confirmations"], True
        ),
    )
    return CombinedFacts(
        owner,
        ordinary=flags,
        itemized=deduction,
        gains=dict.fromkeys(policy["gain_confirmations"], True) if gains else None,
        business=business,
        investment_eic=eic,
    ), args


def _lines():
    names = phase_in_lines() | NODES | child_lines()
    names.update(
        f1040_7a="us_schedule_d_Allowed",
        f1040_24a="us_1040_L24a_total_tax",
        f1040_27a="refunds_L27a_eic",
        f1040_28="refunds_L28_actc",
        f1040_12e="us_schedule_a_Applied",
        f6251_2a="us_schedule_a_AddBack",
        f6251_2i="us_form_6251_A2i",
        f8960_17="us_form_8960_L17_tax",
        s2_6="us_form_8960_L17_tax",
        s8812_2d="us_form_8812_L2d_exclusions",
        eic_inv_l14="refunds_Investment",
        eic_investment_income="refunds_Investment",
        eic_earned_income="refunds_Earned",
        eic_first_lookup="refunds_A2",
        eic_agi_lookup="refunds_A5",
        eic_wsA_1="refunds_Earned",
        eic_wsA_2="refunds_A2",
        eic_wsA_3=NODES["f1040_11a"],
        eic_wsA_5="refunds_A5",
    )
    for k, node in list(names.items()):
        if k.startswith("seF_l"):
            names["se_" + k[5:]] = node
    for n, code in ((1, "f1040_18"), (2, "f1040_20"), (3, "s8812_13"), (5, "s8812_13")):
        names[f"clwA_{n}"] = names[f"s8812_clwA_l{n}"] = names[code]
    return names


LINES = _lines()


def _key(column):
    k = column.removeprefix("PROV_")
    if k.startswith("l") and k[1:2].isdigit():
        return "f1040_" + k[1:]
    if k.startswith(
        ("f1040_l", "s2_l", "s1_l", "s8812_l", "f8959_l", "f6251_l", "f8995_l")
    ):
        return k.replace("_l", "_", 1)
    return k


def _withholding(loaded, prepared, row):
    inputs = dict(prepared.node_inputs)
    synthetic = row["row_kind"] == "synthetic_control"
    for owner, letter in (("f", "A"), ("s", "B")):
        for n in (4, 6):
            k = loaded.coverage["input_nodes"][f"refunds_B{n}{letter}"]
            amount = float(row[f"{owner}_box{n}"] or 0)
            if synthetic:
                inputs[k] = amount
            elif int(row["ctc_children"]) >= 3:
                assert inputs[k] == amount
    return replace(prepared, node_inputs=inputs)


@pytest.mark.parametrize("row", ROWS, ids=lambda r: "provisional-" + r["case_id"])
def test_family(loaded, row):
    """Compare the actual input columns and all mapped cells reached on the row."""
    facts, args = _request(loaded, row)
    request = SCALAR.bind(**args)
    request.apply_defaults()
    prepared = _prepare(loaded, facts, request.arguments)
    if "row_kind" in row:
        prepared = _withholding(loaded, prepared, row)
    expected = {_key(k): float(v) for k, v in row.items() if v and _key(k) in LINES}
    assert {
        "f1040_11a",
        "f1040_15",
        "f1040_16",
        "f1040_18",
        "f1040_19",
        "f1040_23",
        "f1040_24a",
        "f1040_27a",
        "f1040_28",
    } <= expected.keys()
    actual = _evaluate_prepared(
        loaded,
        prepared,
        additional_outputs={k: LINES[k] for k in expected} | {"branch": "refunds_IIB"},
    )
    for k, v in expected.items():
        assert actual[k] == pytest.approx(v, abs=1e-8, rel=0), k
    branch = row.get("partIIB_switch") or row.get("PROV_s8812_partIIB")
    if branch:
        assert actual["branch"] == int(
            branch == "PART_IIB" or branch.startswith("completed")
        )
    if row.get("row_kind") != "synthetic_control":
        result = result_2026(loaded, facts, **args)
        assert result.federal_total_tax == pytest.approx(
            expected["f1040_24a"], abs=1e-8, rel=0
        )
        assert result.federal_earned_income_credit == expected["f1040_27a"]


def test_confirm_non_earned(loaded):
    """Other income alone cannot establish the earned-income treatment."""
    row = next(r for r in PAYROLL if float(r["other_income_s1_8z_nonearned"] or 0))
    facts, args = _request(loaded, row)
    policy = facts.investment_eic
    flags = dict(policy.family_confirmations)
    del flags["OtherLine9NonEarned"]
    with pytest.raises(DevelopmentRefusalError) as exc:
        result_2026(
            loaded,
            replace(facts, investment_eic=replace(policy, family_confirmations=flags)),
            **args,
        )
    assert exc.value.field == "confirmations.OtherLine9NonEarned"


def test_children_batch(loaded):
    """Check household order across the dependent count and phase-out grids."""
    rows = [r for r in CHILDREN if not Decimal(r["in_F"] or 0)]
    facts, args = zip(*(_request(loaded, r) for r in rows), strict=True)
    batch = evaluate_returns_2026(
        loaded, list(facts), mode="zip", **{k: [a[k] for a in args] for k in args[0]}
    )
    for field, key in (
        ("federal_total_tax", "f1040_24a"),
        ("federal_earned_income_credit", "f1040_27a"),
    ):
        expected = [
            next(float(v) for k, v in row.items() if _key(k) == key and v)
            for row in rows
        ]
        assert batch[field].to_list() == pytest.approx(expected, abs=1e-8, rel=0)


def test_family_preserves_schedule_r_check(loaded):
    """The EIC calculation must retain the deferred Schedule R living-arrangement check."""
    facts, args = _request(
        loaded, next(r for r in CHILDREN if r["in_M_lived_together"] == "yes_all_year")
    )
    policy = replace(
        facts.investment_eic,
        filer_birth=date(1961, 1, 2),
        shared_last_six_months=False,
        apart_at_year_end=True,
    )
    flags = dict.fromkeys(loaded.coverage["business_extension"]["confirmations"], True)
    flags["CoveredWagesEqualCappedBox1"] = True
    ordinary = dict(facts.ordinary)
    del ordinary["NoQBIOrCarryovers"]
    facts = replace(
        facts,
        investment_eic=policy,
        ordinary=ordinary,
        owners=WageOwners(1000),
        business=BusinessPolicy(flags, False),
    )
    args.update(
        w2_income=1000,
        self_employment_income=1500,
        incentive_stock_option_gains=200000,
        filer_65_or_older=True,
    )
    with pytest.raises(DevelopmentRefusalError) as exc:
        result_2026(loaded, facts, **args)
    assert (exc.value.stage, exc.value.field) == ("evaluate", "lived_with_spouse")
    apart = result_2026(loaded, facts, **args, lived_with_spouse=False)
    together = result_2026(loaded, facts, **args, lived_with_spouse=True)
    assert apart.federal_total_tax < together.federal_total_tax


@pytest.mark.parametrize("target", [38000, 200000, 201000])
def test_owner_net_at_credit_boundary(loaded, target):
    """Replace wages with equal net business earnings at a lookup or phase-out edge."""
    row = next(r for r in CHILDREN if r["status"] == "S" and Decimal(r["in_F"]))
    facts, args = _request(loaded, row)
    # Schedule SE 4a, 10-13, below the base with either source of earnings.
    profit = Decimal(40000)
    half = profit * Decimal("0.9235") * Decimal("0.153") / 2
    args["taxable_interest"] = target - 38000
    wages = Decimal(38000) - profit + half

    def lines(pay, business):
        request = SCALAR.bind(
            **(args | dict(w2_income=pay, self_employment_income=business))
        )
        request.apply_defaults()
        prepared = _prepare(
            loaded, replace(facts, owners=WageOwners(pay)), request.arguments
        )
        return _evaluate_prepared(
            loaded,
            prepared,
            additional_outputs={
                "agi": LINES["f1040_11a"],
                "available": LINES["s8812_12"],
            },
        )

    business = lines(wages, profit)
    wage = lines(38000, 0)
    assert business["agi"] == wage["agi"] == target
    for k in ("available", "L27a"):
        assert business[k] == wage[k]


def test_owner_wage_confirmation(loaded):
    """A split return must be consistent with its confirmed Social Security wage base."""
    row = next(r for r in CHILDREN if r["status"] == "J" and Decimal(r["in_F"]))
    facts, args = _request(loaded, row)
    args["filer_social_security_wages"] -= 1
    with pytest.raises(DevelopmentRefusalError) as exc:
        result_2026(loaded, facts, **args)
    assert exc.value.field == "filer_social_security_wages"


def test_subcent_balance_after_child_credit(loaded):
    """The 15% layer exceeds the two-child credit by exactly a quarter nanodollar."""
    facts, args = _request(
        loaded,
        dict(
            status="J",
            in_W="5002.89",
            w2_filer_box1="5002.89",
            w2_spouse_box1="0",
            in_child_ages="7/9",
            in_qdiv="128300",
            in_F="29623.26",
        ),
    )
    bound = SCALAR.bind(**args)
    bound.apply_defaults()
    actual = _evaluate_prepared(
        loaded,
        _prepare(loaded, facts, bound.arguments),
        additional_outputs={
            "balance": "us_1040_L22_tax_after_credits",
        },
    )
    assert actual["balance"] == 2.5e-10

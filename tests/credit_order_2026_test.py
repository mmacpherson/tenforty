"""Care, age, saver and dependent credits against the same tax limit."""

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
    CreditChain,
    FamilyCredits,
    WageOwners,
    _prepare,
    result_2026,
)
from tests.fixtures.ordinary_lines_2026 import AGE, NODES, STATUS

pytestmark = pytest.mark.requires_graph

with (Path(__file__).parent / "fixtures/credit-order-2026/cases.csv").open(
    encoding="utf-8"
) as stream:
    ROWS = list(csv.DictReader(stream))


@pytest.fixture(scope="module")
def loaded():
    """Load the checked development graph once."""
    return load_development_year(2026)


def _request(loaded, row):
    def amount(k):
        return Decimal(row[k] or 0)

    status = STATUS[row["status"]]
    separate = row["status"] == "M"
    joint = row["status"] == "J"
    itemized = row["deduction"] == "itemized (forced)"
    cover = loaded.coverage
    policy = cover["ordinary_itemized" if itemized else "ordinary_income"]
    flags = dict.fromkeys(policy["confirmations"], True)
    if separate:
        flags["SpouseNotItemizing"] = True
    deductions = (
        {k: flags.pop(k) for k in policy["deduction_confirmations"]}
        if itemized
        else None
    )
    owners = WageOwners(
        amount("box5_filer"),
        amount("box1_spouse") if joint else None,
        amount("box5_spouse") if joint else None,
    )
    args = dict(
        year=2026,
        filing_status=status,
        w2_income=amount("W"),
        incentive_stock_option_gains=amount("X"),
        standard_or_itemized="Itemized" if itemized else "Standard",
        state_and_local_taxes=amount("T"),
        filer_65_or_older=row["filer_age"] == "65",
        spouse_65_or_older=row["spouse_age"] == "65",
        rental_income=amount("E_schE_allowed"),
    )
    business = None
    if row["F_filer_schC"] or row["B_spouse_schC"]:
        del flags["NoQBIOrCarryovers"]
        active = dict.fromkeys(cover["business_extension"]["confirmations"], True)
        if joint:
            args.update(
                filer_self_employment_income=amount("F_filer_schC"),
                spouse_self_employment_income=amount("B_spouse_schC"),
                filer_social_security_wages=amount("box3_filer"),
                spouse_social_security_wages=amount("box3_spouse"),
            )
        else:
            active["CoveredWagesEqualCappedBox1"] = True
            args["self_employment_income"] = amount("F_filer_schC")
        business = BusinessPolicy(active, joint)

    eic = None
    if separate:
        args.update(
            lived_with_spouse=row["lived_with_spouse"] == "together",
            eitc_eligible=False,
        )
    else:
        del flags["NoCreditsBeyondAgeOrOtherTaxes"]
        children = len(row["children_ages"].split())
        args.update(
            num_dependents=children,
            num_ctc_dependents=children,
            num_eitc_children=children,
        )
        credit_flags = dict.fromkeys(cover["investment_eic"]["confirmations"], True)
        del (
            credit_flags["OnlySameEligibleChildrenForCTCAndEIC"],
            credit_flags["NoAdditionalMedicareOrRailroadWithholding"],
            credit_flags["EachW2Boxes1And3And5Equal"],
            credit_flags["NoOtherCreditsOrTaxes"],
        )
        chain = CreditChain(
            dict.fromkeys(cover["credit_chain"]["confirmations"], True),
            children,
            amount("care_expenses"),
            amount("deferral_filer"),
            amount("deferral_spouse"),
        )
        eic = FamilyCredits(
            credit_flags,
            date(2026 - int(row["filer_age"]), 1, 2),
            date(2026 - int(row["spouse_age"]), 1, 2) if joint else None,
            family_confirmations=dict.fromkeys(
                cover["family_credits"]["confirmations"], True
            ),
            chain=chain,
        )
    return CombinedFacts(
        owners,
        ordinary=flags,
        itemized=deductions,
        business=business,
        investment_eic=eic,
    ), args


def _line_names():
    lines = {
        k.replace("s1_", "sch1_").replace("s2_", "sch2_").replace("s1a_", "sch1a_"): v
        for k, v in NODES.items()
    }
    lines.update({k: v for k, v in AGE.items() if k.startswith("schr_")})
    lines.update(
        {
            k.replace("seF_l", "se_f_").replace("seB_l", "se_s_"): v
            for k, v in phase_in_lines().items()
            if k.startswith(("seF_l", "seB_l", "f8995_"))
        }
    )
    lines.update(child_lines())
    lines.update(
        f1040_7a="us_schedule_d_Allowed",
        eic_lookup1_amt="refunds_A2",
        ei_care_filer="wages_EarnedA",
        ei_care_spouse="wages_EarnedB",
        f1040_12e="us_schedule_a_Applied",
        f6251_2a="us_schedule_a_AddBack",
        f6251_2i="us_form_6251_A2i",
        f1040_24a="us_1040_L24a_total_tax",
        sch2_1a="us_schedule_2_L1a_repayment",
        sch2_1z="us_schedule_2_L1a_repayment",
        sch3_2="us_schedule_3_L2_care",
        sch3_4="us_schedule_3_L4_saver_credit",
        sch3_6d=AGE["schr_22"],
        sch3_7=AGE["schr_22"],
        sch3_8=NODES["f1040_20"],
        f2441_qual_persons="us_form_2441_Persons",
        f2441_3="us_form_2441_L3_limited_expenses",
        f2441_4="wages_EarnedA",
        f2441_5="us_form_2441_L5_second_income_limit",
        f2441_6="us_form_2441_L6_credit_base",
        f2441_7=NODES["f1040_11a"],
        f2441_9a="us_form_2441_L9a_current_year_credit",
        f2441_9c="us_form_2441_L9a_current_year_credit",
        f2441_10="us_form_2441_L10_tax_limit",
        f2441_11="us_form_2441_L11_dependent_care_credit",
        f8880_8=NODES["f1040_11a"],
        s8812_2d="us_form_8812_L2d_exclusions",
        s8812_clwA2=NODES["f1040_20"],
        s8812_clwA3=lines["s8812_13"],
        s8812_clwA5=lines["s8812_13"],
        schr_clw2="us_schedule_3_L2_care",
        eic_earned_income="refunds_Earned",
    )
    for k in "2a_plan 2b_spouse_plan 5a_net_contributions 5b_spouse_net_contributions 6a_limited_contributions 6b_spouse_limited_contributions 7_credit_base 9_per_dollar 10_tentative_credit 11_tax_limit 12_savers_credit".split():
        lines["f8880_" + k.split("_")[0]] = "us_form_8880_L" + k
    for key in ("schr_clw1", "f8880_clw1", "f2441_clw1", "s8812_clwA1"):
        lines[key] = NODES["f1040_18"]
    for prefix, k in (("schr", "21"), ("f2441", "10"), ("f8880", "11")):
        lines[prefix + "_clw3"] = lines[prefix + "_" + k]
    return lines


LINES = _line_names()


def _expected(row):
    numeric = {}
    for k, v in row.items():
        if not v:
            continue
        key = k.removeprefix("PROV_")
        if v == "stop (<400)":
            assert key in ("se_s_4c", "se_f_4c")
            continue
        if key in LINES or key in ("f1040_27a", "f1040_28"):
            assert key not in numeric, key
            numeric[key] = float(v)
    return numeric


@pytest.mark.parametrize("row", ROWS, ids=lambda row: "provisional-" + row["case_id"])
def test_priority(loaded, row):
    """Drive the wage, owner and deduction facts and inject G only as a worksheet control."""
    facts, args = _request(loaded, row)
    bound = SCALAR.bind(**args)
    bound.apply_defaults()
    prepared = _prepare(loaded, facts, bound.arguments)
    if Decimal(row["G"]):
        key = loaded.coverage["input_nodes"]["us_schedule_2_L1a"]
        assert prepared.node_inputs[key] == 0
        prepared = replace(
            prepared, node_inputs=prepared.node_inputs | {key: float(row["G"])}
        )
    expected = _expected(row)
    assert {"f1040_18", "f1040_24a", "f1040_27a", "f1040_28"} <= expected.keys()
    stops = {k: LINES[k] for k, v in row.items() if v == "stop (<400)"}
    actual = _evaluate_prepared(
        loaded,
        prepared,
        additional_outputs={k: LINES[k] for k in expected.keys() & LINES.keys()}
        | stops
        | {"actc": "refunds_L28_actc"},
    )
    for key in stops:
        assert actual[key] < 400
    if facts.investment_eic:
        actual.update(f1040_27a=actual["L27a"], f1040_28=actual["L28"])
    else:
        assert prepared.eic_ineligible and not args.get("num_dependents")
        actual["f1040_27a"] = result_2026(
            loaded, facts, **args
        ).federal_earned_income_credit
        actual["f1040_28"] = actual["actc"]
    for k, value in expected.items():
        assert actual[k] == pytest.approx(value, abs=1e-8, rel=0), k
    if not Decimal(row["G"]):
        result = result_2026(loaded, facts, **args)
        assert result.federal_total_tax == pytest.approx(
            expected["f1040_24a"], abs=1e-8, rel=0
        )
        assert result.federal_earned_income_credit == expected["f1040_27a"]


@pytest.mark.parametrize("field", ["people", "filer_deferral", "taxable_interest"])
def test_chain_limits(loaded, field):
    """Reject excess person counts, inconsistent box 5 and competing investment income."""
    facts, args = _request(loaded, ROWS[0])
    policy = facts.investment_eic
    if field == "taxable_interest":
        args[field] = 1
    else:
        chain = replace(policy.chain, **{field: getattr(policy.chain, field) + 1})
        facts = replace(facts, investment_eic=replace(policy, chain=chain))
    with pytest.raises(DevelopmentRefusalError) as exc:
        result_2026(loaded, facts, **args)
    assert exc.value.field == field

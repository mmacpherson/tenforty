"""Independent 2026 Schedule 8812 and EIC populations, including Form 8332."""

import csv
from dataclasses import replace
from datetime import date
from decimal import Decimal
from pathlib import Path

import pytest

from tenforty import evaluate_return as project_2026
from tests.development_runner import (
    DevelopmentRefusalError,
    _evaluate_prepared,
    load_development_year,
)
from tests.family_credits_2026_test import LINES, _key
from tests.fixtures.development_preparation import (
    SCALAR,
    BusinessPolicy,
    CombinedFacts,
    FamilyCredits,
    WageOwners,
    _prepare,
    result_2026,
)
from tests.fixtures.ordinary_lines_2026 import STATUS

pytestmark = pytest.mark.requires_graph
FILE = Path(__file__).parent / "fixtures/family-credits-2026/counts/cases.csv"
with FILE.open(encoding="utf-8") as stream:
    ROWS = list(csv.DictReader(stream))


@pytest.fixture(scope="module")
def loaded():
    """Share the compiled year."""
    return load_development_year(2026)


def _request(loaded, row):
    """Return household and scalar arguments. Only scalar facts exist for CTRL."""

    def amount(key):
        return Decimal(row[key] or 0)

    status = STATUS[row["in_filing_status"]]
    joint = status == "Married/Joint"
    primary = amount("in_wages_filer")
    spouse = amount("in_wages_spouse") if joint else None
    custody = row["in_child1_custody"]
    young = int(row["in_n_children_age8_resident"])
    older = int(row["in_n_children_age17_resident"])
    ctc = young + (custody in {"a", "c"})
    dependents = ctc + older + int(row["in_dependent_parent"])
    children = young + older + (custody in {"b", "c"})
    args = dict(
        year=2026,
        filing_status=status,
        w2_income=primary + (spouse or 0),
        standard_or_itemized="Standard",
        num_dependents=dependents,
        num_ctc_dependents=ctc,
        num_eitc_children=children,
    )
    if row["in_eic_disallowance"] == "unknown":
        return None, args
    cover = loaded.coverage
    ordinary = dict.fromkeys(cover["ordinary_income"]["confirmations"], True)
    del ordinary["NoCreditsBeyondAgeOrOtherTaxes"]
    business = None
    first, second = amount("in_schc_filer"), amount("in_schc_spouse")
    if first or second:
        del ordinary["NoQBIOrCarryovers"]
        active = dict.fromkeys(cover["business_extension"]["confirmations"], True)
        if joint:
            args.update(
                filer_self_employment_income=first,
                spouse_self_employment_income=second,
                filer_social_security_wages=amount("w2_filer_box3"),
                spouse_social_security_wages=amount("w2_spouse_box3"),
            )
        else:
            args["self_employment_income"] = first
            active["CoveredWagesEqualCappedBox1"] = True
        business = BusinessPolicy(active, bool(second))
    flags = dict.fromkeys(cover["investment_eic"]["confirmations"], True)
    del (
        flags["OnlySameEligibleChildrenForCTCAndEIC"],
        flags["EachW2Boxes1And3And5Equal"],
        flags["ChildrenInUSHomeAllYear"],
    )
    if row["in_eic_disallowance"] == "yes":
        del flags["NoDisallowanceOrForm8862"]
        flags["EICDisallowedOnly"] = True
    # A3 supplies losses only, so wages plus the two businesses is earned income.
    earned = args["w2_income"] + first + second
    if ctc < 3 or (args["w2_income"] > 125000 and (earned - 2500) * 15 >= 170000 * ctc):
        del flags["NoAdditionalMedicareOrRailroadWithholding"]
    family = cover["family_credits"]
    flags[family["payroll_confirmation"]] = True
    # Representative of the stipulated age 40 in the explicit rehearsal.
    adult = date(1986, 1, 2)
    policy = FamilyCredits(
        flags,
        adult,
        adult if joint else None,
        family_confirmations=dict.fromkeys(family["confirmations"], True),
    )
    return CombinedFacts(
        WageOwners(primary, spouse, spouse),
        ordinary=ordinary,
        business=business,
        investment_eic=policy,
    ), args


def _scalar(row, args):
    return args | dict(
        eitc_eligible={"yes": False, "no": True, "unknown": None}[
            row["in_eic_disallowance"]
        ]
    )


_COLUMNS = {
    "eic_lookup1_amount": "eic_earned_income",
    "eic_lookup1_credit": "eic_first_lookup",
    "eic_lookup2_credit": "eic_agi_lookup",
    "f6251_l4_pre_mfs_adj": "f6251_4_before_mfs_addback",
}


def _expected(row):
    for k, cell in row.items():
        if not cell:
            continue
        key = _key(
            _COLUMNS.get(k, k)
            .replace("sch2_", "s2_")
            .replace("sch1_", "s1_")
            .replace("clwa_l", "clwA_")
        )
        if key in LINES:
            yield key, float(cell.removeprefix("PROV_"))


@pytest.mark.parametrize("row", ROWS, ids=lambda r: "provisional-" + r["case_id"])
def test_credit_populations(loaded, row):
    """Replay the public arguments and each fully specified private household."""
    facts, args = _request(loaded, row)
    assert args["num_dependents"] == int(row["n_total_dependents"])
    assert args["num_ctc_dependents"] == int(row["n_ctc_children_8812_l4"])
    assert args["num_eitc_children"] == int(row["n_eic_qualifying_children"])
    assert args["num_dependents"] - args["num_ctc_dependents"] == int(
        row["n_odc_dependents_8812_l6"]
    )
    expected = dict(_expected(row))
    scalar = project_2026(**_scalar(row, args))
    assert scalar.federal_child_tax_credit == expected["f1040_19"]
    assert scalar.total_tax == expected["f1040_24a"]
    if facts is None:
        # IRS EITC tables, 2026 maximum AGI. No eligibility answer can change it above the limit.
        limit = 70244 if args["filing_status"] == "Married/Joint" else 62974
        assert scalar.federal_earned_income_credit == (
            0 if expected["f1040_11a"] >= limit else None
        )
        variants = [r for r in ROWS if r["case_id"].startswith(row["case_id"] + "-R")]
        assert len(variants) == 2
        for variant in variants:
            result = project_2026(**_scalar(variant, args))
            assert result.federal_child_tax_credit == scalar.federal_child_tax_credit
            assert result.total_tax == scalar.total_tax
            assert (
                result.federal_earned_income_credit
                == dict(_expected(variant))["f1040_27a"]
            )
            assert dict(_expected(variant))["f1040_28"] == expected["f1040_28"]
        return
    assert scalar.federal_earned_income_credit == expected["f1040_27a"]
    bound = SCALAR.bind(**args)
    bound.apply_defaults()
    prepared = _prepare(loaded, facts, bound.arguments)
    assert (
        prepared.node_inputs[loaded.coverage["input_nodes"]["refunds_EICChildren"]]
        == args["num_eitc_children"]
    )
    if "s8812_21" in expected:
        for owner, letter in (("filer", "A"), ("spouse", "B")):
            for box in (4, 6):
                node = loaded.coverage["input_nodes"][f"refunds_B{box}{letter}"]
                assert prepared.node_inputs[node] == float(
                    row[f"w2_{owner}_box{box}"] or 0
                )
    assert {
        "f1040_28",
        "f1040_27a",
        "f1040_19",
        "f1040_24a",
        "f1040_11a",
    } <= expected.keys()
    actual = _evaluate_prepared(
        loaded, prepared, additional_outputs={k: LINES[k] for k in expected}
    )
    for k, v in expected.items():
        assert actual[k] == v, k
    result = result_2026(loaded, facts, **args)
    assert result.federal_earned_income_credit == scalar.federal_earned_income_credit
    assert result.total_tax == scalar.total_tax


def test_disallowance_must_be_explicit(loaded):
    """Missing or conflicting confirmations cannot silently bar a credit."""
    facts, args = _request(loaded, ROWS[0])
    eic = facts.investment_eic
    for conflict in (False, True):
        flags = dict(eic.confirmations)
        if conflict:
            flags["EICDisallowedOnly"] = True
        else:
            del flags["NoDisallowanceOrForm8862"]
        with pytest.raises(DevelopmentRefusalError) as err:
            result_2026(
                loaded,
                replace(facts, investment_eic=replace(eic, confirmations=flags)),
                **args,
            )
        assert err.value.field == (
            "confirmations.EICDisallowedOnly"
            if conflict
            else "confirmations.NoDisallowanceOrForm8862"
        )


def test_only_the_eic_column_saturates():
    """Keep the full CTC and ODC counts even above five children."""
    args = dict(year=2026, w2_income=150000, eitc_eligible=True)
    five = project_2026(
        **args, num_ctc_dependents=5, num_dependents=5, num_eitc_children=3
    )
    six = project_2026(
        **args, num_ctc_dependents=6, num_dependents=6, num_eitc_children=6
    )
    parent = project_2026(
        **args, num_ctc_dependents=5, num_dependents=6, num_eitc_children=5
    )
    assert (
        five.federal_child_tax_credit
        < parent.federal_child_tax_credit
        < six.federal_child_tax_credit
    )
    amounts = [
        project_2026(
            **(args | dict(w2_income=15000, num_eitc_children=n))
        ).federal_earned_income_credit
        for n in (3, 4, 5, 6)
    ]
    assert len(set(amounts)) == 1 and amounts[0] > 0

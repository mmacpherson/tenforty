"""Virginia household comparisons conditional on the claims in families/cases.csv."""

import csv
import hashlib
from dataclasses import replace
from decimal import Decimal

import pytest

from tests.va_resident_2026_test import (
    ROOT,
    STATUS,
    DevelopmentRefusalError,
    Family,
    _evaluate,
)

pytestmark = pytest.mark.requires_graph
CASES = ROOT / "families" / "cases.csv"
with CASES.open() as stream:
    ROWS = list(csv.DictReader(stream))


def _request(row, *, age, credit, spouse_age_claim=None, spouse_low_credit=None):
    """Use stated claims and member incomes. Elections are separate trial inputs."""

    def number(key):
        return int(row[key]) if row[key] else None

    status = row["status_input"].split("(")[0]
    joint = status == "J"
    separate = status == "M"
    residence = row["spouse_residence"] or None
    count = number("fed_dependents")
    parent = "Parent70" in row["members"] and count != 0
    pension = row["member_pension"].split(";")[-1]
    parent_pension = int(pension) if parent and pension else None
    wages = sum(
        int(amount)
        for status_of_member, amount in zip(
            row["fed_member_status"].split(";"),
            row["member_wages"].split(";"),
            strict=count is not None,
        )
        if ":QC:" in status_of_member and amount
    )
    federal = dict(
        year=2026,
        filing_status=STATUS[status],
        w2_income=number("W"),
        taxable_interest=0,
        tax_exempt_interest=0,
        unemployment_compensation=0,
        social_security_benefits=0,
        pensions=0,
        taxable_pensions=0,
        num_dependents=count,
        num_ctc_dependents=number("fed_ctc_count"),
        num_eitc_children=number("fed_eic_qc_count"),
        filer_65_or_older=number("filer_age") >= 65,
        spouse_65_or_older=joint and number("spouse_age") >= 65,
        filer_blind=bool(number("filer_blind")),
        spouse_blind=False,
        lived_with_spouse=residence != "apart all year"
        if residence and separate
        else None,
        eitc_eligible=bool(number("fed_eic_eligible"))
        if row["fed_eic_eligible"]
        else None,
        standard_or_itemized="Standard",
        state_and_local_taxes=0,
        federal_itemized=None,
    )
    family = Family(
        maintained_home=row["home_cost_share"].startswith(("all", "over half")),
        dependent_wages=wages,
        parent_claimed=parent,
        parent_pension=parent_pension,
        parent_files=False if row["parent_age_deduction_note"] else None,
        age_or_blind_benefits_elsewhere=None if separate else False,
        spouse_claims_age_deduction_or_age_or_blind_exemption=spouse_age_claim,
        spouse_claims_low_income_credit=spouse_low_credit,
        apart_last_six_months=residence
        in ("apart all year", "shared home January only")
        if residence
        else None,
        separation_agreement_or_decree=None,
        separate_homes_at_year_end=False if residence == "together all year" else None,
        credit=credit,
    )
    state = dict(
        Treasury=0,
        OtherMuni=0,
        FlatA=False,
        FlatB=False,
        PartnerWages=number("W_spouse") if joint else 0,
        PartnerPension=0,
        PartnerInterest=0,
        PartnerUI=0,
        PartnerBenefits=0,
        PartnerAddition=0,
        PartnerTreasury=0,
        SeparateVagi=number("W_spouse") if separate else 0,
        StatePaid=0,
        Property=0,
        Mortgage=0,
        election="Standard",
        spouse_itemizes=False,
        age_credit_election=age,
        family=family,
    )
    return federal, state


COLUMNS = {
    **{f"L{i}": f"L{i}" for i in (1, 3, 4, 5, 7, 8, 9, 10, 11, 12, 14, 15)},
    **{f"L{i}_sch": f"L{i}_schedule_method" for i in (16, 17, 18)},
    "exA_count": "exA_count",
    "exB_count": "exB_count",
    "adj_L10_total": "adj_l10_family_vagi",
    "adj_L11_family_count": "adj_family_members",
    "adj_poverty_guideline": "poverty_guideline",
    "adj_L13": "adj_l13",
    "adj_L14": "adj_l14",
    "adj_L16b": "adj_l16b",
    "filing_required": "required",
}
MISSING = dict(
    MF1="num_eitc_children",
    MF2="num_dependents",
    MF3="parent_pension",
    MF4="num_dependents",
    MF5="SeparateVagi",
    MF6="eitc_eligible",
    MF7="age_credit_election",
)


def test_inventory():
    """Keep all provisional labels even where the count is supplied."""
    assert (
        hashlib.sha256(CASES.read_bytes()).hexdigest()
        == "96f2a2b911cd22cd970ec53b8b115ed36ed9e1046877ec796d910da3bef1788a"
    )
    assert len(ROWS) == 173 and all(r["provisional_columns"] for r in ROWS)


def _refusal(row):
    if row["legal"] == "0":
        if row["status_input"] == "J":
            return "parent_pension"
        return "eitc_eligible" if row["status_input"] == "M" else "maintained_home"
    if row["completion"].startswith("UNRESOLVED"):
        return MISSING[row["pair_id"]]


@pytest.mark.parametrize("row", ROWS, ids=lambda r: r["id"])
def test_families(row):
    """Use populated rate-schedule columns for each distinct election."""
    if field := _refusal(row):
        with pytest.raises(DevelopmentRefusalError) as exc:
            _evaluate(*_request(row, age=None, credit="none"))
        assert exc.value.field == field
        return
    for prefix, age in (("c1_", "E1"), ("c2_", "E2")):
        if not row[prefix + "L1"]:
            continue
        for option in ("none", "N", "R"):
            if not row[prefix + "L23_sch_" + option]:
                continue
            # Separate returns compare conditional on the other spouse
            # claiming neither benefit. The CSV does not supply those facts.
            result = _evaluate(
                *_request(
                    row,
                    age=age,
                    credit=option,
                    spouse_age_claim=False,
                    spouse_low_credit=False,
                )
            )
            if row["mfs_alt_reading_L16b_couple_share"]:
                assert (
                    result["eic_reading"] == "va.schedule_adj.separate_federal_earnings"
                )
            assert result["credit_choice"] == option
            assert result["fed_eic"] == int(row["fed_eic"])
            for col, key in COLUMNS.items():
                if value := row[prefix + col]:
                    assert result[key] == float(Decimal(value)), (prefix, col)
            nonref = result["nonrefundable_credits"]
            refundable = result["refundable_credits"]
            assert nonref + refundable == int(row[f"{prefix}L26_sch_{option}"])
            if option != "R":
                assert refundable == 0
            if option != "N":
                assert nonref == 0
            for line in (23, 27, 28):
                assert result[f"L{line}_schedule_method"] == int(
                    row[f"{prefix}L{line}_sch_{option}"]
                )


@pytest.mark.parametrize(
    "key", ["parent_files", "age_or_blind_benefits_elsewhere", "credit"]
)
def test_missing_household_answer(key):
    """Do not infer a nonfiling parent, another person's benefits or a credit election."""
    f, s = _request(
        next(r for r in ROWS if r["id"] == "G1-H-18000-parent"), age=None, credit="N"
    )
    with pytest.raises(DevelopmentRefusalError) as exc:
        _evaluate(f, s | {"family": replace(s["family"], **{key: None})})
    assert exc.value.field == key


@pytest.mark.parametrize("credit", ["N", "R"])
def test_claiming_age_exemption_precludes_both_credits(credit):
    """Reject an incompatible election instead of zeroing the requested credit."""
    row = next(r for r in ROWS if r["id"] == "G4-H67-W15000")
    with pytest.raises(DevelopmentRefusalError) as exc:
        _evaluate(*_request(row, age="E1", credit=credit))
    assert exc.value.field == "credit"


def test_separate_residence_cannot_share_a_home_after_six_months_without_living_together():
    """Separate households need a consistent all-year residence answer."""
    row = next(
        r
        for r in ROWS
        if r["status_input"] == "M" and r["fed_eic_eligible"] == "1" and not _refusal(r)
    )
    federal, state = _request(row, age=None, credit="R")
    with pytest.raises(DevelopmentRefusalError) as exc:
        from dataclasses import replace

        _evaluate(
            federal | {"lived_with_spouse": False},
            state | {"family": replace(state["family"], apart_last_six_months=False)},
        )
    assert exc.value.field == "lived_with_spouse"


@pytest.mark.parametrize("answer", [None, True])
def test_separate_household_credit_bars(answer):
    """A positive EIC needs both answers and cannot be combined with either claim."""
    row = next(r for r in ROWS if r["id"] == "G3-M-f14000-s0-apart")
    for field, age, low in (
        ("spouse_claims_age_deduction_or_age_or_blind_exemption", answer, False),
        ("spouse_claims_low_income_credit", False, answer),
    ):
        with pytest.raises(DevelopmentRefusalError) as exc:
            _evaluate(
                *_request(
                    row,
                    age="E1",
                    credit="R",
                    spouse_age_claim=age,
                    spouse_low_credit=low,
                )
            )
        assert exc.value.field == field

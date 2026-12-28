"""Independent Virginia 760 schedule chains. See transfers/evidence.md."""

import csv
import hashlib
from decimal import Decimal

import pytest

from tests.va_resident_2026_test import ROOT, STATUS, DevelopmentRefusalError, _evaluate

pytestmark = pytest.mark.requires_graph
SOURCE = ROOT / "transfers/cases.csv"
with SOURCE.open() as stream:
    ROWS = list(csv.DictReader(stream))
STATUSES = dict(Single="S", MFJ="J", MFS="M", HOH="H", QSS="Q")


def _request(row, choice="E1", *, alternate=False):
    """G4/G5 fill omitted gross or qualified amounts at two explicit endpoints."""
    status = STATUSES[row["fed_filing_status"]]
    joint = status == "J"
    separate = status == "M"

    def owner(k, who):
        return Decimal(row["in_" + k + "_" + who] or 0)

    def total(k):
        return sum(owner(k, who) for who in ("you", "spouse", "owner_unknown_total"))

    def share(k):
        return None if owner(k, "owner_unknown_total") else owner(k, "spouse")

    a = int(row["age_you"])
    b = int(row["age_spouse"] or 0) if joint else 0
    n = int(row["qualifying_children"])

    def gross(k):
        if total(k + "_t") and not row["in_" + k + "_g_you"]:
            return total(k + "_t") + (5000 if alternate else 0)
        return total(k + "_g")

    federal = dict(
        year=2026,
        filing_status=STATUS[status],
        w2_income=total("w"),
        ordinary_dividends=total("div_ord"),
        qualified_dividends=total("div_ord")
        if alternate and row["case_id"].startswith("G5-DIV")
        else total("div_qual"),
        taxable_interest=total("tint"),
        tax_exempt_interest=0,
        short_term_capital_gains=total("stcg"),
        long_term_capital_gains=total("ltcg"),
        ira_distributions=gross("ira"),
        taxable_ira_distributions=total("ira_t"),
        pensions=gross("pen"),
        taxable_pensions=total("pen_t"),
        unemployment_compensation=0,
        social_security_benefits=total("ss"),
        num_dependents=n,
        num_ctc_dependents=n,
        num_eitc_children=n,
        filer_65_or_older=a >= 65,
        spouse_65_or_older=b >= 65,
        filer_blind=False,
        spouse_blind=False,
        lived_with_spouse=True if separate else None,
        eitc_eligible=not separate and bool(n or 25 <= a < 65 or 25 <= b < 65),
        standard_or_itemized="Standard",
        state_and_local_taxes=0,
        federal_itemized=None,
    )
    state = dict(
        Treasury=total("tint"),
        OtherMuni=0,
        FlatA=False,
        FlatB=False,
        PartnerWages=share("w"),
        PartnerPension=share("pen_t"),
        PartnerInterest=share("tint"),
        PartnerDividends=share("div_ord"),
        PartnerShort=share("stcg"),
        PartnerLong=share("ltcg"),
        PartnerIRA=share("ira_t"),
        PartnerUI=0,
        PartnerBenefits=share("ss"),
        PartnerAddition=0,
        PartnerTreasury=share("tint"),
        SeparateVagi=Decimal(row["in_mfs_spouse_vagi"] or 0),
        StatePaid=0,
        Property=0,
        Mortgage=0,
        election="Standard",
        spouse_itemizes=False,
    )
    if a >= 65 or b >= 65:
        state["age_credit_election"] = choice
    if separate and a >= 65:
        state.update(
            spouse_adjusted_federal_agi=Decimal(row["in_mfs_spouse_fagi"]),
            separate_spouse_under_65=int(row["age_spouse"]) < 65,
        )
    return federal, state


FIELDS = {
    **{f"l{i}": f"L{i}" for i in (1, 2, 3, 4, 5, 7, 8, 9, 10, 11, 12, 14, 15)},
    **{f"l{i}_sched": f"L{i}_schedule_method" for i in (16, 17, 18, 23, 27, 28)},
    **{
        f"sta_l{i}_sched": f"sta_l{i}" if i < 8 else f"sta_sched_l{i}"
        for i in range(5, 11)
    },
    **{
        k: k
        for k in (
            "adj_l4",
            "adj_l13",
            "adj_l14",
            "adj_l16b",
            "sta_l1_you",
            "sta_l1_spouse",
        )
    },
    "l4_you": "L4_you",
    "l4_spouse": "L4_spouse",
    "aw_l8": "agews_l8_afagi",
    "aw_l11": "agews_l11",
    "aw_l14": "agews_l14",
    "l12_secB_count": "exB_count",
    "liab_after_nonref_sched": "tax_after_nonrefundable",
    "refundable_credits_sched": "refundable_credits",
}
FEDERAL = {
    **{k: k for k in ("fed_3a", "fed_3b", "fed_4b", "fed_5b", "fed_7a")},
    "fed_6b": "fed_taxable_ss",
    "fed_11a": "fed_agi",
    "fed_27a": "fed_eic",
}


def _compare(row, choice, alternate):
    federal, state = _request(row, choice, alternate=alternate)
    result = _evaluate(federal, state)
    prefix = "va_" + choice.lower() + "_"
    assert result["age_credit_election"] == state.get("age_credit_election")
    fields = {
        prefix + k: v
        for k, v in FIELDS.items()
        if choice == "E2" or k not in ("adj_l13", "adj_l14", "adj_l16b")
    }
    for k, v in (FEDERAL | fields).items():
        if row[k].removeprefix("PROV_"):
            assert result[v] == float(Decimal(row[k].removeprefix("PROV_"))), (
                row["case_id"],
                k,
                row[k],
                result[v],
            )
    assert result["required"] == int(row[prefix + "filing_required"] == "Y")
    return result


def _refusal(args, field):
    with pytest.raises(DevelopmentRefusalError) as caught:
        _evaluate(*args)
    assert caught.value.field == field


@pytest.mark.parametrize(
    "row",
    ROWS,
    ids=lambda r: ("provisional-" if r["prov_columns"] else "") + r["case_id"],
)
def test_transfers(row):
    """Compare each elected chain separately, including both completions of partial inputs."""
    if row["case_id"].endswith("-UNKNOWN"):
        _refusal(
            _request(row),
            "PartnerBenefits"
            if row["in_ss_owner_unknown_total"]
            else "ordinary_dividends",
        )
        return
    for alternate in (
        [False, True]
        if row["grid"] == "5"
        or (not row["in_ira_g_you"] and row["in_ira_t_you"] == "10000")
        else [False]
    ):
        older = int(row["age_you"]) >= 65 or (
            row["fed_filing_status"] == "MFJ" and int(row["age_spouse"]) >= 65
        )
        credit = row["va_e2_e2_available"] == "Y"
        # Without any age amount the ordinary credit chain applies automatically.
        if older or not credit:
            _compare(row, "E1", alternate)
        if credit:
            _compare(row, "E2", alternate)
            if older and any(
                row["va_e1_" + k] != row["va_e2_" + k]
                for k in ("l4", "l12", "l23_sched")
            ):
                _refusal(_request(row, None), "age_credit_election")


def test_source():
    """Pin the complete independently derived file."""
    assert (
        hashlib.sha256(SOURCE.read_bytes()).hexdigest()
        == "d1e7c8f7a6bb33f3a54fc7da8eee491f0adafaf4e7b835a7d3c732b2f13578bb"
    )


def test_gains_stay_with_the_owner():
    """A short loss in one column does not reduce the other spouse's gain."""
    row = next(r for r in ROWS if r["case_id"] == "G2-38-10-LTGYOU-STLSP")
    f, s = _request(row)
    assert _evaluate(f, s)["gain_reading"] == "va.sta.owner_gains"
    for key, field in (
        ("PartnerLong", "long_term_capital_gains"),
        ("PartnerShort", "short_term_capital_gains"),
    ):
        _refusal((f, s | {key: None}), field)


def test_separate_age_requires_spouse_facts():
    """The other spouse is under 65 with a known adjusted federal amount."""
    row = next(r for r in ROWS if r["case_id"] == "G4-M68-SP50")
    f, s = _request(row)
    for k in ("separate_spouse_under_65", "spouse_adjusted_federal_agi"):
        _refusal((f, s | {k: None}), k)


def test_missing_election_without_available_credit():
    """Only E1 applies when neither credit is available."""
    row = next(r for r in ROWS if r["case_id"] == "G4-M68-SP50")
    assert row["va_e2_e2_available"].removeprefix("PROV_") == "N"
    assert _evaluate(*_request(row, None))["age_credit_election"] == "E1"
    _refusal(_request(row, "E2"), "age_credit_election")


def test_itemized_transfer_refused():
    """G1 does not establish the itemized outcome for dividends."""
    row = next(r for r in ROWS if r["case_id"] == "G1-S-DIV-Q0")
    f, s = _request(row)
    _refusal(
        (f | {"standard_or_itemized": "Itemized"}, s | {"election": "Itemized"}),
        "standard_or_itemized",
    )

"""Two independent derivations per state, described in the fixture README."""

import csv
import gzip
import hashlib
from decimal import ROUND_HALF_UP, Decimal
from pathlib import Path

import pytest

import tenforty as tf
from tenforty import state_facts as sf
from tenforty.backends.graph import GraphBackend
from tenforty.core import _graph_facts
from tenforty.models import FederalItemized, TaxReturnInput, UnsupportedInputError

pytestmark = pytest.mark.requires_graph
ROOT = Path(__file__).parent / "fixtures/states/social-security"
FILES = {
    "bOH": (412, "1d71ca3f3c1cbc742f2761a9735ce9a1cc90ba1c184512a242419e3ec6a91881"),
    "bIN": (392, "1a34c3a7f2997c5f83cb89b790e329557c46c4424ac8c4561f4cdd58bc3f55bc"),
    "bIL": (371, "ec68d156add512f79cbb9db54cf219efc991fdde2b6756e721362444426d03bc"),
    "aOH": (360, "0188238b5b46df400bb11f5e684435d6e68b8518cd4f0f471cb429f373e9b007"),
    "aIN": (364, "002de720f4f0ee3df49c13be1257bd76e4962f1b7fb2742773137c483ebdc6f5"),
    "aIL": (342, "0181c4b86d97c6e2218bdcc62d62c0379a7e08a71a02c1a55d8f12ed46f099d9"),
    "aAZ": (364, "af3c8191504e471b2055ae1f13079d88d745dd0d5f4e3daa0c2fd0c16945eea2"),
    "aCA": (390, "e0867dd0de3c8e8addbeded9f221dd35dac9108dd6a8939300e69db6e31d41cb"),
    "aOR": (436, "fd0d1fe58b183ab85352d98a92ebfe371804cab35f1a51d89df5c9bf085457ff"),
    "bAZ": (358, "aea0aca21f42cc86f25d93a76a97a687493637396141bc349af76c0c913e9c3f"),
    "bCA": (376, "39f88544e245015df7276aebd31f719070ac647dc09d00bb13a2da0b975faedb"),
    "bOR": (439, "bff683b134b99867b6af7312fd66436515de37fe895f8cc506307c60e485d48c"),
    "aME": (338, "6644c459f3df2062690f5fffcd89496d97fc37d5c824d7890a24e387f2165bdc"),
    "aNC": (308, "1da4dacc302d69e21954c47543e1445c5897790c7c47e95a73168f65b221f107"),
    "aVA": (356, "37cae93655e7a12bf01274a23d6a04684c760e77fa9fa88b9d3bfec39a52eb9b"),
    "bME": (364, "5dc0112d74bdfeb1a4ec6dbdbaeb5aa19a60b8272e84d9d389ef748cf43a49a8"),
    "bNC": (336, "7f1f5194a695196eefef2f31ec532e0a5171928d6e339c7dc311596d227689e7"),
    "bVA": (352, "c38bbf5aec4643d5edef3ef23854358e6d45ede64e15b48c5f4bf493d5675357"),
}


def _midwest_inputs(row):
    if "in_status" in row:
        return {key.removeprefix("in_"): value for key, value in row.items()}
    return dict(
        row,
        benefits=row["benefits_ssa1099_box5"],
        wages=row["wages_w2_box1"],
        interest=row["interest_bank"],
        treasury=row["interest_treasury"],
        ira=row["ira_taxable"],
        pension=row["pension_taxable"],
        ord_div=row["div_ordinary"],
        qual_div=row["div_qualified"],
        qualifying_children=row["qualifying_child"],
    )


def _inputs(row):
    def amount(*keys):
        return int(next(row[case] for case in keys if case in row) or 0)

    state = row["state"]
    status = row["status"]
    separate = status == "M"
    joint = status.startswith("J")
    treasury = amount("treasury", "treasury_interest", "us_treasury_interest")
    muni = amount(
        "muni",
        "muni_interest_other_state",
        "municipal_interest_other_state",
        "muni_other_state_interest",
    )
    ira = amount("ira", "ira_distribution", "ira_taxable_distribution")
    pension = amount("pension", "pension_distribution", "private_pension_taxable")
    children = amount("dependents", "qualifying_children")
    case = dict(
        state=state,
        year=amount("year", "tax_year"),
        filing_status="Married/Joint"
        if joint
        else dict(S="Single", M="Married/Sep", Q="Widow(er)", H="Head_of_House")[
            status
        ],
        filer_65_or_older=amount("age1", "age_first") >= 65,
        spouse_65_or_older=amount("age2", "age_second") >= 65,
        w2_income=amount("wages", "wages_w2_box1_3_5_16"),
        social_security_benefits=amount(
            "benefits", "ssa_benefits", "ssa1099_box5_benefits"
        ),
        taxable_interest=amount(
            "interest", "taxable_interest", "taxable_interest_other"
        )
        + treasury,
        tax_exempt_interest=muni,
        long_term_capital_gains=amount("lt_gain", "long_term_gain", "ltcg"),
        ordinary_dividends=amount("ord_div", "ordinary_dividends"),
        qualified_dividends=amount("qual_div", "qualified_dividends"),
        num_ctc_dependents=children,
        num_dependents=children,
        ira_distributions=ira,
        taxable_ira_distributions=ira,
        pensions=pension,
        taxable_pensions=pension,
    )
    facts = {}
    if muni:
        facts["taxable_exempt_interest"] = muni
    if treasury and state == "CA":
        facts.update(
            income_subtractions=treasury,
            income_subtractions_exclude_social_security=True,
        )
    if joint and state == "VA":
        facts["spouse_virginia_adjusted_gross_income"] = 0
    if separate:
        case["lived_with_spouse"] = False
        if state in ("CA", "AZ", "NC", "OR"):
            facts["spouse_claims_itemized_deductions"] = False
    if state == "IN":
        facts.update(
            county_code=49,
            additional_exemption_children=children,
            first_time_additional_exemption_children=0,
        )
    if state == "OH":
        if joint:
            facts["spouses_both_have_qualifying_income"] = False
        if pension or ira:
            facts["retirement_income"] = pension + ira
        case.update(eitc_eligible=bool(children), num_eitc_children=children)
    if amount("itemize", "itemize_federal_and_state"):
        non_tax = amount(
            "mortgage", "mortgage_interest", "home_mortgage_interest"
        ) + amount("cash_gifts", "gifts")
        taxes = amount("property_tax", "real_property_tax", "prop_tax")
        case.update(
            standard_or_itemized="Itemized",
            state_and_local_taxes=taxes,
            federal_itemized=FederalItemized(regular_tax=non_tax, amt=non_tax),
        )
        if state not in ("IL", "IN", "OH"):
            facts["itemized_deductions"] = (
                non_tax + taxes
                if state != "NC"
                else min(non_tax + taxes - amount("cash_gifts", "gifts"), 20000)
                + amount("cash_gifts", "gifts")
            )
    if facts:
        case["state_facts"] = getattr(sf, state)(**facts)
    return case


BENEFITS = dict(
    aIL="il_L5_of_which_social_security",
    bIL="il_ss_removed",
    aIN="sch2_L5_taxable_social_security",
    bIN="in_sched2_L5",
    aOH="oh_schadj_L16_taxable_social_security_deduction",
    bOH="oh_adj_L16",
    aAZ="az140_L30_social_security_subtraction",
    bAZ="az_L30",
    aOR="or40_L11_social_security_subtraction",
    bOR="or_L11",
    aCA="schCA_I_L6_colB_social_security",
    bCA="ca_schCA_6b_colB_ss",
    aME="sch1S_l3_social_security",
    bME="me_sch1S_L3_taxable_ss",
    aNC="nc_schS_l19_taxable_social_security",
    bNC="nc_schS_L19_taxable_ss",
    aVA="va760_l5_ss_subtraction",
    bVA="va_L5_ss_subtraction",
)
TOTALS = dict(
    IL="il_1040_L8_total_subtractions",
    IN="in_it40_L4_total",
    AZ="az_140_L35_total_subtractions",
    CA="ca_540_L14_ca_subtractions",
    ME="me_1040me_L15_me_total_subtractions",
    NC="nc_d400_L8Total_total_deductions",
    OR="or_40_L20_or_total_subtractions",
    VA="va_760_L5Total_social_security_subtraction",
)


def _rows():
    for key, (count, digest) in FILES.items():
        data = gzip.decompress((ROOT / f"{key}.csv.gz").read_bytes())
        assert hashlib.sha256(data).hexdigest() == digest, key
        rows = list(csv.DictReader(data.decode().splitlines()))
        assert len(rows) == count, key
        for row in rows:
            yield pytest.param(
                key,
                dict(row, state=key[1:]),
                id=key + "-" + (row.get("id") or row["case_id"]),
            )


def _variant(key, row):
    if key == "bVA":
        if row["status"] == "Q":
            return "rQ1_"
        if row["age1"] == "64":
            return "r64later_"
    if key == "bME":
        if row["status"] == "M":
            return "rM1_"
        if row["age1"] == "64":
            return "r64b_"
    if key in ("aME", "aVA") and row["age_first"] == "64":
        return "reading2_"
    return ""


def _subtraction(state, case, evaluator):
    # Isolate the benefit component in a total that can also contain a
    # linked deduction. Expected amounts always come from the CSV.
    if state == "OH":
        return (
            evaluator.eval("oh_it1040_L1_federal_agi")
            + case["tax_exempt_interest"]
            - evaluator.eval("oh_it1040_L4_oh_agi")
        )
    value = evaluator.eval(TOTALS[state])
    if state == "AZ" and case["year"] == 2025:
        value -= evaluator.eval("az_140_MCTCP")
    if state == "OR":
        value -= evaluator.eval("or_40_L18_federal_tax_subtraction")
    if state == "CA" and "state_facts" in case:
        value -= case["state_facts"].income_subtractions or 0
    return value


@pytest.mark.parametrize("key,row", list(_rows()))
def test_state_benefit_subtraction(key, row):
    """Compare federal and state transfers before any downstream method differences."""
    if key[1:] in ("IL", "IN", "OH"):
        row = _midwest_inputs(row)
    case = _inputs(row)
    state = case["state"]
    if state == "VA" and row["status"] == "M":
        with pytest.raises(UnsupportedInputError) as caught:
            tf.evaluate_return(**case)
        assert caught.value.identifier == "va_mfs_age_deduction"
        return
    result = tf.evaluate_return(**case)
    ti = TaxReturnInput(**case)
    _graph_facts(ti, case.get("state_facts"), False)
    evaluator, _ = GraphBackend()._create_evaluator(ti)
    federal = next(
        row[a]
        for a in (
            "f1040_L6b_taxable_SS",
            "f1040_L6b_ss_taxable",
            "f1040_L6b",
            "f1040_l6b",
            "f1040_l6b_taxable_ss",
            "fed_L6b_taxable_ss",
        )
        if a in row
    )
    assert Decimal(
        str(evaluator.eval("us_1040_L6b_social_security_taxable"))
    ) == Decimal(federal)
    prefix = _variant(key, row)

    def field(col):
        return row.get(prefix + col) or row.get(col)

    benefits = field(BENEFITS[key])
    if benefits:
        expected = Decimal(benefits)
        if key == "bIL":
            expected = expected.quantize(Decimal(1), rounding=ROUND_HALF_UP)
        assert _subtraction(state, case, evaluator) == expected
    else:
        assert key in ("aME", "aVA")
    if state != "CA" and any(
        int(row.get(name) or 0) != 0
        for name in ("treasury", "treasury_interest", "us_treasury_interest")
    ):
        return
    if state in ("ME", "IL") and (case["pensions"] or case["ira_distributions"]):
        return
    if state == "VA":
        _virginia(row, field, evaluator, result)
        return
    if state == "IN":
        _indiana(key, field, evaluator, result)
        return
    _tax(key, row, case, field, result)


def _indiana(key, field, evaluator, result):
    columns = (
        (
            "it40_L7_indiana_agi",
            "it40_L8_state_tax",
            "it40_L9_county_tax_marion",
            "it40_L11_indiana_taxes_total_tax_before_payments",
        )
        if key == "aIN"
        else ("in_it40_L7", "in_it40_L8", "in_it40_L9", "in_it40_L11")
    )
    income, tax, county, total = map(field, columns)
    if income:
        assert evaluator.eval("in_it40_L5_income_after_deductions") - evaluator.eval(
            "in_it40_L6_total"
        ) == Decimal(income)
        assert result.state_taxable_income == max(0, Decimal(income))
        assert evaluator.eval("in_it40_L8_in_state_tax") == Decimal(tax)
        assert evaluator.eval("in_it40_L9_county_tax") == Decimal(county)
        assert result.state_total_tax == Decimal(total)


def _virginia(row, field, evaluator, result):
    if row.get("va_option_chosen") == "refundable_eic_no_age_benefits":
        assert result.state_total_tax == Decimal(row["va_alt_age_option_tax"])
        return
    if field("va_route") == "credit_route":
        return
    age = field("va760_l4_age_deduction") or field("va_L4_age_deduction")
    if age and not (row["status"] == "J" and int(age) % 2):
        assert evaluator.eval("va_760_L4_age_deduction") == Decimal(age)
    tax = field("va760_l16_tax_by_rate_schedule") or field("va_L16_tax_by_schedule")
    if tax:
        assert evaluator.eval("va_760_L16_va_tax") == Decimal(tax)


def _tax(key, row, case, field, result):
    cols = {
        "aIL": ("il1040_L11_net_income", "il1040_L19_tax_after_credits"),
        "bIL": ("il_it1040_L11", "il_it1040_L19"),
        "aOH": (
            "it1040_L5_ohio_taxable_income",
            "it1040_L10_tax_after_nonrefundable_credits",
        ),
        "bOH": ("oh_it1040_L5", "oh_it1040_L10"),
        "aAZ": ("az140_L45_taxable_income", "az140_L52_balance_of_tax"),
        "bAZ": ("az_L45", "az_L52"),
        "aOR": ("or40_L19_taxable_income", "or40_L31_tax_after_credits"),
        "bOR": ("or_L19", "or_L31"),
        "aCA": ("ca540_L19_taxable_income", "ca540_L64_total_tax"),
        "bCA": ("ca_L19", "ca_L64"),
        "aME": ("me1040_l19_taxable_income", "me1040_l24_net_tax"),
        "bME": ("me_L19_taxable_income", "me_L24_net_tax"),
        "aNC": ("nc_d400_l12b_l14_taxable_income", "nc_total_tax_before_payments"),
        "bNC": ("nc_L14_taxable_income", "nc_L19_total_tax"),
    }
    taxable, tax = map(field, cols[key])
    state = case["state"]
    if case.get("federal_itemized") and row["status"] == "J":
        if state == "AZ":
            return
        if key == "aNC":
            taxable, tax = None, row["nc_tax_if_other_method"]
        if key == "bNC":
            taxable, tax = (
                row["nc_alt_standard_L14_taxable_income"],
                row["nc_alt_standard_L19_total_tax"],
            )
    if state == "ME":
        if key == "aME" and case["year"] == 2024 and case["w2_income"] == 200000:
            taxable = None
        if case["year"] == 2025 and taxable and int(taxable) < 50:
            if key == "aME" or int(taxable) > 0:
                tax = None
    if taxable:
        assert result.state_taxable_income == max(0, Decimal(taxable))
    if tax:
        assert result.state_total_tax == Decimal(tax)

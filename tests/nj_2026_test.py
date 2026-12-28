"""Full-year NJ resident cases. See fixtures/states/nj-2026/evidence.md for common facts."""

import csv
import hashlib
from dataclasses import replace
from decimal import Decimal
from pathlib import Path

import pytest

from tests.development_runner import (
    DevelopmentRefusalError,
    _evaluate_prepared,
    _filing_status_to_runtime,
)
from tests.fixtures.development_projection import _checked_projection, _year
from tests.fixtures.ordinary_lines_2026 import STATUS

pytestmark = pytest.mark.requires_graph
FILE = Path(__file__).parent / "fixtures/states/nj-2026/cases.csv"
with FILE.open(encoding="utf-8") as stream:
    ROWS = list(csv.DictReader(stream))


def _request(row):
    """Build both input sets solely from resident facts, through share_rule."""

    def amount(key):
        return Decimal(row[key])

    joint = row["status"] == "J"
    separate = row["status"] == "M"
    age = int(row["age_primary"])
    spouse = int(row["age_spouse"]) if joint else None
    students = int(row["college_student_age20"])
    young = int(row["children_age8"])
    children = young + students
    barred_by_age = not (children or 25 <= age < 65 or (joint and 25 <= spouse < 65))
    age_only = age >= 18 and not separate and barred_by_age
    pension = amount("pension_primary") + amount("pension_spouse")
    federal = dict(
        year=2026,
        filing_status=STATUS[row["status"]],
        w2_income=amount("w_primary") + amount("w_spouse"),
        taxable_interest=amount("int_bank") + amount("int_us_treasury"),
        tax_exempt_interest=amount("int_nj_muni") + amount("int_pa_muni"),
        qualified_dividends=amount("div_qualified"),
        ordinary_dividends=amount("div_qualified"),
        short_term_capital_gains=amount("st_gain"),
        long_term_capital_gains=amount("lt_gain"),
        rental_income=amount("rental_net"),
        social_security_benefits=amount("social_security"),
        unemployment_compensation=amount("unemployment"),
        pensions=pension,
        taxable_pensions=pension,
        num_dependents=children,
        num_ctc_dependents=young,
        num_eitc_children=children,
        eitc_eligible=not (separate or barred_by_age),
        filer_blind=bool(int(row["blind_primary"])),
        filer_65_or_older=age >= 65,
        spouse_65_or_older=joint and spouse >= 65,
        lived_with_spouse=True if separate else None,
    )
    if joint and amount("business_net"):
        federal.update(
            filer_self_employment_income=amount("business_net"),
            spouse_self_employment_income=0,
            filer_social_security_wages=amount("w_primary"),
            spouse_social_security_wages=amount("w_spouse"),
        )
    else:
        federal["self_employment_income"] = amount("business_net")
    state = dict(
        Age62=age >= 62,
        Partner62=joint and spouse >= 62,
        PartnerPension=amount("pension_spouse"),
        Students=students,
        Treasury=amount("int_us_treasury"),
        OtherMuni=amount("int_pa_muni"),
        Medical=amount("medical_paid"),
        Property=amount("property_tax_total"),
        Rent=amount("rent_total"),
        AgeOnly=age_only,
    )
    return federal, state


STATE = dict(
    l13="L13_exemptions",
    l16a="L16a_interest",
    l16b="L16b_exempt",
    l18="L18_business",
    l19="L19_dispositions",
    l23="L23_rental",
    l27="L27_total",
    ex28a_lineA="ExA",
    ex28a_lineB_raw="ExB",
    l28a="L28a_pension",
    wsD_1="D1",
    wsD_2="L28a_pension",
    wsD_3="D3",
    wsD_5="L18_business",
    wsD_8="D8",
    wsD_9="L28b_other",
    l28b="L28b_other",
    l28c="L28c_excluded",
    l29="L29_gross",
    l30="L13_exemptions",
    l29_raw="Gross",
    wsF_2="F2",
    wsF_3="L31_medical",
    wsF_6="L31_medical",
    l31="L31_medical",
    bus2_1a="L18_business",
    bus2_4a="L23_rental",
    bus2_6a="B7",
    bus2_6b="B6b",
    bus2_12="B12",
    bus2_7="B7",
    bus2_8="B8",
    bus2_9="B9",
    bus2_11="L35_adjustment",
    l35="L35_adjustment",
    l38="L38_deductions",
    l39="L39_income",
    wsG_rent_line8="G8",
    l40a="L40a_property",
    wsH_1="L40a_property",
    wsH_2="H2",
    wsH_3="L39_income",
    wsH_4A="H2",
    wsH_5A="H5A",
    wsH_5B="L39_income",
    wsH_6A="H6A",
    wsH_6B="H6B",
    wsH_7="H7",
    l41="L41_deduction",
    l42="L42_taxable",
    l43="L43_tax",
    l45="L43_tax",
    l50="L43_tax",
    l54="L43_tax",
    l56="L56_credit",
    l58="L58_eic",
    l66="L66_refunds",
    l67_tax_due="L67_due",
    l68_overpayment="L68_overpayment",
    tax_before_credits="L43_tax",
    tax_after_nonrefundable="L43_tax",
    refundable_credits="L66_refunds",
    net_liability="Net",
)
LINES = {k: "nj_1040_" + v for k, v in STATE.items()} | dict(
    l15="wages_L1z_earned",
    l17="us_schedule_b_L6_dividends",
    l20a="wages_L5b_taxable_pension",
    dop_net_raw="us_schedule_d_L16_net",
    wsD_4="wages_L1z_earned",
    bus2_1b="us_schedule_1_L3_business",
    bus2_4b="us_schedule_1_L5_rental",
    fed_agi="us_1040_L11a_agi",
    fed_investment_income="refunds_Investment",
    fed_eic="refunds_L27a_eic",
)


def _evaluate(federal, state):
    """Keep the federal admission checks and bind only the NJ extension."""
    _, _, prepared, _, _ = _checked_projection(**federal)
    loaded = _year()
    overrides = {
        loaded.coverage["input_nodes"]["nj_1040_" + k]: float(v)
        for k, v in state.items()
    }
    assert all(prepared.node_inputs[k] == 0 for k in overrides)
    return _evaluate_prepared(
        loaded,
        replace(prepared, node_inputs=prepared.node_inputs | overrides),
        additional_outputs=LINES | {"required": "nj_1040_Required"},
    )


STATE_ONLY = {f"NJ26-C1-M-TI{income}" for income in (999999, 1000000, 1000001)}


def _separate_wages(federal):
    """Isolate NJ arithmetic on three wages-only federal refusal controls."""
    loaded = _year()
    runtime = loaded.graph.runtime(_filing_status_to_runtime(federal["filing_status"]))
    for key in loaded.graph.input_names():
        runtime.set(key, float(federal["w2_income"]) if key == "wages_First" else 0.0)
    return {
        key: runtime.eval(node)
        for key, node in LINES.items()
        if not key.startswith("fed_")
    } | {"required": runtime.eval("nj_1040_Required")}


def _expected(row):
    return {
        key: float(Decimal(row[key].removeprefix("PROV_")))
        for key in LINES
        if row[key] and (row["id"] not in STATE_ONLY or not key.startswith("fed_"))
    }


def _case(row):
    provisional = any(v.startswith("PROV_") for v in row.values())
    return ("provisional-draft-eic-" if provisional else "") + row["id"]


def test_evidence():
    """Pin the delivered bytes and the number of provisional returns."""
    assert (
        hashlib.sha256(FILE.read_bytes()).hexdigest()
        == "bbf764477aa0f6f7c4f05720f3de8b819cc83e9f91c53a2669b428c52d0efa7f"
    )
    assert len(ROWS) == 380
    assert sum(_case(r).startswith("provisional-") for r in ROWS) == 50


@pytest.mark.parametrize("row", ROWS, ids=_case)
def test_resident(row):
    """Compare reached lines exactly after a single conversion to float."""
    federal, state = _request(row)
    if row["id"] in STATE_ONLY:
        with pytest.raises(DevelopmentRefusalError) as error:
            _evaluate(federal, state)
        assert (error.value.stage, error.value.field) == (
            "evaluate",
            "us_form_6251_SeparateAdjustment",
        )
        assert not any(state.values())
        values = _separate_wages(federal)
    else:
        values = _evaluate(federal, state)
    assert values["required"] == int(row["filing_required_line29"] == "yes")
    expected = _expected(row)
    assert {k: values[k] for k in expected} == expected
    if row["pt_election"]:
        assert (values["l41"] > 0) == row["pt_election"].startswith("deduction")
        assert (values["l56"] > 0) == (row["pt_election"] == "credit")

"""IA 1040 resident worksheet inputs. See docs/validation/state-fixtures/ia-2026.md."""

import csv
from dataclasses import replace
from pathlib import Path
from typing import NoReturn

from tests.development_runner import (
    DevelopmentRefusalError,
    _evaluate_prepared,
    _parse_amount,
)
from tests.fixtures.development_projection import _checked_projection, _year
from tests.fixtures.ordinary_lines_2026 import STATUS

with (Path(__file__).parent / "states/ia-2026/districts.csv").open() as source:
    DISTRICTS = {
        (r["county"], r["district"]): int(r["percent"]) for r in csv.DictReader(source)
    }

FEDERAL = set(
    """year filing_status num_dependents num_ctc_dependents num_eitc_children
eitc_eligible filer_65_or_older spouse_65_or_older filer_blind spouse_blind
w2_income taxable_interest tax_exempt_interest pensions taxable_pensions
social_security_benefits lived_with_spouse standard_or_itemized
federal_itemized state_and_local_taxes""".split()
)
FACTS = set(
    """resident county district treasury municipal eligible_pension
addback worksheet_column partner_income partner_taxable partner_senior senior_dec31 textbooks rounding day_care filer_wages child_over_half_year apart_last_six_months legally_separated_by_agreement_or_decree separate_homes_at_year_end""".split()
)
LINES = {
    k: f"ia_1040_{k}_amount" if k.startswith("L") else f"ia_1040_{k}"
    for k in "L1d L1f L2 L3 L4 Adjusted Exempt Regular Alternate L5 L8 L9 L11 L12 L18 L19 L20 L24 L25 Net".split()
}


def _refuse(field: str) -> NoReturn:
    raise DevelopmentRefusalError(
        f"Iowa resident estimate requires supported {field}",
        stage="prepare",
        field=field,
    )


def _whole(field, value, *, signed=False):
    amount, _ = _parse_amount(
        value, field=field, require_nonnegative=not signed, require_whole_cents=True
    )
    if amount != int(amount):
        _refuse(field)
    return int(amount)


def _rule_three(facts):
    child = "child_over_half_year"
    apart = "apart_last_six_months"
    written = "legally_separated_by_agreement_or_decree"
    homes = "separate_homes_at_year_end"
    for field in (child, apart, written, homes):
        if facts.get(field) is not None and type(facts[field]) is not bool:
            _refuse(field)
    if facts.get(child) is False:
        return False
    if facts.get(apart) is not True and not (facts.get(written) and facts.get(homes)):
        if facts.get(apart) is None:
            _refuse(apart)
        if facts.get(written) is False or facts.get(homes) is False:
            return False
        _refuse(written if facts.get(written) is None else homes)
    if facts.get(child) is None:
        _refuse(child)
    return True


def evaluate_iowa(federal, facts):
    """Compute the ordinary resident balance, before withholding or estimates."""
    for data, allowed in ((federal, FEDERAL), (facts, FACTS)):
        unknown = set(data) - allowed
        if unknown:
            _refuse(sorted(unknown)[0])
    if federal.get("year") != 2026:
        _refuse("year")
    status = federal.get("filing_status")
    if status not in STATUS.values():
        _refuse("filing_status")
    if facts.get("resident") is not True:
        _refuse("resident")
    county = facts.get("county")
    district = facts.get("district")
    if not isinstance(county, str) or county not in {c for c, _ in DISTRICTS}:
        _refuse("county")
    if not isinstance(district, str) or (county, district) not in DISTRICTS:
        _refuse("district")
    if type(federal.get("eitc_eligible")) is not bool:
        _refuse("eitc_eligible")
    v, _, prepared, _, result = _checked_projection(**federal)
    if result.federal_earned_income_credit is None:
        _refuse("eitc_eligible")

    def part(name, key):
        total = _whole(key, v[key] or 0)
        value = _whole(name, facts.get(name) if total else facts.get(name, 0))
        if value > total:
            _refuse(name)
        return value

    joint = status == STATUS["J"]
    if not joint and (v["spouse_65_or_older"] or v["spouse_blind"]):
        _refuse("spouse_boxes")
    aged = int(v["filer_65_or_older"]) + int(v["spouse_65_or_older"])
    senior = facts.get("senior_dec31", False)
    if (
        (aged and "senior_dec31" not in facts)
        or type(senior) is not bool
        or (senior and not aged)
    ):
        _refuse("senior_dec31")
    partner = taxable = 0
    unknown = False
    supplements = {}
    addback = facts.get("addback", "IA_ADDBACK_FULL")
    if addback not in ("IA_ADDBACK_FULL", "IA_ADDBACK_CAPPED"):
        _refuse("addback")
    capped = addback == "IA_ADDBACK_CAPPED"
    column = facts.get("worksheet_column", "A")
    if column not in ("A", "B"):
        _refuse("worksheet_column")
    readings = [addback]

    if status == STATUS["M"]:
        if type(facts.get("partner_senior")) is not bool:
            _refuse("partner_senior")
        senior = senior or facts["partner_senior"]
        unknown = "partner_income" not in facts and "partner_taxable" not in facts
        if unknown:
            # Under-65 spouses with the standard deduction cannot benefit
            # from 41-145. See the proof in the evidence page.
            if (
                senior
                or capped
                or v["standard_or_itemized"] == "Itemized"
                or v["federal_itemized"] is not None
                or v["state_and_local_taxes"]
                or any(
                    v[k]
                    for k in (
                        "taxable_interest",
                        "tax_exempt_interest",
                        "pensions",
                        "social_security_benefits",
                    )
                )
            ):
                _refuse("partner_income")
        else:
            partner = _whole(
                "partner_income", facts.get("partner_income"), signed=capped
            )
            taxable = _whole(
                "partner_taxable", facts.get("partner_taxable"), signed=True
            )
            if taxable > partner:
                _refuse("partner_taxable")
        if v["eitc_eligible"] and v["num_eitc_children"]:
            allowed = _rule_three(facts)
            supplements["refunds_Barred"] = float(not allowed)
            readings.append(
                "ia.separated_spouse_eic" if allowed else "ia.rule_3_eic_barred"
            )
    else:
        for key in (
            "worksheet_column",
            "partner_income",
            "partner_taxable",
            "partner_senior",
        ):
            if key in facts:
                _refuse(key)
    books = _whole("textbooks", facts.get("textbooks", 0))
    if books and not v["num_dependents"]:
        _refuse("textbooks")
    if "day_care" in facts:
        if (
            status == STATUS["M"]
            or v["num_dependents"] != 1
            or not v["num_ctc_dependents"]
        ):
            _refuse("day_care")
        expenses = _whole("day_care", facts["day_care"])
        wages = _whole("w2_income", v["w2_income"])
        if not wages or v["pensions"] or v["social_security_benefits"]:
            _refuse("day_care")
        if joint:
            first = _whole("filer_wages", facts.get("filer_wages"))
            if not 0 < first < wages:
                _refuse("filer_wages")
            supplements.update(
                wages_First=first,
                wages_FirstMed=first,
                wages_Second=wages - first,
                wages_SecondMed=wages - first,
            )
        supplements.update(us_form_2441_Persons=1, us_form_2441_L2d=expenses)
    if "filer_wages" in facts and "wages_First" not in supplements:
        _refuse("filer_wages")
    rounding = facts.get("rounding", "W1")
    if rounding not in ("W1", "W2"):
        _refuse("rounding")
    readings.append("ia.round." + rounding)
    fields = dict(
        Senior=int(senior),
        Boxes=aged + int(v["filer_blind"]) + int(v["spouse_blind"]),
        Dependents=v["num_dependents"],
        Treasury=part("treasury", "taxable_interest"),
        Municipal=part("municipal", "tax_exempt_interest"),
        Retirement=part("eligible_pension", "taxable_pensions"),
        CapDeduction=int(capped),
        ColumnB=int(column == "B"),
        PartnerIncome=partner,
        PartnerTaxable=taxable,
        School=DISTRICTS[county, district],
        Books=books,
    )
    year = _year()
    names = year.coverage["input_nodes"]
    inputs = {names["ia_1040_" + k]: float(x) for k, x in fields.items()}
    assert set(inputs) == {n for k, n in names.items() if k.startswith("ia_1040_")}
    assert all(prepared.node_inputs[n] == 0 for n in inputs)
    outputs = LINES.copy()
    if rounding == "W2":
        outputs.update(
            L19="ia_1040_L19Once_amount",
            L20="ia_1040_L20Once_amount",
            Net="ia_1040_NetOnce",
        )
    if unknown:
        # Filing and worksheet lines can depend on an unknown spouse even
        # when no balance can. Do not report those lines as known.
        for name in ("Exempt", "Alternate"):
            del outputs[name]
    lines = _evaluate_prepared(
        year,
        replace(
            prepared,
            node_inputs=prepared.node_inputs
            | inputs
            | {names[k]: float(v) for k, v in supplements.items()},
        ),
        additional_outputs=outputs,
    )
    return {key: lines[key] for key in outputs} | {"readings": tuple(readings)}

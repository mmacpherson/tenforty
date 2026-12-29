"""Private Form 140 adapter for ordinary full-year residents, before voluntary gifts."""

from dataclasses import replace
from typing import NoReturn

from tenforty import FederalItemized
from tests.development_runner import (
    DevelopmentRefusalError,
    _evaluate_prepared,
    _parse_amount,
)
from tests.fixtures.development_projection import _checked_projection, _year
from tests.fixtures.ordinary_lines_2026 import STATUS

FEDERAL = set(
    """year filing_status w2_income taxable_interest tax_exempt_interest
ordinary_dividends qualified_dividends unemployment_compensation
ira_distributions taxable_ira_distributions pensions taxable_pensions social_security_benefits
short_term_capital_gains long_term_capital_gains self_employment_income schedule_1_income
num_dependents num_ctc_dependents num_eitc_children eitc_eligible
filer_65_or_older spouse_65_or_older filer_blind spouse_blind lived_with_spouse
qualified_tips qualified_overtime vehicle_loan_interest standard_or_itemized
federal_itemized state_and_local_taxes""".split()
)
FACTS = set(
    """resident_scope excise_household election spouse_itemizes community_allocated
treasury other_muni later_net earlier_net public_filer public_spouse military private
parents parent_assistance under17 older gifts medical allowed_medical
care_expenses federal_care_credit withheld estimated extension ordinary_business cash_prize
""".split()
)

LINES = {
    line: f"az_140_{line}_amount"
    for line in "L12 L19 L20 L21 L22 L23 L24 L29a L30 L35 L36 L37 L38 L39 L41 L42 L43 L44 L45 L46 L49 L50 L52 L56 L59 L60 L61".split()
}
LINES.update(
    A3="az_140_A3",
    A18="az_140_A18",
    L15="az_140_OtherMuni",
    L28="az_140_Treasury",
    L29b="az_140_Military",
)


def _refuse(field: str) -> NoReturn:
    raise DevelopmentRefusalError(
        f"Check Arizona resident fact {field}", stage="prepare", field=field
    )


def _whole(field, value, *, signed=False):
    amount, _ = _parse_amount(
        value, field=field, require_nonnegative=not signed, require_whole_cents=True
    )
    if amount != int(amount):
        _refuse(field)
    return int(amount)


def _transfers(v, facts):
    def part(name, total):
        if total and facts.get(name) is None:
            _refuse(name)
        value = _whole(name, facts.get(name, 0))
        if value > total:
            _refuse(name)
        return value

    pension = v["taxable_pensions"] or 0
    if v["pensions"] != pension:
        _refuse("taxable_pensions")
    if v["ira_distributions"] != (v["taxable_ira_distributions"] or 0):
        _refuse("taxable_ira_distributions")
    joint = v["filing_status"] == STATUS["J"]
    first = part("public_filer", pension)
    second = part("public_spouse", pension if joint else 0)
    military = part("military", pension)
    if first + second + military + part("private", pension) != pension:
        _refuse("pensions")

    long = v["long_term_capital_gains"]
    if long or "later_net" in facts or "earlier_net" in facts:
        # Unverifiable dates belong to the earlier pool (instructions p. 13).
        later = _whole("later_net", facts.get("later_net"), signed=True)
        earlier = _whole("earlier_net", facts.get("earlier_net"), signed=True)
        if later + earlier != long:
            _refuse("long_term_capital_gains")
    else:
        later = 0
    if v["self_employment_income"] and facts.get("ordinary_business") is not True:
        _refuse("ordinary_business")
    if v["schedule_1_income"] and (
        facts.get("cash_prize") is not True or v["schedule_1_income"] < 0
    ):
        _refuse("cash_prize")
    return dict(
        Treasury=part("treasury", v["taxable_interest"]),
        OtherMuni=part("other_muni", v["tax_exempt_interest"]),
        LaterNet=later,
        PublicA=first,
        PublicB=second,
        Military=military,
    )


def _family(v, facts):
    total = v["num_dependents"]

    def count(name):
        if total and name not in facts:
            _refuse(name)
        return _whole(name, facts.get(name, 0))

    young, older, parents = map(count, ("under17", "older", "parents"))
    if parents and facts.get("parent_assistance") is not True:
        _refuse("parent_assistance")
    if parents > 1 or young + older + parents != total:
        _refuse("num_dependents")
    if v["num_ctc_dependents"] is not None and v["num_ctc_dependents"] > young:
        _refuse("num_ctc_dependents")
    care = _whole("care_expenses", facts.get("care_expenses", 0))
    credit = _whole(
        "federal_care_credit", facts.get("federal_care_credit", None if care else 0)
    )
    if credit > care:
        _refuse("federal_care_credit")
    if care and (not young or v["filing_status"] != STATUS["J"]):
        _refuse("care_expenses")
    return dict(Young=young, Older=older, Parents=parents, Care=care, CareCredit=credit)


def _deduction(v, facts):
    election = facts.get("election")
    if election not in ("Standard", "Itemized"):
        _refuse("election")
    itemize = election == "Itemized"
    if v["filing_status"] == STATUS["M"]:
        if facts.get("community_allocated") is not True:
            _refuse("community_allocated")
        if facts.get("spouse_itemizes") is not itemize:
            _refuse("spouse_itemizes")
        for field in ("spouse_65_or_older", "spouse_blind"):
            if v[field]:
                _refuse(field)
    elif "spouse_itemizes" in facts:
        _refuse("spouse_itemizes")

    medical = _whole("medical", facts.get("medical", 0))
    allowed = _whole(
        "allowed_medical", facts.get("allowed_medical", None if medical else 0)
    )
    other = v["federal_itemized"]
    if other is not None and not isinstance(other, FederalItemized):
        _refuse("federal_itemized")
    if allowed > medical or allowed > (other.regular_tax if other else 0):
        _refuse("allowed_medical")
    return dict(
        Itemize=int(itemize),
        Gifts=_whole("gifts", facts.get("gifts", 0)),
        Medical=medical,
        AllowedMedical=allowed,
    )


def evaluate_arizona(federal, facts):
    """Read only state lines. Federal Schedule A and care amounts are completed inputs."""
    for keys, permitted in ((federal, FEDERAL), (facts, FACTS)):
        extra = set(keys) - permitted
        if extra:
            _refuse(sorted(extra)[0])
    if federal.get("year") != 2026:
        _refuse("year")
    if federal.get("filing_status") not in STATUS.values():
        _refuse("filing_status")
    for field in ("resident_scope", "excise_household"):
        if facts.get(field) is not True:
            _refuse(field)
    values, _, prepared, _, _ = _checked_projection(**federal)
    fields = (
        _transfers(values, facts) | _family(values, facts) | _deduction(values, facts)
    )
    for name in ("withheld", "estimated", "extension"):
        fields[name.title()] = _whole(name, facts.get(name, 0))
    loaded = _year()
    nodes = loaded.coverage["input_nodes"]
    inputs = {nodes["az_140_" + key]: float(value) for key, value in fields.items()}
    assert set(inputs) == {
        node for key, node in nodes.items() if key.startswith("az_140_")
    }
    assert all(prepared.node_inputs[name] == 0 for name in inputs)
    result = _evaluate_prepared(
        loaded,
        replace(prepared, node_inputs=prepared.node_inputs | inputs),
        additional_outputs=LINES,
    )
    return {name: result[name] for name in LINES}

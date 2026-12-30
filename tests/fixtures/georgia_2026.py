"""Private resident Georgia Form 500 with explicit Schedule 1 ownership."""

from dataclasses import replace
from datetime import date
from decimal import Decimal
from typing import NoReturn

from tests.development_runner import (
    DevelopmentRefusalError,
    _evaluate_prepared,
    _parse_amount,
)
from tests.fixtures.development_projection import _checked_projection, _year
from tests.fixtures.ordinary_lines_2026 import STATUS

FEDERAL = set(
    """year filing_status num_dependents num_ctc_dependents num_eitc_children
eitc_eligible filer_65_or_older spouse_65_or_older filer_blind spouse_blind
w2_income ordinary_dividends taxable_interest tax_exempt_interest long_term_capital_gains
ira_distributions taxable_ira_distributions pensions taxable_pensions
social_security_benefits lived_with_spouse standard_or_itemized
federal_itemized state_and_local_taxes""".split()
)
FACTS = set(
    """ordinary_resident filer_birth spouse_birth filer_disability spouse_disability
treasury other_muni private_retirement filer_share low_credit children joint_limit
spouse_itemizes ga_or_sales_only itemizer_claim withheld estimated""".split()
)
LINES = {
    k: f"ga_500_{k}_amount"
    for k in "L8 L9 L10 L11 L12a L12b L12c L13 L14 L15c L16 L17a L17b L17c L19 L22 L23 L28 L29 L30".split()
}
LINES.update(
    {
        k: f"ga_500_{k}"
        for k in "EarnedA EarnedB RetirementA RetirementB Benefits".split()
    }
)


def _refuse(field: str) -> NoReturn:
    raise DevelopmentRefusalError(
        f"Georgia Form 500 requires a supported {field}", stage="prepare", field=field
    )


def _amount(field, value, *, whole=True):
    amount, _ = _parse_amount(
        value, field=field, require_nonnegative=True, require_whole_cents=True
    )
    if whole and amount != int(amount):
        _refuse(field)
    return amount


def _adult(owner, facts, values):
    key = owner + "_birth"
    birth = facts.get(key)
    if type(birth) is not date or birth > date(2026, 12, 31):
        _refuse(key)
    flag = owner + "_65_or_older"
    if values[flag] != (birth <= date(1962, 1, 1)):
        _refuse(flag)
    disability = owner + "_disability"
    onset = facts.get(disability)
    if onset is not False and (
        type(onset) is not date or not birth <= onset <= date(2026, 1, 1)
    ):
        _refuse(disability)
    return 2026 - birth.year, int(onset is not False)


def _owners(v, facts, joint):
    age, disabled = _adult("filer", facts, v)
    if joint:
        age_b, disabled_b = _adult("spouse", facts, v)
    else:
        for key in ("spouse_birth", "spouse_disability", "filer_share"):
            if key in facts:
                _refuse(key)
        age_b = disabled_b = 0

    def part(key, field):
        total = _amount(field, v[field])
        amount = _amount(key, facts.get(key) if total else facts.get(key, 0))
        if amount > total:
            _refuse(key)
        return amount

    treasury = part("treasury", "taxable_interest")
    muni = part("other_muni", "tax_exempt_interest")
    if (v["pensions"] or v["ira_distributions"]) and facts.get(
        "private_retirement"
    ) is not True:
        _refuse("private_retirement")
    amounts = {
        key: _amount(key, v[key] if v[key] is not None else 0)
        for key in (
            "ordinary_dividends",
            "long_term_capital_gains",
            "taxable_ira_distributions",
            "taxable_pensions",
        )
    }
    amounts["bank_interest"] = Decimal(str(v["taxable_interest"])) - treasury
    amounts["other_muni"] = muni
    wages = _amount("w2_income", v["w2_income"], whole=False)
    shares = facts.get("filer_share", {})
    if type(shares) is not dict or set(shares) - {"w2_income", *amounts}:
        _refuse("filer_share")

    def split(key, total):
        if not joint:
            return total
        if total and key not in shares:
            _refuse("filer_share." + key)
        a = _amount("filer_share." + key, shares.get(key, 0), whole=key != "w2_income")
        if a > total:
            _refuse("filer_share." + key)
        return a

    first = split("w2_income", wages)
    unearned = sum(split(k, x) for k, x in amounts.items())
    return dict(
        AgeA=age,
        AgeB=age_b,
        DisabledA=disabled,
        DisabledB=disabled_b,
        WagesA=first,
        WagesB=wages - first,
        IncomeA=unearned,
        IncomeB=sum(amounts.values()) - unearned,
        Treasury=treasury,
        OtherMuni=muni,
    )


def _deduction(v, facts):
    choice = v["standard_or_itemized"]
    if choice not in ("Itemized", "Standard"):
        _refuse("standard_or_itemized")
    if v["filing_status"] == STATUS["M"]:
        spouse = facts.get("spouse_itemizes")
        if type(spouse) is not bool or (spouse and choice != "Itemized"):
            _refuse("spouse_itemizes")
    elif "spouse_itemizes" in facts:
        _refuse("spouse_itemizes")
    if choice == "Standard":
        if (
            v["federal_itemized"] is not None
            or v["state_and_local_taxes"]
            or "itemizer_claim" in facts
        ):
            _refuse("standard_or_itemized")
        return 0
    if v["federal_itemized"] is None:
        _refuse("federal_itemized")
    if facts.get("ga_or_sales_only") is not True:
        _refuse("ga_or_sales_only")
    claim = _amount("itemizer_claim", facts.get("itemizer_claim"))
    if claim > (600 if v["filing_status"] == STATUS["J"] else 300):
        _refuse("itemizer_claim")
    return claim


def evaluate_georgia(federal, facts):
    """Calculate lines through overpayment for an ordinary full-year resident."""
    for data, allowed in ((federal, FEDERAL), (facts, FACTS)):
        unknown = set(data) - allowed
        if unknown:
            _refuse(sorted(unknown)[0])
    if federal.get("year") != 2026:
        _refuse("year")
    if federal.get("filing_status") not in STATUS.values():
        _refuse("filing_status")
    if facts.get("ordinary_resident") is not True:
        _refuse("ordinary_resident")
    v, _, prepared, _, _ = _checked_projection(**federal)
    joint = v["filing_status"] == STATUS["J"]
    fields = _owners(v, facts, joint)
    claim = facts.get("low_credit")
    if type(claim) is not bool:
        _refuse("low_credit")
    children = facts.get("children")
    if type(children) is not int or not 0 <= children <= v["num_dependents"]:
        _refuse("children")
    if claim and v["filing_status"] == STATUS["M"]:
        limit = _amount("joint_limit", facts.get("joint_limit"))
    elif "joint_limit" in facts:
        _refuse("joint_limit")
    else:
        limit = 0
    fields.update(
        Dependents=v["num_dependents"],
        Children=children,
        LowClaim=int(claim),
        JointLimit=limit,
        Itemizer=_deduction(v, facts),
        Withheld=_amount("withheld", facts.get("withheld", 0)),
        Estimated=_amount("estimated", facts.get("estimated", 0)),
    )
    loaded = _year()
    names = loaded.coverage["input_nodes"]
    inputs = {names["ga_500_" + k]: float(x) for k, x in fields.items()}
    assert set(inputs) == {n for k, n in names.items() if k.startswith("ga_500_")}
    assert all(prepared.node_inputs[n] == 0 for n in inputs)
    lines = _evaluate_prepared(
        loaded,
        replace(prepared, node_inputs=prepared.node_inputs | inputs),
        additional_outputs=LINES,
    )
    return {k: lines[k] for k in LINES}

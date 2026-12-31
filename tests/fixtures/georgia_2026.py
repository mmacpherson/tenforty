"""Private resident Georgia Form 500 with explicit Schedule 1 ownership."""

from dataclasses import replace
from datetime import date
from decimal import Decimal
from typing import NoReturn

from tenforty.federal.projection import _checked_projection, _year
from tests.development_runner import (
    DevelopmentRefusalError,
    _evaluate_prepared,
    _parse_amount,
)
from tests.fixtures.ordinary_lines_2026 import STATUS

FEDERAL = set(
    """year filing_status num_dependents num_ctc_dependents num_eitc_children
eitc_eligible filer_65_or_older spouse_65_or_older filer_blind spouse_blind
w2_income self_employment_income rental_income ordinary_dividends taxable_interest tax_exempt_interest long_term_capital_gains
ira_distributions taxable_ira_distributions pensions taxable_pensions
social_security_benefits lived_with_spouse standard_or_itemized
federal_itemized state_and_local_taxes""".split()
)
FACTS = set(
    """age_reading credit_reading rounding filer_age_band spouse_age_band ordinary_resident filer_birth spouse_birth filer_disability spouse_disability
treasury other_muni private_retirement filer_share low_credit children joint_limit qualifying_under_six disability_reading
spouse_itemizes ga_or_sales_only withheld estimated""".split()
)
LINES = {
    k: f"ga_500_{k}_amount"
    for k in "L8 L9 L10 L11 L12a L12b L12c L13 L14 L15c L16 L17a L17b L17c L19 L20 L22 L23 L28 L29 L30".split()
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


def _adult(owner, facts, values, income, *, earned_only, assumptions):
    key = owner + "_birth"
    birth = facts.get(key)
    band = owner + "_age_band"
    ages = {"under62": 0, "62-64": 62, "65+": 65}
    if birth is None:
        if not income and not facts.get("low_credit"):
            return 0, 0
        if key in facts:
            _refuse(key)
        if band in facts:
            if facts[band] not in ages:
                _refuse(band)
            age = ages[facts[band]]
            if (age == 65) != values[owner + "_65_or_older"]:
                _refuse(band)
        elif values[owner + "_65_or_older"]:
            age = 65
        elif earned_only:
            age = 0
        else:
            _refuse(key)
    else:
        if band in facts:
            _refuse(band)
        if type(birth) is not date or birth > date(2026, 12, 31):
            _refuse(key)
        flag = owner + "_65_or_older"
        if values[flag] != (birth <= date(1962, 1, 1)):
            _refuse(flag)
        age = 2026 - birth.year
        if facts.get("age_reading", "AGE_DAYBEFORE") == "AGE_DAYBEFORE" and (
            birth.month,
            birth.day,
        ) == (
            1,
            1,
        ):
            age += 1
    if age >= 62 or not income:
        return age, 0
    disability = owner + "_disability"
    onset = facts.get(disability)
    if (
        earned_only
        and ((band not in facts and birth is None) or disability not in facts)
        and not onset
    ):
        assumptions.append("ga.retirement." + owner + "_earned")
    if earned_only and disability not in facts:
        return age, 0
    if type(onset) is bool:
        return age, int(onset)
    if (
        type(onset) is not date
        or birth is None
        or not birth <= onset <= date(2026, 1, 1)
    ):
        _refuse(disability)
    return age, 1


def _owners(v, facts, joint):
    if not joint:
        for key in (
            "spouse_birth",
            "spouse_age_band",
            "spouse_disability",
            "filer_share",
        ):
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
            "rental_income",
            "ordinary_dividends",
            "long_term_capital_gains",
            "taxable_ira_distributions",
            "taxable_pensions",
        )
    }
    amounts["bank_interest"] = Decimal(str(v["taxable_interest"])) - treasury
    amounts["other_muni"] = muni
    wages = _amount("w2_income", v["w2_income"], whole=False)
    profit = _amount("self_employment_income", v["self_employment_income"])
    if joint and profit:
        _refuse("self_employment_income")
    wages += profit
    shares = facts.get("filer_share", {})
    if type(shares) is not dict or set(shares) - {"w2_income", *amounts}:
        _refuse("filer_share")

    assumptions = []
    missing = []

    def split(key, total):
        if not joint:
            return total
        if total and key not in shares:
            missing.append(key)
        a = _amount("filer_share." + key, shares.get(key, 0), whole=key != "w2_income")
        if a > total:
            _refuse("filer_share." + key)
        return a

    first = split("w2_income", wages)
    unearned = sum(split(k, x) for k, x in amounts.items())
    second = sum(amounts.values()) - unearned
    uncertain_pay = "w2_income" in missing
    uncertain_other = any(k in amounts for k in missing)

    def adult(owner, pay, investments):
        if uncertain_pay:
            pay = wages
        if uncertain_other:
            investments = sum(amounts.values())
        return _adult(
            owner,
            facts,
            v,
            pay + investments,
            earned_only=not investments,
            assumptions=assumptions,
        )

    age, disabled = adult("filer", first, unearned)
    if joint:
        age_b, disabled_b = adult("spouse", wages - first, second)

    def cap(age, disabled):
        return 65000 if age >= 65 else 35000 if age >= 62 or disabled else 0

    limits = (cap(age, disabled), cap(age_b, disabled_b))
    if missing and (disabled or disabled_b) and wages:
        if uncertain_pay:
            _refuse("filer_share.w2_income")
        if (
            facts.get("disability_reading") == "DIS_WAGES_NOT_EXCLUDED"
            and uncertain_other
        ):
            _refuse("filer_share." + next(k for k in missing if k in amounts))
    if missing and max(limits):
        if uncertain_pay and (
            not min(limits)
            or wages > 5000
            or wages + sum(amounts.values()) > min(limits)
        ):
            _refuse("filer_share.w2_income")
        if uncertain_other and sum(amounts.values()) + min(wages, 5000) > min(limits):
            _refuse("filer_share." + next(k for k in missing if k in amounts))
    return (
        assumptions,
        missing,
        dict(
            AgeA=age,
            AgeB=age_b,
            DisabledA=disabled,
            DisabledB=disabled_b,
            WagesA=first,
            WagesB=wages - first,
            IncomeA=unearned,
            IncomeB=second,
            Treasury=treasury,
            OtherMuni=muni,
        ),
    )


def _deduction(v, facts):
    choice = v["standard_or_itemized"]
    if choice not in ("Itemized", "Standard"):
        _refuse("standard_or_itemized")
    if v["filing_status"] == STATUS["M"]:
        spouse = facts.get("spouse_itemizes")
        if (choice == "Standard" and spouse is not False) or (
            "spouse_itemizes" in facts and type(spouse) is not bool
        ):
            _refuse("spouse_itemizes")
    elif "spouse_itemizes" in facts:
        _refuse("spouse_itemizes")
    if choice == "Standard":
        if v["federal_itemized"] is not None or v["state_and_local_taxes"]:
            _refuse("standard_or_itemized")
        return 0
    if v["federal_itemized"] is None:
        _refuse("federal_itemized")
    if facts.get("ga_or_sales_only") is not True:
        _refuse("ga_or_sales_only")
    return (
        600
        if v["filing_status"] == STATUS["J"]
        and facts.get("credit_reading") != "CREDIT_PER_RETURN"
        else 300
    )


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
    for key, choices in {
        "disability_reading": ("DIS_WAGES_EXCLUDED", "DIS_WAGES_NOT_EXCLUDED"),
        "age_reading": ("AGE_ANNIVERSARY", "AGE_DAYBEFORE"),
        "credit_reading": ("CREDIT_PER_SPOUSE", "CREDIT_PER_RETURN"),
        "rounding": ("HALF_UP", "HALF_DOWN"),
    }.items():
        if key in facts and facts[key] not in choices:
            _refuse(key)
    assumptions, missing, fields = _owners(v, facts, joint)
    disability_reading = facts.get("disability_reading", "DIS_WAGES_EXCLUDED")
    affected = [k for k in ("A", "B") if fields["Disabled" + k] and fields["Wages" + k]]
    if disability_reading == "DIS_WAGES_NOT_EXCLUDED":
        for k in affected:
            fields["Disabled" + k] = 0
    young = facts.get("qualifying_under_six", 0)
    if type(young) is not int or not 0 <= young <= v["num_dependents"]:
        _refuse("qualifying_under_six")
    claim = facts.get("low_credit", False)
    if type(claim) is not bool:
        _refuse("low_credit")
    children = facts.get("children", 0 if not claim else None)
    if type(children) is not int or not 0 <= children <= v["num_dependents"]:
        _refuse("children")
    if claim and v["filing_status"] == STATUS["M"]:
        limit = _amount("joint_limit", facts.get("joint_limit", 0))
    elif "joint_limit" in facts:
        _refuse("joint_limit")
    else:
        limit = 0
    fields.update(
        Dependents=v["num_dependents"],
        Children=children,
        UnderSix=young,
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
    outputs = LINES.copy()
    if facts.get("rounding") == "HALF_DOWN":
        for line in ("L16", "L19", "L20", "L22", "L23", "L29", "L30"):
            outputs[line] = f"ga_500_{line}HalfDown_amount"
    lines = _evaluate_prepared(
        loaded,
        replace(prepared, node_inputs=prepared.node_inputs | inputs),
        additional_outputs=outputs,
    )
    if (
        claim
        and v["filing_status"] == STATUS["M"]
        and "joint_limit" not in facts
        and lines["L17b"]
        and lines["L16"] > lines["L19"]
    ):
        _refuse("joint_limit")
    if v["num_dependents"] and lines["L23"] and "qualifying_under_six" not in facts:
        _refuse("qualifying_under_six")
    readings = assumptions if lines["L23"] > 0 else []
    if affected:
        readings.append(disability_reading)
    if lines["L8"] < 20000 and lines["L23"] > 0 and "low_credit" not in facts:
        readings.append("ga.low_income_credit.not_claimed")
    if any(
        birth and (birth.month, birth.day) == (1, 1)
        for birth in (facts.get("filer_birth"), facts.get("spouse_birth"))
    ):
        readings.append(facts.get("age_reading", "AGE_DAYBEFORE"))
    if fields["Itemizer"] and lines["L16"] > 0:
        readings.append("ga.itemizer_credit_claimed_in_full")
        if joint:
            readings.append(facts.get("credit_reading", "CREDIT_PER_SPOUSE"))
    if int(lines["L15c"]) > 0 and int(lines["L15c"]) * 499 % 10000 == 5000:
        readings.append(facts.get("rounding", "HALF_UP"))
    # If only the household exclusion is invariant, do not expose a made-up split.
    omit = {"EarnedA", "EarnedB", "RetirementA", "RetirementB"} if missing else set()
    return {k: lines[k] for k in LINES if k not in omit} | {"readings": tuple(readings)}

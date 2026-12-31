"""Independent return-line comparisons for the private scalar projection."""

from bisect import bisect_left
from fractions import Fraction
from math import isfinite

from tenforty import evaluate_return
from tenforty.models import Assumption

# Rev. Proc. 2025-32 sec. 4.01, Tables 1-4. The published upper endpoint
# belongs to its row. See projection-results-2026.md for the derivation.
_JOINT = (24800, 100800, 211400, 403550, 512450, 768700)
_THRESHOLDS = {
    "Single": (12400, 50400, 105700, 201775, 256225, 640600),
    "Married/Sep": (12400, 50400, 105700, 201775, 256225, 384350),
    "Head_of_House": (17700, 67450, 105700, 201750, 256200, 640600),
    "Married/Joint": _JOINT,
    "Widow(er)": _JOINT,
}
_RATES = (10, 12, 22, 24, 32, 35, 37)
STATE_DEFAULTS = {
    "state_adjusted_gross_income": 0,
    "state_taxable_income": 0,
    "state_total_tax": 0,
    "state_tax_bracket": None,
    "state_effective_tax_rate": None,
}
RETURN_LINES = {
    "total_tax": "24a",
    "federal_total_tax": "24a",
    "federal_adjusted_gross_income": "11a",
    "federal_taxable_income": "15",
    "federal_income_tax": "22",
    "federal_qbi_deduction": "13b",
    "federal_child_tax_credit": "19",
}
TAX_LINES = {
    "federal_niit": ("s2_6", "sch2_6", "f8960_17", "8960_17"),
    "federal_amt": ("s2_2", "sch2_2", "f6251_11", "6251_11"),
    "federal_se_tax": ("s2_4", "sch2_4"),
}
MEDICARE = (
    ("s2_17b", "sch2_17b", "f8959_12", "8959_12", "f8959_7", "8959_7"),
    ("s2_11", "sch2_11", "f8959_18", "8959_18"),
)


def _read(cells, keys):
    for key in keys:
        for prefix in ("", "prov_"):
            value = cells.get(prefix + key)
            if value:
                return Fraction(value.removeprefix("PROV_").removesuffix("~"))
    return None


def form_cell(cells, line):
    """Prefer primary columns. Never substitute a conflicting reading."""
    return _read(cells, ("f1040_" + line, "1040_" + line, "l" + line))


def normalize(row):
    """Unify line-number spellings without folding alternative source prefixes."""
    cells = {}
    for key, value in row.items():
        name = key.lower()
        form, sep, line = name.rpartition("_l")
        if sep and line[:1].isdigit() and form not in ("prov", "stat"):
            name = form + "_" + line
        cells[name] = value
    return cells


def _amounts(cells, inputs):
    status = inputs["filing_status"]
    for field, line in RETURN_LINES.items():
        if (amount := form_cell(cells, line)) is not None:
            yield field, amount
    for field, names in TAX_LINES.items():
        if (amount := _read(cells, names)) is not None:
            yield field, amount
    wage, business = (_read(cells, names) for names in MEDICARE)
    if business is None and not any(
        inputs.get(k)
        for k in (
            "self_employment_income",
            "filer_self_employment_income",
            "spouse_self_employment_income",
        )
    ):
        business = 0
    if wage is not None and business is not None:
        yield "federal_additional_medicare_tax", wage + business
    taxable = form_cell(cells, "15")
    if taxable is not None:
        yield "federal_tax_bracket", _RATES[bisect_left(_THRESHOLDS[status], taxable)]
        yield (
            "federal_effective_tax_rate",
            100 * form_cell(cells, "24a") / taxable if taxable > 0 else None,
        )


def check_outputs(result, cells, inputs):
    """Return comparison names so the replay can count actually populated cells."""
    compared = set()
    for field, amount in _amounts(cells, inputs):
        actual = getattr(result, field)
        if amount is None:
            assert actual is None, field
        elif (
            actual is None or not isfinite(actual) or abs(actual - float(amount)) > 1e-8
        ):
            raise AssertionError((field, actual, amount))
        compared.add(field)
    if (bracket := cells.get("ordinary_marginal_bracket", "")).endswith("%"):
        assert result.federal_tax_bracket == int(bracket[:-1])
    for field, default in STATE_DEFAULTS.items():
        assert getattr(result, field) == default, field
    records = result.assumptions
    ids = [a.id for a in records]
    assert ids == sorted(set(ids))
    assert all(
        a.state is None and Assumption.from_json(a.to_json()) == a for a in records
    )
    missing = {a.id for a in records if a.value == "undetermined"}
    absent = result.federal_earned_income_credit is None
    requested = inputs.get("eitc_eligible") is not None
    # Exercise the public claim for each possible count, including zero.
    if absent and not requested and not inputs.get("filer_claimable_as_dependent"):
        claim = dict(inputs, eitc_eligible=True)
        separate = inputs.get("filing_status") == "Married/Sep"
        if separate:
            claim["apart_last_six_months"] = True
        stated = claim.pop("num_eitc_children", None)
        counts = (
            (stated,)
            if stated is not None
            else range(int(separate), min(inputs.get("num_dependents", 0), 3) + 1)
        )
        requested = any(
            evaluate_return(**claim, num_eitc_children=n).federal_earned_income_credit
            for n in counts
        )
    assert sum(
        key.startswith("federal.form_1040.line_27a.")
        or key == "federal.schedule_eic.separate_parent"
        for key in missing
    ) == int(requested and absent)
    assert all(key.startswith("federal.") for key in ids)
    assert ("federal.form_1040.line_15.effective_rate" in missing) == (
        result.federal_effective_tax_rate is None
    )
    return compared

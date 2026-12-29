"""Trace outstanding IRS checks for an admitted 2026 point and its right-hand rates."""

from tenforty.models import Assumption

# Editions used by the independent derivations. The live manifest controls
# which checks are still outstanding and supplies the final IRS links.
_FORM = "Form 1040 instructions (November 24, 2026)"
_AMT = "Form 6251 instructions (November 19, 2026)"
_NIIT = "Form 8960 instructions (December 14, 2026)"
_CHILD = "Schedule 8812 instructions (August 18, 2026)"
SOURCES = {
    "OrdinaryRoute": (
        _FORM,
        "line 16 method selection and any qualified-dividend and capital-gain worksheet",
    ),
    "SocialSecurityWorksheet": (_FORM, "taxable Social Security benefits on line 6b"),
    "DependentDeduction": (
        _FORM,
        "the standard deduction for a claimable filer on line 12e",
    ),
    "DistributionLines": (
        _FORM,
        "IRA and pension distributions or unemployment income",
    ),
    "EICLookup": (_FORM, "earned income and the lookup procedure for line 27a"),
    "ChildCreditLimit": (_CHILD, "Worksheet A's limit on the nonrefundable credit"),
    "EarnedIncome8812": (_CHILD, "additional child credit earned income on line 18a"),
    "CreditEarnings": (
        "Publication 503 (October 28, 2026)",
        "dependent care earned income",
    ),
    "BusinessDeduction": (
        "Form 8995 (May 1, 2026) and instructions (November 23, 2026)",
        "the simplified qualified business income deduction",
    ),
    "BusinessPhaseIn": (
        "Form 8995-A (May 26, 2026) and instructions (November 23, 2026)",
        "business income above the simplified deduction threshold",
    ),
    "ItemizedWorksheet": (
        "Schedule A (December 9, 2026) and instructions (December 8, 2026)",
        "itemized deductions and comparison with the standard deduction",
    ),
    "ScheduleDWorksheet": (
        "Schedule D instructions (December 2, 2026)",
        "the Schedule D Tax Worksheet for special-rate gains",
    ),
    "BaseAMT": (_AMT, "the alternative minimum tax base and exemption"),
    "PreferentialAMT": (
        _AMT,
        "preferential income in Part III of the alternative minimum tax calculation",
    ),
    "InvestmentNIIT": (
        _NIIT,
        "the net investment income tax threshold, income and exclusions",
    ),
    "GainNIIT": (_NIIT, "the disposition amount included in net investment income"),
}


def _base_amt(values, exact, directions):
    # Record a draft check when changing the instructions could affect the
    # result, even if line 11 ends at zero. The final form supplies the
    # unreduced exemption and ordinary rates without a worksheet.
    full = {"Married/Joint": 140200, "Widow(er)": 140200, "Married/Sep": 70100}.get(
        values["filing_status"], 90100
    )
    return (
        exact.eval("us_form_6251_A5") < full
        or exact.eval("us_schedule_a_Difference") != 0
        or exact.eval("us_schedule_1a_L43_senior") > 0
        or values["incentive_stock_option_gains"] != 0
        or "incentive_stock_option_gains" in directions
        or any(
            exact._planning_rate(["us_form_6251_A5"], seeds) < 0
            for seeds in directions.values()
            if seeds
        )
    )


def _checks(values, estimate, exact, directions):
    """Use the point plus any worksheets entered at a directional boundary."""

    def supplied(*names):
        return any(values[name] or name in directions for name in names)

    def positive(node):
        # A positive planning tangent at zero enters the positive side.
        value = exact.eval(node)
        if value:
            return value > 0
        return any(
            exact._planning_rate([node], seeds) > 0
            for seeds in directions.values()
            if seeds
        )

    yield "OrdinaryRoute"
    if supplied("social_security_benefits"):
        yield "SocialSecurityWorksheet"
    distributions = supplied(
        "ira_distributions", "pensions", "unemployment_compensation"
    )
    if distributions:
        yield "DistributionLines"
    election = values["standard_or_itemized"]
    if values["filer_claimable_as_dependent"] and election != "Itemized":
        yield "DependentDeduction"
    components = values["federal_itemized"]
    if election == "Itemized" or (
        election == "Auto"
        and (
            supplied("state_and_local_taxes", "itemized_deductions")
            or (components and (components.regular_tax or components.amt))
        )
    ):
        yield "ItemizedWorksheet"
    if values["num_dependents"] and exact.eval("us_form_8812_L12_remaining") > 0:
        yield "ChildCreditLimit"
    # The estimate returns line 19 and optionally 27a. Schedule 8812 Part II
    # and Form 2441 belong to the separate household worksheets.
    if estimate.eic and exact.eval("refunds_Investment") <= 12200:
        yield "EICLookup"
    if estimate.business:
        excess = "us_form_8995_A22"
        if not exact.eval(excess):
            yield "BusinessDeduction"
        if positive(excess):
            yield "BusinessPhaseIn"

    capital = supplied("short_term_capital_gains", "long_term_capital_gains")
    # Schedule D flags are discontinuous. Test a newly positive net long
    # gain on the underlying amounts, not the slope of a boolean flag.
    long_gain = (
        positive("us_schedule_d_L16_net") and positive("us_schedule_d_L15_long")
        if capital
        else False
    )
    if long_gain and supplied("collectibles_gain", "unrecaptured_section_1250_gain"):
        yield "ScheduleDWorksheet"
    part_three = (long_gain or supplied("qualified_dividends")) and positive(
        "us_form_6251_A6"
    )
    if part_three or _base_amt(values, exact, directions):
        yield "BaseAMT"
    if part_three:
        yield "PreferentialAMT"

    if (
        capital
        or distributions
        or estimate.business
        or supplied(
            "taxable_interest",
            "ordinary_dividends",
            "qualified_dividends",
            "rental_income",
        )
    ) and positive("us_form_8960_L15_excess"):
        yield "InvestmentNIIT"
        if capital and (
            exact.eval("us_schedule_d_Allowed") or positive("us_schedule_d_L16_net")
        ):
            yield "GainNIIT"


def records(catalog, values, estimate, exact, directions):
    """Return one record per applicable check still in the packaged catalog."""
    # Separate directions cannot jointly open a worksheet. For instance,
    # crossing the NIIT threshold and introducing gains may take two moves.
    selected = set(_checks(values, estimate, exact, {}))
    for name, seeds in directions.items():
        if seeds:
            selected.update(_checks(values, estimate, exact, {name: seeds}))
    for item in catalog:
        key = item["id"]
        if key in selected:
            edition, subject = SOURCES[key]
            yield Assumption(
                id=f"federal.provisional.{key}",
                state=None,
                input_path=None,
                value=key,
                text=f"The estimate relies on draft IRS {edition} for {subject}. "
                f"This part remains provisional until verified against the final 2026 edition ({item['source']}).",
            )

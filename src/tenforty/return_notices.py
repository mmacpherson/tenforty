"""Return-specific disclosures for the graph estimates."""

from collections.abc import Iterable, Iterator, Mapping
from functools import cached_property
from math import ceil

from .models import Assumption, OTSState, TaxReturnInput, qbi_threshold


class _Worksheets:
    """Share one lazily populated evaluator for this return's materiality checks."""

    def __init__(self, tax_input: TaxReturnInput):
        self.tax_input = tax_input

    @cached_property
    def evaluator(self):
        from .backends.graph import _input_runtime

        # Federal notice screens do not consume state facts. A second lowering
        # can repeat side effects of state input preparation.
        federal = self.tax_input.model_copy(update={"state": OTSState.NONE})
        federal._state_facts = {}
        return _input_runtime(federal)[0]


def _federal(
    name: str, text: str, path: str | None = None, value: str = "estimate"
) -> Assumption:
    return Assumption(
        id=f"federal.{name}", state=None, input_path=path, value=value, text=text
    )


DIVIDEND_TOTAL = _federal(
    "form_1040.line_3b.includes_qualified",
    "Ordinary dividends include qualified dividends. The estimate raised ordinary_dividends to qualified_dividends. Enter the full ordinary amount from Form 1099-DIV box 1a.",
    "ordinary_dividends",
)

OTHER_LOSS = _federal(
    "schedule_1.line_8z.allowed_loss",
    "The other loss reduces income in full. Apply any net operating loss limit before entering schedule_1_income.",
    "schedule_1_income",
)

NO_BOND_ADJUSTMENT = _federal(
    "form_6251.line_2g.no_private_activity_bonds",
    "The estimate assumes none of the tax-exempt interest is from private activity bonds subject to alternative minimum tax.",
)

QUALIFIED_PENSION = _federal(
    "form_8960.line_3.qualified_pension",
    "Pension payments are treated as qualified plan distributions. A taxable nonqualified annuity could increase net investment income tax.",
)


def wage_limit_notice(omitted: list[str]) -> Assumption:
    """Name the missing business inputs when their zero defaults bind."""
    return _federal(
        "form_8995a.wages_or_property_omitted",
        f"The business deduction uses zero for {' and '.join(omitted)}. Supply qualifying W-2 wages paid by the business and the unadjusted basis of qualified property if applicable.",
        omitted[0],
    )


REFUNDABLE_CHILD = _federal(
    "form_1040.line_28.refundable_credit_excluded",
    "Part of the child tax credit may be refundable. Federal total tax excludes the additional child tax credit on Form 1040 line 28. Check Schedule 8812 before estimating a refund.",
)


def gross_rate_notices(axes: Iterable[str]) -> Iterator[Assumption]:
    """Explain why moving gross alone leaves the taxable part fixed."""
    axes = set(axes)
    for gross in ("ira_distributions", "pensions"):
        if gross in axes:
            yield _federal(
                f"rates.{gross}.gross_only",
                f"The rate on {gross} moves only the gross amount. With the taxable amount fixed the federal tax change is zero. Use taxable_{gross} for an increase in taxable income.",
                f"taxable_{gross}",
            )


def household_notices(
    year: int, status: str, values: Mapping, credit: float | None
) -> Iterator[Assumption]:
    """Describe the status and January 1 rules shared by all three years."""
    if values["num_dependents"] and (
        values["w2_income"] > 0
        or any(
            (values.get(k) or 0) > 0
            for k in (
                "self_employment_income",
                "filer_self_employment_income",
                "spouse_self_employment_income",
            )
        )
    ):
        yield _federal(
            "form_2441.care_credit_excluded",
            "This estimate excludes the child and dependent care credit. If you paid for care so you could work or look for work, check Form 2441.",
        )
    if values["rental_income"] > 0:
        yield _federal(
            "qbi.rental_profit_excluded",
            "The qualified business income deduction excludes rental profit. If the rental qualifies as a trade or business, tax may be too high.",
            "rental_income",
        )
    if values["schedule_1_income"] > 0:
        yield _federal(
            "schedule_1.line_8z.no_passthrough_deduction",
            "If schedule_1_income includes S corporation or partnership income from Schedule K-1, no input applies the qualified business income deduction to it. Tax may be too high.",
            "schedule_1_income",
        )
    if not values["num_dependents"]:
        if status == "Head_of_House":
            yield _federal(
                "form_1040.filing_status.head_of_household",
                "Head of household rates assume a qualifying person and payment of more than half the cost of keeping up the home, even though no dependent is claimed.",
                "filing_status",
            )
        if status == "Widow(er)":
            yield _federal(
                "form_1040.filing_status.surviving_spouse",
                "Joint rates assume you meet the qualifying surviving spouse rules, including a qualifying child who meets an exception to the dependent claim.",
                "filing_status",
            )
    if (
        credit
        and credit > 0
        and values["num_eitc_children"] == 0
        and values["filer_65_or_older"]
        and (status != "Married/Joint" or values["spouse_65_or_older"])
    ):
        who = "at least one spouse" if status == "Married/Joint" else "the filer"
        date = f"January 1, {year - 64}"
        yield _federal(
            "schedule_eic.rule_11.january_1_birth",
            f"The childless earned income credit assumes {who} was born on {date}. Anyone born earlier fails the credit's age test. Pass eitc_eligible=False if nobody meets it.",
            "eitc_eligible",
            date,
        )


def _household(
    worksheets: _Worksheets,
    t: TaxReturnInput,
    itemizes: bool | None,
    credit: float | None,
    *,
    graph: bool,
    agi: float,
    child_credit: float,
) -> Iterator[Assumption]:
    status = t.filing_status
    if status == "Married/Sep" and itemizes is False:
        yield _federal(
            "form_1040.line_12e.spouse_not_itemizing",
            "The standard deduction assumes the other spouse does not itemize. If they do, use standard_or_itemized='Itemized' and supply your own deductions.",
            "standard_or_itemized",
        )
    yield from household_notices(t.year.value, status, vars(t), credit)
    # Only the graph exposes the credit worksheets and eligibility inputs.
    if not graph:
        return
    if (
        t.num_dependents
        and t.num_ctc_dependents != 0
        # Schedule 8812 line 14 already used the full credit at this ceiling.
        and child_credit < t.num_dependents * (2200 if t.year.value == 2025 else 2000)
        and worksheets.evaluator.eval("us_form_8812_L27_additional_ctc") > 0
    ):
        yield REFUNDABLE_CHILD
    if (
        credit is None
        and agi < 70_000  # Above every Pub. 596 Rule 1 column in both years.
        and (
            t.num_dependents
            or t.num_eitc_children
            # Pub. 596, Rule 1. Even the joint no-child limit is below
            # $26,000 in both years. Leave exact cutoffs to the worksheet.
            or (
                agi < 26_000
                and t.separate_eic_route is None
                and not t.claimable_as_dependent
            )
        )
        and t.missing_eic_fact
        and (t.separate_eic_route is None or not t.eic_answers_supplied)
    ):
        from .backends.graph import _possible_eic

        n = t.num_eitc_children
        counts = (
            (n,)
            if n is not None
            else range(int(status == "Married/Sep"), min(3, t.num_dependents) + 1)
        )
        if _possible_eic(worksheets.evaluator, t, counts):
            if t.separate_eic_route is not None:
                yield _federal(
                    "schedule_eic.separate_parent",
                    f"The separate filer's earned income credit is undetermined. Supply {t.missing_eic_fact} to continue the eligibility test.",
                    t.missing_eic_fact,
                    "undetermined",
                )
                return
            yield _federal(
                "schedule_eic.undetermined",
                "The earned income credit could be positive. Supply eitc_eligible and num_eitc_children to determine it.",
                t.missing_eic_fact,
                "undetermined",
            )


def _investment(
    worksheets: _Worksheets, t: TaxReturnInput, agi: float, taxable: float
) -> Iterator[Assumption]:
    if t._ordinary_raised:
        yield DIVIDEND_TOTAL
    elif (
        t.ordinary_dividends > 0
        and "qualified_dividends" not in t.model_fields_set
        and taxable > 0
    ):
        yield _federal(
            "form_1040.line_3a.none_qualified",
            "All ordinary dividends are taxed at ordinary rates. Supply qualified_dividends from Form 1099-DIV box 1b if any qualify.",
            "qualified_dividends",
        )
    if t.rental_income < 0:
        yield _federal(
            "schedule_e.line_26.allowed_loss",
            "The full rental loss reduces income. Enter only the loss allowed after basis, at-risk and passive activity limits.",
            "rental_income",
        )
    if t.schedule_1_income < 0:
        yield OTHER_LOSS
    if t.tax_exempt_interest > 0:
        from .backends.graph import _input_runtime

        probe, _ = _input_runtime(t)
        # The graph calls this L2i. On both printed Forms 6251 it is line 2g.
        probe.set("us_form_6251_L2i_private_activity_bond", t.tax_exempt_interest)
        if probe.eval("us_form_6251_L11_amt") > 0:
            yield NO_BOND_ADJUSTMENT
    threshold = {
        "Married/Joint": 250000,
        "Widow(er)": 250000,
        "Married/Sep": 125000,
    }.get(t.filing_status, 200000)
    if agi <= threshold or not (
        t.taxable_pensions or t.rental_income or t.self_employment_income
    ):
        return
    probe = worksheets.evaluator
    investment = probe.eval("us_form_8960_L8_total_investment_income") - probe.eval(
        "us_form_8960_L11_total_deductions"
    )
    excess = probe.eval("us_form_8960_L15_excess_over_threshold")

    def changes_base(delta: float) -> bool:
        return min(excess, max(0, investment + delta)) != min(
            excess, max(0, investment)
        )

    if t.taxable_pensions and changes_base(t.taxable_pensions):
        yield QUALIFIED_PENSION
    if t.self_employment_income > 0 and changes_base(t.self_employment_income):
        yield _federal(
            "form_8960.line_4.active_business",
            "Schedule C income is treated as active business income outside net investment income tax.",
        )
    if changes_base(-t.rental_income):
        yield _federal(
            "schedule_e.line_26.passive_rental",
            "Rental income or loss is treated as passive when figuring net investment income tax.",
        )


def _business(
    worksheets: _Worksheets, t: TaxReturnInput, agi: float, se_tax: float
) -> Iterator[Assumption]:
    if se_tax > 0 and t.w2_income and t.filing_status != "Married/Joint":
        yield _federal(
            "schedule_se.line_8a.capped_wages",
            "Schedule SE uses W-2 box 1 wages up to the Social Security wage base as covered wages. Boxes 3 and 7 may differ.",
            "w2_income",
        )
    if not (
        t.qbi_is_sstb is False
        and t.self_employment_income > 0
        and agi > qbi_threshold(t.year.value, t.filing_status)
    ):
        return
    omitted = [
        key for key in ("qbi_w2_wages", "qbi_ubia") if key not in t.model_fields_set
    ]
    if not omitted:
        return
    probe = worksheets.evaluator
    if probe.eval("us_1040_L15_pre_qbi") <= qbi_threshold(
        t.year.value, t.filing_status
    ):
        return
    maximum = min(
        probe.eval("us_form_8995_L6_qbi_component"),
        probe.eval("us_form_8995_L15_income_limitation"),
    )
    if probe.eval("us_form_8995_L16_qbi_deduction") < maximum:
        yield wage_limit_notice(omitted)


def federal_notices(
    t: TaxReturnInput,
    itemizes: bool | None,
    credit: float | None,
    figures: Mapping[str, float],
    *,
    graph: bool,
) -> Iterator[Assumption]:
    """Explain the assumptions used by the selected federal worksheets."""
    agi = figures["federal_adjusted_gross_income"]
    taxable = figures["federal_taxable_income"]
    worksheets = _Worksheets(t)
    yield from _household(
        worksheets,
        t,
        itemizes,
        credit,
        graph=graph,
        agi=agi,
        child_credit=figures["federal_child_tax_credit"],
    )
    yield from _investment(worksheets, t, agi, taxable)
    yield from _business(worksheets, t, agi, figures["federal_se_tax"])
    if t.year.value == 2025:
        if t.filing_status == "Married/Sep" and (
            t.qualified_tips or t.qualified_overtime
        ):
            yield _federal(
                "schedule_1a.separate_filer",
                "A married person filing separately cannot deduct qualified tips or overtime. Both amounts remain in wages.",
            )
        if t.qualified_tips or t.qualified_overtime or t.vehicle_loan_interest:
            probe = worksheets.evaluator
            if any(
                probe.eval(f"us_schedule_1a_{name}") > 0
                for name in (
                    "L13_qualified_tips_deduction",
                    "L21_qualified_overtime_deduction",
                    "L30_car_loan_interest_deduction",
                )
            ):
                yield _federal(
                    "schedule_1a.line_44.eligible_amounts",
                    "Schedule 1-A treats the amounts used as eligible before dollar limits and income phaseouts. Include only qualifying tips, the qualifying overtime premium and eligible vehicle loan interest.",
                )


def _empire_state_possible(t: TaxReturnInput, agi: float) -> bool:
    """IT-213, assume all dependents could qualify at the highest rate."""
    if not t.num_dependents:
        return False
    threshold = {"Married/Joint": 110_000, "Married/Sep": 55_000}.get(
        t.filing_status, 75_000
    )
    excess = max(0, agi - threshold)
    # 2024 Worksheet A rounds up. In 2025 IT-213 line 6 rounds down.
    reduction = (
        50 * ceil(excess / 1000) if t.year.value == 2024 else 16.5 * (excess // 1000)
    )
    return reduction < 1000 * t.num_dependents


def state_notices(
    state: str, t: TaxReturnInput, credit: float | None, taxable: float, agi: float
) -> Iterator[Assumption]:
    """Disclose material local taxes and credits outside the state total."""

    def notice(name, text):
        return Assumption(
            id=f"{state.lower()}.{name}",
            state=state,
            input_path=None,
            value="not_included",
            text=text,
        )

    year = t.year.value
    earned = (
        t.w2_income > 0
        or t.self_employment_income > 0
        or (t.filer_self_employment_income or 0) > 0
        or (t.spouse_self_employment_income or 0) > 0
    )
    if state == "OH" and (earned or taxable > 0):
        yield notice(
            "local_income_tax",
            "Ohio state tax excludes municipal and school district income taxes. Check the municipalities where you worked and lived and your school district of residence.",
        )
    if state == "PA" and earned:
        yield notice(
            "local_earned_income_tax",
            "Pennsylvania state tax excludes local earned income tax on wages and net profits. Check your work and home addresses.",
        )
    if state == "OR" and year == 2025:
        yield notice(
            "form_or40.line_32.kicker",
            "Oregon state tax excludes the refundable kicker on Form OR-40 line 32. Check your 2024 Oregon tax liability.",
        )
    if state == "NY" and _empire_state_possible(t, agi):
        yield notice(
            "it201.line_63.empire_state_child_credit",
            "New York state tax excludes the refundable Empire State child credit for qualifying children under 17. Check Form IT-213 and IT-201 line 63.",
        )
    if t.filing_status != "Married/Sep" and t.num_dependents:
        if state == "NJ" and taxable <= 80000:
            yield notice(
                "nj1040.line_65.child_tax_credit",
                "New Jersey state tax excludes the refundable child tax credit for dependents age 5 or younger. Check NJ-1040 line 65.",
            )
        if state == "MA":
            yield notice(
                "form_1.line_46.child_and_family_credit",
                "Massachusetts state tax excludes the refundable child and family credit. Check Form 1 line 46 for children under 13, dependents age 65 or older and dependents with disabilities.",
            )
    if state == "IN" or (state == "PA" and year == 2025 and earned):
        if credit is None and t.num_dependents and t.missing_eic_fact:
            from .backends.graph import omitted_state_eic_possible

            if not omitted_state_eic_possible(t, credit):
                return
        elif not credit:
            return
        if state == "IN":
            yield notice(
                "it40.schedule_5.line_6.earned_income_credit",
                "Indiana state tax excludes the refundable earned income credit. Check Schedule IN-EIC and IT-40 Schedule 5 line 6.",
            )
        else:
            yield notice(
                "pa40.working_pennsylvanians_tax_credit",
                "Pennsylvania state tax excludes the Working Pennsylvanians Tax Credit. The department calculates it at 10% of the federal earned income credit when you claim that credit and file both returns.",
            )

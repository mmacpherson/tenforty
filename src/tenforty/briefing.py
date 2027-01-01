"""Shared presentation of return notices, separate from their tax triggers."""

CARE_CREDIT = "This estimate excludes the child and dependent care credit. If you paid for care so you could work or look for work, check Form 2441."

UNSUPPORTED = "No supported way to model this. Do not recode inputs to imitate it."
OUTSIDE = {
    "federal.form_2441.care_credit_excluded": "Check Form 2441 separately.",
    "federal.form_1040.line_28.refundable_credit_excluded": "Check Schedule 8812 separately.",
    "federal.form_1040.line_12f.no_charity": UNSUPPORTED,
    "federal.qbi.rental_profit_excluded": UNSUPPORTED,
    "federal.schedule_1.line_8z.no_passthrough_deduction": UNSUPPORTED,
}
RETIREMENT = "state.retirement_income.not_applied"
NY_PENSION = "No input applies the IT-201 pension exclusions. Leave the pension unchanged. Do not recode inputs to imitate line 26 or 29."


def treasury_warning(state, year):
    """State routes that report taxable interest without the Treasury subtraction."""
    if year == 2023 and state in ("NC", "OH"):
        return "U.S. Treasury interest stays in this state estimate. Check the subtraction separately."
    if year not in (2024, 2025):
        return None
    field = {
        "CA": "income_subtractions",
        "IL": "other_subtractions",
        "MI": "subtractions",
    }.get(state)
    if field:
        return f"U.S. Treasury interest is state exempt. Include it once in {field}. Keep federal taxable_interest unchanged."
    if state in (
        "AZ",
        "IN",
        "MA",
        "ME",
        "MS",
        "NC",
        "NJ",
        "NY",
        "OH",
        "OR",
        "PA",
        "VA",
    ):
        return "U.S. Treasury interest stays in this state estimate. Check the subtraction separately."
    return None


def action(note):
    """Give one step that preserves the household's actual inputs."""
    if note.id.endswith(".us_obligation_interest_taxed") and note.input_path:
        return f"Include qualifying interest once in {note.input_path}. Keep federal taxable_interest unchanged."
    if note.id == RETIREMENT:
        if note.state == "NY":
            return NY_PENSION
        if note.value != "supplied_adjustment":
            field = {
                "OH": "retirement_income",
                "MI": "subtractions",
                "IL": "other_subtractions",
            }.get(note.state)
            if field:
                return f"Check whether to supply state_facts.{note.state}({field}=...)."
        return "Verify the adjustment on the state return separately."
    if note.id == "federal.retirement_distributions.no_additional_tax":
        return "Check Form 5329 separately."
    if note.id in OUTSIDE:
        return OUTSIDE[note.id]
    if note.value == "undetermined" and note.input_path:
        return f"Supply {note.input_path}."
    if note.id.startswith("federal.provisional."):
        return "Recheck against the final IRS edition before filing."
    if note.is_omission:
        return f"Check the {note.state or 'federal'} return separately. Do not recode inputs to imitate this."
    if note.input_path:
        return f"Verify {note.input_path}."
    return f"Verify this treatment on the {note.state or 'federal'} return."


def section(title, entries):
    """Keep each warning intact and next to the action it calls for."""
    lines = [
        f"- {entry.affected_total} [{entry.code}] {entry.message} {entry.how_to_fix}"
        for entry in entries
    ]
    return "\n".join([title, *lines]) if lines else f"{title} — none reported"


# State, first year, wording shared by the checklist and household.
STATE_NOTICES = {
    "local_income_tax": (
        "OH",
        2024,
        "Ohio state tax excludes municipal and school district income taxes. Check the municipalities where you worked and lived and your school district of residence.",
    ),
    "local_earned_income_tax": (
        "PA",
        2024,
        "Pennsylvania state tax excludes local earned income tax on wages and net profits. Check your work and home addresses.",
    ),
    "form_or40.line_32.kicker": (
        "OR",
        2025,
        "Oregon state tax excludes the refundable kicker on Form OR-40 line 32. Check your 2024 Oregon tax liability.",
    ),
    "it201.line_63.empire_state_child_credit": (
        "NY",
        2024,
        "New York state tax excludes the refundable Empire State child credit for qualifying children under 17. Check Form IT-213 and IT-201 line 63.",
    ),
    "nj1040.line_65.child_tax_credit": (
        "NJ",
        2024,
        "New Jersey state tax excludes the refundable child tax credit for dependents age 5 or younger. Check NJ-1040 line 65.",
    ),
    "form_1.line_46.child_and_family_credit": (
        "MA",
        2024,
        "Massachusetts state tax excludes the refundable child and family credit. Check Form 1 line 46 for children under 13, dependents age 65 or older and dependents with disabilities.",
    ),
    "it40.schedule_5.line_6.earned_income_credit": (
        "IN",
        2024,
        "Indiana state tax excludes the refundable earned income credit. Check Schedule IN-EIC and IT-40 Schedule 5 line 6.",
    ),
    "pa40.working_pennsylvanians_tax_credit": (
        "PA",
        2025,
        "Pennsylvania state tax excludes the Working Pennsylvanians Tax Credit. The department calculates it at 10% of the federal earned income credit when you claim that credit and file both returns.",
    ),
}

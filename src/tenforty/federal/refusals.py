"""Translate worksheet conditions at the public federal boundary."""

from contextlib import contextmanager

from tenforty.models import UnsupportedReturnError

from .runtime import DevelopmentRefusalError

# Each entry gives the missing fact or relevant argument and the reason.
# Some guards are active only for more restricted worksheet variants.
REFUSALS = {
    "us_form_6251_A11": (
        "alternative_minimum_tax",
        "Form 6251 shows alternative minimum tax outside this estimate's scope.",
    ),
    "us_form_8959_L12_additional_medicare_wages_rrta": (
        "w2_income",
        "These wages require Additional Medicare Tax on Form 8959 outside this estimate's scope.",
    ),
    "us_form_8889_Invalid": (
        "hsa_coverage",
        "Form 8889 requires a valid health savings account coverage period.",
    ),
    "us_form_8889_Excess": (
        "hsa_contributions",
        "Health savings account contributions exceed the Form 8889 limit.",
    ),
    "us_schedule_1_LowAGI_eic": (
        "eitc_eligible",
        "Income is low enough that earned income credit eligibility must be checked.",
    ),
    "us_form_8812_Mismatch": (
        "child_credit_limit",
        "The supplied Schedule 8812 limit disagrees with the tax available for the child credit.",
    ),
    "us_form_2441_Benefits": (
        "dependent_care_benefits",
        "Dependent care benefits require Form 2441 Part III.",
    ),
    "se_scope_LowSE_earnings": (
        "self_employment_income",
        "Net earnings fall below the supported Schedule SE range for this calculation.",
    ),
    "se_scope_Ceiling": (
        "self_employment_income",
        "Income exceeds the simplified Form 8995 limit.",
    ),
    "us_form_6251_OverBand": (
        "alternative_minimum_tax",
        "Alternative minimum taxable income exceeds the supported Form 6251 rate band for this calculation.",
    ),
    "se_scope_Minimum": (
        "material_participation",
        "The minimum business deduction may depend on material participation in the business.",
    ),
    "se_scope_Mismatch": (
        "qbi_deduction",
        "The supplied business deduction differs from the amount calculated on Form 8995.",
    ),
    "wages_OverNIIT": (
        "w2_income",
        "These wages require a net investment income tax check on Form 8960.",
    ),
    "us_form_8995_Over": (
        "filer_self_employment_income",
        "The businesses reported in filer_self_employment_income and spouse_self_employment_income require Form 8995-A. This estimate supports only one business above the simplified deduction limit.",
    ),
    "us_schedule_a_Over": (
        "standard_or_itemized",
        "Income reaches the section 68 limit on itemized deductions. The 2026 reduction and its effect on alternative minimum tax are unresolved.",
    ),
    "us_form_6251_SeparateAdjustment": (
        "filing_status",
        "For a married person filing separately, Form 6251 line 4 exceeds $640,200. The adjustment above that amount awaits final instructions.",
    ),
    "MaterialParticipation": (
        "material_participation",
        "The $400 minimum business deduction may depend on whether you materially participated in each business. This estimate cannot establish that fact.",
    ),
    "filer_social_security_wages": (
        "filer_social_security_wages",
        "Supply the filer's Social Security wages and tips from W-2 boxes 3 and 7 to calculate Schedule SE separately.",
    ),
    "spouse_social_security_wages": (
        "spouse_social_security_wages",
        "Supply the spouse's Social Security wages and tips from W-2 boxes 3 and 7 to calculate Schedule SE separately.",
    ),
    "RentalNotBusiness461": (
        "rental_income",
        "The loss may require a Form 461 adjustment. Rental income alone does not establish whether the rental is a trade or business.",
    ),
}


def _explain(error):
    field = error.field
    if error.condition:
        return REFUSALS[error.condition]
    if error.stage == "rate" and field == "federal_earned_income_credit":
        return (
            field,
            "The credit must be determined first. Check eitc_eligible, num_eitc_children and the earned portion of schedule_1_income.",
        )
    if error.stage == "rate" and field != "lived_with_spouse":
        return (
            field,
            "A marginal rate for this input or output cannot be determined from the supplied facts.",
        )
    if field == "spouse_claimable_as_dependent":
        return (
            field,
            "Use a boolean. A claimable spouse requires a refund-only filing check this estimate cannot perform.",
        )
    if error.stage in {"admit", "prepare"} or field in {
        "qbi_is_sstb",
        "lived_with_spouse",
    }:
        return field, error.reason
    return "year", "The 2026 federal calculation could not be completed."


@contextmanager
def public_errors(row=None):
    """Preserve the original batch position without exposing evaluator internals."""
    try:
        yield
    except DevelopmentRefusalError as error:
        field, reason = _explain(error)
        details = {"stage": error.stage}
        if field and field not in reason:
            reason = f"{field} — {reason}"
        if row is not None:
            reason = f"Row {row}: {reason}"
            details["row_index"] = row
        raise UnsupportedReturnError(
            reason, code="federal_projection", identifier=field, details=details
        ) from None

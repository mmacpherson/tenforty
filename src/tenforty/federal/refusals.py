"""Translate worksheet conditions at the public federal boundary."""

from contextlib import contextmanager
from typing import NamedTuple

from tenforty.errors import GraphDirectionalError, GraphRuntimeError
from tenforty.models import UnsupportedReturnError

from .runtime import BindingFailure, DevelopmentRefusalError, InvalidValue

MISSING = "federal_missing_fact"
PENDING = "federal_pending_guidance"
OUTSIDE = "federal_out_of_scope"


class Refusal(NamedTuple):
    """A public error category, argument or context, and caller-facing reason."""

    code: str
    identifier: str
    reason: str


# Some guards are active only for more restricted worksheet variants.
REFUSALS = {
    "us_form_6251_A11": Refusal(
        OUTSIDE,
        "alternative_minimum_tax",
        "Form 6251 shows alternative minimum tax outside this estimate's scope.",
    ),
    "us_form_8959_L12_additional_medicare_wages_rrta": Refusal(
        OUTSIDE,
        "w2_income",
        "These wages require Additional Medicare Tax on Form 8959 outside this estimate's scope.",
    ),
    "us_form_8889_Invalid": Refusal(
        OUTSIDE,
        "hsa_coverage",
        "Form 8889 requires a valid health savings account coverage period.",
    ),
    "us_form_8889_Excess": Refusal(
        OUTSIDE,
        "hsa_contributions",
        "Health savings account contributions exceed the Form 8889 limit.",
    ),
    "us_schedule_1_LowAGI_eic": Refusal(
        OUTSIDE,
        "eitc_eligible",
        "This restricted worksheet does not cover income in the earned income credit range.",
    ),
    "us_form_8812_Mismatch": Refusal(
        OUTSIDE,
        "child_credit_limit",
        "The supplied Schedule 8812 limit disagrees with the tax available for the child credit.",
    ),
    "us_form_2441_Benefits": Refusal(
        OUTSIDE,
        "dependent_care_benefits",
        "Dependent care benefits require Form 2441 Part III.",
    ),
    "se_scope_LowSE_earnings": Refusal(
        OUTSIDE,
        "self_employment_income",
        "Net earnings fall below the supported Schedule SE range for this calculation.",
    ),
    "se_scope_Ceiling": Refusal(
        OUTSIDE,
        "self_employment_income",
        "Income exceeds the simplified Form 8995 limit.",
    ),
    "us_form_6251_OverBand": Refusal(
        OUTSIDE,
        "alternative_minimum_tax",
        "Alternative minimum taxable income exceeds the supported Form 6251 rate band for this calculation.",
    ),
    "se_scope_Minimum": Refusal(
        OUTSIDE,
        "material_participation",
        "This restricted Schedule SE worksheet cannot calculate the minimum business deduction.",
    ),
    "se_scope_Mismatch": Refusal(
        OUTSIDE,
        "qbi_deduction",
        "The supplied business deduction differs from the amount calculated on Form 8995.",
    ),
    "wages_OverNIIT": Refusal(
        OUTSIDE,
        "w2_income",
        "These wages require a net investment income tax check on Form 8960.",
    ),
    "us_form_8995_Over": Refusal(
        OUTSIDE,
        "filer_self_employment_income",
        "The businesses reported in filer_self_employment_income and spouse_self_employment_income require Form 8995-A. This estimate supports only one business above the simplified deduction limit.",
    ),
    "us_schedule_a_Over": Refusal(
        PENDING,
        "standard_or_itemized",
        "Income reaches the section 68 limit on itemized deductions. The 2026 reduction and its effect on alternative minimum tax are unresolved. Switching to Standard can overstate tax.",
    ),
    "filer_social_security_wages": Refusal(
        MISSING,
        "filer_social_security_wages",
        "Supply the filer's Social Security wages and tips from W-2 boxes 3 and 7 to calculate Schedule SE separately.",
    ),
    "spouse_social_security_wages": Refusal(
        MISSING,
        "spouse_social_security_wages",
        "Supply the spouse's Social Security wages and tips from W-2 boxes 3 and 7 to calculate Schedule SE separately.",
    ),
    "RentalNotBusiness461": Refusal(
        OUTSIDE,
        "rental_income",
        "This estimate excludes rental losses large enough to require a Form 461 adjustment if the rental is a trade or business.",
    ),
    "qbi_is_sstb": Refusal(
        MISSING,
        "qbi_is_sstb",
        "Specify whether the business is a specified service trade or business for Form 8995-A. Examples include health, law, accounting, consulting, financial services, performing arts and athletics.",
    ),
    "lived_with_spouse": Refusal(
        MISSING,
        "lived_with_spouse",
        "Specify whether you lived with your spouse at any time during the year for Social Security or Schedule R.",
    ),
    "filer_self_employment_income": Refusal(
        MISSING,
        "filer_self_employment_income",
        "Enter the filer's share of Schedule C profit or loss, including zero.",
    ),
    "spouse_self_employment_income": Refusal(
        MISSING,
        "spouse_self_employment_income",
        "Enter the spouse's share of Schedule C profit or loss, including zero.",
    ),
    "pensions": Refusal(
        MISSING, "pensions", "Enter gross pension distributions before exclusions."
    ),
    "ira_distributions": Refusal(
        MISSING, "ira_distributions", "Enter gross IRA distributions before exclusions."
    ),
    "taxable_pensions": Refusal(
        MISSING, "taxable_pensions", "Enter the taxable pension amount, including zero."
    ),
    "taxable_ira_distributions": Refusal(
        MISSING,
        "taxable_ira_distributions",
        "Enter the taxable IRA amount, including zero.",
    ),
    "apart_last_six_months": Refusal(
        MISSING,
        "apart_last_six_months",
        "Specify whether the spouses had different main homes throughout July through December.",
    ),
    "separation_agreement_or_decree": Refusal(
        MISSING,
        "separation_agreement_or_decree",
        "Specify whether there was a qualifying separation agreement, instrument or decree.",
    ),
    "separate_homes_at_year_end": Refusal(
        MISSING,
        "separate_homes_at_year_end",
        "Specify whether the spouses were in separate households at year end.",
    ),
    "eitc_eligible": Refusal(
        MISSING,
        "eitc_eligible",
        "Specify eligibility to request an earned income credit rate.",
    ),
    "num_eitc_children": Refusal(
        MISSING,
        "num_eitc_children",
        "Enter the number of qualifying EIC children, including zero, to request a credit rate.",
    ),
    "unclassified_earnings": Refusal(
        OUTSIDE,
        "schedule_1_income",
        "The earned portion of other income is outside this estimate, so the EIC rate is unavailable.",
    ),
    "qualified_tips": Refusal(
        PENDING,
        "qualified_tips",
        "Separate filing with qualified tips awaits final Schedule 1-A instructions.",
    ),
    "qualified_overtime": Refusal(
        PENDING,
        "qualified_overtime",
        "Separate filing with qualified overtime awaits final Schedule 1-A instructions.",
    ),
    "joint_claim": Refusal(
        OUTSIDE,
        "filer_claimable_as_dependent",
        "A claimable joint filer requires a refund-only filing check outside this estimate.",
    ),
    "spouse_claim": Refusal(
        OUTSIDE,
        "spouse_claimable_as_dependent",
        "A claimable spouse requires a refund-only filing check outside this estimate.",
    ),
    "survivor_claim": Refusal(
        PENDING,
        "filer_claimable_as_dependent",
        "The draft dependent worksheet omits the surviving-spouse amount on line 3. This estimate awaits final instructions.",
    ),
    "claimable_schedule_1_income": Refusal(
        OUTSIDE,
        "schedule_1_income",
        "This estimate excludes claimable filers with other Schedule 1 income.",
    ),
    "claimable_social_security_benefits": Refusal(
        OUTSIDE,
        "social_security_benefits",
        "This estimate excludes claimable filers with Social Security benefits.",
    ),
    "claimable_incentive_stock_option_gains": Refusal(
        OUTSIDE,
        "incentive_stock_option_gains",
        "This estimate excludes claimable filers with incentive stock option gains.",
    ),
    "child_tax": Refusal(
        OUTSIDE,
        "filer_claimable_as_dependent",
        "This estimate excludes claimable filers with unearned income above $2,700 because it cannot assess Form 8615.",
    ),
    "other_loss": Refusal(
        OUTSIDE,
        "schedule_1_income",
        "The business share of other losses for Form 461 is outside this estimate.",
    ),
}


def _explain(error):
    if error.condition:
        return REFUSALS[error.condition]
    if error.stage == "rate" and error.__cause__ is not None:
        raise GraphDirectionalError(
            error.reason,
            code="planning_rate_unavailable",
            stage="directional",
            field=error.field,
        ) from error
    if error.stage == "rate":
        return Refusal(
            OUTSIDE,
            error.field,
            "A marginal rate for this input or output is outside the estimate.",
        )
    if error.stage == "admit" or isinstance(error, InvalidValue):
        invalid = ValueError(error.reason)
        invalid.code = "invalid_input"
        invalid.identifier = error.field
        raise invalid from error
    if error.stage == "prepare" and not isinstance(error, BindingFailure):
        return Refusal(OUTSIDE, error.field, error.reason)
    if isinstance(error.__cause__, GraphRuntimeError):
        raise error.__cause__
    raise GraphRuntimeError(
        "The 2026 federal graph could not be loaded or evaluated.",
        code="federal_graph_failure",
        stage=error.stage,
        field=error.field,
    ) from error


@contextmanager
def public_errors(row=None):
    """Preserve the original batch position without exposing evaluator internals."""
    try:
        yield
    except DevelopmentRefusalError as error:
        code, field, reason = _explain(error)
        details = {"stage": error.stage}
        if field and field not in reason:
            reason = f"{field} — {reason}"
        if row is not None:
            reason = f"Row {row}: {reason}"
            details["row_index"] = row
        raise UnsupportedReturnError(
            reason, code=code, identifier=field, details=details
        ) from None

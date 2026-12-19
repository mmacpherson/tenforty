"""Required state facts for tests whose quantity does not depend on them."""

from tenforty.state_facts import IN, NC, OH, VA, StateFacts


def credit_neutral_facts(state: str | None, filing_status: str) -> StateFacts | None:
    """Facts a graph return requires, for a check the fact cannot affect.

    OH Married/Joint on graph requires the joint filing credit fact. A bracket
    or taxable-income check does not depend on that credit, so these tests pass
    False to state that irrelevant eligibility explicitly.

    VA Married/Joint on graph requires the spouse's VAGI for the Spouse Tax
    Adjustment (Form 760 line 17). These tests pass 0, a one-earner couple,
    whose adjustment is $0: the household W-2 total then belongs to the filer,
    which is also what OTS computes, since it never takes line 17.

    IN on graph requires county_code on every return. These tests pass 0 (the
    filer lived outside Indiana on January 1): no county tax, so
    state_total_tax stays IT-40 line 8, the state tax their checks are about.

    NC Married/Sep on graph requires whether the spouse itemizes. These tests
    pass False, the spouse taking the standard deduction on both returns: the
    filer keeps the N.C. standard deduction, which is also what OTS computes,
    since it has no input for the spouse.
    """
    if state == "OH" and filing_status == "Married/Joint":
        return OH(spouses_both_have_qualifying_income=False)
    if state == "VA" and filing_status == "Married/Joint":
        return VA(spouse_virginia_adjusted_gross_income=0)
    if state == "NC" and filing_status == "Married/Sep":
        return NC(spouse_claims_itemized_deductions=False)
    if state == "IN":
        return IN(county_code=0)
    return None

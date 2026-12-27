"""Map the 2026 retirement evidence input columns to private facts."""

from decimal import Decimal

from tests.fixtures.development_preparation import (
    BusinessPolicy,
    CombinedFacts,
    WageOwners,
)
from tests.fixtures.ordinary_lines_2026 import STATUS


def retirement_request(loaded, row):
    """Build the shared distribution facts and ordinary return inputs."""

    def amount(key):
        return Decimal(row["in_" + key] or 0)

    status = STATUS[row["in_filing_status"]]
    joint = status == "Married/Joint"
    itemized = row["in_deduction_mode"] == "forced itemized"
    preferred = amount("D") or amount("L")
    policy = loaded.coverage[
        ("preferential" if preferred else "ordinary")
        + ("_itemized" if itemized else "_income")
    ]
    flags = dict.fromkeys(policy["confirmations"], True)
    if status == "Married/Sep":
        flags["SpouseNotItemizing"] = True
    retirement = dict.fromkeys(loaded.coverage["retirement"]["confirmations"], True)
    retirement["UntaxedPensionIsCodeCostRecovery"] = not amount("r13b_nonIRC_excluded")
    business = None
    if amount("F"):
        del flags["NoQBIOrCarryovers"]
        active = dict.fromkeys(
            loaded.coverage["business_extension"]["confirmations"], True
        )
        if not joint:
            active["CoveredWagesEqualCappedBox1"] = True
        business = BusinessPolicy(active, False)
    spouse = amount("W_spouse") if joint else None
    deductions = (
        {key: flags.pop(key) for key in policy["deduction_confirmations"]}
        if itemized
        else None
    )
    facts = CombinedFacts(
        WageOwners(amount("W_filer"), spouse, spouse),
        ordinary=flags,
        retirement=retirement,
        gains=dict.fromkeys(policy["gain_confirmations"], True) if preferred else None,
        itemized=deductions,
        business=business,
    )
    args = dict(
        year=2026,
        filing_status=status,
        w2_income=amount("W"),
        filer_65_or_older=amount("age_filer") >= 65,
        spouse_65_or_older=amount("age_spouse") >= 65,
        lived_with_spouse={"yes": False, "no": True, "": None}[
            row["in_mfs_lived_apart_all_year"]
        ],
        eitc_eligible=False,
        standard_or_itemized="Itemized" if itemized else "Standard",
        state_and_local_taxes=amount("T"),
        incentive_stock_option_gains=amount("X"),
        ira_distributions=amount("ira_gross"),
        taxable_ira_distributions=amount("ira_taxable"),
        pensions=amount("pension_gross"),
        taxable_pensions=amount("pension_taxable"),
        unemployment_compensation=amount("unemployment"),
        taxable_interest=amount("I"),
        tax_exempt_interest=amount("E"),
        ordinary_dividends=amount("O"),
        qualified_dividends=amount("D"),
        long_term_capital_gains=amount("L"),
        self_employment_income=amount("F"),
    )
    if joint and business:
        args.update(
            filer_self_employment_income=args.pop("self_employment_income"),
            spouse_self_employment_income=0,
            filer_social_security_wages=min(amount("W_filer"), 184500),
            spouse_social_security_wages=min(spouse, 184500),
        )
    return facts, args

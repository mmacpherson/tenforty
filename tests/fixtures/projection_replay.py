"""Replay federal return fixtures from their scalar inputs alone.

Run python -m tests.fixtures.projection_replay for a pipe-delimited audit.
Each group retains its own evidence.md and independent line values. This
reads only the primary return columns, never alternative readings or 2025
tax amounts. The last column flags 2025 admission on a refusal or a lost EIC figure.
"""

import csv
from decimal import Decimal
from pathlib import Path

from tenforty import FederalItemized, UnsupportedReturnError, evaluate_return
from tenforty import evaluate_return as project_2026
from tenforty.federal.projection import _year
from tests import (
    active_business_2026_test as business,
)
from tests import (
    benefits_2026_test as benefits,
)
from tests import (
    claimable_2026_test as claim,
)
from tests import (
    credit_order_2026_test as order,
)
from tests import (
    family_credits_2026_test as family,
)
from tests import (
    family_distributions_2026_test as distributions,
)
from tests import (
    family_gaps_2026_test as gaps,
)
from tests import (
    gains_2026_test as gains,
)
from tests import independent_counts_2026_test as counts
from tests import (
    investment_eic_2026_test as investment,
)
from tests import (
    itemized_2026_test as itemized,
)
from tests import (
    mixed_business_2026_test as mixed,
)
from tests import (
    ordinary_itemized_2026_test as combined,
)
from tests import (
    ordinary_limits_2026_test as limits,
)
from tests import owner_composition_2026_test as composition
from tests import (
    qbi_property_2026_test as prop,
)
from tests.fixtures.business_lines_2026 import phase_in_request
from tests.fixtures.ordinary_lines_2026 import ordinary_request
from tests.fixtures.projection_outputs import check_outputs, form_cell, normalize
from tests.fixtures.retirement_request_2026 import retirement_request

ADAPTERS = {
    "active-business": business._request,
    "active-business/high": phase_in_request,
    "active-business/mixed": mixed._request,
    "active-business/property": prop._request,
    "active-business/minimum": business._business_request,
    "active-business/owners": business._business_request,
    "benefits": benefits._request,
    "claimable": claim._request,
    "credit-order": order._request,
    "eic-actc/investment": investment._request,
    "family-credits/children": family._request,
    "family-credits/payroll": family._request,
    "family-credits/distributions": distributions._request,
    "family-credits/gaps": gaps._request,
    "gains": gains._request,
    "itemized": itemized._request,
    "ordinary": ordinary_request,
    "ordinary-itemized": combined._request,
    "ordinary-limits": limits._inputs,
    "retirement": retirement_request,
}
STATUSES = dict(
    single="Single",
    joint="Married/Joint",
    mfj="Married/Joint",
    mfs="Married/Sep",
    hoh="Head_of_House",
    qss="Widow(er)",
)
OUTSIDE = {
    "care-households": "care expenses",
    "care-saver-households": "care and saver",
    "hsa-households": "HSA",
    "saver-households": "saver",
    "ordinary-1040": "line controls",
    "form6251": "isolated AMT",
}


def _legacy(group, r):
    def number(k):
        return Decimal(r.get(k) or 0)

    status = STATUSES[r.get("status", "single")]
    v = dict(
        year=2026,
        filing_status=status,
        w2_income=number("box1") or number("wages"),
        taxable_interest=number("taxable_interest"),
    )
    match group:
        case "joint-wages":
            v.update(
                filing_status="Married/Joint",
                w2_income=number("box1a") + number("box1b"),
            )
            if number("box5a") + number("box5b") != v["w2_income"]:
                return v, "box5"
        case "joint-one-business" | "joint-two-business":
            v.update(filing_status="Married/Joint", w2_income=number("box1_combined"))
            for owner, who in (("A", "filer"), ("B", "spouse")):
                v[who + "_self_employment_income"] = number(
                    "profit" if r.get("owner") == owner else "profit_" + owner
                )
                v[who + "_social_security_wages"] = number("box3_" + owner)
            if number("box5_combined") != v["w2_income"]:
                return v, "box5"
        case "se-households" | "se-w2-households":
            v.update(self_employment_income=number("profit"))
            if number("box3") != min(v["w2_income"], 184500):
                return v, "covered wages"
        case "interest-dividends":
            v.update(
                w2_income=number("wages_primary") + number("wages_spouse"),
                taxable_interest=number("interest"),
                ordinary_dividends=number("ordinary_dividends"),
                qualified_dividends=number("qualified_dividends"),
            )
        case "mfs-wages":
            v.update(filing_status="Married/Sep")
        case "qss-wages" | "dependent-households":
            if group == "qss-wages":
                v.update(filing_status="Widow(er)")
            else:
                v.update(w2_income=number("wages_total"))
            ct = int(number("n_qualifying_children"))
            v.update(
                num_ctc_dependents=ct,
                num_dependents=ct + int(number("n_other_dependents")),
            )
        case "eic-actc":
            ct = int(r["child_count"])
            v.update(
                w2_income=number("W"),
                num_dependents=ct,
                num_eitc_children=ct,
                eitc_eligible=r["eic_rules_met"] == "yes",
            )
        case "wages":
            pass
        case _:
            return v, OUTSIDE[group]
    return v, "box5" if "box5" in r and number("box5") != v["w2_income"] else None


def range_inputs(row):
    """Read the public arguments shared by the scope and projection checks."""

    def amount(key):
        return Decimal(row["in_" + key])

    v = dict(
        year=2026,
        filing_status={"S": "Single", "M": "Married/Sep", "J": "Married/Joint"}[
            row["in_status"]
        ],
        standard_or_itemized="Itemized" if row["in_itemize"] == "yes" else "Standard",
        w2_income=amount("wages_total"),
        # The common C household is age 40 with no children. C1 and C2
        # stipulate non-service businesses.
        num_eitc_children=0,
        eitc_eligible=row["in_status"] != "M",
        qbi_is_sstb=False,
        taxable_interest=amount("taxable_interest"),
        ordinary_dividends=amount("nonqualified_dividends"),
        tax_exempt_interest=amount("tax_exempt_interest"),
        long_term_capital_gains=amount("long_term_gain"),
        rental_income=amount("passive_rental_net"),
        incentive_stock_option_gains=amount("iso_adjustment"),
        qualified_overtime=amount("qualified_overtime"),
        vehicle_loan_interest=amount("qualified_vehicle_interest"),
    )
    if mortgage := amount("mortgage_interest"):
        v["federal_itemized"] = FederalItemized(regular_tax=mortgage, amt=mortgage)
    profit = amount("schc_net_profit")
    if row["in_status"] == "J" and profit:
        v.update(
            filer_self_employment_income=profit,
            spouse_self_employment_income=0,
            filer_social_security_wages=Decimal(row["w2_p_box3"]),
            spouse_social_security_wages=Decimal(row["w2_s_box3"]),
        )
    else:
        v["self_employment_income"] = profit
    return v


def _request(group, row):
    if group == "active-business/composition":
        _, args = composition._request(_year(), row)
        if row["in_overtime_reading"].startswith("A:"):
            return args, "alternative reading"
        return composition._scalar(row, args), None
    if group == "family-credits/counts":
        _, args = counts._request(_year(), row)
        return counts._scalar(row, args), None
    adapter = ADAPTERS.get(group) or ADAPTERS.get(group.split("/")[0])
    if not adapter:
        return _legacy(group, row)
    if group == "benefits" and row["status"] == "published_example":
        return dict(
            filing_status={"J": "Married/Joint", "M": "Married/Sep", "S": "Single"}[
                row["in_fs"]
            ]
        ), "worksheet example"
    facts, v = adapter(
        _year(),
        business._owner_columns(row) if group == "active-business/owners" else row,
    )
    if group == "active-business/minimum" and "N" in (
        row["F_material_participation"],
        row["B_material_participation"],
    ):
        return v, "explicit nonparticipation"
    if group == "family-credits/distributions" and row["kind"] == "alternative":
        return v, "alternative reading"
    if group == "credit-order" and any(
        Decimal(row[k] or 0)
        for k in ("care_expenses", "deferral_spouse", "deferral_filer")
    ):
        return v, "care or saver"
    owner = getattr(facts, "owners", facts)
    if owner.primary_box5 + (owner.spouse_box5 or 0) != v["w2_income"]:
        return v, "box5"
    if Decimal(row.get("G") or row.get("given_s2_1a_excess_aptc_repayment") or 0):
        return v, "repayment"
    if Decimal(row.get("in_r13b_nonIRC_excluded") or 0):
        return v, "Schedule R 13b"
    if row.get("in_farm"):
        return v, "farm"
    if (
        "SpouseItemizes"
        in (getattr(facts, "ordinary", None) or getattr(facts, "confirmations", {}))
        and v.get("standard_or_itemized") != "Itemized"
    ):
        return v, "mandatory itemizing"
    policy = getattr(facts, "investment_eic", None)
    if policy:
        if v["filing_status"] == "Married/Sep":
            v.update(
                apart_last_six_months=None
                if policy.shared_last_six_months is None
                else not policy.shared_last_six_months,
                separation_agreement_or_decree=policy.separation_agreement,
                separate_homes_at_year_end=policy.apart_at_year_end,
            )
        # Encode only the nonfinancial eligibility facts in the public flag.
        # Childless investment controls specify January 2 birthdays.
        if v["num_eitc_children"]:
            v["eitc_eligible"] = True
        elif group == "family-credits/gaps":
            assert row["in_status"] == "M"
            v["eitc_eligible"] = False
        elif group == "family-credits/children":
            # The two parent-only controls stipulate age 40.
            assert row["in_parent_dependent"]
            v["eitc_eligible"] = True
        else:
            assert group == "eic-actc/investment"
            v["eitc_eligible"] = any(
                25 <= int(row[k]) < 65 for k in ("age_filer", "age_spouse") if row[k]
            )
    elif group != "credit-order":
        # Many ordinary adapters explicitly turn off EIC for their worksheet
        # rehearsal. That switch alone supplies no demographic information.
        v.pop("eitc_eligible", None)
    return v, None


def _cell(row, line):
    amount = form_cell(normalize(row), line)
    return float(amount) if amount is not None else None


def _check(v, row, compared=None):
    cells = normalize(row)
    expected = form_cell(cells, "24a")
    try:
        result = project_2026(**v)
    except UnsupportedReturnError as exc:
        return exc.identifier
    if expected is None:
        return "no total"
    checked = check_outputs(result, cells, v)
    if row.get("in_eic_disallowance") == "unknown":
        # IRS EITC tables, 2026 maximum AGI across all child counts.
        limit = 70244 if v["filing_status"] == "Married/Joint" else 62974
        assert result.federal_earned_income_credit == (
            0 if form_cell(cells, "11a") >= limit else None
        )
        return "unknown EIC eligibility"
    if (
        v.get("schedule_1_income")
        and v.get("eitc_eligible")
        and v.get("num_eitc_children") is not None
        and v["filing_status"] != "Married/Sep"
    ):
        assert result.federal_earned_income_credit is None
        assert any(
            a.id == "federal.form_1040.line_27a.unclassified_earnings"
            for a in result.assumptions
        )
        return "unclassified earnings"
    credit = _cell(row, "27a")
    if credit is not None:
        assert result.federal_earned_income_credit == credit
    if compared is not None:
        compared.update(checked)
        if credit is not None:
            compared["federal_earned_income_credit"] += 1
    return "reached"


def replay(compared=None):
    """Yield the source, one-based data row, status, outcome and departure flag."""
    root = Path(__file__).parent
    paths = [*root.glob("*2026*/**/cases.csv"), root / "qss-wages-2026/controls.csv"]
    for path in sorted(paths):
        group = path.parent.relative_to(root).as_posix().replace("-2026", "")
        with path.open(encoding="utf-8") as stream:
            for n, row in enumerate(csv.DictReader(stream), 1):
                if group == "remaining-range":
                    v = range_inputs(row)
                    missing = None
                elif group in {"form2441", "form8880", "form8889"}:
                    yield group, n, "worksheet", "component", False
                    continue
                else:
                    v, missing = _request(group, row)
                reason = missing or _check(v, row, compared)
                departure = False
                if not missing and reason not in {
                    "reached",
                    "no total",
                    "unknown EIC eligibility",
                }:
                    try:
                        previous = evaluate_return(
                            **(v | dict(year=2025, backend="graph"))
                        )
                    except (ValueError, TypeError):
                        pass
                    else:
                        departure = (
                            reason != "unclassified earnings"
                            or previous.federal_earned_income_credit is not None
                        )
                yield (
                    group if path.name == "cases.csv" else group + "/controls",
                    n,
                    v["filing_status"],
                    reason,
                    departure,
                )


if __name__ == "__main__":
    for record in replay():
        print(*record, sep="|")

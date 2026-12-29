"""Shared state-parity policy: known-defect signatures and tolerances.

Each signature maps a case (state, year, filing status, wages) to bounded
expected deltas, graph minus OTS, for the state quantities its defect changes.
The parity suite checks the residual after applying those bounds, so a known
defect cannot excuse a divergence with the wrong sign, in the wrong field or
input region, or of an unrelated magnitude.

Every bound is derived from its defect's mechanism and the published constants
that mechanism involves. Backend output never defines a bound: a case carries
only inputs, and the constants below are transcribed from the forms and
instructions they cite.

Tax-table pricing is tolerance policy, not a defect, as in the taxcalc
differential: OTS follows each state's table where its form requires one, and
the graph computes exact rates everywhere (precision contract, tenforty-xew).
Where OTS keeps a table past the point its form drops it, that is a defect
(NY-OTS-TABLE-ABOVE-65K) and has a signature.

Each finding has a strict-xfail burn-in in tests/parity/backend_parity_test.py
that evaluates its witness case with that one signature withdrawn. While the
defect stands the burn-in xfails; once a fix lands it XPASSes and fails the
build, so the fix deletes the signature and its burn-in together.

Cases are W-2-only returns, so federal and state AGI both equal wages.
"""

import math
from collections.abc import Callable
from dataclasses import dataclass
from fractions import Fraction
from typing import Literal

from tests.taxcalc.taxcalc_policy import (
    STANDARD_DEDUCTION,
    ZERO_DELTA,
    DeltaModel,
    DeltaRange,
)

PARITY_TOLERANCE = 1.0

QUANTITIES = ("state_taxable_income", "state_total_tax")

Schedule = tuple[tuple[float, float], ...]
ParitySignature = Callable[[dict], DeltaModel]
Side = Literal["graph", "ots", "representation"]


@dataclass(frozen=True)
class KnownParityDefect:
    """A diagnosed backend divergence, its bounded signature, and a witness.

    ``side`` is one of:

    - "graph": the graph spec departs from the form; ours to fix, tracked by a
      bead.
    - "ots": OTS departs from the form; upstream's, tracked by a staged report
      in docs/upstream-ots-reports.md and a strict-xfail legal-value witness.
    - "representation": neither engine's tax is wrong; the backends report a
      quantity differently (e.g. taxable income floored or not), tracked by the
      bead that owns what the output should mean.

    ``tracking`` is that bead ("tenforty-...") or upstream report number
    ("upstream report N").
    """

    finding_id: str
    side: Side
    tracking: str
    signature: ParitySignature
    witness: dict


def _marginal_rate(schedule: Schedule, income: float) -> float:
    """Rate of the bracket containing income; schedule rows are (floor, rate)."""
    rate = schedule[0][1]
    for floor, bracket_rate in schedule:
        if income >= floor:
            rate = bracket_rate
    return rate


def _bracket_tax(schedule: Schedule, income: float) -> float:
    """Exact bracket sum of a (floor, rate) schedule, before any rounding."""
    tax = 0.0
    for index, (floor, rate) in enumerate(schedule):
        ceiling = schedule[index + 1][0] if index + 1 < len(schedule) else income
        tax += rate * max(0.0, min(income, ceiling) - floor)
    return tax


def _table_half_width(schedule: Schedule, income: float, half_row: float) -> float:
    """Most a midpoint-priced, dollar-rounded table row can differ from exact tax.

    The row's midpoint is at most half a row from the income, and rates rise
    with income, so the rate at income + half a row covers the whole gap.
    """
    return _marginal_rate(schedule, income + half_row) * half_row + 0.5


# --- California Form 540 (2024) ---------------------------------------------
# FTB 2024 California Resident Income Tax Booklet
# (https://www.ftb.ca.gov/forms/2024/2024-540-booklet.pdf; PDF pages): standard
# deduction $5,540 / $11,080 (p.13); "Tax Table - If your taxable income on line
# 19 is $100,000 or less" (p.13); $149 personal exemption credit (Form 540
# line 7); line 32 AGI Limitation Worksheet: thresholds $244,857 / $367,291 /
# $489,719, excess divided by $2,500 ($1,250 MFS) "round it to the next higher
# whole number", times $6 per credit (p.14); rate schedules X, Y, Z (p.75,
# brackets reachable below the Tax Table ceiling).

CA_2024_STANDARD_DEDUCTION = {
    "Single": 5_540.0,
    "Married/Sep": 5_540.0,
    "Married/Joint": 11_080.0,
    "Widow(er)": 11_080.0,
    "Head_of_House": 11_080.0,
}
_CA_2024_SCHEDULE_X = (
    (0.0, 0.01),
    (10_756.0, 0.02),
    (25_499.0, 0.04),
    (40_245.0, 0.06),
    (55_866.0, 0.08),
    (70_606.0, 0.093),
)
_CA_2024_SCHEDULE_Y = (
    (0.0, 0.01),
    (21_512.0, 0.02),
    (50_998.0, 0.04),
    (80_490.0, 0.06),
    (111_732.0, 0.08),
)
_CA_2024_SCHEDULE_Z = (
    (0.0, 0.01),
    (21_527.0, 0.02),
    (51_000.0, 0.04),
    (65_744.0, 0.06),
    (81_364.0, 0.08),
    (96_107.0, 0.093),
)
CA_2024_SCHEDULE = {
    "Single": _CA_2024_SCHEDULE_X,
    "Married/Sep": _CA_2024_SCHEDULE_X,
    "Married/Joint": _CA_2024_SCHEDULE_Y,
    "Widow(er)": _CA_2024_SCHEDULE_Y,
    "Head_of_House": _CA_2024_SCHEDULE_Z,
}
CA_TAX_TABLE_CEILING = 100_000.0
CA_TAX_TABLE_HALF_ROW = 50.0


def _ca_case(case: dict) -> bool:
    return case["state"] == "CA" and case["year"] == 2024


def _ca_taxable_income(case: dict) -> float:
    return max(0.0, case["w2"] - CA_2024_STANDARD_DEDUCTION[case["status"]])


def _ca_table_tolerance(case: dict) -> float:
    """Form 540 line 31: taxable income of $100,000 or less uses the Tax Table.

    OTS quantizes to the nearest $100 row and rounds (``TaxRateFunction``,
    ots_amalgamation.cpp:77998), so it prices at most $50 from taxable income.
    """
    taxable_income = _ca_taxable_income(case)
    if taxable_income >= CA_TAX_TABLE_CEILING:
        return 0.0
    return _table_half_width(
        CA_2024_SCHEDULE[case["status"]], taxable_income, CA_TAX_TABLE_HALF_ROW
    )


def _ca_ots_schedule_at_table_ceiling(case: dict) -> DeltaModel:
    """OTS prices taxable income of exactly $100,000 on the Tax Rate Schedule.

    Line 31 uses the Tax Table at "$100,000 or less", whose last row is $99,951
    to $100,000. OTS takes the table only while ``income < 100000.0``
    (``TaxRateFunction``, ots_amalgamation.cpp:77903 for 2024), so $100,000
    itself is priced exactly instead of at the $99,975 row midpoint; upstream
    report 24.

    Bound: the form's row prices $25 less income at the 9.3% (Single) or 8%
    (joint) marginal rate, each side rounded to the dollar, so graph-OTS is
    minus $25 at that rate, give or take a dollar.
    """
    if not _ca_case(case) or _ca_taxable_income(case) != CA_TAX_TABLE_CEILING:
        return {}
    rate = _marginal_rate(CA_2024_SCHEDULE[case["status"]], CA_TAX_TABLE_CEILING)
    gap = rate * CA_TAX_TABLE_HALF_ROW / 2
    return {"state_total_tax": DeltaRange(-gap - 1.0, -gap + 1.0)}


# --- North Carolina Form D-400 (2024, 2025) ----------------------------------
# NCDOR Form D-401 instructions, 2024
# (https://www.ncdor.gov/2024-d-401-individual-income-tax-instructions/open)
# and 2025 (https://www.ncdor.gov/2025-d-401-individual-income-tax-instructions/open):
# standard deduction chart (p.14 both years), flat rate 4.5% / 4.25% (line 15,
# p.14). Line 14 "If North Carolina taxable income is negative, enter the amount
# on Line 14 and fill in the circle"; line 15 "If North Carolina taxable income
# is zero or less, enter a zero on Line 15" (p.14 both years).

NC_STANDARD_DEDUCTION = {
    "Single": 12_750.0,
    "Married/Sep": 12_750.0,
    "Head_of_House": 19_125.0,
    "Married/Joint": 25_500.0,
    "Widow(er)": 25_500.0,
}
NC_FLAT_RATE = {2024: 0.045, 2025: 0.0425}


def _nc_shortfall(case: dict) -> float:
    if case["state"] != "NC" or case["year"] not in NC_FLAT_RATE:
        return 0.0
    return max(0.0, NC_STANDARD_DEDUCTION[case["status"]] - case["w2"])


def _nc_ots_negative_tax(case: dict) -> DeltaModel:
    """OTS carries negative NC taxable income into a negative line 15 tax.

    D-400 line 15 (2024 web-fill version p.1): "Multiply Line 14 by 4.5%
    (0.0450). If zero or less, enter a zero." D-401 p.14 says the same for both
    years. OTS computes
    ``L[15] = flat_tax_rate * L[14]`` with no floor (ots_amalgamation.cpp:81698
    for 2024, :101295 for 2025), so a negative line 14 yields a negative tax.
    The graph floors taxable income and so taxes it at $0. OTS departs from the
    form; upstream report 6.

    Bound: OTS's tax is the flat rate times its negative taxable income, which
    is below zero by exactly the shortfall of AGI under the standard deduction;
    the graph's is $0. The graph is higher by the flat rate times the shortfall.
    """
    shortfall = _nc_shortfall(case)
    if shortfall == 0.0:
        return {}
    return {"state_total_tax": DeltaRange.exact(NC_FLAT_RATE[case["year"]] * shortfall)}


def _nc_taxable_income_representation(case: dict) -> DeltaModel:
    """Model the graph reporting NC taxable income floored where the form is negative.

    Not a defect of either engine's tax. D-400 line 12b is "Subtract Line 12a
    from Line 8" and line 14 is "the amount from Line 12b" (2024 D-400 web-fill
    version, https://www.ncdor.gov/2024-d-400-web-fill-version/open, p.1), and
    D-401 p.14 says a negative line 14 is entered with its circle filled. OTS
    reports that negative amount (ots_amalgamation.cpp:81694, :101291); the graph
    spec floors its taxable income node at zero
    (tenforty-spec/forms/NCFormD400_2024.hs:44, NCFormD400_2025.hs:44). Which
    the graph should report is a question about our output concept (tenforty-r91.7),
    left unchanged.

    Bound: OTS's taxable income is negative by exactly the shortfall of AGI
    under the standard deduction; the graph's is $0.
    """
    shortfall = _nc_shortfall(case)
    if shortfall == 0.0:
        return {}
    return {"state_taxable_income": DeltaRange.exact(shortfall)}


# --- New York Form IT-201 (2024) ---------------------------------------------
# NYS 2024 IT-201-I (https://www.tax.ny.gov/pdf/2024/inc/it201i_2024.pdf; PDF
# pages): standard deduction $8,000 / $16,050 (p.11); household credit tables
# 1 and 2 and the line 39 rule -- tax table only for line 38 under $65,000
# (p.12); NYS tax rate schedule (p.33); tax computation worksheets (pp.34-39).
# Single and Married/Joint only.

NY_2024_STANDARD_DEDUCTION = {"Single": 8_000.0, "Married/Joint": 16_050.0}
NY_2024_SCHEDULE = {
    "Single": (
        (0.0, 0.04),
        (8_500.0, 0.045),
        (11_700.0, 0.0525),
        (13_900.0, 0.055),
        (80_650.0, 0.06),
        (215_400.0, 0.0685),
        (1_077_550.0, 0.0965),
        (5_000_000.0, 0.103),
        (25_000_000.0, 0.109),
    ),
    "Married/Joint": (
        (0.0, 0.04),
        (17_150.0, 0.045),
        (23_600.0, 0.0525),
        (27_900.0, 0.055),
        (161_550.0, 0.06),
        (323_200.0, 0.0685),
        (2_155_350.0, 0.0965),
        (5_000_000.0, 0.103),
        (25_000_000.0, 0.109),
    ),
}
NY_RECAPTURE_AGI_FLOOR = 107_650.0
NY_TAX_TABLE_CEILING = 65_000.0
NY_TAX_TABLE_HALF_ROW = 25.0
# The published schedule rounds its bracket base amounts to the dollar (e.g.
# $600 against an exact $599.50), so a bound priced on the exact brackets
# allows half a dollar for them.
NY_SCHEDULE_BASE_ROUNDING = 0.5


def _ny_case(case: dict) -> bool:
    return (
        case["state"] == "NY"
        and case["year"] == 2024
        and case["status"] in NY_2024_SCHEDULE
    )


def _ny_taxable_income(case: dict) -> float:
    return max(0.0, case["w2"] - NY_2024_STANDARD_DEDUCTION[case["status"]])


def _ny_table_half_width(case: dict) -> float:
    return (
        _table_half_width(
            NY_2024_SCHEDULE[case["status"]],
            _ny_taxable_income(case),
            NY_TAX_TABLE_HALF_ROW,
        )
        + NY_SCHEDULE_BASE_ROUNDING
    )


def _ny_table_tolerance(case: dict) -> float:
    """IT-201 line 39: line 33 at most $107,650 and line 38 under $65,000.

    There the tax comes from the NYS tax table, $50 rows priced at their
    midpoint and rounded to the dollar; OTS emulates it (``TaxRateLookup``,
    ots_amalgamation.cpp:82459).
    """
    if case["w2"] > NY_RECAPTURE_AGI_FLOOR:
        return 0.0
    if _ny_taxable_income(case) >= NY_TAX_TABLE_CEILING:
        return 0.0
    return _ny_table_half_width(case)


def _ny24_ots_table_above_ceiling(case: dict) -> DeltaModel:
    """OTS keeps the tax table up to $107,650 of AGI; the form stops at $65,000.

    IT-201 line 39 sends taxable income of $65,000 or more to the NYS tax rate
    schedule. OTS calls ``TaxRateLookup`` whenever line 33 is at most $107,650
    (ots_amalgamation.cpp:83375-83376), so taxable income from $65,000 up to
    that AGI still gets $50-row midpoint pricing and whole-dollar rounding. OTS
    departs from the form; upstream report 8.

    Bound: as for the table -- the marginal rate across the $25 half-row, plus
    $0.50 rounding and the schedule's rounded base amounts.
    """
    if not _ny_case(case) or case["w2"] > NY_RECAPTURE_AGI_FLOOR:
        return {}
    if _ny_taxable_income(case) < NY_TAX_TABLE_CEILING:
        return {}
    half_width = _ny_table_half_width(case)
    return {"state_total_tax": DeltaRange(-half_width, half_width)}


# IT-201-I p.12, New York State household credit table 1 (Single): "If your
# federal adjusted gross income ... is over: but not over", each row's credit.
# The same rows are printed in every IT-201-I from 2018 through 2025.
NY_HOUSEHOLD_CREDIT_TABLE_1 = (
    (5_000.0, 75.0),
    (6_000.0, 60.0),
    (7_000.0, 50.0),
    (20_000.0, 45.0),
    (25_000.0, 40.0),
    (28_000.0, 20.0),
)


def ny_single_household_credit(federal_agi: float, ceiling_inclusive: bool) -> float:
    """Table 1 credit; the published rows include their ceiling ("but not over")."""
    for ceiling, credit in NY_HOUSEHOLD_CREDIT_TABLE_1:
        if federal_agi < ceiling or (ceiling_inclusive and federal_agi == ceiling):
            return credit
    return 0.0


def _ny_ots_household_credit_boundary(case: dict) -> DeltaModel:
    """OTS gives federal AGI on a household-credit row ceiling the next row's credit.

    Table 1 rows read "over ... but not over", so federal AGI of exactly
    $20,000 takes the $45 row. OTS tests ``L[19] < 20000.0`` and so gives the
    $40 of the next row (the NY_IT201 ``/* Household credit. */`` block, in
    every release 2018-2025, and the same ``<`` in tables 2 and 3). OTS
    departs from the form; upstream report 28.

    Bound: graph-OTS tax is exactly OTS's credit less the published credit,
    which is negative since the published credit is the larger. Where
    taxable income is positive at a Single ceiling ($20,000, $25,000 and
    $28,000 of wages), line 39 is at least $501, above any table 1 credit, so
    line 44 never floors either credit; below that taxable income is 0 and
    both returns owe nothing. Married/Joint boundaries sit below $32,000.5,
    which the property leaves out for MAP-NY-EXEMPTIONS (tenforty-r91.5).
    """
    if not _ny_case(case) or case["status"] != "Single":
        return {}
    if _ny_taxable_income(case) <= 0.0:
        return {}
    published = ny_single_household_credit(case["w2"], ceiling_inclusive=True)
    ots = ny_single_household_credit(case["w2"], ceiling_inclusive=False)
    if published == ots:
        return {}
    return {"state_total_tax": DeltaRange.exact(ots - published)}


# --- New Jersey Form NJ-1040 (2024, 2025) ------------------------------------
# NJ-1040 instructions 2024
# (https://www.nj.gov/treasury/taxation/pdf/other_forms/tgi-ee/2024/1040i.pdf)
# and 2025 (https://www.nj.gov/treasury/taxation/pdf/current/1040i.pdf), PDF
# pages identical in both: the $1,000 regular exemption (line 6, p.8); Tax Rate
# Schedules A and B (p.65); the Tax Table below $100,000 (line 43, p.33); and
# the filing thresholds (p.5 "Do You Have to File", p.22). A return is
# required only when gross income is MORE than $10,000 (single, married filing
# separately) or $20,000 (joint, head of household, surviving spouse); at or
# below the threshold no tax is due.
#
# The graph now derives regular exemptions and applies the inclusive no-tax
# threshold (b72.11/.24). OTS still taxes income exactly at the threshold
# (NJ-OTS-THRESHOLD-BOUNDARY). Retain that upstream signature and legal witness.

NJ_YEARS = (2024, 2025)
NJ_REGULAR_EXEMPTION = 1_000.0
NJ_REGULAR_EXEMPTIONS = {
    "Single": 1,
    "Married/Sep": 1,
    "Head_of_House": 1,
    "Married/Joint": 2,
    "Widow(er)": 1,
}
_NJ_SCHEDULE_A = (
    (0.0, 0.014),
    (20_000.0, 0.0175),
    (35_000.0, 0.035),
    (40_000.0, 0.05525),
    (75_000.0, 0.0637),
    (500_000.0, 0.0897),
    (1_000_000.0, 0.1075),
)
_NJ_SCHEDULE_B = (
    (0.0, 0.014),
    (20_000.0, 0.0175),
    (50_000.0, 0.0245),
    (70_000.0, 0.035),
    (80_000.0, 0.05525),
    (150_000.0, 0.0637),
    (500_000.0, 0.0897),
    (1_000_000.0, 0.1075),
)
NJ_SCHEDULE = {
    "Single": _NJ_SCHEDULE_A,
    "Married/Sep": _NJ_SCHEDULE_A,
    "Married/Joint": _NJ_SCHEDULE_B,
    "Head_of_House": _NJ_SCHEDULE_B,
    "Widow(er)": _NJ_SCHEDULE_B,
}
NJ_FILING_THRESHOLD = {
    "Single": 10_000.0,
    "Married/Sep": 10_000.0,
    "Married/Joint": 20_000.0,
    "Head_of_House": 20_000.0,
    "Widow(er)": 20_000.0,
}
NJ_TAX_TABLE_CEILING = 100_000.0
NJ_TAX_TABLE_HALF_ROW = 25.0


def _nj_case(case: dict) -> bool:
    return case["state"] == "NJ" and case["year"] in NJ_YEARS


def _nj_exemption(case: dict) -> float:
    return NJ_REGULAR_EXEMPTION * NJ_REGULAR_EXEMPTIONS[case["status"]]


def _nj_no_tax_due(case: dict) -> bool:
    """Gross income at or below the filing threshold owes no tax."""
    return case["w2"] <= NJ_FILING_THRESHOLD[case["status"]]


def _nj_ots_taxable_income(case: dict) -> float:
    return max(0.0, case["w2"] - _nj_exemption(case))


def _nj_table_half_width(case: dict) -> float:
    return _table_half_width(
        NJ_SCHEDULE[case["status"]],
        _nj_ots_taxable_income(case),
        NJ_TAX_TABLE_HALF_ROW,
    )


def _nj_table_tolerance(case: dict) -> float:
    """Taxable income under $100,000 uses the NJ Tax Table ($50 rows).

    OTS prices the row midpoint and rounds (``TaxRateFunction``,
    ots_amalgamation.cpp:73669 for 2024, :108248 for 2025). Where no tax is
    due the table plays no part, except in NJ-OTS-THRESHOLD-BOUNDARY, which
    carries its own allowance.
    """
    if _nj_no_tax_due(case) or _nj_ots_taxable_income(case) >= NJ_TAX_TABLE_CEILING:
        return 0.0
    return _nj_table_half_width(case)


def _nj_ots_taxes_at_threshold(case: dict) -> DeltaModel:
    """OTS taxes gross income exactly at the NJ filing threshold.

    The instructions require a return, and tax, only above the threshold. OTS
    zeroes line 43 only when ``L[29] < filing_threshold``
    (ots_amalgamation.cpp:74134 for 2024, :108719 for 2025), so a return at
    exactly $10,000 single ($20,000 joint) is taxed. OTS departs from the form;
    upstream report 10.

    Bound: OTS is above the form's $0 by its Tax Table tax on income less the
    exemption, first-bracket rate times that income within the table's
    half-row allowance; the corrected graph is zero, so graph-OTS is negative.
    """
    if not _nj_case(case) or case["w2"] != NJ_FILING_THRESHOLD[case["status"]]:
        return {}
    first_rate = NJ_SCHEDULE[case["status"]][0][1]
    ots_tax = first_rate * _nj_ots_taxable_income(case)
    half_width = _nj_table_half_width(case)
    return {"state_total_tax": DeltaRange(-ots_tax - half_width, -ots_tax + half_width)}


def _nj_ots_table_row_edge(case: dict) -> DeltaModel:
    """OTS prices Tax Table income on a row's lower edge as the row below.

    The NJ Tax Table rows are "At least" / "But less than" $50 bands, so
    taxable income of exactly a positive multiple of $50 belongs to the row
    that starts there. ``TaxRateFunction`` subtracts an epsilon before
    choosing the row (ots_amalgamation.cpp, ``k = (income - 0.000001) / x``),
    pricing the row below; upstream report 22.

    Bound: the two rows' midpoints are $50 apart, each rounded to the dollar,
    so graph-OTS is $50 at the marginal rate, give or take a dollar.
    """
    if not _nj_case(case) or _nj_no_tax_due(case):
        return {}
    taxable = _nj_ots_taxable_income(case)
    if not (0 < taxable < NJ_TAX_TABLE_CEILING) or taxable % 50:
        return {}
    schedule = NJ_SCHEDULE[case["status"]]
    row = 2 * NJ_TAX_TABLE_HALF_ROW
    return {
        "state_total_tax": DeltaRange(
            _marginal_rate(schedule, taxable - NJ_TAX_TABLE_HALF_ROW) * row - 1.0,
            _marginal_rate(schedule, taxable + NJ_TAX_TABLE_HALF_ROW) * row + 1.0,
        )
    }


# --- Massachusetts Form 1 (2024) ---------------------------------------------
# MA DOR 2024 Form 1 instructions, https://www.mass.gov/doc/2024-form-1-instructions/download
# (page numbers read from the copy archived at
# https://taxsim.nber.org/historical_state_tax_forms/MA/2024/dor-2024-inc-form-1-inst_1.pdf
# because mass.gov refuses scripted downloads; No Tax Status thresholds also at
# https://www.mass.gov/info-details/no-tax-status-and-limited-income-credit;
# PDF pages): line 2a personal
# exemption $4,400 / $6,800 / $8,800 (p.8); "If line 21 is less than $24,000,
# find the proper tax in the tax table" (p.11); No Tax Status at AGI "$8,000 or
# less if single, $14,400 or less ... head of household, or $16,400 or less"
# joint (p.12).

MA_2024_PERSONAL_EXEMPTION = {
    "Single": 4_400.0,
    "Married/Sep": 4_400.0,
    "Head_of_House": 6_800.0,
    "Married/Joint": 8_800.0,
}
MA_2024_NO_TAX_STATUS_AGI = {
    "Single": 8_000.0,
    "Head_of_House": 14_400.0,
    "Married/Joint": 16_400.0,
}
MA_RATE = 0.05
MA_FICA_RATE = 0.0765
MA_LINE_11_CAP = 2_000.0
MA_TAX_TABLE_CEILING = 24_000.0
MA_TAX_TABLE_HALF_ROW = 25.0


def _ma_case(case: dict) -> bool:
    return (
        case["state"] == "MA"
        and case["year"] == 2024
        and case["status"] in MA_2024_PERSONAL_EXEMPTION
    )


def _ma_line_11(case: dict) -> float:
    """Form 1 line 11 for W-2 wages: 7.65% paid, at most $2,000 (tenforty-b72.6).

    Both backends take it (the OTS input map fills L11a), so it moves taxable
    income, and with it the $24,000 tax-table ceiling, on both sides.
    """
    return min(MA_LINE_11_CAP, MA_FICA_RATE * case["w2"])


def _ma_taxable_income(case: dict) -> float:
    return max(
        0.0,
        case["w2"] - _ma_line_11(case) - MA_2024_PERSONAL_EXEMPTION[case["status"]],
    )


def _ma_no_tax_status(case: dict) -> bool:
    threshold = MA_2024_NO_TAX_STATUS_AGI.get(case["status"])
    return threshold is not None and case["w2"] <= threshold


MA_OTS_TABLE_INCOME_PLUS_25 = "MA-OTS-TABLE-INCOME-PLUS-25"
"""Upstream report 23 (d): OTS prices the tax table at income + 25, not the row."""
MA_TAX_TABLE_ROW = 50.0
MA_TAX_TABLE_ZERO_BELOW = 10.0


def ma_ots_table_tax(line_21: float) -> int:
    """OTS's table price: ``(int)(0.05 * (income + 25) + 0.5)`` (ots_amalgamation.cpp:80747, :94087)."""
    return int(MA_RATE * (line_21 + MA_TAX_TABLE_HALF_ROW) + 0.5)


def ma_published_table_tax(line_21: float) -> int:
    """Return the Form 1 Tax Table row price: 5% of the midpoint, half up.

    Rows run over a multiple of $50 to the next one ("over 12,050 and no more
    than 12,100"), so the midpoint is the row's lower bound plus $25. The
    first interval is special: the table sets tax to zero below $10 (2024
    instructions p.36, 2025 p.38).
    """
    if line_21 < MA_TAX_TABLE_ZERO_BELOW:
        return 0
    lower = math.ceil(line_21 / MA_TAX_TABLE_ROW) * MA_TAX_TABLE_ROW - MA_TAX_TABLE_ROW
    return int(MA_RATE * (lower + MA_TAX_TABLE_HALF_ROW) + 0.5)


def ma_ots_table_departure(line_21: float) -> int:
    """OTS minus the published row for a line 21 under $24,000 (MA-OTS-TABLE-INCOME-PLUS-25)."""
    return ma_ots_table_tax(line_21) - ma_published_table_tax(line_21)


MA_LIC_LIMIT = {"Single": 14_000, "Head_of_House": 25_200, "Married/Joint": 28_700}


def _half_up(amount: Fraction) -> int:
    return math.floor(amount + Fraction(1, 2))


def ma_published_limited_income_credit(case: dict) -> int:
    """Form 1 line 29 for a W-2-only return, from the published worksheet.

    Line 29 instructions (2024 printed pp.13-14, 2025 printed pp.14-15): Single, HoH
    and joint only, worksheet line 7 not more than $14,000 / $25,200 /
    $28,700 (plus $1,750 per dependent; none here). Line 1 is worksheet line 7,
    here the wages; line 2 the No Tax Status threshold; line 3 = 1 - 2; line 4
    line 28; line 5 = 10% of line 3; the credit is line 4 - line 5, or 0.
    Line 28 is the published table row for line 21 = wages - line 11 - line
    2a, line 11 being 7.65% of wages capped at $2,000, whole dollars half up.
    """
    status = case["status"]
    wages = Fraction(case["w2"]).limit_denominator()
    threshold = MA_2024_NO_TAX_STATUS_AGI.get(status)
    if threshold is None or wages <= threshold or wages > MA_LIC_LIMIT[status]:
        return 0
    line_11 = min(int(MA_LINE_11_CAP), _half_up(wages * Fraction(765, 10_000)))
    line_21 = max(
        0,
        _half_up(wages) - line_11 - int(MA_2024_PERSONAL_EXEMPTION[status]),
    )
    line_28 = ma_published_table_tax(line_21)
    line_5 = _half_up((wages - Fraction(threshold).limit_denominator()) / 10)
    return max(0, line_28 - line_5)


def _ma_ots_reports_before_lic(case: dict) -> DeltaModel:
    """OTS reports line 28; graph reports line 28 less the Limited Income Credit.

    Review decision, 2026-12-16: state_total_tax is what the family owes after
    this kind of credit. OTS MA_1 takes line 29 as a user entry that the
    tenforty OTS map does not fill, so OTS reports line 28 (tenforty-we49).
    Bound: exactly the credit the published worksheet gives, computed on the
    published table row; the table tolerance covers the line 28 difference.
    """
    if not _ma_case(case):
        return {}
    credit = ma_published_limited_income_credit(case)
    if credit == 0:
        return {}
    return {"state_total_tax": DeltaRange(-credit, -credit)}


def _ma_table_tolerance(case: dict) -> float:
    """Taxable income under $24,000 uses the Form 1 Tax Table ($50 rows).

    The published table (2024 instructions PDF p.36, 2025 p.38) prints rows
    "more than X but not more than X + 50" whose tax is 5% of the midpoint
    X + 25, rounded to whole dollars, and the graph prices that row. OTS
    prices ``(int)(0.05 * (income + 25) + 0.5)`` (ots_amalgamation.cpp:80853).
    For an income t in the row, X < t <= X + 50, so (t + 25) - (X + 25) lies
    in (0, 50]: before rounding the two prices differ by at most 5% x $50 =
    $2.50. Each side then rounds to whole dollars, moving its price by at most
    $0.50, which adds $1.00. The bound is the table's own geometry, not an
    observed difference (MA-OTS-TABLE-INCOME-PLUS-25).
    """
    if _ma_no_tax_status(case) or _ma_taxable_income(case) >= MA_TAX_TABLE_CEILING:
        return 0.0
    return MA_RATE * MA_TAX_TABLE_ROW + 1.0


# --- Virginia Form 760 (2024, 2025) ------------------------------------------
# Virginia Form 760 instructions, 2024
# (https://www.tax.virginia.gov/sites/default/files/vatax-pdf/2024-760-instructions.pdf)
# and 2025 (.../2025-760-instructions.pdf): standard deduction $8,500 / $17,000
# for 2024 and $8,750 / $17,500 for 2025 (PDF p.7 and p.17); $930 per personal
# exemption (p.15); the tax rate schedule (2024 PDF p.41, printed p.34). Line 15
# is "Subtract Line 14 from Line 9" with no stated floor (p.17). Above the rate
# schedule: "If your Virginia Adjusted Gross Income is less than the filing
# threshold, do not use the rate schedule or tax table below. Enter $0 as your
# tax instead" (2024 PDF p.41; 2025 PDF p.41); the thresholds are $11,950
# single and $23,900 joint in both years (p.9, p.17).
#
# The graph now derives personal exemptions and applies the filing threshold
# (b72.11/.30). OTS still leaves its schedule tax standing below the threshold
# despite printing "Your VA Tax is zero". Retain that upstream residual and
# its strict legal-value witness. Burn-ins:
# test_ots_va_owes_no_tax_below_the_filing_threshold and
# test_graph_va_owes_no_tax_below_the_filing_threshold.

VA_STANDARD_DEDUCTION = {
    (2024, "Single"): 8_500.0,
    (2024, "Married/Joint"): 17_000.0,
    (2025, "Single"): 8_750.0,
    (2025, "Married/Joint"): 17_500.0,
}
VA_PERSONAL_EXEMPTION = 930.0
VA_PERSONAL_EXEMPTIONS = {"Single": 1, "Married/Joint": 2}
VA_SCHEDULE = (
    (0.0, 0.02),
    (3_000.0, 0.03),
    (5_000.0, 0.05),
    (17_000.0, 0.0575),
)


def _va_case(case: dict) -> bool:
    return (
        case["state"] == "VA"
        and (case["year"], case["status"]) in VA_STANDARD_DEDUCTION
    )


def _va_income_after_deduction(case: dict) -> float:
    return case["w2"] - VA_STANDARD_DEDUCTION[(case["year"], case["status"])]


def _va_exemptions(case: dict) -> float:
    return VA_PERSONAL_EXEMPTION * VA_PERSONAL_EXEMPTIONS[case["status"]]


VA_FILING_THRESHOLD = {"Single": 11_950.0, "Married/Joint": 23_900.0}


def _va_below_filing_threshold(case: dict) -> bool:
    return _va_case(case) and case["w2"] < VA_FILING_THRESHOLD[case["status"]]


def _va_schedule_tax(taxable_income: float) -> float:
    """Apply the rate schedule, with OTS's 2% extension below zero."""
    if taxable_income < 0.0:
        return VA_SCHEDULE[0][1] * taxable_income
    return _bracket_tax(VA_SCHEDULE, taxable_income)


def _va_ots_tax_below_threshold(case: dict) -> DeltaModel:
    """OTS charges Virginia tax below the filing threshold, negative at the bottom.

    Instructions, 2024 PDF p.41 (printed p.34), 2025 PDF p.41: "If your
    Virginia Adjusted Gross Income is less than the filing threshold, do not
    use the rate schedule or tax table below. Enter $0 as your tax instead."
    OTS prints "Your VA Tax is zero" (ots_amalgamation.cpp:88207, :95177) but
    leaves line 18 at the rate-schedule tax of line 15, which it also does not
    floor (:88116, :95085; its tax function returns 2% of a negative amount at
    :87844, :94770). OTS departs from the form; upstream report 7.

    Bound: the form's tax is $0, OTS's the schedule on its own taxable income
    (VAGI less standard deduction and exemptions, 2% below zero), so OTS is
    over by exactly that and the graph comparatively lower by it.
    """
    if not _va_below_filing_threshold(case):
        return {}
    ots_taxable_income = _va_income_after_deduction(case) - _va_exemptions(case)
    ots_tax = _va_schedule_tax(ots_taxable_income)
    if ots_tax == 0.0:
        return {}
    return {"state_total_tax": DeltaRange.exact(-ots_tax)}


VA_POVERTY_GUIDELINE_ONE = {2024: 15_060.0, 2025: 15_650.0}


def _va_low_income_credit_representation(case: dict) -> DeltaModel:
    """Model the graph's line 23 Credit for Low-Income Individuals, which OTS omits.

    Schedule ADJ lines 10-13 (instructions p. 24, both years): $300 per
    exemption when family VAGI is at or under the poverty guideline (one
    exemption: $15,060 for 2024, $15,650 for 2025), nonrefundable against line
    18. The graph's state_total_tax is line 18 less that credit; OTS reports
    line 18. In this W-2-only sweep (no age boxes, no dependents, federal EIC
    undetermined) only a Single filer between the $11,950 filing threshold and
    the guideline qualifies, and $300 exceeds the tax there (at most $152), so
    the graph owes $0.

    Bound: the graph is lower by exactly OTS's rate-schedule tax.
    """
    if not (
        _va_case(case)
        and case["status"] == "Single"
        and VA_FILING_THRESHOLD["Single"]
        <= case["w2"]
        <= VA_POVERTY_GUIDELINE_ONE[case["year"]]
    ):
        return {}
    ots_tax = _va_schedule_tax(_va_income_after_deduction(case) - _va_exemptions(case))
    return {"state_total_tax": DeltaRange.exact(-ots_tax)}


def _va_taxable_income_representation(case: dict) -> DeltaModel:
    """Model OTS reporting negative Virginia taxable income the graph floors at zero.

    Line 15 is "Subtract Line 14 from Line 9" (instructions p.17), with no floor
    stated, and below the filing threshold lines 10-15 are still completed. OTS
    reports the negative amount (ots_amalgamation.cpp:88116, :95085); the graph
    spec floors it (tenforty-spec/forms/VAForm760_2024.hs). Our output contract
    keeps that floor (Mike's r91.7 decision); the legal tax is $0 either way
    (VA-OTS-BELOW-THRESHOLD).

    Bound: OTS's taxable income is negative by exactly the shortfall of income
    under deductions plus exemptions; the graph's is $0.
    """
    if not _va_case(case):
        return {}
    shortfall = max(0.0, _va_exemptions(case) - _va_income_after_deduction(case))
    if shortfall == 0.0:
        return {}
    return {"state_taxable_income": DeltaRange.exact(shortfall)}


# --- Oregon Form OR-40 (2024, 2025) ------------------------------------------
# Oregon DOR Form OR-40 instructions 2024
# (https://www.oregon.gov/dor/forms/FormsPubs/form-or-40-inst_101-040-1_2024.pdf)
# and 2025 (.../form-or-40-inst_101-040-1_2025.pdf), PDF pages: Table 4,
# federal tax liability subtraction AGI phaseout -- $8,250 (2024) / $8,500 (2025)
# below $125,000 single or $250,000 joint, then one fifth less per $5,000
# (single) or $10,000 (joint) band, zero from $145,000 / $290,000 (p.15 both
# years); standard deduction $2,745 / $5,495 and $2,835 / $5,670 (p.16);
# exemption credit $249 / $256, none above federal AGI $100,000 single or
# $200,000 joint (p.18); tax tables and rate charts (2024 p.28-29, 2025 p.32-33).
# The rate charts publish base amounts rather than floors; the floors below
# reproduce them (2024 single: $4,073 at $50,000 = 4.75% x 4,300 + 6.75% x 6,450
# + 8.75% x 39,250, rounded per increment). Single and Married/Joint only. The
# federal tax subtraction depends on federal tax, so the federal schedules of
# Rev. Proc. 2023-34 sec. 3.01 (2024) and Rev. Proc. 2024-40 sec. 3.01 (2025)
# enter too, with the standard deductions shared from taxcalc_policy.

OR_STANDARD_DEDUCTION = {
    (2024, "Single"): 2_745.0,
    (2024, "Married/Joint"): 5_495.0,
    (2025, "Single"): 2_835.0,
    (2025, "Married/Joint"): 5_670.0,
}
OR_FEDERAL_SUBTRACTION_CAP = {2024: 8_250.0, 2025: 8_500.0}
OR_FEDERAL_SUBTRACTION_PHASEOUT = {
    "Single": (125_000.0, 5_000.0),
    "Married/Joint": (250_000.0, 10_000.0),
}
OR_FEDERAL_SUBTRACTION_STEPS = 5
OR_TAX_TABLE_CEILING = 50_000.0
# Below $50,000 the OR tax table prices $100 rows at their midpoint; every
# schedule increment rounds to the dollar (three below $50,000). At or above
# $50,000 OTS rounds four increments in 2024 and, in 2025, five increments
# plus a $1 base adjustment it carries to reproduce the published chart.
OR_TAX_TABLE_TOLERANCE = 0.0875 * 50.0 + 3 * 0.5
OR_RATE_CHART_TOLERANCE = {2024: 4 * 0.5, 2025: 5 * 0.5 + 1.0}

FEDERAL_SCHEDULE = {
    (2024, "Single"): (
        (0.0, 0.10),
        (11_600.0, 0.12),
        (47_150.0, 0.22),
        (100_525.0, 0.24),
        (191_950.0, 0.32),
        (243_725.0, 0.35),
        (609_350.0, 0.37),
    ),
    (2024, "Married/Joint"): (
        (0.0, 0.10),
        (23_200.0, 0.12),
        (94_300.0, 0.22),
        (201_050.0, 0.24),
        (383_900.0, 0.32),
        (487_450.0, 0.35),
        (731_200.0, 0.37),
    ),
    (2025, "Single"): (
        (0.0, 0.10),
        (11_925.0, 0.12),
        (48_475.0, 0.22),
        (103_350.0, 0.24),
        (197_300.0, 0.32),
        (250_525.0, 0.35),
        (626_350.0, 0.37),
    ),
    (2025, "Married/Joint"): (
        (0.0, 0.10),
        (23_850.0, 0.12),
        (96_950.0, 0.22),
        (206_700.0, 0.24),
        (394_600.0, 0.32),
        (501_050.0, 0.35),
        (751_600.0, 0.37),
    ),
}
FEDERAL_TAX_TABLE_CEILING = 100_000.0
FEDERAL_TAX_TABLE_HALF_ROW = 25.0


def _or_case(case: dict) -> bool:
    return case["state"] == "OR" and (case["year"], case["status"]) in (
        OR_STANDARD_DEDUCTION
    )


def _or_graph_taxable_income(case: dict) -> float:
    return max(0.0, case["w2"] - OR_STANDARD_DEDUCTION[(case["year"], case["status"])])


def _or_federal_subtraction_cap(case: dict) -> float:
    start, band = OR_FEDERAL_SUBTRACTION_PHASEOUT[case["status"]]
    cap = OR_FEDERAL_SUBTRACTION_CAP[case["year"]]
    if case["w2"] < start:
        return cap
    steps_taken = min(
        OR_FEDERAL_SUBTRACTION_STEPS, 1 + int((case["w2"] - start) // band)
    )
    return cap * (1 - steps_taken / OR_FEDERAL_SUBTRACTION_STEPS)


def _federal_tax_range(case: dict) -> tuple[float, float]:
    """Federal income tax on wages, widened by the 1040 Tax Table and rounding.

    Below $100,000 the 1040 Tax Table prices $50 rows at their midpoint and
    rounds; OR's worksheet rounds the result again.
    """
    key = (case["year"], case["status"])
    taxable_income = max(0.0, case["w2"] - STANDARD_DEDUCTION[key])
    exact = _bracket_tax(FEDERAL_SCHEDULE[key], taxable_income)
    slack = 0.5
    if taxable_income < FEDERAL_TAX_TABLE_CEILING:
        slack += _table_half_width(
            FEDERAL_SCHEDULE[key], taxable_income, FEDERAL_TAX_TABLE_HALF_ROW
        )
    return max(0.0, exact - slack), exact + slack


def _or_subtraction_range(case: dict) -> tuple[float, float]:
    cap = _or_federal_subtraction_cap(case)
    graph_taxable_income = _or_graph_taxable_income(case)
    federal_low, federal_high = _federal_tax_range(case)
    return (
        min(federal_low, cap, graph_taxable_income),
        min(federal_high, cap, graph_taxable_income),
    )


def _or_table_tolerance(case: dict) -> float:
    """OTS prices OR-40 tax from the tax table below $50,000, rate charts above.

    ``TaxLookup`` (ots_amalgamation.cpp:89393) prices $100 rows at their
    midpoint and ``TaxFunction`` (:89366-89367) rounds each schedule increment.
    Whether OTS's taxable income lies below $50,000 is judged with the largest
    federal tax subtraction the case allows.
    """
    _, largest_subtraction = _or_subtraction_range(case)
    lowest_ots_income = _or_graph_taxable_income(case) - largest_subtraction
    if lowest_ots_income < OR_TAX_TABLE_CEILING:
        return OR_TAX_TABLE_TOLERANCE
    return OR_RATE_CHART_TOLERANCE[case["year"]]


SIGNATURES = [
    KnownParityDefect(
        "MA-OTS-LIMITED-INCOME-CREDIT",
        "representation",
        "tenforty-we49",
        _ma_ots_reports_before_lic,
        {"state": "MA", "year": 2024, "status": "Single", "w2": 8_001},
    ),
    KnownParityDefect(
        "NC-OTS-NEGATIVE-TAX",
        "ots",
        "upstream report 6",
        _nc_ots_negative_tax,
        {"state": "NC", "year": 2024, "status": "Single", "w2": 0},
    ),
    KnownParityDefect(
        "NC-TI-REPRESENTATION",
        "representation",
        "tenforty-r91.7",
        _nc_taxable_income_representation,
        {"state": "NC", "year": 2024, "status": "Single", "w2": 0},
    ),
    KnownParityDefect(
        "CA-OTS-SCHEDULE-AT-100K",
        "ots",
        "upstream report 24",
        _ca_ots_schedule_at_table_ceiling,
        # $105,540 less the $5,540 standard deduction is exactly $100,000.
        {"state": "CA", "year": 2024, "status": "Single", "w2": 105_540},
    ),
    KnownParityDefect(
        "NY-OTS-TABLE-ABOVE-65K",
        "ots",
        "upstream report 8",
        _ny24_ots_table_above_ceiling,
        # Taxable income $81,000 prices at its $81,025 row midpoint at 6%.
        {"state": "NY", "year": 2024, "status": "Single", "w2": 89_000},
    ),
    KnownParityDefect(
        "NY-OTS-HOUSEHOLD-CREDIT-BOUNDARY",
        "ots",
        "upstream report 28",
        _ny_ots_household_credit_boundary,
        # Federal AGI $25,000 is the ceiling of the $40 table 1 row; OTS gives
        # $20, a $20 step well clear of the tax table tolerance.
        {"state": "NY", "year": 2024, "status": "Single", "w2": 25_000},
    ),
    KnownParityDefect(
        "NJ-OTS-THRESHOLD-BOUNDARY",
        "ots",
        "upstream report 10",
        _nj_ots_taxes_at_threshold,
        {"state": "NJ", "year": 2024, "status": "Single", "w2": 10_000},
    ),
    KnownParityDefect(
        "NJ-OTS-TABLE-ROW-EDGE",
        "ots",
        "upstream report 22",
        _nj_ots_table_row_edge,
        # Taxable income $49,000 is the lower edge of the 49,000/49,050 row.
        {"state": "NJ", "year": 2024, "status": "Single", "w2": 50_000},
    ),
    KnownParityDefect(
        "VA-OTS-BELOW-THRESHOLD",
        "ots",
        "upstream report 7",
        _va_ots_tax_below_threshold,
        # Below the $23,900 joint threshold with positive taxable income.
        {"state": "VA", "year": 2024, "status": "Married/Joint", "w2": 20_000},
    ),
    KnownParityDefect(
        "VA-LOW-INCOME-CREDIT-REPRESENTATION",
        "representation",
        "tenforty-h0va",
        _va_low_income_credit_representation,
        {"state": "VA", "year": 2024, "status": "Single", "w2": 15_000},
    ),
    KnownParityDefect(
        "VA-TI-REPRESENTATION",
        "representation",
        "tenforty-r91.7",
        _va_taxable_income_representation,
        {"state": "VA", "year": 2024, "status": "Married/Joint", "w2": 0},
    ),
]


# --- Raw-form signatures ------------------------------------------------------
# A raw-form signature describes an OTS defect that the typed parity cases
# cannot reach, because tenforty's OTS input map does not pass the fact the
# defect depends on. It applies only to OTS line values from
# ``tenforty.core.evaluate_form`` and grants nothing to a typed return: it is
# kept out of SIGNATURES, so ``parity_residuals`` never sees it.


@dataclass(frozen=True)
class RawFormKnownDefect:
    """An OTS defect on raw form lines: OTS's value minus the printed one.

    ``signature`` maps a raw case to the exact delta, OTS minus the form, for
    the lines the defect changes; an empty model means the form and OTS agree
    there. ``witness`` is a raw case the signature covers.
    """

    finding_id: str
    tracking: str
    signature: ParitySignature
    witness: dict


# IT-201-I p.12, New York State household credit table 3 (Married filing
# separate return), identical in every IT-201-I from 2018 through 2025, with
# p.13 notes 3 and 5: each row's ceiling ("but not over"), columns 1-7 and the
# amount for each individual over 7. Transcription and sources:
# docs/validation/derivations/ny-household-credit-table-3.md.
NY_HOUSEHOLD_CREDIT_TABLE_3 = (
    (5_000.0, (45, 53, 60, 68, 75, 83, 90), 8),
    (6_000.0, (38, 45, 53, 60, 68, 75, 83), 8),
    (7_000.0, (33, 40, 48, 55, 63, 70, 78), 8),
    (20_000.0, (30, 38, 45, 53, 60, 68, 75), 8),
    (22_000.0, (30, 35, 40, 45, 50, 55, 60), 5),
    (25_000.0, (25, 30, 35, 40, 45, 50, 55), 5),
    (28_000.0, (20, 23, 25, 28, 30, 33, 35), 3),
    (32_000.0, (10, 13, 15, 18, 20, 23, 25), 3),
)
# OTS's expression for the same rows, transcribed from the married filing
# separately branch of NY_IT201's line 40 block (taxsolve_NY_IT201_2025.c
# lines 1560-1567, the same text in every release 2018-2025):
# ``L[40] = base + step * (Exemptions-1)``.
NY_OTS_TABLE_3_EXPRESSION = (
    (5_000.0, 45.0, 8.0),
    (6_000.0, 37.5, 8.0),
    (7_000.0, 32.5, 8.0),
    (20_000.0, 30.0, 8.0),
    (22_000.0, 30.0, 5.0),
    (25_000.0, 25.0, 5.0),
    (28_000.0, 20.0, 3.0),
    (32_000.0, 10.0, 3.0),
)


def _ny_table_3_row(federal_agi: float) -> int | None:
    """Index of the row strictly inside which federal AGI falls, else None.

    AGI on a row ceiling is left out: there OTS's ``<`` moves to the next row
    (NY-OTS-HOUSEHOLD-CREDIT-BOUNDARY, report 28), a separate finding.
    """
    lower = -math.inf
    for index, (ceiling, _, _) in enumerate(NY_HOUSEHOLD_CREDIT_TABLE_3):
        if lower < federal_agi < ceiling:
            return index
        lower = ceiling
    return None


def ny_table_3_printed_credit(federal_agi: float, household: int) -> float:
    """Return the printed table 3 cell, with note 3 for households over seven."""
    index = _ny_table_3_row(federal_agi)
    if index is None:
        raise ValueError(f"federal AGI {federal_agi} is not inside a table 3 row")
    _, columns, over_seven = NY_HOUSEHOLD_CREDIT_TABLE_3[index]
    if household <= 7:
        return float(columns[household - 1])
    return float(columns[6] + over_seven * (household - 7))


def ny_table_3_ots_credit(federal_agi: float, household: int) -> float:
    """Return OTS's source expression for the same cell, ``Exemptions`` = household."""
    index = _ny_table_3_row(federal_agi)
    if index is None:
        raise ValueError(f"federal AGI {federal_agi} is not inside a table 3 row")
    _, base, step = NY_OTS_TABLE_3_EXPRESSION[index]
    return base + step * (household - 1)


def _ny_ots_household_credit_table_3(case: dict) -> DeltaModel:
    """OTS's table 3 credit minus the printed cell, on raw IT-201 line 40.

    Case keys: ``form`` "NY_IT201", ``year`` 2018-2025, ``status``
    "Married/Sep", ``federal_agi`` strictly inside a row, ``household`` (OTS's
    ``Exemptions``, the table 3 column) of 2 or more. The printed cells are
    table 2 halved and rounded one by one; OTS adds the rounded over-7 step to
    column 1 for every person and keeps $37.50 and $32.50 (upstream report 29).
    Outside that domain, or where the two agree, the model is empty.
    """
    if (
        case.get("form") != "NY_IT201"
        or case.get("status") != "Married/Sep"
        or case.get("year") not in range(2018, 2026)
        or case.get("household", 0) < 2
        or _ny_table_3_row(case["federal_agi"]) is None
    ):
        return {}
    delta = ny_table_3_ots_credit(
        case["federal_agi"], case["household"]
    ) - ny_table_3_printed_credit(case["federal_agi"], case["household"])
    if delta == 0.0:
        return {}
    return {"L40": DeltaRange.exact(delta)}


RAW_FORM_SIGNATURES = [
    RawFormKnownDefect(
        "NY-OTS-HOUSEHOLD-CREDIT-TABLE-3",
        "upstream report 29",
        _ny_ots_household_credit_table_3,
        # Household of five at $13,000: OTS $62, table 3 $60.
        {
            "form": "NY_IT201",
            "year": 2025,
            "status": "Married/Sep",
            "federal_agi": 13_000,
            "household": 5,
        },
    ),
]


def modeled_parity_deltas(
    case: dict,
    exclude: str | None = None,
    signatures: list[KnownParityDefect] | None = None,
) -> DeltaModel:
    """Combine the bounded deltas of every finding that matches a case."""
    combined: DeltaModel = {}
    for defect in SIGNATURES if signatures is None else signatures:
        if defect.finding_id == exclude:
            continue
        for quantity, delta in defect.signature(case).items():
            combined[quantity] = combined.get(quantity, ZERO_DELTA) + delta
    return combined


_TABLE_TOLERANCE = {
    "CA": (_ca_case, _ca_table_tolerance),
    "NY": (_ny_case, _ny_table_tolerance),
    "NJ": (_nj_case, _nj_table_tolerance),
    "MA": (_ma_case, _ma_table_tolerance),
    "OR": (_or_case, _or_table_tolerance),
}


def tolerance(case: dict, quantity: str) -> float:
    """Return the allowed absolute disagreement for one quantity of one case."""
    if quantity != "state_total_tax" or case["state"] not in _TABLE_TOLERANCE:
        return PARITY_TOLERANCE
    applies, table_tolerance = _TABLE_TOLERANCE[case["state"]]
    if not applies(case):
        return PARITY_TOLERANCE
    return PARITY_TOLERANCE + table_tolerance(case)


def parity_residuals(
    case: dict,
    ots: dict[str, float],
    graph: dict[str, float],
    exclude: str | None = None,
    signatures: list[KnownParityDefect] | None = None,
) -> list[str]:
    """Describe each disagreement no active signature or tolerance explains.

    ``signatures`` defaults to SIGNATURES; ``exclude`` withdraws one finding,
    which is how a burn-in shows that finding is still needed.
    """
    deltas = modeled_parity_deltas(case, exclude=exclude, signatures=signatures)
    violations = []
    for quantity in QUANTITIES:
        observed = graph[quantity] - ots[quantity]
        delta = deltas.get(quantity, ZERO_DELTA)
        tol = tolerance(case, quantity)
        residual = max(
            delta.minimum - tol - observed,
            observed - delta.maximum - tol,
            0.0,
        )
        if residual > 0.0:
            violations.append(
                f"{case}: {quantity} graph-ots={observed:,.2f} "
                f"modeled=[{delta.minimum:,.2f}, {delta.maximum:,.2f}] "
                f"+/- {tol:,.3f} (residual {residual:,.2f})"
            )
    return violations


def evaluate_both(case: dict) -> tuple[dict[str, float], dict[str, float]]:
    """Evaluate one W-2-only case on the OTS and graph backends."""
    from tests.fixtures.ots_reference import evaluate_return
    from tests.fixtures.required_facts import credit_neutral_facts

    results = []
    for backend in ("ots", "graph"):
        facts = credit_neutral_facts(case["state"], case["status"])
        result = evaluate_return(
            year=case["year"],
            state=case["state"],
            filing_status=case["status"],
            w2_income=case["w2"],
            backend=backend,
            allow_unvalidated=True,
            state_facts=facts if backend == "graph" else None,
        )
        results.append({quantity: getattr(result, quantity) for quantity in QUANTITIES})
    return results[0], results[1]


def unexcused_parity_violations(case: dict, exclude: str | None = None) -> list[str]:
    """Evaluate a case on both backends and return its unexplained residuals."""
    ots, graph = evaluate_both(case)
    return parity_residuals(case, ots, graph, exclude=exclude)

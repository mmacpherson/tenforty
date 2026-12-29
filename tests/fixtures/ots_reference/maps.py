"""tenforty's maps onto the OTS programs for the tax years the package does not ship.

These are the natural-input and subordinate-form maps for the years of the
test-only extension (``_ots_modules.OTS_MODULE_YEARS``), with the Form 8995-A
thresholds and the returns OTS covers but computes wrongly. The shipped maps
for earlier years, and the helpers both use, stay in ``tenforty.models``.
"""

from functools import partial

from tenforty.models import (
    _NJ_DISPOSITION_GAINS,
    _PA_PROPERTY_GAINS,
    OTSFilingStatus,
    OTSState,
    _absent_as_zero,
    _filer_65_box,
    _filer_blind_box,
    _force_itemize,
    _ma_adjusted_gross_income,
    _ma_filing_status,
    _nj_filer_65_box,
    _nj_rental_income,
    _nj_spouse_65_box,
    _pa_filing_status,
    _spouse_65_box,
    _spouse_blind_box,
    _va_filing_status,
    capital_gains,
)


def _oregon_regular_spouse_box(
    filing_status: OTSFilingStatus | str,
) -> tuple[str, str]:
    return (
        "CkL6bRegular",
        "Yes" if filing_status == OTSFilingStatus.MARRIED_JOINT else "No",
    )


def _oregon_filer_65_box(value: bool) -> tuple[str, str]:
    """OR-40 line 17a: $1,200 or $1,000 more standard deduction."""
    return ("CkL17a", "Yes" if value else "No")


def _oregon_spouse_65_box(value: bool) -> tuple[str, str]:
    """OR-40 line 17c; spouse_65_or_older is accepted only on married statuses."""
    return ("CkL17c", "Yes" if value else "No")


def _se_income_to_8959_l8(se_income):
    # Schedule SE line 4c stops below $400, so line 6 (Form 8959 line 8) is zero.
    se_earnings = se_income * 0.9235
    return ("L8", str(round(se_earnings)) if se_earnings >= 400 else "0")


NATURAL_FORM_ENTRIES = [
    # 2024
    {
        "year": 2024,
        "form_id": "US_1040",
        "input_map": {
            "filing_status": "Status",
            "num_dependents": "Dependents",
            "w2_income": "L1a",
            "taxable_interest": "L2b",
            "qualified_dividends": "L3a",
            "ordinary_dividends": "L3b",
            "short_term_capital_gains": partial(capital_gains, "short"),
            "long_term_capital_gains": partial(capital_gains, "long"),
            "self_employment_income": "S1_3",
            "rental_income": "S1_5",
            "schedule_1_income": "S1_8z",
            # Form 1040 lines 2a, 4a-6a and Schedule 1 line 7; OTS computes line 6b
            # and reads line 2a only in its Social Security Benefits Worksheet.
            "tax_exempt_interest": "L2a",
            "social_security_benefits": "L6a",
            "ira_distributions": "L4a",
            "taxable_ira_distributions": _absent_as_zero("L4b"),
            "pensions": "L5a",
            "taxable_pensions": _absent_as_zero("L5b"),
            "unemployment_compensation": "S1_7",
            "schedule_a_other_deductions": "A6",
            "schedule_a_other_itemized": "A16",
            # Schedule A line 5d is reached through line 5a; OTS sums 5a-5c and
            # applies the line 5e cap to the sum.
            "schedule_a_state_and_local_taxes": "A5a",
            "filer_65_or_older": _filer_65_box,
            "spouse_65_or_older": _spouse_65_box,
            "filer_blind": _filer_blind_box,
            "spouse_blind": _spouse_blind_box,
            "standard_or_itemized": _force_itemize,
            "incentive_stock_option_gains": "AMTws3",
            "collectibles_gain": "Collectibles",
            "unrecaptured_section_1250_gain": "D19",
        },
        "output_map": {
            "L11": "adjusted_gross_income",
            "L15": "taxable_income",
            "L24": "total_tax",
            "Your Alternative Minimum Tax": "amt",
        },
    },
    {
        "year": 2024,
        "form_id": "CA_540",
        "input_map": {
            "num_dependents": "L10",
            "state_adjustment": "CA540_P2_Add_6",
        },
        "output_map": {
            "L13": "adjusted_gross_income",
            "L19": "taxable_income",
            "L64": "total_tax",
        },
    },
    {
        "year": 2024,
        "form_id": "MA_1",
        "input_map": {
            "filing_status": _ma_filing_status,
            "w2_income": "L3",
            "ma_contribution_deduction": "L11a",
            "num_dependents": "Dependents",
            "self_employment_income": "L6a",
            "rental_income": "L7",
            "ma_interest_and_dividends": "L20",
        },
        "output_map": {
            "L21": "taxable_income",
            "L10": "adjusted_gross_income",
            "L28": "total_tax",
        },
        "output_line_transforms": {"adjusted_gross_income": _ma_adjusted_gross_income},
    },
    {
        "year": 2024,
        "form_id": "NY_IT201",
        "input_map": {},
        "output_map": {
            "L33": "adjusted_gross_income",
            "L37": "taxable_income",
            "L46": "total_tax",
        },
    },
    {
        "year": 2024,
        "form_id": "NC_D400",
        "input_map": {
            "filing_status": "Status",
        },
        "output_map": {
            "L6": "adjusted_gross_income",
            "L14": "taxable_income",
            "L15": "total_tax",
        },
    },
    {
        "year": 2024,
        "form_id": "NJ_1040",
        "input_map": {
            "filing_status": "Status",
            "w2_income": "L15",
            "taxable_interest": "L16a",
            "ordinary_dividends": "L17",
            "self_employment_income": "L18",
            "short_term_capital_gains": _NJ_DISPOSITION_GAINS,
            "long_term_capital_gains": _NJ_DISPOSITION_GAINS,
            "schedule_8812_qualifying_children": "L10",
            "schedule_8812_other_dependents": "L11",
            "filer_65_or_older": _nj_filer_65_box,
            "spouse_65_or_older": _nj_spouse_65_box,
            "rental_income": _nj_rental_income,
        },
        "output_map": {
            "L29": "adjusted_gross_income",
            "L39": "taxable_income",
            "L54": "total_tax",
        },
    },
    {
        "year": 2024,
        "form_id": "PA_40",
        "input_map": {
            "filing_status": _pa_filing_status,
            "w2_income": "L1a",
            "taxable_interest": "L2",
            "ordinary_dividends": "L3",
            "self_employment_income": "L4",
            "short_term_capital_gains": _PA_PROPERTY_GAINS,
            "long_term_capital_gains": _PA_PROPERTY_GAINS,
            "rental_income": "L6",
        },
        "output_map": {
            "L9": "adjusted_gross_income",
            "L11": "taxable_income",
            "L12": "total_tax",
        },
    },
    {
        "year": 2024,
        "form_id": "VA_760",
        "input_map": {"filing_status": _va_filing_status},
        "fed_import_map": {"L11": "L1"},
        "output_map": {
            "L9": "adjusted_gross_income",
            "L15": "taxable_income",
            "L18": "total_tax",
        },
    },
    {
        "year": 2024,
        "form_id": "OH_IT1040",
        "input_map": {"oh_exemption_count": "Exemptions"},
        "fed_import_map": {"L11": "L1"},
        "output_map": {
            "L3": "adjusted_gross_income",
            "L5": "taxable_income",
            "L13": "total_tax",
        },
    },
    {
        "year": 2024,
        "form_id": "MI_1040",
        "input_map": {},
        "fed_import_map": {"L11": "L10"},
        "output_map": {
            "L14": "adjusted_gross_income",
            "L16": "taxable_income",
            "L17": "total_tax",
        },
    },
    {
        "year": 2024,
        "form_id": "OR_40",
        "input_map": {
            "filing_status": _oregon_regular_spouse_box,
            "num_dependents": "L6c",
            "filer_65_or_older": _oregon_filer_65_box,
            "spouse_65_or_older": _oregon_spouse_65_box,
        },
        "output_map": {
            "L7": "adjusted_gross_income",
            "L19": "taxable_income",
            "L31": "total_tax",
        },
    },
    {
        "year": 2024,
        "form_id": "AZ_140",
        "input_map": {},
        "output_map": {
            "L42": "adjusted_gross_income",
            "L45": "taxable_income",
            "L52": "total_tax",
        },
    },
    # 2025
    {
        "year": 2025,
        "form_id": "US_1040",
        "input_map": {
            "filing_status": "Status",
            "num_dependents": "Dependents",
            "w2_income": "L1a",
            "taxable_interest": "L2b",
            "qualified_dividends": "L3a",
            "ordinary_dividends": "L3b",
            "short_term_capital_gains": partial(capital_gains, "short"),
            "long_term_capital_gains": partial(capital_gains, "long"),
            "self_employment_income": "S1_3",
            "rental_income": "S1_5",
            "schedule_1_income": "S1_8z",
            # Form 1040 lines 2a, 4a-6a and Schedule 1 line 7; OTS computes line 6b
            # and reads line 2a only in its Social Security Benefits Worksheet.
            "tax_exempt_interest": "L2a",
            "social_security_benefits": "L6a",
            "ira_distributions": "L4a",
            "taxable_ira_distributions": _absent_as_zero("L4b"),
            "pensions": "L5a",
            "taxable_pensions": _absent_as_zero("L5b"),
            "unemployment_compensation": "S1_7",
            "schedule_a_other_deductions": "A6",
            "schedule_a_other_itemized": "A16",
            # Schedule A line 5d is reached through line 5a; OTS sums 5a-5c and
            # runs the State and Local Tax Deduction Worksheet on the sum.
            "schedule_a_state_and_local_taxes": "A5a",
            # Schedule 1-A (OTS reads it when the return carries S1A_2a, which
            # the template always does): line 4a W-2 box 7 tips, line 14a
            # W-2 box 1 overtime, and line 22 column (iii) for one vehicle,
            # which line 23 totals. The senior deduction (Part V) comes from
            # the age-65 boxes.
            "qualified_tips": "S1A_4a",
            "qualified_overtime": "S1A_14a",
            "vehicle_loan_interest": "S1A_22aiii",
            "filer_65_or_older": _filer_65_box,
            "spouse_65_or_older": _spouse_65_box,
            "filer_blind": _filer_blind_box,
            "spouse_blind": _spouse_blind_box,
            "standard_or_itemized": _force_itemize,
            "incentive_stock_option_gains": "AMTws3",
            "collectibles_gain": "Collectibles",
            "unrecaptured_section_1250_gain": "D19",
        },
        "output_map": {
            # OTS 2025 output uses L11a/L11b; L11b is AGI after adjustments.
            "L11b": "adjusted_gross_income",
            "L15": "taxable_income",
            "L24": "total_tax",
            "Your Alternative Minimum Tax": "amt",
        },
    },
    {
        "year": 2025,
        "form_id": "CA_540",
        "input_map": {
            "num_dependents": "L10",
            "state_adjustment": "CA540_P2_Add_6",
        },
        "output_map": {
            "L13": "adjusted_gross_income",
            "L19": "taxable_income",
            "L64": "total_tax",
        },
    },
    {
        "year": 2025,
        "form_id": "MA_1",
        "input_map": {
            "filing_status": _ma_filing_status,
            "w2_income": "L3",
            "ma_contribution_deduction": "L11a",
            "num_dependents": "Dependents",
            "self_employment_income": "L6a",
            "rental_income": "L7",
            "ma_interest_and_dividends": "L20",
        },
        "output_map": {
            "L21": "taxable_income",
            "L10": "adjusted_gross_income",
            "L28": "total_tax",
        },
        "output_line_transforms": {"adjusted_gross_income": _ma_adjusted_gross_income},
    },
    {
        "year": 2025,
        "form_id": "NY_IT201",
        "input_map": {},
        "output_map": {
            "L33": "adjusted_gross_income",
            "L37": "taxable_income",
            "L46": "total_tax",
        },
    },
    {
        "year": 2025,
        "form_id": "NC_D400",
        "input_map": {
            "filing_status": "Status",
        },
        "output_map": {
            "L6": "adjusted_gross_income",
            "L14": "taxable_income",
            "L15": "total_tax",
        },
    },
    {
        "year": 2025,
        "form_id": "NJ_1040",
        "input_map": {
            "filing_status": "Status",
            "w2_income": "L15",
            "taxable_interest": "L16a",
            "ordinary_dividends": "L17",
            "self_employment_income": "L18",
            "short_term_capital_gains": _NJ_DISPOSITION_GAINS,
            "long_term_capital_gains": _NJ_DISPOSITION_GAINS,
            "schedule_8812_qualifying_children": "L10",
            "schedule_8812_other_dependents": "L11",
            "filer_65_or_older": _nj_filer_65_box,
            "spouse_65_or_older": _nj_spouse_65_box,
            "rental_income": _nj_rental_income,
        },
        "output_map": {
            "L29": "adjusted_gross_income",
            "L39": "taxable_income",
            "L54": "total_tax",
        },
    },
    {
        "year": 2025,
        "form_id": "PA_40",
        "input_map": {
            "filing_status": _pa_filing_status,
            "w2_income": "L1a",
            "taxable_interest": "L2",
            "ordinary_dividends": "L3",
            "self_employment_income": "L4",
            "short_term_capital_gains": _PA_PROPERTY_GAINS,
            "long_term_capital_gains": _PA_PROPERTY_GAINS,
            "rental_income": "L6",
        },
        "output_map": {
            "L9": "adjusted_gross_income",
            "L11": "taxable_income",
            "L12": "total_tax",
        },
    },
    {
        "year": 2025,
        "form_id": "VA_760",
        "input_map": {"filing_status": _va_filing_status},
        "fed_import_map": {"L11b": "L1"},
        "output_map": {
            "L9": "adjusted_gross_income",
            "L15": "taxable_income",
            "L18": "total_tax",
        },
    },
    {
        "year": 2025,
        "form_id": "OH_IT1040",
        "input_map": {"oh_exemption_count": "Exemptions"},
        "fed_import_map": {"L11b": "L1"},
        "output_map": {
            "L3": "adjusted_gross_income",
            "L5": "taxable_income",
            "L13": "total_tax",
        },
    },
    {
        "year": 2025,
        "form_id": "MI_1040",
        "input_map": {},
        "fed_import_map": {"L11b": "L10"},
        "output_map": {
            "L14": "adjusted_gross_income",
            "L16": "taxable_income",
            "L17": "total_tax",
        },
    },
    {
        "year": 2025,
        "form_id": "OR_40",
        "input_map": {
            "filing_status": _oregon_regular_spouse_box,
            "num_dependents": "L6c",
            "filer_65_or_older": _oregon_filer_65_box,
            "spouse_65_or_older": _oregon_spouse_65_box,
        },
        "output_map": {
            "L7": "adjusted_gross_income",
            "L19": "taxable_income",
            "L31": "total_tax",
        },
    },
    {
        "year": 2025,
        "form_id": "AZ_140",
        "input_map": {},
        "output_map": {
            "L42": "adjusted_gross_income",
            "L45": "taxable_income",
            "L52": "total_tax",
        },
    },
]


SUBORDINATE_FORM_ENTRIES = [
    # 2024 Schedule SE — Phase 1 (no federal dependency)
    {
        "year": 2024,
        "form_id": "US_1040_Sched_SE",
        "phase": 1,
        "input_map": {
            "self_employment_income": "L2",
            # Line 8a: the filer's own social security wages, which fill the wage base
            # before self-employment earnings do. See TaxReturnInput.schedule_se_ss_wages.
            "schedule_se_ss_wages": "L8a",
        },
        "export_map": {"L12": "S2_4", "L13": "S1_15"},
        "output_map": {"L12": "se_tax"},
    },
    # 2024 Form 8959 — Phase 1 (no federal dependency)
    {
        "year": 2024,
        "form_id": "Form_8959",
        "phase": 1,
        "input_map": {
            "w2_income": "L1",
            "filing_status": "Status",
            "self_employment_income": _se_income_to_8959_l8,
        },
        "export_map": {"L18": "S2_11"},
        "output_map": {"L18": "additional_medicare_tax"},
    },
    # 2024 Form 8995/8995-A — Phase 2 (preliminary 1040 feeds the deduction
    # back into the final 1040). OTS supplies the independent simplified-form
    # components; Python orchestration applies the missing 8995-A limitation.
    {
        "year": 2024,
        "form_id": "Form_8995",
        "phase": 2,
        "input_map": {},
        "export_map": {"L15": "L13"},
        "activation_naturals": [
            "self_employment_income",
            "qbi_w2_wages",
            "qbi_ubia",
            "qbi_is_sstb",
        ],
        "output_map": {"L15": "qbi_deduction"},
    },
    # 2024 Schedule 8812 — Phase 2, after Form 8995 so the credit limit sees
    # the QBI deduction. Line 13 is Credit Limit Worksheet A, which
    # is Form 1040 line 18 less Schedule 3 credits no tenforty input reaches,
    # so it is line 18. Line 4 takes the CTC children, line 6 the other
    # dependents (both counts derived from num_dependents and
    # num_ctc_dependents). Line 14 is the nonrefundable credit, Form 1040 line 19; the refundable ACTC (line
    # 27, Form 1040 line 28) is a payment and does not change line 24.
    {
        "year": 2024,
        "form_id": "Form_8812",
        "phase": 2,
        "input_map": {
            "schedule_8812_qualifying_children": "L4",
            "schedule_8812_other_dependents": "L6",
            "filing_status": "Status",
        },
        "fed_import_map": {"L11": "L1", "L18": "L13"},
        "export_map": {"L14": "L19"},
        "output_map": {"L14": "child_tax_credit"},
    },
    # 2024 Form 8960 — Phase 3 (needs AGI from 1040)
    {
        "year": 2024,
        "form_id": "Form_8960",
        "phase": 3,
        "input_map": {
            "taxable_interest": "L1",
            "ordinary_dividends": "L2",
            "rental_income": "L4a",
            "filing_status": "Status",
        },
        # L5a is "net gain from disposition of property" — Form 8960 takes it
        # from Form 1040 line 7, which is the Schedule D result with the
        # section 1211(b) $3,000 loss limitation already applied and both
        # holding periods already netted. Importing it is what the form
        # instructs; reconstructing it from the gain naturals would drop the
        # limitation and have to re-net the two terms by hand.
        #
        # Line 5a intentionally carries ALL of line 7. Gain from property held
        # in an active trade or business is excluded from net investment income
        # on line 5b, not by filtering 5a. We map no 5b because no input can
        # produce business-property gain; add both together if one ever does.
        "fed_import_map": {"L11": "L13", "L7": "L5a"},
        "activation_naturals": [
            "short_term_capital_gains",
            "long_term_capital_gains",
        ],
        "output_map": {"L17": "niit"},
        "total_tax_key": "L17",
        "defaults": {
            "Entity": "Individual",
            "Sec6013g": "No",
            "Sec6013h": "No",
            "Sec1141_10g": "No",
        },
    },
    # 2025 Schedule SE — Phase 1
    {
        "year": 2025,
        "form_id": "US_1040_Sched_SE",
        "phase": 1,
        "input_map": {
            "self_employment_income": "L2",
            # Line 8a: the filer's own social security wages, which fill the wage base
            # before self-employment earnings do. See TaxReturnInput.schedule_se_ss_wages.
            "schedule_se_ss_wages": "L8a",
        },
        "export_map": {"L12": "S2_4", "L13": "S1_15"},
        "output_map": {"L12": "se_tax"},
    },
    # 2025 Form 8959 — Phase 1
    {
        "year": 2025,
        "form_id": "Form_8959",
        "phase": 1,
        "input_map": {
            "w2_income": "L1",
            "filing_status": "Status",
            "self_employment_income": _se_income_to_8959_l8,
        },
        "export_map": {"L18": "S2_11"},
        "output_map": {"L18": "additional_medicare_tax"},
    },
    # 2025 Form 8995/8995-A — Phase 2; see the 2024 entry above.
    {
        "year": 2025,
        "form_id": "Form_8995",
        "phase": 2,
        "input_map": {},
        "export_map": {"L15": "L13a"},
        "activation_naturals": [
            "self_employment_income",
            "qbi_w2_wages",
            "qbi_ubia",
            "qbi_is_sstb",
        ],
        "output_map": {"L15": "qbi_deduction"},
    },
    # 2025 Schedule 8812 — Phase 2, after Form 8995 so the credit limit sees
    # the QBI deduction. See the 2024 entry; AGI is L11b from 2025.
    {
        "year": 2025,
        "form_id": "Form_8812",
        "phase": 2,
        "input_map": {
            "schedule_8812_qualifying_children": "L4",
            "schedule_8812_other_dependents": "L6",
            "filing_status": "Status",
        },
        "fed_import_map": {"L11b": "L1", "L18": "L13"},
        "export_map": {"L14": "L19"},
        "output_map": {"L14": "child_tax_credit"},
    },
    # 2025 Form 8960 — Phase 3
    {
        "year": 2025,
        "form_id": "Form_8960",
        "phase": 3,
        "input_map": {
            "taxable_interest": "L1",
            "ordinary_dividends": "L2",
            "rental_income": "L4a",
            "filing_status": "Status",
        },
        # See the 2024 Form 8960 entry for why line 5a is imported from the
        # 1040 rather than mapped from the gain naturals. The 2025 1040 splits
        # the capital-gain line, so the gain is on L7a here, not L7 — the same
        # year shift as L11 -> L11b for AGI.
        "fed_import_map": {"L11b": "L13", "L7a": "L5a"},
        "activation_naturals": [
            "short_term_capital_gains",
            "long_term_capital_gains",
        ],
        "output_map": {"L17": "niit"},
        "total_tax_key": "L17",
        "defaults": {
            "Entity": "Individual",
            "Sec6013g": "No",
            "Sec6013h": "No",
            "Sec1141_10g": "No",
        },
    },
]


QBI_THRESHOLDS = {
    2024: {"joint": 383_900.0, "other": 191_950.0},
    2025: {"joint": 394_600.0, "other": 197_300.0},
}
"""Form 8995-A taxable income thresholds, by year and filing status kind."""


REFUSED_RETURNS = {
    (OTSState.MI, year): (
        "OTS Michigan applies no personal exemption: tenforty's MI_1040 map "
        "passes no exemption count, so MI-1040 line 9a ($5,600 per exemption "
        "in 2024, $5,800 in 2025, for the filer, the spouse and each dependent) "
        "is zero for every return (tenforty-r91.10)"
    )
    for year in (2024, 2025)
}
"""Returns OTS covers but computes wrongly for every caller, refused until fixed."""

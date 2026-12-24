"""Shared resolved line names for the 2026 Schedule SE fixture sets."""

LINES = {
    "SE_L4a": "us_schedule_se_L4a_adjusted_se_earnings",
    "SE_L6": "us_schedule_se_L6_se_earnings_subject_to_tax",
    "SE_L9": "us_schedule_se_L9_remaining_wage_base",
    "SE_L10": "us_schedule_se_L10_ss_tax",
    "SE_L11": "us_schedule_se_L11_medicare_tax",
    "SE_L12": "us_schedule_se_L12_se_tax",
    "SE_L13": "us_schedule_se_L13_se_tax_deduction",
    "S1_L3": "us_schedule_1_L3_business",
    "S1_L10": "us_schedule_1_L10_other_income",
    "S1_L15": "us_schedule_se_L13_se_tax_deduction",
    "S1_L26": "us_schedule_1_L26_adjustments",
    "F8959_L4": "us_form_8959_L4_total_medicare_wages",
    "F8959_L12": "us_form_8959_L12_additional_medicare_wages_rrta",
    "F8959_L13": "us_form_8959_L13_se_income",
    "F8959_L14": "us_form_8959_L14_threshold_se",
    "F8959_L16": "us_form_8959_L16_remaining_threshold",
    "F8959_L17": "us_form_8959_L17_se_subject_to_tax",
    "F8959_L18": "us_form_8959_L18_additional_medicare_se",
    "S2_L3": "us_schedule_2_L3_additional_tax",
    "S2_L15": "us_schedule_2_L15_subtotal",
    "S2_L17d": "us_schedule_2_L17d_medicare_total",
    "S2_L20": "us_schedule_2_L20_subtotal_two",
    "S2_L21": "us_schedule_2_L21_other_taxes",
    "TI_before_QBI": "se_scope_Before",
    **{
        f"F6251_L{k}": f"us_form_6251_A{k}" for k in ("1a", "1b", 4, 5, 6, 7, 9, 10, 11)
    },
    "F1040_L9": "wages_L9_income",
    "F1040_L11a": "us_1040_L11a_agi",
    "F1040_L12e": "wages_L12e_deduction",
    "F1040_L13b": "se_scope_Supplied",
    "F1040_L14": "us_1040_L14_deductions",
    "F1040_L15": "us_1040_L15_taxable_income",
    "F1040_L16": "us_1040_L16_ordinary_tax",
    "F1040_L17": "us_1040_L17_additional_income_tax",
    "F1040_L18": "us_1040_L18_tax_before_credits",
    "F1040_L22": "us_1040_L22_tax_after_credits",
    "F1040_L23": "us_schedule_2_L21_other_taxes",
}

# Imported lines resolve to their producer. Schedule SE skips 8b through
# 10 at the wage base. No assertion treats an uncompleted line as zero.
MIXED_LINES = {
    **LINES,
    "SE_L8a": "us_schedule_se_L8a_w2_ss_wages",
    "F1040_L1a": "wages_L1a_wages",
    "F8959_L1": "wages_Medicare",
    "F8959_L6": "us_form_8959_L6_excess_wages",
    "F8959_L7": "us_form_8959_L7_additional_medicare_wages",
    "F8959_L15": "us_form_8959_L4_total_medicare_wages",
    "S2_L4": LINES["SE_L12"],
    "S2_L11": LINES["F8959_L18"],
    "S2_L17b": LINES["F8959_L12"],
}

"""Shared 2026 ordinary-return output names, including folded transfers."""


def _lines(prefix, nodes):
    return {prefix + k: v for k, v in nodes.items()}


NODES = {
    **_lines(
        "f1040_",
        {
            "1a": "wages_L1a_wages",
            "1z": "wages_L1z_earned",
            "2a": "wages_L2a_exempt_interest",
            "2b": "wages_L2b_interest",
            "3a": "wages_L3a_qualified",
            "3b": "wages_L3b_dividends",
            "8": "us_schedule_1_L10_other_income",
            "9": "wages_L9_income",
            "10": "us_schedule_1_L26_adjustments",
            "11a": "us_1040_L11a_agi",
            "11b": "us_1040_L11a_agi",
            "12d_boxes": "wages_L12d_boxes",
            "12e": "wages_L12e_deduction",
            "12f": "us_1040_L12f_charity",
            "13a": "us_schedule_1a_L44_additional",
            "13b": "us_form_8995_Applied",
            "14": "us_1040_L14_deductions",
            "15": "us_1040_L15_taxable_income",
            "16": "us_1040_L16_ordinary_tax",
            "17": "us_1040_L17_additional_income_tax",
            "18": "us_1040_L18_tax_before_credits",
            "19": "us_form_8812_L14_credit",
            "20": "us_schedule_3_L8_credits",
            "21": "us_1040_L21_credits",
            "22": "us_1040_L22_tax_after_credits",
            "23": "us_schedule_2_L21_other_taxes",
        },
    ),
    **_lines(
        "s1_",
        {
            "3": "us_schedule_1_L3_business",
            "5": "us_schedule_1_L5_rental",
            "8z": "us_schedule_1_L8z_other",
            "9": "us_schedule_1_L9_total_other",
            "10": "us_schedule_1_L10_other_income",
            "15": "us_schedule_1_L15_half_se",
            "26": "us_schedule_1_L26_adjustments",
        },
    ),
    **_lines(
        "s2_",
        {
            "2": "us_form_6251_A11",
            "3": "us_schedule_2_L3_additional_tax",
            "4": "us_schedule_2_L4_se_tax",
            "11": "us_form_8959_L18_additional_medicare_se",
            "15": "us_schedule_2_L15_subtotal",
            "17b": "us_form_8959_L12_additional_medicare_wages_rrta",
            "17d": "us_schedule_2_L17d_medicare_total",
            "20": "us_schedule_2_L20_subtotal_two",
            "21": "us_schedule_2_L21_other_taxes",
        },
    ),
    **{
        "f6251_" + line: "us_form_6251_A" + line
        for line in "1a 1b 4 5 6 7 9 10 11".split()
    },
    "f6251_2a": "wages_L12e_deduction",
    "f8959_1": "wages_Medicare",
    "f8959_15": "us_form_8959_L4_total_medicare_wages",
    **{
        "f8959_" + key.split("_")[0]: "us_form_8959_L" + key
        for key in "2_unreported_tips 3_wages_8919 4_total_medicare_wages 5_threshold 6_excess_wages 7_additional_medicare_wages 8_rrta_compensation 9_threshold_rrta 10_excess_rrta 11_additional_medicare_rrta 12_additional_medicare_wages_rrta 13_se_income 14_threshold_se 16_remaining_threshold 17_se_subject_to_tax 18_additional_medicare_se".split()
    },
    **{
        "s1a_" + key.split("_")[0]: "us_schedule_1a_L" + key
        for key in "3_magi 9_tips_cap 13_tips_steps 14_tips_reduction 15_tips 21_overtime_cap 25_overtime_steps 26_overtime_reduction 27_overtime 30_vehicle_cap 34_vehicle_steps 35_vehicle_reduction 36_vehicle 40_senior_reduction 41_per_senior 42a_filer 42b_spouse 43_senior 44_additional".split()
    },
    "s1a_1": "us_1040_L11a_agi",
    **{
        "schb_" + key[0]: "us_schedule_b_L" + key
        for key in "2_total_interest 3_excluded 4_taxable_interest 6_dividends".split()
    },
}

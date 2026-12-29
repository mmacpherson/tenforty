"""Shared 2026 ordinary-return output names, including folded transfers."""

from decimal import Decimal

from tests.fixtures.development_preparation import OrdinaryFacts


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
    "f6251_4_before_mfs_addback": "us_form_6251_Before",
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

STATUS = dict(
    S="Single", J="Married/Joint", M="Married/Sep", Q="Widow(er)", H="Head_of_House"
)


def ordinary_request(loaded, row):
    """Translate the common W-2 and age columns to private household facts."""
    status = STATUS[row.get("status") or row["filing_status"]]

    def amount(name):
        return Decimal(row.get(name) or "0")

    def aged(person):
        dob = row.get(person + "_dob")
        return bool(dob and dob < "1962-01-02")

    def boxes(key):
        return [Decimal(v) for v in row.get(key, row["W"]).split("|")]

    args = dict(
        year=2026,
        filing_status=status,
        w2_income=amount("W"),
        eitc_eligible=False,
        rental_income=amount("rental_income"),
        schedule_1_income=amount("schedule_1_8z"),
        taxable_interest=amount("taxable_interest"),
        ordinary_dividends=amount("ordinary_dividends"),
        tax_exempt_interest=amount("tax_exempt_interest"),
        qualified_tips=amount("tips") or amount("tips_in_W"),
        qualified_overtime=amount("overtime") or amount("overtime_in_W"),
        vehicle_loan_interest=amount("car_interest"),
        filer_65_or_older=aged("filer"),
        spouse_65_or_older=aged("spouse"),
        filer_blind=row.get("filer_blind") == "1",
        spouse_blind=row.get("spouse_blind") == "1",
    )
    confirmations = dict.fromkeys(
        loaded.coverage["ordinary_income"]["confirmations"], True
    )
    if status == "Married/Sep":
        confirmations["SpouseNotItemizing"] = True
        if args["spouse_65_or_older"] or args["spouse_blind"]:
            confirmations["SpouseNoGrossIncomeNotFilingNotClaimable"] = True
    joint = status == "Married/Joint"
    return OrdinaryFacts(
        confirmations,
        boxes("w2_box5")[0],
        [*boxes("w2_box1"), 0][1] if joint else None,
        [*boxes("w2_box5"), 0][1] if joint else None,
    ), args


INVESTMENT = {
    "f8960_1": NODES["f1040_2b"],
    "f8960_2": NODES["f1040_3b"],
    "f8960_4a": NODES["s1_5"],
    "f8960_4c": NODES["s1_5"],
    "f8960_8": "us_form_8960_L8_net",
    "f8960_12": "us_form_8960_L12_investment",
    "f8960_13": NODES["f1040_11a"],
    "f8960_14": "us_form_8960_L14_threshold",
    "f8960_15": "us_form_8960_L15_excess",
    "f8960_16": "us_form_8960_L16_base",
    "f8960_17": "us_form_8960_L17_tax",
    "s2_6": "us_form_8960_L17_tax",
}
AGE = {
    "f1040_12d_box_count": NODES["f1040_12d_boxes"],
    "schr_10": "us_schedule_r_L10_initial",
    "schr_12": "us_schedule_r_L10_initial",
    "schr_14": NODES["f1040_11a"],
    "schr_15": "us_schedule_r_L15_threshold",
    "schr_16": "us_schedule_r_L16_excess",
    "schr_17": "us_schedule_r_L17_half",
    "schr_18": "us_schedule_r_L18_reduction",
    "schr_19": "us_schedule_r_L19_balance",
    "schr_20": "us_schedule_r_L20_credit",
    "schr_21": "us_schedule_r_L21_limit",
    "schr_22": "us_schedule_r_L22_allowed",
    "clw_1": NODES["f1040_18"],
    "clw_3": "us_schedule_r_L21_limit",
    "s3_6d": "us_schedule_r_L22_allowed",
    "s3_7": "us_schedule_r_L22_allowed",
    "s3_8": NODES["f1040_20"],
    "s2_1a": "us_schedule_2_L1a_repayment",
    "s2_1z": "us_schedule_2_L1a_repayment",
}


ITEMIZED = {
    **NODES,
    "f1040_12e": "us_schedule_a_Applied",
    "f1040_24a": "us_1040_L24a_total_tax",
    "f6251_2a": "us_schedule_a_AddBack",
    "f6251_2i": "us_form_6251_A2i",
    "f6251_4_before_mfs": "us_form_6251_Before",
    "s2_1z": "us_schedule_2_L1a_repayment",
    "sa_5a": "us_schedule_a_L5d_paid",
    "sa_5d": "us_schedule_a_L5d_paid",
    "sa_5e": "us_schedule_a_L5e_allowed",
    "sa_7": "us_schedule_a_L5e_allowed",
    "sa_18": "us_schedule_a_L18_itemized",
    "sw_2": NODES["f1040_11b"],
    "sw_4": NODES["f1040_11b"],
    **{f"sw_{n}": f"us_schedule_a_SW{n}" for n in (1, 5, 6, 7, 8, 9)},
    "sw_10": "us_schedule_a_L5e_allowed",
    "idw_1": "us_schedule_a_L18_itemized",
    "idw_2": NODES["f1040_11b"],
    "idw_3": "us_schedule_a_IDW3",
    "idw_4": "us_schedule_a_IDW4",
    "f6251_3": "us_schedule_a_Difference",
    "overall_screen_amount": "us_schedule_a_IDW4",
    "idw_5": "us_schedule_a_IDW5",
    "std_ded_amount": "us_schedule_a_Standard",
    "sd_amount": "us_schedule_a_Standard",
    "itemized_before_limit": "us_schedule_a_L18_itemized",
    "itemized_before_overall": "us_schedule_a_L18_itemized",
}

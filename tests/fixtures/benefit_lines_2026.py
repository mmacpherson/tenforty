"""Shared exact graph outputs for 2026 benefit and family evidence."""

from tests.fixtures.business_lines_2026 import phase_in_lines
from tests.fixtures.child_lines_2026 import child_lines
from tests.fixtures.ordinary_lines_2026 import AGE


def _names():
    names = phase_in_lines() | AGE | child_lines()
    names.update(
        f1040_28="refunds_L28_actc",
        schC_l31="us_schedule_1_FirstBusiness",
        f1040_4a="wages_GrossIRA",
        f1040_4b="wages_L4b_taxable_ira",
        f1040_5a="wages_GrossPension",
        f1040_5b="wages_L5b_taxable_pension",
        f1040_6a="wages_L6a_benefits",
        f1040_6b="wages_L6b_taxable_benefits",
        s1_7="us_schedule_1_L7_unemployment",
        std_deduction="us_schedule_a_Standard",
        s1a_39="us_schedule_1a_L39_senior_excess",
        schr_13a="us_schedule_r_L13a_untaxed",
        schr_13c="us_schedule_r_L13a_untaxed",
        clw_2="us_schedule_3_L2_care",
        f8960_4a="us_form_8960_L4a_combined",
        f8960_4b="us_form_8960_L4b_excluded",
        s8812_clwA_l1=names["f1040_18"],
        s8812_clwA_l2=names["f1040_20"],
        s8812_clwA_l3=names["s8812_13"],
        ssb_l1="wages_L6a_benefits",
        ssb_l4="wages_L2a_exempt_interest",
        ssb_l6="us_schedule_1_L26_adjustments",
        ssb_l18="wages_L6b_taxable_benefits",
        pub915_ws1_l19="wages_L6b_taxable_benefits",
    )
    for line in (2, 3, 5, *range(7, 18)):
        names[f"ssb_l{line}"] = f"wages_SS{line}"
    return names


NAMES = _names()

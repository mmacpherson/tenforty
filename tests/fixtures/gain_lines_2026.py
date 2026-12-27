"""Shared 2026 preferential income and AMT line bindings."""

from tests.fixtures.ordinary_lines_2026 import INVESTMENT, ITEMIZED

# Transfers folded into their source nodes under equal basis and no 4952 election.
LINES = {
    **ITEMIZED,
    **INVESTMENT,
    "std_amount": "us_schedule_a_Standard",
    "sa_18_screen_measure": ITEMIZED["idw_4"],
    "idw_3": ITEMIZED["f1040_13a"],
    "f6251_3_houseboat_interest": ITEMIZED["f6251_3"],
    "s1a_37": ITEMIZED["f1040_11b"],
    "itemized_before_s68": ITEMIZED["sa_18"],
    "itemized_after_s68": ITEMIZED["sa_18"],
    "sb_6": "us_schedule_b_L6_dividends",
    **{
        "sd_" + name.split("_")[0]: "us_schedule_d_L" + name
        for name in "7_short 15_long 16_net 17_both_gains 18_collectibles 19_unrecaptured 20_no_special 21_loss 22_has_qualified".split()
    },
    "f1040_7a": "us_schedule_d_Allowed",
    "f8960_5a": "us_schedule_d_Allowed",
    "f8960_5d": "us_schedule_d_Allowed",
    **{f"qdcgtw_{i}": f"us_1040_Q{i}" for i in range(2, 26)},
    "qdcgtw_1": ITEMIZED["f1040_15"],
    "qdcgtw_11": "us_1040_Q9",
    "qdcgtw_24": "us_1040_Ordinary",
    **{f"sdtw_{i}": f"us_1040_D{i}" for i in range(11, 48)},
    "sdtw_1": ITEMIZED["f1040_15"],
    "sdtw_37": ITEMIZED["f1040_15"],
    "sdtw_46": "us_1040_Ordinary",
    **{
        f"sdtw_{i}": f"us_1040_Q{q}"
        for i, q in [
            (7, 3),
            (9, 3),
            (10, 4),
            (15, 6),
            (16, 7),
            (18, 5),
            (26, 13),
            (27, 14),
        ]
    },
    **{f"f6251_{i}": f"us_form_6251_A{i}" for i in range(13, 41)},
    "qdcgtw_2": ITEMIZED["f1040_3a"],
    "sdtw_2": ITEMIZED["f1040_3a"],
    "sdtw_6": ITEMIZED["f1040_3a"],
    "f6251_14": "us_schedule_d_L19_unrecaptured",
    "regular_tax_all_ti": "us_1040_Ordinary",
    "ordinary_rate_tax": "us_1040_Ordinary",
    "ord_tax_on_15": "us_1040_Ordinary",
    "f6251_flat_26_28": "us_form_6251_A39",
    "f6251_12": ITEMIZED["f6251_6"],
    "f6251_26": "us_form_6251_A21",
    "f6251_4_after": ITEMIZED["f6251_4"],
    **{
        "f6251_4_" + k: "us_form_6251_Before"
        for k in ("pre", "before", "pre_addback", "before_addback")
    },
}

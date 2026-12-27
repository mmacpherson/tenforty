"""Schedule 8812 graph lines shared by the private household tests."""


def child_lines():
    """Use actual line numbers including the provisional limit and earned income."""
    nodes = {
        "s8812_1": "us_1040_L11a_agi",
        "s8812_13": "us_form_8812_Limit_worksheet_a",
    }
    for line, label in enumerate(
        (
            "modified",
            "children",
            "child_credit",
            "others",
            "other_credit",
            "combined",
            "threshold",
            "excess",
            "reduction",
            "remaining",
        ),
        3,
    ):
        nodes[f"s8812_{line}"] = f"us_form_8812_L{line}_{label}"
    nodes["s8812_14"] = "us_form_8812_L14_credit"
    for line, label in zip(
        (
            "16a",
            "16b",
            "17",
            "18a",
            "19",
            "20",
            "21",
            "22",
            "23",
            "24",
            "25",
            "26",
            "27",
        ),
        (
            "unused",
            "cap",
            "available",
            "earned",
            "excess",
            "earned_credit",
            "withheld",
            "other",
            "taxes",
            "offset",
            "net",
            "larger",
            "additional",
        ),
        strict=True,
    ):
        nodes["s8812_" + line] = f"refunds_L{line}_{label}"
    nodes["s8812_18a"] = "refunds_ACTCEarned"
    return nodes

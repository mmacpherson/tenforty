"""Common owner and QBI worksheet bindings for independent 2026 fixtures."""

from decimal import Decimal
from fractions import Fraction

from tenforty import FederalItemized
from tests.fixtures.development_preparation import (
    BusinessPolicy,
    CombinedFacts,
    WageOwners,
)
from tests.fixtures.gain_lines_2026 import LINES
from tests.fixtures.ordinary_lines_2026 import NODES, STATUS
from tests.fixtures.se_lines_2026 import MIXED_LINES


def _se_nodes(letter, owner, form):
    lines = {
        key[4:]: name.replace("us_schedule_se_", form + "_")
        for key, name in MIXED_LINES.items()
        if key.startswith("SE_L")
    }
    lines.update({"2": owner, "3": owner, "4c": lines["4a"], "8d": lines["8a"]})
    return {"SE" + letter + "_" + k: v for k, v in lines.items()}


def business_nodes():
    """Map the original owner fixture columns to Schedule SE and 8995."""
    nodes = {}
    for group, prefix in (
        ("f1040_", "F1040_"),
        ("f6251_", "A_"),
        ("f8959_", "M_"),
        ("s1_", "S1_"),
        ("s2_", "S2_"),
    ):
        nodes.update(
            {
                prefix + k[len(group) :]: v
                for k, v in NODES.items()
                if k.startswith(group)
            }
        )
    nodes.update(_se_nodes("A", "us_schedule_1_FirstBusiness", "us_schedule_se"))
    nodes.update(_se_nodes("B", "us_schedule_1_SecondBusiness", "us_schedule_se_b"))
    for line in (
        "1i_filer",
        "1ii_spouse",
        "2_total",
        "4_positive",
        "5_component",
        "11_before",
        "13_taxable",
        "14_limit",
        "15_limited",
        "16_minimum",
        "17_deduction",
        "18_loss",
    ):
        nodes["PROV_8995_" + line.split("_")[0]] = "us_form_8995_L" + line
    nodes.update(
        QBI_A=nodes["PROV_8995_1i"],
        QBI_B=nodes["PROV_8995_1ii"],
        PROV_8995_10=nodes["PROV_8995_5"],
        F1040_24a="us_1040_L24a_total_tax",
        F1040_24b="us_1040_L24b_form_1062",
        F1040_24c="us_1040_L24c_combined",
    )
    return nodes


def phase_in_request(loaded, row):
    """Build one private request from the high income column names."""
    joint = row["status"] == "J"
    itemized = row["mode"] != "Standard" or bool(
        Decimal(row["T"]) or Decimal(row.get("R", "0")) or Decimal(row.get("A", "0"))
    )
    gains = any(Decimal(row[k]) for k in ("LT", "ST", "QD"))
    coverage = loaded.coverage
    prefix = "preferential" if gains else "ordinary"
    policy = coverage[prefix + ("_itemized" if itemized else "_income")]
    ordinary = dict.fromkeys(policy["confirmations"], True)
    del ordinary["NoQBIOrCarryovers"]
    business = dict.fromkeys(coverage["business_extension"]["confirmations"], True)
    if not joint:
        business["CoveredWagesEqualCappedBox1"] = True
    if row["status"] == "M":
        ordinary[
            "SpouseItemizes"
            if row.get("spouse_itemizes") == "yes"
            else "SpouseNotItemizing"
        ] = True
    deductions = None
    if itemized:
        deductions = {k: ordinary.pop(k) for k in policy["deduction_confirmations"]}
    if Decimal(row.get("N", "0")) < 0:
        ordinary["SignedLine9Verified"] = True
    facts = CombinedFacts(
        WageOwners(
            Decimal(row["filer_box5"]),
            Decimal(row["spouse_box1"]) if joint else None,
            Decimal(row["spouse_box5"]) if joint else None,
        ),
        ordinary=ordinary,
        business=BusinessPolicy(business, bool(row["B"])),
        itemized=deductions,
        gains=dict.fromkeys(policy["gain_confirmations"], True) if gains else None,
    )
    args = dict(
        year=2026,
        filing_status=STATUS[row["status"]],
        eitc_eligible=False,
        w2_income=Decimal(row["W"]),
        taxable_interest=Decimal(row["I"]),
        ordinary_dividends=Decimal(row["O"]),
        qualified_dividends=Decimal(row["QD"]),
        long_term_capital_gains=Decimal(row["LT"]),
        short_term_capital_gains=Decimal(row["ST"]),
        incentive_stock_option_gains=Decimal(row["X"]),
        qbi_is_sstb=row["F_class"] == "SSTB",
        standard_or_itemized=row["mode"],
        state_and_local_taxes=Decimal(row["T"]),
        federal_itemized=FederalItemized(
            regular_tax=float(row["R"]), amt=float(row["A"])
        )
        if itemized
        else None,
    )
    if joint:
        args.update(
            filer_self_employment_income=Decimal(row["F"]),
            spouse_self_employment_income=Decimal(row["B"] or "0"),
            filer_social_security_wages=Decimal(row["filer_covered_wages"]),
            spouse_social_security_wages=Decimal(row["spouse_box3"]),
        )
    else:
        args["self_employment_income"] = Decimal(row["F"])
    return facts, args


def phase_in_lines():
    """Name the exposed worksheet cells shared by combined business cases."""
    names = LINES.copy()
    for k, v in business_nodes().items():
        if k.startswith("PROV_8995_"):
            line = k.removeprefix("PROV_8995_")
            names["f8995_" + line + ("_c" if line in ("1i", "1ii") else "")] = v
        elif k.startswith(("SEA_", "SEB_")):
            names[k.replace("SEA_", "seF_l").replace("SEB_", "seB_l")] = v
    names.update(
        active_qbi_for_minimum="us_form_8995_A2",
        stat_ti_before_qbi=names["f8995_11"],
        qbiF_after_attrib=names["f8995_1i_c"],
        qbiB_after_attrib=names["f8995_1ii_c"],
        f8995_12="us_form_8995_L12_net_capital_gain",
        ncg_199a="us_form_8995_L12_net_capital_gain",
        sa_total_pre68=names["sa_18"],
        stat_qbi_deduction=names["f8995_17"],
        **{
            f"f8995a_{n}": f"us_form_8995_A{n}"
            for n in (*range(2, 14), 19, *range(21, 27))
        },
    )
    # No patron adjustment, REIT, PTP or cooperative amounts.
    for line, source in {
        16: "a_13",
        17: "a_3",
        18: "a_10",
        20: "_11",
        27: "a_13",
        32: "a_13",
        33: "_11",
        34: "_12",
        35: "_13",
        36: "_14",
        37: "_15",
        39: "_15",
        40: "_16",
        41: "_17",
    }.items():
        names[f"f8995a_{line}"] = names["f8995" + source]
    return names


def phase_in_nodes(row):
    """Map populated worksheet cells and omit conflicting readings."""
    names = phase_in_lines()
    nodes = {}
    for k, v in row.items():
        if not v or k.startswith(("ALTmin_", "PROV_ALTmin_", "alt_")):
            continue
        key = (
            k.removeprefix("PROV_")
            .replace("sch2_", "s2_")
            .replace("qdcg_", "qdcgtw_")
            .replace("schA_", "sa_")
            .replace("saltws_l", "sw_")
        )
        if key in names:
            nodes[k] = names[key]
    return nodes


def cell_value(v):
    """Keep repeating ratios exact until the binary comparison."""
    if v in ("Yes", "No"):
        return int(v == "Yes")
    return float(Fraction(v))

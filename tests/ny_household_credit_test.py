"""Published NY household-credit rows; blind source archive: derivations/ny-2024-2025.md.

Expected values were transcribed from 2024/2025 IT-201-I p.12 before NY
implementation inspection. Federal AGI is a stipulated component input.
"""

import csv
import json
from functools import lru_cache
from pathlib import Path

import pytest

from tenforty.backends.graph import _load_resolved_graph
from tenforty.graphlib import FilingStatus, Graph, Runtime

pytestmark = pytest.mark.requires_graph
STATUS_TABLES = {
    "single": (1, 1),
    "married_joint": (2, 2),
    "head_of_household": (2, 1),
    "qualifying_widow": (2, 1),
}


@lru_cache
def _component_graph(year):
    data = json.loads(_load_resolved_graph(year).to_json())
    for node in data["nodes"].values():
        if node.get("name") == "us_1040_L11_agi":
            node["op"] = {"type": "input"}
            data["inputs"].append(node["id"])
    return Graph.from_json(json.dumps(data))


def _runtime(year, status, agi):
    graph = _component_graph(year)
    runtime = Runtime(graph, FilingStatus.from_str(status))
    for name in graph.input_names():
        if name.startswith("ny_it201_"):
            runtime.set(name, 0)
    runtime.set("us_1040_L11_agi", agi)
    return runtime


def _published_cases():
    path = (
        Path(__file__).parents[1]
        / "docs/validation/derivations/ny-2024-2025-household-credit.csv"
    )
    with path.open(encoding="utf-8") as source:
        rows = list(csv.DictReader(source))
    for status, (table, count) in STATUS_TABLES.items():
        for year in (2024, 2025):
            lower = None
            for row in rows:
                if int(row["year"]) != year or int(row["table"]) != table:
                    continue
                upper = int(row["upper"])
                expected = int(row[f"count{count}"])
                for agi in (-1000, 0, upper) if lower is None else (lower + 1, upper):
                    yield year, status, agi, expected
                lower = upper
            yield year, status, lower + 1, 0


@pytest.mark.parametrize("year,status,agi,expected", list(_published_cases()))
def test_published_household_rows_without_dependents(year, status, agi, expected):
    """IT-201-I p.12 tables1/2, no dependents, inclusive row ceilings."""
    runtime = _runtime(year, status, agi)
    assert runtime.eval("ny_it201_L40_household_credit") == expected


def _all_rows():
    path = (
        Path(__file__).parents[1]
        / "docs/validation/derivations/ny-2024-2025-household-credit.csv"
    )
    with path.open(encoding="utf-8") as source:
        return list(csv.DictReader(source))


def _dependent_cases():
    statuses = {
        "single": (1, 1),
        "married_joint": (2, 2),
        "head_of_household": (2, 1),
        "qualifying_widow": (2, 1),
        "married_separate": (3, 2),
    }
    rows = _all_rows()
    for index, row in enumerate(rows):
        year, table, upper = (int(row[key]) for key in ("year", "table", "upper"))
        next_row = next(
            (
                candidate
                for candidate in rows[index + 1 :]
                if int(candidate["year"]) == year and int(candidate["table"]) == table
            ),
            None,
        )
        for status, (status_table, base) in statuses.items():
            if table != status_table:
                continue
            for count in range(base, 13):
                for agi, source_row in (
                    (upper - 1, row),
                    (upper, row),
                    (upper + 1, next_row),
                ):
                    expected = 0
                    if source_row is not None:
                        column = "count1" if table == 1 else f"count{min(count, 7)}"
                        expected = int(source_row[column])
                        if table != 1 and count > 7:
                            expected += (count - 7) * int(source_row["over7"])
                    yield year, status, agi, count - base, expected


@pytest.mark.parametrize(
    "year,status,agi,dependents,expected", list(_dependent_cases())
)
def test_published_household_columns_and_over_seven(
    year, status, agi, dependents, expected
):
    """Published p.12 cells and p.13 note3, including literal Table3 increments."""
    spouse_agi = 1000 if status == "married_separate" else 0
    runtime = _runtime(year, status, agi - spouse_agi)
    if dependents:
        runtime.set("ny_it201_Dependents", dependents)
    if spouse_agi:
        runtime.set("ny_it201_HouseholdSpouseAgi", spouse_agi)
    assert runtime.eval("ny_it201_L40_household_credit") == expected


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize(
    "agi,spouse_agi,dependents,spouse_dependents,spouse_interest,expected",
    [
        (-1000, 0, 0, 0, 0, 53),
        (20_000, 12_000, 0, 0, 0, 13),
        (20_000.49, 12_000.49, 0, 0, 0, 13),
        (20_000.50, 12_000.50, 0, 0, 0, 0),
        (20_000, 12_001, 0, 0, 0, 0),
        (30_000, -10_000, 0, 0, 0, 38),
        (10_000, 10_000, 3, 4, 0, 91),
        (15_000, 20_000, 0, 0, 3000, 13),
    ],
)
def test_mfs_combines_both_returns(
    year, agi, spouse_agi, dependents, spouse_dependents, spouse_interest, expected
):
    """IT-201-I p.12 table3 and p.13 note4; raw graph inputs only."""
    runtime = _runtime(year, "married_separate", agi)
    runtime.set("ny_it201_HouseholdSpouseAgi", spouse_agi)
    runtime.set("ny_it201_Dependents", dependents)
    runtime.set("ny_it201_HouseholdSpouseDependents", spouse_dependents)
    runtime.set("ny_it201_HouseholdSpouseBuildAmericaBondInterest", spouse_interest)
    assert runtime.eval("ny_it201_L40_household_credit") == expected


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize("status", [*STATUS_TABLES, "married_separate"])
def test_claimable_filer_has_no_household_credit(year, status):
    """IT-201-I p.12 itemC Yes disqualifies every filing status."""
    runtime = _runtime(year, status, 5000)
    runtime.set("ny_it201_HouseholdClaimable", 1)
    assert runtime.eval("ny_it201_L40_household_credit") == 0


@pytest.mark.parametrize("year", [2024, 2025])
def test_build_america_bond_interest_is_removed_for_credit(year):
    """IT-201-I p.13 note1: AGI28001 minus included interest1 gives credit20."""
    runtime = _runtime(year, "single", 28_001)
    runtime.set("ny_it201_HouseholdBuildAmericaBondInterest", 1)
    assert runtime.eval("ny_it201_L40_household_credit") == 20


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize(
    "status,agi,expected",
    [
        ("single", 28_000.49, 20),
        ("single", 28_000.50, 0),
        ("married_joint", 32_000.49, 25),
        ("married_joint", 32_000.50, 0),
    ],
)
def test_credit_income_uses_whole_dollar_entries(year, status, agi, expected):
    """Non-blind source check: IT-201-I p.2 rounding before the p.12 row choice."""
    assert _runtime(year, status, agi).eval("ny_it201_L40_household_credit") == expected


@pytest.mark.parametrize("year", [2024, 2025])
def test_negative_half_spouse_entry_accepts_both_source_readings(year):
    """Independent derivation: negative-half-rounding-ny-or.md (A), R1/R2.

    The instructions do not settle negative ties. roundE currently chooses
    half up toward positive infinity; half away from zero is also permitted.
    """
    runtime = _runtime(year, "married_separate", 33_000)
    runtime.set("ny_it201_HouseholdSpouseAgi", -999.50)
    assert (
        runtime.eval("ny_it201_HouseholdAgi"),
        runtime.eval("ny_it201_L40_household_credit"),
    ) in {(32_001, 0), (32_000, 13)}


@pytest.mark.parametrize("year", [2024, 2025])
def test_mfs_raw_zip_uses_printed_over_seven_increment(year):
    """Published table3: count9 at20000/28000 gives75+2*8=91/35+2*3=41."""
    graph = _component_graph(year)
    inputs = {
        name: [0.0, 0.0] for name in graph.input_names() if name.startswith("ny_it201_")
    }
    inputs.update(
        {
            "us_1040_L11_agi": [20_000.0, 28_000.0],
            "ny_it201_Dependents": [3.0, 3.0],
            "ny_it201_HouseholdSpouseDependents": [4.0, 4.0],
        }
    )
    _, _, outputs = graph.eval_scenarios_zip(
        inputs, ["married_separate"] * 2, ["ny_it201_L40_household_credit"]
    )
    assert outputs["ny_it201_L40_household_credit"] == [91, 41]


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize("gross,expected", [(10, 0), (45, 0), (100, 55)])
def test_household_credit_is_nonrefundable(year, gross, expected):
    """IT-201 line44 floors stipulated line39 gross minus table1 credit45 at0."""
    data = json.loads(_component_graph(year).to_json())
    for node in data["nodes"].values():
        if node.get("name") == "ny_it201_L39_ny_bracket_tax":
            node["op"] = {"type": "input"}
            data["inputs"].append(node["id"])
    runtime = Runtime(
        Graph.from_json(json.dumps(data)), FilingStatus.from_str("single")
    )
    runtime.set("us_1040_L11_agi", 9000)
    runtime.set("ny_it201_L39_ny_bracket_tax", gross)
    assert runtime.eval("ny_it201_L40_household_credit") == 45
    assert runtime.eval("ny_it201_L46_ny_total_state_tax") == expected


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize("dependents,expected", [(0, 25), (2, 35)])
def test_total_dependents_lower_directly_to_household_credit(
    year, dependents, expected
):
    """Published table2 atAGI30000 counts2/4 give25/35, independent of federalCTC."""
    from tenforty.backends.graph import GraphBackend
    from tenforty.models import TaxReturnInput

    evaluator, _ = GraphBackend()._create_evaluator(
        TaxReturnInput(
            year=year,
            state="NY",
            filing_status="Married/Joint",
            w2_income=30_000,
            num_dependents=dependents,
        )
    )
    assert evaluator.eval("ny_it201_L40_household_credit") == expected


SEPARATE_ASSUMPTION = "ny.household_credit.separate_spouse_not_supplied"


def _separate(year, **kwargs):
    from tenforty import evaluate_return

    return evaluate_return(
        year=year,
        state="NY",
        filing_status="Married/Sep",
        w2_income=12_000,
        backend="graph",
        **kwargs,
    )


@pytest.mark.parametrize("year", [2024, 2025])
def test_natural_mfs_without_spouse_facts_claims_no_credit_and_says_so(year):
    """Without the spouse's AGI and dependents, line 40 is 0 and reported."""
    from tenforty import state_facts

    result = _separate(year)
    assert SEPARATE_ASSUMPTION in {a.id for a in result.assumptions}
    supplied = _separate(
        year,
        state_facts=state_facts.NY(spouse_federal_agi=2_000, spouse_dependents=0),
    )
    assert SEPARATE_ASSUMPTION not in {a.id for a in supplied.assumptions}
    assert result.state_total_tax - supplied.state_total_tax == _published_table_3(
        year, 14_000, 2
    )


def _published_table_3(year, combined_agi, count):
    for row in _all_rows():
        if int(row["year"]) == year and int(row["table"]) == 3:
            if combined_agi <= int(row["upper"]):
                return int(row[f"count{count}"])
    return 0


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize(
    "facts", [{"spouse_federal_agi": 2_000}, {"spouse_dependents": 1}]
)
def test_natural_mfs_spouse_facts_come_together(year, facts):
    """One spouse fact without the other is refused."""
    from tenforty import state_facts
    from tenforty.models import UnsupportedInputError

    with pytest.raises(UnsupportedInputError, match="together, or neither"):
        _separate(year, state_facts=state_facts.NY(**facts))


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize(
    "agi,adjustment,nodes,expected",
    [
        (
            20_000,
            100_000,
            ("ny_it201_TaxableExemptInterest", "us_1040_L2a_tax_exempt_interest"),
            45,
        ),
        (50_000, 30_000, ("ny_it201_L26_ny_sub_gov_pensions",), 0),
    ],
)
def test_household_credit_uses_federal_not_new_york_agi(
    year, agi, adjustment, nodes, expected
):
    """IT-201-I p.13 note1 uses federal line19 despite NY additions/subtractions."""
    runtime = _runtime(year, "single", agi)
    for node in nodes:
        runtime.set(node, adjustment)
    assert runtime.eval("ny_it201_L20_ny_addition_interest") == (
        adjustment if "ny_it201_TaxableExemptInterest" in nodes else 0
    )
    assert runtime.eval("ny_it201_L40_household_credit") == expected


# Whole W-2-only returns on every household credit row ceiling. Independent
# derivation: docs/validation/derivations/ny-household-credit-boundaries.md,
# from IT-201-I p.11 (standard deduction), p.12 (tables 1-3, "is over: but not
# over") and the published NYS tax table rows. Each tuple: status, dependents,
# wages, line 38, tax table row's tax (line 39), line 40, line 46.
CEILING_RETURNS = [
    ("Single", 0, 20_000, 12_000, 501, 45, 456),
    ("Single", 0, 25_000, 17_000, 772, 40, 732),
    ("Single", 0, 28_000, 20_000, 937, 20, 917),
    ("Married/Joint", 0, 20_000, 3_950, 159, 75, 84),
    ("Married/Joint", 0, 22_000, 5_950, 239, 70, 169),
    ("Married/Joint", 0, 25_000, 8_950, 359, 60, 299),
    ("Married/Joint", 0, 28_000, 11_950, 479, 45, 434),
    ("Married/Joint", 0, 32_000, 15_950, 639, 25, 614),
    ("Head_of_House", 1, 20_000, 7_800, 313, 75, 238),
    ("Head_of_House", 1, 22_000, 9_800, 393, 70, 323),
    ("Head_of_House", 1, 25_000, 12_800, 513, 60, 453),
    ("Head_of_House", 1, 28_000, 15_800, 648, 45, 603),
    ("Head_of_House", 1, 32_000, 19_800, 844, 25, 819),
    ("Widow(er)", 1, 20_000, 2_950, 119, 75, 44),
    ("Widow(er)", 1, 22_000, 4_950, 199, 70, 129),
    ("Widow(er)", 1, 25_000, 7_950, 319, 60, 259),
    ("Widow(er)", 1, 28_000, 10_950, 439, 45, 394),
    ("Widow(er)", 1, 32_000, 14_950, 599, 25, 574),
    ("Married/Sep", 0, 20_000, 12_000, 501, 38, 463),
    ("Married/Sep", 0, 22_000, 14_000, 607, 35, 572),
    ("Married/Sep", 0, 25_000, 17_000, 772, 30, 742),
    ("Married/Sep", 0, 28_000, 20_000, 937, 23, 914),
    ("Married/Sep", 0, 32_000, 24_000, 1_157, 13, 1_144),
]

# The $5,000, $6,000 and $7,000 ceilings leave no taxable income on a
# W-2-only return, so a New York public employee's 414(h) contributions (line
# 21) raise New York AGI while federal AGI, which picks the row, stays at the
# ceiling. Each tuple: status, wages, 414(h), line 38, line 39, line 40, line 46.
LOW_CEILING_RETURNS = [
    ("Single", 5_000, 10_000, 7_000, 281, 75, 206),
    ("Single", 6_000, 10_000, 8_000, 321, 60, 261),
    ("Single", 7_000, 10_000, 9_000, 364, 50, 314),
    ("Married/Joint", 5_000, 20_000, 8_950, 359, 105, 254),
    ("Married/Joint", 6_000, 20_000, 9_950, 399, 90, 309),
    ("Married/Joint", 7_000, 20_000, 10_950, 439, 80, 359),
    ("Married/Sep", 5_000, 10_000, 7_000, 281, 53, 228),
    ("Married/Sep", 6_000, 10_000, 8_000, 321, 45, 276),
    ("Married/Sep", 7_000, 10_000, 9_000, 364, 40, 324),
]


def _graph_return(year, status, wages, dependents=0, contributions=None):
    from tenforty import evaluate_return, state_facts

    facts = {}
    if status == "Married/Sep":
        facts.update(spouse_federal_agi=0, spouse_dependents=0)
    if contributions is not None:
        facts["public_employee_414h_contributions"] = contributions
    return evaluate_return(
        year=year,
        state="NY",
        filing_status=status,
        w2_income=wages,
        num_dependents=dependents,
        backend="graph",
        state_facts=state_facts.NY(**facts) if facts else None,
    )


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize(
    "status,dependents,wages,line_38,line_39,line_40,line_46", CEILING_RETURNS
)
def test_whole_return_on_each_row_ceiling(
    year, status, dependents, wages, line_38, line_39, line_40, line_46
):
    """Federal AGI on a row's ceiling takes that row: line 46 = line 39 - line 40.

    Married/Sep has a spouse with $0 federal AGI and no dependents, so the
    table 3 income is the filer's and the household is two.
    """
    assert line_39 - line_40 == line_46
    result = _graph_return(year, status, wages, dependents)
    assert result.state_taxable_income == line_38
    assert result.state_total_tax == line_46


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize(
    "status,wages,contributions,line_38,line_39,line_40,line_46",
    LOW_CEILING_RETURNS,
)
def test_whole_return_on_each_low_row_ceiling(
    year, status, wages, contributions, line_38, line_39, line_40, line_46
):
    """Federal AGI of $5,000, $6,000 or $7,000 takes the row ending there."""
    assert line_39 - line_40 == line_46
    result = _graph_return(year, status, wages, contributions=contributions)
    assert result.state_taxable_income == line_38
    assert result.state_total_tax == line_46


# Whole married-filing-separately returns inside table 3 cells whose printed
# amount is a rounded half of table 2's. Independent derivation:
# docs/validation/derivations/ny-household-credit-table-3.md, from IT-201-I
# p.11 (standard deduction), p.12 (table 3), p.13 (notes 3-5) and the published
# NYS tax table rows. The spouse's federal AGI is $0, so the household is two
# plus the spouse's dependents. Each tuple: wages, 414(h), spouse's dependents,
# line 38, line 39, line 40, line 46.
TABLE_3_RETURNS = [
    (4_000, 10_000, 1, 6_000, 241, 60, 181),
    (5_500, 10_000, 0, 7_500, 301, 45, 256),
    (6_500, 9_000, 2, 7_500, 301, 55, 246),
    (13_000, None, 3, 5_000, 201, 60, 141),
    (26_500, None, 5, 18_500, 854, 35, 819),
    (30_000, None, 7, 22_000, 1_047, 31, 1_016),
    (21_000, None, 2, 13_000, 554, 45, 509),
]


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize(
    "wages,contributions,spouse_dependents,line_38,line_39,line_40,line_46",
    TABLE_3_RETURNS,
)
def test_whole_separate_return_takes_the_printed_table_3_amount(
    year, wages, contributions, spouse_dependents, line_38, line_39, line_40, line_46
):
    """Table 3 prints rounded whole dollars, with $8/$5/$3 a person over seven."""
    from tenforty import evaluate_return, state_facts

    assert line_39 - line_40 == line_46
    facts = {"spouse_federal_agi": 0, "spouse_dependents": spouse_dependents}
    if contributions is not None:
        facts["public_employee_414h_contributions"] = contributions
    result = evaluate_return(
        year=year,
        state="NY",
        filing_status="Married/Sep",
        w2_income=wages,
        backend="graph",
        state_facts=state_facts.NY(**facts),
    )
    assert result.state_taxable_income == line_38
    assert result.state_total_tax == line_46

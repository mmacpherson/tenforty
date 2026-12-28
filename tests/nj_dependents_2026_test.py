"""Independent NJ-1040 dependents. See states/nj-2026/dependents/evidence.md."""

import csv
import hashlib
import re
from dataclasses import replace
from decimal import Decimal

import pytest

from tests.development_runner import DevelopmentRefusalError
from tests.fixtures.nj_dependents_2026 import Person, counts
from tests.nj_2026_test import FILE, LINES, STATUS, _evaluate

pytestmark = pytest.mark.requires_graph
SOURCE = FILE.parent / "dependents/cases.csv"
with SOURCE.open() as stream:
    ROWS = list(csv.DictReader(stream))


def _person(description):
    """Read household_inputs and the common support and no-aid stipulations."""

    def number(label):
        match = re.search(label + r" (\d+)", description)
        assert match, description
        return int(match[1])

    cost = "tuition+maintenance" in description
    paid = number(r"\(filer") if cost else 0
    total = number(r"tuition\+maintenance") if cost else 0
    return Person(
        relationship="parent" if ":parent" in description else "child",
        age=number("age"),
        income=number("gross income") if "gross income" in description else 0,
        nights=number("nights with filer"),
        released="release yes" in description,
        claimed_by_spouse="claimed by spouse" in description,
        college_months=number("student") if cost else 0,
        tuition_and_maintenance=total,
        paid_by_filer=paid,
        supported_by_filer=2 * paid > total
        if cost
        else "supported by filer" in description or ":parent" in description,
    )


def _request(row):
    federal, state = counts([_person(s) for s in row["household_inputs"].split(" | ")])
    status = row["filing_status"]
    wages = Decimal(row["filer_wages_box1_box16"])
    assert row["filer_age"] == "40"
    federal.update(
        year=2026,
        filing_status=STATUS[status],
        w2_income=wages,
        lived_with_spouse=True if status == "M" else None,
        eitc_eligible=status != "M",
    )
    state.update(box16=wages, Age62=False, Partner62=False)
    return federal, state


def test_source():
    """Check the original handover, including both exemption readings."""
    assert (
        hashlib.sha256(SOURCE.read_bytes()).hexdigest()
        == "f5cfdfeef6f0121174b260c7afed66ffaeec6c7e43f9a8293c2472fbf159cfca"
    )
    assert len(ROWS) == 136


@pytest.mark.parametrize("row", ROWS, ids=lambda r: r["id"])
def test_dependent_household(row):
    """Cells marked PROV_ check draft dependency logic only."""
    federal, state = _request(row)
    for name, key in (
        ("num_dependents", "fed_dependents_count"),
        ("num_ctc_dependents", "fed_ctc_child_count"),
        ("num_eitc_children", "fed_eic_qc_count"),
    ):
        if row[key]:
            actual = (
                min(3, federal[name]) if name == "num_eitc_children" else federal[name]
            )
            assert actual == int(row[key].removeprefix("PROV_"))
    assert state["OtherDependents"] == int(
        (row["fed_odc_count"] or "0").removeprefix("PROV_")
    )
    assert state["Students"] == int((row["nj_l12_count"] or "0").removeprefix("PROV_"))
    values = _evaluate(federal, state, lines=LINES | {"l65": "nj_1040_L65_child"})
    for line in (
        13,
        15,
        27,
        29,
        30,
        38,
        39,
        42,
        43,
        45,
        50,
        54,
        58,
        65,
        66,
        67,
        68,
        79,
        80,
    ):
        key = "l" + str(line)
        amount = row["nj_" + key]
        if amount:
            output = {
                67: "l67_tax_due",
                68: "l68_overpayment",
                79: "l67_tax_due",
                80: "l68_overpayment",
            }.get(line, key)
            assert values[output] == float(amount.removeprefix("PROV_")), key
    if row["fed_eic_amount"]:
        assert values["fed_eic"] == float(row["fed_eic_amount"].removeprefix("PROV_"))


@pytest.mark.parametrize("field", ["nights", "released"])
def test_custody_requires_facts(field):
    """Missing custody facts can change the exemption even at constant EIC."""
    p = _person(
        next(r["household_inputs"] for r in ROWS if r["id"] == "G5-REL-CUST-REL")
    )
    with pytest.raises(DevelopmentRefusalError) as error:
        counts([replace(p, **{field: None})])
    assert error.value.field == field


@pytest.mark.parametrize(
    "field", ["OtherDependents", "Students", "UnderSix", "num_eitc_children"]
)
def test_separate_dependent_facts(field):
    """Missing NJ counts and EIC residence cannot be inferred from CTC."""
    federal, state = _request(next(r for r in ROWS if r["id"] == "G5-AGE-17"))
    del (federal if field in federal else state)[field]
    with pytest.raises(DevelopmentRefusalError) as error:
        _evaluate(federal, state)
    assert error.value.field == field

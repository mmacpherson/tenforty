"""Filers who can be claimed as a dependent, federal 2018-2025, against independent returns.

Every expected value comes from tests/fixtures/claimable-dependent/cases.csv,
copied unchanged from an independent derivation made from IRS publications
only (no tenforty code or output); tests/fixtures/claimable-dependent/evidence.md
names the sources and evidence kinds. Each row is an independent derivation
from the Standard Deduction Worksheet for Dependents; a nonzero tax is a
published Tax Table row.

Lines compared: AGI (Form 1040 line 11), the standard deduction (line 12,
observed as AGI - taxable income - the QBI deduction - the 2025 Schedule 1-A
deduction, which these returns alone take, and only while taxable income is
positive; at zero taxable income the deduction must cover that difference),
the QBI deduction, taxable income, the Tax Table tax, self-employment tax and
total tax (line 24).

Tolerance, from the evidence's rounding: wages, interest, worksheet amounts
and Tax Table rows are whole dollars, so rows without self-employment income
are compared within half a cent (abs=0.005). On the self-employment rows the
derivation rounds each multiplied Schedule SE and Form 8995 line to the cent
(half up) where the engines carry them unrounded: Schedule SE lines 10 and 11
are each within half a cent, so line 12 (SE tax), line 13 (its deductible
half), AGI, earned income and the worksheet deduction are within a cent
(abs=0.01), and the QBI deduction and taxable income, which add Form 8995's
own rounding to those, within three cents (abs=0.03). The tax is a Tax Table
row and is compared within half a cent on every row: the evidence checked
that the other rounding leaves each of these taxable incomes in its row.

Rows where Form 8615 may apply (``form_8615_may_apply=yes``) have no tax in
the evidence: they assert the federal.form_8615.not_applied record and
nothing about tax. The 16 joint rows marked CONFLICT are the worksheet's
arithmetic for a joint return with tax, where the dependency claim is
normally unavailable: they are computed and assert the
federal.dependent_filer.joint_return_with_tax record.

Engines: the graph backend serves 2024-2025. OTS has no worksheet: on the
public route (2018-2023) and the tests' reference entry (2024-2025) it
refuses a claimable row whose worksheet amount is below the basic amount
(line 4a < line 3) and must reproduce every other row.
"""

from __future__ import annotations

import csv
import hashlib
from pathlib import Path

import pytest

import tenforty
from tenforty import UnsupportedInputError, state_facts
from tests.fixtures import ots_reference

FIXTURE = Path(__file__).parent / "fixtures" / "claimable-dependent"
CASES_PATH = FIXTURE / "cases.csv"
DERIVATION_CRLF_SHA256 = (
    "142055f65a27765144719d6e18e44eebbdff2b4f7739e5df877ce438b71cbe53"
)
"""The derivation's file as written, with CRLF line endings (evidence.md)."""
COMMITTED_LF_SHA256 = "fb0c2c66724794b90ed4c8da81b985067c22502a820ca14c1f4a8897c21643da"
"""The same bytes with LF line endings, as the repository stores them."""
DOLLARS = 0.005
CENT = 0.01
FORM_8995_CENTS = 0.03
STATUS = {
    "S": "Single",
    "MFJ": "Married/Joint",
    "MFS": "Married/Sep",
    "HOH": "Head_of_House",
}
FORM_8615 = state_facts.FORM_8615_ID
JOINT_WITH_TAX = state_facts.DEPENDENT_JOINT_RETURN_ID


def _cases() -> list[dict[str, str]]:
    with CASES_PATH.open(newline="", encoding="utf-8") as handle:
        return list(csv.DictReader(handle))


CASES = _cases()


def _kwargs(row: dict[str, str]) -> dict:
    claimed = row["can_be_claimed"]
    return dict(
        year=int(row["year"]),
        filing_status=STATUS[row["status"]],
        w2_income=float(row["wages"]),
        taxable_interest=float(row["taxable_interest"]),
        self_employment_income=float(row["se_net_profit"]),
        filer_65_or_older=row["boxes"] == "age65",
        filer_blind=row["boxes"] == "blind",
        filer_claimable_as_dependent=claimed in ("filer", "both"),
        spouse_claimable_as_dependent=claimed in ("spouse", "both"),
    )


def _ids(rows: list[dict[str, str]]) -> list[str]:
    return [row["id"] for row in rows]


def _amount(row: dict[str, str], name: str) -> float:
    return float(row[name] or 0)


def _self_employed(row: dict[str, str]) -> bool:
    return _amount(row, "se_net_profit") != 0


def _claimable(row: dict[str, str]) -> bool:
    return row["can_be_claimed"] != "no"


def _worksheet_limits(row: dict[str, str]) -> bool:
    """Return whether the worksheet gives less than the basic amount (line 4a < line 3)."""
    return _claimable(row) and _amount(row, "ws_line4a") < _amount(row, "ws_line3")


def _check(result: tenforty.InterpretedTaxReturn, row: dict[str, str]) -> None:
    cents = _self_employed(row)
    near = CENT if cents else DOLLARS
    wide = FORM_8995_CENTS if cents else DOLLARS
    senior = _amount(row, "s1a_38")
    qbi = result.federal_qbi_deduction
    expected_deduction = _amount(row, "standard_deduction")
    uncovered = result.federal_adjusted_gross_income - qbi - senior
    assert result.federal_adjusted_gross_income == pytest.approx(
        _amount(row, "agi"), abs=near
    ), row["id"]
    assert qbi == pytest.approx(_amount(row, "qbi_deduction"), abs=wide), row["id"]
    assert result.federal_taxable_income == pytest.approx(
        _amount(row, "taxable_income"), abs=wide
    ), row["id"]
    if result.federal_taxable_income > 0:
        assert uncovered - result.federal_taxable_income == pytest.approx(
            expected_deduction, abs=wide
        ), row["id"]
    else:
        assert uncovered <= expected_deduction + wide, row["id"]
    if row["form_8615_may_apply"] == "yes":
        return
    assert result.federal_income_tax == pytest.approx(
        _amount(row, "tax"), abs=DOLLARS
    ), row["id"]
    assert result.federal_se_tax == pytest.approx(_amount(row, "se_tax"), abs=near), (
        row["id"]
    )
    assert result.federal_total_tax == pytest.approx(
        _amount(row, "total_tax"), abs=near
    ), row["id"]


def _record_ids(result: tenforty.InterpretedTaxReturn) -> set[str]:
    return {record.id for record in result.assumptions}


def test_fixture_is_the_derivation_as_given():
    """464 rows, 57 a year for 2018-2023 and 61 for 2024-2025, as derived.

    Only the line endings differ from the derivation: the committed LF bytes,
    with CRLF restored, hash to the derivation's digest.
    """
    committed = CASES_PATH.read_bytes()
    assert b"\r" not in committed
    assert hashlib.sha256(committed).hexdigest() == COMMITTED_LF_SHA256
    as_derived = committed.replace(b"\n", b"\r\n")
    assert hashlib.sha256(as_derived).hexdigest() == DERIVATION_CRLF_SHA256
    counts = dict.fromkeys(range(2018, 2026), 0)
    for row in CASES:
        counts[int(row["year"])] += 1
    assert counts == {
        **dict.fromkeys(range(2018, 2024), 57),
        **dict.fromkeys((2024, 2025), 61),
    }
    assert len({row["id"] for row in CASES}) == len(CASES)
    assert sum(map(_claimable, CASES)) == 244
    assert sum(row["form_8615_may_apply"] == "yes" for row in CASES) == 8
    assert (
        sum(row["joint_return_test_note"].startswith("CONFLICT") for row in CASES) == 16
    )


def test_conflict_rows_are_the_joint_claimable_rows_with_tax():
    """The record's condition picks out exactly the derivation's CONFLICT rows."""
    for row in CASES:
        joint_with_tax = (
            row["status"] == "MFJ" and _claimable(row) and _amount(row, "total_tax") > 0
        )
        assert joint_with_tax == row["joint_return_test_note"].startswith("CONFLICT"), (
            row["id"]
        )


GRAPH_ROWS = [row for row in CASES if int(row["year"]) >= 2024]
OTS_PUBLIC_ROWS = [row for row in CASES if int(row["year"]) < 2024]


@pytest.mark.requires_graph
@pytest.mark.parametrize("row", GRAPH_ROWS, ids=_ids(GRAPH_ROWS))
def test_graph_matches_the_derivation(row):
    """The graph backend reproduces each 2024-2025 row and records what it leaves out."""
    result = tenforty.evaluate_return(**_kwargs(row), backend="graph")
    _check(result, row)
    records = _record_ids(result)
    assert (FORM_8615 in records) == (row["form_8615_may_apply"] == "yes"), row["id"]
    assert (JOINT_WITH_TAX in records) == row["joint_return_test_note"].startswith(
        "CONFLICT"
    ), row["id"]


def _check_ots(evaluate, row: dict[str, str]) -> None:
    if _worksheet_limits(row):
        with pytest.raises(UnsupportedInputError, match=rf"OTS .*{row['year']}"):
            evaluate(**_kwargs(row), backend="ots")
        return
    result = evaluate(**_kwargs(row), backend="ots")
    _check(result, row)
    assert (FORM_8615 in _record_ids(result)) == (
        row["form_8615_may_apply"] == "yes"
    ), row["id"]


@pytest.mark.requires_ots
@pytest.mark.parametrize("row", OTS_PUBLIC_ROWS, ids=_ids(OTS_PUBLIC_ROWS))
def test_ots_public_route_matches_or_refuses(row):
    """OTS 2018-2023 reproduces each row the worksheet does not limit, and refuses the rest."""
    _check_ots(tenforty.evaluate_return, row)


@pytest.mark.requires_ots_reference
@pytest.mark.requires_ots
@pytest.mark.parametrize("row", GRAPH_ROWS, ids=_ids(GRAPH_ROWS))
def test_ots_reference_matches_or_refuses(row):
    """OTS 2024-2025, through the test-only reference entry, as on the public route."""
    _check_ots(ots_reference.evaluate_return, row)


def test_ots_serves_claimable_rows_the_worksheet_does_not_limit():
    """The OTS comparison is not vacuous: claimable rows reach OTS in every year."""
    served = {
        int(row["year"])
        for row in CASES
        if _claimable(row) and not _worksheet_limits(row)
    }
    assert served == set(range(2018, 2026))


def _batch_columns(rows: list[dict[str, str]]) -> dict[str, list]:
    return {name: [_kwargs(row)[name] for row in rows] for name in _kwargs(rows[0])}


@pytest.mark.requires_graph
def test_graph_batch_matches_the_derivation():
    """evaluate_returns zips the 2024-2025 rows and gives each row its figures."""
    rows = [row for row in GRAPH_ROWS if row["form_8615_may_apply"] != "yes"]
    frame = tenforty.evaluate_returns(
        **_batch_columns(rows), mode="zip", backend="graph"
    )
    for name in ("filer_claimable_as_dependent", "spouse_claimable_as_dependent"):
        assert frame[name].to_list() == [_kwargs(row)[name] for row in rows]
    assert frame["federal_taxable_income"].to_list() == pytest.approx(
        [_amount(row, "taxable_income") for row in rows], abs=FORM_8995_CENTS
    )
    assert frame["federal_total_tax"].to_list() == pytest.approx(
        [_amount(row, "total_tax") for row in rows], abs=CENT
    )
    joint_ids = [
        JOINT_WITH_TAX in {tenforty.Assumption.from_json(item).id for item in records}
        for records in frame["assumptions"].to_list()
    ]
    assert joint_ids == [
        row["joint_return_test_note"].startswith("CONFLICT") for row in rows
    ]


@pytest.mark.requires_ots
def test_ots_batch_matches_the_derivation():
    """The OTS batch path computes the rows the worksheet does not limit, as the scalar path."""
    rows = [row for row in OTS_PUBLIC_ROWS if not _worksheet_limits(row)]
    frame = tenforty.evaluate_returns(**_batch_columns(rows), mode="zip", backend="ots")
    assert frame["federal_taxable_income"].to_list() == pytest.approx(
        [_amount(row, "taxable_income") for row in rows], abs=DOLLARS
    )
    assert frame["federal_total_tax"].to_list() == pytest.approx(
        [_amount(row, "total_tax") for row in rows], abs=DOLLARS
    )


@pytest.mark.requires_ots
def test_ots_batch_refuses_a_row_the_worksheet_limits():
    """One limited row refuses the whole OTS batch before any engine runs."""
    limited = next(row for row in OTS_PUBLIC_ROWS if _worksheet_limits(row))
    served = next(row for row in OTS_PUBLIC_ROWS if not _worksheet_limits(row))
    with pytest.raises(UnsupportedInputError, match="Standard Deduction Worksheet"):
        tenforty.evaluate_returns(
            **_batch_columns([served, limited]), mode="zip", backend="ots"
        )

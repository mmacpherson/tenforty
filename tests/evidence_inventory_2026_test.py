"""Freeze source identity separately from the lines compared by each reader."""

import csv
import gzip
import json
from hashlib import sha256
from importlib import import_module
from pathlib import Path

import pytest

ROOT = Path(__file__).parent / "fixtures"
INVENTORY = ROOT / "evidence-inventory.csv"


def _sources():
    for path in sorted(ROOT.rglob("*")):
        if path.suffix not in {".csv", ".gz", ".json"}:
            continue
        name = path.relative_to(ROOT).as_posix()
        if "2026" in name or name.startswith(
            ("states/ga-resident/", "separated-parent-eic/")
        ):
            yield name, path


def _identity(path):
    data = path.read_bytes()
    if path.suffix == ".gz":
        data = gzip.decompress(data)
    if path.suffix == ".json":
        entries = json.loads(data)
        count = len(entries["requests"] if isinstance(entries, dict) else entries)
    else:
        count = (
            sum(
                1
                for _ in csv.reader(
                    line
                    for line in data.decode("utf-8-sig").splitlines(keepends=True)
                    if not line.startswith("#")
                )
            )
            - 1
        )
    return count, sha256(data).hexdigest()


def test_evidence_inventory():
    """Pin LF bytes after decompression, including the mixed-year evidence."""
    with INVENTORY.open(newline="", encoding="utf-8") as stream:
        expected = {
            r["path"]: (int(r["rows"]), r["sha256"]) for r in csv.DictReader(stream)
        }
    assert {name: _identity(path) for name, path in _sources()} == expected


READERS = {
    "benefits-2026": ("benefits", "_nodes"),
    "claimable-2026": ("claimable", "_nodes"),
    "credit-order-2026": ("credit_order", "_expected"),
    "family-credits-2026/counts": ("independent_counts", "_expected"),
    "family-credits-2026/gaps": ("family_gaps", "_cells"),
    "family-credits-2026/distributions": ("family_distributions", "_cells"),
    "active-business-2026/composition": ("owner_composition", "_expected"),
    "active-business-2026/mixed": ("mixed_business", "_nodes"),
    "active-business-2026/property": ("qbi_property", "_nodes"),
    "remaining-range-2026": ("scope_ceilings", "_expected"),
    "retirement-2026": ("retirement", "_nodes"),
    **{
        f"ordinary-itemized-2026/{group}": ("ordinary_itemized", "_expected")
        for group in ("credits", "salt")
    },
    **{
        f"gains-2026/{group}": ("gains", "_expected")
        for group in ("net", "qualified", "special", "amt", "amt-transfer", "itemized")
    },
}


def _reached(module, name, row):
    if name in {"claimable", "family_gaps"}:
        return not module._refusal(row)
    if name == "retirement":
        return not module._excluded(row)
    if name == "scope_ceilings":
        return row["in_rental_trade_or_business"] != "yes"
    if name == "independent_counts":
        return row["in_eic_disallowance"] != "unknown"
    if name in {"benefits", "family_distributions", "owner_composition"}:
        return row in module.CASES and row.get("kind") != "missing-fact"
    return True


def _coverage(group):
    """Count worksheet assertions, excluding separate scalar and control checks."""
    name, reader = READERS[group]
    module = import_module(f"tests.{name}_2026_test")
    project = getattr(module, reader)
    with (ROOT / group / "cases.csv").open(newline="", encoding="utf-8") as stream:
        rows = list(csv.DictReader(stream))
    reached = [r for r in rows if _reached(module, name, r)]
    # Some readers rename columns. Probe one populated field at a time,
    # retaining the headers and the sign that select the name translation.
    columns = set()
    count = 0
    for row in reached:
        mapped = dict(project(row))
        count += len(mapped)
        if reader == "_nodes" or name in {
            "owner_composition",
            "family_distributions",
            "scope_ceilings",
        }:
            columns.update(mapped)
            continue
        for col, value in row.items():
            if not value or col in columns:
                continue
            probe = dict.fromkeys(row, "")
            if name == "ordinary_itemized":
                probe["N"] = row["N"]
            probe[col] = value
            if dict(project(probe)):
                columns.add(col)
    return count, set(rows[0]) - columns


COVERAGE = json.loads((ROOT / "worksheet-coverage.json").read_bytes())
REASONS = {
    "blank": "Empty on all reached rows, including columns restricted to refusal controls.",
    "input": "Household, election or wage facts supplied to the calculation.",
    "context": "Derivation notes, eligibility, case labels and branch diagnostics outside the numeric form outputs.",
    "branch": "Method selection, table row or decision flag rather than a separate dollar amount.",
    "alternative": "A competing reading of the same facts, outside the selected worksheet chain.",
    "payments": "Withholding and refundable payments are outside this reader's tax comparison.",
    "credit_lookup": "The reader does not isolate these EIC tests, earnings and table lookups.",
    "credit_limit": "Credit limit worksheet detail is not isolated in this household comparison.",
    "amt": "AMT worksheet detail is not separately bound by this reader.",
    "business": "Business deduction components are not separately bound by this reader.",
    "deductions": "Deduction components and eligibility screens are outside the mapped deduction comparisons.",
    "investment": "The investment income worksheet does not expose these components separately here.",
    "payroll": "The household comparison does not isolate these payroll and Schedule SE inputs and subtotals.",
    "rate": "Rate and interval diagnostics are outside the mapped tax line checks.",
    "transfer": "No distinct comparison for this form transfer or intermediate calculation.",
}


def test_reader_inventory():
    """Each audited reader needs a comparison count and omission inventory."""
    assert READERS.keys() == COVERAGE.keys()


@pytest.mark.parametrize("group", READERS)
def test_worksheet_coverage(group):
    """Pin the number of mapped cells and every column without a comparison."""
    expected = COVERAGE[group]
    reasons = expected["omitted"]
    assert reasons.keys() <= REASONS.keys()
    count, excluded = _coverage(group)
    assert count == expected["cells"]
    assert sorted(excluded) == sorted(
        k for columns in reasons.values() for k in columns
    )

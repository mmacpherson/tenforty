"""Independent Form 6251 lines. Sources and scope in mfs-amt-2026/evidence.md."""

import csv
import hashlib
from pathlib import Path

import pytest

from tenforty import FederalItemized, UnsupportedReturnError, evaluate_return
from tenforty.federal.projection import _prepare_projection, _year
from tests.development_runner import _evaluate_prepared
from tests.fixtures.business_lines_2026 import phase_in_lines

pytestmark = pytest.mark.requires_graph
FILE = Path(__file__).parent / "fixtures/mfs-amt-2026/returns.csv"
with FILE.open(encoding="utf-8") as stream:
    ROWS = list(csv.DictReader(stream))


def _nodes():
    lines = phase_in_lines()
    mapped = {}
    for column in ROWS[0]:
        name = (
            column.replace("_l", "_").replace("qd_", "qdcgtw_").replace("schd_", "sd_")
        )
        if name in lines:
            mapped[column] = lines[name]
    mapped.update(
        f6251_l4_raw="us_form_6251_Before",
        f6251_l4_mfs_add="us_form_6251_SeparateAdjustment",
    )
    return mapped


NODES = _nodes()


def _expected(row):
    for name in NODES:
        if not row[name]:
            continue
        # Form 6251 p. 2, after line 34. A skipped sum is not a zero entry.
        if name in {"f6251_l35", "f6251_l36", "f6251_l37"} and row["f6251_l14"] == "0":
            continue
        yield name, row[name]


def test_evidence_coverage():
    """Pin the independent file and the counts of reached and provisional cells."""
    assert (
        hashlib.sha256(FILE.read_bytes()).hexdigest()
        == "cda7342e999cc2434bc5f3f714f98a10312e06b1dbdd6d1649337cf41c60c32b"
    )
    assert len({r["id"] for r in ROWS}) == len(ROWS) == 80
    reached = [r for r in ROWS if r["itemize"] == "0"]
    assert len(reached) == 72
    cells = [value for row in reached for _, value in _expected(row)]
    assert len(cells) == 3784
    assert sum(v.startswith("PROV_") for v in cells) == 429


@pytest.mark.parametrize("row", ROWS, ids=lambda r: r["id"])
def test_separate_adjustment_and_controls(row):
    """Use only household inputs, including forced itemization where the spouse itemizes."""
    assert row["wages_box1"] == row["medicare_wages_box5"]
    args = dict(
        year=2026,
        filing_status={"single": "Single", "mfs": "Married/Sep"}[row["filing_status"]],
        w2_income=int(row["wages_box1"]),
        ordinary_dividends=int(row["ordinary_dividends"]),
        qualified_dividends=int(row["qualified_dividends"]),
        long_term_capital_gains=int(row["ltcg_listed_stock"]),
        incentive_stock_option_gains=int(row["iso_bargain_element"]),
    )
    if row["itemize"] == "1":
        assert row["spouse_itemizes"] == "1"
        mortgage = int(row["mortgage_interest"])
        with pytest.raises(UnsupportedReturnError) as error:
            evaluate_return(
                **args,
                standard_or_itemized="Itemized",
                state_and_local_taxes=int(row["state_income_tax"])
                + int(row["real_estate_tax"]),
                federal_itemized=FederalItemized(regular_tax=mortgage, amt=mortgage),
            )
        assert (error.value.code, error.value.identifier) == (
            "federal_pending_guidance",
            "standard_or_itemized",
        )
        return
    _, _, prepared = _prepare_projection(**args)
    expected = dict(_expected(row))
    actual = _evaluate_prepared(
        _year(), prepared, additional_outputs={k: NODES[k] for k in expected}
    )
    for key, value in expected.items():
        assert actual[key] == float(value.removeprefix("PROV_")), key
